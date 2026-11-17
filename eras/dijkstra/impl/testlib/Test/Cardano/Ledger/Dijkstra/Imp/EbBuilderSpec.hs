{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Imp.EbBuilderSpec (spec) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Dijkstra
import Cardano.Ledger.Dijkstra.Block.Endorser
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.PParams
import Cardano.Ledger.Dijkstra.Rules
import Cardano.Ledger.Plutus
import Cardano.Ledger.Shelley.API.Mempool
import Cardano.Ledger.Shelley.Rules
import Cardano.Ledger.Shelley.Scripts
import Control.Monad
import Control.Monad.State.Strict
import Data.Foldable
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Sequence.Strict as SSeq
import Data.Word
import Lens.Micro
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Plutus.Examples

spec ::
  forall era.
  ( DijkstraEraImp era
  , HashAnnotated (Tx TopTx era) EraIndependentTx
  ) =>
  SpecWith (ImpInit (LedgerSpec era))
spec = describe "EB builder" $ do
  let
    simpleTx txIn = mkBasicTx @era $ mkBasicTxBody & inputsTxBodyL .~ [txIn]

    genSimpleTx = simpleTx <$> freshFundedTxIn

    -- Validate the transactions in the mempool one after the other, each on top of the ones
    -- before it.
    validateTxs txs = simulateThenRestore . forM txs $ \tx -> do
      fixedUpTx <- fixupTx tx
      withNoFixup $ do
        (_, validatedTx) <- expectRight =<< tryApplyMempoolTx fixedUpTx
        validatedTx <$ submitTx_ fixedUpTx

    mkValidatedTxs n = replicateM n genSimpleTx >>= validateTxs

    -- A transaction that only fails the static checks
    staticallyInvalidTx = do
      txIn <- freshFundedTxIn
      fixupTx $ simpleTx txIn & bodyTxL . networkIdTxBodyL .~ SJust Mainnet

    unsafeValidateTxWithProtVer protVer tx = do
      globals <- gets (^. impGlobalsL)
      nes <- getsNES id
      curSlotNo <- gets (^. impCurSlotNoG)
      let mempoolEnv = mkMempoolEnv nes curSlotNo & ledgerPpL . ppProtocolVersionL .~ protVer
      pure $ unsafeMakeValidatedTx globals mempoolEnv (mkMempoolState nes) tx

    snocTx ebBuilderState validatedTx = do
      globals <- gets (^. impGlobalsL)
      pure $ snocValidatedTxEbBuilder globals ebBuilderState validatedTx

    expectEbBuilderSuccess = \case
      EbBuilderSuccess ebBuilderState -> pure ebBuilderState
      EbBuilderLimitExceeded failures ->
        assertFailure $ "Expected success, got EB failures:\n" <> showExpr failures
      EbBuilderTxError err -> assertFailure $ "Expected success, got:\n" <> show err

    buildEb :: [ValidatedTx era] -> ImpTestM era (EbBuilderState era)
    buildEb validatedTxs = do
      ebBuilderState <- mkInitEbBuilderState <$> getsNES id
      foldM (\st -> snocTx st >=> expectEbBuilderSuccess) ebBuilderState validatedTxs

    expectEbBuilderLimitExceeded ebBuilderState validatedTx expected =
      snocTx ebBuilderState validatedTx >>= \case
        EbBuilderLimitExceeded failures -> failures `shouldBeExpr` expected
        EbBuilderSuccess _ -> assertFailure "Expected EB failures, got success"
        EbBuilderTxError err -> assertFailure $ "Expected EB failures, got:\n" <> show err

    expectEbBuilderTxError ebBuilderState validatedTx expected =
      snocTx ebBuilderState validatedTx >>= \case
        EbBuilderTxError err -> err `shouldBe` expected
        EbBuilderSuccess _ -> assertFailure "Expected a transaction failure, got success"
        EbBuilderLimitExceeded failures ->
          assertFailure $ "Expected a transaction failure, got EB failures:\n" <> showExpr failures

    -- The finalized EB is the one built from the transactions directly and it applies once it
    -- has been announced.
    expectFinalizedEb ebBuilderState txs = do
      eb <- expectJust $ finalizeEbBuilder ebBuilderState
      expectedEb <- makeEndorserBlock $ SSeq.fromList txs
      eb ^. referencesEndorserBlockL `shouldBe` expectedEb ^. referencesEndorserBlockL
      toList (unEbTransactions $ eb ^. transactionsEndorserBlockL) `shouldBeExpr` txs
      void $ announceEndorserBlock eb
      impAnn "Submit EB" $ submitEndorserBlock eb

    injectEbFailure :: InjectRuleFailure "EB" t era => t era -> EraRuleFailure "EB" era
    injectEbFailure = injectFailure

  it "Builds the EB of the added transactions" $ do
    validatedTxs <- choose (1, 10) >>= mkValidatedTxs
    ebBuilderState <- buildEb validatedTxs
    expectFinalizedEb ebBuilderState $ extractValidatedTx <$> validatedTxs

  it "Finalizes to no EB when no transaction was added" $ do
    nes <- getsNES id
    finalizeEbBuilder (mkInitEbBuilderState nes) `shouldBe` Nothing

  describe "EbBuilderTxError" $ do
    it "AllInputsAreSpent by a transaction added before" $ do
      txIn <- freshFundedTxIn
      validatedTxs <- forM [SNothing, SJust Testnet] $ \network -> do
        tx <- fixupTx $ simpleTx txIn & bodyTxL . networkIdTxBodyL .~ network
        withNoFixup $ snd <$> (expectRight =<< tryApplyMempoolTx tx)
      validatedTx : conflictingValidatedTx : _ <- pure validatedTxs
      ebBuilderState <- buildEb [validatedTx]
      expectEbBuilderTxError ebBuilderState conflictingValidatedTx $
        inject @(NonEmpty (PredicateFailure (EraRule "MEMPOOL" era))) [injectFailure AllInputsAreSpent]
      expectFinalizedEb ebBuilderState [extractValidatedTx validatedTx]

    it "A statically invalid transaction validated under a different major protocol version" $ do
      tx <- staticallyInvalidTx
      err <- withNoFixup (tryApplyMempoolTx tx) >>= expectLeft . void
      protVer <- getProtVer
      otherMajor <- succVersion $ pvMajor protVer
      validatedTx <- unsafeValidateTxWithProtVer protVer {pvMajor = otherMajor} tx
      ebBuilderState <- mkInitEbBuilderState <$> getsNES id
      expectEbBuilderTxError ebBuilderState validatedTx err

  it "Skips the static checks of a transaction validated under the current protocol version" $ do
    tx <- staticallyInvalidTx
    validatedTx <- getProtVer >>= (`unsafeValidateTxWithProtVer` tx)
    void $ buildEb [validatedTx]

  describe "EbBuilderLimitExceeded" $ do
    let
      genLimitedTxs genTx = do
        n <- choose (2, 10)
        k <- choose (1, n - 1)
        validatedTxs <- replicateM n genTx >>= validateTxs
        (addedValidatedTxs, nextValidatedTx : _) <- pure $ splitAt k validatedTxs
        pure (addedValidatedTxs, nextValidatedTx)

    it "EbTxsSizeTooBig" $ do
      (addedValidatedTxs, nextValidatedTx) <- genLimitedTxs genSimpleTx
      let addedTxs = extractValidatedTx <$> addedValidatedTxs
          maxTxsSize = sum $ originalBytesSize32 <$> addedTxs
          txsSize = maxTxsSize + originalBytesSize32 (extractValidatedTx nextValidatedTx)
      modifyPParams $ ppMaxEndorserBlockTxsSizeL .~ maxTxsSize
      ebBuilderState <- buildEb addedValidatedTxs
      expectEbBuilderLimitExceeded
        ebBuilderState
        nextValidatedTx
        [ injectEbFailure $
            EbTxsSizeTooBig Mismatch {mismatchSupplied = txsSize, mismatchExpected = maxTxsSize}
        ]
      expectFinalizedEb ebBuilderState addedTxs

    it "EbReferencesSizeTooBig" $ do
      (addedValidatedTxs, nextValidatedTx) <- genLimitedTxs genSimpleTx
      let addedTxs = extractValidatedTx <$> addedValidatedTxs
          ebRefsSize = fmap (originalBytesSize32 . (^. referencesEndorserBlockL)) . makeEndorserBlock
      maxRefsSize <- ebRefsSize $ SSeq.fromList addedTxs
      refsSize <- ebRefsSize . SSeq.fromList $ addedTxs <> [extractValidatedTx nextValidatedTx]
      modifyPParams $ ppMaxEndorserBlockReferencesSizeL .~ maxRefsSize
      ebBuilderState <- buildEb addedValidatedTxs
      expectEbBuilderLimitExceeded
        ebBuilderState
        nextValidatedTx
        [ injectEbFailure $
            EbReferencesSizeTooBig Mismatch {mismatchSupplied = refsSize, mismatchExpected = maxRefsSize}
        ]
      expectFinalizedEb ebBuilderState addedTxs

    it "EbExUnitsTooBig" $ do
      let alwaysSucceedsHash = hashPlutusScript $ alwaysSucceedsWithDatum SPlutusV3
      (addedValidatedTxs, nextValidatedTx) <- genLimitedTxs $ do
        txIn <- produceScript alwaysSucceedsHash
        -- Made upfront, since `validateTxs` rolls back the one that the fixup would make
        collateralTxIn <- makeCollateralInput
        pure $ simpleTx txIn & bodyTxL . collateralInputsTxBodyL .~ [collateralTxIn]
      let addedTxs = extractValidatedTx <$> addedValidatedTxs
          totalExUnits = OrdExUnits . foldMap getTotalExUnits
          maxExUnits = totalExUnits addedTxs
          exUnits = totalExUnits $ addedTxs <> [extractValidatedTx nextValidatedTx]
      modifyPParams $ ppMaxEndorserBlockExUnitsL .~ maxExUnits
      ebBuilderState <- buildEb addedValidatedTxs
      expectEbBuilderLimitExceeded
        ebBuilderState
        nextValidatedTx
        [ injectEbFailure $
            EbExUnitsTooBig Mismatch {mismatchSupplied = exUnits, mismatchExpected = maxExUnits}
        ]
      expectFinalizedEb ebBuilderState addedTxs

    it "EbRefScriptsSizeTooBig" $ do
      script <- RequireSignature @era <$> freshKeyHash
      refScriptTxIn <- produceRefScript $ fromNativeScript script
      (addedValidatedTxs, nextValidatedTx) <-
        genLimitedTxs $ (bodyTxL . referenceInputsTxBodyL .~ [refScriptTxIn]) <$> genSimpleTx
      let addedTxs = extractValidatedTx <$> addedValidatedTxs
          maxRefScriptsSize = length addedTxs * originalBytesSize script
          refScriptsSize = maxRefScriptsSize + originalBytesSize script
      integralToBounded @Int @Word32 maxRefScriptsSize
        >>= modifyPParams . (ppMaxRefScriptSizePerEndorserBlockL .~)
      ebBuilderState <- buildEb addedValidatedTxs
      expectEbBuilderLimitExceeded
        ebBuilderState
        nextValidatedTx
        [ injectEbFailure $
            EbRefScriptsSizeTooBig
              Mismatch {mismatchSupplied = refScriptsSize, mismatchExpected = maxRefScriptsSize}
        ]
      expectFinalizedEb ebBuilderState addedTxs

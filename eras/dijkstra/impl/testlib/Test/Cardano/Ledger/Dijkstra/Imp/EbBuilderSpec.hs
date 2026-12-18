{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Imp.EbBuilderSpec (spec) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Credential (StakeReference (..))
import Cardano.Ledger.Dijkstra
import Cardano.Ledger.Dijkstra.Block.Endorser
import Cardano.Ledger.Dijkstra.BlockBody (maxTxsPerBlock)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.PParams
import Cardano.Ledger.Dijkstra.Rules
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx))
import Cardano.Ledger.Plutus
import Cardano.Ledger.Shelley.API.Mempool
import Cardano.Ledger.Shelley.Rules
import Cardano.Ledger.Shelley.Scripts
import Cardano.Ledger.Val ((<->), (<×>))
import Control.Monad
import Control.Monad.State.Strict
import Data.Foldable
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Sequence.Strict as SSeq
import Data.Traversable (mapAccumM)
import Data.Word
import Lens.Micro
import Test.Cardano.Ledger.Core.Utils (txInAt)
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Plutus.Examples
import Test.Cardano.Ledger.Shelley.Era (nativeAlwaysSucceeds)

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
      EbBuilderTxCountLimitReached -> assertFailure "Expected success, got the transaction count limit"

    buildEb :: [ValidatedTx era] -> ImpTestM era (EbBuilderState era)
    buildEb validatedTxs = do
      ebBuilderState <- mkInitEbBuilderState <$> getsNES id
      foldM (\st -> snocTx st >=> expectEbBuilderSuccess) ebBuilderState validatedTxs

    expectEbBuilderLimitExceeded ebBuilderState validatedTx expected =
      snocTx ebBuilderState validatedTx >>= \case
        EbBuilderLimitExceeded failures -> failures `shouldBeExpr` expected
        EbBuilderSuccess _ -> assertFailure "Expected EB failures, got success"
        EbBuilderTxError err -> assertFailure $ "Expected EB failures, got:\n" <> show err
        EbBuilderTxCountLimitReached ->
          assertFailure "Expected EB failures, got the transaction count limit"

    expectEbBuilderTxError ebBuilderState validatedTx expected =
      snocTx ebBuilderState validatedTx >>= \case
        EbBuilderTxError err -> err `shouldBe` expected
        EbBuilderSuccess _ -> assertFailure "Expected a transaction failure, got success"
        EbBuilderLimitExceeded failures ->
          assertFailure $ "Expected a transaction failure, got EB failures:\n" <> showExpr failures
        EbBuilderTxCountLimitReached ->
          assertFailure "Expected a transaction failure, got the transaction count limit"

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

  it "Rejects a transaction once the EB has maxTxsPerBlock transactions" $ do
    let scriptHash = hashScript $ nativeAlwaysSucceeds @era
        scriptAddr = mkAddr scriptHash StakeRefNull
        mkChainTx txIn outputCoin fee =
          mkBasicTx
            ( mkBasicTxBody
                & inputsTxBodyL .~ [txIn]
                & outputsTxBodyL .~ [mkCoinTxOut scriptAddr outputCoin]
                & feeTxBodyL .~ fee
            )
            & witsTxL . scriptTxWitsL .~ [(scriptHash, nativeAlwaysSucceeds)]
        maxCoin = Coin . toInteger $ maxBound @Word64
    placeholderTxIn <- arbitrary
    let draftTx = mkChainTx placeholderTxIn maxCoin maxCoin
    -- The references of a full EB are a CBOR map with a 3-byte header (65,535 entries) and
    -- 36 bytes per entry: a 34-byte hash32 key and a 2-byte transaction size, since every
    -- transaction is under 256 bytes. That is 3 + 65,535 * 36 = 2,359,263 bytes, while the
    -- default limit of 100,000 is exceeded at the 2,778th transaction: 3 + 2,778 * 36 = 100,011.
    -- Every transaction is at most the size of draftTx (107 bytes), so the transactions of a
    -- full EB take at most 65,535 * 107 = 7,012,245 bytes, while the default limit is 1,000,000.
    modifyPParams $ \pp ->
      pp
        & ppMaxEndorserBlockReferencesSizeL .~ 3 + fromIntegral maxTxsPerBlock * 36
        & ppMaxEndorserBlockTxsSizeL .~ fromIntegral maxTxsPerBlock * originalBytesSize32 draftTx
    pp <- getsPParams id
    let fee = getMinFeeTx pp draftTx 0
        fundingCoin = getMinCoinTxOut pp (mkCoinTxOut scriptAddr maxCoin) <> (maxTxsPerBlock + 1) <×> fee
    fundingTxIn <- sendCoinTo scriptAddr fundingCoin
    globals <- gets (^. impGlobalsL)
    nes <- getsNES id
    curSlotNo <- gets (^. impCurSlotNoG)
    let validateChainTx (mempoolState, txIn, inputCoin) () = do
          let outputCoin = inputCoin <-> fee
              tx = mkChainTx txIn outputCoin fee
          (nextMempoolState, validatedTx) <-
            applyTxWithFullValidation globals (mkMempoolEnv nes curSlotNo) mempoolState $
              UnsafeMkMempoolTx tx
          pure ((nextMempoolState, txInAt 0 tx, outputCoin), validatedTx)
    (acceptedValidatedTxs, rejectedValidatedTx : _) <-
      splitAt maxTxsPerBlock . snd
        <$> expectRight
          ( mapAccumM
              validateChainTx
              (mkMempoolState nes, fundingTxIn, fundingCoin)
              (replicate (maxTxsPerBlock + 1) ())
          )
    fullState <- buildEb acceptedValidatedTxs
    snocTx fullState rejectedValidatedTx >>= \case
      EbBuilderTxCountLimitReached -> pure ()
      EbBuilderSuccess _ -> assertFailure "Expected the transaction count limit, got success"
      EbBuilderLimitExceeded failures ->
        assertFailure $ "Expected the transaction count limit, got EB failures:\n" <> showExpr failures
      EbBuilderTxError err ->
        assertFailure $ "Expected the transaction count limit, got:\n" <> show err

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

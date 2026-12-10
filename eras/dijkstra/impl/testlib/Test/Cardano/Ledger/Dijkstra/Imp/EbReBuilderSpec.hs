{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Imp.EbReBuilderSpec (spec) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Block (
  EbReferencesAnnouncement (..),
  ebReferencesAnnouncementBlockHeaderL,
  ebReferencesAnnouncementHashL,
  ebReferencesAnnouncementSizeL,
  slotNoBlockHeaderL,
 )
import Cardano.Ledger.Coin (Coin (..), CompactForm (CompactCoin))
import Cardano.Ledger.Dijkstra.Block.Endorser (EbTransactions (..), EraEndorserBlock (..))
import Cardano.Ledger.Dijkstra.Block.Endorser.ReBuilder (
  EbReBuilderError (..),
  EbReBuilderFinalizerError (..),
  EbReBuilderInitError (..),
  EbReBuilderResult (..),
  EbReBuilderState,
  EraEndorserBlockReBuilder (..),
  reBuildFullEndorserBlock,
 )
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.PParams (
  ppMaxEndorserBlockExUnitsL,
  ppMaxEndorserBlockReferencesSizeL,
  ppMaxEndorserBlockTxsSizeL,
  ppMaxRefScriptSizePerEndorserBlockL,
 )
import Cardano.Ledger.Dijkstra.Rules (
  EbAlreadyApplied (..),
  EbAnnouncementHashMismatch (..),
  EbAnnouncementSizeMismatch (..),
  EbAnnouncementSlotMismatch (..),
  EbExUnitsTooBig (..),
  EbRefScriptsSizeTooBig (..),
  EbReferencesSizeTooBig (..),
  EbTxsSizeTooBig (..),
  EbWasNotAnnounced (..),
 )
import Cardano.Ledger.Plutus (ExUnits (..), OrdExUnits (..), SLanguage (..), hashPlutusScript)
import Cardano.Ledger.Shelley.API.Mempool (ValidatedTx)
import Cardano.Ledger.Shelley.LedgerState (nesLastTickSlotNoL)
import Cardano.Ledger.Shelley.Scripts (pattern RequireSignature)
import Control.Monad (foldM, forM)
import Control.Monad.State.Strict (gets)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as SSeq
import qualified Data.SimpleOMap.Strict as OMap
import Data.Word (Word32)
import Lens.Micro ((&), (.~), (^.))
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Plutus.Examples (alwaysSucceedsWithDatum)

spec ::
  forall era.
  DijkstraEraImp era =>
  SpecWith (ImpInit (LedgerSpec era))
spec = describe "EB re-builder" $ do
  it "Re-builds an announced EB into the same block and state as the EB rule" $ do
    nRbTxs <- choose (0, 10)
    nEbTxs <- choose (1, 10)
    eb <-
      forgeAndAnnounce
        (replicateM_ nRbTxs . submitTx_ $ mkBasicTx mkBasicTxBody)
        (makeSimpleEndorserBlock nEbTxs)
    nes <- getsNES id
    initState <- expectRight $ mkInitEbReBuilderState nes (eb ^. referencesEndorserBlockL)
    finalState <-
      foldM expectSnocSuccess initState (toList . unEbTransactions $ eb ^. transactionsEndorserBlockL)
    (rebuiltEb, rebuiltNes) <- expectRight $ finalizeEbReBuilder finalState
    rebuiltEb `shouldBe` eb
    globals <- gets (^. impGlobalsL)
    (fullyRebuiltEb, fullyRebuiltNes) <-
      expectRight . reBuildFullEndorserBlock globals nes (eb ^. referencesEndorserBlockL) $
        Map.fromList [(hashAnnotated tx, Right tx) | tx <- ebTxs eb]
    fullyRebuiltEb `shouldBe` rebuiltEb
    fullyRebuiltNes `shouldBeExpr` rebuiltNes
    impAnn "Submit EB" $ submitEndorserBlock eb
    getsNES id >>= (`shouldBeExpr` rebuiltNes)

  it "Re-builds an announced EB from ValidatedTx" $ do
    nRbTxs <- choose (0, 10)
    nEbTxs <- choose (1, 10)
    eb <-
      forgeAndAnnounce
        (replicateM_ nRbTxs . submitTx_ $ mkBasicTx mkBasicTxBody)
        (makeSimpleEndorserBlock nEbTxs)
    validatedTxs <- validateTxsInSequence $ ebTxs eb
    initState <- expectInitSuccess eb
    finalState <- foldM expectValidatedSnocSuccess initState validatedTxs
    (rebuiltEb, rebuiltNes) <- expectRight $ finalizeEbReBuilder finalState
    rebuiltEb `shouldBe` eb
    impAnn "Submit EB" $ submitEndorserBlock eb
    getsNES id >>= (`shouldBeExpr` rebuiltNes)

  describe "Init" $ do
    it "EB was not announced" $ do
      eb <- choose (1, 10) >>= makeSimpleEndorserBlock
      expectInitError eb . EbReBuilderInitNoAnnouncement $
        EbWasNotAnnounced (hashAnnotated $ eb ^. referencesEndorserBlockL)

    it "EB references exceed the size limit" $ do
      eb <- choose (1, 10) >>= makeSimpleEndorserBlock
      _ <- announceEndorserBlock eb
      let refsSize = originalBytesSize32 $ eb ^. referencesEndorserBlockL
      modifyPParams $ ppMaxEndorserBlockReferencesSizeL .~ refsSize - 1
      expectInitError eb . EbReBuilderInitEbReferencesSizeTooBig $
        EbReferencesSizeTooBig Mismatch {mismatchSupplied = refsSize, mismatchExpected = refsSize - 1}

    it "The announcement has a different hash" $ do
      eb <- choose (1, 10) >>= makeSimpleEndorserBlock
      wrongHash <- arbitrary
      _ <-
        announceEndorserBlockWith $
          mkEbReferencesAnnouncement eb & ebReferencesAnnouncementHashL .~ wrongHash
      expectInitError eb . EbReBuilderInitEbAnnouncementHashMismatch $
        EbAnnouncementHashMismatch
          Mismatch
            { mismatchSupplied = hashAnnotated (eb ^. referencesEndorserBlockL)
            , mismatchExpected = wrongHash
            }

    it "The announcement has a different size" $ do
      eb <- choose (1, 10) >>= makeSimpleEndorserBlock
      let announcement = mkEbReferencesAnnouncement eb
          refsSize = ebReferencesAnnouncementSize announcement
      _ <- announceEndorserBlockWith $ announcement & ebReferencesAnnouncementSizeL .~ refsSize + 1
      expectInitError eb . EbReBuilderInitEbAnnouncementSizeMismatch $
        EbAnnouncementSizeMismatch
          Mismatch
            { mismatchSupplied = fromIntegral @Word32 @Int refsSize
            , mismatchExpected = fromIntegral @Word32 @Int $ refsSize + 1
            }

    it "The EB was already applied" $ do
      eb <- choose (1, 10) >>= makeSimpleEndorserBlock
      _ <- announceEndorserBlock eb
      impAnn "Submit EB" $ submitEndorserBlock eb
      expectInitError eb . EbReBuilderInitEbAlreadyApplied $
        EbAlreadyApplied (hashAnnotated $ eb ^. referencesEndorserBlockL)

    it "Initialised at a slot after the announcing block" $ do
      eb <- choose (1, 10) >>= makeSimpleEndorserBlock
      block <- announceEndorserBlock eb
      passTick
      tickToCurSlot
      laterSlot <- getsNES nesLastTickSlotNoL
      expectInitError eb . EbReBuilderInitEbAnnouncementSlotMismatch $
        EbAnnouncementSlotMismatch
          Mismatch {mismatchSupplied = laterSlot, mismatchExpected = block ^. slotNoBlockHeaderL}

  describe "Snoc" $ do
    it "Rejects a transaction that the references do not name at its position" $ do
      eb <- choose (1, 10) >>= makeAnnouncedEb
      unreferencedTx <- makeUnreferencedTx
      firstEbTx : _ <- pure $ ebTxs eb
      st <- expectInitSuccess eb
      expectSnocError st unreferencedTx $
        EbReBuilderTxHashMismatch
          minBound
          Mismatch
            { mismatchSupplied = hashAnnotated unreferencedTx
            , mismatchExpected = hashAnnotated firstEbTx
            }
      finalState <- foldM expectSnocSuccess st (ebTxs eb)
      (rebuiltEb, _) <- expectRight $ finalizeEbReBuilder finalState
      rebuiltEb `shouldBe` eb

    it "Rejects more transactions than the references name" $ do
      n <- choose (1, 10)
      (txs, extraTx : _) <- splitAt n . ebTxs <$> makeSimpleEndorserBlock (n + 1)
      eb <- makeEndorserBlock $ SSeq.fromList txs
      _ <- announceEndorserBlock eb
      st <- expectInitSuccess eb >>= \st0 -> foldM expectSnocSuccess st0 txs
      expectSnocError st extraTx $ EbReBuilderNoSuchReference n

    it "Rejects a transaction whose size differs from the declared one" $ do
      eb <- choose (1, 10) >>= makeSimpleEndorserBlock
      firstEbTx : _ <- pure $ ebTxs eb
      let firstEbTxSize = originalBytesSize32 firstEbTx
          refs = eb ^. referencesEndorserBlockL . txRefsEbReferencesG
          misdeclaredEb =
            eb
              & referencesEndorserBlockL .~ mkEbReferences (OMap.adjust (+ 1) (hashAnnotated firstEbTx) refs)
      _ <- announceEndorserBlock misdeclaredEb
      st <- expectInitSuccess misdeclaredEb
      expectSnocError st firstEbTx $
        EbReBuilderTxSizeMismatch
          minBound
          Mismatch {mismatchSupplied = firstEbTxSize, mismatchExpected = firstEbTxSize + 1}

    it "Reports a transaction that the LEDGER rule rejects" $ do
      eb <- choose (1, 10) >>= makeAnnouncedEb
      -- Leaves the hashes and sizes intact, but makes every fee too small
      modifyPParams $ ppTxFeePerByteL .~ CoinPerByte (CompactCoin 1_000_000)
      st <- expectInitSuccess eb
      firstEbTx : _ <- pure $ ebTxs eb
      expectSnocTxError st firstEbTx `shouldReturn` 0

    it "Rejects the transaction that pushes the transactions size over the limit" $ do
      n <- choose (2, 10)
      k <- choose (1, n - 1)
      eb <- makeAnnouncedEb n
      (addedTxs, nextTx : _) <- pure . splitAt k $ ebTxs eb
      let maxTxsSize = sum $ originalBytesSize32 <$> addedTxs
      modifyPParams $ ppMaxEndorserBlockTxsSizeL .~ maxTxsSize
      st <- expectInitSuccess eb >>= \st0 -> foldM expectSnocSuccess st0 addedTxs
      expectSnocError st nextTx . EbReBuilderTxsSizeTooBig $
        EbTxsSizeTooBig
          Mismatch
            { mismatchSupplied = maxTxsSize + originalBytesSize32 nextTx
            , mismatchExpected = maxTxsSize
            }

    it "Rejects the transaction that pushes the execution units over the limit" $ do
      let alwaysSucceedsHash = hashPlutusScript $ alwaysSucceedsWithDatum SPlutusV3
      txIns <- choose (2, 5) >>= (`replicateM` produceScript alwaysSucceedsHash)
      eb <- makeEndorserBlockFrom . forM_ txIns $ \txIn ->
        submitTx_ $ mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]
      _ <- announceEndorserBlock eb
      let txs = ebTxs eb
          ebExUnits@(ExUnits mem steps) = foldMap getTotalExUnits txs
          maxExUnits = OrdExUnits $ ExUnits (mem - 1) steps
      modifyPParams $ ppMaxEndorserBlockExUnitsL .~ maxExUnits
      (addedTxs, [lastTx]) <- pure $ splitAt (length txs - 1) txs
      st <- expectInitSuccess eb >>= \st0 -> foldM expectSnocSuccess st0 addedTxs
      expectSnocError st lastTx . EbReBuilderExUnitsTooBig $
        EbExUnitsTooBig
          Mismatch {mismatchSupplied = OrdExUnits ebExUnits, mismatchExpected = maxExUnits}

    it "Rejects the transaction that pushes the reference scripts size over the limit" $ do
      script <- RequireSignature @era <$> freshKeyHash
      refScriptTxIn <- produceRefScript $ fromNativeScript script
      n <- choose (2, 10)
      eb <-
        makeEndorserBlockFrom . replicateM_ n . submitTx_ $
          mkBasicTx mkBasicTxBody & bodyTxL . referenceInputsTxBodyL .~ [refScriptTxIn]
      _ <- announceEndorserBlock eb
      let txs = ebTxs eb
          refScriptsSize = length txs * originalBytesSize script
      maxRefScriptsSize <- integralToBounded @Int @Word32 $ refScriptsSize - 1
      modifyPParams $ ppMaxRefScriptSizePerEndorserBlockL .~ maxRefScriptsSize
      (addedTxs, [lastTx]) <- pure $ splitAt (length txs - 1) txs
      st <- expectInitSuccess eb >>= \st0 -> foldM expectSnocSuccess st0 addedTxs
      expectSnocError st lastTx . EbReBuilderRefScriptsSizeTooBig $
        EbRefScriptsSizeTooBig
          Mismatch {mismatchSupplied = refScriptsSize, mismatchExpected = refScriptsSize - 1}

  describe "Finalize" $
    it "Reports the missing transactions, in reference order" $ do
      n <- choose (1, 10)
      k <- choose (0, n - 1)
      eb <- makeAnnouncedEb n
      (addedTxs, missingTx : missingTxs) <- pure . splitAt k $ ebTxs eb
      st <- expectInitSuccess eb >>= \st0 -> foldM expectSnocSuccess st0 addedTxs
      finalizeEbReBuilder st
        `shouldBe` Left (EbReBuilderMissingTxsError $ hashAnnotated <$> missingTx :| missingTxs)
  where
    -- Submits a block with the transactions that rbTxs submits, announcing the endorser block
    -- on top of them. Returns that endorser block, whose transactions are valid on
    -- the resulting state but not yet applied.
    forgeAndAnnounce ::
      ImpTestM era () -> ImpTestM era (EndorserBlock era) -> ImpTestM era (EndorserBlock era)
    forgeAndAnnounce rbTxs mkEb = do
      tickToCurSlot
      (eb, _) <-
        expectRightExpr =<< withTxsInBlockModifiedAfterEither (announce <$> mkEb) Nothing rbTxs
      pure eb
      where
        announce eb =
          (eb, ebReferencesAnnouncementBlockHeaderL .~ SJust (mkEbReferencesAnnouncement eb))

    trySnoc ::
      EbReBuilderState era ->
      Either (ValidatedTx era) (Tx TopTx era) ->
      ImpTestM era (EbReBuilderResult era)
    trySnoc st validatedOrTx = do
      globals <- gets (^. impGlobalsL)
      pure $ snocTxEbReBuilder globals st validatedOrTx

    expectSnocSuccess :: EbReBuilderState era -> Tx TopTx era -> ImpTestM era (EbReBuilderState era)
    expectSnocSuccess st = expectSnocSuccessOf st . Right

    expectValidatedSnocSuccess ::
      EbReBuilderState era -> ValidatedTx era -> ImpTestM era (EbReBuilderState era)
    expectValidatedSnocSuccess st = expectSnocSuccessOf st . Left

    expectSnocSuccessOf ::
      EbReBuilderState era ->
      Either (ValidatedTx era) (Tx TopTx era) ->
      ImpTestM era (EbReBuilderState era)
    expectSnocSuccessOf st validatedOrTx =
      trySnoc st validatedOrTx >>= \case
        EbReBuilderSuccess st' _ -> pure st'
        EbReBuilderError err _ -> assertFailure $ "Expected success, got:\n" <> show err
        EbReBuilderTxError ix err ->
          assertFailure $
            "Expected success, got a LEDGER failure at " <> show ix <> ":\n" <> show err

    expectSnocError ::
      EbReBuilderState era -> Tx TopTx era -> EbReBuilderError era -> ImpTestM era ()
    expectSnocError st tx expected =
      trySnoc st (Right tx) >>= \case
        EbReBuilderError err _ -> err `shouldBe` expected
        EbReBuilderSuccess _ _ -> assertFailure $ "Expected " <> show expected <> ", got success"
        EbReBuilderTxError ix err ->
          assertFailure $
            "Expected " <> show expected <> ", got a LEDGER failure at " <> show ix <> ":\n" <> show err

    expectSnocTxError :: EbReBuilderState era -> Tx TopTx era -> ImpTestM era Int
    expectSnocTxError st tx =
      trySnoc st (Right tx) >>= \case
        EbReBuilderTxError ix _ -> pure ix
        EbReBuilderSuccess _ _ -> assertFailure "Expected a LEDGER failure, got success"
        EbReBuilderError err _ -> assertFailure $ "Expected a LEDGER failure, got:\n" <> show err

    expectInitSuccess :: EndorserBlock era -> ImpTestM era (EbReBuilderState era)
    expectInitSuccess eb = initEbReBuilder eb >>= expectRight

    expectInitError :: EndorserBlock era -> EbReBuilderInitError era -> ImpTestM era ()
    expectInitError eb expected =
      initEbReBuilder eb >>= expectLeft >>= (`shouldBe` expected)

    initEbReBuilder eb = do
      nes <- getsNES id
      pure $ mkInitEbReBuilderState nes (eb ^. referencesEndorserBlockL)

    -- Turns the transactions into `ValidatedTx`s the way consensus would, with `applyTx`, each on
    -- top of the ones before it. Nothing is applied.
    validateTxsInSequence :: [Tx TopTx era] -> ImpTestM era [ValidatedTx era]
    validateTxsInSequence txs =
      simulateThenRestore . withNoFixup . forM txs $ \tx -> do
        (_, validatedTx) <- expectRight =<< tryApplyMempoolTx tx
        validatedTx <$ submitTx_ tx

    makeAnnouncedEb :: Int -> ImpTestM era (EndorserBlock era)
    makeAnnouncedEb = forgeAndAnnounce (pure ()) . makeSimpleEndorserBlock

    ebTxs :: EndorserBlock era -> [Tx TopTx era]
    ebTxs eb = toList . unEbTransactions $ eb ^. transactionsEndorserBlockL

    -- A transaction that is valid on the current state, without being applied to it. Its fresh
    -- output makes it different from every other transaction, so no endorser block references it.
    makeUnreferencedTx :: ImpTestM era (Tx TopTx era)
    makeUnreferencedTx = simulateThenRestore $ do
      txOut <- freshTxOutWithCoin $ Coin 10_000_000
      submitTx $ mkBasicTx $ mkBasicTxBody & outputsTxBodyL .~ [txOut]

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Imp.EbSpec (spec) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Block (
  EbReferencesAnnouncement (..),
  ebReferencesAnnouncementHashL,
  ebReferencesAnnouncementSizeL,
  slotNoBlockHeaderL,
 )
import Cardano.Ledger.Dijkstra (
  DijkstraApplyBlock (..),
  InvalidEndorserBlockReferences (..),
  applyEndorserBlockNoValidation,
 )
import Cardano.Ledger.Dijkstra.Block.Endorser (EbTransactions (..), EraEndorserBlock (..))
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
import Cardano.Ledger.Shelley.LedgerState (
  esLStateL,
  lsLastEbAnnouncementL,
  nesEsL,
  nesLastTickSlotNoL,
 )
import Cardano.Ledger.Shelley.Scripts (pattern RequireSignature)
import Cardano.Ledger.State (CanGetUTxO (..), EbAnnouncement (..))
import Control.Exception (evaluate)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (gets)
import Control.State.Transition.Extended (SingEP (..), ValidationPolicy (..))
import Data.Foldable (toList)
import Data.Word (Word32)
import Lens.Micro (Lens', (%~), (&), (.~), (^.))
import Test.Cardano.Ledger.BlockHeader (TestBlockHeader)
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Plutus.Examples (alwaysSucceedsWithDatum)

spec ::
  forall era.
  DijkstraEraImp era =>
  SpecWith (ImpInit (LedgerSpec era))
spec = describe "EB" $ do
  describe "Applying EB" $ do
    let
      makeSimpleEndorserBlock n =
        makeEndorserBlockFrom . replicateM_ n . submitTx_ $ mkBasicTx mkBasicTxBody

      genSimpleEb = choose (1, 100) >>= makeSimpleEndorserBlock

      -- An RB with a few transactions, announcing an EB built on top of them
      forgeAndAnnounceSimpleEbWith mkAnnouncement = do
        nRbTxs <- choose (0, 10)
        forgeRbAnnouncingEndorserBlockWith
          mkAnnouncement
          (replicateM_ nRbTxs $ submitAnyTx_ (mkBasicTx mkBasicTxBody))
          genSimpleEb

      forgeAndAnnounceSimpleEb = forgeAndAnnounceSimpleEbWith mkEbReferencesAnnouncement

      ebRefsSize eb = originalBytesSize32 $ eb ^. referencesEndorserBlockL

      applyEbWithoutValidation eb = do
        globals <- gets (^. impGlobalsL)
        nes <- getsNES id
        pure $ applyEndorserBlockNoValidation @TestBlockHeader @era globals nes eb

      expectNoValidationToThrow eb expected = do
        nesWithoutValidation <- applyEbWithoutValidation eb
        liftIO $
          evaluate nesWithoutValidation
            `shouldThrow` \(err :: InvalidEndorserBlockReferences era) ->
              case err of
                InvalidEndorserBlockReferences failures _ -> fmap (injectFailure @"EB") failures == expected

      expectSameStateWithoutValidation eb = do
        nes <- getsNES id
        globals <- gets (^. impGlobalsL)
        let (validatedNes, failures, _) =
              applyEndorserBlock @TestBlockHeader @era EPDiscard ValidateAll globals nes eb
        failures `shouldBeExpr` []
        applyEndorserBlockNoValidation @TestBlockHeader @era globals nes eb
          `shouldBeExpr` validatedNes

      injectEbFailure :: InjectRuleFailure "EB" t era => t era -> EraRuleFailure "EB" era
      injectEbFailure = injectFailure

      ebRefsHash eb = hashAnnotated $ eb ^. referencesEndorserBlockL

      announcementHashMismatch eb announcedHash =
        injectEbFailure $
          EbAnnouncementHashMismatch
            Mismatch {mismatchSupplied = ebRefsHash eb, mismatchExpected = announcedHash}

      announcementSizeMismatch eb announcedSize =
        injectEbFailure $
          EbAnnouncementSizeMismatch
            Mismatch
              { mismatchSupplied = fromIntegral @Word32 @Int $ ebRefsSize eb
              , mismatchExpected = fromIntegral @Word32 @Int announcedSize
              }

      referencesSizeTooBig eb maxEbRefsSize =
        injectEbFailure $
          EbReferencesSizeTooBig
            Mismatch
              { mismatchSupplied = ebRefsSize eb
              , mismatchExpected = maxEbRefsSize
              }

      endorsedTxs eb = toList . unEbTransactions $ eb ^. transactionsEndorserBlockL

      txsSizeTooBig txsSize maxTxsSize =
        injectEbFailure $
          EbTxsSizeTooBig Mismatch {mismatchSupplied = txsSize, mismatchExpected = maxTxsSize}

      expectEbLimit ::
        EndorserBlock era ->
        Lens' (PParams era) a ->
        a ->
        a ->
        EraRuleFailure "EB" era ->
        ImpTestM era ()
      expectEbLimit eb limitL exactLimit lowerLimit failure = do
        modifyPParams $ limitL .~ exactLimit
        expectSameStateWithoutValidation eb
        modifyPParams $ limitL .~ lowerLimit
        impAnn "Submit EB" $ submitFailingEndorserBlock eb [failure]

    it "Succeeds when EB is announced" $ do
      (eb, _) <- forgeAndAnnounceSimpleEb
      impAnn "Submit EB" $ submitEndorserBlock eb
      fmap ebIsApplied
        <$> getsNES (nesEsL . esLStateL . lsLastEbAnnouncementL)
          `shouldReturn` SJust True
    it "Produces the same state with and without validation" $ do
      (eb, _) <- forgeAndAnnounceSimpleEb
      expectSameStateWithoutValidation eb
    it "Fails when the EB is not announced" $ do
      eb <- genSimpleEb
      impAnn "Submit EB" $
        submitFailingEndorserBlock eb [injectFailure $ EbWasNotAnnounced $ ebRefsHash eb]
    it "Fails when the EB announcement has a different hash" $ do
      wrongHash <- arbitrary
      (eb, _) <-
        forgeAndAnnounceSimpleEbWith $
          (ebReferencesAnnouncementHashL .~ wrongHash) . mkEbReferencesAnnouncement
      impAnn "Submit EB" $ submitFailingEndorserBlock eb [announcementHashMismatch eb wrongHash]
    it "Fails when the EB announcement has a different size" $ do
      (eb, _) <-
        forgeAndAnnounceSimpleEbWith $
          (ebReferencesAnnouncementSizeL %~ (+ 1)) . mkEbReferencesAnnouncement
      let wrongSize = ebReferencesAnnouncementSize (mkEbReferencesAnnouncement eb) + 1
      impAnn "Submit EB" $ submitFailingEndorserBlock eb [announcementSizeMismatch eb wrongSize]
    it "Fails when the EB is applied at a slot after the announcing block" $ do
      (eb, rb) <- forgeAndAnnounceSimpleEb
      passTick
      tickToCurSlot
      laterSlot <- getsNES nesLastTickSlotNoL
      impAnn "Submit EB" $
        submitFailingEndorserBlock
          eb
          [ injectFailure $
              EbAnnouncementSlotMismatch
                Mismatch
                  { mismatchSupplied = laterSlot
                  , mismatchExpected = rb ^. slotNoBlockHeaderL
                  }
          ]
    it "Succeeds when the EB references are exactly at the size limit" $ do
      (eb, _) <- forgeAndAnnounceSimpleEb
      let maxEbRefsSize = ebRefsSize eb
      modifyPParams $ ppMaxEndorserBlockReferencesSizeL .~ maxEbRefsSize
      expectSameStateWithoutValidation eb
    it "Fails when the EB references exceed the size limit" $ do
      (eb, _) <- forgeAndAnnounceSimpleEb
      let maxEbRefsSize = ebRefsSize eb - 1
      modifyPParams $ ppMaxEndorserBlockReferencesSizeL .~ maxEbRefsSize
      impAnn "Submit EB" $ submitFailingEndorserBlock eb [referencesSizeTooBig eb maxEbRefsSize]
    it "Errors without validation when the EB was not announced" $ do
      eb <- genSimpleEb
      expectNoValidationToThrow eb [injectFailure $ EbWasNotAnnounced $ ebRefsHash eb]
    it "Errors without validation with every failure of the EB references, ignoring the slot" $ do
      wrongHash <- arbitrary
      (eb, _) <-
        forgeAndAnnounceSimpleEbWith $
          (ebReferencesAnnouncementHashL .~ wrongHash)
            . (ebReferencesAnnouncementSizeL %~ (+ 1))
            . mkEbReferencesAnnouncement
      let maxEbRefsSize = ebRefsSize eb - 1
          announcedSize = ebReferencesAnnouncementSize (mkEbReferencesAnnouncement eb) + 1
      modifyPParams $ ppMaxEndorserBlockReferencesSizeL .~ maxEbRefsSize
      passTick
      tickToCurSlot
      expectNoValidationToThrow
        eb
        [ referencesSizeTooBig eb maxEbRefsSize
        , announcementHashMismatch eb wrongHash
        , announcementSizeMismatch eb announcedSize
        ]
    it "Fails when the EB is applied again" $ do
      (eb, _) <- forgeAndAnnounceSimpleEb
      impAnn "Submit EB" $ submitEndorserBlock eb
      let alreadyApplied = injectEbFailure $ EbAlreadyApplied $ ebRefsHash eb
      impAnn "Submit EB again" $ submitFailingEndorserBlock eb [alreadyApplied]
      expectNoValidationToThrow eb [alreadyApplied]
    it "Enforces the transactions size limit of an EB" $ do
      (eb, _) <- forgeRbAnnouncingEndorserBlock (pure ()) $ choose (2, 10) >>= makeSimpleEndorserBlock
      let txsSizes = originalBytesSize32 <$> endorsedTxs eb
          runningTxsSizes = scanl1 (+) txsSizes
          exactLimit = sum txsSizes
      subLimit <- choose (1, exactLimit - 1)
      firstExceeding : _ <- pure $ dropWhile (<= subLimit) runningTxsSizes
      expectEbLimit eb ppMaxEndorserBlockTxsSizeL exactLimit subLimit $
        txsSizeTooBig firstExceeding subLimit
    it "Enforces the execution units limit of an EB on memory and on steps" $ do
      let alwaysSucceedsHash = hashPlutusScript $ alwaysSucceedsWithDatum SPlutusV3
      nEbTxs <- choose (2, 5)
      txIns <- replicateM nEbTxs $ produceScript alwaysSucceedsHash
      (eb, _) <- forgeRbAnnouncingEndorserBlock (pure ()) . makeEndorserBlockFrom $ forM_ txIns $ \txIn ->
        submitTx_ $ mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]
      let ebExUnits@(ExUnits mem steps) = foldMap getTotalExUnits $ endorsedTxs eb
          exactLimit = OrdExUnits ebExUnits
      forM_ @[] [ExUnits (mem + 1) (steps - 1), ExUnits (mem - 1) (steps + 1)] $ \exUnits -> do
        let insufficientLimit = OrdExUnits exUnits
        expectEbLimit eb ppMaxEndorserBlockExUnitsL exactLimit insufficientLimit $
          injectEbFailure $
            EbExUnitsTooBig
              Mismatch {mismatchSupplied = exactLimit, mismatchExpected = insufficientLimit}
    it "Enforces the reference scripts size limit of an EB" $ do
      script <- RequireSignature @era <$> freshKeyHash
      refScriptTxIn <- produceRefScript $ fromNativeScript script
      nEbTxs <- choose (2, 10)
      (eb, _) <-
        forgeRbAnnouncingEndorserBlock (pure ()) . makeEndorserBlockFrom . replicateM_ nEbTxs . submitTx_ $
          mkBasicTx mkBasicTxBody & bodyTxL . referenceInputsTxBodyL .~ [refScriptTxIn]
      let refScriptsSize = nEbTxs * originalBytesSize script
      exactLimit <- integralToBounded @Int @Word32 refScriptsSize
      expectEbLimit eb ppMaxRefScriptSizePerEndorserBlockL exactLimit (exactLimit - 1) $
        injectEbFailure $
          EbRefScriptsSizeTooBig
            Mismatch {mismatchSupplied = refScriptsSize, mismatchExpected = refScriptsSize - 1}
    it "Stops at the first transaction that exceeds a limit of an EB, only with validation" $ do
      (eb, _) <- forgeRbAnnouncingEndorserBlock (pure ()) $ choose (2, 10) >>= makeSimpleEndorserBlock
      firstTx : _ <- pure $ endorsedTxs eb
      firstTxSize <- integralToBounded @Int @Word32 $ originalBytesSize firstTx
      allTxsUTxO <- (^. utxoG) <$> applyEbWithoutValidation eb
      modifyPParams $ ppMaxEndorserBlockTxsSizeL .~ 0
      impAnn "Submit EB" $ submitFailingEndorserBlock eb [txsSizeTooBig firstTxSize 0]
      zeroLimitUTxO <- (^. utxoG) <$> applyEbWithoutValidation eb
      impAnn "Apply EB without validation, ignoring the limit" $
        zeroLimitUTxO `shouldBeExpr` allTxsUTxO

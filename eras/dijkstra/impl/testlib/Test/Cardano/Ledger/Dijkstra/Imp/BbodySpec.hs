{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Test.Cardano.Ledger.Dijkstra.Imp.BbodySpec (spec) where

import Cardano.Crypto.Leios (LeiosCert)
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Block (
  BlockHeaderVersionInfo (..),
  blockBody,
  blockBodyContainsLeiosCertBlockHeaderL,
  blockBodyHashBlockHeaderL,
  blockHeaderHashBlockHeaderG,
  ebReferencesAnnouncementBlockHeaderL,
  prevNonceBlockHeaderL,
  slotNoBlockHeaderL,
  versionInfoBlockHeaderL,
 )
import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra.Block.Endorser (EraEndorserBlock (..))
import Cardano.Ledger.Dijkstra.BlockBody (DijkstraEraBlockBody (..))
import Cardano.Ledger.Dijkstra.Rules (DijkstraBbodyPredFailure (..))
import Cardano.Ledger.Shelley.LedgerState (esLStateL, lsLastEbAnnouncementL, nesEsL)
import Cardano.Ledger.State (EbAnnouncement (..))
import Lens.Micro ((%~), (.~), (^.))
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common

spec ::
  forall era.
  ( DijkstraEraImp era
  , HashAnnotated (Tx TopTx era) EraIndependentTx
  ) =>
  SpecWith (ImpInit (LedgerSpec era))
spec = describe "BBODY" $ do
  it "PerasCertValidationFailed" $ do
    protVer <- getProtVer
    perasCert <- arbitrary
    withTxsInModifiedFailingBlockM
      (modifyBlockBody protVer $ perasCertBlockBodyL .~ SJust perasCert)
      (submitAnyTx_ $ mkBasicTx mkBasicTxBody)
      $ \block ->
        pure
          [ injectFailure $
              PerasCertValidationFailed perasCert $
                block ^. prevNonceBlockHeaderL
          ]

  it "HeaderProtVerTooLow" $ do
    ProtVer curMajor _ <- getProtVer
    withTxsInModifiedFailingBlockM
      ( versionInfoBlockHeaderL
          %~ \versionInfo ->
            versionInfo
              { bhviHighestSupportedMajorVersion =
                  pred $ bhviHighestSupportedMajorVersion versionInfo
              }
      )
      (submitAnyTx_ $ mkBasicTx mkBasicTxBody)
      $ \block ->
        pure
          [ injectFailure $
              HeaderProtVerTooLow
                Mismatch
                  { mismatchSupplied =
                      bhviHighestSupportedMajorVersion $ block ^. versionInfoBlockHeaderL
                  , mismatchExpected = getVersion32 curMajor
                  }
          ]

  describe "EB announcement" $ do
    let
      announceEb ebRefsAnn = ebReferencesAnnouncementBlockHeaderL .~ SJust ebRefsAnn
      expectLastEbAnnouncement block ebRefsAnn =
        getsNES (nesEsL . esLStateL . lsLastEbAnnouncementL)
          `shouldReturn` SJust
            EbAnnouncement
              { ebAnnouncement = ebRefsAnn
              , ebAnnouncementSlotNo = block ^. slotNoBlockHeaderL
              , ebAnnouncedInBlockHeader = block ^. blockHeaderHashBlockHeaderG
              , ebIsApplied = False
              }

    it "Records the announcement made in the block header" $ do
      ebRefsAnn <- arbitrary
      block <- withTxsInModifiedBlock (announceEb ebRefsAnn) (pure ())
      expectLastEbAnnouncement block ebRefsAnn

    it "Replaces it with a newer announcement" $ do
      ebRefsAnn1 <- arbitrary
      _ <- withTxsInModifiedBlock (announceEb ebRefsAnn1) (pure ())
      passTick
      ebRefsAnn2 <- arbitrary
      block2 <- withTxsInModifiedBlock (announceEb ebRefsAnn2) (pure ())
      expectLastEbAnnouncement block2 ebRefsAnn2

    it "Clears it when a later block announces nothing" $ do
      ebRefsAnn <- arbitrary
      block <- withTxsInModifiedBlock (announceEb ebRefsAnn) (pure ())
      expectLastEbAnnouncement block ebRefsAnn
      passTick
      withTxsInBlock_ (pure ())
      getsNES (nesEsL . esLStateL . lsLastEbAnnouncementL) `shouldReturn` SNothing

    it "Records the announcement of a block that certifies an EB" $ do
      (eb, cert) <- announceCertifiableEb
      submitEndorserBlock eb
      replicateM_ 14 passTick
      protVer <- getProtVer
      ebRefsAnn <- arbitrary
      block <-
        withTxsInModifiedBlock
          ( announceEb ebRefsAnn
              . (blockBodyContainsLeiosCertBlockHeaderL .~ True)
              . modifyBlockBody protVer (leiosCertBlockBodyL .~ SJust cert)
          )
          (pure ())
      expectLastEbAnnouncement block ebRefsAnn

  describe "LeiosCertBlockHeaderFlagMismatch" $ do
    it "Block header claims that block body has a certificate" $ do
      (eb, _cert) <- announceCertifiableEb
      submitEndorserBlock eb
      replicateM_ 14 passTick
      protVer <- getProtVer
      withTxsInModifiedFailingBlockM
        ( (blockBodyContainsLeiosCertBlockHeaderL .~ True)
            . modifyBlockBody protVer (leiosCertBlockBodyL .~ SNothing)
        )
        (pure ())
        $ \_ -> pure [injectFailure $ LeiosCertBlockHeaderFlagMismatch $ Mismatch False True]

    it "Block body contains a certificate, while the block header claims it does not" $ do
      (eb, cert) <- announceCertifiableEb
      submitEndorserBlock eb
      replicateM_ 14 passTick
      protVer <- getProtVer
      withTxsInModifiedFailingBlockM
        ( (blockBodyContainsLeiosCertBlockHeaderL .~ False)
            . modifyBlockBody protVer (leiosCertBlockBodyL .~ SJust cert)
        )
        (pure ())
        $ \_ -> pure [injectFailure $ LeiosCertBlockHeaderFlagMismatch $ Mismatch True False]

  it "LeiosCertBlockBodyHasTxs" $ do
    protVer <- getProtVer
    (eb, leiosCert) <- announceCertifiableEb
    submitEndorserBlock eb
    withTxsInModifiedFailingBlockM
      ( (blockBodyContainsLeiosCertBlockHeaderL .~ True)
          . modifyBlockBody protVer (leiosCertBlockBodyL .~ SJust leiosCert)
      )
      (submitAnyTx_ $ mkBasicTx mkBasicTxBody)
      $ \_ -> pure [injectFailure LeiosCertBlockBodyHasTxs]

  it "LeiosCertWithoutEbAnnouncement" $ do
    leiosCert <- arbitrary
    submitFailingBlockWithLeiosCert leiosCert [injectFailure LeiosCertWithoutEbAnnouncement]

  it "LeiosCertEbNotApplied" $ do
    (_, cert) <- announceCertifiableEb
    replicateM_ 14 passTick
    submitFailingBlockWithLeiosCert cert [injectFailure LeiosCertEbNotApplied]

  it "Cannot certify the same EB twice" $ do
    (eb, cert) <- announceCertifiableEb
    submitEndorserBlock eb
    replicateM_ 14 passTick
    submitBlockWithLeiosCert cert
    passTick
    submitFailingBlockWithLeiosCert cert [injectFailure LeiosCertWithoutEbAnnouncement]

  it "Skips LEDGERS when the block is already invalid" $ do
    protVer <- getProtVer
    badHash <- arbitrary
    withTxsInModifiedFailingBlockM
      ( (blockBodyHashBlockHeaderL .~ badHash)
          . modifyBlockBody protVer (txSeqBlockBodyL %~ \txs -> txs <> txs)
      )
      (submitTx_ $ mkBasicTx mkBasicTxBody)
      $ \block ->
        pure
          [ injectFailure $
              InvalidBodyHashBBODY
                Mismatch
                  { mismatchSupplied = hashBlockBody $ blockBody block
                  , mismatchExpected = badHash
                  }
          ]

-- | Seats a Leios committee, announces an EB and certifies it with enough votes for the quorum.
-- The certificate can be included 14 slots later.
announceCertifiableEb ::
  ( HasCallStack
  , DijkstraEraImp era
  , HashAnnotated (Tx TopTx era) EraIndependentTx
  ) =>
  ImpTestM era (EndorserBlock era, LeiosCert)
announceCertifiableEb = do
  signKeys <- setupLeiosCommittee 4
  eb <- makeEndorserBlock []
  block <- announceEndorserBlock eb
  cert <- mkLeiosCert (take 3 signKeys) $ block ^. blockHeaderHashBlockHeaderG
  pure (eb, cert)

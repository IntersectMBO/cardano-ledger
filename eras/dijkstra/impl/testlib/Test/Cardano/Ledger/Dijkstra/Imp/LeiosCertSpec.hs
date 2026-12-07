{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Test.Cardano.Ledger.Dijkstra.Imp.LeiosCertSpec (spec) where

import Cardano.Crypto.DSIGN
import Cardano.Crypto.Hash.Class
import Cardano.Crypto.Leios
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Block
import Cardano.Ledger.Coin
import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra.PParams
import Cardano.Ledger.Dijkstra.Rules
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.State
import Lens.Micro
import Test.Cardano.Ledger.BlockHeader
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common

spec ::
  forall era.
  ( DijkstraEraImp era
  , HashAnnotated (Tx TopTx era) EraIndependentTx
  ) =>
  SpecWith (ImpInit (LedgerSpec era))
spec = describe "LEIOSCERT" $ do
  it "Certifies the EB announced by the preceding block" $ do
    signKeys <- setupLeiosCommittee 4
    announcingBlock <- announceEb
    cert <- mkLeiosCert (take 3 signKeys) $ announcingBlock ^. blockHeaderHashBlockHeaderG
    replicateM_ 14 passTick
    submitBlockWithLeiosCert cert

  it "LeiosCertTooEarly" $ do
    signKeys <- setupLeiosCommittee 4
    announcingBlock <- announceEb
    cert <- mkLeiosCert (take 3 signKeys) $ announcingBlock ^. blockHeaderHashBlockHeaderG
    let announcementSlot = announcingBlock ^. slotNoBlockHeaderL
    replicateM_ 13 passTick
    submitFailingBlockWithLeiosCert
      cert
      [injectFailure $ LeiosCertTooEarly (Mismatch (announcementSlot + 13) (announcementSlot + 14))]
    passTick
    submitBlockWithLeiosCert cert

  it "Rounds the certification delay up to whole slots" $ do
    signKeys <- setupLeiosCommittee 4
    modifyPParams $ ppLeiosDiffusionPeriodLengthL .~ Milliseconds32 7_001
    announcingBlock <- announceEb
    cert <- mkLeiosCert (take 3 signKeys) $ announcingBlock ^. blockHeaderHashBlockHeaderG
    let announcementSlot = announcingBlock ^. slotNoBlockHeaderL
    replicateM_ 14 passTick
    submitFailingBlockWithLeiosCert
      cert
      [injectFailure $ LeiosCertTooEarly (Mismatch (announcementSlot + 14) (announcementSlot + 15))]
    passTick
    submitBlockWithLeiosCert cert

  it "LeiosCertAnnouncedInPreviousEpoch" $ do
    signKeys <- setupLeiosCommittee 4
    announcingBlock <- announceEb
    cert <- mkLeiosCert (take 3 signKeys) $ announcingBlock ^. blockHeaderHashBlockHeaderG
    announcementEpoch <- getsNES nesELL
    passEpoch
    currentEpoch <- getsNES nesELL
    submitFailingBlockWithLeiosCert
      cert
      [injectFailure $ LeiosCertAnnouncedInPreviousEpoch (Mismatch currentEpoch announcementEpoch)]

  it "LeiosCertInsufficientWeight" $ do
    signKeys <- setupLeiosCommittee 4
    announcingBlock <- announceEb
    cert <- mkLeiosCert (take 2 signKeys) $ announcingBlock ^. blockHeaderHashBlockHeaderG
    replicateM_ 14 passTick
    submitFailingBlockWithLeiosCert
      cert
      [injectFailure $ LeiosCertInsufficientWeight (Mismatch (1 / 2) (3 / 4))]

  it "LeiosCertInvalidSignature" $ do
    signKeys <- setupLeiosCommittee 4
    _ <- announceEb
    otherHeaderHash <- arbitrary
    cert <- mkLeiosCert (take 3 signKeys) otherHeaderHash
    replicateM_ 14 passTick
    submitFailingBlockWithLeiosCert cert [injectFailure LeiosCertInvalidSignature]

  it "LeiosCertSignersWithoutKey" $ do
    -- a pool that registers no BLS key is seated without one
    _ <- setupPoolWithStake $ Coin 1_000_000_000
    passNEpochs 2
    announcingBlock <- announceEb
    committee <- getsNES $ nesEsL . esSnapshotsL . ssStakeSetL . ssLeiosCommitteeL
    signKey <- arbitrary
    let msg = hashToBytes . extractHash $ announcingBlock ^. blockHeaderHashBlockHeaderG
    cert <-
      expectRightDeep $
        aggregateLeiosCert committee [(LeiosSeatId 0, signDSIGN leiosSignContext msg signKey)]
    replicateM_ 14 passTick
    submitFailingBlockWithLeiosCert cert [injectFailure $ LeiosCertSignersWithoutKey [0]]

announceEb ::
  ( HasCallStack
  , DijkstraEraImp era
  , HashAnnotated (Tx TopTx era) EraIndependentTx
  ) =>
  ImpTestM era (Block TestBlockHeader era)
announceEb = do
  eb <- makeEndorserBlock []
  block <- announceEndorserBlock eb
  submitEndorserBlock eb
  pure block

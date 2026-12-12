{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}
#if __GLASGOW_HASKELL__ >= 910
-- See https://gitlab.haskell.org/ghc/ghc/-/issues/27342
{-# OPTIONS_GHC -fno-spec-eval #-}
#endif

module Cardano.Ledger.Dijkstra.Rules.Bbody (
  BBODY,
  BbodyEnv (..),
  DijkstraBbodyPredFailure (..),
  conwayToDijkstraBbodyPredFailure,
) where

import Cardano.Crypto.Leios (LeiosCert)
import qualified Cardano.Ledger.Allegra.Rules as Allegra
import Cardano.Ledger.Alonzo.PParams (AlonzoEraPParams)
import qualified Cardano.Ledger.Alonzo.Rules as Alonzo
import Cardano.Ledger.Alonzo.Tx (AlonzoEraTx)
import Cardano.Ledger.Alonzo.TxWits (AlonzoEraTxWits (..))
import qualified Cardano.Ledger.Babbage.Rules as Babbage
import Cardano.Ledger.BaseTypes (
  Mismatch (..),
  Nonce,
  Relation (..),
  ShelleyBase,
  StrictMaybe (..),
  getVersion32,
  isSJust,
  pvMajor,
 )
import Cardano.Ledger.Binary (DecCBOR (..), EncCBOR (..))
import Cardano.Ledger.Binary.Coders (Decode (..), Encode (..), decode, encode, (!>), (<!))
import Cardano.Ledger.Block (
  Block (..),
  BlockHeaderVersionInfo (..),
  EraBlockHeader (..),
  LeiosBbodySignal (..),
  LeiosEraBlockHeader (..),
 )
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra.BlockBody (
  DijkstraEraBlockBody (..),
  PerasCert,
  PerasKey (..),
  validatePerasCert,
 )
import Cardano.Ledger.Dijkstra.Era (
  BBODY,
  DijkstraEra,
 )
import Cardano.Ledger.Dijkstra.PParams (
  DijkstraEraPParams,
  ppLeiosAnnouncementPeriodLengthL,
  ppLeiosDiffusionPeriodLengthL,
  ppLeiosQuorumStakeThresholdL,
  ppLeiosVotePeriodLengthL,
 )
import Cardano.Ledger.Dijkstra.Rules.Gov (DijkstraGovPredFailure)
import Cardano.Ledger.Dijkstra.Rules.GovCert (DijkstraGovCertPredFailure)
import Cardano.Ledger.Dijkstra.Rules.Ledger (DijkstraLedgerPredFailure)
import Cardano.Ledger.Dijkstra.Rules.Ledgers ()
import Cardano.Ledger.Dijkstra.Rules.LeiosCert (
  DijkstraLeiosCertPredFailure,
  LEIOSCERT,
  LeiosCertEnv (..),
 )
import Cardano.Ledger.Dijkstra.Rules.Utxo (DijkstraUtxoPredFailure)
import Cardano.Ledger.Dijkstra.Rules.Utxow (DijkstraUtxowPredFailure)
import Cardano.Ledger.Shelley.API (incrBlocks)
import Cardano.Ledger.Shelley.LedgerState (LedgerState (..), lsLastEbAnnouncementL)
import qualified Cardano.Ledger.Shelley.Rules as Shelley
import Cardano.Ledger.Shelley.State
import Cardano.Ledger.Slot (slotToEpochBoundary)
import Control.DeepSeq (NFData)
import Control.State.Transition
import Data.Foldable (for_)
import Data.Functor ((<&>))
import Data.Sequence (Seq)
import Data.Sequence.Strict (fromStrict)
import Data.Void (absurd)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Lens.Micro ((&), (.~), (^.))

data BbodyEnv era = BbodyEnv
  { bbePParams :: PParams era
  , bbeChainAccountState :: ChainAccountState
  , bbeLeiosCommittee :: LeiosCommittee
  }

data DijkstraBbodyPredFailure era
  = WrongBlockBodySizeBBODY (Mismatch RelEQ Int)
  | InvalidBodyHashBBODY (Mismatch RelEQ (Hash HASH EraIndependentBlockBody))
  | -- | LEDGERS rule subtransition Failures
    LedgersFailure (PredicateFailure (EraRule "LEDGERS" era))
  | PerasCertValidationFailed PerasCert Nonce
  | HeaderProtVerTooLow (Mismatch RelGTEQ Word32)
  | LeiosCertBlockHeaderFlagMismatch (Mismatch RelEQ Bool)
  | LeiosCertBlockBodyHasTxs
  | LeiosCertFailure (PredicateFailure (EraRule "LEIOSCERT" era))
  | LeiosCertWithoutEbAnnouncement
  | LeiosCertEbNotApplied
  deriving (Generic)

instance
  ( NFData (PredicateFailure (EraRule "LEDGERS" era))
  , NFData (PredicateFailure (EraRule "LEIOSCERT" era))
  ) =>
  NFData (DijkstraBbodyPredFailure era)

deriving instance
  ( Era era
  , Show (PredicateFailure (EraRule "LEDGERS" era))
  , Show (PredicateFailure (EraRule "LEIOSCERT" era))
  ) =>
  Show (DijkstraBbodyPredFailure era)

deriving instance
  ( Era era
  , Eq (PredicateFailure (EraRule "LEDGERS" era))
  , Eq (PredicateFailure (EraRule "LEIOSCERT" era))
  ) =>
  Eq (DijkstraBbodyPredFailure era)

deriving instance
  ( Era era
  , Ord (PredicateFailure (EraRule "LEDGERS" era))
  , Ord (PredicateFailure (EraRule "LEIOSCERT" era))
  ) =>
  Ord (DijkstraBbodyPredFailure era)

instance
  ( Era era
  , EncCBOR (PredicateFailure (EraRule "LEDGERS" era))
  , EncCBOR (PredicateFailure (EraRule "LEIOSCERT" era))
  ) =>
  EncCBOR (DijkstraBbodyPredFailure era)
  where
  encCBOR =
    encode . \case
      WrongBlockBodySizeBBODY mm -> Sum WrongBlockBodySizeBBODY 0 !> To mm
      InvalidBodyHashBBODY mm -> Sum (InvalidBodyHashBBODY @era) 1 !> To mm
      LedgersFailure x -> Sum (LedgersFailure @era) 2 !> To x
      PerasCertValidationFailed cert nonce ->
        Sum PerasCertValidationFailed 3 !> To cert !> To nonce
      HeaderProtVerTooLow mm -> Sum HeaderProtVerTooLow 4 !> To mm
      LeiosCertBlockHeaderFlagMismatch mm -> Sum LeiosCertBlockHeaderFlagMismatch 5 !> To mm
      LeiosCertBlockBodyHasTxs -> Sum LeiosCertBlockBodyHasTxs 6
      LeiosCertFailure f -> Sum (LeiosCertFailure @era) 7 !> To f
      LeiosCertWithoutEbAnnouncement -> Sum LeiosCertWithoutEbAnnouncement 8
      LeiosCertEbNotApplied -> Sum LeiosCertEbNotApplied 9

instance
  ( Era era
  , DecCBOR (PredicateFailure (EraRule "LEDGERS" era))
  , DecCBOR (PredicateFailure (EraRule "LEIOSCERT" era))
  ) =>
  DecCBOR (DijkstraBbodyPredFailure era)
  where
  decCBOR = decode . Summands "DijkstraBbodyPred" $ \case
    0 -> SumD WrongBlockBodySizeBBODY <! From
    1 -> SumD InvalidBodyHashBBODY <! From
    2 -> SumD LedgersFailure <! From
    3 -> SumD PerasCertValidationFailed <! From <! From
    4 -> SumD HeaderProtVerTooLow <! From
    5 -> SumD LeiosCertBlockHeaderFlagMismatch <! From
    6 -> SumD LeiosCertBlockBodyHasTxs
    7 -> SumD LeiosCertFailure <! From
    8 -> SumD LeiosCertWithoutEbAnnouncement
    9 -> SumD LeiosCertEbNotApplied
    n -> Invalid n

type instance EraRuleFailure "BBODY" DijkstraEra = DijkstraBbodyPredFailure DijkstraEra

type instance EraRuleEvent "BBODY" DijkstraEra = Alonzo.AlonzoBbodyEvent DijkstraEra

instance InjectRuleFailure "BBODY" DijkstraBbodyPredFailure DijkstraEra

instance InjectRuleFailure "BBODY" DijkstraLeiosCertPredFailure DijkstraEra where
  injectFailure = LeiosCertFailure

instance InjectRuleFailure "BBODY" Conway.ConwayBbodyPredFailure DijkstraEra where
  injectFailure = conwayToDijkstraBbodyPredFailure

instance InjectRuleFailure "BBODY" Alonzo.AlonzoBbodyPredFailure DijkstraEra where
  injectFailure = conwayToDijkstraBbodyPredFailure . Conway.alonzoToConwayBbodyPredFailure

instance InjectRuleFailure "BBODY" Shelley.ShelleyBbodyPredFailure DijkstraEra where
  injectFailure = conwayToDijkstraBbodyPredFailure . Conway.shelleyToConwayBbodyPredFailure

instance InjectRuleFailure "BBODY" Conway.ConwayLedgersPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure . Conway.shelleyToConwayBbodyPredFailure . Shelley.LedgersFailure

instance InjectRuleFailure "BBODY" DijkstraLedgerPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" DijkstraUtxowPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Babbage.BabbageUtxowPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Alonzo.AlonzoUtxowPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Shelley.ShelleyUtxowPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" DijkstraUtxoPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Babbage.BabbageUtxoPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Alonzo.AlonzoUtxoPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Alonzo.AlonzoUtxosPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Conway.ConwayUtxosPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Shelley.ShelleyUtxoPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Allegra.AllegraUtxoPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Conway.ConwayCertsPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Conway.ConwayCertPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Conway.ConwayDelegPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Shelley.ShelleyPoolPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" DijkstraGovCertPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" Conway.ConwayGovPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance InjectRuleFailure "BBODY" DijkstraGovPredFailure DijkstraEra where
  injectFailure =
    conwayToDijkstraBbodyPredFailure
      . Conway.shelleyToConwayBbodyPredFailure
      . Shelley.LedgersFailure
      . injectFailure

instance
  ( Embed (EraRule "LEDGERS" era) (EraRule "BBODY" era)
  , Environment (EraRule "LEDGERS" era) ~ Shelley.ShelleyLedgersEnv era
  , State (EraRule "LEDGERS" era) ~ LedgerState era
  , Signal (EraRule "LEDGERS" era) ~ Seq (Tx TopTx era)
  , AlonzoEraTxWits era
  , EraBlockBody era
  , AlonzoEraPParams era
  , InjectRuleFailure "BBODY" DijkstraBbodyPredFailure era
  , InjectRuleFailure "BBODY" Shelley.ShelleyBbodyPredFailure era
  , EraRule "BBODY" era ~ BBODY era
  , AlonzoEraTx era
  , DijkstraEraPParams era
  , Embed (EraRule "LEIOSCERT" era) (EraRule "BBODY" era)
  , Environment (EraRule "LEIOSCERT" era) ~ LeiosCertEnv
  , State (EraRule "LEIOSCERT" era) ~ ()
  , Signal (EraRule "LEIOSCERT" era) ~ LeiosCert
  , DijkstraEraBlockBody era
  ) =>
  STS (BBODY era)
  where
  type State (BBODY era) = Shelley.ShelleyBbodyState era

  type Signal (BBODY era) = LeiosBbodySignal era

  type Environment (BBODY era) = BbodyEnv era

  type BaseM (BBODY era) = ShelleyBase

  type PredicateFailure (BBODY era) = DijkstraBbodyPredFailure era

  type Event (BBODY era) = Alonzo.AlonzoBbodyEvent era

  initialRules = []
  transitionRules = [dijkstraBbodyTransition @era]

dijkstraBbodyTransition ::
  forall era.
  ( Signal (EraRule "BBODY" era) ~ LeiosBbodySignal era
  , State (EraRule "BBODY" era) ~ Shelley.ShelleyBbodyState era
  , State (EraRule "LEDGERS" era) ~ LedgerState era
  , Environment (EraRule "LEDGERS" era) ~ Shelley.ShelleyLedgersEnv era
  , Environment (EraRule "BBODY" era) ~ BbodyEnv era
  , InjectRuleFailure "BBODY" DijkstraBbodyPredFailure era
  , DijkstraEraBlockBody era
  , InjectRuleFailure "BBODY" Shelley.ShelleyBbodyPredFailure era
  , STS (EraRule "BBODY" era)
  , Signal (EraRule "LEDGERS" era) ~ Seq (Tx TopTx era)
  , BaseM (EraRule "BBODY" era) ~ ShelleyBase
  , AlonzoEraTx era
  , Embed (EraRule "LEDGERS" era) (EraRule "BBODY" era)
  , DijkstraEraPParams era
  , Embed (EraRule "LEIOSCERT" era) (EraRule "BBODY" era)
  , Environment (EraRule "LEIOSCERT" era) ~ LeiosCertEnv
  , State (EraRule "LEIOSCERT" era) ~ ()
  , Signal (EraRule "LEIOSCERT" era) ~ LeiosCert
  ) =>
  TransitionRule (EraRule "BBODY" era)
dijkstraBbodyTransition = do
  TRC
    ( BbodyEnv pp account leiosCommittee
      , Shelley.BbodyState ls blocksMade
      , LeiosBbodySignal block@Block {blockBody}
      ) <-
    judgmentContext

  Shelley.validateBlockBodySize block (pp ^. ppProtocolVersionL)

  Shelley.validateBlockBodyHash block

  let curProtVerMajor = getVersion32 . pvMajor $ pp ^. ppProtocolVersionL
      BlockHeaderVersionInfo {bhviHighestSupportedMajorVersion} = block ^. versionInfoBlockHeaderL
  bhviHighestSupportedMajorVersion
    >= curProtVerMajor
      ?! injectFailure
        ( HeaderProtVerTooLow $
            Mismatch
              { mismatchSupplied = bhviHighestSupportedMajorVersion
              , mismatchExpected = curProtVerMajor
              }
        )

  let bhSlot = block ^. slotNoBlockHeaderL
      txs = blockBody ^. txSeqBlockBodyL
  case blockBody ^. perasCertBlockBodyL of
    SNothing -> pure ()
    SJust cert ->
      let nonce = block ^. prevNonceBlockHeaderL
       in validatePerasCert nonce PerasKey cert ?! injectFailure (PerasCertValidationFailed cert nonce)

  (block ^. blockBodyContainsLeiosCertBlockHeaderL == isSJust (blockBody ^. leiosCertBlockBodyL))
    ?! injectFailure
      ( LeiosCertBlockHeaderFlagMismatch
          ( Mismatch
              { mismatchSupplied = isSJust (blockBody ^. leiosCertBlockBodyL)
              , mismatchExpected = block ^. blockBodyContainsLeiosCertBlockHeaderL
              }
          )
      )

  for_ (blockBody ^. leiosCertBlockBodyL) $ \leiosCert -> do
    isSJust (ls ^. lsLastEbAnnouncementL) ?! injectFailure LeiosCertWithoutEbAnnouncement
    null txs ?! injectFailure LeiosCertBlockBodyHasTxs

    for_ (ls ^. lsLastEbAnnouncementL) $ \EbAnnouncement {ebAnnouncementSlotNo, ebAnnouncedInBlockHeader, ebIsApplied} -> do
      ebIsApplied ?! injectFailure LeiosCertEbNotApplied

      whenFailureFree $
        trans @(EraRule "LEIOSCERT" era) $
          TRC
            ( LeiosCertEnv
                { lseCurrentSlotNo = bhSlot
                , lseAnnouncementSlotNo = ebAnnouncementSlotNo
                , lseAnnouncedInBlockHeader = ebAnnouncedInBlockHeader
                , lseLeiosCommittee = leiosCommittee
                , lseThreshold = pp ^. ppLeiosQuorumStakeThresholdL
                , lseAnnouncementPeriodLength = pp ^. ppLeiosAnnouncementPeriodLengthL
                , lseVotePeriodLength = pp ^. ppLeiosVotePeriodLengthL
                , lseDiffusionPeriodLength = pp ^. ppLeiosDiffusionPeriodLengthL
                }
            , ()
            , leiosCert
            )

  (firstSlot, curEpoch) <- liftSTS $ slotToEpochBoundary bhSlot
  ls' <-
    whenFailureFreeDefault ls $
      trans @(EraRule "LEDGERS" era) $
        TRC
          ( Shelley.LedgersEnv bhSlot curEpoch pp account
          , ls
          , fromStrict txs
          )

  -- Record the EB announced in this block's header, if any. A block that announces nothing
  -- removes any prior announcement.
  let ls'' =
        ls'
          & lsLastEbAnnouncementL
            .~ ( (block ^. ebReferencesAnnouncementBlockHeaderL) <&> \ebRefsAnn ->
                   EbAnnouncement
                     { ebAnnouncement = ebRefsAnn
                     , ebAnnouncementSlotNo = bhSlot
                     , ebAnnouncedInBlockHeader = block ^. blockHeaderHashBlockHeaderG
                     , ebIsApplied = False
                     }
               )

  pure $ Shelley.BbodyState ls'' $ incrBlocks block firstSlot (pp ^. ppDG) blocksMade

conwayToDijkstraBbodyPredFailure ::
  forall era. Conway.ConwayBbodyPredFailure era -> DijkstraBbodyPredFailure era
conwayToDijkstraBbodyPredFailure = \case
  Conway.WrongBlockBodySizeBBODY mm -> WrongBlockBodySizeBBODY mm
  Conway.InvalidBodyHashBBODY mm -> InvalidBodyHashBBODY mm
  Conway.LedgersFailure f -> LedgersFailure f
  Conway.HeaderProtVerTooHigh {} -> error "Impossible: HeaderProtVerTooHigh cannot be triggered in Dijkstra era"

instance
  ( BaseM (Conway.LEDGERS era) ~ ShelleyBase
  , Conway.LEDGERS era ~ EraRule "LEDGERS" era
  , STS (Conway.LEDGERS era)
  ) =>
  Embed (Conway.LEDGERS era) (BBODY era)
  where
  wrapFailed = LedgersFailure
  wrapEvent = Alonzo.ShelleyInAlonzoEvent . Shelley.LedgersEvent

instance
  ( Era era
  , PredicateFailure (EraRule "LEIOSCERT" era) ~ DijkstraLeiosCertPredFailure era
  ) =>
  Embed (LEIOSCERT era) (BBODY era)
  where
  wrapFailed = LeiosCertFailure
  wrapEvent = absurd

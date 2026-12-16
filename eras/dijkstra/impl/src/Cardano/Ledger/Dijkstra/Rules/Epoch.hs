{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Dijkstra.Rules.Epoch () where

import Cardano.Ledger.BaseTypes (ProtVer, ShelleyBase)
import Cardano.Ledger.Conway.Core
import Cardano.Ledger.Conway.Governance (
  ConwayEraGov (..),
  ConwayGovState,
  EnactState (..),
  RatifyEnv (..),
  RatifySignal (..),
  RatifyState (..),
  RunConwayRatify,
  cgsCommitteeL,
  cgsConstitutionL,
  cgsCurPParamsL,
  cgsFuturePParamsL,
  cgsPrevPParamsL,
  cgsProposalsL,
  epochStateDRepPulsingStateL,
  extractDRepPulsingState,
  proposalsApplyEnactment,
  proposalsGovStateL,
  setFreshDRepPulsingState,
 )
import Cardano.Ledger.Conway.Rules (
  ConwayEpochEvent (..),
  ConwayNewEpochEvent (EpochEvent),
  NEWEPOCH,
  RATIFY,
  applyEnactedWithdrawals,
  returnProposalDeposits,
  updateCommitteeState,
  updateNumDormantEpochs,
 )
import Cardano.Ledger.Conway.State
import Cardano.Ledger.Dijkstra.Era (EPOCH, HARDFORK, POOLREAP, POOLUPDATE, SNAP)
import Cardano.Ledger.Dijkstra.PParams (DijkstraEraPParams)
import Cardano.Ledger.Dijkstra.Rules.HardFork (DijkstraHardForkEvent)
import Cardano.Ledger.Dijkstra.Rules.PoolReap ()
import Cardano.Ledger.Dijkstra.Rules.PoolUpdate ()
import Cardano.Ledger.Dijkstra.Rules.Snap ()
import Cardano.Ledger.Shelley.LedgerState (
  EpochState (..),
  curPParamsEpochStateL,
  esLStateL,
  esSnapshotsL,
  lsCertStateL,
  lsUTxOStateL,
  prevPParamsEpochStateL,
  totalObligation,
  utxosDepositedL,
  utxosDonationL,
  utxosGovStateL,
 )
import Cardano.Ledger.Shelley.Rewards ()
import qualified Cardano.Ledger.Shelley.Rules as Shelley
import Cardano.Ledger.Slot (EpochNo)
import Cardano.Ledger.Val (zero)
import Control.State.Transition (
  Embed (..),
  STS (..),
  TRC (..),
  TransitionRule,
  judgmentContext,
  liftSTS,
  tellEvent,
  trans,
 )
import Data.Foldable (fold)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Void (Void, absurd)
import Lens.Micro ((%~), (&), (.~), (<>~), (^.))

instance
  ( EraTxOut era
  , RunConwayRatify era
  , ConwayEraCertState era
  , ConwayEraGov era
  , EraStake era
  , EraCertState era
  , Embed (EraRule "SNAP" era) (EPOCH era)
  , Environment (EraRule "SNAP" era) ~ Shelley.SnapEnv era
  , State (EraRule "SNAP" era) ~ SnapShots era
  , Signal (EraRule "SNAP" era) ~ EpochNo
  , Embed (EraRule "POOLREAP" era) (EPOCH era)
  , Environment (EraRule "POOLREAP" era) ~ ()
  , State (EraRule "POOLREAP" era) ~ Shelley.ShelleyPoolreapState era
  , Signal (EraRule "POOLREAP" era) ~ EpochNo
  , Embed (EraRule "POOLUPDATE" era) (EPOCH era)
  , Environment (EraRule "POOLUPDATE" era) ~ ()
  , State (EraRule "POOLUPDATE" era) ~ PState era
  , Signal (EraRule "POOLUPDATE" era) ~ EpochNo
  , Embed (EraRule "RATIFY" era) (EPOCH era)
  , Environment (EraRule "RATIFY" era) ~ RatifyEnv era
  , GovState era ~ ConwayGovState era
  , State (EraRule "RATIFY" era) ~ RatifyState era
  , Signal (EraRule "RATIFY" era) ~ RatifySignal era
  , Embed (EraRule "HARDFORK" era) (EPOCH era)
  , Environment (EraRule "HARDFORK" era) ~ ()
  , State (EraRule "HARDFORK" era) ~ EpochState era
  , Signal (EraRule "HARDFORK" era) ~ ProtVer
  ) =>
  STS (EPOCH era)
  where
  type State (EPOCH era) = EpochState era
  type Signal (EPOCH era) = EpochNo
  type Environment (EPOCH era) = ()
  type BaseM (EPOCH era) = ShelleyBase
  type PredicateFailure (EPOCH era) = Void
  type Event (EPOCH era) = ConwayEpochEvent era
  transitionRules = [epochTransition]

epochTransition ::
  forall era.
  ( RunConwayRatify era
  , ConwayEraCertState era
  , EraTxOut era
  , Environment (EraRule "SNAP" era) ~ Shelley.SnapEnv era
  , State (EraRule "SNAP" era) ~ SnapShots era
  , Signal (EraRule "SNAP" era) ~ EpochNo
  , Embed (EraRule "SNAP" era) (EPOCH era)
  , Embed (EraRule "POOLREAP" era) (EPOCH era)
  , Environment (EraRule "POOLREAP" era) ~ ()
  , State (EraRule "POOLREAP" era) ~ Shelley.ShelleyPoolreapState era
  , Signal (EraRule "POOLREAP" era) ~ EpochNo
  , Embed (EraRule "POOLUPDATE" era) (EPOCH era)
  , Environment (EraRule "POOLUPDATE" era) ~ ()
  , State (EraRule "POOLUPDATE" era) ~ PState era
  , Signal (EraRule "POOLUPDATE" era) ~ EpochNo
  , Embed (EraRule "RATIFY" era) (EPOCH era)
  , Environment (EraRule "RATIFY" era) ~ RatifyEnv era
  , State (EraRule "RATIFY" era) ~ RatifyState era
  , GovState era ~ ConwayGovState era
  , Signal (EraRule "RATIFY" era) ~ RatifySignal era
  , ConwayEraGov era
  , Embed (EraRule "HARDFORK" era) (EPOCH era)
  , Environment (EraRule "HARDFORK" era) ~ ()
  , State (EraRule "HARDFORK" era) ~ EpochState era
  , Signal (EraRule "HARDFORK" era) ~ ProtVer
  ) =>
  TransitionRule (EPOCH era)
epochTransition = do
  let
    reapPools currentEpochNo epochState = do
      Shelley.PoolreapState utxoState chainAccountState certState <-
        trans @(EraRule "POOLREAP" era) $
          TRC
            ( ()
            , Shelley.PoolreapState
                (epochState ^. esLStateL . lsUTxOStateL)
                (epochState ^. chainAccountStateL)
                (epochState ^. esLStateL . lsCertStateL)
            , currentEpochNo
            )
      pure $
        epochState
          & chainAccountStateL .~ chainAccountState
          & esLStateL . lsUTxOStateL .~ utxoState
          & esLStateL . lsCertStateL .~ certState

    applyRatifyState currentEpochNo epochState = do
      let
        ratifyState@RatifyState {rsEnactState, rsEnacted, rsExpired} =
          extractDRepPulsingState $ epochState ^. epochStateDRepPulsingStateL
        utxoState = epochState ^. esLStateL . lsUTxOStateL
        govState = utxoState ^. utxosGovStateL
        certState = epochState ^. esLStateL . lsCertStateL
        (chainAccountState, dState, EnactState {ensCommittee, ensConstitution}) =
          applyEnactedWithdrawals (epochState ^. chainAccountStateL) (certState ^. certDStateL) rsEnactState
        (proposals, enactedActions, removedDueToEnactment, expiredActions) =
          proposalsApplyEnactment rsEnacted rsExpired $ govState ^. proposalsGovStateL
        (accounts, unclaimed) =
          returnProposalDeposits
            (Map.unions [expiredActions, enactedActions, removedDueToEnactment])
            (dState ^. accountsL)
        ratifiedGovState =
          govState
            & cgsProposalsL .~ proposals
            & cgsCommitteeL .~ ensCommittee
            & cgsConstitutionL .~ ensConstitution
            & cgsCurPParamsL .~ nextEpochPParams govState
            & cgsPrevPParamsL .~ (govState ^. curPParamsGovStateL)
            & cgsFuturePParamsL .~ PotentialPParamsUpdate Nothing
        ratifiedCertState =
          mkConwayCertState
            ( updateNumDormantEpochs currentEpochNo proposals (certState ^. certVStateL)
                & vsCommitteeStateL %~ updateCommitteeState (ratifiedGovState ^. cgsCommitteeL)
            )
            (certState ^. certPStateL)
            (dState & accountsL .~ accounts)

      tellEvent $
        GovInfoEvent
          (Set.fromList $ Map.elems enactedActions)
          (Set.fromList $ Map.elems removedDueToEnactment)
          (Set.fromList $ Map.elems expiredActions)
          unclaimed
      tellEvent $ EpochBoundaryRatifyState ratifyState
      pure $
        epochState
          & chainAccountStateL
            .~ (chainAccountState & casTreasuryL <>~ (utxoState ^. utxosDonationL <> fold unclaimed))
          & esLStateL . lsCertStateL .~ ratifiedCertState
          & esLStateL . lsUTxOStateL
            .~ ( utxoState
                   & utxosDepositedL .~ totalObligation ratifiedCertState ratifiedGovState
                   & utxosDonationL .~ zero
                   & utxosGovStateL .~ ratifiedGovState
               )

    hardFork epochState =
      let protocolVersion = epochState ^. curPParamsEpochStateL . ppProtocolVersionL
       in if protocolVersion /= epochState ^. prevPParamsEpochStateL . ppProtocolVersionL
            then trans @(EraRule "HARDFORK" era) $ TRC ((), epochState, protocolVersion)
            else pure epochState

    rotateSnapshots currentEpochNo epochState = do
      snapshots <-
        trans @(EraRule "SNAP" era) $
          TRC
            ( Shelley.SnapEnv (epochState ^. esLStateL) (epochState ^. curPParamsEpochStateL)
            , epochState ^. esSnapshotsL
            , currentEpochNo
            )
      liftSTS $
        setFreshDRepPulsingState currentEpochNo (msStakePoolDistr (ssStakeMark snapshots)) $
          epochState & esSnapshotsL .~ snapshots

    -- Stake pools adopt their future parameters only after the mark snapshot
    -- is taken, which gives their delegators an entire epoch to respond to
    -- the changes, as the Shelley specification promises.
    updatePools currentEpochNo =
      esLStateL . lsCertStateL . certPStateL $ \pState ->
        trans @(EraRule "POOLUPDATE" era) $ TRC ((), pState, currentEpochNo)

  TRC ((), epochState, currentEpochNo) <- judgmentContext
  reapPools currentEpochNo epochState
    >>= applyRatifyState currentEpochNo
    >>= hardFork
    >>= rotateSnapshots currentEpochNo
    >>= updatePools currentEpochNo

instance
  ( Era era
  , STS (POOLREAP era)
  , Event (EraRule "POOLREAP" era) ~ Shelley.ShelleyPoolreapEvent era
  ) =>
  Embed (POOLREAP era) (EPOCH era)
  where
  wrapFailed = \case {}
  wrapEvent = PoolReapEvent

instance
  ( Era era
  , STS (POOLUPDATE era)
  ) =>
  Embed (POOLUPDATE era) (EPOCH era)
  where
  wrapFailed = \case {}
  wrapEvent = absurd

instance
  ( EraTxOut era
  , EraStake era
  , EraCertState era
  , DijkstraEraPParams era
  , Event (EraRule "SNAP" era) ~ Shelley.SnapEvent era
  ) =>
  Embed (SNAP era) (EPOCH era)
  where
  wrapFailed = \case {}
  wrapEvent = SnapEvent

instance
  ( EraGov era
  , PredicateFailure (RATIFY era) ~ Void
  , STS (RATIFY era)
  , BaseM (RATIFY era) ~ ShelleyBase
  , Event (RATIFY era) ~ Void
  ) =>
  Embed (RATIFY era) (EPOCH era)
  where
  wrapFailed = absurd
  wrapEvent = absurd

instance
  ( EraGov era
  , PredicateFailure (HARDFORK era) ~ Void
  , STS (HARDFORK era)
  , BaseM (HARDFORK era) ~ ShelleyBase
  , Event (EraRule "HARDFORK" era) ~ DijkstraHardForkEvent era
  ) =>
  Embed (HARDFORK era) (EPOCH era)
  where
  wrapFailed = absurd
  wrapEvent = HardForkEvent

instance
  ( STS (EPOCH era)
  , Event (EraRule "EPOCH" era) ~ ConwayEpochEvent era
  ) =>
  Embed (EPOCH era) (NEWEPOCH era)
  where
  wrapFailed = \case {}
  wrapEvent = EpochEvent

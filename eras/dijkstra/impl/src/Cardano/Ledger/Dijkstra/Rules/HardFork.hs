{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Dijkstra.Rules.HardFork (
  HARDFORK,
  DijkstraHardForkEvent (..),
) where

import Cardano.Ledger.BaseTypes (ProtVer, ShelleyBase)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Era (HARDFORK)
import Cardano.Ledger.Shelley.LedgerState (EpochState)
import Cardano.Ledger.State (EraCertState, EraStake)
import Control.DeepSeq (NFData)
import Control.State.Transition (
  STS (..),
  TRC (..),
  TransitionRule,
  judgmentContext,
  tellEvent,
 )
import Data.Void (Void)
import GHC.Generics (Generic)

newtype DijkstraHardForkEvent era = DijkstraHardForkEvent ProtVer
  deriving (Generic, Eq)
  deriving newtype (NFData)

instance (EraGov era, EraStake era, EraCertState era) => STS (HARDFORK era) where
  type State (HARDFORK era) = EpochState era
  type Signal (HARDFORK era) = ProtVer
  type Environment (HARDFORK era) = ()
  type BaseM (HARDFORK era) = ShelleyBase
  type PredicateFailure (HARDFORK era) = Void
  type Event (HARDFORK era) = DijkstraHardForkEvent era

  transitionRules = [hardForkTransition]

hardForkTransition :: TransitionRule (HARDFORK era)
hardForkTransition = do
  TRC ((), epochState, newPv) <- judgmentContext
  tellEvent $ DijkstraHardForkEvent newPv
  pure epochState

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Conformance.Dijkstra.ExecSpecRule.NewEpoch () where

import Cardano.Ledger.BaseTypes (Globals (networkId), Network)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Control.State.Transition.Extended (TRC (..))
import GHC.Generics (Generic)
import Lens.Micro (to)
import Lens.Micro.Mtl (use)
import qualified MAlonzo.Code.Ledger.Dijkstra.Foreign.API as Agda
import Test.Cardano.Ledger.Common (NFData, ToExpr (..))
import Test.Cardano.Ledger.Conformance.Dijkstra.SpecTranslate ()
import Test.Cardano.Ledger.Conformance.ExecSpecRule (
  ExecSpecRule (..),
  ExecSpecTopLevelRule (..),
  SpecTRC (..),
 )
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  SpecTranslate (..),
  askSpecTransM,
  unComputationResult_,
  withCtxSpecTransM,
  withSpecTransM,
 )
import Test.Cardano.Ledger.Dijkstra.ImpTest (impGlobalsL)

newtype DijkstraNewEpochExecContext era
  = DijkstraNewEpochExecContext
  {dneecNetworkId :: Network}
  deriving (Generic)

instance NFData (DijkstraNewEpochExecContext era)

instance ToExpr (DijkstraNewEpochExecContext era)

instance ExecSpecRule "NEWEPOCH" DijkstraEra where
  type TranslateContext "NEWEPOCH" DijkstraEra = DijkstraNewEpochExecContext DijkstraEra

  translateInputs (TRC (env, st, sig)) = do
    DijkstraNewEpochExecContext {..} <- askSpecTransM
    agdaEnv <- withCtxSpecTransM () $ toSpecRep env
    agdaSt <- withCtxSpecTransM dneecNetworkId $ toSpecRep st
    agdaSig <- withCtxSpecTransM () $ toSpecRep sig
    pure $ SpecTRC agdaEnv agdaSt agdaSig

  translateOutput _ = withSpecTransM dneecNetworkId . toSpecRep

  runAgdaRule _ (SpecTRC env st sig) = unComputationResult_ $ Agda.newEpochStep env st sig

instance ExecSpecTopLevelRule "NEWEPOCH" DijkstraEra where
  mkRuleTranslateContext _ = do
    netId <- use (impGlobalsL . to networkId)
    pure DijkstraNewEpochExecContext {dneecNetworkId = netId}

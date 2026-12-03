{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Conformance.Conway.ExecSpecRule.NewEpoch () where

import Cardano.Ledger.Conway (ConwayEra)
import qualified MAlonzo.Code.Ledger.Conway.Foreign.API as Agda
import Test.Cardano.Ledger.Conformance.Conway.SpecTranslate ()
import Test.Cardano.Ledger.Conformance.ExecSpecRule (
  ExecSpecRule (..),
  ExecSpecTopLevelRule (..),
  SpecTRC (..),
 )
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  unComputationResult_,
 )
import Test.Cardano.Ledger.Conway.ImpTest ()

instance ExecSpecRule "NEWEPOCH" ConwayEra where
  runAgdaRuleWithDebug _ (SpecTRC env st sig) = unComputationResult_ $ Agda.newEpochStep env st sig

instance ExecSpecTopLevelRule "NEWEPOCH" ConwayEra

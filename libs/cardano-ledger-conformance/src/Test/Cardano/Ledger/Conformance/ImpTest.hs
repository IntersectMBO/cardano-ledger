{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Conformance.ImpTest (withImpInitConformance) where

import Cardano.Ledger.BaseTypes (Version)
import Cardano.Ledger.Core (EraRule)
import Control.State.Transition.Extended (STS (..))
import Test.Cardano.Ledger.Conformance.ExecSpecRule.Core
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Shelley.ImpTest (
  ImpInit,
  LedgerSpec,
  enableImpInitRunningInConformance,
  modifyImpInitPostEpochBoundaryHook,
  modifyImpInitPostSubmitTxHook,
  modifyImpInitProtVer,
 )

withImpInitConformance ::
  forall era.
  ( ExecSpecTopLevelRule "NEWEPOCH" era
  , ExecSpecTopLevelRule "LEDGER" era
  , ToExpr (Event (EraRule "NEWEPOCH" era))
  ) =>
  Version ->
  SpecWith (ImpInit (LedgerSpec era)) ->
  Spec
withImpInitConformance protVer =
  withImpInit @(LedgerSpec era)
    . modifyImpInitProtVer @era protVer
    . enableImpInitRunningInConformance
    . modifyImpInitPostSubmitTxHook submitTxConformanceHook
    . modifyImpInitPostEpochBoundaryHook epochBoundaryConformanceHook
  where
    submitTxConformanceHook globals trc =
      testConformance globals trc (mkRuleExecContext globals trc)

    epochBoundaryConformanceHook globals trc implRes =
      testConformance @"NEWEPOCH" @era globals trc (mkRuleExecContext globals trc) $ Right (implRes, [])

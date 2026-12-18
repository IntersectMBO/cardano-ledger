{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Conformance.Conway.ExecSpecRule.Deleg () where

import Cardano.Ledger.Conway
import Cardano.Ledger.Conway.Core
import Cardano.Ledger.Credential (Credential)
import Control.State.Transition.Extended (TRC (..))
import Data.Bifunctor (second)
import Data.Set (Set)
import qualified MAlonzo.Code.Ledger.Conway.Foreign.API as Agda
import Test.Cardano.Ledger.Conformance.Conway.SpecTranslate ()
import Test.Cardano.Ledger.Conformance.ExecSpecRule (
  ExecSpecRule (TranslateContext, runAgdaRule, translateInputs),
  SpecTRC (SpecTRC),
 )
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  SpecTranslate (toSpecRep),
  unComputationResult,
  withCtxSpecTransM,
 )
import Test.Cardano.Ledger.Conway.ImpTest ()

instance ExecSpecRule "DELEG" ConwayEra where
  -- The context is the set of all DRep delegatees in the transaction
  type TranslateContext "DELEG" ConwayEra = Set (Credential DRepRole)

  translateInputs (TRC (env, st, sig)) = do
    agdaEnv <- toSpecRep env
    agdaSt <- withCtxSpecTransM () $ toSpecRep st
    agdaSig <- withCtxSpecTransM () $ toSpecRep sig
    pure $ SpecTRC agdaEnv agdaSt agdaSig

  runAgdaRule _ (SpecTRC env (Agda.MkCertState dState pState vState) sig) =
    second
      (\dState' -> Agda.MkCertState dState' pState vState)
      . unComputationResult
      $ Agda.delegStep env dState sig

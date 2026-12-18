{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Test.Cardano.Ledger.Conformance.ExecSpecRule (
  ExecSpecRule (..),
  ExecSpecTopLevelRule (..),
  SpecTRC (..),
  runFromAgdaFunction,
) where

import Cardano.Ledger.BaseTypes (Globals, ShelleyBase)
import Cardano.Ledger.Core (EraRule)
import Control.State.Transition.Extended (STS (..), TRC (..))
import Data.Text (Text)
import GHC.Base (Symbol)
import GHC.Generics (Generic)
import GHC.TypeLits (KnownSymbol)
import qualified MAlonzo.Code.Ledger.Core.Foreign.API as Agda
import Prettyprinter
import Prettyprinter.Render.Terminal
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  SpecNormalize (..),
  SpecTransM,
  SpecTranslate (..),
  unComputationResult,
  withCtxSpecTransM,
 )
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Shelley.ImpTest (
  ImpTestM,
  ShelleyEraImp,
 )

data SpecTRC rule era = SpecTRC
  { strcEnvironment :: SpecEnvironment rule era
  , strcState :: SpecState rule era
  , strcSignal :: SpecSignal rule era
  }
  deriving (Generic)

deriving instance
  ( Eq (SpecEnvironment rule era)
  , Eq (SpecState rule era)
  , Eq (SpecSignal rule era)
  ) =>
  Eq (SpecTRC rule era)

instance
  ( NFData (SpecEnvironment rule era)
  , NFData (SpecState rule era)
  , NFData (SpecSignal rule era)
  ) =>
  NFData (SpecTRC rule era)

instance
  ( ToExpr (SpecEnvironment rule era)
  , ToExpr (SpecState rule era)
  , ToExpr (SpecSignal rule era)
  ) =>
  ToExpr (SpecTRC rule era)

class
  ( ShelleyEraImp era
  , STS (EraRule rule era)
  , BaseM (EraRule rule era) ~ ShelleyBase
  , KnownSymbol rule
  , NFData (SpecEnvironment rule era)
  , NFData (SpecState rule era)
  , NFData (SpecSignal rule era)
  , ToExpr (SpecEnvironment rule era)
  , ToExpr (SpecState rule era)
  , ToExpr (SpecSignal rule era)
  , NFData (Environment (EraRule rule era))
  , NFData (State (EraRule rule era))
  , NFData (Signal (EraRule rule era))
  , ToExpr (Environment (EraRule rule era))
  , ToExpr (State (EraRule rule era))
  , ToExpr (Signal (EraRule rule era))
  , Eq (SpecState rule era)
  , SpecNormalize (SpecState rule era)
  , NFData (TranslateContext rule era)
  , NFData (ExecContext rule era)
  , NFData (PredicateFailure (EraRule rule era))
  , NFData (SpecTRC rule era)
  , ToExpr (TranslateContext rule era)
  , ToExpr (ExecContext rule era)
  , ToExpr (PredicateFailure (EraRule rule era))
  ) =>
  ExecSpecRule (rule :: Symbol) era
  where
  type TranslateContext rule era
  type TranslateContext rule era = ()

  type SpecEnvironment rule era
  type SpecEnvironment rule era = SpecRep era (Environment (EraRule rule era))

  type SpecState rule era
  type SpecState rule era = SpecRep era (State (EraRule rule era))

  type SpecSignal rule era
  type SpecSignal rule era = SpecRep era (Signal (EraRule rule era))

  type ExecContext rule era
  type ExecContext rule era = ()

  runAgdaRule ::
    HasCallStack =>
    ExecContext rule era ->
    SpecTRC rule era ->
    Either Text (SpecState rule era)
  runAgdaRule ctx = fmap fst . runAgdaRuleWithDebug ctx

  runAgdaRuleWithDebug ::
    HasCallStack =>
    ExecContext rule era ->
    SpecTRC rule era ->
    Either Text (SpecState rule era, Text)
  runAgdaRuleWithDebug ctx = fmap (,"") . runAgdaRule ctx

  {-# MINIMAL runAgdaRule | runAgdaRuleWithDebug #-}

  translateInputs ::
    HasCallStack =>
    TRC (EraRule rule era) ->
    SpecTransM era (TranslateContext rule era) (SpecTRC rule era)
  default translateInputs ::
    ( SpecTranslate era (Environment (EraRule rule era))
    , SpecTranslate era (State (EraRule rule era))
    , SpecTranslate era (Signal (EraRule rule era))
    , SpecContext era (Environment (EraRule rule era)) ~ TranslateContext rule era
    , SpecContext era (State (EraRule rule era)) ~ TranslateContext rule era
    , SpecContext era (Signal (EraRule rule era)) ~ TranslateContext rule era
    , SpecRep era (Environment (EraRule rule era)) ~ SpecEnvironment rule era
    , SpecRep era (State (EraRule rule era)) ~ SpecState rule era
    , SpecRep era (Signal (EraRule rule era)) ~ SpecSignal rule era
    ) =>
    TRC (EraRule rule era) ->
    SpecTransM era (TranslateContext rule era) (SpecTRC rule era)
  translateInputs (TRC (env, st, sig)) = do
    SpecTRC <$> toSpecRep env <*> toSpecRep st <*> toSpecRep sig

  translateOutput ::
    TRC (EraRule rule era) ->
    State (EraRule rule era) ->
    SpecTransM era (TranslateContext rule era) (SpecState rule era)
  default translateOutput ::
    ( SpecTranslate era (State (EraRule rule era))
    , SpecContext era (State (EraRule rule era)) ~ ()
    , SpecRep era (State (EraRule rule era)) ~ SpecState rule era
    ) =>
    TRC (EraRule rule era) ->
    State (EraRule rule era) ->
    SpecTransM era (TranslateContext rule era) (SpecState rule era)
  translateOutput _ = withCtxSpecTransM () . toSpecRep

  extraInfo ::
    HasCallStack =>
    Globals ->
    TranslateContext rule era ->
    ExecContext rule era ->
    TRC (EraRule rule era) ->
    Either Text (State (EraRule rule era), [Event (EraRule rule era)]) ->
    Doc AnsiStyle
  extraInfo _ _ _ _ = mempty

class ExecSpecRule rule era => ExecSpecTopLevelRule rule era where
  mkRuleTranslateContext :: TRC (EraRule rule era) -> ImpTestM era (TranslateContext rule era)
  default mkRuleTranslateContext ::
    TranslateContext rule era ~ () =>
    TRC (EraRule rule era) -> ImpTestM era (TranslateContext rule era)
  mkRuleTranslateContext _ = return ()

  mkRuleExecContext :: TRC (EraRule rule era) -> ImpTestM era (ExecContext rule era)
  default mkRuleExecContext ::
    ExecContext rule era ~ () =>
    TRC (EraRule rule era) -> ImpTestM era (ExecContext rule era)
  mkRuleExecContext _ = return ()

runFromAgdaFunction ::
  ( SpecEnvironment rule era ->
    SpecState rule era ->
    SpecSignal rule era ->
    Agda.ComputationResult Text (SpecState rule era)
  ) ->
  SpecTRC rule era ->
  Either Text (SpecState rule era)
runFromAgdaFunction f (SpecTRC env st sig) = unComputationResult $ f env st sig

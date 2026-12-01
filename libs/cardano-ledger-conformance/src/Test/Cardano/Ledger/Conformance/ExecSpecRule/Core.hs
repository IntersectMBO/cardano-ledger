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

module Test.Cardano.Ledger.Conformance.ExecSpecRule.Core (
  ExecSpecRule (..),
  ExecSpecTopLevelRule (..),
  SpecTRC (..),
  testConformance,
  diffConformance,
  runFromAgdaFunction,
) where

import Cardano.Ledger.BaseTypes (Globals, ShelleyBase)
import Cardano.Ledger.Core (EraRule)
import Control.State.Transition.Extended (STS (..), TRC (..))
import Data.Bifunctor (Bifunctor (..))
import Data.List.NonEmpty (NonEmpty)
import Data.Proxy
import Data.Text (Text)
import qualified Data.Text as T
import Data.TreeDiff.Pretty (ansiWlExpr)
import GHC.Base (Symbol)
import GHC.Generics (Generic)
import GHC.TypeLits (KnownSymbol, symbolVal)
import Lens.Micro.Mtl (view, (.=))
import qualified MAlonzo.Code.Ledger.Core.Foreign.API as Agda
import Prettyprinter
import Prettyprinter.Render.Terminal
import Test.Cardano.Ledger.Binary.TreeDiff (Pretty (..), ansiWlPretty, ediff, ppEditExpr)
import Test.Cardano.Ledger.Conformance.SpecTranslate.Base (
  SpecNormalize (..),
  SpecTransM,
  SpecTranslate (..),
  runSpecTransM,
  unComputationResult,
  withCtxSpecTransM,
 )
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Shelley.ImpTest (
  ImpTestM,
  ShelleyEraImp,
  impAnn,
  impConformanceFailureL,
  iteExpectedConformanceFailureL,
  logDoc,
 )
import UnliftIO (evaluateDeep)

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
  , NFData (ExecContext rule era)
  , NFData (PredicateFailure (EraRule rule era))
  , NFData (SpecTRC rule era)
  , ToExpr (ExecContext rule era)
  , ToExpr (PredicateFailure (EraRule rule era))
  ) =>
  ExecSpecRule (rule :: Symbol) era
  where
  type ExecContext rule era
  type ExecContext rule era = ()

  type SpecEnvironment rule era
  type SpecEnvironment rule era = SpecRep era (Environment (EraRule rule era))

  type SpecState rule era
  type SpecState rule era = SpecRep era (State (EraRule rule era))

  type SpecSignal rule era
  type SpecSignal rule era = SpecRep era (Signal (EraRule rule era))

  runAgdaRule ::
    HasCallStack =>
    SpecTRC rule era ->
    Either Text (SpecState rule era)
  runAgdaRule = fmap fst . runAgdaRuleWithDebug

  runAgdaRuleWithDebug ::
    HasCallStack =>
    SpecTRC rule era ->
    Either Text (SpecState rule era, Text)
  runAgdaRuleWithDebug = fmap (,"") . runAgdaRule

  translateInputs ::
    HasCallStack =>
    TRC (EraRule rule era) ->
    SpecTransM era (ExecContext rule era) (SpecTRC rule era)
  default translateInputs ::
    ( SpecTranslate era (Environment (EraRule rule era))
    , SpecTranslate era (State (EraRule rule era))
    , SpecTranslate era (Signal (EraRule rule era))
    , SpecContext era (Environment (EraRule rule era)) ~ ExecContext rule era
    , SpecContext era (State (EraRule rule era)) ~ ExecContext rule era
    , SpecContext era (Signal (EraRule rule era)) ~ ExecContext rule era
    , SpecRep era (Environment (EraRule rule era)) ~ SpecEnvironment rule era
    , SpecRep era (State (EraRule rule era)) ~ SpecState rule era
    , SpecRep era (Signal (EraRule rule era)) ~ SpecSignal rule era
    ) =>
    TRC (EraRule rule era) ->
    SpecTransM era (ExecContext rule era) (SpecTRC rule era)
  translateInputs (TRC (env, st, sig)) = do
    SpecTRC <$> toSpecRep env <*> toSpecRep st <*> toSpecRep sig

  translateOutput ::
    TRC (EraRule rule era) ->
    State (EraRule rule era) ->
    SpecTransM era (ExecContext rule era) (SpecState rule era)
  default translateOutput ::
    ( SpecTranslate era (State (EraRule rule era))
    , SpecContext era (State (EraRule rule era)) ~ ()
    , SpecRep era (State (EraRule rule era)) ~ SpecState rule era
    ) =>
    TRC (EraRule rule era) ->
    State (EraRule rule era) ->
    SpecTransM era (ExecContext rule era) (SpecState rule era)
  translateOutput _ = withCtxSpecTransM () . toSpecRep

  extraInfo ::
    HasCallStack =>
    Globals ->
    ExecContext rule era ->
    TRC (EraRule rule era) ->
    Either Text (State (EraRule rule era), [Event (EraRule rule era)]) ->
    Doc AnsiStyle
  extraInfo _ _ _ _ = mempty

class ExecSpecRule rule era => ExecSpecTopLevelRule rule era where
  mkRuleExecContext :: Globals -> TRC (EraRule rule era) -> ExecContext rule era
  default mkRuleExecContext ::
    ExecContext rule era ~ () =>
    Globals -> TRC (EraRule rule era) -> ExecContext rule era
  mkRuleExecContext _ _ = ()

diffConformance :: ToExpr a => Either Text a -> Either Text a -> Doc AnsiStyle
diffConformance (Right implRes) (Right agdaRes) =
  ppEditExpr conformancePretty (ediff implRes agdaRes)
  where
    delColor = Red
    insColor = Magenta
    conformancePretty =
      ansiWlPretty
        { ppDel = annotate (color delColor) . parens . ("Impl: " <>)
        , ppIns = annotate (color insColor) . parens . ("Agda: " <>)
        }
diffConformance implRes agdaRes =
  let
    prettyRes True x = "Success):\n" <> annotate (colorDull White) (ansiWlExpr $ toExpr x)
    prettyRes False x = "Failure):\n" <> annotate (color Red) (ansiWlExpr $ toExpr x)
   in
    vsep
      [ "Impl ("
          <> nest
            2
            ( case implRes of
                Right x -> prettyRes True x
                Left x -> prettyRes False x
            )
      , "Agda ("
          <> nest
            2
            ( case agdaRes of
                Right x -> prettyRes True x
                Left x -> "Failure):\n" <> annotate (color Red) (pretty x)
            )
      ]

testConformance ::
  forall rule era.
  ( ExecSpecRule rule era
  , ToExpr (Event (EraRule rule era))
  ) =>
  Globals ->
  TRC (EraRule rule era) ->
  ExecContext rule era ->
  Either
    (NonEmpty (PredicateFailure (EraRule rule era)))
    (State (EraRule rule era), [Event (EraRule rule era)]) ->
  ImpTestM era ()
testConformance globals trc@(TRC (env, state, signal)) ctx impRuleResult = do
  impAnn ("Conformance hook (" <> symbolVal (Proxy @rule) <> ")") $ do
    logDoc "Translating inputs"
    case runSpecTransM ctx (translateInputs trc) of
      Left err -> do
        ecd <- view iteExpectedConformanceFailureL
        if ecd
          then impConformanceFailureL .= True
          else assertFailure $ "Failed translation with: " <> show err
      Right strc -> do
        specTRC@(SpecTRC specEnv specState specSignal) <- evaluateDeep strc

        logDoc "Evaluating Agda rule"
        agdaResponse' <-
          fmap (second $ first specNormalize) . evaluateDeep $ runAgdaRuleWithDebug @rule @era specTRC
        let
          agdaResponse = fmap fst agdaResponse'
          agdaDebug = either (const "") snd agdaResponse'
          impRuleResult' = bimap (T.pack . show) fst impRuleResult
          impResponse =
            bimap (T.pack . show) specNormalize . runSpecTransM @era ctx . translateOutput trc
              =<< impRuleResult'

        logDoc $
          vsep
            [ "Implementation"
            , hang 2 $
                vsep
                  [ "Environment"
                  , ansiExpr env
                  , "State"
                  , ansiExpr state
                  , "Signal"
                  , ansiExpr signal
                  , "Result"
                  , ansiExpr impRuleResult
                  ]
            , "Specification"
            , hang 2 $
                vsep
                  [ "Environment"
                  , ansiExpr specEnv
                  , "State"
                  , ansiExpr specState
                  , "Signal"
                  , ansiExpr specSignal
                  , "Result"
                  , ansiExpr agdaResponse
                  , "Debug"
                  , ansiExpr agdaDebug
                  , "Extra info:"
                  , extraInfo
                      @rule
                      @era
                      globals
                      ctx
                      (TRC (env, state, signal))
                      (first (T.pack . show) impRuleResult)
                  ]
            , "diffConformance:"
            , hang 2 $ diffConformance impResponse agdaResponse
            ]
        case (impResponse, agdaResponse) of
          (Right impRes, Right agdaRes)
            | impRes == agdaRes -> pure ()
          (Left _, Left _) -> pure ()
          _ -> do
            ecd <- view iteExpectedConformanceFailureL
            if ecd
              then
                impConformanceFailureL .= True
              else
                assertFailure "Conformance failure"

runFromAgdaFunction ::
  ( SpecEnvironment rule era ->
    SpecState rule era ->
    SpecSignal rule era ->
    Agda.ComputationResult Text (SpecState rule era)
  ) ->
  SpecTRC rule era ->
  Either Text (SpecState rule era)
runFromAgdaFunction f (SpecTRC env st sig) = unComputationResult $ f env st sig

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Conformance.ImpTest (withImpInitConformance, testConformance) where

import Cardano.Ledger.BaseTypes (Globals, Version)
import Cardano.Ledger.Core (EraRule)
import Control.State.Transition.Extended (STS (..), TRC (..))
import Data.Bifunctor (Bifunctor (..))
import Data.List.NonEmpty (NonEmpty)
import Data.Proxy
import Data.Text (Text)
import qualified Data.Text as T
import Data.TreeDiff.Pretty (ansiWlExpr)
import GHC.TypeLits (symbolVal)
import Lens.Micro.Mtl (view, (.=))
import Prettyprinter
import Prettyprinter.Render.Terminal
import Test.Cardano.Ledger.Binary.TreeDiff (Pretty (..), ansiWlPretty, ediff, ppEditExpr)
import Test.Cardano.Ledger.Conformance.ExecSpecRule
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  SpecNormalize (..),
  runSpecTransM,
 )
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Shelley.ImpTest (
  ImpInit,
  ImpTestM,
  LedgerSpec,
  enableImpInitRunningInConformance,
  impAnn,
  impConformanceFailureL,
  iteExpectedConformanceFailureL,
  logDoc,
  modifyImpInitPostEpochBoundaryHook,
  modifyImpInitPostSubmitTxHook,
  modifyImpInitProtVer,
 )
import UnliftIO (evaluateDeep)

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
  impAnn ("Conformance check (" <> symbolVal (Proxy @rule) <> ")") $ do
    logDoc "Translating inputs"
    case runSpecTransM ctx (translateInputs trc) of
      Left err -> failConformance $ "Failed to translate the inputs: " <> T.unpack err
      Right strc -> do
        specTRC@(SpecTRC specEnv specState specSignal) <- evaluateDeep strc

        logDoc "Evaluating Agda rule"
        agdaResponse' <-
          fmap (second $ first specNormalize) . evaluateDeep $ runAgdaRuleWithDebug @rule @era specTRC
        let
          agdaResponse = fmap fst agdaResponse'
          agdaDebug = either (const "") snd agdaResponse'

        logDoc $
          vsep
            [ "Context"
            , indent 2 $ ansiExpr ctx
            , "Implementation"
            , indent 2 $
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
            , indent 2 $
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
            ]
        logDoc "Translating the implementation output"
        case traverse (runSpecTransM @era ctx . translateOutput trc . fst) impRuleResult of
          Left err ->
            failConformance $ "Failed to translate the implementation output: " <> T.unpack err
          Right impTranslated -> do
            let impResponse = bimap (T.pack . show) specNormalize impTranslated
            logDoc $ vsep ["diffConformance:", indent 2 $ diffConformance impResponse agdaResponse]
            case (impResponse, agdaResponse) of
              (Right impRes, Right agdaRes)
                | impRes == agdaRes -> pure ()
              (Left _, Left _) -> pure ()
              _ -> failConformance "Conformance failure"
  where
    failConformance :: String -> ImpTestM era ()
    failConformance msg = do
      ecd <- view iteExpectedConformanceFailureL
      if ecd
        then impConformanceFailureL .= True
        else assertFailure msg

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

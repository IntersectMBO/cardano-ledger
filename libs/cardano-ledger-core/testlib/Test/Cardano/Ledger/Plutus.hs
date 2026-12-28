{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

module Test.Cardano.Ledger.Plutus (
  PlutusArgs (..),
  ScriptTestContext (..),

  -- * Plutus
  alwaysSucceedsPlutus,
  alwaysFailsPlutus,
  decodeHexPlutus,

  -- * CostModel
  mkCostModelConst,
  zeroTestingCostModel,
  zeroTestingCostModelV1,
  zeroTestingCostModelV2,
  zeroTestingCostModelV3,
  testingCostModel,
  testingCostModelV1,
  testingCostModelV2,
  testingCostModelV3,
  testingEvaluationContext,

  -- * CostModels
  testingCostModels,
  zeroTestingCostModels,

  -- * Utilities
  plutusLanguageOf,
  showPlcVersion,
  applyPlutusParams,
  viaBuiltinData,
) where

import Cardano.Base.Bytes (byteArrayFromShortByteString, byteArrayToShortByteString)
import Cardano.Ledger.Binary.Plain (decodeFullFromHexText)
import Cardano.Ledger.Plutus.CostModels (
  CostModel,
  CostModels,
  costModelInitParamCount,
  getCostModelEvaluationContext,
  mkCostModel,
  mkCostModels,
 )
import Cardano.Ledger.Plutus.Language (
  Language (..),
  Plutus (..),
  PlutusBinary (..),
 )
import Data.Int (Int64)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text (Text)
import GHC.Stack
import Lens.Micro (over)
import Numeric.Natural (Natural)
import qualified PlutusCore as PLC
import qualified PlutusCore.MkPlc as PLC
import qualified PlutusLedgerApi.Common as P
import qualified PlutusLedgerApi.Test.Examples as P (
  alwaysFailingNAryFunction,
  alwaysSucceedingNAryFunction,
 )
import qualified PlutusLedgerApi.Test.V1.EvaluationContext as PV1
import qualified PlutusLedgerApi.Test.V2.EvaluationContext as PV2
import qualified PlutusLedgerApi.Test.V3.EvaluationContext as PV3
import qualified PlutusLedgerApi.Test.V4.EvaluationContext as PV4
import PlutusLedgerApi.V1 as PV1
import Test.Cardano.Ledger.Plutus.ScriptTestContext (
  PlutusArgs (..),
  ScriptTestContext (..),
 )
import qualified UntypedPlutusCore as UPLC

-- | Convert between the types of @PlutusLedgerApi.Data.*@, which the ledger uses, and those of
-- @PlutusLedgerApi.V*@. The tests keep their expected values in the latter, so that they are built
-- independently of the types under test.
viaBuiltinData :: (PV1.ToData a, PV1.UnsafeFromData b) => a -> b
viaBuiltinData = PV1.unsafeFromBuiltinData . PV1.toBuiltinData

-- | Construct a test cost model where all parameters are set to the same value
mkCostModelConst :: HasCallStack => Language -> Int64 -> CostModel
mkCostModelConst lang = mkCostModel' lang . replicate (costModelInitParamCount lang)

mkCostModel' :: (Integral i, Show i, HasCallStack) => Language -> [i] -> CostModel
mkCostModel' lang params =
  case mkCostModel lang $ map fromIntegral params of
    Left err ->
      error $
        "CostModel parameters are not well-formed for "
          ++ show lang
          ++ ": "
          ++ show err
          ++ "\n"
          ++ show params
    Right costModel -> costModel

-- | Test CostModels for all available languages with zero values for all parameters
zeroTestingCostModels :: HasCallStack => [Language] -> CostModels
zeroTestingCostModels langs =
  mkCostModels $ Map.fromList [(lang, zeroTestingCostModel lang) | lang <- langs]

zeroTestingCostModel :: HasCallStack => Language -> CostModel
zeroTestingCostModel lang = mkCostModelConst lang 0

zeroTestingCostModelV1 :: HasCallStack => CostModel
zeroTestingCostModelV1 = zeroTestingCostModel PlutusV1

zeroTestingCostModelV2 :: HasCallStack => CostModel
zeroTestingCostModelV2 = zeroTestingCostModel PlutusV2

zeroTestingCostModelV3 :: HasCallStack => CostModel
zeroTestingCostModelV3 = zeroTestingCostModel PlutusV3

-- | Test CostModels for all available languages
testingCostModels :: HasCallStack => [Language] -> CostModels
testingCostModels langs =
  mkCostModels $ Map.fromList [(lang, testingCostModel lang) | lang <- langs]

testingCostModel :: HasCallStack => Language -> CostModel
testingCostModel = \case
  PlutusV1 -> testingCostModelV1
  PlutusV2 -> testingCostModelV2
  PlutusV3 -> testingCostModelV3
  PlutusV4 -> testingCostModelV4

testingCostModelV1 :: HasCallStack => CostModel
testingCostModelV1 = mkCostModel' PlutusV1 $ snd <$> PV1.costModelParamsForTesting

testingCostModelV2 :: HasCallStack => CostModel
testingCostModelV2 = mkCostModel' PlutusV2 $ snd <$> PV2.costModelParamsForTesting

testingCostModelV3 :: HasCallStack => CostModel
testingCostModelV3 = mkCostModel' PlutusV3 $ snd <$> PV3.costModelParamsForTesting

testingCostModelV4 :: HasCallStack => CostModel
testingCostModelV4 = mkCostModel' PlutusV4 $ snd <$> PV4.costModelParamsForTesting

testingEvaluationContext :: HasCallStack => Language -> PV1.EvaluationContext
testingEvaluationContext = either (error . show) id . getCostModelEvaluationContext . testingCostModel

alwaysSucceedsPlutus :: Natural -> Plutus l
alwaysSucceedsPlutus n =
  Plutus (PlutusBinary (byteArrayFromShortByteString (P.alwaysSucceedingNAryFunction n)))

alwaysFailsPlutus :: Natural -> Plutus l
alwaysFailsPlutus n =
  Plutus (PlutusBinary (byteArrayFromShortByteString (P.alwaysFailingNAryFunction n)))

decodeHexPlutus :: HasCallStack => Text.Text -> Plutus l
decodeHexPlutus =
  either (error . show) (Plutus . PlutusBinary) . decodeFullFromHexText

plutusLanguageOf :: Language -> Either String P.PlutusLedgerLanguage
plutusLanguageOf l =
  -- Data constructors of `P.PlutusLedgerLanguage` use the same name convention
  -- as `Language`, so we compare the show instance between the two.
  case [pl | pl <- [minBound .. maxBound], show pl == show l] of
    [pl] -> Right pl
    _ -> Left $ "No plutus ledger language named " <> show l

showPlcVersion :: PLC.Version -> String
showPlcVersion (PLC.Version major minor patch) = intercalate "." $ map show [major, minor, patch]

-- | Apply parameters to a Plutus script, e.g. to instantiate a parameterized script. Note that the
-- resulting script has a different hash than the original one.
applyPlutusParams ::
  PLC.Contains UPLC.DefaultUni a =>
  Plutus l ->
  [a] ->
  Plutus l
applyPlutusParams (Plutus (PlutusBinary ba)) params =
  Plutus $
    PlutusBinary $
      byteArrayFromShortByteString $
        P.serialiseUPLC $
          P.uncheckedDeserialiseUPLC (byteArrayToShortByteString ba) `applyPlcProgramArguments` params

applyPlcProgramArguments ::
  PLC.HasTermLevel uni a =>
  UPLC.Program name uni fun () ->
  [a] ->
  UPLC.Program name uni fun ()
applyPlcProgramArguments p args =
  let termArgs = PLC.mkConstant () <$> args
      applied t = PLC.mkIterAppNoAnn t termArgs
   in over UPLC.progTerm applied p

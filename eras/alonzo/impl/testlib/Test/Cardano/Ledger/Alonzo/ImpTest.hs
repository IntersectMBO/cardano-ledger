{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Alonzo.ImpTest (
  module Test.Cardano.Ledger.Mary.ImpTest,
  AlonzoEraImp,
  scriptTestContexts,
  impLookupPlutusScript,
  impAddPlutusScript,
  impSlotToPOSIXTime,
  malformedPlutus,
  nonUnitReturnValueNoDatum,
  addCollateralInput,
  makeCollateralInput,
  makeFixupCollateralInput,
  requiredCollateral,
  txWithMaxRedeemers,
  impGetPlutusContexts,
  alonzoFixupTx,
  plutusTestScripts,
  impGetScriptContext,
  impLookupScriptContext,
  impPlutusWithContexts,
  impEvalTxExUnits,
  impScriptPredicateFailure,
  submitPhase2Invalid_,
  submitPhase2Invalid,
  impAlonzoExpectTxSuccess,
  impComputeScriptIntegrity,
  computeScriptIntegrityHash,
  computeScriptIntegrity,
  mkTxWithPlutusAndBootstrapAddress,
  mkTokenMintingTx,
  freshAssetOutput,
  restrictMaxValSizeToAdaOnly,
  outputTooBigEntry,
  genGoodValidityInterval,
  genBadValidityInterval,
  -- Fixup
  fixupDatums,
  fixupOutputDatums,
  fixupPPHash,
  fixupRedeemers,
  fixupRedeemerIndices,
  fixupScriptWits,
  alonzoFixupFees,
) where

import Cardano.Base.Bytes (byteArrayFromShortByteString)
import Cardano.Ledger.Alonzo (AlonzoEra)
import Cardano.Ledger.Alonzo.Core
import Cardano.Ledger.Alonzo.Genesis (AlonzoGenesis (..))
import Cardano.Ledger.Alonzo.Plutus.Context (ContextError)
import Cardano.Ledger.Alonzo.Plutus.Evaluate (
  RedeemerReport,
  evalPlutusScriptsWithLogs,
  evalStAnnTxExUnits,
 )
import Cardano.Ledger.Alonzo.Rules (
  AlonzoBbodyPredFailure,
  AlonzoUtxoPredFailure,
  AlonzoUtxosPredFailure (..),
  AlonzoUtxowPredFailure,
  TagMismatchDescription (..),
  scriptFailureToFailureDescription,
 )
import Cardano.Ledger.Alonzo.Scripts (
  eraLanguages,
  plutusScriptLanguage,
  toAsItem,
  toAsIx,
 )
import Cardano.Ledger.Alonzo.Tx (ScriptIntegrity, hashScriptIntegrity, mkScriptIntegrity)
import Cardano.Ledger.Alonzo.TxAuxData (AlonzoTxAuxData)
import Cardano.Ledger.Alonzo.TxWits (unRedeemersL, unTxDatsL)
import Cardano.Ledger.Alonzo.UTxO (AlonzoScriptsNeeded (..), plutusScriptsWithContextStAnnTx)
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Binary (EncCBOR, serialize)
import Cardano.Ledger.Coin (Coin (..), coinPerByteL, partialCompactCoinL, rationalToCoinViaCeiling)
import Cardano.Ledger.Credential (Credential (..), StakeReference (..))
import Cardano.Ledger.Mary.Value
import Cardano.Ledger.Plutus (
  Data (..),
  Datum (..),
  ExUnits (..),
  Language (..),
  Plutus (..),
  PlutusBinary (..),
  PlutusLanguage,
  PlutusWithContext (..),
  Prices (..),
  SLanguage (..),
  ScriptResult (..),
  hashData,
  hashPlutusScript,
  plutusLanguage,
  transScriptHash,
  withSLanguage,
 )
import Cardano.Ledger.Plutus.TxInfo (slotToPOSIXTime)
import Cardano.Ledger.Shelley.API.Mempool (mkStAnnTx)
import Cardano.Ledger.Shelley.LedgerState (
  curPParamsEpochStateL,
  nesEsL,
  utxoL,
 )
import Cardano.Ledger.Shelley.Scripts
import Cardano.Ledger.Shelley.UTxO (EraUTxO (..), ScriptsProvided (..), UTxO (..), txouts)
import Cardano.Ledger.TxIn (TxIn)
import Control.Monad (forM)
import qualified Data.ByteString.Lazy as BSL
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.MapExtras (fromElems)
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe)
import Data.Set ((\\))
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word64)
import Lens.Micro
import Lens.Micro.Mtl (use, (%=))
import qualified PlutusCore.MkPlc as PLC (mkConstant)
import qualified PlutusCore.Version as PLC (plcVersion100)
import qualified PlutusLedgerApi.Common as P
import qualified PlutusLedgerApi.V1 as PV1
import Test.Cardano.Ledger.Alonzo.Era
import Test.Cardano.Ledger.Alonzo.TreeDiff ()
import Test.Cardano.Ledger.Core.Arbitrary ()
import Test.Cardano.Ledger.Core.Rational ((%!))
import Test.Cardano.Ledger.Core.Utils (txInAt)
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Mary.ImpTest
import Test.Cardano.Ledger.Plutus (
  PlutusArgs (..),
  ScriptTestContext (..),
  testingCostModel,
 )
import Test.Cardano.Ledger.Plutus.Examples
import Test.Cardano.Ledger.Plutus.Guardrail (guardrailScript)
import qualified UntypedPlutusCore as UPLC
import qualified UntypedPlutusCore.MkUPlc as UPLC (mkIterLamAbs)

class
  ( MaryEraImp era
  , AlonzoEraTest era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  , TxAuxData era ~ AlonzoTxAuxData era
  , ToExpr (ContextError era)
  , ToExpr (PlutusPurpose AsItem era)
  , InjectRuleFailure "LEDGER" AlonzoUtxosPredFailure era
  , InjectRuleFailure "LEDGER" AlonzoUtxowPredFailure era
  , InjectRuleFailure "LEDGER" AlonzoUtxoPredFailure era
  , InjectRuleFailure "BBODY" AlonzoBbodyPredFailure era
  ) =>
  AlonzoEraImp era

scriptTestContexts :: forall era. AlonzoEraImp era => Map ScriptHash ScriptTestContext
scriptTestContexts = foldMap (`withSLanguage` plutusTestScripts) $ eraLanguages @era

makeCollateralInput :: ShelleyEraImp era => ImpTestM era TxIn
makeCollateralInput = makeCollateralInputOf defaultCollateral

-- | Collateral provided by `makeCollateralInput`, and the least that
-- `makeFixupCollateralInput` provides. Tests that set a collateral return
-- without collateral inputs rely on it, because `makeFixupCollateralInput` does
-- not account for the collateral return.
defaultCollateral :: Coin
defaultCollateral = Coin 30_000_000

makeCollateralInputOf :: ShelleyEraImp era => Coin -> ImpTestM era TxIn
makeCollateralInputOf collateral = do
  addr <- freshKeyAddr_
  withFixup fixupTx $ sendCoinTo addr collateral

-- | Make a collateral input that covers the fee that the fixup sets on @tx@, as
-- required by `validateInsufficientCollateral`, but never less than
-- `defaultCollateral`.
--
-- The collateral input is made before the fee is known: making it spends the
-- root `TxIn`, so `addCollateralInput` runs before `addRootTxIn`, and the fee
-- depends on what the fixup adds afterwards. So it covers an upper bound of the
-- fee instead:
--
-- * `alonzoFixupFees` charges every redeemer `ppMaxTxExUnitsL`, and so does
--   `txWithMaxRedeemers` here. The redeemers and the reference scripts are
--   already known for @tx@, so this part of the fee is exact.
-- * The inputs, outputs and witnesses that the fixup adds afterwards only change
--   the size of @tx@, so the size fee is charged for `ppMaxTxSizeL` bytes, the
--   size of the largest valid transaction.
-- * `fixupMinFee` and `fixupFeeOf` compute the fee as `fixupFees` does.
--
-- The bound holds as long as:
--
-- * the fixup adds no redeemers or reference scripts after `addCollateralInput`,
-- * the final transaction is no larger than `ppMaxTxSizeL`, which the ledger
--   requires anyway, and
-- * `fixupFees` does not add the change to the fee, which it only does when the
--   change is below the minimum UTxO, while the root `TxIn` is well funded.
makeFixupCollateralInput :: AlonzoEraImp era => Tx TopTx era -> ImpTestM era TxIn
makeFixupCollateralInput tx = do
  pp <- getsPParams id
  txWithMaxExUnits <- txWithMaxRedeemers tx
  Coin minFee <- fixupMinFee txWithMaxExUnits
  let Coin feePerByte = pp ^. ppTxFeePerByteL . coinPerByteL . partialCompactCoinL
      missingBytes = toInteger (pp ^. ppMaxTxSizeL) - toInteger (txWithMaxExUnits ^. sizeTxF)
      maxFee = fixupFeeOf tx . Coin $ minFee + max 0 missingBytes * feePerByte
  makeCollateralInputOf . max defaultCollateral $ requiredCollateral pp maxFee

-- | Collateral that `validateInsufficientCollateral` requires for a transaction
-- with fee: the least @c@ with @c * 100 >= fee * ppCollateralPercentageL@.
requiredCollateral :: AlonzoEraPParams era => PParams era -> Coin -> Coin
requiredCollateral pp (Coin fee) =
  rationalToCoinViaCeiling $
    (fromIntegral (pp ^. ppCollateralPercentageL) * fee) %. knownNonZero @100

-- | Add a collateral input to @tx@ when it runs Plutus scripts and has no
-- collateral inputs yet.
--
-- The collateral has to cover the fee, as required by
-- `validateInsufficientCollateral`, so it cannot be a constant.
-- `alonzoFixupFees` charges every redeemer `ppMaxTxExUnitsL`, so the fee grows
-- with the number of redeemers, and also with the reference scripts and the
-- protocol parameters.
--
-- A transaction whose fee outgrows a constant collateral fails with
-- `InsufficientCollateral` before its scripts run, and a test that generates
-- the number of redeemers then fails only for some seeds (a.k.a. flaky). So the
-- collateral input is made by `makeFixupCollateralInput`, which covers the fee
-- that the fixup sets on @tx@.
-- See https://github.com/IntersectMBO/cardano-ledger/issues/6313
addCollateralInput ::
  AlonzoEraImp era =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
addCollateralInput tx
  | not (null (tx ^. bodyTxL . collateralInputsTxBodyL)) = pure tx
  | otherwise = do
      ctx <- impGetPlutusContexts tx
      if null ctx
        then pure tx
        else do
          impAnn "addCollateralInput" $ do
            collateralInput <- makeFixupCollateralInput tx
            pure $ tx & bodyTxL . collateralInputsTxBodyL <>~ Set.singleton collateralInput

impLookupPlutusScript ::
  forall era.
  AlonzoEraImp era =>
  ScriptHash ->
  ImpTestM era (Maybe (PlutusScript era))
impLookupPlutusScript sh = do
  mScriptContext <- impLookupScriptContext @era sh
  pure $ mScriptContext >>= \(ScriptTestContext plutus _) -> mkPlutusScript plutus

impAddPlutusScript ::
  forall era l.
  PlutusLanguage l =>
  Plutus l ->
  PlutusArgs ->
  ImpTestM era ScriptHash
impAddPlutusScript plutusScript plutusArgs = do
  let scriptHash = hashPlutusScript plutusScript
  impPlutusScriptsL %= Map.insert scriptHash (ScriptTestContext plutusScript plutusArgs)
  pure scriptHash

-- | POSIX time in milliseconds of the start of the given slot, as seen by Plutus scripts
impSlotToPOSIXTime :: SlotNo -> ImpTestM era Integer
impSlotToPOSIXTime slot = do
  globals <- use impGlobalsL
  PV1.getPOSIXTime <$> expectRight (slotToPOSIXTime (epochInfo globals) (systemStart globals) slot)

impGetPlutusContexts ::
  forall era l.
  AlonzoEraImp era =>
  Tx l era ->
  ImpTestM era [(PlutusPurpose AsIxItem era, ScriptHash, ScriptTestContext)]
impGetPlutusContexts tx = do
  let txBody = tx ^. bodyTxL
  utxo <- getsNES utxoL
  let AlonzoScriptsNeeded asn = getScriptsNeeded utxo txBody
  mScriptContext <- forM asn $ \(prp, sh) -> do
    fmap (prp,sh,) <$> impLookupScriptContext @era sh
  pure $ catMaybes mScriptContext

fixupRedeemerIndices ::
  forall era l.
  AlonzoEraImp era =>
  Tx l era ->
  ImpTestM era (Tx l era)
fixupRedeemerIndices tx = impAnn "fixupRedeemerIndices" $ do
  (rootTxIn, _) <- getImpRootTxOut
  let
    txInputs = tx ^. bodyTxL . inputsTxBodyL
    rootTxIndex = toEnum $ Set.findIndex rootTxIn txInputs
    updateIndex (SpendingPurpose (AsIx i))
      | i >= rootTxIndex = SpendingPurpose . AsIx $ succ i
    updateIndex x = x
  pure $ tx & witsTxL . rdmrsTxWitsL . unRedeemersL %~ Map.mapKeys updateIndex

fixupRedeemers ::
  forall era.
  (AlonzoEraImp era, HasCallStack) =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
fixupRedeemers tx = impAnn "fixupRedeemers" $ do
  contexts <- impGetPlutusContexts tx
  let oldRedeemers = tx ^. witsTxL . rdmrsTxWitsL . unRedeemersL
  txWithMaxExUnits <- txWithMaxRedeemers tx
  let newMaxRedeemers = txWithMaxExUnits ^. witsTxL . rdmrsTxWitsL . unRedeemersL
  reports <- impEvalTxExUnits txWithMaxExUnits
  exUnitsPerPurpose <-
    fmap (Map.mapMaybe id) $ forM reports $ \case
      Left err -> do
        logString $ "Execution Units estimation error: " <> show err
        pure Nothing
      Right exUnits ->
        pure $ Just exUnits
  let
    mkNewRedeemers (prpIdx, _, ScriptTestContext _ (PlutusArgs dat _)) =
      let ptr = hoistPlutusPurpose @era toAsIx prpIdx
       in case Map.lookup ptr oldRedeemers of
            Just redeemer -> pure $ Just (ptr, redeemer)
            Nothing ->
              case Map.lookup ptr exUnitsPerPurpose of
                Nothing -> do
                  logString $ "Missing Redeemer Ptr from execution estimation: " <> show ptr
                  pure Nothing
                Just exUnits ->
                  pure $ Just (ptr, (Data dat, exUnits))
  newRedeemers <- Map.fromList . catMaybes <$> mapM mkNewRedeemers contexts
  pure $
    tx
      & witsTxL . rdmrsTxWitsL . unRedeemersL
        .~ Map.unions @[] [oldRedeemers, newRedeemers, newMaxRedeemers]

txWithMaxRedeemers ::
  forall era l.
  AlonzoEraImp era =>
  Tx l era ->
  ImpTestM era (Tx l era)
txWithMaxRedeemers tx = do
  contexts <- impGetPlutusContexts tx
  pp <- getsNES $ nesEsL . curPParamsEpochStateL
  let
    maxExUnit = pp ^. ppMaxTxExUnitsL
    mkNewMaxRedeemers (prpIdx, _, ScriptTestContext _ (PlutusArgs dat _)) =
      (hoistPlutusPurpose @era toAsIx prpIdx, (Data dat, maxExUnit))
    newMaxRedeemers = Map.fromList (mkNewMaxRedeemers <$> contexts)
  pure $ tx & witsTxL . rdmrsTxWitsL . unRedeemersL .~ newMaxRedeemers

fixupScriptWits ::
  forall era l.
  AlonzoEraImp era =>
  Tx l era ->
  ImpTestM era (Tx l era)
fixupScriptWits tx = impAnn "fixupScriptWits" $ do
  contexts <- impGetPlutusContexts tx
  utxo <- getUTxO
  let ScriptsProvided provided = impScriptsProvided utxo tx
  let contextsToAdd = filter (\(_, sh, _) -> not (Map.member sh provided)) contexts
  scriptWits <- forM contextsToAdd $ \(_, sh, ScriptTestContext plutus _) ->
    (sh,) . fromPlutusScript <$> mkPlutusScript plutus
  pure $
    tx
      & witsTxL . scriptTxWitsL <>~ Map.fromList scriptWits

fixupDatums ::
  forall era l.
  ( HasCallStack
  , AlonzoEraImp era
  ) =>
  Tx l era ->
  ImpTestM era (Tx l era)
fixupDatums tx = impAnn "fixupDatums" $ do
  contexts <- impGetPlutusContexts tx
  let purposes = (^. _1) <$> contexts
  datums <- traverse collectDatums purposes
  pure $
    tx
      & witsTxL . datsTxWitsL . unTxDatsL
        <>~ fromElems hashData (catMaybes datums)
  where
    collectDatums :: PlutusPurpose AsIxItem era -> ImpTestM era (Maybe (Data era))
    collectDatums purpose = do
      let txIn = unAsItem <$> toSpendingPurpose (hoistPlutusPurpose toAsItem purpose)
      mbyTxOut <- traverse (impGetUTxO @era) txIn
      case mbyTxOut of
        Just txOut -> getData txOut
        Nothing -> pure Nothing

    getData :: TxOut era -> ImpTestM era (Maybe (Data era))
    getData txOut =
      let sh = txOutScriptHash txOut
       in case txOut ^. datumTxOutF of
            DatumHash dh -> do
              mScriptContext <- impLookupScriptContext @era sh
              case mScriptContext of
                Just x | hashData @era (spendDatum x) == dh -> pure . Just $ spendDatum x
                _ -> do
                  logText $
                    "Script not found in `scriptTestContexts` nor registered with `impAddPlutusScript`:\n"
                      <> T.pack (show sh)
                      <> "\n\nThe transaction will likely fail. To fix this, add the script to `scriptTestContexts`"
                      <> " or register it with `impAddPlutusScript`."
                  pure Nothing
            _ -> pure Nothing

    txOutScriptHash txOut
      | Addr _ (ScriptHashObj sh) _ <- txOut ^. addrTxOutL = sh
      | otherwise = error "TxOut does not have a payment script"

    spendDatum (ScriptTestContext _ (PlutusArgs _ (Just d))) = Data d
    spendDatum _ = error "Context does not have a spending datum"

fixupPPHash ::
  forall era l.
  AlonzoEraImp era =>
  Tx l era ->
  ImpTestM era (Tx l era)
fixupPPHash tx = impAnn "fixupPPHash" $ do
  integrityHash <- computeScriptIntegrityHash tx
  pure $
    tx
      & bodyTxL . scriptIntegrityHashTxBodyL .~ integrityHash

fixupOutputDatums ::
  forall era l.
  AlonzoEraImp era =>
  Tx l era ->
  ImpTestM era (Tx l era)
fixupOutputDatums tx = impAnn "fixupOutputDatums" $ do
  let
    addDatum txOut =
      case txOut ^. addrTxOutL of
        Addr _ (ScriptHashObj sh) _
          | NoDatum <- txOut ^. datumTxOutF -> do
              mScriptContext <- impLookupScriptContext @era sh
              pure $ case mScriptContext of
                Just (ScriptTestContext _ (PlutusArgs _ (Just spendDatum))) ->
                  txOut & dataHashTxOutL .~ SJust (hashData @era $ Data spendDatum)
                _ -> txOut
        _ -> pure txOut
  outputs <- traverse addDatum $ tx ^. bodyTxL . outputsTxBodyL
  pure $ tx & bodyTxL . outputsTxBodyL .~ outputs

alonzoFixupTx ::
  ( HasCallStack
  , AlonzoEraImp era
  ) =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
alonzoFixupTx =
  addNativeScriptTxWits
    >=> fixupAuxDataHash
    >=> addCollateralInput
    >=> addRootTxIn
    -- We need to update the indices after adding the rootTxIn because the
    -- indices of inputs might get bumped if the rootTxIn appears before them
    >=> fixupScriptWits
    >=> fixupOutputDatums
    >=> fixupDatums
    >=> fixupRedeemerIndices
    >=> fixupTxOuts
    >=> alonzoFixupFees
    >=> fixupRedeemers
    >=> fixupPPHash
    >=> updateAddrTxWits

alonzoFixupFees ::
  forall era. (HasCallStack, AlonzoEraImp era) => Tx TopTx era -> ImpTestM era (Tx TopTx era)
alonzoFixupFees tx = do
  let originalRedeemers = tx ^. witsTxL . rdmrsTxWitsL
  txWithMax <- txWithMaxRedeemers tx
  -- we are maximizing the fees relative to the the redeemers, in order to break the circular dependency
  -- of the fee being impacted by the redeemers and viceversa
  txWithFees <- fixupFees txWithMax
  pure $ txWithFees & witsTxL . rdmrsTxWitsL .~ originalRedeemers

mkScriptTestEntry ::
  PlutusLanguage l =>
  Plutus l ->
  PlutusArgs ->
  (ScriptHash, ScriptTestContext)
mkScriptTestEntry script args =
  ( hashPlutusScript script
  , ScriptTestContext
      { stcScript = script
      , stcArgs = args
      }
  )

plutusTestScripts ::
  forall l.
  PlutusLanguage l =>
  SLanguage l ->
  Map.Map ScriptHash ScriptTestContext
plutusTestScripts lang =
  Map.fromList $
    [ mkScriptTestEntry (malformedPlutus @l) $ PlutusArgs (P.I 0) (Just $ P.I 7)
    , mkScriptTestEntry (alwaysSucceedsNoDatum lang) $ PlutusArgs (P.I 0) Nothing
    , mkScriptTestEntry (alwaysSucceedsWithDatum lang) $ PlutusArgs (P.I 0) (Just $ P.I 0)
    , mkScriptTestEntry (alwaysFailsNoDatum lang) $ PlutusArgs (P.I 0) Nothing
    , mkScriptTestEntry (alwaysFailsWithDatum lang) $ PlutusArgs (P.I 0) (Just $ P.I 0)
    , mkScriptTestEntry (redeemerSameAsDatum lang) $ PlutusArgs (P.I 3) (Just $ P.I 3)
    , mkScriptTestEntry (evenDatum lang) $ PlutusArgs (P.I 3) (Just $ P.I 26)
    , mkScriptTestEntry (evenRedeemerNoDatum lang) $ PlutusArgs (P.I 2) Nothing
    , mkScriptTestEntry (evenRedeemerWithDatum lang) $ PlutusArgs (P.I 22) (Just $ P.I 5)
    , mkScriptTestEntry (purposeIsWellformedNoDatum lang) $ PlutusArgs (P.I 2) Nothing
    , mkScriptTestEntry (purposeIsWellformedWithDatum lang) $ PlutusArgs (P.I 22) (Just $ P.I 5)
    , mkScriptTestEntry (datumIsWellformed lang) $ PlutusArgs (P.I 221) (Just $ P.I 5)
    , mkScriptTestEntry (inputsOutputsAreNotEmptyNoDatum lang) $ PlutusArgs (P.I 122) Nothing
    , mkScriptTestEntry (inputsOutputsAreNotEmptyWithDatum lang) $ PlutusArgs (P.I 222) (Just $ P.I 5)
    , mkScriptTestEntry guardrailScript $ PlutusArgs (P.I 0) Nothing
    , mkScriptTestEntry (nonUnitReturnValueNoDatum lang) $ PlutusArgs (P.I 0) Nothing
    ]
      ++ [ mkScriptTestEntry (inputsOverlapsWithRefInputs lang) $ PlutusArgs (P.I 0) Nothing
         | plutusLanguage lang >= PlutusV2
         ]
      ++ [ -- As a guard, checks that every input it locks holds a token minted by the
         -- `alwaysSucceedsNoDatum` policy
         mkScriptTestEntry (inputSpendingGuard lang) $
           PlutusArgs (PV1.toData $ transScriptHash $ hashPlutusScript $ alwaysSucceedsNoDatum lang) Nothing
         | plutusLanguage lang >= PlutusV4
         ]

malformedPlutus :: Plutus l
malformedPlutus = Plutus (PlutusBinary (byteArrayFromShortByteString "invalid"))

-- | Minting script that returns an integer instead of `()`. The `()` return
-- value is the *only* valid result for PlutusV3 onwards.
nonUnitReturnValueNoDatum :: PlutusLanguage l => SLanguage l -> Plutus l
nonUnitReturnValueNoDatum lang =
  -- Minting scripts are applied to 2 arguments (redeemer and context) in
  -- PlutusV1 and PlutusV2, but only to the context starting with PlutusV3.
  let arity = if plutusLanguage lang >= PlutusV3 then 1 else 2
      -- With DeBruijn names, binders are always index 0
      args = replicate arity (UPLC.UVarDecl () (UPLC.DeBruijn 0))
      body = PLC.mkConstant () (0 :: Integer)
   in Plutus $
        PlutusBinary . byteArrayFromShortByteString $
          P.serialiseUPLC $
            UPLC.Program () PLC.plcVersion100 (UPLC.mkIterLamAbs args body)

instance ShelleyEraImp AlonzoEra where
  initGenesis =
    pure
      AlonzoGenesis
        { agCoinsPerUTxOWord = CoinPerWord (Coin 34_482)
        , agPlutusV1CostModel = testingCostModel PlutusV1
        , agPrices =
            Prices
              { prMem = 577 %! 10_000
              , prSteps = 721 %! 10_000_000
              }
        , agMaxTxExUnits =
            ExUnits
              { exUnitsMem = 10_000_000
              , exUnitsSteps = 10_000_000_000
              }
        , agMaxBlockExUnits =
            ExUnits
              { exUnitsMem = 200_000_000
              , exUnitsSteps = 200_000_000_000
              }
        , agMaxValSize = 5000
        , agCollateralPercentage = 150
        , agMaxCollateralInputs = 3
        , agExtraConfig = SNothing
        }

  impSatisfyNativeScript = impAllegraSatisfyNativeScript
  fixupTx = alonzoFixupTx
  expectTxSuccess = impAlonzoExpectTxSuccess
  modifyImpInitProtVer = shelleyModifyImpInitProtVer
  genRegTxCert = shelleyGenRegTxCert
  genUnRegTxCert = shelleyGenUnRegTxCert
  delegStakeTxCert = shelleyDelegStakeTxCert
  topTxFromAnyLevel = shelleyTopTxFromAnyLevel

instance AllegraEraImp AlonzoEra

instance MaryEraImp AlonzoEra

instance AlonzoEraImp AlonzoEra

impLookupScriptContext ::
  forall era.
  AlonzoEraImp era =>
  ScriptHash ->
  ImpTestM era (Maybe ScriptTestContext)
impLookupScriptContext sh =
  case Map.lookup sh (scriptTestContexts @era) of
    Just sc -> pure $ Just sc
    Nothing -> Map.lookup sh <$> use impPlutusScriptsL

impGetScriptContext ::
  forall era.
  AlonzoEraImp era =>
  ScriptHash ->
  ImpTestM era ScriptTestContext
impGetScriptContext sh = do
  sc <- impLookupScriptContext @era sh
  impAnn ("Getting script context for " <> show sh) $
    expectJust sc

impPlutusWithContexts ::
  (HasCallStack, AlonzoEraImp era) => Tx TopTx era -> ImpTestM era [PlutusWithContext]
impPlutusWithContexts tx = do
  globals <- use impGlobalsL
  pp <- getsNES $ nesEsL . curPParamsEpochStateL
  utxo <- getUTxO
  let stAnnTx = mkStAnnTx (epochInfo globals) (systemStart globals) pp utxo mempty tx
  case plutusScriptsWithContextStAnnTx stAnnTx of
    Left errs ->
      assertFailure $
        "Did not expect to get context translation failures: " ++ unlines (map show $ NonEmpty.toList errs)
    Right pwcs -> pure pwcs

-- | Estimate the execution units of the redeemers of a top-level transaction against the
-- current ledger state.
impEvalTxExUnits :: AlonzoEraImp era => Tx TopTx era -> ImpTestM era (RedeemerReport era)
impEvalTxExUnits tx = do
  globals <- use impGlobalsL
  pp <- getsNES $ nesEsL . curPParamsEpochStateL
  utxo <- getUTxO
  let stAnnTx = mkStAnnTx (epochInfo globals) (systemStart globals) pp utxo mempty tx
  pure $ evalStAnnTxExUnits stAnnTx (pp ^. ppMaxTxExUnitsL) (pp ^. ppCostModelsL)

impScriptPredicateFailure ::
  (HasCallStack, AlonzoEraImp era) => Tx TopTx era -> ImpTestM era (AlonzoUtxosPredFailure era)
impScriptPredicateFailure tx = do
  plutusWithContexts <- impPlutusWithContexts tx
  when (null plutusWithContexts) $
    assertFailure "Could not find any plutus scripts in the transaction"
  case evalPlutusScriptsWithLogs plutusWithContexts of
    (logs, Passes _) ->
      assertFailure $
        "Plutus script: \n"
          ++ unlines (map show plutusWithContexts)
          ++ "passed unexpectedly: \n"
          ++ unlines (map show logs)
    (_, Fails _ failures) ->
      pure $
        ValidationTagMismatch
          Phase2Valid
          (FailedUnexpectedly (scriptFailureToFailureDescription <$> failures))

submitPhase2Invalid_ ::
  ( HasCallStack
  , AlonzoEraImp era
  ) =>
  Tx TopTx era ->
  ImpTestM era ()
submitPhase2Invalid_ = void . submitPhase2Invalid

submitPhase2Invalid ::
  ( HasCallStack
  , AlonzoEraImp era
  ) =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
submitPhase2Invalid tx = do
  fixedUpTx <-
    impAnn "Check that tx fails with IsValid True" $ do
      tx ^. isPhase2ValidTxL `shouldBe` Phase2Valid
      -- https://github.com/IntersectMBO/formal-ledger-specifications/issues/1029
      -- TODO: remove `withDisabledPostSubmitTxHook` once the issue above is resolved
      (predFailure, fixedUpTx) <- expectLeft =<< withDisabledPostSubmitTxHook (trySubmitTx tx)
      scriptPredicateFailure <- impScriptPredicateFailure fixedUpTx
      predFailure `shouldBeExpr` pure (injectFailure scriptPredicateFailure)
      pure fixedUpTx
  impAnn "Submit tx with IsValid False" $ do
    withNoFixup $ submitTx $ fixedUpTx & isPhase2ValidTxL .~ Phase2Invalid

impAlonzoExpectTxSuccess ::
  ( HasCallStack
  , AlonzoEraImp era
  ) =>
  Tx TopTx era -> ImpTestM era ()
impAlonzoExpectTxSuccess tx = do
  utxo <- getsNES utxoL
  let inputs = tx ^. bodyTxL . inputsTxBodyL
      collaterals = tx ^. bodyTxL . collateralInputsTxBodyL
      outputs = Map.toList . unUTxO . txouts $ tx ^. bodyTxL
  if tx ^. isPhase2ValidTxL == Phase2Valid
    then do
      impAnn "Inputs should be gone from UTxO" $
        expectUTxOContent utxo [(txIn, isNothing) | txIn <- Set.toList inputs]
      impAnn "Collateral inputs should still be in UTxO" $
        expectUTxOContent utxo [(txIn, isJust) | txIn <- Set.toList $ collaterals \\ inputs]
      impAnn "Outputs should be in UTxO" $
        expectUTxOContent utxo [(txIn, (== Just txOut)) | (txIn, txOut) <- outputs]
    else do
      impAnn "Non-collateral inputs should still be in UTxO" $
        expectUTxOContent utxo [(txIn, isJust) | txIn <- Set.toList $ inputs \\ collaterals]
      impAnn "Collateral inputs should not be in UTxO" $
        expectUTxOContent utxo [(txIn, isNothing) | txIn <- Set.toList collaterals]
      impAnn "Outputs should not be in UTxO" $
        expectUTxOContent utxo [(txIn, isNothing) | (txIn, _txOut) <- outputs]

computeScriptIntegrity ::
  AlonzoEraImp era =>
  PParams era ->
  UTxO era ->
  Tx l era ->
  StrictMaybe (ScriptIntegrity era)
computeScriptIntegrity pp utxo tx = mkScriptIntegrity pp tx langs
  where
    ScriptsProvided scriptsProvided = impScriptsProvided utxo tx
    scriptsNeeded = getScriptsHashesNeeded . getScriptsNeeded utxo $ tx ^. bodyTxL
    scriptsUsed = Map.elems $ Map.restrictKeys scriptsProvided scriptsNeeded
    langs = Set.fromList $ plutusScriptLanguage <$> mapMaybe toPlutusScript scriptsUsed

impComputeScriptIntegrity ::
  AlonzoEraImp era =>
  Tx l era ->
  ImpTestM era (StrictMaybe (ScriptIntegrity era))
impComputeScriptIntegrity tx =
  computeScriptIntegrity <$> getsPParams id <*> getUTxO <*> pure tx

computeScriptIntegrityHash ::
  AlonzoEraImp era => Tx l era -> ImpTestM era (StrictMaybe ScriptIntegrityHash)
computeScriptIntegrityHash tx = fmap hashScriptIntegrity <$> impComputeScriptIntegrity tx

mkTxWithPlutusAndBootstrapAddress ::
  forall era l.
  (AlonzoEraImp era, PlutusLanguage l) =>
  SLanguage l ->
  ImpTestM era (AnyLevelTx era)
mkTxWithPlutusAndBootstrapAddress slang = do
  ba <- freshBootstrapAddress
  datum <- arbitrary
  let scriptHash = hashPlutusScript $ alwaysSucceedsWithDatum slang
      datumHash = hashData datum
      txOutScript =
        mkBasicTxOut @era (mkAddr scriptHash StakeRefNull) mempty
          & dataHashTxOutL .~ SJust datumHash
  tx <-
    submitTx $
      mkBasicTx $
        mkBasicTxBody & outputsTxBodyL .~ [txOutScript]
  let txIn = txInAt 0 tx
      txOutBootstrapAddr = mkBasicTxOut @era (AddrBootstrap ba) mempty
  return $
    AnyLevelTx $
      mkBasicTx
        ( mkBasicTxBody @era
            & inputsTxBodyL .~ [txIn]
            & outputsTxBodyL .~ [txOutBootstrapAddr]
        )
        & witsTxL . datsTxWitsL . unTxDatsL %~ Map.insert datumHash datum

mkTokenMintingTx :: forall era. AlonzoEraImp era => ScriptHash -> ImpTestM era (AnyLevelTx era)
mkTokenMintingTx sh = do
  name <- arbitrary
  count <- choose (1, 10)
  let policyId = PolicyID sh
  let ma = multiAssetFromList [(policyId, name, count)]
  mPlutusScript <- impLookupPlutusScript @era sh
  addr <-
    case mPlutusScript of
      Just plutusScript
        | plutusScriptLanguage plutusScript >= PlutusV4 ->
            freshKeyAddrNoPtr_
      _ -> freshKeyAddr_
  pure $
    AnyLevelTx $
      mkBasicTx mkBasicTxBody
        & bodyTxL . mintTxBodyL .~ ma
        & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut addr (MaryValue mempty ma)]

freshAssetOutput :: AlonzoEraImp era => ImpTestM era (MultiAsset, TxOut era)
freshAssetOutput = do
  policyId <- PolicyID <$> (impAddNativeScript . RequireSignature =<< freshKeyHash)
  assetName <- arbitrary @AssetName
  addr <- freshKeyAddr_
  let multiAsset = multiAssetFromList [(policyId, assetName, 1)]
  pure (multiAsset, mkBasicTxOut addr $ MaryValue mempty multiAsset)

restrictMaxValSizeToAdaOnly :: forall era. AlonzoEraImp era => ImpTestM era ()
restrictMaxValSizeToAdaOnly = do
  protVer <- getProtVer
  let largestAdaOnlyValue = inject . Coin . toInteger $ (maxBound :: Word64) :: Value era
      largestAdaOnlyValueSize = serializedValueSize protVer largestAdaOnlyValue
  modifyPParams $ ppMaxValSizeL .~ fromIntegral largestAdaOnlyValueSize

serializedValueSize :: EncCBOR value => ProtVer -> value -> Int
serializedValueSize protVer = fromIntegral . BSL.length . serialize (pvMajor protVer)

outputTooBigEntry :: AlonzoEraImp era => PParams era -> TxOut era -> (Int, Int, TxOut era)
outputTooBigEntry pp txOut =
  ( serializedValueSize (pp ^. ppProtocolVersionL) $ txOut ^. valueTxOutL
  , fromIntegral $ pp ^. ppMaxValSizeL
  , txOut
  )

genGoodBound :: MonadGen m => SlotNo -> SlotNo -> m (StrictMaybe SlotNo)
genGoodBound slotLo@(SlotNo lo) slotHi@(SlotNo hi) =
  oneof
    [ pure SNothing
    , SJust . SlotNo <$> choose (lo, hi)
    , pure $ SJust slotLo
    , pure $ SJust slotHi
    ]

genBadBound :: MonadGen m => SlotNo -> SlotNo -> m (StrictMaybe SlotNo)
genBadBound (SlotNo lo) (SlotNo hi) =
  SJust . SlotNo
    <$> oneof
      [ choose (minBound, pred lo)
      , choose (succ hi, maxBound)
      , pure $ pred lo
      , pure $ succ hi
      ]

-- | Generate a validity interval where none of its end points are outside the
-- provided range
genGoodValidityInterval :: MonadGen m => SlotNo -> SlotNo -> m ValidityInterval
genGoodValidityInterval lo hi =
  ValidityInterval
    <$> genGoodBound lo hi
    <*> genGoodBound lo hi

-- | Generate a validity interval where one or both of its end points are outside the
-- provided range
genBadValidityInterval :: MonadGen m => SlotNo -> SlotNo -> m ValidityInterval
genBadValidityInterval lo hi =
  uncurry ValidityInterval
    <$> oneof
      [ (,) <$> genGoodBound lo hi <*> genBadBound lo hi
      , (,) <$> genBadBound lo hi <*> genGoodBound lo hi
      , (,) <$> genBadBound lo hi <*> genBadBound lo hi
      ]

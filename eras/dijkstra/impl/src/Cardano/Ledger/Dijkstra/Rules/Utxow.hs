{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}
#if __GLASGOW_HASKELL__ >= 910
-- See https://gitlab.haskell.org/ghc/ghc/-/issues/27342
{-# OPTIONS_GHC -fno-spec-eval #-}
#endif

module Cardano.Ledger.Dijkstra.Rules.Utxow (
  UTXOW,
  DijkstraUtxowPredFailure (..),
  conwayToDijkstraUtxowPredFailure,
  validateGuardDatums,
  validateDijkstraNeededWitnesses,
) where

import Cardano.Crypto.Hash (ByteString)
import qualified Cardano.Ledger.Allegra.Rules as Allegra
import Cardano.Ledger.Alonzo.Plutus.Context (SupportedPlutusRunnable (..))
import qualified Cardano.Ledger.Alonzo.Rules as Alonzo
import Cardano.Ledger.Alonzo.UTxO (
  AlonzoEraUTxO (..),
  AlonzoScriptsNeeded (..),
 )
import qualified Cardano.Ledger.Babbage.Rules as Babbage
import Cardano.Ledger.Babbage.Tx (mkScriptIntegrity)
import Cardano.Ledger.Babbage.UTxO (getReferenceScripts)
import Cardano.Ledger.BaseTypes (
  Mismatch (..),
  Relation (..),
  ShelleyBase,
  StrictMaybe (..),
 )
import Cardano.Ledger.Binary (DecCBOR (..), EncCBOR (..))
import Cardano.Ledger.Binary.Coders (
  Decode (..),
  Encode (..),
  decode,
  encode,
  (!>),
  (<!),
 )
import Cardano.Ledger.Conway.Core
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Conway.UTxO (getConwayWitsVKeyNeededWith)
import Cardano.Ledger.Credential (Credential, credScriptHash)
import Cardano.Ledger.Dijkstra.Era (DijkstraEra, UTXO, UTXOW)
import Cardano.Ledger.Dijkstra.Rules.Utxo (DijkstraUtxoPredFailure, UtxoEnv (..))
import Cardano.Ledger.Dijkstra.TxBody (DijkstraEraTxBody (..))
import Cardano.Ledger.Dijkstra.UTxO (
  DijkstraEraUTxO (..),
  getRefScriptsFromCreatedTxOuts,
  poolOwnersWitnessRequired,
 )
import Cardano.Ledger.Keys (VKey)
import Cardano.Ledger.Rules.ValidationMode (Test, runTest, runTestOnSignal)
import Cardano.Ledger.Shelley.LedgerState (UTxOState)
import qualified Cardano.Ledger.Shelley.Rules as Shelley
import Cardano.Ledger.State (EraUTxO (..), PState, ScriptsProvided (..), UTxO)
import Cardano.Ledger.TxIn (TxIn)
import Control.DeepSeq (NFData)
import Control.State.Transition.Extended (
  Embed (..),
  STS (..),
  TRC (..),
  TransitionRule,
  failureOnNonEmptySet,
  judgmentContext,
  trans,
 )
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import qualified Data.OMap.Strict as OMap
import qualified Data.OSet.Strict as OSet
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Set.NonEmpty (NonEmptySet)
import GHC.Generics (Generic)
import Lens.Micro ((&), (.~), (^.))

-- ================================

-- | Predicate failure type for the Dijkstra Era
data DijkstraUtxowPredFailure era
  = UtxoFailure (PredicateFailure (EraRule "UTXO" era))
  | InvalidWitnessesUTXOW (NonEmpty (VKey Witness))
  | -- | witnesses which failed in verifiedWits function
    MissingVKeyWitnessesUTXOW
      -- | witnesses which were needed and not supplied
      (NonEmptySet (KeyHash Witness))
  | -- | missing scripts
    MissingScriptWitnessesUTXOW (NonEmptySet ScriptHash)
  | -- | failed scripts
    ScriptWitnessNotValidatingUTXOW (NonEmptySet ScriptHash)
  | -- | hash of the full metadata
    MissingTxBodyMetadataHash TxAuxDataHash
  | -- | hash of the metadata included in the transaction body
    MissingTxMetadata TxAuxDataHash
  | ConflictingMetadataHash (Mismatch RelEQ TxAuxDataHash)
  | -- | Contains out of range values (string`s too long)
    InvalidMetadata
  | -- | extraneous scripts
    ExtraneousScriptWitnessesUTXOW (NonEmptySet ScriptHash)
  | MissingRedeemers (NonEmpty (PlutusPurpose AsItem era, ScriptHash))
  | MissingRequiredDatums
      -- | Set of missing data hashes
      (NonEmptySet DataHash)
      -- | Set of received data hashes
      (Set DataHash)
  | NotAllowedSupplementalDatums
      -- | Set of unallowed data hashes.
      (NonEmptySet DataHash)
      -- | Set of acceptable supplemental data hashes
      (Set DataHash)
  | PPViewHashesDontMatch
      (Mismatch RelEQ (StrictMaybe ScriptIntegrityHash))
  | -- | Set of transaction inputs that are TwoPhase scripts, and should have a DataHash but don't
    UnspendableUTxONoDatumHash
      (NonEmptySet TxIn)
  | -- | List of redeemers not needed
    ExtraRedeemers (NonEmpty (PlutusPurpose AsIx era))
  | -- | Embed UTXO rule failures
    MalformedScriptWitnesses (NonEmptySet ScriptHash)
  | -- | the set of malformed script witnesses
    MalformedReferenceScripts (NonEmptySet ScriptHash)
  | -- | The computed script integrity hash does not match the provided script integrity hash
    ScriptIntegrityHashMismatch
      (Mismatch RelEQ (StrictMaybe ScriptIntegrityHash))
      (StrictMaybe ByteString)
  | -- | Guards required by subtransactions but missing from top-level guards
    MissingRequiredGuards (NonEmptySet (Credential Guard))
  | -- | Guard credentials with incorrect datum presence in requiredTopLevelGuards
    MalformedGuardDatums (NonEmptySet (Credential Guard))
  deriving (Generic)

type instance EraRuleFailure "UTXOW" DijkstraEra = DijkstraUtxowPredFailure DijkstraEra

type instance EraRuleEvent "UTXOW" DijkstraEra = Alonzo.AlonzoUtxowEvent DijkstraEra

instance InjectRuleFailure "UTXOW" DijkstraUtxowPredFailure DijkstraEra

instance InjectRuleFailure "UTXOW" Conway.ConwayUtxowPredFailure DijkstraEra where
  injectFailure = conwayToDijkstraUtxowPredFailure

instance InjectRuleFailure "UTXOW" Babbage.BabbageUtxowPredFailure DijkstraEra where
  injectFailure = conwayToDijkstraUtxowPredFailure . Conway.babbageToConwayUtxowPredFailure

instance InjectRuleFailure "UTXOW" Alonzo.AlonzoUtxowPredFailure DijkstraEra where
  injectFailure = conwayToDijkstraUtxowPredFailure . Conway.alonzoToConwayUtxowPredFailure

instance InjectRuleFailure "UTXOW" Shelley.ShelleyUtxowPredFailure DijkstraEra where
  injectFailure = conwayToDijkstraUtxowPredFailure . Conway.shelleyToConwayUtxowPredFailure

instance InjectRuleFailure "UTXOW" DijkstraUtxoPredFailure DijkstraEra where
  injectFailure = UtxoFailure . injectFailure

instance InjectRuleFailure "UTXOW" Conway.ConwayUtxoPredFailure DijkstraEra where
  injectFailure = UtxoFailure . injectFailure

instance InjectRuleFailure "UTXOW" Babbage.BabbageUtxoPredFailure DijkstraEra where
  injectFailure = UtxoFailure . injectFailure

instance InjectRuleFailure "UTXOW" Alonzo.AlonzoUtxoPredFailure DijkstraEra where
  injectFailure = UtxoFailure . injectFailure

instance InjectRuleFailure "UTXOW" Alonzo.AlonzoUtxosPredFailure DijkstraEra where
  injectFailure = UtxoFailure . injectFailure

instance InjectRuleFailure "UTXOW" Conway.ConwayUtxosPredFailure DijkstraEra where
  injectFailure = UtxoFailure . injectFailure

instance InjectRuleFailure "UTXOW" Shelley.ShelleyUtxoPredFailure DijkstraEra where
  injectFailure = UtxoFailure . injectFailure

instance InjectRuleFailure "UTXOW" Allegra.AllegraUtxoPredFailure DijkstraEra where
  injectFailure = UtxoFailure . injectFailure

deriving instance
  ( ConwayEraScript era
  , Show (PredicateFailure (EraRule "UTXO" era))
  ) =>
  Show (DijkstraUtxowPredFailure era)

deriving instance
  ( ConwayEraScript era
  , Eq (PredicateFailure (EraRule "UTXO" era))
  ) =>
  Eq (DijkstraUtxowPredFailure era)

deriving instance
  ( ConwayEraScript era
  , Ord (PredicateFailure (EraRule "UTXO" era))
  ) =>
  Ord (DijkstraUtxowPredFailure era)

instance
  ( ConwayEraScript era
  , NFData (TxCert era)
  , NFData (PredicateFailure (EraRule "UTXO" era))
  ) =>
  NFData (DijkstraUtxowPredFailure era)

--------------------------------------------------------------------------------
-- UTXOW STS
--------------------------------------------------------------------------------

dijkstraUtxowTransition ::
  forall era.
  ( AlonzoEraTx era
  , DijkstraEraUTxO era
  , DijkstraEraTxBody era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  , StAnnTxCache era ~ Map.Map ScriptHash (SupportedPlutusRunnable era)
  , EraRule "UTXOW" era ~ UTXOW era
  , InjectRuleFailure "UTXOW" Shelley.ShelleyUtxowPredFailure era
  , InjectRuleFailure "UTXOW" Alonzo.AlonzoUtxowPredFailure era
  , InjectRuleFailure "UTXOW" Babbage.BabbageUtxowPredFailure era
  , InjectRuleFailure "UTXOW" DijkstraUtxowPredFailure era
  , -- Allow UTXOW to call UTXO
    Embed (EraRule "UTXO" era) (UTXOW era)
  , Environment (EraRule "UTXO" era) ~ UtxoEnv era
  , State (EraRule "UTXO" era) ~ UTxOState era
  , Signal (EraRule "UTXO" era) ~ StAnnTx TopTx era
  ) =>
  TransitionRule (EraRule "UTXOW" era)
dijkstraUtxowTransition = do
  TRC (env@(UtxoEnv _ pp pState _ originalUtxo nativeScriptFailures), u, stAnnTx) <-
    judgmentContext
  let tx = stAnnTx ^. txStAnnTxG
      scriptsProvided = scriptsProvidedStAnnTx stAnnTx

  let txBody = tx ^. bodyTxL
      subTxs = OMap.elems $ txBody ^. subTransactionsTxBodyL
      witsKeyHashes = keyHashWitnessesTxWits (tx ^. witsTxL)

  -- All lookups use originalUtxo.
  -- A subtx may consume a txout that the top-level tx references, so the UTXO threaded in the state may not contain it.

  -- scriptsNeeded for the top-level tx
  let topScriptsNeeded = scriptsNeededStAnnTx stAnnTx
      topScriptHashesNeeded = getScriptsHashesNeeded topScriptsNeeded
      subStAnnTxs = subTransactionsStAnnTx stAnnTx

  -- scriptsNeeded aggregated across all levels
  let allScriptHashesNeeded =
        Set.unions $
          topScriptHashesNeeded
            : (scriptsHashesNeededStAnnTx <$> subStAnnTxs)

  {- ∀s ∈ (txscripts txw utxo neededHashes ) ∩ Scriptph1 , validateScript s tx -}
  -- Per-level: phase-1 script validation is per-tx (script execution). LEDGER evaluates the
  -- native scripts of every level together, and passes this level's failures down.
  runTest $ failureOnNonEmptySet nativeScriptFailures Shelley.ScriptWitnessNotValidatingUTXOW

  {- neededHashes − dom(refScripts tx utxo) = dom(txwitscripts txw) -}
  -- Aggregated: missing/extraneous scripts across all levels.
  -- refScripts also includes the reference scripts in the outputs created by the batch
  -- (CIP-0172), which the spec does not account for here yet:
  -- https://github.com/IntersectMBO/formal-ledger-specifications/issues/1374
  let witnessScripts =
        Map.keysSet (tx ^. witsTxL . scriptTxWitsL)
          <> foldMap (Map.keysSet . (^. witsTxL . scriptTxWitsL)) subTxs
      allRefScriptInputs =
        txBody ^. referenceInputsTxBodyL
          <> txBody ^. inputsTxBodyL
          <> foldMap
            ( \subTx ->
                subTx ^. bodyTxL . referenceInputsTxBodyL
                  <> subTx ^. bodyTxL . inputsTxBodyL
            )
            subTxs
      refScriptsFromCreatedTxOuts = getRefScriptsFromCreatedTxOuts txBody
      refScripts =
        Map.keysSet $
          getReferenceScripts originalUtxo allRefScriptInputs <> refScriptsFromCreatedTxOuts
  runTest $ Babbage.babbageMissingScripts pp allScriptHashesNeeded refScripts witnessScripts

  {-  inputHashes ⊆  dom(txdats txw) ⊆  allowed -}
  -- Per-level: datum check for top-level tx's own spend inputs
  runTest $
    Alonzo.missingRequiredDatums scriptsProvided originalUtxo $
      if stAnnTx ^. plutusLegacyModeStAnnTxG
        then tx & bodyTxL . subTransactionsTxBodyL .~ mempty
        else tx

  {- dom (txrdmrs tx) = { rdptr txb sp | (sp, h) ∈ scriptsNeeded utxo tx,
                          h ↦ s ∈ txscripts txw, s ∈ Scriptph2} -}
  -- Per-level: redeemer indexing is per-tx
  runTest $ Alonzo.hasExactSetOfRedeemers tx scriptsProvided topScriptsNeeded

  -- check VKey witnesses
  {- ∀ (vk ↦ σ) ∈ (txwitsVKey txw), V_vk⟦ txbodyHash ⟧_σ -}
  runTestOnSignal $ Shelley.validateVerifiedWits tx

  {- witsVKeyNeeded utxo tx genDelegs ⊆ witsKeyHashes -}
  let isPhase2Valid = tx ^. isPhase2ValidTxL
  runTest $ validateDijkstraNeededWitnesses isPhase2Valid witsKeyHashes pState originalUtxo txBody

  -- check metadata hash
  {- ((adh = ◇) ∧ (ad= ◇)) ∨ (adh = hashAD ad) -}
  runTestOnSignal $ Shelley.validateMetadata pp stAnnTx

  {- ∀x ∈ range(txdats txw) ∪ range(txwitscripts txw) ∪ (⋃ ( , ,d,s) ∈ txouts tx {s, d}),
                       x ∈ Script ∪ Datum ⇒ isWellFormed x -}
  runTestOnSignal $ Babbage.validateScriptsWellFormed pp stAnnTx

  {- scriptIntegrityHash txb = hashScriptIntegrity pp (languages txw) (txrdmrs txw) -}
  -- Per-level: script integrity is per-tx (depends on that tx's redeemers and language views)
  let scriptIntegrity = mkScriptIntegrity pp tx (plutusLanguagesUsedStAnnTx stAnnTx)
  runTest $ Alonzo.checkScriptIntegrityHash tx pp scriptIntegrity

  {- TODO: Fill in from the formal spec -}
  let requiredGuards =
        Map.keysSet (txBody ^. requiredTopLevelGuardsTxBodyL)
          <> foldMap (Map.keysSet . (^. bodyTxL . requiredTopLevelGuardsTxBodyL)) subTxs
      topLevelGuards = OSet.toSet (txBody ^. guardsTxBodyL)
      missingGuards = requiredGuards `Set.difference` topLevelGuards
  runTestOnSignal $ failureOnNonEmptySet missingGuards MissingRequiredGuards

  {- TODO: Fill in from the formal spec -}
  runTest $ validateGuardDatums scriptsProvided txBody

  -- Pass through to UTXO sub-rule, carrying the original UTxO
  trans @(EraRule "UTXO" era) $ TRC (env, u, stAnnTx)

instance
  forall era.
  ( AlonzoEraTx era
  , DijkstraEraUTxO era
  , DijkstraEraTxBody era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  , StAnnTxCache era ~ Map.Map ScriptHash (SupportedPlutusRunnable era)
  , EraRule "UTXOW" era ~ UTXOW era
  , InjectRuleFailure "UTXOW" Shelley.ShelleyUtxowPredFailure era
  , InjectRuleFailure "UTXOW" Alonzo.AlonzoUtxowPredFailure era
  , InjectRuleFailure "UTXOW" Babbage.BabbageUtxowPredFailure era
  , InjectRuleFailure "UTXOW" Conway.ConwayUtxowPredFailure era
  , InjectRuleFailure "UTXOW" DijkstraUtxowPredFailure era
  , -- Allow UTXOW to call UTXO
    Embed (EraRule "UTXO" era) (UTXOW era)
  , Environment (EraRule "UTXO" era) ~ UtxoEnv era
  , State (EraRule "UTXO" era) ~ UTxOState era
  , Signal (EraRule "UTXO" era) ~ StAnnTx TopTx era
  , Eq (PredicateFailure (EraRule "UTXOS" era))
  , Show (PredicateFailure (EraRule "UTXOS" era))
  ) =>
  STS (UTXOW era)
  where
  type State (UTXOW era) = UTxOState era
  type Signal (UTXOW era) = StAnnTx TopTx era
  type Environment (UTXOW era) = UtxoEnv era
  type BaseM (UTXOW era) = ShelleyBase
  type PredicateFailure (UTXOW era) = DijkstraUtxowPredFailure era
  type Event (UTXOW era) = Alonzo.AlonzoUtxowEvent era
  transitionRules = [dijkstraUtxowTransition @era]
  initialRules = []

instance
  ( STS (UTXO era)
  , PredicateFailure (EraRule "UTXO" era) ~ DijkstraUtxoPredFailure era
  , Event (EraRule "UTXO" era) ~ Alonzo.AlonzoUtxoEvent era
  ) =>
  Embed (UTXO era) (UTXOW era)
  where
  wrapFailed = UtxoFailure
  wrapEvent = Alonzo.WrappedShelleyEraEvent . Shelley.UtxoEvent

--------------------------------------------------------------------------------
-- Serialisation
--------------------------------------------------------------------------------

instance
  ( ConwayEraScript era
  , EncCBOR (PredicateFailure (EraRule "UTXO" era))
  ) =>
  EncCBOR (DijkstraUtxowPredFailure era)
  where
  encCBOR =
    encode . \case
      UtxoFailure x -> Sum UtxoFailure 0 !> To x
      InvalidWitnessesUTXOW xs -> Sum InvalidWitnessesUTXOW 1 !> To xs
      MissingVKeyWitnessesUTXOW xs -> Sum MissingVKeyWitnessesUTXOW 2 !> To xs
      MissingScriptWitnessesUTXOW xs -> Sum MissingScriptWitnessesUTXOW 3 !> To xs
      ScriptWitnessNotValidatingUTXOW xs -> Sum ScriptWitnessNotValidatingUTXOW 4 !> To xs
      MissingTxBodyMetadataHash xs -> Sum MissingTxBodyMetadataHash 5 !> To xs
      MissingTxMetadata xs -> Sum MissingTxMetadata 6 !> To xs
      ConflictingMetadataHash mm -> Sum ConflictingMetadataHash 7 !> To mm
      InvalidMetadata -> Sum InvalidMetadata 8
      ExtraneousScriptWitnessesUTXOW xs -> Sum ExtraneousScriptWitnessesUTXOW 9 !> To xs
      MissingRedeemers x -> Sum MissingRedeemers 10 !> To x
      MissingRequiredDatums x y -> Sum MissingRequiredDatums 11 !> To x !> To y
      NotAllowedSupplementalDatums x y -> Sum NotAllowedSupplementalDatums 12 !> To x !> To y
      PPViewHashesDontMatch mm -> Sum PPViewHashesDontMatch 13 !> To mm
      UnspendableUTxONoDatumHash x -> Sum UnspendableUTxONoDatumHash 14 !> To x
      ExtraRedeemers x -> Sum ExtraRedeemers 15 !> To x
      MalformedScriptWitnesses x -> Sum MalformedScriptWitnesses 16 !> To x
      MalformedReferenceScripts x -> Sum MalformedReferenceScripts 17 !> To x
      ScriptIntegrityHashMismatch x y -> Sum ScriptIntegrityHashMismatch 18 !> To x !> To y
      MissingRequiredGuards x -> Sum MissingRequiredGuards 19 !> To x
      MalformedGuardDatums x -> Sum MalformedGuardDatums 20 !> To x

instance
  ( ConwayEraScript era
  , DecCBOR (PredicateFailure (EraRule "UTXO" era))
  ) =>
  DecCBOR (DijkstraUtxowPredFailure era)
  where
  decCBOR = decode . Summands "ConwayUtxowPred" $ \case
    0 -> SumD UtxoFailure <! From
    1 -> SumD InvalidWitnessesUTXOW <! From
    2 -> SumD MissingVKeyWitnessesUTXOW <! From
    3 -> SumD MissingScriptWitnessesUTXOW <! From
    4 -> SumD ScriptWitnessNotValidatingUTXOW <! From
    5 -> SumD MissingTxBodyMetadataHash <! From
    6 -> SumD MissingTxMetadata <! From
    7 -> SumD ConflictingMetadataHash <! From
    8 -> SumD InvalidMetadata
    9 -> SumD ExtraneousScriptWitnessesUTXOW <! From
    10 -> SumD MissingRedeemers <! From
    11 -> SumD MissingRequiredDatums <! From <! From
    12 -> SumD NotAllowedSupplementalDatums <! From <! From
    13 -> SumD PPViewHashesDontMatch <! From
    14 -> SumD UnspendableUTxONoDatumHash <! From
    15 -> SumD ExtraRedeemers <! From
    16 -> SumD MalformedScriptWitnesses <! From
    17 -> SumD MalformedReferenceScripts <! From
    18 -> SumD ScriptIntegrityHashMismatch <! From <! From
    19 -> SumD MissingRequiredGuards <! From
    20 -> SumD MalformedGuardDatums <! From
    n -> Invalid n

-- =====================================================
-- Injecting from one PredicateFailure to another

conwayToDijkstraUtxowPredFailure ::
  forall era.
  Conway.ConwayUtxowPredFailure era ->
  DijkstraUtxowPredFailure era
conwayToDijkstraUtxowPredFailure = \case
  Conway.UtxoFailure f -> UtxoFailure f
  Conway.InvalidWitnessesUTXOW ks -> InvalidWitnessesUTXOW ks
  Conway.MissingVKeyWitnessesUTXOW ks -> MissingVKeyWitnessesUTXOW ks
  Conway.MissingScriptWitnessesUTXOW hs -> MissingScriptWitnessesUTXOW hs
  Conway.ScriptWitnessNotValidatingUTXOW hs -> ScriptWitnessNotValidatingUTXOW hs
  Conway.MissingTxBodyMetadataHash dh -> MissingTxBodyMetadataHash dh
  Conway.MissingTxMetadata dh -> MissingTxMetadata dh
  Conway.ConflictingMetadataHash mm -> ConflictingMetadataHash mm
  Conway.InvalidMetadata -> InvalidMetadata
  Conway.ExtraneousScriptWitnessesUTXOW hs -> ExtraneousScriptWitnessesUTXOW hs
  Conway.MissingRedeemers pps -> MissingRedeemers pps
  Conway.MissingRequiredDatums hs1 hs2 -> MissingRequiredDatums hs1 hs2
  Conway.NotAllowedSupplementalDatums hs1 hs2 -> NotAllowedSupplementalDatums hs1 hs2
  Conway.PPViewHashesDontMatch mm -> PPViewHashesDontMatch mm
  Conway.UnspendableUTxONoDatumHash txs -> UnspendableUTxONoDatumHash txs
  Conway.ExtraRedeemers pps -> ExtraRedeemers pps
  Conway.MalformedScriptWitnesses hs -> MalformedScriptWitnesses hs
  Conway.MalformedReferenceScripts hs -> MalformedReferenceScripts hs
  Conway.ScriptIntegrityHashMismatch mm f -> ScriptIntegrityHashMismatch mm f

-- | Validate that @requiredTopLevelGuards@ datums are consistent with the
-- credential kind: Plutus-script credentials must carry a datum; key-hash and
-- native-script credentials must not. Shared by the top-level UTXOW rule and the
-- sub-transaction SUBUTXOW rule (injected there as a `DijkstraUtxowPredFailure`).
validateGuardDatums ::
  DijkstraEraTxBody era =>
  ScriptsProvided era ->
  TxBody l era ->
  Test (DijkstraUtxowPredFailure era)
validateGuardDatums (ScriptsProvided scripts) txBody =
  failureOnNonEmptySet malformed MalformedGuardDatums
  where
    malformed =
      Map.foldlWithKey' accum mempty (txBody ^. requiredTopLevelGuardsTxBodyL)
    accum acc cred mbDatum =
      case credScriptHash cred of
        Nothing ->
          -- Key hash: datum must be SNothing
          case mbDatum of
            SNothing -> acc
            SJust _ -> Set.insert cred acc
        Just scriptHash ->
          case Map.lookup scriptHash scripts of
            Just script
              | isNativeScript script ->
                  -- Native script: datum must be SNothing
                  case mbDatum of
                    SNothing -> acc
                    SJust _ -> Set.insert cred acc
              | otherwise ->
                  -- Plutus script: datum must be SJust
                  case mbDatum of
                    SJust _ -> acc
                    SNothing -> Set.insert cred acc
            Nothing -> acc

-- | Like `Shelley.validateNeededWitnesses`, except that the owners of a pool
-- are not required to witness a phase-2 invalid transaction.
validateDijkstraNeededWitnesses ::
  (EraTx era, ConwayEraTxBody era) =>
  IsPhase2Valid ->
  Set (KeyHash Witness) ->
  PState era ->
  UTxO era ->
  TxBody l era ->
  Test (Shelley.ShelleyUtxowPredFailure era)
validateDijkstraNeededWitnesses isPhase2Valid witsKeyHashes pState utxo txBody =
  failureOnNonEmptySet
    (getConwayWitsVKeyNeededWith ownersWitnessRequired utxo txBody `Set.difference` witsKeyHashes)
    Shelley.MissingVKeyWitnessesUTXOW
  where
    ownersWitnessRequired = case isPhase2Valid of
      Phase2Valid -> poolOwnersWitnessRequired pState
      Phase2Invalid -> const False

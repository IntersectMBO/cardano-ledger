{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Dijkstra (
  DijkstraEra,
  ApplyTxError (..),
  DijkstraApplyBlock (..),
  applyEndorserBlockEither,
  applyEndorserBlockNoValidation,
  EraEndorserBlockBuilder (..),
  EbBuilderState,
  EbBuilderResult (..),
  InvalidEndorserBlockReferences (..),
  EndorserBlockTransitionError (EndorserBlockTransitionError),
  mkDijkstraBlockEnv,
  mkDijkstraStAnnTopTx,
  DijkstraForecast (..),
  DijkstraEraForecast (..),
) where

import Cardano.Ledger.Alonzo.Plutus.Context (
  ContextError,
  EraPlutusContext (mkTxInfoResult),
  LedgerLevelTxInfo (..),
  LedgerTxInfo (..),
  SupportedPlutusRunnable (..),
  toScriptHashByPurpose,
 )
import Cardano.Ledger.Alonzo.Plutus.Evaluate (
  scriptsWithContextFromLedgerTxInfo,
  scriptsWithContextFromLedgerTxInfoWithResult,
 )
import Cardano.Ledger.Alonzo.Plutus.TxInfo (AlonzoContextError)
import Cardano.Ledger.Alonzo.UTxO (
  AlonzoEraUTxO,
  AlonzoScriptsNeeded,
  resolveNeededPlutusScriptsWithPurpose,
 )
import Cardano.Ledger.BaseTypes (Inject (inject), TxIx (..))
import Cardano.Ledger.Binary (DecCBOR, EncCBOR)
import Cardano.Ledger.Block (EraBlockHeader, LeiosBbodySignal (..), LeiosEraBlockHeader)
import Cardano.Ledger.Conway.Governance (RunConwayRatify)
import Cardano.Ledger.Dijkstra.Block (
  DijkstraApplyBlock (..),
  EndorserBlockTransitionError (..),
  InvalidEndorserBlockReferences (..),
  applyEndorserBlockEither,
  applyEndorserBlockNoValidation,
 )
import Cardano.Ledger.Dijkstra.Block.Endorser ()
import Cardano.Ledger.Dijkstra.Block.Endorser.Builder (
  EbBuilderResult (..),
  EbBuilderState,
  EraEndorserBlockBuilder (..),
  finalizeEbBuilderDijkstra,
  mkInitEbBuilderStateDijkstra,
  snocValidatedTxEbBuilderDijkstra,
 )
import Cardano.Ledger.Dijkstra.BlockBody ()
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Era
import Cardano.Ledger.Dijkstra.Forecast (
  DijkstraEraForecast (..),
  DijkstraForecast (..),
 )
import Cardano.Ledger.Dijkstra.Genesis ()
import Cardano.Ledger.Dijkstra.Governance ()
import Cardano.Ledger.Dijkstra.Rules (
  DijkstraLedgerPredFailure,
  DijkstraMempoolPredFailure (LedgerFailure),
 )
import qualified Cardano.Ledger.Dijkstra.Rules as Dijkstra
import Cardano.Ledger.Dijkstra.Scripts ()
import Cardano.Ledger.Dijkstra.State.CertState ()
import Cardano.Ledger.Dijkstra.State.Stake ()
import Cardano.Ledger.Dijkstra.Transition ()
import Cardano.Ledger.Dijkstra.Translation ()
import Cardano.Ledger.Dijkstra.Tx (DijkstraStAnnTx (..))
import Cardano.Ledger.Dijkstra.TxBody ()
import Cardano.Ledger.Dijkstra.TxInfo ()
import Cardano.Ledger.Dijkstra.TxWits ()
import Cardano.Ledger.Dijkstra.UTxO (batchNonDistinctRefScriptsSize)
import Cardano.Ledger.Plutus (Language (..), plutusLanguage)
import Cardano.Ledger.Shelley.API (
  ApplyBlock (..),
  ApplyTick (..),
  ApplyTx (..),
  defaultApplyTxWithValidation,
  defaultReapplyValidatedTx,
 )
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.Shelley.State
import Cardano.Slotting.EpochInfo (EpochInfo)
import Cardano.Slotting.Time (SystemStart)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import GHC.Generics (Generic)
import Lens.Micro

instance ApplyTx DijkstraEra where
  newtype ApplyTxError DijkstraEra = DijkstraApplyTxError (NonEmpty (DijkstraMempoolPredFailure DijkstraEra))
    deriving (Eq, Show)
    deriving newtype (EncCBOR, DecCBOR, Semigroup, Generic)

  mkStAnnTx = mkDijkstraStAnnTopTx

  internalApplyTxWithValidation = defaultApplyTxWithValidation @"MEMPOOL" DijkstraApplyTxError

  internalReapplyValidatedTx = defaultReapplyValidatedTx @"MEMPOOL" DijkstraApplyTxError

instance ApplyTick DijkstraEra

instance (EraBlockHeader h DijkstraEra, LeiosEraBlockHeader h DijkstraEra) => ApplyBlock h DijkstraEra where
  type BlockEnv DijkstraEra = Dijkstra.BbodyEnv DijkstraEra
  mkBlockEnv = mkDijkstraBlockEnv
  wrapBlockSignal = LeiosBbodySignal

instance
  (EraBlockHeader h DijkstraEra, LeiosEraBlockHeader h DijkstraEra) =>
  DijkstraApplyBlock h DijkstraEra

instance RunConwayRatify DijkstraEra

instance EraEndorserBlockBuilder DijkstraEra where
  mkInitEbBuilderState = mkInitEbBuilderStateDijkstra
  snocValidatedTxEbBuilder = snocValidatedTxEbBuilderDijkstra
  finalizeEbBuilder = finalizeEbBuilderDijkstra

instance Inject (NonEmpty (DijkstraMempoolPredFailure DijkstraEra)) (ApplyTxError DijkstraEra) where
  inject = DijkstraApplyTxError

instance Inject (NonEmpty (DijkstraLedgerPredFailure DijkstraEra)) (ApplyTxError DijkstraEra) where
  inject = DijkstraApplyTxError . fmap LedgerFailure

mkDijkstraBlockEnv ::
  EraGov era =>
  NewEpochState era ->
  Dijkstra.BbodyEnv era
mkDijkstraBlockEnv NewEpochState {nesEs} =
  Dijkstra.BbodyEnv
    { Dijkstra.bbePParams = nesEs ^. curPParamsEpochStateL
    , Dijkstra.bbeChainAccountState = esChainAccountState nesEs
    , Dijkstra.bbeLeiosCommittee = nesEs ^. esSnapshotsL . ssStakeSetL . ssLeiosCommitteeL
    }

mkDijkstraStAnnTopTx ::
  ( AlonzoEraUTxO era
  , AlonzoEraTx era
  , DijkstraEraTxBody era
  , EraPlutusContext era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  , Inject (AlonzoContextError era) (ContextError era)
  ) =>
  EpochInfo (Either Text) ->
  SystemStart ->
  PParams era ->
  UTxO era ->
  Map.Map ScriptHash (SupportedPlutusRunnable era) ->
  Tx TopTx era ->
  DijkstraStAnnTx TopTx era
mkDijkstraStAnnTopTx ei sysStart pp utxo stAnnTxCache tx =
  let
    txBody = tx ^. bodyTxL
    protVer = pp ^. ppProtocolVersionL
    scriptsNeeded = getScriptsNeeded utxo txBody
    scriptsProvided = getScriptsProvided utxo tx
    (newStAnnTxCache, plutusScriptsUsed) =
      resolveNeededPlutusScriptsWithPurpose protVer scriptsProvided scriptsNeeded stAnnTxCache
    -- Plutus contexts of this transaction and all of its sub-transactions get private copies
    -- of the outputs they read, so whatever they decode (eg. inline datums) is shared within
    -- this transaction, but never ends up in the UTxO, where these outputs may be shared with
    -- the ledger tables. `allInputsTxBodyF` includes inputs of all sub-transactions.
    txInfoUTxO = resetUTxOCache $ txInsFilter utxo (txBody ^. allInputsTxBodyF)
    -- We do not need to fold over sub-transactions in order to get updated cache, since
    -- `getScriptsProvided` is recursive and will collect all scripts from sub-transactions.
    -- Sub-transactions only need the outputs they read, so they get `txInfoUTxO`.
    stAnnSubTxs =
      zipWith
        (mkDijkstraStAnnSubTx ei sysStart pp txInfoUTxO scriptsProvided newStAnnTxCache)
        [TxIx 0 ..]
        (toList (txBody ^. subTransactionsTxBodyL))
    ledgerTxInfo =
      LedgerTxInfo
        { ltiProtVer = protVer
        , ltiEpochInfo = ei
        , ltiSystemStart = sysStart
        , ltiUTxO = txInfoUTxO
        , ltiTx = tx
        , ltiScriptsUsed = plutusScriptsUsed
        , ltiScriptHashesUsed = toScriptHashByPurpose plutusScriptsUsed
        , ltiLevelTxInfo =
            LedgerTopTxInfo $
              Map.fromList
                [ (txIdTx dsastTx, dsastTxInfoResult)
                | DijkstraStAnnSubTx {dsastTx, dsastTxInfoResult} <- stAnnSubTxs
                ]
        }
    languagesUsed =
      Set.fromList [plutusLanguage spr | (_, SupportedPlutusRunnable spr) <- plutusScriptsUsed]
   in
    DijkstraStAnnTopTx
      { dsattTx = tx
      , dsattRefScriptsSize = batchNonDistinctRefScriptsSize utxo tx
      , dsattExUnits = getTotalExUnits tx
      , dsattScriptsNeeded = scriptsNeeded
      , dsattScriptsProvided = scriptsProvided
      , dsattPlutusLegacyMode = not $ Set.null $ Set.filter (<= PlutusV3) languagesUsed
      , dsattPlutusRunnableCache = newStAnnTxCache
      , dsattPlutusLanguagesUsed = languagesUsed
      , dsattPlutusScriptsWithContext =
          scriptsWithContextFromLedgerTxInfo ledgerTxInfo (pp ^. ppCostModelsL)
      , dsattSubTransactions = stAnnSubTxs
      , dsattUTxO = utxo
      , dsattLedgerTxInfo = ledgerTxInfo
      }

mkDijkstraStAnnSubTx ::
  ( AlonzoEraUTxO era
  , AlonzoEraTx era
  , EraPlutusContext era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  , Inject (AlonzoContextError era) (ContextError era)
  ) =>
  EpochInfo (Either Text) ->
  SystemStart ->
  PParams era ->
  -- | Only needs the outputs that the sub-transaction reads. `mkDijkstraStAnnTopTx` passes
  -- the copy it gives to the Plutus contexts, after `resetUTxOCache`.
  UTxO era ->
  ScriptsProvided era ->
  Map.Map ScriptHash (SupportedPlutusRunnable era) ->
  TxIx ->
  Tx SubTx era ->
  DijkstraStAnnTx SubTx era
mkDijkstraStAnnSubTx ei sysStart pp utxo scriptsProvided plutusScriptsCache txIx tx =
  let
    protVer = pp ^. ppProtocolVersionL
    scriptsNeeded = getScriptsNeeded utxo (tx ^. bodyTxL)
    (_, plutusScriptsUsed) =
      resolveNeededPlutusScriptsWithPurpose protVer scriptsProvided scriptsNeeded plutusScriptsCache
    ledgerTxInfo =
      LedgerTxInfo
        { ltiProtVer = protVer
        , ltiEpochInfo = ei
        , ltiSystemStart = sysStart
        , ltiUTxO = utxo
        , ltiTx = tx
        , ltiScriptsUsed = plutusScriptsUsed
        , ltiScriptHashesUsed = toScriptHashByPurpose plutusScriptsUsed
        , ltiLevelTxInfo = LedgerSubTxInfo txIx
        }
    txInfoResult = mkTxInfoResult ledgerTxInfo
   in
    DijkstraStAnnSubTx
      { dsastTx = tx
      , dsastScriptsNeeded = scriptsNeeded
      , dsastScriptsHashesNeeded = getScriptsHashesNeeded scriptsNeeded
      , dsastScriptsProvided = scriptsProvided
      , dsastTxInfoResult = txInfoResult
      , dsastPlutusLanguagesUsed =
          Set.fromList [plutusLanguage spr | (_, SupportedPlutusRunnable spr) <- plutusScriptsUsed]
      , dsastPlutusRunnableCache = plutusScriptsCache
      , dsastPlutusScriptsWithContext =
          scriptsWithContextFromLedgerTxInfoWithResult
            ledgerTxInfo
            txInfoResult
            (pp ^. ppCostModelsL)
      , dsastLedgerTxInfo = ledgerTxInfo
      }

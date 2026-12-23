{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Cardano.Ledger.Api.Scripts.ExUnits (
  TransactionScriptFailure (..),
  evalTxExUnits,
  evalStAnnTxExUnits,
  RedeemerReport,
  evalTxExUnitsWithLogs,
  evalStAnnTxExUnitsWithLogs,
  RedeemerReportWithLogs,
  evalSubTxExUnits,
  evalSubTxExUnitsWithLogs,
) where

import Cardano.Ledger.Alonzo.Core
import Cardano.Ledger.Alonzo.Plutus.Context (EraPlutusContext)
import Cardano.Ledger.Alonzo.Plutus.Evaluate (
  RedeemerReport,
  RedeemerReportWithLogs,
  TransactionScriptFailure (..),
  evalStAnnTxExUnits,
  evalStAnnTxExUnitsWithLogs,
 )
import Cardano.Ledger.Alonzo.UTxO (AlonzoEraUTxO, AlonzoScriptsNeeded)
import Cardano.Ledger.Dijkstra.Core (DijkstraEraTxBody (..))
import Cardano.Ledger.Dijkstra.UTxO (DijkstraEraUTxO (..))
import Cardano.Ledger.Shelley.API.Mempool (ApplyTx (mkStAnnTx))
import Cardano.Ledger.State (ScriptsNeeded, UTxO)
import Cardano.Slotting.EpochInfo (EpochInfo)
import Cardano.Slotting.Time (SystemStart)
import qualified Data.Map.Strict as Map
import qualified Data.OMap.Strict as OMap
import Data.Text (Text)
import Lens.Micro

-- | Evaluate the execution budgets needed for all the redeemers in
--  a given transaction. If a redeemer is invalid, a failure is returned instead.
--
--  The execution budgets in the supplied transaction are completely ignored.
--  The results of 'evalTxExUnitsWithLogs' are intended to replace them.
evalTxExUnits ::
  forall era.
  ( AlonzoEraTx era
  , ApplyTx era
  , AlonzoEraUTxO era
  , EraPlutusContext era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  ) =>
  PParams era ->
  -- | The transaction.
  Tx TopTx era ->
  -- | The current UTxO set (or the relevant portion for the transaction).
  UTxO era ->
  -- | The epoch info, used to translate slots to POSIX time for plutus.
  EpochInfo (Either Text) ->
  -- | The start time of the given block chain.
  SystemStart ->
  -- | We return a map from redeemer pointers to either a failure or a
  --  sufficient execution budget.
  RedeemerReport era
evalTxExUnits pp tx utxo epochInfo systemStart =
  Map.map (fmap snd) $ evalTxExUnitsWithLogs pp tx utxo epochInfo systemStart

-- | Evaluate the execution budgets needed for all the redeemers in
--  a given transaction.
--
--  The execution budgets in the supplied transaction are completely ignored.
--  The results of 'evalTxExUnitsWithLogs' are intended to replace them.
--
--  Only the redeemers of the top-level transaction are evaluated. Sub-transactions only
--  contribute to the context of the top-level scripts, for example the guards. Use
--  'evalStAnnTxExUnitsWithLogs' to evaluate the redeemers of a sub-transaction.
evalTxExUnitsWithLogs ::
  forall era.
  ( AlonzoEraTx era
  , ApplyTx era
  , AlonzoEraUTxO era
  , EraPlutusContext era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  ) =>
  PParams era ->
  -- | The transaction.
  Tx TopTx era ->
  -- | The current UTxO set (or the relevant portion for the transaction).
  UTxO era ->
  -- | The epoch info, used to translate slots to POSIX time for plutus.
  EpochInfo (Either Text) ->
  -- | The start time of the given block chain.
  SystemStart ->
  -- | We return a map from redeemer pointers to either a failure or a sufficient
  --  execution budget with logs of the script.  Otherwise, we return a 'TranslationError'
  --  manifesting from failed attempts to construct a valid execution context for the
  --  given transaction.
  --
  --  Unlike `evalTxExUnits`, this function also returns evaluation logs, useful for
  --  debugging.
  RedeemerReportWithLogs era
evalTxExUnitsWithLogs pp tx utxo epochInfo systemStart =
  evalStAnnTxExUnitsWithLogs
    (mkStAnnTx epochInfo systemStart pp utxo mempty tx)
    (pp ^. ppMaxTxExUnitsL)
    (pp ^. ppCostModelsL)

-- | Evaluate the execution budgets needed for all the redeemers of a sub-transaction on its
--  own, without the rest of its batch. This lets the builder of a sub-transaction estimate its
--  execution units before signing it, since the script integrity hash commits to them.
--
--  The sub-transaction is evaluated as the only sub-transaction of an otherwise empty
--  top-level transaction. The estimate therefore matches the one within the batch, unless:
--
--  * a script inspects the index of its sub-transaction, which is always @0@ here, or
--  * a script is provided by another transaction of the batch, in which case its redeemer
--    fails with 'MissingScript'.
--
--  The execution budgets in the supplied sub-transaction are completely ignored.
evalSubTxExUnits ::
  forall era.
  ( AlonzoEraTx era
  , ApplyTx era
  , DijkstraEraTxBody era
  , DijkstraEraUTxO era
  , EraPlutusContext era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  ) =>
  PParams era ->
  -- | The sub-transaction.
  Tx SubTx era ->
  -- | The current UTxO set (or the relevant portion for the sub-transaction).
  UTxO era ->
  -- | The epoch info, used to translate slots to POSIX time for plutus.
  EpochInfo (Either Text) ->
  -- | The start time of the given block chain.
  SystemStart ->
  -- | We return a map from redeemer pointers to either a failure or a
  --  sufficient execution budget.
  RedeemerReport era
evalSubTxExUnits pp subTx utxo epochInfo systemStart =
  Map.map (fmap snd) $ evalSubTxExUnitsWithLogs pp subTx utxo epochInfo systemStart

-- | Same as `evalSubTxExUnits`, but also returns the evaluation logs, useful for debugging.
evalSubTxExUnitsWithLogs ::
  forall era.
  ( AlonzoEraTx era
  , ApplyTx era
  , DijkstraEraTxBody era
  , DijkstraEraUTxO era
  , EraPlutusContext era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  ) =>
  PParams era ->
  -- | The sub-transaction.
  Tx SubTx era ->
  -- | The current UTxO set (or the relevant portion for the sub-transaction).
  UTxO era ->
  -- | The epoch info, used to translate slots to POSIX time for plutus.
  EpochInfo (Either Text) ->
  -- | The start time of the given block chain.
  SystemStart ->
  RedeemerReportWithLogs era
evalSubTxExUnitsWithLogs pp subTx utxo epochInfo systemStart =
  -- There is exactly one sub-transaction
  foldMap evalSubStAnnTx . subTransactionsStAnnTx $
    mkStAnnTx epochInfo systemStart pp utxo mempty topTx
  where
    topTx = mkBasicTx mkBasicTxBody & bodyTxL . subTransactionsTxBodyL .~ OMap.singleton subTx
    evalSubStAnnTx subStAnnTx =
      evalStAnnTxExUnitsWithLogs subStAnnTx (pp ^. ppMaxTxExUnitsL) (pp ^. ppCostModelsL)

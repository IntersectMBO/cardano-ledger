{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Native-script evaluation for a whole batch: the interface shared by
-- "Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV1" and
-- "Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV2", and the levels of a batch as LEDGER
-- hands them to the evaluator.
--
-- An evaluator takes every level of a batch, and returns for each level the needed native
-- scripts that fail there: the ones @ScriptWitnessNotValidatingUTXOW@ (at the top level) or
-- @SubScriptWitnessNotValidatingUTXOW@ (in a sub-transaction) reports. LEDGER evaluates
-- once, before SUBLEDGERS, and each level's UTXOW or SUBUTXOW reads its own failures from
-- its rule environment. Nothing is kept in the annotated transaction, so re-validation
-- evaluates again.
module Cardano.Ledger.Dijkstra.NativeScripts (
  NativeContext (..),
  txNativeContext,
  LevelKey (..),
  Level (..),
  levelsStAnnTx,
  NativeScriptFailures (..),
  failuresAt,
) where

import Cardano.Ledger.Allegra.Scripts (ValidityInterval)
import Cardano.Ledger.Allegra.TxBody (AllegraEraTxBody (..))
import Cardano.Ledger.Alonzo.UTxO (AlonzoEraUTxO (..))
import Cardano.Ledger.Core
import Cardano.Ledger.Credential (Credential)
import Cardano.Ledger.Dijkstra.TxBody (DijkstraEraTxBody (..))
import Cardano.Ledger.Dijkstra.UTxO (DijkstraEraUTxO (..))
import Cardano.Ledger.Keys (witVKeyHash)
import Cardano.Ledger.State (EraUTxO (..), ScriptsProvided (..))
import Cardano.Ledger.TxIn (TxId)
import Control.DeepSeq (NFData (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.OSet.Strict (OSet)
import Data.Set (Set)
import qualified Data.Set as Set
import GHC.Generics (Generic)
import Lens.Micro ((^.))

-- | What a native script reads from the transaction it is evaluated for. A script's result
-- depends only on the script and on this context.
data NativeContext = NativeContext
  { ncKeyHashes :: !(Set (KeyHash Witness))
  , ncInterval :: !ValidityInterval
  , ncGuards :: !(OSet (Credential Guard))
  }
  deriving (Eq, Show, Generic, NFData)

-- | The context 'Cardano.Ledger.Dijkstra.Tx.validateDijkstraNativeScript' evaluates a
-- script in.
txNativeContext :: (EraTx era, DijkstraEraTxBody era) => Tx l era -> NativeContext
txNativeContext tx =
  NativeContext
    { ncKeyHashes = Set.map witVKeyHash (tx ^. witsTxL . addrTxWitsL)
    , ncInterval = tx ^. bodyTxL . vldtTxBodyL
    , ncGuards = tx ^. bodyTxL . guardsTxBodyL
    }

-- | A level of a batch: the top-level transaction, or one of its sub-transactions.
data LevelKey
  = TopLevel
  | SubLevel !TxId
  deriving (Eq, Ord, Show, Generic, NFData)

-- | A level, with what its native-script check needs: the inputs of
-- 'Cardano.Ledger.Babbage.Rules.validateFailedBabbageScripts', with the transaction
-- replaced by its context. The keys of the levels of a batch are distinct.
data Level era = Level
  { levelKey :: !LevelKey
  , levelContext :: !NativeContext
  , levelScriptsProvided :: !(Map ScriptHash (Script era))
  -- ^ Every script the level can use, native or not, needed or not
  , levelScriptsNeeded :: !(Set ScriptHash)
  -- ^ The hashes of the scripts the level needs, provided or not
  }

deriving instance Show (Script era) => Show (Level era)

instance NFData (Script era) => NFData (Level era) where
  rnf (Level key context provided needed) =
    rnf key `seq` rnf context `seq` rnf provided `seq` rnf needed

-- | The levels of a batch, top level first, each with the inputs its native-script check
-- used when UTXOW and SUBUTXOW evaluated the scripts themselves.
levelsStAnnTx ::
  (DijkstraEraUTxO era, DijkstraEraTxBody era) =>
  StAnnTx TopTx era ->
  [Level era]
levelsStAnnTx stAnnTx =
  mkLevel TopLevel (getScriptsHashesNeeded (scriptsNeededStAnnTx stAnnTx)) stAnnTx
    : [ mkLevel
          (SubLevel (txIdTx (subStAnnTx ^. txStAnnTxG)))
          (scriptsHashesNeededStAnnTx subStAnnTx)
          subStAnnTx
      | subStAnnTx <- subTransactionsStAnnTx stAnnTx
      ]

mkLevel ::
  (AlonzoEraUTxO era, DijkstraEraTxBody era) =>
  LevelKey ->
  Set ScriptHash ->
  StAnnTx l era ->
  Level era
mkLevel key needed stAnnTx =
  let ScriptsProvided provided = scriptsProvidedStAnnTx stAnnTx
   in Level
        { levelKey = key
        , levelContext = txNativeContext (stAnnTx ^. txStAnnTxG)
        , levelScriptsProvided = provided
        , levelScriptsNeeded = needed
        }

-- | The needed native scripts that fail, by level. Levels where none fail are left out.
newtype NativeScriptFailures = NativeScriptFailures (Map LevelKey (Set ScriptHash))
  deriving stock (Eq, Show)
  deriving newtype (NFData)

-- | The needed native scripts that fail at a level.
failuresAt :: LevelKey -> NativeScriptFailures -> Set ScriptHash
failuresAt key (NativeScriptFailures failures) = Map.findWithDefault Set.empty key failures

{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | The native-script evaluation the ledger did before
-- "Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV2": each level evaluates its needed
-- native scripts one at a time, with 'evalDijkstraNativeScript'. This is
-- 'Cardano.Ledger.Babbage.Rules.validateFailedBabbageScripts', which UTXOW and SUBUTXOW
-- used to run, applied to every level of the batch.
--
-- It is the reference for EvaluatorV2: both must give the same result on every batch.
module Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV1 (
  evaluateV1,
) where

import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra.NativeScripts (
  Level (..),
  NativeContext (..),
  NativeScriptFailures (..),
 )
import Cardano.Ledger.Dijkstra.Scripts (
  DijkstraEraScript,
  DijkstraNativeScript,
  evalDijkstraNativeScript,
 )
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

evaluateV1 ::
  (DijkstraEraScript era, NativeScript era ~ DijkstraNativeScript era) =>
  [Level era] ->
  NativeScriptFailures
evaluateV1 levels =
  NativeScriptFailures . Map.filter (not . Set.null) $
    Map.fromListWith Set.union [(levelKey level, levelFailures level) | level <- levels]

-- | The needed native scripts that fail at one level: the body of
-- 'Cardano.Ledger.Babbage.Rules.validateFailedBabbageScripts', where
-- 'validateNativeScript' is 'evalDijkstraNativeScript' in the level's context.
levelFailures ::
  (DijkstraEraScript era, NativeScript era ~ DijkstraNativeScript era) =>
  Level era ->
  Set ScriptHash
levelFailures (Level _ (NativeContext keyHashes interval guards) scriptsProvided neededHashes) =
  Map.keysSet $
    Map.filterWithKey
      ( \scriptHash script ->
          case getNativeScript script of
            Nothing -> False
            Just nativeScript ->
              let scriptIsNeeded = scriptHash `Set.member` neededHashes
                  scriptDoesNotValidate =
                    not (evalDijkstraNativeScript keyHashes interval guards nativeScript)
               in scriptIsNeeded && scriptDoesNotValidate
      )
      scriptsProvided

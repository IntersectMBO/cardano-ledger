{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

-- | Benchmarks for the native-script batch-amplification issue: a native script referenced
-- once in a batch is needed by every sub-transaction that uses it.
--
-- * @apply/<workload>@ and @reapply/<workload>@ time the ledger's validation and
--   re-validation of each workload, with the evaluator LEDGER runs, EvaluatorV2.
-- * @eval/<workload>/v1@ and @eval/<workload>/v2@ time the two native-script evaluators on
--   the levels of each workload. Everything else LEDGER does is the same for both, so the
--   difference between them is the difference a whole validation would see.
--
-- Every workload is checked to be accepted by the ledger before anything is timed.
--
-- Run with:
--
-- > cabal bench cardano-ledger-dijkstra:bench:bench
--
-- All workloads and scripts are built in memory.
module Main (main) where

import Bench.Cardano.Ledger.Dijkstra.NativeScripts.Fixture
import Bench.Cardano.Ledger.Dijkstra.NativeScripts.Generate
import Cardano.Ledger.BaseTypes (Globals (..), StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Dijkstra (DijkstraEra, mkDijkstraStAnnTopTx)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.NativeScripts (
  Level (..),
  LevelKey (..),
  NativeContext (..),
  levelsStAnnTx,
 )
import Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV1 (evaluateV1)
import Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV2 (evaluateV2)
import Cardano.Ledger.MempoolTx (unwrapMempoolTx)
import Cardano.Ledger.Shelley.API.Mempool (ApplyTx, applyTxWithFullValidation, reapplyValidatedTx)
import Cardano.Ledger.Shelley.LedgerState (LedgerState)
import Cardano.Ledger.Shelley.Rules (LedgerEnv (..))
import Cardano.Ledger.Shelley.Scripts (pattern RequireMOf, pattern RequireSignature)
import Cardano.Ledger.State (utxoG)
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Control.Monad (forM)
import Criterion.Main (Benchmark, bench, bgroup, defaultMain, nf)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as SSeq
import qualified Data.Set as Set
import Lens.Micro ((^.))
import Test.Cardano.Ledger.Core.KeyPair (KeyPair (..), mkKeyPair)
import Text.Printf (printf)

main :: IO ()
main = do
  -- Building a fixture checks that the ledger accepts its transaction.
  w1 <- mkGenerated "W1" [w1Script] w1Script w1Tx
  w2 <- mkGenerated "W2" w2Scripts w1Script w2Tx
  w3 <- mkGenerated "W3" [w3Script] w3Script w3Tx
  w4 <- mkGenerated "W4-sigs" [w4Script] w4Script w4Tx
  w5 <- mkGenerated "W5-guards" [w5Script] w5Script w5Tx
  w6 <- mkGenerated "W6-mixed" [w6Script] w6Script w6Tx
  w7 <- mkGenerated "W7-mof" [w7Script] w7Script w7Tx
  w8 <- mkGenerated "W8-multi" w8Scripts w8LockingScript w8Tx
  w9 <- mkGenerated "W9-deep" [w9Script] w9Script w9Tx
  -- The control spends the same script-locked inputs as W1, from a single top-level
  -- transaction.
  let w1BatchTx = unwrapMempoolTx (fxTx w1)
      w1LockedInputs =
        Set.toList $
          foldMap (^. bodyTxL . inputsTxBodyL) (w1BatchTx ^. bodyTxL . subTransactionsTxBodyL)
  w1RefInput <- case Set.toList (w1BatchTx ^. bodyTxL . referenceInputsTxBodyL) of
    [txIn] -> pure txIn
    _ -> fail "W1 is expected to have a single reference input"
  controlDijkstra <-
    either fail pure $
      mkControlFixture "control-dijkstra" dijkstraPParams w1Script w1RefInput w1LockedInputs
  controlConway <-
    either fail pure $
      mkControlFixture "control-conway" conwayPParams w1ScriptConway w1RefInput w1LockedInputs

  let dijkstraFixtures = [w1, w2, w3, w4, w5, w6, w7, w8, w9, controlDijkstra]
  putStrLn "The ledger accepts every workload."
  putStrLn ""
  printStats $
    [(fxName fx, fxStats fx) | fx <- dijkstraFixtures]
      ++ [(fxName controlConway, fxStats controlConway)]

  levelsByFixture <- forM dijkstraFixtures $ \fx -> (,) (fxName fx) <$> evaluate (force (fixtureLevels fx))
  multisig <- evaluate (force multisigLevels)

  defaultMain
    [ bgroup "apply" $
        [benchApply (fxName fx) fx | fx <- dijkstraFixtures]
          ++ [benchApply (fxName controlConway) controlConway]
    , bgroup "reapply" $
        [benchReapply (fxName fx) fx | fx <- dijkstraFixtures]
          ++ [benchReapply (fxName controlConway) controlConway]
    , bgroup "eval" $
        [benchEvaluators name levels | (name, levels) <- levelsByFixture]
          ++ [benchEvaluators "multisig" multisig]
    ]
  where
    mkGenerated name refScripts lockingScript tx =
      either fail pure $ mkTxFixture name refScripts lockingScript tx

-- | The levels of a workload, as LEDGER hands them to the evaluator.
fixtureLevels :: Fixture DijkstraEra -> [Level DijkstraEra]
fixtureLevels fx =
  levelsStAnnTx $
    mkDijkstraStAnnTopTx
      (epochInfo (fxGlobals fx))
      (systemStart (fxGlobals fx))
      (ledgerPp (fxEnv fx))
      (fxState fx ^. utxoG)
      mempty
      (unwrapMempoolTx (fxTx fx))

-- | A 3-of-5 multisig, the kind of native script an ordinary transaction uses, needed once
-- by a transaction signed by three of its keys.
multisigLevels :: [Level DijkstraEra]
multisigLevels =
  [ Level
      { levelKey = TopLevel
      , levelContext =
          NativeContext
            { ncKeyHashes = Set.fromList (take 3 keyHashes)
            , ncInterval = ValidityInterval SNothing SNothing
            , ncGuards = mempty
            }
      , levelScriptsProvided = Map.singleton scriptHash script
      , levelScriptsNeeded = Set.singleton scriptHash
      }
  ]
  where
    keyHashes = [hashKey (vKey (mkKeyPair i)) | i <- [1 .. 5]]
    script = fromNativeScript (RequireMOf 3 (SSeq.fromList (map RequireSignature keyHashes)))
    scriptHash = hashScript @DijkstraEra script

benchEvaluators :: String -> [Level DijkstraEra] -> Benchmark
benchEvaluators name levels =
  bgroup
    name
    [ bench "v1" $ nf evaluateV1 levels
    , bench "v2" $ nf evaluateV2 levels
    ]

-- | Full mempool validation, as when a transaction is first submitted.
benchApply :: (ApplyTx era, NFData (LedgerState era)) => String -> Fixture era -> Benchmark
benchApply name fx =
  bench name $
    nf
      ( \state ->
          either (error . show) fst $
            applyTxWithFullValidation (fxGlobals fx) (fxEnv fx) state (fxTx fx)
      )
      (fxState fx)

-- | Revalidation of an already validated transaction, as on mempool resync or endorser
-- block application. Only the static checks are skipped: the native scripts are evaluated
-- again.
benchReapply ::
  (ApplyTx era, EraGov era, NFData (LedgerState era)) => String -> Fixture era -> Benchmark
benchReapply name fx =
  bench name $
    nf
      ( \state ->
          either (error . show) id $
            reapplyValidatedTx (fxGlobals fx) (fxEnv fx) state (fxValidated fx)
      )
      (fxState fx)

printStats :: [(String, BatchStats)] -> IO ()
printStats rows = do
  printf
    "%-18s %9s %8s %10s %12s %13s %14s\n"
    "transaction"
    "size (B)"
    "sub-txs"
    "fee (ADA)"
    "evaluations"
    "script nodes"
    "nodes per ADA"
  mapM_ printRow rows
  putStrLn ""
  where
    printRow (name, stats) = do
      let feeAda = fromIntegral (unCoin (bsFee stats)) / 1_000_000 :: Double
      printf
        "%-18s %9d %8d %10.3f %12d %13d %14.0f\n"
        name
        (bsTxSize stats)
        (bsSubTxs stats)
        feeAda
        (bsEvaluations stats)
        (bsScriptNodes stats)
        (fromIntegral (bsScriptNodes stats) / feeAda)

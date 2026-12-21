{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Benchmarks for measuring performance of the batched native script evaluator
-- vs the naive one.
--
-- Run with:
--
-- > cabal bench cardano-ledger-dijkstra:bench:bench
module Main (main) where

import Cardano.Ledger.Allegra.Scripts (pattern RequireTimeExpire, pattern RequireTimeStart)
import Cardano.Ledger.BaseTypes (
  Globals (..),
  Network (..),
  ProtVer (..),
  StrictMaybe (..),
  knownNonZeroBounded,
 )
import Cardano.Ledger.Coin (Coin (..), CompactForm (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.PParams (ppMinFeeRefScriptCostPerByteL)
import Cardano.Ledger.Credential (Credential (..), StakeReference (..))
import Cardano.Ledger.Dijkstra (DijkstraEra, mkDijkstraStAnnTopTx)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.PParams (
  ppMaxRefScriptSizePerBlockL,
  ppMaxRefScriptSizePerTxL,
  ppRefScriptCostMultiplierL,
  ppRefScriptCostStrideL,
 )
import Cardano.Ledger.Dijkstra.Scripts (pattern RequireGuard)
import Cardano.Ledger.Dijkstra.SubTxNativeScripts (
  NativeScriptEvaluator,
  evalNativeScriptBatched,
  evalNativeScriptReference,
  subTxNativeScriptFailuresStAnnTx,
 )
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx), unwrapMempoolTx)
import Cardano.Ledger.Shelley.API.Mempool (
  ApplyTx,
  MempoolEnv,
  MempoolState,
  ValidatedTx,
  applyTxWithFullValidation,
  reapplyValidatedTx,
 )
import Cardano.Ledger.Shelley.LedgerState (LedgerState, lsUTxOStateL, utxosGovStateL)
import Cardano.Ledger.Shelley.Rules (LedgerEnv (..))
import Cardano.Ledger.Shelley.Scripts (
  ShelleyEraScript,
  pattern RequireAllOf,
  pattern RequireAnyOf,
  pattern RequireMOf,
  pattern RequireSignature,
 )
import Cardano.Ledger.State (
  ChainAccountState (..),
  EraUTxO (..),
  UTxO (..),
  utxoG,
  utxoL,
 )
import Cardano.Ledger.TxIn (TxId (..), TxIn, mkTxInPartial)
import Cardano.Ledger.Val (inject)
import Cardano.Slotting.Slot (SlotNo (..))
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Control.Monad (forM, void)
import Criterion.Main (Benchmark, Benchmarkable, bench, bgroup, defaultMain, nf)
import Data.Default (Default, def)
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.OMap.Strict as OMap
import qualified Data.OSet.Strict as OSet
import qualified Data.Sequence.Strict as SSeq
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)
import Lens.Micro hiding (allOf, anyOf)
import Test.Cardano.Ledger.Core.KeyPair (KeyPair (..), mkKeyPair, mkWitnessVKey)
import Test.Cardano.Ledger.Core.Rational ((%!))
import Test.Cardano.Ledger.Core.Utils (mkDummySafeHash, testGlobals)
import Text.Printf (printf)

main :: IO ()
main = do
  workloadFixtures <- traverse orFail workloads
  controlDijkstra <- orFail (control "control-dijkstra" dijkstraPParams)
  controlConway <- orFail (control "control-conway" conwayPParams)

  let dijkstraFixtures = workloadFixtures ++ [controlDijkstra]
  printStats $
    [(fxName fx, fxStats fx) | fx <- dijkstraFixtures]
      ++ [(fxName controlConway, fxStats controlConway)]

  -- The controls have no sub-transactions, so they are left out of @eval@. Evaluating once
  -- before timing forces what the evaluation reads from the annotated transaction, so that
  -- no benchmark pays for building it.
  stAnnTxs <- forM workloadFixtures $ \fx -> do
    let stAnnTx = fixtureStAnnTx fx
    void . evaluate . force $ subTxNativeScriptFailuresStAnnTx evalNativeScriptReference stAnnTx
    pure (fxName fx, stAnnTx)

  defaultMain
    [ bgroup "apply" $
        map benchApply dijkstraFixtures ++ [benchApply controlConway]
    , bgroup "reapply" $
        map benchReapply dijkstraFixtures ++ [benchReapply controlConway]
    , bgroup "eval" $
        [ benchEvaluators name $ \evaluator -> nf (subTxNativeScriptFailuresStAnnTx evaluator) stAnnTx
        | (name, stAnnTx) <- stAnnTxs
        ]
    ]
  where
    orFail :: Either String a -> IO a
    orFail = either fail pure

--------------------------------------------------------------------------------
-- Workloads
--------------------------------------------------------------------------------

workloads :: [Either String (Fixture DijkstraEra)]
workloads =
  [ guardedBatch "TX1" tx1SubTxCount [padded 1] $ \j -> mkBasicTx (spend j)
  , guardedBatch "TX2" 37 (map padded [1 .. 12]) $ \j ->
      mkBasicTx (spend j & guardedBy tx2Guards)
  , batch "TX3" 315 [staircase 1_256] expiring
  , batch "TX4" 104 [anyOf (map sig [1 .. 104])] $ \j -> signedBy [j + 1] (spend j)
  , batch "TX5" 84 [anyOf (map guardKey [1 .. 84])] $ \j ->
      signedBy [j + 1] (spend j & guardedBy [keyCred (j + 1)])
  , batch "TX6" 83 [mixed 83] $ \j ->
      signedBy [j + 1] (spend j & expiresAt (j + 1) & guardedBy [keyCred (j + 1)])
  , batch "TX7" 315 [mOf 1_100 (map expiry [1 .. 1_500])] expiring
  , guardedBatch "TX8" 86 tx8Scripts $ \j ->
      mkBasicTx (spend j & expiresAt (j + 1) & guardedBy tx8Guards)
  , batch "TX9" 315 [deep 2_008] expiring
  , batch "TX10" 1 [mOf 3 (map sig [1 .. 5])] $ \j -> signedBy [1, 2, 3] (spend j)
  ]
  where
    expiring j = mkBasicTx (spend j & expiresAt (j + 1))
    tx2Guards = scriptCreds (map padded [2 .. 12])
    tx8Scripts = map staircase [1_256, 1_000, 700, 400]
    tx8Guards = scriptCreds tx8Scripts

-- | Also the number of inputs the controls spend.
tx1SubTxCount :: Int
tx1SubTxCount = 334

--------------------------------------------------------------------------------
-- Benchmarks
--------------------------------------------------------------------------------

fixtureStAnnTx :: Fixture DijkstraEra -> StAnnTx TopTx DijkstraEra
fixtureStAnnTx fx =
  mkDijkstraStAnnTopTx
    (epochInfo testGlobals)
    (systemStart testGlobals)
    (ledgerPp (fxEnv fx))
    (fxState fx ^. utxoG)
    mempty
    (unwrapMempoolTx (fxTx fx))

benchEvaluators :: String -> (NativeScriptEvaluator DijkstraEra -> Benchmarkable) -> Benchmark
benchEvaluators name run =
  bgroup
    name
    [ bench "reference" $ run evalNativeScriptReference
    , bench "batched" $ run evalNativeScriptBatched
    ]

benchApply :: (ApplyTx era, NFData (LedgerState era)) => Fixture era -> Benchmark
benchApply fx =
  bench (fxName fx) $
    nf
      ( \state ->
          either (error . show) fst $
            applyTxWithFullValidation testGlobals (fxEnv fx) state (fxTx fx)
      )
      (fxState fx)

benchReapply ::
  (ApplyTx era, EraGov era, NFData (LedgerState era)) => Fixture era -> Benchmark
benchReapply fx =
  bench (fxName fx) $
    nf
      ( \state ->
          either (error . show) id $
            reapplyValidatedTx testGlobals (fxEnv fx) state (fxValidated fx)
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

--------------------------------------------------------------------------------
-- Fixtures
--------------------------------------------------------------------------------

data Fixture era = Fixture
  { fxName :: String
  , fxEnv :: MempoolEnv era
  , fxState :: MempoolState era
  , fxTx :: MempoolTx era
  , fxValidated :: ValidatedTx era
  -- ^ The result of the first, successful, application
  , fxStats :: BatchStats
  }

data BatchStats = BatchStats
  { bsTxSize :: Int
  , bsSubTxs :: Int
  , bsFee :: Coin
  , bsEvaluations :: Int
  , bsScriptNodes :: Int
  }

mkFixture ::
  (ApplyTx era, BabbageEraTxOut era, EraGov era, Default (LedgerState era)) =>
  String ->
  PParams era ->
  UTxO era ->
  Tx TopTx era ->
  [Set ScriptHash] ->
  Either String (Fixture era)
mkFixture name pp utxo tx neededPerTx =
  case applyTxWithFullValidation testGlobals env state mempoolTx of
    Left err -> Left $ name <> ": the transaction was rejected:\n" <> show err
    Right (_, validated) ->
      Right
        Fixture
          { fxName = name
          , fxEnv = env
          , fxState = state
          , fxTx = mempoolTx
          , fxValidated = validated
          , fxStats =
              BatchStats
                { bsTxSize = fromIntegral (tx ^. sizeTxF)
                , bsSubTxs = length neededPerTx - 1
                , bsFee = tx ^. bodyTxL . feeTxBodyL
                , bsEvaluations = length evaluated
                , bsScriptNodes = sum (map scriptNodeCount evaluated)
                }
          }
  where
    mempoolTx = UnsafeMkMempoolTx tx
    scripts =
      Map.fromList
        [ (hashScript script, nativeScript)
        | txOut <- Map.elems (unUTxO utxo)
        , SJust script <- [txOut ^. referenceScriptTxOutL]
        , Just nativeScript <- [getNativeScript script]
        ]
    evaluated =
      [ script
      | needed <- neededPerTx
      , scriptHash <- Set.toList needed
      , Just script <- [Map.lookup scriptHash scripts]
      ]
    env =
      LedgerEnv
        { ledgerSlotNo = SlotNo 0
        , ledgerEpochNo = Nothing
        , ledgerIx = minBound
        , ledgerPp = pp
        , ledgerAccount = ChainAccountState (Coin 0) (Coin 0)
        }
    state =
      def
        & lsUTxOStateL . utxoL .~ utxo
        & lsUTxOStateL . utxosGovStateL . curPParamsGovStateL .~ pp

neededHashes :: EraUTxO era => UTxO era -> TxBody l era -> Set ScriptHash
neededHashes utxo = getScriptsHashesNeeded . getScriptsNeeded utxo

scriptNodeCount :: ShelleyEraScript era => NativeScript era -> Int
scriptNodeCount = \case
  RequireAllOf scripts -> 1 + sum (fmap scriptNodeCount scripts)
  RequireAnyOf scripts -> 1 + sum (fmap scriptNodeCount scripts)
  RequireMOf _ scripts -> 1 + sum (fmap scriptNodeCount scripts)
  _ -> 1

--------------------------------------------------------------------------------
-- Scripts
--------------------------------------------------------------------------------

padded :: ShelleyEraScript era => Int -> NativeScript era
padded i = mOf 1 (replicate (5355 - i) (anyOf []) <> [allOf []])

staircase :: Word64 -> NativeScript DijkstraEra
staircase n =
  anyOf ([allOf [expiry (1_000 + i), start i] | i <- [1 .. n]] <> [expiry 1_000])

deep :: Word64 -> NativeScript DijkstraEra
deep 0 = expiry 1_000
deep k = allOf [expiry (1_000 + k), deep (k - 1)]

mixed :: Int -> NativeScript DijkstraEra
mixed n =
  allOf
    [ anyOf (map (expiry . fromIntegral) [1 .. n])
    , anyOf (map sig keys)
    , anyOf (map guardKey keys)
    ]
  where
    keys = [n + 60, n + 59 .. n + 1] <> [1 .. n]

anyOf :: ShelleyEraScript era => [NativeScript era] -> NativeScript era
anyOf = RequireAnyOf . SSeq.fromList

allOf :: ShelleyEraScript era => [NativeScript era] -> NativeScript era
allOf = RequireAllOf . SSeq.fromList

mOf :: ShelleyEraScript era => Int -> [NativeScript era] -> NativeScript era
mOf m = RequireMOf m . SSeq.fromList

sig :: Int -> NativeScript DijkstraEra
sig = RequireSignature . keyHash

guardKey :: Int -> NativeScript DijkstraEra
guardKey = RequireGuard . keyCred

expiry :: Word64 -> NativeScript DijkstraEra
expiry = RequireTimeExpire . SlotNo

start :: Word64 -> NativeScript DijkstraEra
start = RequireTimeStart . SlotNo

--------------------------------------------------------------------------------
-- Transactions
--------------------------------------------------------------------------------

batch ::
  String ->
  Int ->
  [NativeScript DijkstraEra] ->
  (Int -> Tx SubTx DijkstraEra) ->
  Either String (Fixture DijkstraEra)
batch = mkBatch id

guardedBatch ::
  String ->
  Int ->
  [NativeScript DijkstraEra] ->
  (Int -> Tx SubTx DijkstraEra) ->
  Either String (Fixture DijkstraEra)
guardedBatch name count scripts =
  mkBatch (expiresAt 1 . guardedBy (scriptCreds scripts)) name count scripts

mkBatch ::
  (TxBody TopTx DijkstraEra -> TxBody TopTx DijkstraEra) ->
  String ->
  Int ->
  [NativeScript DijkstraEra] ->
  (Int -> Tx SubTx DijkstraEra) ->
  Either String (Fixture DijkstraEra)
mkBatch top name count scripts subTx =
  mkFixture name dijkstraPParams utxo tx $
    neededHashes utxo (tx ^. bodyTxL)
      : [neededHashes utxo (sub ^. bodyTxL) | sub <- toList (tx ^. bodyTxL . subTransactionsTxBodyL)]
  where
    utxo = mkUTxO scripts count
    tx = withMinFee dijkstraPParams utxo $ \fee ->
      signedBy [0] $
        topTxBody (length scripts) count fee
          & subTransactionsTxBodyL .~ OMap.fromFoldable (map subTx [0 .. count - 1])
          & top

spend :: Int -> TxBody SubTx DijkstraEra
spend j = mkBasicTxBody & inputsTxBodyL .~ Set.singleton (lockedInput j)

control ::
  (ApplyTx era, BabbageEraTxBody era, EraGov era, Default (LedgerState era)) =>
  String ->
  PParams era ->
  Either String (Fixture era)
control name pp = mkFixture name pp utxo tx [neededHashes utxo (tx ^. bodyTxL)]
  where
    utxo = mkUTxO [padded 1] tx1SubTxCount
    tx = withMinFee pp utxo $ \fee ->
      signedBy [0] $
        topTxBody 1 tx1SubTxCount fee
          & inputsTxBodyL <>~ Set.fromList (map lockedInput [0 .. tx1SubTxCount - 1])

topTxBody :: BabbageEraTxBody era => Int -> Int -> Coin -> TxBody TopTx era
topTxBody refCount lockedCount (Coin fee) =
  mkBasicTxBody
    & inputsTxBodyL .~ Set.singleton feeInput
    & referenceInputsTxBodyL .~ Set.fromList (map refInput [0 .. refCount - 1])
    & outputsTxBodyL .~ SSeq.singleton (coinTxOut feeAddr change)
    & feeTxBodyL .~ Coin fee
  where
    change = feeInputCoin + lockedInputCoin * toInteger lockedCount - fee

expiresAt :: Int -> TxBody l DijkstraEra -> TxBody l DijkstraEra
expiresAt slot = vldtTxBodyL .~ ValidityInterval SNothing (SJust (SlotNo (fromIntegral slot)))

guardedBy :: [Credential Guard] -> TxBody l DijkstraEra -> TxBody l DijkstraEra
guardedBy guards = guardsTxBodyL .~ OSet.fromList guards

scriptCreds :: [NativeScript DijkstraEra] -> [Credential Guard]
scriptCreds = map (ScriptHashObj . hashScript . fromNativeScript)

signedBy :: EraTx era => [Int] -> TxBody l era -> Tx l era
signedBy keys body =
  mkBasicTx body
    & witsTxL . addrTxWitsL
      .~ Set.fromList [mkWitnessVKey (hashAnnotated body) (mkKeyPair @Witness k) | k <- keys]

withMinFee :: EraUTxO era => PParams era -> UTxO era -> (Coin -> Tx TopTx era) -> Tx TopTx era
withMinFee pp utxo mkTx = go (Coin 0)
  where
    go fee =
      let tx = mkTx fee
          minFee = getMinFeeTxUtxo pp tx utxo
       in if minFee <= fee then tx else go minFee

keyHash :: forall r. Int -> KeyHash r
keyHash k = hashKey (vKey (mkKeyPair @r k))

keyCred :: Int -> Credential Guard
keyCred = KeyHashObj . keyHash

--------------------------------------------------------------------------------
-- The UTxO
--------------------------------------------------------------------------------

feeInput :: TxIn
feeInput = dummyTxIn 1 0

refInput :: Int -> TxIn
refInput = dummyTxIn 2

lockedInput :: Int -> TxIn
lockedInput = dummyTxIn 3

dummyTxIn :: Int -> Int -> TxIn
dummyTxIn txId index = mkTxInPartial (TxId (mkDummySafeHash txId)) (toInteger index)

feeAddr :: Addr
feeAddr = Addr Testnet (KeyHashObj (keyHash 0)) StakeRefNull

feeInputCoin :: Integer
feeInputCoin = 1_000_000_000_000

lockedInputCoin :: Integer
lockedInputCoin = 2_000_000

mkUTxO :: BabbageEraTxOut era => [NativeScript era] -> Int -> UTxO era
mkUTxO scripts lockedCount =
  UTxO . Map.fromList $
    (feeInput, coinTxOut feeAddr feeInputCoin)
      : [(lockedInput j, coinTxOut lockedAddr lockedInputCoin) | j <- [0 .. lockedCount - 1]]
        <> [ (refInput i, coinTxOut feeAddr 100_000_000 & referenceScriptTxOutL .~ SJust script)
           | (i, script) <- zip [0 ..] (map fromNativeScript scripts)
           ]
  where
    lockedAddr = case scripts of
      lockingScript : _ ->
        Addr Testnet (ScriptHashObj (hashScript (fromNativeScript lockingScript))) StakeRefNull
      [] -> error "mkUTxO: no locking script"

coinTxOut :: EraTxOut era => Addr -> Integer -> TxOut era
coinTxOut addr = mkBasicTxOut addr . inject . Coin

--------------------------------------------------------------------------------
-- Protocol parameters
--------------------------------------------------------------------------------

conwayLikePParams :: forall era. ConwayEraPParams era => PParams era
conwayLikePParams =
  emptyPParams
    & ppTxFeePerByteL .~ CoinPerByte (CompactCoin 44)
    & ppTxFeeFixedL .~ Coin 155_381
    & ppMaxTxSizeL .~ 16_384
    & ppMaxValSizeL .~ 5_000
    & ppCoinsPerUTxOByteL .~ CoinPerByte (CompactCoin 4_310)
    & ppMinFeeRefScriptCostPerByteL .~ 15 %! 1
    & ppProtocolVersionL .~ ProtVer (eraProtVerHigh @era) 0

conwayPParams :: PParams ConwayEra
conwayPParams = conwayLikePParams

dijkstraPParams :: PParams DijkstraEra
dijkstraPParams =
  conwayLikePParams
    & ppMaxRefScriptSizePerTxL .~ 200 * 1024
    & ppMaxRefScriptSizePerBlockL .~ 1024 * 1024
    & ppRefScriptCostStrideL .~ knownNonZeroBounded @25_600
    & ppRefScriptCostMultiplierL .~ 12 %! 10

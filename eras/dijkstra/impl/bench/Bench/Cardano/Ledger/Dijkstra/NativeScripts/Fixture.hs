{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Fixtures for the native-script batch-amplification benchmarks.
--
-- All scripts and workloads are built in memory (see the @README.md@ next to the
-- benchmark). The transactions come without the UTxO they spend, so we synthesise one
-- that makes them valid. We also build a "flat" control transaction, which spends the
-- same script-locked inputs from a single top-level transaction, so the script is
-- evaluated once.
module Bench.Cardano.Ledger.Dijkstra.NativeScripts.Fixture (
  -- * Workloads
  mkTxFixture,
  synthesiseUTxO,

  -- * Control transaction
  mkControlFixture,

  -- * Fixtures
  Fixture (..),
  BatchStats (..),
  scriptNodeCount,

  -- * Protocol parameters
  dijkstraPParams,
  conwayPParams,

  -- * Helpers
  coinTxOut,
) where

import Cardano.Ledger.BaseTypes (
  Globals,
  Network (..),
  ProtVer (..),
  StrictMaybe (..),
  knownNonZeroBounded,
 )
import Cardano.Ledger.Binary (DecCBOR (..), decodeFullAnnotator, serialize')
import Cardano.Ledger.Coin (Coin (..), CompactForm (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.PParams (ppMinFeeRefScriptCostPerByteL)
import Cardano.Ledger.Credential (Credential (..), StakeReference (..))
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.PParams (
  ppMaxRefScriptSizePerBlockL,
  ppMaxRefScriptSizePerTxL,
  ppRefScriptCostMultiplierL,
  ppRefScriptCostStrideL,
 )
import Cardano.Ledger.Keys (coerceKeyRole, witVKeyHash)
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx), unwrapMempoolTx)
import Cardano.Ledger.Shelley.API.Mempool (
  ApplyTx,
  MempoolEnv,
  MempoolState,
  ValidatedTx,
  applyTxWithFullValidation,
 )
import Cardano.Ledger.Shelley.LedgerState (LedgerState, lsUTxOStateL, utxosGovStateL)
import Cardano.Ledger.Shelley.Rules (LedgerEnv (..))
import Cardano.Ledger.Shelley.Scripts (
  ShelleyEraScript,
  pattern RequireAllOf,
  pattern RequireAnyOf,
  pattern RequireMOf,
 )
import Cardano.Ledger.State (
  ChainAccountState (..),
  EraUTxO (..),
  UTxO (..),
  utxoL,
 )
import Cardano.Ledger.TxIn (TxId (..), TxIn, mkTxInPartial)
import Cardano.Ledger.Val (inject)
import Cardano.Slotting.Slot (SlotNo (..))
import Control.Monad (unless, when)
import qualified Data.ByteString.Lazy as BSL
import Data.Default (Default, def)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as SSeq
import Data.Set (Set)
import qualified Data.Set as Set
import Lens.Micro
import Test.Cardano.Ledger.Core.KeyPair (KeyPair (..), mkKeyPair, mkWitnessVKey)
import Test.Cardano.Ledger.Core.Rational ((%!))
import Test.Cardano.Ledger.Core.Utils (mkDummySafeHash, testGlobals)

--------------------------------------------------------------------------------
-- Workloads
--------------------------------------------------------------------------------

-- | Build a benchmark fixture from an in-memory transaction and scripts. The transaction
-- is round-tripped through the mempool codec, and checked to be accepted by the mempool.
mkTxFixture ::
  String ->
  [NativeScript DijkstraEra] ->
  NativeScript DijkstraEra ->
  Tx TopTx DijkstraEra ->
  Either String (Fixture DijkstraEra)
mkTxFixture name refScripts lockingScript tx = do
  let version = eraProtVerLow @DijkstraEra
  mempoolTx <-
    either (Left . show) Right $
      decodeFullAnnotator
        version
        "MempoolTx"
        decCBOR
        (BSL.fromStrict (serialize' version (UnsafeMkMempoolTx tx)))
  let decodedTx = unwrapMempoolTx mempoolTx
      scripts = nativeScriptsByHash (lockingScript : refScripts)
  utxo <- synthesiseUTxO decodedTx refScripts lockingScript
  mkFixture name dijkstraPParams utxo mempoolTx dijkstraLevels scripts

-- | Build a UTxO under which the batch is valid:
--
-- * the single top-level input is locked by the key of the single key witness, and holds
--   whatever is needed to balance the batch;
-- * every input spent by a sub-transaction is locked by the locking script and holds
--   2 ADA;
-- * every reference input holds one of the reference scripts.
--
-- Value is only conserved at the level of the whole batch, so how it is split between
-- the inputs does not matter.
synthesiseUTxO ::
  Tx TopTx DijkstraEra ->
  [NativeScript DijkstraEra] ->
  NativeScript DijkstraEra ->
  Either String (UTxO DijkstraEra)
synthesiseUTxO tx refScripts lockingScript = do
  let topBody = tx ^. bodyTxL
      subBodies = [subTx ^. bodyTxL | subTx <- toList (topBody ^. subTransactionsTxBodyL)]
      subInputs = foldMap (^. inputsTxBodyL) subBodies
      refInputs =
        Set.toList $ topBody ^. referenceInputsTxBodyL <> foldMap (^. referenceInputsTxBodyL) subBodies
      allOutputs = toList (topBody ^. outputsTxBodyL) <> foldMap (toList . (^. outputsTxBodyL)) subBodies
      produced = sum (map (unCoin . (^. coinTxOutL)) allOutputs) + unCoin (topBody ^. feeTxBodyL)
      subInputCoin = 2_000_000
      feeInputCoin = produced - subInputCoin * toInteger (Set.size subInputs)
      lockingHash = nativeScriptHash lockingScript
      providedHashes = Set.fromList (lockingHash : map nativeScriptHash refScripts)
      guardHashes =
        Set.fromList
          [ scriptHash
          | body <- toList (topBody ^. guardsTxBodyL) : map (toList . (^. guardsTxBodyL)) subBodies
          , ScriptHashObj scriptHash <- body
          ]
  feeInput <- case Set.toList (topBody ^. inputsTxBodyL) of
    [txIn] -> Right txIn
    txIns -> Left $ "Expected one top-level input, got " <> show (length txIns)
  feeKeyHash <- case Set.toList (tx ^. witsTxL . addrTxWitsL) of
    [witness] -> Right $ coerceKeyRole (witVKeyHash witness)
    witnesses -> Left $ "Expected one key witness, got " <> show (length witnesses)
  when (length refInputs /= length refScripts) $
    Left $
      "There are "
        <> show (length refInputs)
        <> " reference inputs, but "
        <> show (length refScripts)
        <> " reference scripts"
  unless (guardHashes `Set.isSubsetOf` providedHashes) $
    Left $
      "Guards without a matching script: " <> show (Set.toList (guardHashes Set.\\ providedHashes))
  when (feeInputCoin <= 0) $
    Left "The sub-transaction inputs hold more than the batch produces"
  let keyAddr = Addr Testnet (KeyHashObj feeKeyHash) StakeRefNull
      lockedAddr = Addr Testnet (ScriptHashObj lockingHash) StakeRefNull
  pure . UTxO . Map.fromList $
    (feeInput, coinTxOut keyAddr feeInputCoin)
      : [(txIn, coinTxOut lockedAddr subInputCoin) | txIn <- Set.toList subInputs]
        <> zipWith (\txIn script -> (txIn, refScriptTxOut keyAddr script)) refInputs refScripts

-- | The script hashes needed by each level of a batch: the top-level transaction first.
dijkstraLevels :: UTxO DijkstraEra -> Tx TopTx DijkstraEra -> [Set ScriptHash]
dijkstraLevels utxo tx =
  neededHashes utxo (tx ^. bodyTxL)
    : [neededHashes utxo (subTx ^. bodyTxL) | subTx <- toList (tx ^. bodyTxL . subTransactionsTxBodyL)]

--------------------------------------------------------------------------------
-- Control transaction
--------------------------------------------------------------------------------

-- | A single top-level transaction that spends the given script-locked inputs, resolving
-- the script through one reference input. The script is needed once, so it is evaluated
-- once, whatever the number of inputs.
mkControlFixture ::
  forall era.
  ( ApplyTx era
  , BabbageEraTxBody era
  , EraGov era
  , Default (LedgerState era)
  ) =>
  String ->
  PParams era ->
  NativeScript era ->
  -- | Reference input holding the script
  TxIn ->
  -- | Inputs locked by the script
  [TxIn] ->
  Either String (Fixture era)
mkControlFixture name pp script refInput lockedInputs =
  mkFixture name pp utxo (UnsafeMkMempoolTx tx) (\u t -> [neededHashes u (t ^. bodyTxL)]) scripts
  where
    keyPair = mkKeyPair 0 :: KeyPair Payment
    keyAddr = Addr Testnet (KeyHashObj (hashKey (vKey keyPair))) StakeRefNull
    lockedAddr = Addr Testnet (ScriptHashObj (nativeScriptHash script)) StakeRefNull
    feeInput = mkTxInPartial (TxId (mkDummySafeHash 0)) 0
    lockedInputCoin = 2_000_000
    feeInputCoin = 1_000_000_000_000
    total = feeInputCoin + lockedInputCoin * toInteger (length lockedInputs)
    utxo =
      UTxO . Map.fromList $
        (feeInput, coinTxOut keyAddr feeInputCoin)
          : (refInput, refScriptTxOut keyAddr script)
          : [(txIn, coinTxOut lockedAddr lockedInputCoin) | txIn <- lockedInputs]
    scripts = nativeScriptsByHash [script]
    mkTx fee =
      let body =
            mkBasicTxBody
              & inputsTxBodyL .~ Set.fromList (feeInput : lockedInputs)
              & referenceInputsTxBodyL .~ Set.singleton refInput
              & outputsTxBodyL .~ SSeq.singleton (coinTxOut keyAddr (total - fee))
              & feeTxBodyL .~ Coin fee
       in mkBasicTx body
            & witsTxL . addrTxWitsL .~ Set.singleton (mkWitnessVKey (hashAnnotated body) keyPair)
    -- Raise the fee until it covers the minimum fee of the signed transaction.
    setMinFee fee =
      let candidate = mkTx fee
          Coin minFee = getMinFeeTxUtxo pp candidate utxo
       in if minFee <= fee then candidate else setMinFee minFee
    tx = setMinFee 0

--------------------------------------------------------------------------------
-- Fixtures
--------------------------------------------------------------------------------

data Fixture era = Fixture
  { fxName :: String
  , fxGlobals :: Globals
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
  -- ^ Native script evaluations: one per needed native script, per level
  , bsScriptNodes :: Int
  -- ^ Nodes of the evaluated scripts, summed over all evaluations. This is an upper bound
  -- on the nodes visited, reached by the scripts in the test transactions.
  }

-- | Build the mempool environment and state, and check that the transaction applies.
mkFixture ::
  forall era.
  (ApplyTx era, EraGov era, ShelleyEraScript era, Default (LedgerState era)) =>
  String ->
  PParams era ->
  UTxO era ->
  MempoolTx era ->
  -- | Script hashes needed by each level of the transaction
  (UTxO era -> Tx TopTx era -> [Set ScriptHash]) ->
  Map ScriptHash (NativeScript era) ->
  Either String (Fixture era)
mkFixture name pp utxo mempoolTx levels scripts =
  case applyTxWithFullValidation testGlobals env state mempoolTx of
    Left err -> Left $ name <> ": the transaction was rejected:\n" <> show err
    Right (_, validated) ->
      Right
        Fixture
          { fxName = name
          , fxGlobals = testGlobals
          , fxEnv = env
          , fxState = state
          , fxTx = mempoolTx
          , fxValidated = validated
          , fxStats =
              BatchStats
                { bsTxSize = fromIntegral (tx ^. sizeTxF)
                , bsSubTxs = length neededPerLevel - 1
                , bsFee = tx ^. bodyTxL . feeTxBodyL
                , bsEvaluations = length evaluated
                , bsScriptNodes = sum (map scriptNodeCount evaluated)
                }
          }
  where
    tx = unwrapMempoolTx mempoolTx
    neededPerLevel = levels utxo tx
    evaluated =
      [ script
      | needed <- neededPerLevel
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

-- | Number of nodes in a native script.
scriptNodeCount :: ShelleyEraScript era => NativeScript era -> Int
scriptNodeCount = \case
  RequireAllOf scripts -> 1 + sum (fmap scriptNodeCount scripts)
  RequireAnyOf scripts -> 1 + sum (fmap scriptNodeCount scripts)
  RequireMOf _ scripts -> 1 + sum (fmap scriptNodeCount scripts)
  _ -> 1

--------------------------------------------------------------------------------
-- Protocol parameters
--------------------------------------------------------------------------------

-- | Mainnet-like fee, size and reference-script parameters.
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

-- | Conway hard-codes the reference-script limits and the tiered pricing, Dijkstra makes
-- them parameters: we use the Conway values.
dijkstraPParams :: PParams DijkstraEra
dijkstraPParams =
  conwayLikePParams
    & ppMaxRefScriptSizePerTxL .~ 200 * 1024
    & ppMaxRefScriptSizePerBlockL .~ 1024 * 1024
    & ppRefScriptCostStrideL .~ knownNonZeroBounded @25_600
    & ppRefScriptCostMultiplierL .~ 12 %! 10

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

nativeScriptHash :: forall era. EraScript era => NativeScript era -> ScriptHash
nativeScriptHash = hashScript @era . fromNativeScript

nativeScriptsByHash :: EraScript era => [NativeScript era] -> Map ScriptHash (NativeScript era)
nativeScriptsByHash scripts = Map.fromList [(nativeScriptHash script, script) | script <- scripts]

neededHashes :: EraUTxO era => UTxO era -> TxBody l era -> Set ScriptHash
neededHashes utxo = getScriptsHashesNeeded . getScriptsNeeded utxo

coinTxOut :: EraTxOut era => Addr -> Integer -> TxOut era
coinTxOut addr = mkBasicTxOut addr . inject . Coin

refScriptTxOut :: BabbageEraTxOut era => Addr -> NativeScript era -> TxOut era
refScriptTxOut addr script =
  coinTxOut addr 100_000_000 & referenceScriptTxOutL .~ SJust (fromNativeScript script)

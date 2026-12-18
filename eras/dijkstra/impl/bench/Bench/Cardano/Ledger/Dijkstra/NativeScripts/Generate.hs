{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

-- | In-memory generators for the native-script benchmark workloads.
--
-- W1 and W2 use the original report scripts, rebuilt from their common pattern here. W3
-- defeats caching by context and static simplification. W4-W9 add workloads that
-- exercise the remaining native-script operations and construction paths:
--
-- * W4: distinct signature leaves and witness sets.
-- * W5: distinct guard leaves and guard OSets.
-- * W6: mixed time/signature/guard truth with distinct contexts and no early exit.
-- * W7: a general mid-range RequireMOf over many time-lock leaves.
-- * W8: several large scripts needed by every level.
-- * W9: a deeply nested AllOf tree.
module Bench.Cardano.Ledger.Dijkstra.NativeScripts.Generate (
  w1Script,
  w1ScriptConway,
  w1Tx,
  w2Scripts,
  w2Tx,
  w3Script,
  w3ScriptConway,
  w3Tx,
  w4Script,
  w4Tx,
  w5Script,
  w5Tx,
  w6Script,
  w6Tx,
  w7Script,
  w7Tx,
  w8Scripts,
  w8LockingScript,
  w8Tx,
  w9Script,
  w9Tx,
) where

import Bench.Cardano.Ledger.Dijkstra.NativeScripts.Fixture (
  coinTxOut,
  dijkstraPParams,
  synthesiseUTxO,
 )
import Cardano.Ledger.Allegra.Scripts (
  AllegraEraScript,
  pattern RequireTimeExpire,
  pattern RequireTimeStart,
 )
import Cardano.Ledger.BaseTypes (Network (..), StrictMaybe (..))
import Cardano.Ledger.Binary (serialize')
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Credential (Credential (..), StakeReference (..))
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Scripts (pattern RequireGuard)
import Cardano.Ledger.Keys (coerceKeyRole)
import Cardano.Ledger.Shelley.Scripts (
  ShelleyEraScript,
  pattern RequireAllOf,
  pattern RequireAnyOf,
  pattern RequireMOf,
  pattern RequireSignature,
 )
import Cardano.Ledger.State (EraUTxO (..))
import Cardano.Ledger.TxIn (TxId (..), TxIn, mkTxInPartial)
import Cardano.Slotting.Slot (SlotNo (..))
import qualified Data.ByteString as BS
import qualified Data.OMap.Strict as OMap
import Data.OSet.Strict (OSet)
import qualified Data.OSet.Strict as OSet
import qualified Data.Sequence.Strict as SSeq
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import Lens.Micro
import Test.Cardano.Ledger.Core.KeyPair (KeyPair (..), mkKeyPair, mkWitnessVKey)
import Test.Cardano.Ledger.Core.Utils (mkDummySafeHash)

-- | Every sub-transaction's validity interval ends at or before this slot.
expireBound :: Word64
expireBound = 1_000

-- | The size of the scripts in W1 and W2: the largest that fits in an output created by a
-- transaction of the maximum size.
maxScriptSize :: Int
maxScriptSize = 16_070

-- | Maximum transaction size in bytes.
maxTxSize :: Word32
maxTxSize = dijkstraPParams ^. ppMaxTxSizeL

scriptSize :: NativeScript DijkstraEra -> Int
scriptSize = BS.length . serialize' (eraProtVerLow @DijkstraEra)

--------------------------------------------------------------------------------
-- W1 and W2: the original report scripts
--------------------------------------------------------------------------------

-- | The script shape used in the original report fixtures:
-- @RequireMOf 1 [RequireAnyOf [] × (5355 − n), RequireAllOf []]@.
--
-- W1 and W2 lock their sub-transaction inputs with script 01. W2 also guards on scripts
-- 02 to 12. The ledger encodes lists longer than 23 elements as indefinite-length CBOR
-- arrays, so these match the supplied scripts byte for byte.
legacyScript :: ShelleyEraScript era => Int -> NativeScript era
legacyScript n =
  RequireMOf 1 . SSeq.fromList $
    replicate (5355 - n) (RequireAnyOf SSeq.empty) <> [RequireAllOf SSeq.empty]

-- | Script 01: the locking script of W1 and W2's sub-transaction inputs.
w1Script :: NativeScript DijkstraEra
w1Script = legacyScript 1

w1ScriptConway :: NativeScript ConwayEra
w1ScriptConway = legacyScript 1

-- | Scripts 01 to 12, one per W2 reference input in ascending 'TxIn' order.
w2Scripts :: [NativeScript DijkstraEra]
w2Scripts = map legacyScript [1 .. 12]

--------------------------------------------------------------------------------
-- Common batch construction
--------------------------------------------------------------------------------

paymentKeyPair :: Int -> KeyPair Payment
paymentKeyPair = mkKeyPair

witnessKeyHash :: Int -> KeyHash Witness
witnessKeyHash n = coerceKeyRole (hashKey (vKey (paymentKeyPair n)))

guardKeyHash :: Int -> KeyHash Guard
guardKeyHash n = coerceKeyRole (witnessKeyHash n)

guardCred :: Int -> Credential Guard
guardCred n = KeyHashObj (guardKeyHash n)

dummyTxIn :: Int -> Int -> TxIn
dummyTxIn txId index = mkTxInPartial (TxId (mkDummySafeHash txId)) (toInteger index)

mkSubTxBody :: Int -> TxBody SubTx DijkstraEra
mkSubTxBody j =
  mkBasicTxBody
    & inputsTxBodyL .~ Set.singleton (dummyTxIn 3 j)

mkSubTxWith ::
  TxBody SubTx DijkstraEra ->
  [KeyPair Payment] ->
  Tx SubTx DijkstraEra
mkSubTxWith body keyPairs =
  mkBasicTx body
    & witsTxL . addrTxWitsL
      .~ Set.fromList [mkWitnessVKey (hashAnnotated body) keyPair | keyPair <- keyPairs]

-- | A top-level transaction with one reference input per reference script and one
-- sub-transaction per number in @[0 .. subTxCount - 1]@.
mkBatchTx ::
  Int ->
  (TxBody TopTx DijkstraEra -> TxBody TopTx DijkstraEra) ->
  (Int -> Tx SubTx DijkstraEra) ->
  Int ->
  Coin ->
  Tx TopTx DijkstraEra
mkBatchTx refCount topExtra mkSubTxFor subTxCount fee =
  mkBasicTx body
    & witsTxL . addrTxWitsL .~ Set.singleton (mkWitnessVKey (hashAnnotated body) keyPair)
  where
    body =
      ( mkBasicTxBody
          & inputsTxBodyL .~ Set.singleton (dummyTxIn 1 0)
          & referenceInputsTxBodyL
            .~ Set.fromList [dummyTxIn 2 i | i <- [0 .. refCount - 1]]
          & outputsTxBodyL .~ SSeq.singleton (coinTxOut keyAddr 1_000_000_000_000)
          & feeTxBodyL .~ fee
          & subTransactionsTxBodyL .~ OMap.fromFoldable (map mkSubTxFor [0 .. subTxCount - 1])
      )
        & topExtra
    keyPair = mkKeyPair 0 :: KeyPair Payment
    keyAddr = Addr Testnet (KeyHashObj (hashKey (vKey keyPair))) StakeRefNull

largestFitting :: (Int -> Tx TopTx DijkstraEra) -> Int
largestFitting mkTx =
  largest (\n -> mkTx n ^. sizeTxF <= maxTxSize) 1 1_000

minFeeTx ::
  (Coin -> Tx TopTx DijkstraEra) ->
  [NativeScript DijkstraEra] ->
  NativeScript DijkstraEra ->
  Tx TopTx DijkstraEra
minFeeTx = minFeeTxFrom (Coin 0)

-- | Like 'minFeeTx', but start from a given fee. W1 and W2 use the fees of the
-- original report transactions, which were slightly above the minimum.
minFeeTxFrom ::
  Coin ->
  (Coin -> Tx TopTx DijkstraEra) ->
  [NativeScript DijkstraEra] ->
  NativeScript DijkstraEra ->
  Tx TopTx DijkstraEra
minFeeTxFrom initialFee mkTx refScripts lockingScript = go initialFee
  where
    go (Coin feeCoin) =
      let tx = mkTx (Coin feeCoin)
          utxo = either error id $ synthesiseUTxO tx refScripts lockingScript
          Coin minFee = getMinFeeTxUtxo dijkstraPParams tx utxo
       in if minFee <= feeCoin then tx else go (Coin minFee)

--------------------------------------------------------------------------------
-- W1 and W2: the original report transactions
--------------------------------------------------------------------------------

w1ScriptHash :: ScriptHash
w1ScriptHash = hashScript @DijkstraEra (fromNativeScript w1Script)

w2ScriptHashes :: [ScriptHash]
w2ScriptHashes =
  map (\script -> hashScript @DijkstraEra (fromNativeScript script)) w2Scripts

-- | A sub-transaction that spends input @j@ and has no outputs or key witnesses.
legacySubTx :: OSet (Credential Guard) -> Int -> Tx SubTx DijkstraEra
legacySubTx guards j =
  mkBasicTx $
    mkBasicTxBody
      & inputsTxBodyL .~ Set.singleton (dummyTxIn (3 + j) 0)
      & guardsTxBodyL .~ guards

w1TopExtra :: TxBody TopTx DijkstraEra -> TxBody TopTx DijkstraEra
w1TopExtra body =
  body & guardsTxBodyL .~ OSet.singleton (ScriptHashObj w1ScriptHash)

-- | 336 sub-transactions, each spending an input locked by script 01, resolved through
-- the single reference input of the top-level transaction.
w1Tx :: Tx TopTx DijkstraEra
w1Tx =
  minFeeTxFrom
    (Coin 1_225_672)
    (\fee -> mkBatchTx 1 w1TopExtra (legacySubTx OSet.empty) 336 fee)
    [w1Script]
    w1Script

w2TopExtra :: TxBody TopTx DijkstraEra -> TxBody TopTx DijkstraEra
w2TopExtra body =
  body
    & guardsTxBodyL
      .~ OSet.fromList [ScriptHashObj scriptHash | scriptHash <- w2ScriptHashes]

w2SubGuards :: OSet (Credential Guard)
w2SubGuards =
  OSet.fromList [ScriptHashObj scriptHash | scriptHash <- drop 1 w2ScriptHashes]

-- | 37 sub-transactions, each spending an input locked by script 01 and guarded by
-- scripts 02 to 12, all resolved through the 12 reference inputs of the top-level
-- transaction.
w2Tx :: Tx TopTx DijkstraEra
w2Tx =
  minFeeTxFrom
    (Coin 7_196_640)
    (\fee -> mkBatchTx 12 w2TopExtra (legacySubTx w2SubGuards) 37 fee)
    w2Scripts
    w1Script

--------------------------------------------------------------------------------
-- W3: distinct time contexts, no static simplification
--------------------------------------------------------------------------------

-- | @AnyOf [AllOf [TimeExpire (bound + i), TimeStart i] | i <- [1 .. n]] ++ [TimeExpire bound]@,
-- with the largest @n@ that fits in 'maxScriptSize'.
--
-- A sub-transaction's validity interval has no start and ends at or before the bound. So
-- in every branch the expiry check passes and the start check fails, and only the last
-- element passes: an evaluation visits every node.
--
-- Both thresholds increase from one branch to the next, so no branch implies another, and
-- no branch implies the last element or is implied by it, since its expiry is above the
-- bound.
w3BranchCount :: Int
w3BranchCount =
  largest (\n -> scriptSize (mkW3Script @DijkstraEra n) <= maxScriptSize) 1 maxScriptSize

w3Script :: NativeScript DijkstraEra
w3Script = mkW3Script w3BranchCount

w3ScriptConway :: NativeScript ConwayEra
w3ScriptConway = mkW3Script w3BranchCount

mkW3Script :: AllegraEraScript era => Int -> NativeScript era
mkW3Script branches =
  RequireAnyOf . SSeq.fromList $
    [ RequireAllOf $
        SSeq.fromList
          [RequireTimeExpire (SlotNo (expireBound + i)), RequireTimeStart (SlotNo i)]
    | i <- [1 .. fromIntegral branches]
    ]
      <> [RequireTimeExpire (SlotNo expireBound)]

mkSubTx :: Int -> Tx SubTx DijkstraEra
mkSubTx j =
  mkBasicTx $
    mkSubTxBody j
      & vldtTxBodyL .~ ValidityInterval SNothing (SJust (SlotNo (fromIntegral j + 1)))

w3Tx :: Tx TopTx DijkstraEra
w3Tx =
  minFeeTx
    (\fee -> mkBatchTx 1 id mkSubTx w3SubTxCount fee)
    [w3Script]
    w3Script
  where
    w3SubTxCount = largestFitting (\n -> mkBatchTx 1 id mkSubTx n (Coin 1_000_000))

--------------------------------------------------------------------------------
-- W4: signature-mask stress
--------------------------------------------------------------------------------

w4SubTx :: Int -> Tx SubTx DijkstraEra
w4SubTx j = mkSubTxWith (mkSubTxBody j) [paymentKeyPair (j + 1)]

w4Script :: NativeScript DijkstraEra
w4Script =
  RequireAnyOf . SSeq.fromList $
    [RequireSignature (witnessKeyHash j) | j <- [1 .. w4SubTxCount]]

w4SubTxCount :: Int
w4SubTxCount = largestFitting (\n -> mkBatchTx 1 id w4SubTx n (Coin 1_000_000))

w4Tx :: Tx TopTx DijkstraEra
w4Tx =
  minFeeTx
    (\fee -> mkBatchTx 1 id w4SubTx w4SubTxCount fee)
    [w4Script]
    w4Script

--------------------------------------------------------------------------------
-- W5: guard-mask stress
--------------------------------------------------------------------------------

w5SubTx :: Int -> Tx SubTx DijkstraEra
w5SubTx j =
  mkSubTxWith
    (mkSubTxBody j & guardsTxBodyL .~ OSet.singleton (guardCred (j + 1)))
    [paymentKeyPair (j + 1)]

w5Script :: NativeScript DijkstraEra
w5Script =
  RequireAnyOf . SSeq.fromList $
    [RequireGuard (guardCred j) | j <- [1 .. w5SubTxCount]]

w5SubTxCount :: Int
w5SubTxCount = largestFitting (\n -> mkBatchTx 1 id w5SubTx n (Coin 1_000_000))

w5Tx :: Tx TopTx DijkstraEra
w5Tx =
  minFeeTx
    (\fee -> mkBatchTx 1 id w5SubTx w5SubTxCount fee)
    [w5Script]
    w5Script

--------------------------------------------------------------------------------
-- W6: mixed truth, distinct validity intervals, witness sets, and guard sets
--------------------------------------------------------------------------------

w6ExtraLeaves :: Int
w6ExtraLeaves = 60

w6SubTx :: Int -> Tx SubTx DijkstraEra
w6SubTx j =
  mkSubTxWith
    ( mkSubTxBody j
        & vldtTxBodyL .~ ValidityInterval SNothing (SJust (SlotNo (fromIntegral j + 1)))
        & guardsTxBodyL .~ OSet.singleton (guardCred (j + 1))
    )
    [paymentKeyPair (j + 1)]

w6Script :: NativeScript DijkstraEra
w6Script =
  RequireAllOf . SSeq.fromList $
    [ RequireAnyOf . SSeq.fromList $
        [RequireTimeExpire (SlotNo (fromIntegral i)) | i <- [1 .. w6SubTxCount]]
    , RequireAnyOf . SSeq.fromList $
        [RequireSignature (witnessKeyHash k) | k <- extraKeys ++ [1 .. w6SubTxCount]]
    , RequireAnyOf . SSeq.fromList $
        [RequireGuard (guardCred k) | k <- extraKeys ++ [1 .. w6SubTxCount]]
    ]
  where
    extraKeys = [w6SubTxCount + k | k <- [w6ExtraLeaves, w6ExtraLeaves - 1 .. 1]]

w6SubTxCount :: Int
w6SubTxCount = largestFitting (\n -> mkBatchTx 1 id w6SubTx n (Coin 1_000_000))

w6Tx :: Tx TopTx DijkstraEra
w6Tx =
  minFeeTx
    (\fee -> mkBatchTx 1 id w6SubTx w6SubTxCount fee)
    [w6Script]
    w6Script

--------------------------------------------------------------------------------
-- W7: RequireMOf stress
--------------------------------------------------------------------------------

w7LeafCount :: Int
w7LeafCount = 1_500

w7Threshold :: Int
w7Threshold = 1_100

-- | A fixed sub-transaction count that fits comfortably in a maximum-size transaction.
w7SubTxCount :: Int
w7SubTxCount = 300

w7Script :: NativeScript DijkstraEra
w7Script =
  RequireMOf w7Threshold . SSeq.fromList $
    [RequireTimeExpire (SlotNo (fromIntegral i)) | i <- [1 .. w7LeafCount]]

w7Tx :: Tx TopTx DijkstraEra
w7Tx =
  minFeeTx
    (\fee -> mkBatchTx 1 id mkSubTx w7SubTxCount fee)
    [w7Script]
    w7Script

--------------------------------------------------------------------------------
-- W8: multiple large scripts needed by every level
--------------------------------------------------------------------------------

w8BranchCounts :: [Int]
w8BranchCounts = [1256, 1000, 700, 400]

w8Scripts :: [NativeScript DijkstraEra]
w8Scripts = map mkW3Script w8BranchCounts

w8ScriptHashes :: [ScriptHash]
w8ScriptHashes = map (\script -> hashScript @DijkstraEra (fromNativeScript script)) w8Scripts

w8Guards :: OSet (Credential Guard)
w8Guards = OSet.fromList [ScriptHashObj scriptHash | scriptHash <- w8ScriptHashes]

w8TopExtra :: TxBody TopTx DijkstraEra -> TxBody TopTx DijkstraEra
w8TopExtra body =
  body
    & vldtTxBodyL .~ ValidityInterval SNothing (SJust (SlotNo 1))
    & guardsTxBodyL .~ w8Guards

w8SubTx :: Int -> Tx SubTx DijkstraEra
w8SubTx j =
  mkSubTxWith
    ( mkSubTxBody j
        & vldtTxBodyL .~ ValidityInterval SNothing (SJust (SlotNo (fromIntegral j + 1)))
        & guardsTxBodyL .~ w8Guards
    )
    []

w8SubTxCount :: Int
w8SubTxCount =
  largestFitting (\n -> mkBatchTx (length w8Scripts) w8TopExtra w8SubTx n (Coin 1_000_000))

w8LockingScript :: NativeScript DijkstraEra
w8LockingScript = case w8Scripts of
  (script : _) -> script
  [] -> error "W8 has no scripts"

w8Tx :: Tx TopTx DijkstraEra
w8Tx =
  minFeeTx
    (\fee -> mkBatchTx (length w8Scripts) w8TopExtra w8SubTx w8SubTxCount fee)
    w8Scripts
    w8LockingScript

--------------------------------------------------------------------------------
-- W9: deep tree
--------------------------------------------------------------------------------

mkDeepScript :: Int -> NativeScript DijkstraEra
mkDeepScript depth = go depth
  where
    go 0 = RequireTimeExpire (SlotNo expireBound)
    go k =
      RequireAllOf . SSeq.fromList $
        [ RequireTimeExpire (SlotNo (expireBound + fromIntegral k))
        , go (k - 1)
        ]

w9Depth :: Int
w9Depth = largest (\d -> scriptSize (mkDeepScript d) <= maxScriptSize) 1 maxScriptSize

w9Script :: NativeScript DijkstraEra
w9Script = mkDeepScript w9Depth

w9SubTxCount :: Int
w9SubTxCount = largestFitting (\n -> mkBatchTx 1 id mkSubTx n (Coin 1_000_000))

w9Tx :: Tx TopTx DijkstraEra
w9Tx =
  minFeeTx
    (\fee -> mkBatchTx 1 id mkSubTx w9SubTxCount fee)
    [w9Script]
    w9Script

-- | The largest @n@ in @[lo, hi]@ that satisfies @p@, which must hold for @lo@ and for every
-- number below one that satisfies it.
largest :: (Int -> Bool) -> Int -> Int -> Int
largest p lo hi
  | lo >= hi = lo
  | p mid = largest p mid hi
  | otherwise = largest p lo (mid - 1)
  where
    mid = (lo + hi + 1) `div` 2

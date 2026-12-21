{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.SubTxNativeScriptsSpec (spec) where

import Cardano.Ledger.Allegra.Scripts (pattern RequireTimeExpire, pattern RequireTimeStart)
import Cardano.Ledger.Babbage.Rules (validateFailedBabbageScripts)
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Scripts (DijkstraNativeScript, pattern RequireGuard)
import Cardano.Ledger.Dijkstra.SubTxNativeScripts (
  evalNativeScriptBatched,
  evalNativeScriptReference,
  subTxNativeScriptFailures,
 )
import Cardano.Ledger.Dijkstra.Tx (txNativeScriptContext)
import Cardano.Ledger.Keys (WitVKey, witVKeyHash)
import Cardano.Ledger.Shelley.Rules (ShelleyUtxowPredFailure (..))
import Cardano.Ledger.Shelley.Scripts (
  pattern RequireAllOf,
  pattern RequireAnyOf,
  pattern RequireMOf,
  pattern RequireSignature,
 )
import Cardano.Ledger.State (ScriptsProvided (..))
import Cardano.Ledger.TxIn (TxId (..), mkTxInPartial)
import Cardano.Slotting.Slot (SlotNo (..))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.OSet.Strict as OSet
import qualified Data.Sequence.Strict as SSeq
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Set.NonEmpty as NES
import Lens.Micro ((&), (.~))
import Test.Cardano.Ledger.Binary.Random (mkDummyHash)
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Core.Arbitrary ()
import Test.Cardano.Ledger.Core.KeyPair (mkKeyHash, mkKeyPair, mkWitnessVKey)
import Test.Cardano.Ledger.Core.Utils (mkDummySafeHash)
import Test.Cardano.Ledger.Dijkstra.Arbitrary ()
import qualified Validation

type NScript = DijkstraNativeScript DijkstraEra

spec :: Spec
spec = describe "Sub-transaction native scripts" $ do
  prop "subTxNativeScriptFailures agrees with validateFailedBabbageScripts on each sub-transaction" $
    forAllShrink genBatch shrinkBatch $ \batch ->
      let provided = ScriptsProvided (batchProvided batch)
          subTxs =
            [ (mkSubTx index (tstContext s), provided, tstNeeded s)
            | (index, s) <- zip [1 ..] (batchSubTxs batch)
            ]
          expected =
            Map.fromList
              [ (txIdTx tx, failed)
              | (tx, scripts, needed) <- subTxs
              , let failed = subUtxowFailures tx scripts needed
              , not (Set.null failed)
              ]
       in subTxNativeScriptFailures evalNativeScriptBatched subTxs === expected

  prop "evalNativeScriptBatched agrees with evalNativeScriptReference" $
    forAll genScript $ \script ->
      -- these magic numbers are because we batch them in multiples of 64 subtxs
      forAll (elements [1, 63, 64, 65]) $ \count ->
        forAll (vectorOf count (txNativeScriptContext . mkSubTx 0 <$> genContext)) $ \contexts ->
          let uses = zip (map (TxId . mkDummySafeHash) [0 ..]) contexts
           in evalNativeScriptBatched script uses === evalNativeScriptReference script uses

subUtxowFailures ::
  Tx SubTx DijkstraEra -> ScriptsProvided DijkstraEra -> Set ScriptHash -> Set ScriptHash
subUtxowFailures tx provided needed =
  case validateFailedBabbageScripts tx provided needed of
    Validation.Success () -> Set.empty
    Validation.Failure (ScriptWitnessNotValidatingUTXOW failed :| []) -> NES.toSet failed
    Validation.Failure _ -> error "validateFailedBabbageScripts reports failing scripts only"

--------------------------------------------------------------------------------
-- Batches
--------------------------------------------------------------------------------

data Batch = Batch
  { batchProvided :: Map ScriptHash (Script DijkstraEra)
  , batchSubTxs :: [TestSubTx]
  }
  deriving (Show)

data TestSubTx = TestSubTx
  { tstContext :: TestContext
  , tstNeeded :: Set ScriptHash
  }
  deriving (Show)

-- | What the native scripts of a sub-transaction read from it.
data TestContext = TestContext
  { tcSigners :: [WitVKey Witness]
  , tcInterval :: ValidityInterval
  , tcGuards :: [Credential Guard]
  }
  deriving (Show)

-- | A sub-transaction with the given context. Sub-transactions with distinct indices have
-- distinct ids.
mkSubTx :: Int -> TestContext -> Tx SubTx DijkstraEra
mkSubTx index (TestContext signers interval guards) =
  mkBasicTx body & witsTxL . addrTxWitsL .~ Set.fromList signers
  where
    body =
      mkBasicTxBody
        & inputsTxBodyL .~ Set.singleton (mkTxInPartial (TxId (mkDummySafeHash index)) 0)
        & vldtTxBodyL .~ interval
        & guardsTxBodyL .~ OSet.fromList guards

scriptHashOf :: NScript -> ScriptHash
scriptHashOf = hashScript @DijkstraEra . fromNativeScript

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

signerPool :: [WitVKey Witness]
signerPool = [mkWitnessVKey (mkDummySafeHash 0) (mkKeyPair @Witness i) | i <- [1 .. 4]]

guardPool :: [Credential Guard]
guardPool =
  map (KeyHashObj . mkKeyHash) [5, 6]
    ++ map (ScriptHashObj . ScriptHash . mkDummyHash) [5, 6 :: Int]

slotPool :: [SlotNo]
slotPool = map SlotNo ([0 .. 10] ++ [maxBound - 1, maxBound])

genLeaf :: Gen NScript
genLeaf =
  oneof
    [ RequireSignature . witVKeyHash <$> elements signerPool
    , RequireGuard <$> elements guardPool
    , RequireTimeStart <$> elements slotPool
    , RequireTimeExpire <$> elements slotPool
    ]

genScript :: Gen NScript
genScript = sized $ \size -> go (min size 60)
  where
    go budget
      | budget <= 1 = genLeaf
      | otherwise = frequency [(3, genLeaf), (6, genNode budget), (1, genWideMOf)]
    genNode budget = do
      k <- choose (0, 5)
      children <- SSeq.fromList <$> vectorOf k (go ((budget - 1) `div` max 1 k))
      m <- frequency [(10, choose (-1, k + 1)), (1, elements [minBound, maxBound])]
      elements [RequireAllOf children, RequireAnyOf children, RequireMOf m children]
    -- Enough children for the batched evaluator's counter to need several bit planes
    genWideMOf = do
      k <- choose (6, 300)
      m <- frequency [(9, choose (2, k - 1)), (1, choose (-1, k + 1))]
      RequireMOf m . SSeq.fromList <$> vectorOf k genLeaf

genContext :: Gen TestContext
genContext = do
  signers <- sublistOf signerPool
  guards <- sublistOf guardPool
  start <- genSlot
  end <- genSlot
  pure
    TestContext
      { tcSigners = signers
      , tcInterval = ValidityInterval start end
      , tcGuards = guards
      }
  where
    genSlot = frequency [(1, pure SNothing), (4, SJust <$> elements slotPool)]

genBatch :: Gen Batch
genBatch = do
  natives <- choose (1, 4) >>= \n -> vectorOf n genScript
  others <-
    choose (0, 2) >>= \n ->
      vectorOf n (arbitrary @(Script DijkstraEra) `suchThat` (isNothing . getNativeScript))
  unprovided <- choose (0, 2) >>= \n -> vectorOf n (arbitrary @ScriptHash)
  let provided =
        Map.fromList $
          [(scriptHashOf script, fromNativeScript script) | script <- natives]
            ++ [(hashScript @DijkstraEra script, script) | script <- others]
      hashes = Map.keys provided ++ unprovided
  contexts <- choose (1, 4) >>= \n -> vectorOf n genContext
  subTxCount <- choose (1, 80)
  subTxs <-
    vectorOf subTxCount $
      TestSubTx
        <$> frequency [(3, elements contexts), (1, genContext)]
        <*> (Set.fromList <$> sublistOf hashes)
  pure (Batch provided subTxs)

shrinkBatch :: Batch -> [Batch]
shrinkBatch (Batch provided subTxs) =
  [Batch provided subTxs' | subTxs' <- shrinkList shrinkSubTx subTxs]
    ++ [ Batch
           (Map.insert scriptHash' (fromNativeScript script') (Map.delete scriptHash provided))
           (map (rename scriptHash scriptHash') subTxs)
       | (scriptHash, script) <- Map.toList provided
       , Just nativeScript <- [getNativeScript script]
       , script' <- shrinkScript nativeScript
       , let scriptHash' = scriptHashOf script'
       , scriptHash' `Map.notMember` provided
       ]
  where
    shrinkSubTx s@TestSubTx {tstNeeded} =
      [s {tstNeeded = Set.fromList needed} | needed <- shrinkList (const []) (Set.toList tstNeeded)]
    rename old new s@TestSubTx {tstNeeded}
      | old `Set.member` tstNeeded = s {tstNeeded = Set.insert new (Set.delete old tstNeeded)}
      | otherwise = s

shrinkScript :: NScript -> [NScript]
shrinkScript = \case
  RequireAllOf xs -> toList xs ++ [RequireAllOf (SSeq.fromList xs') | xs' <- shrinkChildren xs]
  RequireAnyOf xs -> toList xs ++ [RequireAnyOf (SSeq.fromList xs') | xs' <- shrinkChildren xs]
  RequireMOf m xs ->
    toList xs
      ++ [RequireMOf m' xs | m' <- shrink m]
      ++ [RequireMOf m (SSeq.fromList xs') | xs' <- shrinkChildren xs]
  _ -> []
  where
    shrinkChildren = shrinkList shrinkScript . toList

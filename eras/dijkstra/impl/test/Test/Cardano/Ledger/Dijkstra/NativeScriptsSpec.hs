{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

-- | 'evaluateV2', which LEDGER runs, must give the same result as 'evaluateV1', the
-- level-by-level evaluation the ledger did before, on every batch. The other properties
-- each check one pass of EvaluatorV2, to point at the pass that is wrong when the two
-- evaluators disagree.
module Test.Cardano.Ledger.Dijkstra.NativeScriptsSpec (spec) where

import Cardano.Ledger.Allegra.Scripts (
  ValidityInterval (..),
  pattern RequireTimeExpire,
  pattern RequireTimeStart,
 )
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Core (
  KeyHash,
  KeyRole (..),
  Script,
  ScriptHash,
  fromNativeScript,
  getNativeScript,
  hashScript,
 )
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.NativeScripts (
  Level (..),
  LevelKey (..),
  NativeContext (..),
  NativeScriptFailures (..),
 )
import Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV1 (evaluateV1)
import Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV2 (
  CompiledScript (..),
  Lane (..),
  LeafMasks (..),
  compileScript,
  countAtLeast,
  evaluateV2,
  leafMasks,
  pattern TagAllOf,
  pattern TagAnyOf,
  pattern TagGuard,
  pattern TagMOf,
  pattern TagSignature,
  pattern TagTimeExpire,
  pattern TagTimeStart,
 )
import Cardano.Ledger.Dijkstra.Scripts (DijkstraNativeScript, pattern RequireGuard)
import Cardano.Ledger.Shelley.Scripts (
  pattern RequireAllOf,
  pattern RequireAnyOf,
  pattern RequireMOf,
  pattern RequireSignature,
 )
import Cardano.Ledger.TxIn (TxId (..))
import Cardano.Slotting.Slot (SlotNo (..))
import Data.Bits (bit, complement, testBit, (.|.))
import Data.Foldable (foldl', toList)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.OSet.Strict as OSet
import qualified Data.Sequence.Strict as SSeq
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Core.Arbitrary ()
import Test.Cardano.Ledger.Core.Utils (mkDummySafeHash)
import Test.Cardano.Ledger.Dijkstra.Arbitrary ()

type NScript = DijkstraNativeScript DijkstraEra

spec :: Spec
spec = describe "Native script evaluators" $ do
  describe "EvaluatorV2 agrees with EvaluatorV1" $ do
    prop "on arbitrary batches" $
      checkCoverage $
        forAll genPools $ \pools ->
          forAllShrink (genBatch pools) shrinkBatch $ \batch ->
            let levels = toLevels batch
                expected = evaluateV1 levels
             in coverBatch batch expected $ evaluateV2 levels === expected

    prop "when a script is needed at exactly 1, 63, 64, 65, 128 or 129 levels" $
      forAll genPools $ \pools ->
        forAll (genScript pools) $ \script ->
          forAll (elements [1, 63, 64, 65, 128, 129]) $ \count ->
            forAll (vectorOf count (genContext pools)) $ \contexts ->
              let levels = singleScriptLevels script contexts
               in evaluateV2 levels === evaluateV1 levels

    it "on a chain of 2,000 nested AllOfs" $
      -- holds when the interval ends by slot 8,000, the smallest threshold
      agreeOnEnds
        ( foldr
            (\i inner -> RequireAllOf (SSeq.fromList [RequireTimeExpire (SlotNo (10_000 - i)), inner]))
            (RequireTimeExpire (SlotNo 10_000))
            [1 .. 2_000]
        )
        [0, 50 .. 10_000]

    it "on an MOf of 1,100 out of 1,500 children" $
      -- holds when the interval ends by slot 401
      agreeOnEnds
        (RequireMOf 1_100 (SSeq.fromList [RequireTimeExpire (SlotNo i) | i <- [1 .. 1_500]]))
        [0, 5 .. 1_500]

  describe "EvaluatorV2's passes" $ do
    prop "compileScript keeps the script, in well-formed arrays" $
      forAll genPools $ \pools ->
        forAll (genScript pools) $ \script ->
          let compiled = compileScript script
           in counterexample (show compiled) $
                wellFormed compiled .&&. decompile compiled === script

    prop "leafMasks gives the uses each leaf value holds in" $
      forAll genPools $ \pools ->
        forAll (genScript pools) $ \script ->
          forAll (choose (1, 64) >>= \n -> vectorOf n (genContext pools)) $ \contexts ->
            let compiled = compileScript script
                lane = Lane (zip (TopLevel : map subLevel [1 ..]) contexts)
             in leafMasks compiled lane === naiveLeafMasks compiled contexts

    prop "countAtLeast gives the uses in which at least m children hold" $
      forAll (choose (1, 64)) $ \useCount ->
        forAll (choose (2, 300)) $ \count ->
          forAll (choose (1, count)) $ \m ->
            forAll (vectorOf count (genMask useCount (fromIntegral m / fromIntegral count))) $ \masks ->
              countAtLeast (fullMask useCount) m count masks === naiveAtLeast useCount m masks

--------------------------------------------------------------------------------
-- Batches
--------------------------------------------------------------------------------

-- | A batch: its levels share the provided scripts, as in a real batch.
data Batch = Batch
  { batchProvided :: Map ScriptHash (Script DijkstraEra)
  , batchLevels :: [TestLevel]
  }
  deriving (Show)

data TestLevel = TestLevel
  { tlKey :: LevelKey
  , tlContext :: NativeContext
  , tlNeeded :: Set ScriptHash
  }
  deriving (Show)

toLevels :: Batch -> [Level DijkstraEra]
toLevels (Batch provided levels) =
  [Level key ctx provided needed | TestLevel key ctx needed <- levels]

subLevel :: Int -> LevelKey
subLevel i = SubLevel (TxId (mkDummySafeHash i))

scriptHashOf :: NScript -> ScriptHash
scriptHashOf = hashScript @DijkstraEra . fromNativeScript

-- | Every level needs the script, each in its own context.
singleScriptLevels :: NScript -> [NativeContext] -> [Level DijkstraEra]
singleScriptLevels script contexts =
  [ Level key ctx provided (Set.singleton scriptHash)
  | (key, ctx) <- zip (TopLevel : map subLevel [1 ..]) contexts
  ]
  where
    scriptHash = scriptHashOf script
    provided = Map.singleton scriptHash (fromNativeScript script)

-- | Both evaluators agree on a script needed in transactions whose validity intervals end
-- at the given slots, and the script passes in some of them and fails in others.
agreeOnEnds :: NScript -> [Word64] -> Expectation
agreeOnEnds script ends = do
  let levels =
        singleScriptLevels
          script
          [ NativeContext mempty (ValidityInterval SNothing (SJust (SlotNo end))) mempty
          | end <- ends
          ]
      NativeScriptFailures failures = evaluateV1 levels
  evaluateV2 levels `shouldBe` evaluateV1 levels
  Map.size failures `shouldSatisfy` (\n -> n > 0 && n < length levels)

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

-- | Small pools of keys, guards and slots, so that leaves often hold in a context and
-- often don't.
data Pools = Pools
  { poolKeys :: [KeyHash Witness]
  , poolGuards :: [Credential Guard]
  , poolSlots :: [SlotNo]
  }
  deriving (Show)

genPools :: Gen Pools
genPools = do
  keys <- vectorOf 4 arbitrary
  guardKeys <- vectorOf 2 arbitrary
  guardScripts <- vectorOf 2 arbitrary
  pure
    Pools
      { poolKeys = keys
      , poolGuards = map KeyHashObj guardKeys ++ map ScriptHashObj guardScripts
      , poolSlots = map SlotNo ([0 .. 10] ++ [maxBound - 1, maxBound])
      }

genLeaf :: Pools -> Gen NScript
genLeaf pools =
  oneof
    [ RequireSignature <$> elements (poolKeys pools)
    , RequireGuard <$> elements (poolGuards pools)
    , RequireTimeStart <$> elements (poolSlots pools)
    , RequireTimeExpire <$> elements (poolSlots pools)
    ]

genScript :: Pools -> Gen NScript
genScript pools = sized $ \size -> go (min size 60)
  where
    go budget
      | budget <= 1 = genLeaf pools
      | otherwise = frequency [(3, genLeaf pools), (6, genNode budget), (1, genWideMOf)]
    genNode budget = do
      k <- choose (0, 5)
      children <- SSeq.fromList <$> vectorOf k (go ((budget - 1) `div` max 1 k))
      m <- frequency [(10, choose (-1, k + 1)), (1, elements [minBound, maxBound])]
      elements [RequireAllOf children, RequireAnyOf children, RequireMOf m children]
    -- Enough children for EvaluatorV2's counter to need several bit planes
    genWideMOf = do
      k <- choose (6, 300)
      m <- frequency [(9, choose (2, k - 1)), (1, choose (-1, k + 1))]
      RequireMOf m . SSeq.fromList <$> vectorOf k (genLeaf pools)

genContext :: Pools -> Gen NativeContext
genContext pools = do
  keys <- sublistOf (poolKeys pools)
  guards <- sublistOf (poolGuards pools)
  start <- genSlot
  end <- genSlot
  pure
    NativeContext
      { ncKeyHashes = Set.fromList keys
      , ncInterval = ValidityInterval start end
      , ncGuards = OSet.fromList guards
      }
  where
    genSlot = frequency [(1, pure SNothing), (4, SJust <$> elements (poolSlots pools))]

-- | A top level and up to 200 sub-transactions. They need a few native scripts, scripts
-- that are not native, and scripts that are not provided. Their contexts often repeat.
genBatch :: Pools -> Gen Batch
genBatch pools = do
  natives <- choose (1, 4) >>= \n -> vectorOf n (genScript pools)
  others <-
    choose (0, 2) >>= \n ->
      vectorOf n (arbitrary @(Script DijkstraEra) `suchThat` (isNothing . getNativeScript))
  unprovided <- choose (0, 2) >>= \n -> vectorOf n (arbitrary @ScriptHash)
  let provided =
        Map.fromList $
          [(scriptHashOf script, fromNativeScript script) | script <- natives]
            ++ [(hashScript @DijkstraEra script, script) | script <- others]
      hashes = Map.keys provided ++ unprovided
  contexts <- choose (1, 4) >>= \n -> vectorOf n (genContext pools)
  subCount <- frequency [(3, choose (0, 20)), (1, choose (20, 200))]
  levels <-
    mapM
      ( \key -> do
          ctx <- frequency [(3, elements contexts), (1, genContext pools)]
          needed <- Set.fromList <$> sublistOf hashes
          pure (TestLevel key ctx needed)
      )
      (TopLevel : map subLevel [1 .. subCount])
  pure (Batch provided levels)

-- | Drop levels and needed hashes, or shrink a native script (and rename it where it is
-- needed).
shrinkBatch :: Batch -> [Batch]
shrinkBatch (Batch provided levels) =
  [Batch provided levels' | levels' <- shrinkList shrinkLevel levels]
    ++ [ Batch
           (Map.insert scriptHash' (fromNativeScript script') (Map.delete scriptHash provided))
           (map (rename scriptHash scriptHash') levels)
       | (scriptHash, script) <- Map.toList provided
       , Just nativeScript <- [getNativeScript script]
       , script' <- shrinkScript nativeScript
       , let scriptHash' = scriptHashOf script'
       , scriptHash' `Map.notMember` provided
       ]
  where
    shrinkLevel level@TestLevel {tlNeeded} =
      [level {tlNeeded = Set.fromList needed} | needed <- shrinkList (const []) (Set.toList tlNeeded)]
    rename old new level@TestLevel {tlNeeded}
      | old `Set.member` tlNeeded = level {tlNeeded = Set.insert new (Set.delete old tlNeeded)}
      | otherwise = level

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

coverBatch :: Batch -> NativeScriptFailures -> Property -> Property
coverBatch (Batch provided levels) (NativeScriptFailures failures) =
  cover 30 (0 < failureCount && failureCount < useCount) "some uses pass and some fail"
    . cover 10 (Map.member TopLevel failures) "the top level fails"
    . cover 5 (maximum (0 : Map.elems usesPerScript) > 64) "a script is needed at more than 64 levels"
    . cover 10 (any countsChildren natives) "an MOf counts more than 5 children"
    . cover 10 (neededAnywhere isNotNative) "a level needs a script that is not native"
    . cover 10 (neededAnywhere (`Map.notMember` provided)) "a level needs a script that is not provided"
  where
    natives = Map.mapMaybe getNativeScript provided
    usesPerScript =
      Map.fromListWith
        (+)
        [(h, 1 :: Int) | TestLevel _ _ needed <- levels, h <- Set.toList needed, h `Map.member` natives]
    useCount = sum usesPerScript
    failureCount = sum (map Set.size (Map.elems failures))
    isNotNative h = h `Map.member` provided && h `Map.notMember` natives
    neededAnywhere p = any (any p . tlNeeded) levels

-- | Whether the script has an @MOf@ that EvaluatorV2 evaluates with its counter, and that
-- has more than 5 children.
countsChildren :: NScript -> Bool
countsChildren = \case
  RequireAllOf xs -> any countsChildren xs
  RequireAnyOf xs -> any countsChildren xs
  RequireMOf m xs -> (length xs > 5 && 1 < m && m < length xs) || any countsChildren xs
  _ -> False

--------------------------------------------------------------------------------
-- Passes
--------------------------------------------------------------------------------

-- | The arrays have one entry per node, every node but the root is the child of exactly
-- one node that comes before it, and every argument is within its table.
wellFormed :: CompiledScript -> Property
wellFormed script =
  conjoin
    [ counterexample "the node arrays differ in length" $
        all ((== nodeCount) . VU.length) [csArgs script, csChildStart script, csChildCount script]
    , counterexample "not every node but the root is the child of exactly one node" $
        sort (VU.toList (csChildren script)) === [1 .. nodeCount - 1]
    , conjoin (map node [0 .. nodeCount - 1])
    ]
  where
    nodeCount = VU.length (csTags script)
    node i =
      let arg = csArgs script VU.! i
          start = csChildStart script VU.! i
          count = csChildCount script VU.! i
          children = [csChildren script VU.! slot | slot <- [start .. start + count - 1]]
          leafOf size = count == 0 && 0 <= arg && arg < size
          internal = 0 <= start && start + count <= VU.length (csChildren script) && all (> i) children
       in counterexample ("node " <> show i) $ case csTags script VU.! i of
            TagSignature -> leafOf (Map.size (csKeys script))
            TagGuard -> leafOf (Map.size (csGuards script))
            TagTimeStart -> leafOf (VU.length (csStarts script))
            TagTimeExpire -> leafOf (VU.length (csExpires script))
            TagAllOf -> internal
            TagAnyOf -> internal
            TagMOf -> internal
            _ -> False

-- | The script the arrays describe.
decompile :: CompiledScript -> NScript
decompile script = node 0
  where
    keys = Map.keys (csKeys script)
    guards = Map.keys (csGuards script)
    node i =
      let arg = csArgs script VU.! i
          start = csChildStart script VU.! i
          children =
            SSeq.fromList
              [ node (csChildren script VU.! slot)
              | slot <- [start .. start + csChildCount script VU.! i - 1]
              ]
       in case csTags script VU.! i of
            TagSignature -> RequireSignature (keys !! arg)
            TagGuard -> RequireGuard (guards !! arg)
            TagTimeStart -> RequireTimeStart (SlotNo (csStarts script VU.! arg))
            TagTimeExpire -> RequireTimeExpire (SlotNo (csExpires script VU.! arg))
            TagAllOf -> RequireAllOf children
            TagAnyOf -> RequireAnyOf children
            TagMOf -> RequireMOf arg children
            tag -> error ("Unknown tag " <> show tag)

-- | Each leaf value's mask, worked out one context at a time.
naiveLeafMasks :: CompiledScript -> [NativeContext] -> LeafMasks
naiveLeafMasks script contexts =
  LeafMasks
    { lmAll = holdingIn (const True)
    , lmKeys =
        VU.fromList [holdingIn ((key `Set.member`) . ncKeyHashes) | key <- Map.keys (csKeys script)]
    , lmGuards =
        VU.fromList [holdingIn ((cred `OSet.member`) . ncGuards) | cred <- Map.keys (csGuards script)]
    , lmStarts = VU.map (holdingIn . startsBy) (csStarts script)
    , lmExpires = VU.map (holdingIn . endsBy) (csExpires script)
    }
  where
    holdingIn holds = foldl' (.|.) 0 [bit j | (j, ctx) <- zip [0 ..] contexts, holds ctx]
    startsBy threshold ctx = case invalidBefore (ncInterval ctx) of
      SJust (SlotNo start) -> threshold <= start
      SNothing -> False
    endsBy threshold ctx = case invalidHereafter (ncInterval ctx) of
      SJust (SlotNo end) -> end <= threshold
      SNothing -> False

fullMask :: Int -> Word64
fullMask useCount = if useCount >= 64 then complement 0 else bit useCount - 1

-- | A mask over the uses, each bit set with the given probability.
genMask :: Int -> Double -> Gen Word64
genMask useCount p =
  foldl' (.|.) 0
    <$> mapM (\j -> (\x -> if x < p then bit j else 0) <$> choose (0, 1)) [0 .. useCount - 1]

naiveAtLeast :: Int -> Int -> [Word64] -> Word64
naiveAtLeast useCount m masks =
  foldl' (.|.) 0 [bit j | j <- [0 .. useCount - 1], length (filter (`testBit` j) masks) >= m]

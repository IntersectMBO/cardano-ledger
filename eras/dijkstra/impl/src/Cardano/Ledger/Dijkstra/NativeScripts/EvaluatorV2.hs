{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | The native-script evaluation LEDGER runs: each needed native script of a batch is
-- evaluated for up to 64 of the levels that need it at once, one bit per level.
--
-- It gives the same result as "Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV1", which
-- evaluates a script once for every level that needs it. Here a script's cost grows with
-- the number of levels needing it divided by 64, and the per-node work is a few word
-- operations on flat arrays.
--
-- 'evaluateV2' runs these passes:
--
-- 1. 'groupUses': the needed native scripts of every level, grouped by script.
-- 2. 'compileScript': each script flattened into arrays, its leaf values numbered.
-- 3. 'toLanes': the levels that need a script, in lanes of up to 64.
-- 4. 'leafMasks': for a lane, the levels each leaf value holds in, as bit masks.
-- 5. 'walk': the script evaluated on those masks, for the whole lane at once.
-- 6. 'laneFailures' and 'collectFailures': the result bits back to levels.
module Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV2 (
  evaluateV2,

  -- * 1. Grouping the uses of each script
  ScriptUses (..),
  groupUses,

  -- * 2. Compiling a script
  CompiledScript (..),
  compileScript,
  pattern TagSignature,
  pattern TagGuard,
  pattern TagTimeStart,
  pattern TagTimeExpire,
  pattern TagAllOf,
  pattern TagAnyOf,
  pattern TagMOf,

  -- * 3. Splitting the uses into lanes
  Lane (..),
  toLanes,

  -- * 4. Leaf masks
  LeafMasks (..),
  leafMasks,

  -- * 5. Walking the script
  walk,
  countAtLeast,

  -- * 6. Back to levels
  laneFailures,
  collectFailures,
) where

import Cardano.Ledger.Allegra.Scripts (ValidityInterval (..))
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Core
import Cardano.Ledger.Credential (Credential)
import Cardano.Ledger.Dijkstra.NativeScripts (
  Level (..),
  LevelKey,
  NativeContext (..),
  NativeScriptFailures (..),
 )
import Cardano.Ledger.Dijkstra.Scripts (
  DijkstraNativeScript,
  DijkstraNativeScriptRaw (..),
 )
import Cardano.Ledger.MemoBytes (getMemoRawType)
import Cardano.Slotting.Slot (SlotNo (..))
import Control.Monad.ST (runST)
import Data.Bits (
  bit,
  complement,
  countLeadingZeros,
  finiteBitSize,
  testBit,
  xor,
  (.&.),
  (.|.),
 )
import Data.Foldable (foldl', toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.OSet.Strict as OSet
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as MVU
import Data.Word (Word64, Word8)

evaluateV2 ::
  (EraScript era, NativeScript era ~ DijkstraNativeScript era) =>
  [Level era] ->
  NativeScriptFailures
evaluateV2 levels =
  collectFailures
    [ (key, scriptHash)
    | (scriptHash, ScriptUses script uses) <- Map.toList (groupUses levels)
    , let compiled = compileScript script
    , lane <- toLanes uses
    , key <- laneFailures lane (walk compiled (leafMasks compiled lane))
    ]

--------------------------------------------------------------------------------
-- 1. Grouping the uses of each script
--------------------------------------------------------------------------------

-- | A needed native script, with the levels that need it, in the order of the levels.
data ScriptUses era = ScriptUses !(DijkstraNativeScript era) ![(LevelKey, NativeContext)]

-- | The needed native scripts of every level, grouped by script. A level needs a native
-- script when it needs its hash and the script it was provided with that hash is native:
-- the scripts its level-by-level check used to evaluate.
groupUses ::
  forall era.
  (EraScript era, NativeScript era ~ DijkstraNativeScript era) =>
  [Level era] ->
  Map ScriptHash (ScriptUses era)
groupUses = foldr addLevel Map.empty
  where
    -- The levels are added last to first, and each use goes in front of the later ones.
    addLevel :: Level era -> Map ScriptHash (ScriptUses era) -> Map ScriptHash (ScriptUses era)
    addLevel (Level key context provided needed) uses =
      foldr
        (addUse key context)
        uses
        [ (scriptHash, nativeScript)
        | scriptHash <- Set.toList needed
        , Just script <- [Map.lookup scriptHash provided]
        , Just nativeScript <- [getNativeScript script]
        ]
    addUse ::
      LevelKey ->
      NativeContext ->
      (ScriptHash, DijkstraNativeScript era) ->
      Map ScriptHash (ScriptUses era) ->
      Map ScriptHash (ScriptUses era)
    addUse key context (scriptHash, nativeScript) =
      Map.insertWith
        (\_ (ScriptUses script later) -> ScriptUses script ((key, context) : later))
        scriptHash
        (ScriptUses nativeScript [(key, context)])

--------------------------------------------------------------------------------
-- 2. Compiling a script
--------------------------------------------------------------------------------

-- | A native script flattened into arrays, with one entry per node in each of the first
-- four. Nodes are numbered in preorder: the root is node 0, and a node comes before its
-- children. A node's children are listed in 'csChildren', from 'csChildStart' on.
--
-- A leaf's argument is the index of its value in the leaf tables: 'csKeys', 'csGuards',
-- 'csStarts' or 'csExpires'. An @MOf@'s argument is its @m@.
data CompiledScript = CompiledScript
  { csTags :: !(VU.Vector Word8)
  , csArgs :: !(VU.Vector Int)
  , csChildStart :: !(VU.Vector Int)
  , csChildCount :: !(VU.Vector Int)
  , csChildren :: !(VU.Vector Int)
  , csKeys :: !(Map (KeyHash Witness) Int)
  -- ^ The distinct 'DijkstraRequireSignature' keys, numbered in order
  , csGuards :: !(Map (Credential Guard) Int)
  -- ^ The distinct 'DijkstraRequireGuard' credentials, numbered in order
  , csStarts :: !(VU.Vector Word64)
  -- ^ The distinct 'DijkstraTimeStart' slots, ascending
  , csExpires :: !(VU.Vector Word64)
  -- ^ The distinct 'DijkstraTimeExpire' slots, ascending
  }
  deriving (Eq, Show)

pattern TagSignature, TagGuard, TagTimeStart, TagTimeExpire, TagAllOf, TagAnyOf, TagMOf :: Word8
pattern TagSignature = 0
pattern TagGuard = 1
pattern TagTimeStart = 2
pattern TagTimeExpire = 3
pattern TagAllOf = 4
pattern TagAnyOf = 5
pattern TagMOf = 6

-- | Number the script's leaf values, then write its nodes out in preorder.
compileScript :: DijkstraNativeScript era -> CompiledScript
compileScript script = flatten (collectLeaves script) script

-- | The distinct leaf values of a script, and its number of nodes.
data Leaves = Leaves
  { leavesNodeCount :: !Int
  , leavesKeys :: !(Set (KeyHash Witness))
  , leavesGuards :: !(Set (Credential Guard))
  , leavesStarts :: !(Set SlotNo)
  , leavesExpires :: !(Set SlotNo)
  }

collectLeaves :: DijkstraNativeScript era -> Leaves
collectLeaves = go (Leaves 0 Set.empty Set.empty Set.empty Set.empty)
  where
    go leaves script =
      let counted = leaves {leavesNodeCount = leavesNodeCount leaves + 1}
       in case getMemoRawType script of
            DijkstraRequireSignature key ->
              counted {leavesKeys = Set.insert key (leavesKeys counted)}
            DijkstraRequireGuard cred ->
              counted {leavesGuards = Set.insert cred (leavesGuards counted)}
            DijkstraTimeStart slot ->
              counted {leavesStarts = Set.insert slot (leavesStarts counted)}
            DijkstraTimeExpire slot ->
              counted {leavesExpires = Set.insert slot (leavesExpires counted)}
            DijkstraRequireAllOf children -> foldl' go counted children
            DijkstraRequireAnyOf children -> foldl' go counted children
            DijkstraRequireMOf _ children -> foldl' go counted children

-- | Give each value in the set its position in it.
numbered :: Set k -> Map k Int
numbered values = Map.fromDistinctAscList (zip (Set.toAscList values) [0 ..])

flatten :: Leaves -> DijkstraNativeScript era -> CompiledScript
flatten leaves script = runST $ do
  let nodeCount = leavesNodeCount leaves
      keyIndex = numbered (leavesKeys leaves)
      guardIndex = numbered (leavesGuards leaves)
      startIndex = numbered (leavesStarts leaves)
      expireIndex = numbered (leavesExpires leaves)
  tags <- MVU.new nodeCount
  args <- MVU.new nodeCount
  childStart <- MVU.new nodeCount
  childCount <- MVU.new nodeCount
  children <- MVU.new (nodeCount - 1)
  let
    -- Write the node numbered @self@. Its descendants get the numbers from @freeNode@ on,
    -- and its children take the slots of @children@ from @freeSlot@ on. Returns the next
    -- free number and slot.
    go node !self !freeNode !freeSlot =
      case getMemoRawType node of
        DijkstraRequireSignature key -> leaf TagSignature (keyIndex Map.! key)
        DijkstraRequireGuard cred -> leaf TagGuard (guardIndex Map.! cred)
        DijkstraTimeStart slot -> leaf TagTimeStart (startIndex Map.! slot)
        DijkstraTimeExpire slot -> leaf TagTimeExpire (expireIndex Map.! slot)
        DijkstraRequireAllOf xs -> internal TagAllOf 0 (toList xs)
        DijkstraRequireAnyOf xs -> internal TagAnyOf 0 (toList xs)
        DijkstraRequireMOf m xs -> internal TagMOf m (toList xs)
      where
        write tag arg start count = do
          MVU.unsafeWrite tags self tag
          MVU.unsafeWrite args self arg
          MVU.unsafeWrite childStart self start
          MVU.unsafeWrite childCount self count
        leaf tag arg = do
          write tag arg 0 0
          pure (freeNode, freeSlot)
        internal tag arg xs = do
          let count = length xs
          write tag arg freeSlot count
          -- The children's slots are reserved first, so the descendants' slots come after.
          let writeChildren [] _ !nextNode !nextSlot = pure (nextNode, nextSlot)
              writeChildren (x : rest) !j !nextNode !nextSlot = do
                MVU.unsafeWrite children (freeSlot + j) nextNode
                (nextNode', nextSlot') <- go x nextNode (nextNode + 1) nextSlot
                writeChildren rest (j + 1) nextNode' nextSlot'
          writeChildren xs (0 :: Int) freeNode (freeSlot + count)
  _ <- go script 0 1 0
  tags' <- VU.unsafeFreeze tags
  args' <- VU.unsafeFreeze args
  childStart' <- VU.unsafeFreeze childStart
  childCount' <- VU.unsafeFreeze childCount
  children' <- VU.unsafeFreeze children
  pure
    CompiledScript
      { csTags = tags'
      , csArgs = args'
      , csChildStart = childStart'
      , csChildCount = childCount'
      , csChildren = children'
      , csKeys = keyIndex
      , csGuards = guardIndex
      , csStarts = slotVector (leavesStarts leaves)
      , csExpires = slotVector (leavesExpires leaves)
      }
  where
    slotVector = VU.fromList . map unSlotNo . Set.toAscList

--------------------------------------------------------------------------------
-- 3. Splitting the uses into lanes
--------------------------------------------------------------------------------

-- | Up to 64 uses of a script, evaluated together. In the masks of a lane, bit @j@ stands
-- for its @j@-th use.
newtype Lane = Lane [(LevelKey, NativeContext)]

toLanes :: [(LevelKey, NativeContext)] -> [Lane]
toLanes [] = []
toLanes uses = let (lane, rest) = splitAt 64 uses in Lane lane : toLanes rest

--------------------------------------------------------------------------------
-- 4. Leaf masks
--------------------------------------------------------------------------------

-- | For one lane, the uses in which each leaf value holds, indexed like the leaf tables of
-- the script.
data LeafMasks = LeafMasks
  { lmAll :: !Word64
  -- ^ Every use of the lane
  , lmKeys :: !(VU.Vector Word64)
  , lmGuards :: !(VU.Vector Word64)
  , lmStarts :: !(VU.Vector Word64)
  , lmExpires :: !(VU.Vector Word64)
  }
  deriving (Eq, Show)

-- | The work does not grow with the number of leaves: signers and guards are looked up in
-- the script's tables, one context entry at a time, and each kind of time leaf takes one
-- sort of the uses and one sweep over the thresholds.
leafMasks :: CompiledScript -> Lane -> LeafMasks
leafMasks script (Lane uses) =
  LeafMasks
    { lmAll = if useCount >= 64 then complement 0 else bit useCount - 1
    , lmKeys =
        memberMasks
          (csKeys script)
          [(j, key) | (j, context) <- contexts, key <- Set.toList (ncKeyHashes context)]
    , lmGuards =
        memberMasks
          (csGuards script)
          [(j, cred) | (j, context) <- contexts, cred <- Set.toList (OSet.toSet (ncGuards context))]
    , lmStarts =
        startMasks
          (csStarts script)
          [ (start, j) | (j, context) <- contexts, SJust (SlotNo start) <- [invalidBefore (ncInterval context)]
          ]
    , lmExpires =
        expireMasks
          (csExpires script)
          [(end, j) | (j, context) <- contexts, SJust (SlotNo end) <- [invalidHereafter (ncInterval context)]]
    }
  where
    useCount = length uses
    contexts = zip [0 ..] (map snd uses)

-- | Mask @i@ has bit @j@ set when use @j@ has the value numbered @i@.
memberMasks :: Ord k => Map k Int -> [(Int, k)] -> VU.Vector Word64
memberMasks index entries =
  VU.accum
    (.|.)
    (VU.replicate (Map.size index) 0)
    [(i, bit j) | (j, value) <- entries, Just i <- [Map.lookup value index]]

-- | @TimeStart t@ holds in the uses whose validity interval starts at @t@ or later. Going
-- down from the largest threshold, each mask adds the uses whose start reaches it.
startMasks :: VU.Vector Word64 -> [(Word64, Int)] -> VU.Vector Word64
startMasks thresholds starts =
  VU.fromListN count . reverse $ sweep (count - 1) (sortOn (Down . fst) starts) 0
  where
    count = VU.length thresholds
    sweep i pending !mask
      | i < 0 = []
      | otherwise =
          let (reached, rest) = span ((>= thresholds VU.! i) . fst) pending
              mask' = foldl' (\m (_, j) -> m .|. bit j) mask reached
           in mask' : sweep (i - 1) rest mask'

-- | @TimeExpire t@ holds in the uses whose validity interval ends at @t@ or earlier. Going
-- up from the smallest threshold, each mask adds the uses whose end is within it.
expireMasks :: VU.Vector Word64 -> [(Word64, Int)] -> VU.Vector Word64
expireMasks thresholds ends =
  VU.fromListN count $ sweep 0 (sortOn fst ends) 0
  where
    count = VU.length thresholds
    sweep i pending !mask
      | i >= count = []
      | otherwise =
          let (within, rest) = span ((<= thresholds VU.! i) . fst) pending
              mask' = foldl' (\m (_, j) -> m .|. bit j) mask within
           in mask' : sweep (i + 1) rest mask'

--------------------------------------------------------------------------------
-- 5. Walking the script
--------------------------------------------------------------------------------

-- | Evaluate the script for every use of the lane at once: each node gives the mask of the
-- uses it holds in. @AllOf@ stops once it holds in no use, and @AnyOf@ once it holds in
-- all of them.
walk :: CompiledScript -> LeafMasks -> Word64
walk script masks = node 0
  where
    full = lmAll masks
    node i =
      let arg = VU.unsafeIndex (csArgs script) i
          start = VU.unsafeIndex (csChildStart script) i
          end = start + VU.unsafeIndex (csChildCount script) i
       in case VU.unsafeIndex (csTags script) i of
            TagSignature -> VU.unsafeIndex (lmKeys masks) arg
            TagGuard -> VU.unsafeIndex (lmGuards masks) arg
            TagTimeStart -> VU.unsafeIndex (lmStarts masks) arg
            TagTimeExpire -> VU.unsafeIndex (lmExpires masks) arg
            TagAllOf -> allOf start end full
            TagAnyOf -> anyOf start end 0
            TagMOf -> mOf arg start end
            _ -> error "Impossible: compileScript only writes known tags"
    child slot = node (VU.unsafeIndex (csChildren script) slot)
    allOf !slot !end !acc
      | acc == 0 || slot >= end = acc
      | otherwise = allOf (slot + 1) end (acc .&. child slot)
    anyOf !slot !end !acc
      | acc == full || slot >= end = acc
      | otherwise = anyOf (slot + 1) end (acc .|. child slot)
    mOf m start end
      | m <= 0 = full
      | m > count = 0
      | m == 1 = anyOf start end 0
      | m == count = allOf start end full
      | otherwise = countAtLeast full m count [child slot | slot <- [start .. end - 1]]
      where
        count = end - start

-- | The uses in which at least @m@ of the @count@ children hold, for @0 < m <= count@,
-- given the children's masks. The masks are added to a bit-sliced counter, where plane @p@
-- holds bit @p@ of each use's count. The rest of the children are not looked at once they
-- cannot change the result in any use.
countAtLeast :: Word64 -> Int -> Int -> [Word64] -> Word64
countAtLeast full m count childMasks = runST $ do
  planes <- MVU.replicate planeCount (0 :: Word64)
  let
    -- Add one bit to each use's count, carrying from plane @p@ up.
    add !p !carry
      | carry == 0 || p >= planeCount = pure ()
      | otherwise = do
          plane <- MVU.unsafeRead planes p
          MVU.unsafeWrite planes p (plane `xor` carry)
          add (p + 1) (plane .&. carry)
    -- The uses whose count is at least @c@, for @0 < c <= count@: compare the counts with
    -- @c@ from the top plane down.
    reaching c = compareFrom (planeCount - 1) full 0
      where
        compareFrom !p !equal !greater
          | p < 0 = pure (greater .|. equal)
          | otherwise = do
              plane <- MVU.unsafeRead planes p
              if testBit c p
                then compareFrom (p - 1) (equal .&. plane) greater
                else compareFrom (p - 1) (equal .&. complement plane) (greater .|. (equal .&. plane))
    step !_ [] = reaching m
    step !added (mask : rest) = do
      add 0 mask
      let remaining = count - added - 1
      reached <- reaching m
      -- the uses that could still reach m with the remaining children
      possible <- if m <= remaining then pure full else reaching (m - remaining)
      if reached == possible then pure reached else step (added + 1) rest
  step (0 :: Int) childMasks
  where
    planeCount = finiteBitSize count - countLeadingZeros count

--------------------------------------------------------------------------------
-- 6. Back to levels
--------------------------------------------------------------------------------

-- | The levels of the lane where the script fails: the uses whose bit is clear.
laneFailures :: Lane -> Word64 -> [LevelKey]
laneFailures (Lane uses) result =
  [key | (j, (key, _)) <- zip [0 ..] uses, not (testBit result j)]

collectFailures :: [(LevelKey, ScriptHash)] -> NativeScriptFailures
collectFailures failures =
  NativeScriptFailures $
    Map.fromListWith Set.union [(key, Set.singleton scriptHash) | (key, scriptHash) <- failures]

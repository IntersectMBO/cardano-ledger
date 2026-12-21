-- | Things in this module are only used by SubTxNativeScripts, and they are here
-- so that we can hide constructors and preserve invariants in a single place.
module Cardano.Ledger.Dijkstra.SubTxNativeScripts.Internal (
  -- * Leaf table
  Leaf (..),
  LeafIx,
  LeafTable,
  emptyLeafTable,
  lookupOrInsertLeaf,
  leafTableToAscList,

  -- * Chunks
  ContextIx,
  maskFromContexts,
  maskHas,
  Chunk,
  toChunks,
  fromChunk,

  -- * Masks
  Masks,
  collectLeafMasks,
  leafMask,
  matchingLeaves,
) where

import Cardano.Ledger.Credential (Credential)
import Cardano.Ledger.Dijkstra.Tx (NativeScriptContext)
import Cardano.Ledger.Keys (KeyHash, KeyRole (..))
import Cardano.Ledger.TxIn (TxId)
import Cardano.Slotting.Slot (SlotNo)
import Data.Bits (bit, testBit, (.|.))
import Data.Foldable (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)

--------------------------------------------------------------------------------
-- Leaf table
--------------------------------------------------------------------------------

data Leaf
  = LeafKey !(KeyHash Witness)
  | LeafGuard !(Credential Guard)
  | LeafStart !SlotNo
  | LeafExpire !SlotNo
  deriving (Eq, Ord)

newtype LeafIx = LeafIx Int

newtype LeafTable = LeafTable (Map Leaf LeafIx)

emptyLeafTable :: LeafTable
emptyLeafTable = LeafTable Map.empty

lookupOrInsertLeaf :: Leaf -> LeafTable -> (LeafIx, LeafTable)
lookupOrInsertLeaf leaf table@(LeafTable indices) = case Map.lookup leaf indices of
  Just ix -> (ix, table)
  Nothing -> (next, LeafTable (Map.insert leaf next indices))
  where
    next = LeafIx (Map.size indices)

leafTableToAscList :: LeafTable -> [(Leaf, LeafIx)]
leafTableToAscList (LeafTable indices) = Map.toAscList indices

--------------------------------------------------------------------------------
-- Chunks
--------------------------------------------------------------------------------

-- | The index of a context in its 'Chunk', which is also its bit in every mask: one of 64.
newtype ContextIx = ContextIx Int

-- | Context indices to a bitmap, e.g.
--
-- >>> maskFromContexts [0, 2]
-- 0b101
maskFromContexts :: [ContextIx] -> Word64
maskFromContexts = foldl' (\mask (ContextIx j) -> mask .|. bit j) 0

maskHas :: Word64 -> ContextIx -> Bool
maskHas mask (ContextIx j) = testBit mask j

newtype Chunk = Chunk [(ContextIx, (TxId, NativeScriptContext))]

toChunks :: [(TxId, NativeScriptContext)] -> [Chunk]
toChunks [] = []
toChunks values = Chunk (zip (map ContextIx [0 ..]) chunk) : toChunks rest
  where
    (chunk, rest) = splitAt 64 values

fromChunk :: Chunk -> [(ContextIx, (TxId, NativeScriptContext))]
fromChunk (Chunk contexts) = contexts

--------------------------------------------------------------------------------
-- Masks
--------------------------------------------------------------------------------

newtype Masks = Masks (VU.Vector Word64)

-- | OR all the partial leaf masks (for all the leafs in a chunk) to produce the final leaf masks
collectLeafMasks :: LeafTable -> [(LeafIx, Word64)] -> Masks
collectLeafMasks (LeafTable indices) leafBits =
  Masks
    (VU.accum (.|.) (VU.replicate (Map.size indices) 0) [(i, bits) | (LeafIx i, bits) <- leafBits])

leafMask :: Masks -> LeafIx -> Word64
leafMask (Masks leafMasks) (LeafIx i) = VU.unsafeIndex leafMasks i

matchingLeaves :: (k -> Leaf) -> LeafTable -> [(ContextIx, k)] -> [(LeafIx, Word64)]
matchingLeaves toLeaf (LeafTable indices) = mapMaybe leafBit
  where
    leafBit (ContextIx j, value) = (\ix -> (ix, bit j)) <$> Map.lookup (toLeaf value) indices

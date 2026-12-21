{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Native-script evaluation for the subtransactions.
--
-- Native scripts have a simple AST that can be evaluated naively; however, subtransactions
-- share the same 'ScriptProvided' (from 'Cardano.Ledger.Dijkstra.UTxO.getDijkstraScriptsProvided')
-- and any given native script can be needed by more than one subtransaction.
-- If we evaluated them naively (i.e. every subtransaction evaluates the scripts it needs)
-- we'd easily end up re-evaluating things over and over, and that takes a long time.
-- Top level transactions don't have this issue, and can continue using the naive evaluator
-- 'Cardano.Ledger.Babbage.Rules.validateFailedBabbageScripts', but subtransaction
-- use the batched evaluator from this module; the rest of docstring describes its inner workings.
--
-- = The NativeScript AST
--
-- Constructors can either be a \leaf\ (signature, guard, time start and time end),
-- which asks a question about its context, or a \combinator\ (all, any, and mOf).
--
-- In order to evaluate any given script, we need three things from the subtx:
-- the witness key hashes, the validity interval, and the guards. We call this set
-- a 'NativeScriptContext', or just \context\ in this file.
--
-- = The pipeline
--
-- The main idea of this batched evaluator is that it's sort of a JIT+SIMD, and allows
-- us to evaluate the same script for N subtxs at a time.
-- To do this, we turn the native script into a flatter representation, then take the resulting slices,
-- turn them into boolean conditions, pack them into Word64, so we can evaluate 64 contexts at a time.
--
-- This happens in 'evalNativeScriptBatched', and the main operations in the pipeline are:
-- 0. 'subTxsByNativeScriptsNeeded': flip "subtx -> scripts it needs" into "script -> subtxs
-- that need it" so we can JIT the script once and cache that
-- 1. 'compileTree': turn the wire representation of 'DijkstraNativeScript' into
-- a flatter 'FlatNativeScript' tree; it's flatter in the sense that every leaf value is
-- collected and deduplicated into a Map (see 'LeafTable'), and the AST rebuilt
-- to reference the indices in this Map.
-- This returns an evaluation thunk that contains this new tree and the tables.
-- 2. 'toChunks': all the contexts from each subtx that needs this script are collected,
-- and chunked into batches of 64
-- 3. 'leafMasks': the contexts are only ever read here, and turned into bitmasks: one Word64
-- for each leaf of the script, where each of the 64 subtxs sets its bit j to true if that leaf
-- is true for subtx with index j.
-- 4. 'walk': evaluate the script for a whole chunk at once by AND/ORing the masks, or counting
-- for MOf
--
-- This is meant to be a general overview, there are more details and examples in the docs for
-- each of these steps.
module Cardano.Ledger.Dijkstra.SubTxNativeScripts (
  NativeScriptContext (..),
  NativeScriptEvaluator,
  evalNativeScriptBatched,
  evalNativeScriptReference,
  subTxNativeScriptFailuresStAnnTx,
  subTxNativeScriptFailures,
) where

import Cardano.Ledger.Allegra.Scripts (ValidityInterval (..))
import Cardano.Ledger.Alonzo.UTxO (AlonzoEraUTxO (..))
import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra.Scripts (
  DijkstraEraScript,
  DijkstraNativeScript,
  DijkstraNativeScriptRaw (..),
  evalDijkstraNativeScript,
 )
import Cardano.Ledger.Dijkstra.SubTxNativeScripts.Internal
import Cardano.Ledger.Dijkstra.Tx (NativeScriptContext (..), txNativeScriptContext)
import Cardano.Ledger.Dijkstra.TxBody (DijkstraEraTxBody)
import Cardano.Ledger.Dijkstra.UTxO (DijkstraEraUTxO (..))
import Cardano.Ledger.MemoBytes (getMemoRawType)
import Cardano.Ledger.State (ScriptsProvided (..))
import Cardano.Ledger.TxIn (TxId)
import Control.Monad.ST (runST)
import Data.Bits (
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
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed.Mutable as MVU
import Data.Word (Word64)
import Lens.Micro ((^.))

{-

  -- = A small example
  --
  -- Script: @AllOf [Sig A, AnyOf [TimeExpire 100, Sig B]]@, needed by four subtxs:
  --
  -- @
  --        signers   interval ends
  --   c0   A         90
  --   c1   A         120
  --   c2   A, B      120
  --   c3   B         90
  -- @
  --
  -- Leaf tables: keys @A -> 0, B -> 1@; expire slots @100 -> 0@. Masks, with c0 on the right:
  --
  -- @
  --   Sig A            0111
  --   TimeExpire 100   1001
  --   Sig B            1100
  --   AnyOf [..]       1101   (OR)
  --   AllOf [..]       0101   (AND)
  -- @
  --
  -- So c0 and c2 pass, and c1 and c3 get the script's hash in their failures. That's one walk
  -- in place of four, and with 64 contexts it's still one walk.

-}

--------------------------------------------------------------------------------
-- API
--------------------------------------------------------------------------------

subTxNativeScriptFailuresStAnnTx ::
  ( DijkstraEraUTxO era
  , DijkstraEraTxBody era
  , NativeScript era ~ DijkstraNativeScript era
  ) =>
  NativeScriptEvaluator era ->
  StAnnTx TopTx era ->
  Map TxId (Set ScriptHash)
subTxNativeScriptFailuresStAnnTx evaluator stAnnTx =
  subTxNativeScriptFailures evaluator (map subTxInputs (subTransactionsStAnnTx stAnnTx))
  where
    subTxInputs subStAnnTx =
      ( subStAnnTx ^. txStAnnTxG
      , scriptsProvidedStAnnTx subStAnnTx
      , scriptsHashesNeededStAnnTx subStAnnTx
      )

-- | The native scripts that fail for each subtransaction - txs that succeed are
-- omitted from the result.
subTxNativeScriptFailures ::
  (EraTx era, DijkstraEraTxBody era, NativeScript era ~ DijkstraNativeScript era) =>
  NativeScriptEvaluator era ->
  [(Tx SubTx era, ScriptsProvided era, Set ScriptHash)] ->
  Map TxId (Set ScriptHash)
subTxNativeScriptFailures evaluator subTxs =
  Map.fromListWith Set.union $
    concatMap failingUses (Map.toList (subTxsByNativeScriptsNeeded subTxs))
  where
    failingUses (scriptHash, (script, uses)) =
      let holding = Set.fromList (evaluator script uses)
          failingTxIds = filter (`Set.notMember` holding) (map fst uses)
       in map (\txId -> (txId, Set.singleton scriptHash)) failingTxIds

-- | Given a list of subtransactions and the hashes of the scripts they need,
-- index them by script hash so that for each script we know which subtransactions
-- use them.
subTxsByNativeScriptsNeeded ::
  forall era.
  (EraTx era, DijkstraEraTxBody era, NativeScript era ~ DijkstraNativeScript era) =>
  [(Tx SubTx era, ScriptsProvided era, Set ScriptHash)] ->
  Map ScriptHash (DijkstraNativeScript era, [(TxId, NativeScriptContext)])
subTxsByNativeScriptsNeeded = foldr addSubTx Map.empty
  where
    addSubTx ::
      (Tx SubTx era, ScriptsProvided era, Set ScriptHash) ->
      Map ScriptHash (DijkstraNativeScript era, [(TxId, NativeScriptContext)]) ->
      Map ScriptHash (DijkstraNativeScript era, [(TxId, NativeScriptContext)])
    addSubTx (tx, ScriptsProvided scriptsProvided, scriptsHashesNeeded) uses =
      Map.foldrWithKey addUse uses neededNativeScripts
      where
        neededNativeScripts =
          Map.mapMaybe getNativeScript (Map.restrictKeys scriptsProvided scriptsHashesNeeded)
        addUse scriptHash nativeScript =
          Map.insertWith (\_ (script, later) -> (script, use : later)) scriptHash (nativeScript, [use])
        use = (txIdTx tx, txNativeScriptContext tx)

--------------------------------------------------------------------------------
-- Evaluators
--------------------------------------------------------------------------------

-- | An evaluator runs the native script on all the contexts of the given subtxs,
-- and returns the ids of the subtxs that succeeded; that is, if the script does
-- not succeed on a subtx, its id is omitted from the list.
type NativeScriptEvaluator era =
  DijkstraNativeScript era -> [(TxId, NativeScriptContext)] -> [TxId]

-- | The naive evaluator
evalNativeScriptReference ::
  (DijkstraEraScript era, NativeScript era ~ DijkstraNativeScript era) =>
  NativeScriptEvaluator era
evalNativeScriptReference script uses = map fst (filter (eval . snd) uses)
  where
    eval (NativeScriptContext keyHashes interval guards) =
      evalDijkstraNativeScript keyHashes interval guards script

evalNativeScriptBatched :: NativeScriptEvaluator era
evalNativeScriptBatched script uses = concatMap evalChunk (toChunks uses)
  where
    compiled = compileScript script
    -- The ids in this list are only subtxs for which the script returns true
    evalChunk :: Chunk -> [TxId]
    evalChunk chunk = map txIdOf (filter inResult (fromChunk chunk))
      where
        result = compiled chunk
        inResult (ix, _) = result `maskHas` ix
        txIdOf (_, (txId, _)) = txId

--------------------------------------------------------------------------------
-- Implementation
--------------------------------------------------------------------------------

-- | A native script with each leaf replaced by its index in the script's 'LeafTable'.
data FlatNativeScript
  = FlatLeaf !LeafIx
  | FlatAllOf ![FlatNativeScript]
  | FlatAnyOf ![FlatNativeScript]
  | -- | threshold @m@, the children, and the number of children
    FlatMOf !Int ![FlatNativeScript] !Int

compileScript :: DijkstraNativeScript era -> Chunk -> Word64
compileScript script = \chunk -> walk tree (masksOf chunk)
  where
    -- Bind outside the lambda, so they are built once and not for every chunk
    (tree, table) = compileTree script
    masksOf = leafMasks table

-- | This function keeps the shape of the tree, but we move each leaf into a deduplicated
-- table and keep pointers here instead.
--
-- Example script:
--
--   AllOf
--     [ Sig A
--     , AnyOf [ TimeExpire 100, Sig B, Sig A ]
--     , MOf 1 [ TimeStart 50 ]
--     ]
--
-- We walk the AST and lookup each leaf in the table - if not present we assign
-- it the next index, and otherwise we reuse the one it already has:
--
--   Sig A            new               -> LeafKey A -> 0
--   TimeExpire 100   new               -> LeafExpire 100 -> 1
--   Sig B            new               -> LeafKey B -> 2
--   Sig A            already there: 0
--   TimeStart 50     new               -> LeafStart 50 -> 3
--
-- On the way, it builds the same tree, with each leaf swapped for its index in the table:
--
--   FlatAllOf
--     [ FlatLeaf 0                    -- Sig A
--     , FlatAnyOf
--         [ FlatLeaf 1                -- TimeExpire 100
--         , FlatLeaf 2                -- Sig B
--         , FlatLeaf 0 ]              -- Sig A again
--     , FlatMOf 1                     -- m = 1
--         [ FlatLeaf 3 ]              -- TimeStart 50
--         1                           -- 1 child
--     ]
--
-- All the leaves share one sequence of indices, whatever their kind, and the indices follow
-- the order the leaves are first seen in, not their sorted order. Say a script mentions,
-- left to right:
--
--   Sig C, TimeExpire 200, Sig A, TimeExpire 50, Sig C
--
-- Then their indices are:
--
--   LeafKey C = 0, LeafExpire 200 = 1, LeafKey A = 2, LeafExpire 50 = 3
--
-- For each chunk, leafMasks then builds one vector, using those indices:
--
--   lmLeaves = [mask of Sig C, mask of TimeExpire 200, mask of Sig A, mask of TimeExpire 50]
compileTree :: DijkstraNativeScript era -> (FlatNativeScript, LeafTable)
compileTree script = go script emptyLeafTable
  where
    go node !table = case getMemoRawType node of
      DijkstraRequireSignature key -> leaf (LeafKey key) table
      DijkstraRequireGuard cred -> leaf (LeafGuard cred) table
      DijkstraTimeStart slot -> leaf (LeafStart slot) table
      DijkstraTimeExpire slot -> leaf (LeafExpire slot) table
      DijkstraRequireAllOf xs -> combinator FlatAllOf (goChildren xs table)
      DijkstraRequireAnyOf xs -> combinator FlatAnyOf (goChildren xs table)
      DijkstraRequireMOf m xs ->
        combinator (\children -> FlatMOf m children (length xs)) (goChildren xs table)

    leaf value table = case lookupOrInsertLeaf value table of
      (!ix, table') -> (FlatLeaf ix, table')

    combinator mkNode (!children, table') = (mkNode children, table')

    goChildren xs table =
      let (built, table') = foldl' goChild ([], table) xs
       in (reverse built, table')

    goChild (built, table) x = case go x table of
      (!child, table') -> (child : built, table')

data LeafMasks = LeafMasks
  { lmContextPresent :: !Word64
  -- ^ Bits are set here if we have a context for that index
  , lmLeaves :: !Masks
  -- ^ The mask of each leaf of the script, by its index
  }

-- | This function transforms the contexts in a chunk (i.e. each subtx) into bitmasks
-- by matching them against the directory of leaf conditions in the @table@.
-- I.e. a leaf mask is the answer for each leaf to every context in the chunk at once,
-- packed in a Word64.
--
-- Small example:
--
--   AllOf
--     [ Sig A
--     , AnyOf [ TimeExpire 100, Sig B, Sig A ]
--     ]
--
-- If we have tx1 that has Sig B, and tx2 that has both Sig B and Sig A, and expires at 50,
-- then the leaf masks for the leaves of the script above would be:
--
--                     tx1  tx2
--   Sig A              0    1
--   TimeExpire 100     0    1
--   Sig B              1    1
--
-- and these would be put in the 'lmLeaves' vector: [01, 01, 11]
leafMasks :: LeafTable -> Chunk -> LeafMasks
leafMasks table = chunkMasks
  where
    -- @TimeExpire t@ holds in the contexts whose validity interval ends at @t@ or earlier.
    expireSlots = [(slot, ix) | (LeafExpire slot, ix) <- leafTableToAscList table]

    -- @TimeStart t@ holds in the contexts whose validity interval starts at @t@ or later.
    -- Note that we use Down here so we can reuse 'thresholdLeaves' for this reverse
    -- condition as well.
    startSlots = reverse [(Down slot, ix) | (LeafStart slot, ix) <- leafTableToAscList table]

    chunkMasks chunk =
      LeafMasks
        { lmContextPresent = maskFromContexts (map fst (fromChunk chunk))
        , lmLeaves =
            collectLeafMasks table $
              matchingLeaves LeafKey table (contextEntries nscKeyHashes)
                ++ matchingLeaves LeafGuard table (contextEntries nscGuards)
                ++ thresholdLeaves expireSlots (contextEntries (invalidHereafter . nscInterval))
                ++ thresholdLeaves
                  startSlots
                  (contextEntries (fmap Down . invalidBefore . nscInterval))
        }
      where
        contextEntries :: Foldable t => (NativeScriptContext -> t b) -> [(ContextIx, b)]
        contextEntries field =
          concatMap
            (\(ix, (_, context)) -> map (\value -> (ix, value)) (toList (field context)))
            (fromChunk chunk)

-- | Given some @thresholds@ in ascending order, it checks which of the contexts
-- have a value which is at most the leaves thresholds, and return the masks for
-- these leaves.
thresholdLeaves :: Ord a => [(a, LeafIx)] -> [(ContextIx, a)] -> [(LeafIx, Word64)]
thresholdLeaves thresholds values = go thresholds (sortOn snd values) 0
  where
    go [] _ _ = []
    go ((threshold, ix) : more) pending !mask =
      let (passing, pending') = span ((<= threshold) . snd) pending
          mask' = mask .|. maskFromContexts (map fst passing)
       in (ix, mask') : go more pending' mask'
{-# INLINE thresholdLeaves #-}

walk :: FlatNativeScript -> LeafMasks -> Word64
walk tree masks = node tree
  where
    contextPresent = lmContextPresent masks

    node t = case t of
      FlatLeaf i -> leafMask (lmLeaves masks) i
      FlatAllOf xs -> allOf contextPresent xs
      FlatAnyOf xs -> anyOf 0 xs
      FlatMOf m xs count -> mOf m count xs

    allOf !acc xs = case xs of
      x : rest | acc /= 0 -> allOf (acc .&. node x) rest
      _ -> acc

    anyOf !acc xs = case xs of
      x : rest | acc /= contextPresent -> anyOf (acc .|. node x) rest
      _ -> acc

    mOf m count xs
      | m <= 0 = contextPresent
      | m > count = 0
      | m == 1 = anyOf 0 xs
      | m == count = allOf contextPresent xs
      | otherwise = countAtLeast m count (map node xs)

    -- The contexts in which at least @m@ of the @count@ children hold, given the children's
    -- masks. The masks are added to a bit-sliced counter, where plane @p@ holds bit @p@ of each
    -- context's count. The rest of the children are not looked at once they cannot change the
    -- result in any context.
    countAtLeast :: Int -> Int -> [Word64] -> Word64
    countAtLeast m count childMasks = runST $ do
      let planeCount = finiteBitSize count - countLeadingZeros count
      planes <- MVU.replicate planeCount (0 :: Word64)
      let
        -- Add one bit to each context's count, carrying from plane @p@ up.
        add !p !carry
          | carry == 0 || p >= planeCount = pure ()
          | otherwise = do
              plane <- MVU.read planes p
              MVU.write planes p (plane `xor` carry)
              add (p + 1) (plane .&. carry)

        -- The contexts whose count is at least @c@. Every count is between 0 and @count@, and
        -- otherwise they are compared with @c@ from the top plane down.
        reaching c
          | c <= 0 = pure contextPresent
          | c > count = pure 0
          | otherwise = compareFrom (planeCount - 1) contextPresent 0
          where
            compareFrom !p !equal !greater
              | p < 0 = pure (greater .|. equal)
              | otherwise = do
                  plane <- MVU.read planes p
                  if testBit c p
                    then compareFrom (p - 1) (equal .&. plane) greater
                    else compareFrom (p - 1) (equal .&. complement plane) (greater .|. (equal .&. plane))

        step !_ [] = reaching m
        step !added (mask : rest) = do
          add 0 mask
          let remaining = count - added - 1
          reached <- reaching m
          -- the contexts that could still reach m with the remaining children
          possible <- if m <= remaining then pure contextPresent else reaching (m - remaining)
          if reached == possible then pure reached else step (added + 1) rest

      step (0 :: Int) childMasks

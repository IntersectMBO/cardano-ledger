{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Test.Cardano.Data.MapExtrasSpec (mapExtrasSpec) where

import Control.Exception (evaluate)
import Control.Monad
import Control.Monad.ST (ST, runST)
import Data.Functor.Identity (Identity (..))
import Data.List (find)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.MapExtras
import Data.STRef (newSTRef, readSTRef, writeSTRef)
import Data.Word (Word8)
import Test.Cardano.Data
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

mapExtrasSpec :: Spec
mapExtrasSpec =
  describe "MapExtras" $ do
    prop "extract k m === (lookup k m, delete k m)" $ \(m :: Map Int Float) k -> do
      let (v, ma) = extract k m
      expectValidMap ma
      ma `shouldBe` Map.delete k m
      v `shouldBe` Map.lookup k m
    prop "extractKeys m s === (withoutKeys m s, restrictKeys m s)" $ \(m :: Map Int Float) s -> do
      let (wk, rk) = extractKeys m s
      expectValidMap wk
      expectValidMap rk
      wk `shouldBe` Map.withoutKeys m s
      rk `shouldBe` Map.restrictKeys m s
    prop "noKeys == withoutKeys" $ \(m1 :: Map Int Float) (m2 :: Map Int Char) -> do
      let nk = noKeys m1 m2
      expectValidMap nk
      nk `shouldBe` Map.withoutKeys m1 (Map.keysSet m2)
    prop "intersectDomP" $ \fun (m1 :: Map Int Char) (m2 :: Map Int Word) -> do
      let f = applyFun2 fun :: Int -> Word -> Bool
          ma = intersectDomP f m1 m2
      expectValidMap ma
      ma `shouldBe` Map.filterWithKey f (Map.intersection m2 m1)
    prop "intersectDomPLeft" $ \fun (m1 :: Map Int Char) (m2 :: Map Int Word) -> do
      let f = applyFun2 fun :: Int -> Word -> Bool
          ma = intersectDomPLeft f m1 m2
      expectValidMap ma
      ma `shouldBe` Map.mapMaybeWithKey (\k v -> v <$ (guard . f k =<< Map.lookup k m2)) m1
    prop "boundedEnumMap" $ do
      let convert = fromIntegral :: Word8 -> Int
          m = boundedEnumMap convert :: Map Int Word8
      expectValidMap m
      forM_ [minBound .. maxBound] $ \t -> do
        Map.lookup (convert t) m `shouldBe` Just t
    replicateDistinctSpec
    traverseWithKeySpec

replicateDistinctSpec :: Spec
replicateDistinctSpec = do
  describe "replicateDistinctAscM" $ do
    prop "agrees with fromDistinctAscList and runs the action exactly n times" $
      \(m :: Map Int Char) (extra :: [Char]) -> do
        -- Extra elements, with keys above all of m's, must be left untouched
        let extras = zip [maybe 0 ((+ 1) . fst) (Map.lookupMax m) ..] extra
            (built, rest) =
              runPopping replicateDistinctAscM (Map.size m) (Map.toAscList m ++ extras)
        expectValidMap built
        built `shouldBe` m
        rest `shouldBe` extras
    prop "builds valid maps of any size" $
      forAll (choose (0, 5000)) $ \n -> do
        let xs = [(k, k) | k <- [1 .. n :: Int]]
            built = fst (runPopping replicateDistinctAscM n xs)
        expectValidMap built
        built `shouldBe` Map.fromDistinctAscList xs
    it "builds valid maps of every size up to 1100" $
      forM_ [0 .. 1100] $ \n -> do
        let xs = [(k, k) | k <- [1 .. n :: Int]]
        expectValidMap $ fst (runPopping replicateDistinctAscM n xs)
    prop "does not run the action for a non-positive count" $
      forAll (choose (-100, 0)) $ \n ->
        runIdentity (replicateDistinctAscM n (error "action must not run"))
          `shouldBe` (Map.empty :: Map Int Int)
    it "forces values, like Data.Map.Strict" $
      evaluate (runIdentity (replicateDistinctAscM 1 (pure (1 :: Int, error "Thunk" :: Int))))
        `shouldThrow` anyErrorCall

  describe "replicateDistinctDescM" $ do
    prop "agrees with fromDistinctDescList and runs the action exactly n times" $
      \(m :: Map Int Char) (extra :: [Char]) -> do
        -- Extra elements, with keys below all of m's, must be left untouched
        let below = maybe 0 (subtract 1 . fst) (Map.lookupMin m)
            extras = zip [below, below - 1 ..] extra
            (built, rest) =
              runPopping replicateDistinctDescM (Map.size m) (Map.toDescList m ++ extras)
        expectValidMap built
        built `shouldBe` m
        rest `shouldBe` extras
    prop "builds valid maps of any size" $
      forAll (choose (0, 5000)) $ \n -> do
        let xs = [(k, k) | k <- [n, n - 1 .. 1 :: Int]]
            built = fst (runPopping replicateDistinctDescM n xs)
        expectValidMap built
        built `shouldBe` Map.fromDistinctDescList xs
    it "builds valid maps of every size up to 1100" $
      forM_ [0 .. 1100] $ \n -> do
        let xs = [(k, k) | k <- [n, n - 1 .. 1 :: Int]]
        expectValidMap $ fst (runPopping replicateDistinctDescM n xs)
    prop "does not run the action for a non-positive count" $
      forAll (choose (-100, 0)) $ \n ->
        runIdentity (replicateDistinctDescM n (error "action must not run"))
          `shouldBe` (Map.empty :: Map Int Int)
    it "forces values, like Data.Map.Strict" $
      evaluate (runIdentity (replicateDistinctDescM 1 (pure (1 :: Int, error "Thunk" :: Int))))
        `shouldThrow` anyErrorCall

traverseWithKeySpec :: Spec
traverseWithKeySpec = do
  describe "traverseAscWithKey_" $ do
    prop "visits every entry once, in ascending order" $ \(m :: Map Int Char) ->
      fst (traverseAscWithKey_ (\k v -> ([(k, v)], ())) m) `shouldBe` Map.toAscList m
    prop "stops at the first failing entry" $ \fun (m :: Map Int Char) -> do
      let f = applyFun2 fun :: Int -> Char -> Bool
      traverseAscWithKey_ (\k v -> when (f k v) (Left k)) m
        `shouldBe` maybe (Right ()) (Left . fst) (find (uncurry f) (Map.toAscList m))
    prop "replicateDistinctAscM reads back what it wrote" $ \(m :: Map Int Char) -> do
      let written = fst (traverseAscWithKey_ (\k v -> ([(k, v)], ())) m)
          (built, rest) = runPopping replicateDistinctAscM (Map.size m) written
      expectValidMap built
      built `shouldBe` m
      rest `shouldBe` []

  describe "traverseDescWithKey_" $ do
    prop "visits every entry once, in descending order" $ \(m :: Map Int Char) ->
      fst (traverseDescWithKey_ (\k v -> ([(k, v)], ())) m) `shouldBe` Map.toDescList m
    prop "stops at the first failing entry" $ \fun (m :: Map Int Char) -> do
      let f = applyFun2 fun :: Int -> Char -> Bool
      traverseDescWithKey_ (\k v -> when (f k v) (Left k)) m
        `shouldBe` maybe (Right ()) (Left . fst) (find (uncurry f) (Map.toDescList m))
    prop "replicateDistinctDescM reads back what it wrote" $ \(m :: Map Int Char) -> do
      let written = fst (traverseDescWithKey_ (\k v -> ([(k, v)], ())) m)
          (built, rest) = runPopping replicateDistinctDescM (Map.size m) written
      expectValidMap built
      built `shouldBe` m
      rest `shouldBe` []

-- | Run a replicate function with an action that pops the next element off the supplied
-- list. Returns the map and the elements that the action did not consume.
runPopping ::
  (forall s. Int -> ST s (k, v) -> ST s (Map k v)) ->
  Int ->
  [(k, v)] ->
  (Map k v, [(k, v)])
runPopping replicateDistinct n xs = runST $ do
  ref <- newSTRef xs
  built <-
    replicateDistinct n $
      readSTRef ref >>= \case
        [] -> error "the action ran more times than requested"
        y : ys -> y <$ writeSTRef ref ys
  rest <- readSTRef ref
  pure (built, rest)

{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Mary.Arbitrary (
  genMultiAssetCompletelyEmpty,
  genMultiAssetNestedEmpty,
  genMaryValue,
  genMultiAsset,
  genMultiAssetToFail,
  genMultiAssetZero,
  genPositiveInt,
  genNegativeInt,
  genNonNegativeInt,
  mkAssetNamePartial,
  genMaryValueExact,
  genMaryValueNoLimits,
) where

import Cardano.Base.Bytes (byteArrayFromShortByteString)
import Cardano.Crypto.Hash.Class (castHash, hashWith)
import qualified Cardano.Crypto.Hash.Class as Hash
import Cardano.Ledger.Coin
import Cardano.Ledger.Compactible
import Cardano.Ledger.Core
import Cardano.Ledger.Mary (ApplyTxError (..), MaryEra, Tx (..), TxBody (MaryTxBody))
import Cardano.Ledger.Mary.Transition
import Cardano.Ledger.Mary.Value (
  AssetName,
  MaryValue (..),
  MultiAsset (..),
  PolicyID (..),
  isMultiAssetSmallEnough,
  mkAssetName,
 )
import qualified Cardano.Ledger.Mary.Value as ConcreteValue
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx))
import Control.Monad.Trans.Fail.String (errorFail)
import Data.Array.Byte (ByteArray)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust, fromMaybe)
import Data.Proxy
import Data.String (IsString (..))
import Data.Word
import Test.Cardano.Base.Bytes (genByteArray, genByteString)
import Test.Cardano.Data (genNonEmptyMap)
import Test.Cardano.Ledger.Allegra.Arbitrary ()
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Imp.Common (HasStatefulGen, uniformM, uniformRM, uniformShortByteStringM)

mkAssetNamePartial :: HasCallStack => ByteArray -> AssetName
mkAssetNamePartial = errorFail . mkAssetName

-- | Uses the bytes of the string, just like `IsString` instance for `ShortByteString` does, i.e. each
-- character is truncated to a single byte.
instance IsString AssetName where
  fromString = mkAssetNamePartial . byteArrayFromShortByteString . fromString

instance Arbitrary AssetName where
  arbitrary =
    frequency
      [ (3, elements digitByteStrings)
      , (7, mkAssetNamePartial <$> (genByteArray =<< choose (0, 32)))
      ]

instance Arbitrary (TxBody TopTx MaryEra) where
  arbitrary =
    MaryTxBody
      <$> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary

-- | Variant on @multiAssetFromList@ that makes sure that generated values stay
-- bounded within the range of a given integral type.
multiAssetFromListBounded ::
  forall i.
  (Bounded i, Integral i) =>
  [(PolicyID, AssetName, i)] ->
  MultiAsset
multiAssetFromListBounded =
  foldr
    (\(p, n, fromIntegral -> i) ans -> ConcreteValue.insertMultiAsset comb p n i ans)
    mempty
  where
    comb :: Integer -> Integer -> Integer
    comb a b =
      max
        (fromIntegral $ minBound @i)
        (min (fromIntegral $ maxBound @i) (a + b))

instance Arbitrary PolicyID where
  arbitrary =
    PolicyID . ScriptHash
      <$> oneof
        [ arbitrary
        , elements hashOfDigitByteStrings
        ]

genMultiAssetTriple :: Gen Int64 -> Gen (PolicyID, AssetName, Int64)
genMultiAssetTriple genAmount = (,,) <$> arbitrary <*> arbitrary <*> genAmount

-- When we generate a number of MultiAssets all at once, that number happens to have
-- an implicit upper limit due to the Cardano.Ledger.Mary.Value.{to,from}-based
-- compacting operation. This operation is also performed when we serialise to and from CBOR.
--
-- Refering to the haddock for 'Cardano.Ledger.Mary.Value.to' we surmise that
--   1. The offsets for AssetName and PolicyID are stored as Word16 (maxBound = 65535).
--   2. All offsets (including those for AssetName and PolicyID) are relative to the whole
--      of the representation (binary blob) rather than the start of their respective regions.
--   3. If the offsets exceed their maxBounds, they will overflow.
--   4. So, we need to ensure that at least the last of the offsets (AssetName offsets) do
--      not exceed 65535.
--   5. With `n` as the total number of assets, `p` the number of policy ids, the inequality to be satisfied is thus:
--           8n -- Word64 asset quantities
--        +  2n -- Word16 policy id offsets
--        +  2n -- Word16 asset name offsets
--        + 28p -- 28-byte policy ids
--        + 32n -- 32-byte asset names (a maximum of 32 bytes)
--        should be <= 65535, assuming the numer of policies to be maximal (i.e. equal to number of assets)
--        65535 / 72 ~ 910.2 is the maximum number of triples to be safely generated.
--        Or, in other words, 44n + 28p <= 65535
--
-- NOTE: There are some conditions due to which exceeding this number may not
-- result in a guaranteed failure to compact without overflow, because, during compacting
--   1. The asset names and policy ids are deduplicated
--   2. Not all generated asset names are 32-bytes long
-- But, exceeding this number does make the probability of causing overflow > 0.
genMultiAsset :: Gen Integer -> Gen MultiAsset
genMultiAsset genAmount = do
  ma <-
    oneof
      [ MultiAsset <$> genNonEmptyMap arbitrary (genNonEmptyMap arbitrary genAmount)
      , multiAssetFromListBounded <$> listOf1 (genMultiAssetTriple $ fromIntegral <$> genAmount)
      ]
  if isMultiAssetSmallEnough ma
    then pure ma
    else scale (`div` 2) $ genMultiAsset genAmount

-- | For tests, because `insertMultiAsset` called through `genMultiAsset` filters out zero values
genMultiAssetZero :: Gen MultiAsset
genMultiAssetZero = MultiAsset <$> genNonEmptyMap arbitrary (genNonEmptyMap arbitrary (pure 0))

-- For negative tests, we need a definite generator that will produce just large-enough MultiAssets
-- that will fail decoding, but not large-enough to consume too much resource.
-- The first Bool argument indicates whether the generation is for use in a MaryValue (MaryValue MultiAssets have Positive values)
genMultiAssetToFail :: Bool -> Gen MultiAsset
genMultiAssetToFail isForMaryValue = do
  let genAssetNameToFail = mkAssetNamePartial <$> genByteArray 32
      genPolicyIDToFail = PolicyID . ScriptHash . castHash . hashWith id <$> genByteString 28
  (numP, numA) <- do
    -- When numAssetNames > 1489 it is enough to have at least 1 policy id
    numAssetNames <- chooseInt (1, 1500)
    -- Make at least 1 policy id
    let minNumPolicyIds = max 0 ((65535 - 44 * numAssetNames) `div` 28)
    numPolicyIds <- (minNumPolicyIds +) . getPositive <$> arbitrary
    -- Ensure we have at least as many asset names as there are policy ids
    pure (numPolicyIds, max numPolicyIds numAssetNames)

  -- Here we generate separately a list of asset names and a list of policy ids and
  -- randomly shuffle them into a MultiAsset, ensuring that each policy has at least one asset.
  ps <- vectorOf numP genPolicyIDToFail
  as <-
    vectorOf numA $
      (,)
        <$> genAssetNameToFail
        <*> if isForMaryValue then getPositive @Int <$> arbitrary else getNonZero @Int <$> arbitrary
  let initialTriples = zipWith (\p (a, v) -> (p, a, v)) ps as -- All policies should have at least one asset
      remainingAs = drop numP as
  remainingTriples <-
    traverse
      ( \(a, v) -> do
          policy <- elements ps -- For every remaining asset, randomly assign a policy
          pure (policy, a, v)
      )
      remainingAs
  let MultiAsset ma = multiAssetFromListBounded $ initialTriples <> remainingTriples
  -- Ensure that the large numbers aren't reduced due to duplicates.
  -- This is impossible in practice, since PRNG produces uniform values.
  if length ma == numP && sum (length <$> ma) == numA
    then pure $ MultiAsset ma
    else genMultiAssetToFail isForMaryValue

instance Arbitrary MultiAsset where
  arbitrary =
    genMultiAsset $
      toInteger
        <$> oneof
          [ choose (1 :: Int, maxBound)
          , choose (minBound :: Int, -1)
          ]

-- | Generate completely empty MultiAsset (empty top-level map)
-- This should succeed in Conway but fail in Dijkstra
genMultiAssetCompletelyEmpty :: Gen MultiAsset
genMultiAssetCompletelyEmpty = pure $ MultiAsset Map.empty

-- | Generate MultiAsset with non-empty top-level map but empty nested asset maps
-- This should fail in both Conway and Dijkstra
genMultiAssetNestedEmpty :: Gen MultiAsset
genMultiAssetNestedEmpty =
  MultiAsset <$> genNonEmptyMap arbitrary (pure Map.empty)

-- | Better generator for a Non-Negative Int that explores more values
genNonNegativeInt :: Gen Int
genNonNegativeInt =
  oneof
    [ choose (0, maxBound)
    , getNonNegative <$> arbitrary
    ]

-- | Better generator for a positive Int that explores more values
genPositiveInt :: Gen Int
genPositiveInt =
  oneof
    [ choose (1, maxBound)
    , getPositive <$> arbitrary
    ]

-- | Better generator for a Negative Int that explores more values
genNegativeInt :: Gen Int
genNegativeInt =
  oneof
    [ choose (minBound, -1)
    , negate . getPositive <$> arbitrary
    ]

genMaryValue :: Gen MultiAsset -> Gen MaryValue
genMaryValue genMA = do
  i <- toInteger <$> genNonNegativeInt
  ma <- genMA
  pure $ MaryValue (Coin i) ma

instance Arbitrary MaryValue where
  arbitrary =
    genMaryValue $ genMultiAsset $ toInteger <$> genPositiveInt

instance Arbitrary (CompactForm MaryValue) where
  arbitrary = toCompactMaryValue <$> arbitrary
    where
      toCompactMaryValue v =
        fromMaybe (error $ "Could not compact the value: " ++ show v) $ toCompact v

digitByteStrings :: IsString s => [s]
digitByteStrings = [fromString [x] | x <- ['0' .. '9']]

hashOfDigitByteStrings :: HashAlgorithm h => [Hash h a]
hashOfDigitByteStrings = castHash . hashWith id <$> digitByteStrings

deriving newtype instance Arbitrary (TransitionConfig MaryEra)

instance Arbitrary (MempoolTx MaryEra) where
  arbitrary = UnsafeMkMempoolTx <$> arbitrary

deriving newtype instance Arbitrary (Tx TopTx MaryEra)

deriving newtype instance Arbitrary (ApplyTxError MaryEra)

-- | Generate supplied number of policy ids, which will be generated at random. Each policy will
-- have the exact same assets.
genMultiAssetExact ::
  HasStatefulGen a m =>
  Int -> Int -> Int -> Bool -> m MultiAsset
genMultiAssetExact numPolicies numAssets assetNameSize areAssetNamesUnique = do
  let
    genAssetNameExact = do
      assetName <- uniformShortByteStringM assetNameSize
      q <- uniformM
      pure (mkAssetNamePartial (byteArrayFromShortByteString assetName), toInteger @Word64 q)
  theOneAssetName <- replicateM numAssets genAssetNameExact
  xs <- replicateM (fromIntegral numPolicies) $ do
    hashBytes <- uniformShortByteStringM (fromIntegral (Hash.hashSize (Proxy @ADDRHASH)))
    let h = fromJust $ Hash.hashFromBytesShort hashBytes
    assets <-
      if areAssetNamesUnique then replicateM numAssets genAssetNameExact else pure theOneAssetName
    pure (PolicyID (ScriptHash h), Map.fromList assets)
  pure $ MultiAsset $ Map.fromList xs

genMaryValueExact ::
  HasStatefulGen g m =>
  Int -> Int -> Int -> Bool -> m MaryValue
genMaryValueExact numPolicies perPolicy assetNameSize areAssetNamesUnique = do
  ma <- genMultiAssetExact numPolicies perPolicy assetNameSize areAssetNamesUnique
  ada <- uniformRM (0, 45_000_000_000)
  pure $ MaryValue (Coin ada) ma

genMaryValueNoLimits :: HasStatefulGen g m => m MaryValue
genMaryValueNoLimits = do
  numPolicies <- uniformRM (0, 257)
  numAssetsPerPolicy <- uniformRM (1, 257)
  assetNameSize <- uniformRM (0, 32)
  areAssetNamesUnique <- uniformM
  genMaryValueExact numPolicies numAssetsPerPolicy assetNameSize areAssetNamesUnique

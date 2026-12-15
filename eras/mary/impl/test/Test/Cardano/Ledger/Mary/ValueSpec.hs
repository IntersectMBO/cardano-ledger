{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Mary.ValueSpec (spec) where

import Cardano.Ledger.BaseTypes (natVersion)
import Cardano.Ledger.Binary (DecoderError, decodeFull, serialize)
import Cardano.Ledger.Coin (Coin (Coin))
import Cardano.Ledger.Compactible (fromCompact, toCompact)
import Cardano.Ledger.Core (eraProtVerLow)
import Cardano.Ledger.Mary (MaryEra)
import Cardano.Ledger.Mary.Value
import qualified Data.ByteString.Lazy as BSL
import Data.CanonicalMaps (canonicalInsert)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust)
import Data.MemPack (pack, unpackError)
import Data.Word
import qualified Test.Cardano.Base.QuickCheck as BaseQC
import Test.Cardano.Data
import Test.Cardano.Ledger.Binary.RoundTrip (
  roundTripCborExpectation,
  roundTripCborFailureExpectation,
  roundTripCborRangeExpectation,
  roundTripCborRangeFailureExpectation,
 )
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Mary.Arbitrary (
  genMaryValue,
  genMaryValueNoLimits,
  genMultiAsset,
  genMultiAssetCompletelyEmpty,
  genMultiAssetNestedEmpty,
  genMultiAssetToFail,
  genMultiAssetZero,
  genNegativeInt,
 )

spec :: Spec
spec = do
  describe "MultiAsset" $ do
    prop "Canonical construction agrees" $
      BaseQC.withNumTests 10000 propCanonicalConstructionAgrees
  describe "CBOR roundtrip" $ do
    describe "Coin" $ do
      prop "Non-negative Coin succeeds for all eras" $
        \(NonNegative i) -> roundTripCborExpectation (Coin i)
      prop "Negative Coin fails to deserialise for all eras" $
        \(Negative i) -> roundTripCborRangeFailureExpectation (natVersion @0) maxBound (Coin i)
    describe "MultiAsset" $ do
      prop "Non-zero-valued MultiAsset succeeds for all eras" $
        roundTripCborExpectation @MultiAsset
      prop "Zero-valued MultiAsset fails for Conway" $
        forAll genMultiAssetZero $
          roundTripCborRangeFailureExpectation (natVersion @9) maxBound
      prop "MultiAsset with empty nested asset maps fails for Conway and Dijkstra" $
        forAll genMultiAssetNestedEmpty $
          roundTripCborRangeFailureExpectation (natVersion @9) maxBound
      prop "Completely empty MultiAsset succeeds for Conway (but fails for Dijkstra)" $
        forAll genMultiAssetCompletelyEmpty $
          roundTripCborRangeExpectation (natVersion @4) (natVersion @11)
      prop "Completely empty MultiAsset fails for Dijkstra" $
        forAll genMultiAssetCompletelyEmpty $
          roundTripCborRangeFailureExpectation (natVersion @12) maxBound
    describe "MaryValue" $ do
      describe "Positive MaryValue succeeds for all eras" $ do
        prop "Pre-Dijkstra" $ \(mv :: MaryValue) ->
          roundTripCborRangeExpectation (eraProtVerLow @MaryEra) (natVersion @11) mv
        prop "Dijkstra onward" $
          forAll genMaryValueNoLimits $
            roundTripCborRangeExpectation (natVersion @12) maxBound
      prop "Negative MaryValue fails for all eras" $
        forAll
          (genMaryValue (genMultiAsset (toInteger <$> genNegativeInt)))
          roundTripCborFailureExpectation
      prop "Zero MaryValue fails Conway onwards" $
        forAll (genMaryValue genMultiAssetZero) $
          roundTripCborRangeFailureExpectation (natVersion @9) maxBound
      prop "MaryValue with empty nested asset maps fails Conway onwards" $
        forAll (genMaryValue genMultiAssetNestedEmpty) $
          roundTripCborRangeFailureExpectation (natVersion @9) maxBound
      prop "MaryValue with completely empty MultiAsset succeeds for Conway" $
        forAll (genMaryValue genMultiAssetCompletelyEmpty) $
          roundTripCborRangeExpectation (natVersion @4) (natVersion @11)
      prop "MaryValue with completely empty MultiAsset fails for Dijkstra" $ \(Positive c) ->
        forM_ [natVersion @12 .. maxBound] $ \version -> do
          let serialized :: BSL.ByteString
              serialized = serialize @(Int, Map.Map () ()) version (c, Map.empty)
          case decodeFull version serialized :: Either DecoderError MaryValue of
            Left _ -> pure ()
            Right (m :: MaryValue) ->
              expectationFailure $
                mconcat
                  [ "Should not have deserialized: <version: "
                  , show version
                  , "> "
                  , show m
                  ]
      -- Test pre-Conway behavior (should allow everything)
      prop "All MultiAsset types succeed for pre-Conway eras" $
        forAll (oneof [genMultiAssetCompletelyEmpty, genMultiAssetZero, genMultiAssetNestedEmpty]) $ \ma -> do
          forM_ [natVersion @4 .. natVersion @8] $ \version -> do
            let serialized :: BSL.ByteString
                serialized = serialize @MultiAsset version ma
            case decodeFull version serialized :: Either DecoderError MultiAsset of
              Right _ -> pure ()
              Left _ ->
                expectationFailure $
                  mconcat
                    [ "Should have deserialized successfully: <version: "
                    , show version
                    , "> "
                    , show ma
                    ]
      it "Too many assets should fail" $
        property $
          forAll
            (genMaryValue (genMultiAssetToFail True))
            ( roundTripCborRangeFailureExpectation @MaryValue
                (eraProtVerLow @MaryEra)
                (natVersion @11)
            )
  describe "MaryValue compacting" $ do
    let
      roundTripMaryValue :: HasCallStack => MaryValue -> Expectation
      roundTripMaryValue ma = do
        -- Round trip compaction
        let ma'@(MaryValue _ (MultiAsset m')) = fromCompact (fromJust (toCompact ma))
        ma' `shouldBe` ma
        expectValidMap m'
        -- Round trip MemPack for MaryValue
        let ma''@(MaryValue _ (MultiAsset m'')) = unpackError (pack ma)
        ma'' `shouldBe` ma
        expectValidMap m''
        -- Compatibility with MemPack for CompactValue
        let ma'''@(MaryValue _ (MultiAsset m''')) = unpackError (pack (fromJust (toCompact ma)))
        ma''' `shouldBe` ma
        expectValidMap m'''
        fromCompact (unpackError (pack ma)) `shouldBe` ma

    prop "Arbitrary" $ roundTripMaryValue
    prop "Generator with no limits and duplicate AssetNames" $
      forAll genMaryValueNoLimits roundTripMaryValue
    prop "MaryValue forward compatible with Coin" $ \(cc :: CompactForm Coin) -> do
      let packedCoin = pack cc
          MaryValue c (MultiAsset ma) = unpackError packedCoin :: MaryValue
      c `shouldBe` fromCompact cc
      ma `shouldSatisfy` Map.null
      case unpackError packedCoin of
        CompactValueAdaOnly cc' -> cc' `shouldBe` cc
        cv -> expectationFailure $ "Unexpected MultiAsset unpacked: " <> show cv
    describe "toCompact fails on invalid values" $ do
      prop "Minted values (often contain negative)" $ \c ma@(MultiAsset m) ->
        case toCompact (MaryValue (Coin c) ma) of
          Just _ -> label "in-range" $ c >= 0 && all (all (>= 0)) m
          Nothing -> label "outof-range" $ c < 0 || any (any (< 0)) m
      it "Too Large Coin" $ do
        toCompact (MaryValue (Coin (succ (toInteger (maxBound :: Word64)))) (MultiAsset mempty))
          `shouldBe` Nothing
      prop "Too Large asset" $ do
        mv <- arbitrary
        pid <- arbitrary
        assetName <- arbitrary
        Positive i <- arbitrary
        let MaryValue c (MultiAsset m) = mv
        pure $ do
          let assetLargePositive = Map.singleton assetName (i + toInteger (maxBound :: Word64))
          toCompact (MaryValue c (MultiAsset (Map.insert pid assetLargePositive m))) `shouldBe` Nothing
          let assetLargeNegative = Map.singleton assetName (negate (toInteger (maxBound :: Word64)) - i)
          toCompact (MaryValue c (MultiAsset (Map.insert pid assetLargeNegative m))) `shouldBe` Nothing
          let assetSmallNegative = Map.singleton assetName (negate i)
          toCompact (MaryValue c (MultiAsset (Map.insert pid assetSmallNegative m))) `shouldBe` Nothing

propCanonicalConstructionAgrees ::
  [(PolicyID, AssetName, Integer)] ->
  [(PolicyID, AssetName, Integer)] ->
  Property
propCanonicalConstructionAgrees xs ys = property $ do
  let ma1@(MultiAsset a1) = multiAssetFromList xs
      ma2@(MultiAsset a2) = multiAssetFromList ys
  expectValidMap a1
  expectValidMap a2
  let mb1@(MultiAsset b1) =
        mconcat
          [ MultiAsset $
              canonicalInsert const pid (canonicalInsert const an i mempty) mempty
          | (pid, an, i) <- xs
          ]
      mb2@(MultiAsset b2) =
        mconcat
          [ MultiAsset $
              canonicalInsert const pid (canonicalInsert const an i mempty) mempty
          | (pid, an, i) <- ys
          ]
  expectValidMap b1
  expectValidMap b2
  ma1 `shouldBe` mb1
  ma2 `shouldBe` mb2
  ma1 <> ma2 `shouldBe` mb1 <> mb2
  ma1 <> mb2 `shouldBe` mb1 <> ma2

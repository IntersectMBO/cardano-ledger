{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Alonzo.TxInfoSpec (
  txInfoSpec,
  validBetweenEpochInfo,
  testEpochInfo,
  testSystemStart,
) where

import Cardano.Ledger.Alonzo.Plutus.TxInfo (
  AlonzoContextError (..),
  transAssetName,
  transMintValue,
  transMultiAsset,
  transPolicyID,
  transValidityInterval,
  transValue,
 )
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Mary.Value (MaryValue (..), MultiAsset (..))
import Cardano.Ledger.Plutus (transCoinToValue)
import Cardano.Ledger.Slot (EpochInfo)
import Cardano.Slotting.EpochInfo (EpochInfo (..), fixedEpochInfo)
import Cardano.Slotting.Time (SystemStart (..), mkSlotLength)
import Data.Either (isRight)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified PlutusLedgerApi.Data.V1 as PV1
import qualified PlutusLedgerApi.Data.V2 as PV2
import Test.Cardano.Ledger.Alonzo.ImpTest
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Core.Arbitrary (genOrderedPair)

txInfoSpec :: forall era. AlonzoEraImp era => Spec
txInfoSpec = describe "Alonzo TxInfoSpec" $ do
  describe "Translation" $ do
    describe "transValidityInterval" $ do
      prop "translates successfully if bounds are valid" $ do
        (hi, lo) <- genOrderedPair
        validityInterval <- genGoodValidityInterval lo hi
        pure $
          transValidityInterval
            (Proxy @era)
            (validBetweenEpochInfo lo hi)
            testSystemStart
            validityInterval
            `shouldSatisfy` isRight
      prop "fails to translate if the bounds are invalid" $ do
        (hi, lo) <- genOrderedPair
        validityInterval <- genBadValidityInterval lo hi
        pure $
          transValidityInterval
            (Proxy @era)
            (validBetweenEpochInfo lo hi)
            testSystemStart
            validityInterval
            `shouldBeLeft` inject (TimeTranslationPastHorizon @era "out of valid range")
    -- The order of the entries and the zero amounts are visible to scripts, but not to the `Eq`
    -- instance of `PV1.Value`, so we have to compare the encoding.
    prop "transMultiAsset is the same as a map of its assets" $ \(MultiAsset policies) ->
      let toMap toKey toElem assocs =
            PV2.unsafeFromSOPList [(toKey k, toElem v) | (k, v) <- Map.toAscList assocs]
       in PV1.toData (transMultiAsset (MultiAsset policies))
            `shouldBe` PV1.toData (PV1.Value (toMap transPolicyID (toMap transAssetName id) policies))
    prop "transValue is the same as adding up its parts" $ \(MaryValue coin multiAsset) ->
      PV1.toData (transValue (MaryValue coin multiAsset))
        `shouldBe` PV1.toData (transCoinToValue coin <> transMultiAsset multiAsset)
    prop "transMintValue has a zero ADA entry" $ \multiAsset ->
      PV1.toData (transMintValue multiAsset)
        `shouldBe` PV1.toData (transCoinToValue mempty <> transMultiAsset multiAsset)

validBetweenEpochInfo :: SlotNo -> SlotNo -> EpochInfo (Either Text)
validBetweenEpochInfo start end =
  testEpochInfo
    { epochInfoSlotToRelativeTime_ = \slot ->
        if slot > end || slot < start
          then Left "out of valid range"
          else epochInfoSlotToRelativeTime_ testEpochInfo slot
    }

testEpochInfo :: EpochInfo (Either a)
testEpochInfo = fixedEpochInfo (EpochSize 100) (mkSlotLength 1)

testSystemStart :: SystemStart
testSystemStart = SystemStart $ posixSecondsToUTCTime 0

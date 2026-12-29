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
  transMintValue,
  transMultiAsset,
  transValidityInterval,
  transValue,
 )
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Ledger.Plutus (transCoinToValue)
import Cardano.Ledger.Slot (EpochInfo)
import Cardano.Slotting.EpochInfo (EpochInfo (..), fixedEpochInfo)
import Cardano.Slotting.Time (SystemStart (..), mkSlotLength)
import Data.Either (isRight)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified PlutusLedgerApi.Data.V1 as PV1
import qualified PlutusLedgerApi.V1 as SOP
import Test.Cardano.Ledger.Alonzo.ImpTest
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Core.Arbitrary (genOrderedPair)
import Test.Cardano.Ledger.Plutus (viaBuiltinData)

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
    -- instance of `PV1.Value`, so we have to compare the encoding. The parts are added up with
    -- the sums-of-products `SOP.Value`, because that is how the translation used to be computed.
    prop "transValue is the same as adding up its parts" $ \(MaryValue coin multiAsset) ->
      PV1.toData (transValue (MaryValue coin multiAsset))
        `shouldBe` SOP.toData
          (toSOPValue (transCoinToValue coin) <> toSOPValue (transMultiAsset multiAsset))
    prop "transMintValue has a zero ADA entry" $ \multiAsset ->
      PV1.toData (transMintValue multiAsset)
        `shouldBe` SOP.toData
          (toSOPValue (transCoinToValue mempty) <> toSOPValue (transMultiAsset multiAsset))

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

-- | Convert a data-backed `PV1.Value` into its sums-of-products counterpart.
toSOPValue :: PV1.Value -> SOP.Value
toSOPValue = viaBuiltinData

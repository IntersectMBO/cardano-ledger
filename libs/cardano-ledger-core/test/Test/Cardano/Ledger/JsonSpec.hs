{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.JsonSpec (spec) where

import Cardano.Ledger.Address
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Coin
import Cardano.Ledger.Credential
import Cardano.Ledger.Keys
import Cardano.Ledger.Plutus.CostModels (CostModels)
import Cardano.Ledger.State
import Cardano.Ledger.TxIn
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Core.Arbitrary ()
import Test.Cardano.Ledger.TreeDiff ()

spec :: Spec
spec = do
  describe "RoundTrip JSON" $ do
    roundTripAesonSpec @Coin
    roundTripAesonSpec @ProtVer
    roundTripAesonSpec @Nonce
    roundTripAesonSpec @Url
    roundTripAesonSpec @DnsName
    roundTripAesonSpec @Port
    roundTripAesonSpec @Network
    roundTripAesonSpec @EpochInterval
    roundTripAesonSpec @CostModels
    roundTripAesonSpec @PoolMetadata
    roundTripAesonSpec @StakePoolRelay
    roundTripAesonSpec @StakePoolState
    roundTripAesonSpec @Addr
    roundTripAesonSpec @AccountAddress
    roundTripAesonSpec @(Credential Witness)
    roundTripAesonSpec @DRep
    roundTripAesonSpec @Anchor
    roundTripAesonSpec @TxId

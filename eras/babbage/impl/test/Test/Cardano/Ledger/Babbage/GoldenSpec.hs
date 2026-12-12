{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Babbage.GoldenSpec (spec) where

import Cardano.Ledger.Babbage
import qualified Test.Cardano.Ledger.Babbage.Binary.Golden as Golden
import Test.Cardano.Ledger.Babbage.Era ()
import Test.Cardano.Ledger.Common

spec :: Spec
spec =
  describe "Golden" $ do
    describe "CBOR" $ Golden.spec @BabbageEra

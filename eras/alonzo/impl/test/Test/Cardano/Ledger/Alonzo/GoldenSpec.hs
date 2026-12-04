{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Alonzo.GoldenSpec (spec) where

import Cardano.Ledger.Alonzo
import qualified Test.Cardano.Ledger.Alonzo.Binary.Golden as GoldenBinary
import Test.Cardano.Ledger.Common

spec :: Spec
spec =
  describe "Golden" $ do
    describe "CBOR" $ do
      GoldenBinary.spec @AlonzoEra

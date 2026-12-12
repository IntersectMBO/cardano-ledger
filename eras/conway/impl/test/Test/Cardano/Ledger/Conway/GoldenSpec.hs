{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Conway.GoldenSpec (spec) where

import Cardano.Ledger.Conway (ConwayEra)
import Test.Cardano.Ledger.Common
import qualified Test.Cardano.Ledger.Conway.Binary.Golden as Golden
import Test.Cardano.Ledger.Conway.Era ()

spec :: Spec
spec =
  describe "Golden" $ do
    describe "Conway era golden tests" $ do
      Golden.spec @ConwayEra

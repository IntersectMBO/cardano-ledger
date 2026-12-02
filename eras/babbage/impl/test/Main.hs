{-# LANGUAGE TypeApplications #-}

module Main where

import Cardano.Ledger.Babbage (BabbageEra)
import qualified Test.Cardano.Ledger.Alonzo.Binary.CostModelsSpec as CostModelsSpec
import qualified Test.Cardano.Ledger.Alonzo.Binary.TxWitsSpec as TxWitsSpec
import qualified Test.Cardano.Ledger.Babbage.Binary.CddlSpec as CddlSpec
import qualified Test.Cardano.Ledger.Babbage.BinarySpec as BinarySpec
import qualified Test.Cardano.Ledger.Babbage.GoldenSpec as GoldenSpec
import qualified Test.Cardano.Ledger.Babbage.GoldenTranslation as GoldenTranslation
import Test.Cardano.Ledger.Babbage.Spec ()
import qualified Test.Cardano.Ledger.Babbage.TxInfoSpec as TxInfo
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Core.JSON (roundTripJsonEraSpec)
import Test.Cardano.Ledger.Era
import Test.Cardano.Ledger.Shelley.JSON (roundTripJsonShelleyEraSpec)

main :: IO ()
main =
  ledgerEraTestMain @BabbageEra $ do
    TxInfo.spec @BabbageEra
    GoldenTranslation.spec
    GoldenSpec.spec
    BinarySpec.spec
    CddlSpec.spec
    roundTripJsonEraSpec @BabbageEra
    roundTripJsonShelleyEraSpec @BabbageEra
    describe "CostModels" $ do
      CostModelsSpec.spec @BabbageEra
    describe "TxWits" $ do
      TxWitsSpec.spec @BabbageEra

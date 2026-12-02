{-# LANGUAGE TypeApplications #-}

module Main where

import Cardano.Ledger.Allegra (AllegraEra)
import qualified Test.Cardano.Ledger.Allegra.Binary.CddlSpec as CddlSpec
import qualified Test.Cardano.Ledger.Allegra.Binary.Golden as Golden
import qualified Test.Cardano.Ledger.Allegra.BinarySpec as BinarySpec
import qualified Test.Cardano.Ledger.Allegra.ScriptsSpec as ScriptsSpec
import Test.Cardano.Ledger.Allegra.Spec ()
import Test.Cardano.Ledger.Core.JSON (roundTripJsonEraSpec)
import Test.Cardano.Ledger.Era
import Test.Cardano.Ledger.Shelley.JSON (roundTripJsonShelleyEraSpec)

main :: IO ()
main =
  ledgerEraTestMain @AllegraEra $ do
    BinarySpec.spec
    CddlSpec.spec
    ScriptsSpec.spec
    roundTripJsonEraSpec @AllegraEra
    roundTripJsonShelleyEraSpec @AllegraEra
    Golden.spec @AllegraEra

{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.GoldenSpec (spec) where

import Cardano.Ledger.Hashes (extractHash, hashAnnotated)
import Paths_cardano_ledger_dijkstra (getDataFileName)
import Test.Cardano.Ledger.Binary.Golden (goldenForHashHex)
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Dijkstra.Era ()
import Test.Cardano.Ledger.Dijkstra.Examples (exampleDijkstraTx)
import Test.Cardano.Ledger.Dijkstra.Genesis (expectedDijkstraGenesis)
import Test.Cardano.Ledger.Dijkstra.TreeDiff ()

spec :: Spec
spec =
  describe "Golden" $ do
    it "hashAnnotated (Tx TopTx)" $
      toPackageGolden getDataFileName $
        goldenForHashHex
          "golden/hashtx.hex"
          (extractHash $ hashAnnotated exampleDijkstraTx)
    aesonGoldenSpec getDataFileName "golden/dijkstra-genesis.json" expectedDijkstraGenesis

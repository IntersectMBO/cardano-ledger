module Main (main) where

import Test.Cardano.Ledger.Common (describe, ledgerTestMain)
import qualified Test.Cardano.Ledger.Conformance.Conway.Imp as ImpConway
import qualified Test.Cardano.Ledger.Conformance.Conway.Spec as SpecConway
import qualified Test.Cardano.Ledger.Conformance.Core.Spec as SpecCore
import qualified Test.Cardano.Ledger.Conformance.Dijkstra.Imp as ImpDijkstra
import qualified Test.Cardano.Ledger.Conformance.Dijkstra.Spec as SpecDijkstra

main :: IO ()
main =
  ledgerTestMain $ do
    describe "Conformance" $ do
      describe "Core" $ do
        SpecCore.spec
      describe "Conway" $ do
        SpecConway.spec
        ImpConway.spec
      describe "Dijkstra" $ do
        ImpDijkstra.spec
        SpecDijkstra.spec

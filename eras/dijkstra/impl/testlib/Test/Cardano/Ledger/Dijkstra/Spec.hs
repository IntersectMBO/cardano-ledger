{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Dijkstra.Spec () where

import Cardano.Ledger.Dijkstra (DijkstraEra)
import Test.Cardano.Ledger.Conway.Spec ()
import Test.Cardano.Ledger.Dijkstra.Era
import qualified Test.Cardano.Ledger.Dijkstra.Imp as Imp
import Test.Cardano.Ledger.Dijkstra.ImpTest ()

instance EraSpec DijkstraEra where
  type EraSpecConstraint DijkstraEra = DijkstraEraTest
  eraImpSpec era = do
    Imp.dijkstraOnlySpec
    Imp.spec era

{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Dijkstra.Spec () where

import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.Core
import Data.Proxy
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Conway.Spec ()
import Test.Cardano.Ledger.Dijkstra.Era
import qualified Test.Cardano.Ledger.Dijkstra.Imp as Imp
import Test.Cardano.Ledger.Dijkstra.ImpTest ()

instance EraSpec DijkstraEra where
  type EraSpecConstraint DijkstraEra = DijkstraEraTest

  eraOnwardsSpec (Proxy :: Proxy era) = do
    describe "JSON" $ do
      roundTripAesonSpec @(Tx SubTx era)
      roundTripAesonSpec @(TxBody SubTx era)

  eraImpSpec era = do
    Imp.dijkstraOnlySpec
    Imp.spec era

{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Shelley.Spec () where

import Cardano.Ledger.Shelley (ShelleyEra)
import Test.Cardano.Ledger.Shelley.Era
import qualified Test.Cardano.Ledger.Shelley.Imp as Imp
import Test.Cardano.Ledger.Shelley.ImpTest ()
import Test.Cardano.Ledger.Shelley.JSON (roundTripJsonShelleyEraSpec)

instance EraSpec ShelleyEra where
  type EraSpecConstraint ShelleyEra = ShelleyEraTest

  allErasSpec = eraOnwardsSpec @ShelleyEra

  eraOnwardsSpec era = do
    roundTripJsonShelleyEraSpec era

  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.spec era

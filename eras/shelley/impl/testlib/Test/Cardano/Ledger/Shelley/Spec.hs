{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Shelley.Spec () where

import Cardano.Ledger.Shelley (ShelleyEra)
import Cardano.Ledger.Shelley.Transition (TransitionConfig)
import Data.Proxy
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Shelley.Era
import qualified Test.Cardano.Ledger.Shelley.Imp as Imp
import Test.Cardano.Ledger.Shelley.ImpTest ()

instance EraSpec ShelleyEra where
  type EraSpecConstraint ShelleyEra = ShelleyEraTest

  allErasSpec = eraOnwardsSpec @ShelleyEra

  eraOnwardsSpec (Proxy :: Proxy era) = do
    describe "JSON" $ do
      roundTripAesonSpec @(TransitionConfig era)

  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.shelleyToConwaySpec era
    Imp.spec era

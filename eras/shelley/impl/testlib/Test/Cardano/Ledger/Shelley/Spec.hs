{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Shelley.Spec () where

import Cardano.Ledger.Shelley (ShelleyEra)
import Test.Cardano.Ledger.Era
import qualified Test.Cardano.Ledger.Shelley.Imp as Imp
import Test.Cardano.Ledger.Shelley.ImpTest ()

instance EraSpec ShelleyEra where
  allErasSpec = eraOnwardsSpec @ShelleyEra

  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.spec era

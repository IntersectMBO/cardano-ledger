{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Allegra.Spec () where

import Cardano.Ledger.Allegra (AllegraEra)
import Test.Cardano.Ledger.Allegra.Era
import qualified Test.Cardano.Ledger.Allegra.Imp as Imp
import Test.Cardano.Ledger.Allegra.ImpTest ()
import Test.Cardano.Ledger.Shelley.Spec ()

instance EraSpec AllegraEra where
  type EraSpecConstraint AllegraEra = AllegraEraTest

  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.shelleyToConwaySpec era
    Imp.spec era

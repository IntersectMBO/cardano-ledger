{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Babbage.Spec () where

import Cardano.Ledger.Babbage (BabbageEra)
import Test.Cardano.Ledger.Alonzo.Spec ()
import Test.Cardano.Ledger.Babbage.Era
import qualified Test.Cardano.Ledger.Babbage.Imp as Imp
import Test.Cardano.Ledger.Babbage.ImpTest ()

instance EraSpec BabbageEra where
  type EraSpecConstraint BabbageEra = BabbageEraTest
  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.shelleyToConwaySpec era
    Imp.alonzoToConwaySpec era
    Imp.babbageOnlySpec era
    Imp.spec era

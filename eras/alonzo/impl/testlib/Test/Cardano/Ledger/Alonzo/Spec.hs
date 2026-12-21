{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Alonzo.Spec () where

import Cardano.Ledger.Alonzo (AlonzoEra)
import Test.Cardano.Ledger.Alonzo.Era
import qualified Test.Cardano.Ledger.Alonzo.Imp as Imp
import Test.Cardano.Ledger.Alonzo.ImpTest ()
import Test.Cardano.Ledger.Mary.Spec ()

instance EraSpec AlonzoEra where
  type EraSpecConstraint AlonzoEra = AlonzoEraTest

  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.shelleyToConwaySpec era
    Imp.alonzoToConwaySpec era
    Imp.spec era
    Imp.alonzoOnlySpec

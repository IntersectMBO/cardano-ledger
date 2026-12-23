{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Mary.Spec () where

import Cardano.Ledger.Mary (MaryEra)
import Test.Cardano.Ledger.Allegra.Spec ()
import Test.Cardano.Ledger.Mary.Era
import qualified Test.Cardano.Ledger.Mary.Imp as Imp
import Test.Cardano.Ledger.Mary.ImpTest ()

instance EraSpec MaryEra where
  type EraSpecConstraint MaryEra = MaryEraTest

  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.shelleyToConwaySpec era
    Imp.spec era
    Imp.maryOnlySpec

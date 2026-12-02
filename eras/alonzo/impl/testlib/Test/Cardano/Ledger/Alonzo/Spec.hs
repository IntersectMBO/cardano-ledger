{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Alonzo.Spec () where

import Cardano.Ledger.Alonzo (AlonzoEra)
import qualified Test.Cardano.Ledger.Alonzo.Imp as Imp
import Test.Cardano.Ledger.Alonzo.ImpTest ()
import Test.Cardano.Ledger.Era

instance EraSpec AlonzoEra where
  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.alonzoToConwaySpec era
    Imp.spec era
    Imp.alonzoOnlySpec

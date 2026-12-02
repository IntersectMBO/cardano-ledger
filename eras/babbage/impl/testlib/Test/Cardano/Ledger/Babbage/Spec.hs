{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Babbage.Spec () where

import Cardano.Ledger.Babbage (BabbageEra)
import Test.Cardano.Ledger.Alonzo.Spec ()
import qualified Test.Cardano.Ledger.Babbage.Imp as Imp
import Test.Cardano.Ledger.Babbage.ImpTest ()
import Test.Cardano.Ledger.Era

instance EraSpec BabbageEra where
  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.alonzoToConwaySpec era
    Imp.babbageOnlySpec era
    Imp.spec era

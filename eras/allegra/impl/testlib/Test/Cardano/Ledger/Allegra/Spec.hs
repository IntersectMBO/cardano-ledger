{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Allegra.Spec () where

import Cardano.Ledger.Allegra (AllegraEra)
import qualified Test.Cardano.Ledger.Allegra.Imp as Imp
import Test.Cardano.Ledger.Allegra.ImpTest ()
import Test.Cardano.Ledger.Era
import Test.Cardano.Ledger.Shelley.Spec ()

instance EraSpec AllegraEra where
  eraImpSpec era = do
    Imp.shelleyToBabbageSpec era
    Imp.spec era

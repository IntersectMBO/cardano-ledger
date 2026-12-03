{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Conformance.Conway.ExecSpecRule.Pool where

import Cardano.Ledger.Conway
import qualified MAlonzo.Code.Ledger.Conway.Foreign.API as Agda
import Test.Cardano.Ledger.Conformance.Conway.SpecTranslate.Base ()
import Test.Cardano.Ledger.Conformance.Conway.SpecTranslate.Pool ()
import Test.Cardano.Ledger.Conformance.ExecSpecRule (
  ExecSpecRule (runAgdaRule),
  runFromAgdaFunction,
 )
import Test.Cardano.Ledger.Conway.ImpTest ()

instance ExecSpecRule "POOL" ConwayEra where
  runAgdaRule _ = runFromAgdaFunction Agda.poolStep

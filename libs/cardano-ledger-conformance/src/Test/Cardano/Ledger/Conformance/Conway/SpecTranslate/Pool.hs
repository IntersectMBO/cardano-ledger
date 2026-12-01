{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Conformance.Conway.SpecTranslate.Pool where

import Cardano.Ledger.BaseTypes (Network (Testnet))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core
import qualified Cardano.Ledger.Shelley.Rules as Shelley
import Cardano.Ledger.State
import qualified Data.Map.Strict as Map
import qualified MAlonzo.Code.Ledger.Conway.Foreign.API as Agda
import Test.Cardano.Ledger.Conformance.Conway.SpecTranslate.Base ()
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  SpecTranslate (SpecRep, toSpecRep),
  toSpecRepMap,
 )

instance SpecTranslate ConwayEra (Shelley.PoolEnv ConwayEra) where
  type SpecRep ConwayEra (Shelley.PoolEnv ConwayEra) = Agda.PParams

  toSpecRep (Shelley.PoolEnv _ pp) = toSpecRep pp

instance SpecTranslate ConwayEra (PState ConwayEra) where
  type SpecRep ConwayEra (PState ConwayEra) = Agda.PState

  toSpecRep PState {..} =
    Agda.MkPState
      <$> toSpecRepMap (Map.mapWithKey (stakePoolStateToStakePoolParams @ConwayEra Testnet) psStakePools)
      <*> toSpecRepMap psFutureStakePoolParams
      <*> toSpecRepMap psRetiring

instance SpecTranslate ConwayEra (PoolCert ConwayEra) where
  type SpecRep ConwayEra (PoolCert ConwayEra) = Agda.DCert

  toSpecRep (RegPool p@StakePoolParams {sppId = KeyHash ppHash}) =
    Agda.Regpool
      <$> toSpecRep ppHash
      <*> toSpecRep p
  toSpecRep (RetirePool (KeyHash ppHash) e) =
    Agda.Retirepool
      <$> toSpecRep ppHash
      <*> toSpecRep e

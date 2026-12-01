{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Conformance.Dijkstra.SpecTranslate.Cert () where

import Cardano.Ledger.BaseTypes (Network)
import Cardano.Ledger.Conway.State (ConwayCertState (..))
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.TxCert (DijkstraTxCert (..))
import qualified MAlonzo.Code.Ledger.Dijkstra.Foreign.API as Agda
import Test.Cardano.Ledger.Conformance.Dijkstra.SpecTranslate.Deleg ()
import Test.Cardano.Ledger.Conformance.Dijkstra.SpecTranslate.GovCert ()
import Test.Cardano.Ledger.Conformance.Dijkstra.SpecTranslate.Pool ()
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  SpecTranslate (..),
  withCtxSpecTransM,
 )

instance SpecTranslate DijkstraEra (ConwayCertState DijkstraEra) where
  type SpecRep DijkstraEra (ConwayCertState DijkstraEra) = Agda.CertState

  type SpecContext DijkstraEra (ConwayCertState DijkstraEra) = Network

  toSpecRep ConwayCertState {..} =
    Agda.MkCertState
      <$> withCtxSpecTransM () (toSpecRep conwayCertDState)
      <*> toSpecRep conwayCertPState
      <*> withCtxSpecTransM () (toSpecRep conwayCertVState)

instance SpecTranslate DijkstraEra (DijkstraTxCert DijkstraEra) where
  type SpecRep DijkstraEra (DijkstraTxCert DijkstraEra) = Agda.DCert

  toSpecRep (DijkstraTxCertPool p) = toSpecRep p
  toSpecRep (DijkstraTxCertGov c) = toSpecRep c
  toSpecRep (DijkstraTxCertDeleg x) = toSpecRep x

module Cardano.Ledger.Plutus (
  module Cardano.Ledger.Plutus.CostModels,
  module Cardano.Ledger.Plutus.Data,
  module Cardano.Ledger.Plutus.ExUnits,
  module Cardano.Ledger.Plutus.Language,
  module Cardano.Ledger.Plutus.TxInfo,
  module Cardano.Ledger.Plutus.ToPlutusData,
  module Cardano.Ledger.Plutus.Evaluate,
  assocMapToList,
  assocMapKeys,
  assocMapElems,
) where

import Cardano.Ledger.Plutus.CostModels
import Cardano.Ledger.Plutus.Data
import Cardano.Ledger.Plutus.Evaluate
import Cardano.Ledger.Plutus.ExUnits
import Cardano.Ledger.Plutus.Language
import Cardano.Ledger.Plutus.ToPlutusData
import Cardano.Ledger.Plutus.TxInfo
import qualified PlutusLedgerApi.Data.V1 as PV1
import qualified PlutusTx.Data.AssocMap as AssocMap

assocMapToList :: (PV1.UnsafeFromData k, PV1.UnsafeFromData v) => AssocMap.Map k v -> [(k, v)]
assocMapToList = AssocMap.toSOPList

assocMapKeys :: (PV1.UnsafeFromData k, PV1.UnsafeFromData v) => AssocMap.Map k v -> [k]
assocMapKeys = map fst . assocMapToList

assocMapElems :: (PV1.UnsafeFromData k, PV1.UnsafeFromData v) => AssocMap.Map k v -> [v]
assocMapElems = map snd . assocMapToList

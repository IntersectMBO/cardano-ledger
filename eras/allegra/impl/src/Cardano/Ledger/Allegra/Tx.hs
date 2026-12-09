{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Allegra.Tx (
  validateTimelock,
  Tx (..),
) where

import Cardano.Ledger.Allegra.Era (AllegraEra)
import Cardano.Ledger.Allegra.PParams ()
import Cardano.Ledger.Allegra.Scripts (AllegraEraScript (..), Timelock, evalTimelock)
import Cardano.Ledger.Allegra.TxAuxData ()
import Cardano.Ledger.Allegra.TxBody (AllegraEraTxBody (..))
import Cardano.Ledger.Allegra.TxWits ()
import Cardano.Ledger.Binary (Annotator, DecCBOR (..), EncCBOR (..))
import Cardano.Ledger.Core
import Cardano.Ledger.Keys.WitVKey (witVKeyHash)
import Cardano.Ledger.MemoBytes (EqRaw (..))
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx), unwrapMempoolTx)
import Cardano.Ledger.Shelley.Tx (
  ShelleyTx (..),
  Tx (..),
  auxDataShelleyTxL,
  bodyShelleyTxL,
  mkBasicShelleyTx,
  shelleyMinFeeTx,
  shelleyTxEqRaw,
  sizeShelleyTxF,
  witsShelleyTxL,
 )
import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Set as Set
import GHC.Generics (Generic)
import Lens.Micro (Lens', lens, to, (^.))
import NoThunks.Class (NoThunks)

-- ========================================

instance EraTx AllegraEra where
  newtype Tx t AllegraEra = MkAllegraTx {unAllegraTx :: ShelleyTx t AllegraEra}
    deriving newtype (Eq, NFData, NoThunks, Show)
    deriving (Generic)

  type StAnnTx l AllegraEra = Tx l AllegraEra

  type StAnnTxCache AllegraEra = ()

  txStAnnTxG = id

  cacheStAnnTxG = to (const ())

  mkBasicTx = MkAllegraTx . mkBasicShelleyTx

  bodyTxL = allegraTxL . bodyShelleyTxL
  {-# INLINE bodyTxL #-}

  witsTxL = allegraTxL . witsShelleyTxL
  {-# INLINE witsTxL #-}

  auxDataTxL = allegraTxL . auxDataShelleyTxL
  {-# INLINE auxDataTxL #-}

  sizeTxF = allegraTxL . sizeShelleyTxF
  {-# INLINE sizeTxF #-}

  validateNativeScript = validateTimelock
  {-# INLINE validateNativeScript #-}

  getMinFeeTx pp tx _ = shelleyMinFeeTx pp tx

  allInputsTxBodyF = inputsTxBodyL
  {-# INLINEABLE allInputsTxBodyF #-}

  allTxIdsTx = Set.singleton . txIdTx
  {-# INLINE allTxIdsTx #-}

instance HasEraTxLevel Tx AllegraEra where
  toSTxLevel (MkAllegraTx ShelleyTx {}) = STopTxOnly @AllegraEra

instance EqRaw (Tx t AllegraEra) where
  eqRaw = shelleyTxEqRaw

instance ToJSON (Tx TopTx AllegraEra) where
  toJSON (MkAllegraTx tx) = toJSON tx

instance FromJSON (Tx TopTx AllegraEra) where
  parseJSON v = MkAllegraTx <$> parseJSON v

instance EncCBOR (MempoolTx AllegraEra) where
  encCBOR = encCBOR . unAllegraTx . unwrapMempoolTx

instance DecCBOR (Annotator (MempoolTx AllegraEra)) where
  decCBOR = fmap (UnsafeMkMempoolTx . MkAllegraTx) <$> decCBOR

allegraTxL :: Lens' (Tx t AllegraEra) (ShelleyTx t AllegraEra)
allegraTxL = lens unAllegraTx (\x y -> x {unAllegraTx = y})

-- =======================================================
-- Validating timelock scripts
-- We extract ValidityInterval from TxBody with vldtTxBodyL getter
-- We still need to correctly compute the witness set for TxBody as well.

validateTimelock ::
  (EraTx era, AllegraEraTxBody era, AllegraEraScript era, NativeScript era ~ Timelock era) =>
  Tx t era -> NativeScript era -> Bool
validateTimelock tx timelock = evalTimelock vhks (tx ^. bodyTxL . vldtTxBodyL) timelock
  where
    vhks = Set.map witVKeyHash (tx ^. witsTxL . addrTxWitsL)
{-# INLINEABLE validateTimelock #-}

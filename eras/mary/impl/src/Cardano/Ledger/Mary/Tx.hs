{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Mary.Tx (
  validateTimelock,
  Tx (..),
) where

import Cardano.Ledger.Allegra.Tx (Tx (..), validateTimelock)
import Cardano.Ledger.Binary (Annotator, DecCBOR (..), EncCBOR (..))
import Cardano.Ledger.Core
import Cardano.Ledger.Mary.Era (MaryEra)
import Cardano.Ledger.Mary.PParams ()
import Cardano.Ledger.Mary.TxAuxData ()
import Cardano.Ledger.Mary.TxBody ()
import Cardano.Ledger.Mary.TxWits ()
import Cardano.Ledger.MemoBytes (EqRaw (..))
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx), unwrapMempoolTx)
import Cardano.Ledger.Shelley.Tx (
  ShelleyTx (..),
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
import Lens.Micro (Lens', lens, to)
import NoThunks.Class (NoThunks)

-- ========================================

instance HasEraTxLevel Tx MaryEra where
  toSTxLevel (MkMaryTx ShelleyTx {}) = STopTxOnly @MaryEra

instance EraTx MaryEra where
  newtype Tx t MaryEra = MkMaryTx {unMaryTx :: ShelleyTx t MaryEra}
    deriving newtype (Eq, NFData, NoThunks, Show)
    deriving (Generic)

  type StAnnTx l MaryEra = Tx l MaryEra

  type StAnnTxCache MaryEra = ()

  txStAnnTxG = id

  cacheStAnnTxG = to (const ())

  mkBasicTx = MkMaryTx . mkBasicShelleyTx

  bodyTxL = maryTxL . bodyShelleyTxL
  {-# INLINE bodyTxL #-}

  witsTxL = maryTxL . witsShelleyTxL
  {-# INLINE witsTxL #-}

  auxDataTxL = maryTxL . auxDataShelleyTxL
  {-# INLINE auxDataTxL #-}

  sizeTxF = maryTxL . sizeShelleyTxF
  {-# INLINE sizeTxF #-}

  validateNativeScript = validateTimelock
  {-# INLINE validateNativeScript #-}

  getMinFeeTx pp tx _ = shelleyMinFeeTx pp tx

  allInputsTxBodyF = inputsTxBodyL
  {-# INLINEABLE allInputsTxBodyF #-}

  allTxIdsTx = Set.singleton . txIdTx
  {-# INLINE allTxIdsTx #-}

instance EqRaw (Tx t MaryEra) where
  eqRaw = shelleyTxEqRaw

instance ToJSON (Tx TopTx MaryEra) where
  toJSON (MkMaryTx tx) = toJSON tx

instance FromJSON (Tx TopTx MaryEra) where
  parseJSON v = MkMaryTx <$> parseJSON v

maryTxL :: Lens' (Tx t MaryEra) (ShelleyTx t MaryEra)
maryTxL = lens unMaryTx (\x y -> x {unMaryTx = y})

instance EncCBOR (MempoolTx MaryEra) where
  encCBOR = encCBOR . unMaryTx . unwrapMempoolTx

instance DecCBOR (Annotator (MempoolTx MaryEra)) where
  decCBOR = fmap (UnsafeMkMempoolTx . MkMaryTx) <$> decCBOR

{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Babbage.Tx (
  AlonzoTx (..),
  TxBody (..),
  Tx (..),
  module X,
) where

import Cardano.Ledger.Allegra.Tx (validateTimelock)
import Cardano.Ledger.Alonzo.Plutus.Context (SupportedPlutusRunnable)
import Cardano.Ledger.Alonzo.Tx as X
import Cardano.Ledger.Babbage.Era (BabbageEra)
import Cardano.Ledger.Babbage.TxAuxData ()
import Cardano.Ledger.Babbage.TxBody (TxBody (..), babbageAllInputsTxBodyF)
import Cardano.Ledger.Babbage.TxWits ()
import Cardano.Ledger.Binary (Annotator, DecCBOR (..), EncCBOR (..))
import Cardano.Ledger.Core
import Cardano.Ledger.MemoBytes (EqRaw (..))
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx), unwrapMempoolTx)
import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Generics (Generic)
import Lens.Micro (Lens', lens, to)
import NoThunks.Class (NoThunks)

instance HasEraTxLevel Tx BabbageEra where
  toSTxLevel (MkBabbageTx AlonzoTx {}) = STopTxOnly @BabbageEra

instance EraTx BabbageEra where
  newtype Tx l BabbageEra = MkBabbageTx {unBabbageTx :: AlonzoTx l BabbageEra}
    deriving newtype (Eq, NFData, Show, NoThunks)
    deriving (Generic)

  type StAnnTx l BabbageEra = AlonzoStAnnTx l BabbageEra

  type StAnnTxCache BabbageEra = Map.Map ScriptHash (SupportedPlutusRunnable BabbageEra)

  txStAnnTxG = to $ \AlonzoStAnnTx {asatTx} -> asatTx

  cacheStAnnTxG = to $ \AlonzoStAnnTx {asatPlutusRunnableCache} -> asatPlutusRunnableCache

  mkBasicTx = MkBabbageTx . mkBasicAlonzoTx

  bodyTxL = babbageTxL . bodyAlonzoTxL
  {-# INLINE bodyTxL #-}

  witsTxL = babbageTxL . witsAlonzoTxL
  {-# INLINE witsTxL #-}

  auxDataTxL = babbageTxL . auxDataAlonzoTxL
  {-# INLINE auxDataTxL #-}

  sizeTxF = babbageTxL . sizeAlonzoTxF
  {-# INLINE sizeTxF #-}

  validateNativeScript = validateTimelock
  {-# INLINE validateNativeScript #-}

  getMinFeeTx pp tx _ = alonzoMinFeeTx pp tx (getTotalExUnits tx)

  allInputsTxBodyF = babbageAllInputsTxBodyF
  {-# INLINE allInputsTxBodyF #-}

  allTxIdsTx = Set.singleton . txIdTx
  {-# INLINE allTxIdsTx #-}

instance EqRaw (Tx l BabbageEra) where
  eqRaw = alonzoTxEqRaw

instance AlonzoEraTx BabbageEra where
  isPhase2ValidTxL = babbageTxL . isPhase2ValidAlonzoTxL
  {-# INLINE isPhase2ValidTxL #-}

instance EncCBOR (MempoolTx BabbageEra) where
  encCBOR = encCBOR . unBabbageTx . unwrapMempoolTx

instance DecCBOR (Annotator (MempoolTx BabbageEra)) where
  decCBOR = fmap (UnsafeMkMempoolTx . MkBabbageTx) <$> decCBOR

babbageTxL :: Lens' (Tx l BabbageEra) (AlonzoTx l BabbageEra)
babbageTxL = lens unBabbageTx (\x y -> x {unBabbageTx = y})

instance ToJSON (Tx TopTx BabbageEra) where
  toJSON (MkBabbageTx tx) = toJSON tx

instance FromJSON (Tx TopTx BabbageEra) where
  parseJSON v = MkBabbageTx <$> parseJSON v

{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Conway.Tx (
  module BabbageTxReExport,
  tierRefScriptFee,
  getConwayMinFeeTx,
  Tx (..),
) where

import Cardano.Ledger.Allegra.Tx (validateTimelock)
import Cardano.Ledger.Alonzo.Core
import Cardano.Ledger.Alonzo.Plutus.Context (SupportedPlutusRunnable)
import Cardano.Ledger.Alonzo.Tx (
  AlonzoStAnnTx (..),
  alonzoMinFeeTx,
  alonzoTxEqRaw,
  auxDataAlonzoTxL,
  bodyAlonzoTxL,
  isPhase2ValidAlonzoTxL,
  mkBasicAlonzoTx,
  sizeAlonzoTxF,
  witsAlonzoTxL,
 )
import Cardano.Ledger.Babbage.Tx as BabbageTxReExport (
  AlonzoEraTx (..),
  AlonzoTx (..),
  Tx (..),
 )
import Cardano.Ledger.Babbage.TxBody (babbageAllInputsTxBodyF)
import Cardano.Ledger.BaseTypes (NonZero (..), unboundRational)
import Cardano.Ledger.Binary (Annotator, DecCBOR (..), EncCBOR (..))
import Cardano.Ledger.Coin (Coin (Coin))
import Cardano.Ledger.Conway.Era (ConwayEra)
import Cardano.Ledger.Conway.PParams (ConwayEraPParams (..), ppMinFeeRefScriptCostPerByteL)
import Cardano.Ledger.Conway.TxAuxData ()
import Cardano.Ledger.Conway.TxBody ()
import Cardano.Ledger.Conway.TxWits ()
import Cardano.Ledger.MemoBytes (EqRaw (..))
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx), unwrapMempoolTx)
import Cardano.Ledger.Plutus.ExUnits (ExUnits)
import Cardano.Ledger.Val (Val (..))
import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)
import GHC.Generics (Generic)
import GHC.Stack
import Lens.Micro (Lens', lens, to, (^.))
import NoThunks.Class (NoThunks)

instance HasEraTxLevel Tx ConwayEra where
  toSTxLevel (MkConwayTx AlonzoTx {}) = STopTxOnly @ConwayEra

instance EraTx ConwayEra where
  newtype Tx l ConwayEra = MkConwayTx {unConwayTx :: AlonzoTx l ConwayEra}
    deriving newtype (Eq, Show, NFData, NoThunks)
    deriving (Generic)

  type StAnnTx l ConwayEra = AlonzoStAnnTx l ConwayEra

  type StAnnTxCache ConwayEra = Map.Map ScriptHash (SupportedPlutusRunnable ConwayEra)

  txStAnnTxG = to $ \AlonzoStAnnTx {asatTx} -> asatTx

  cacheStAnnTxG = to $ \AlonzoStAnnTx {asatPlutusRunnableCache} -> asatPlutusRunnableCache

  mkBasicTx = MkConwayTx . mkBasicAlonzoTx

  bodyTxL = conwayTxL . bodyAlonzoTxL
  {-# INLINE bodyTxL #-}

  witsTxL = conwayTxL . witsAlonzoTxL
  {-# INLINE witsTxL #-}

  auxDataTxL = conwayTxL . auxDataAlonzoTxL
  {-# INLINE auxDataTxL #-}

  sizeTxF = conwayTxL . sizeAlonzoTxF
  {-# INLINE sizeTxF #-}

  validateNativeScript = validateTimelock
  {-# INLINE validateNativeScript #-}

  getMinFeeTx pp tx refScriptSize = getConwayMinFeeTx pp tx refScriptSize (getTotalExUnits tx)

  allInputsTxBodyF = babbageAllInputsTxBodyF
  {-# INLINE allInputsTxBodyF #-}

  allTxIdsTx = Set.singleton . txIdTx
  {-# INLINE allTxIdsTx #-}

instance EqRaw (Tx l ConwayEra) where
  eqRaw = alonzoTxEqRaw

conwayTxL :: Lens' (Tx l ConwayEra) (AlonzoTx l ConwayEra)
conwayTxL = lens unConwayTx (\x y -> x {unConwayTx = y})

getConwayMinFeeTx ::
  ( AlonzoEraTx era
  , ConwayEraPParams era
  ) =>
  PParams era ->
  Tx l era ->
  Int ->
  ExUnits ->
  Coin
getConwayMinFeeTx pp tx refScriptsSize totalExUnits =
  alonzoMinFeeTx pp tx totalExUnits <+> refScriptsFee
  where
    refScriptCostPerByte = unboundRational (pp ^. ppMinFeeRefScriptCostPerByteL)
    refScriptsFee =
      tierRefScriptFee
        (unboundRational $ pp ^. ppRefScriptCostMultiplierG)
        (fromIntegral @Word32 @Int . unNonZero $ pp ^. ppRefScriptCostStrideG)
        refScriptCostPerByte
        refScriptsSize

-- | Calculate the fee for reference scripts using an exponential growth of the price per
-- byte with linear increments
tierRefScriptFee ::
  HasCallStack =>
  -- | Growth factor or step multiplier
  Rational ->
  -- | Increment size in which price grows linearly according to the price
  Int ->
  -- | Base fee. Currently this is customizable by `ppMinFeeRefScriptCostPerByteL`
  Rational ->
  -- | Total RefScript size in bytes
  Int ->
  Coin
tierRefScriptFee multiplier sizeIncrement
  | multiplier <= 0 || sizeIncrement <= 0 = error "Size increment and multiplier must be positive"
  | otherwise = go 0
  where
    go !acc !curTierPrice !n
      | n < sizeIncrement =
          Coin $ floor (acc + toRational n * curTierPrice)
      | otherwise =
          go (acc + sizeIncrementRational * curTierPrice) (multiplier * curTierPrice) (n - sizeIncrement)
    sizeIncrementRational = toRational sizeIncrement

instance AlonzoEraTx ConwayEra where
  isPhase2ValidTxL = conwayTxL . isPhase2ValidAlonzoTxL
  {-# INLINE isPhase2ValidTxL #-}

instance EncCBOR (MempoolTx ConwayEra) where
  encCBOR = encCBOR . unConwayTx . unwrapMempoolTx

instance DecCBOR (Annotator (MempoolTx ConwayEra)) where
  decCBOR = fmap (UnsafeMkMempoolTx . MkConwayTx) <$> decCBOR

instance ToJSON (Tx TopTx ConwayEra) where
  toJSON (MkConwayTx tx) = toJSON tx

instance FromJSON (Tx TopTx ConwayEra) where
  parseJSON v = MkConwayTx <$> parseJSON v

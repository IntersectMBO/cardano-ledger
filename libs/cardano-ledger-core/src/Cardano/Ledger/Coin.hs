{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}

module Cardano.Ledger.Coin (
  Coin (..),
  CompactForm (..),
  DeltaCoin (..),
  CoinPerByte (..),
  word64ToCoin,
  coinToRational,
  rationalToCoinViaFloor,
  rationalToCoinViaCeiling,
  addDeltaCoin,
  toDeltaCoin,
  fromDeltaCoin,
  integerToWord64,
  decodePositiveCoin,
  compactCoinOrError,
  addCompactCoin,
  subtractCompactCoin,
  sumCompactCoin,
  partialCompactCoinL,
  -- NonZero helpers
  toCompactCoinNonZero,
  unCoinNonZero,
  toCoinNonZero,
  fromCompactCoinNonZero,
  compactCoinNonZero,
  coinPerByteL,
  coinPerByteFL,
  hkdPartialCompactCoinL,
  hkdCoinPerByteL,
  knownNonZeroCoin,
  knownNonZeroCompactCoin,
) where

import Cardano.Ledger.BaseTypes (
  HasZero (..),
  Inject (..),
  NonZero,
  WithinBounds,
  knownNonZero,
  knownNonZeroBounded,
  unNonZero,
  unsafeNonZero,
 )
import Cardano.Ledger.Binary (
  DecCBOR (..),
  Decoder,
  EncCBOR (..),
  FromCBOR (..),
  ToCBOR,
  decodeWord64,
  fromPlainDecoder,
 )
import qualified Cardano.Ledger.Binary.Plain as Plain
import Cardano.Ledger.Compactible
import Cardano.Ledger.HKD (HKD, HKDFunctor, hkdMap)
import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON, ToJSON)
import Data.Coerce (coerce)
import qualified Data.Foldable as F (foldl') -- Drop this when ghc >= 9.10
import Data.Group (Abelian, Group (..))
import Data.MemPack
import Data.Monoid (Sum (..))
import Data.PartialOrd (PartialOrd)
import Data.Primitive.Types
import Data.Proxy (Proxy (..))
import Data.Word (Word64)
import Foreign.Storable
import GHC.Generics (Generic)
import GHC.Stack
import GHC.TypeLits
import Lens.Micro (Lens', lens)
import NoThunks.Class (NoThunks (..))
import Quiet
import System.Random.Stateful (Uniform (..), UniformRange (..))

-- | The amount of value held by a transaction output.
newtype Coin = Coin {unCoin :: Integer}
  deriving
    ( Eq
    , Ord
    , Enum
    , NoThunks
    , Generic
    , ToJSON
    , FromJSON
    , NFData
    )
  deriving (Show) via Quiet Coin
  deriving (Semigroup, Monoid, Group, Abelian) via Sum Integer
  deriving newtype (PartialOrd, ToCBOR, EncCBOR)

instance FromCBOR Coin where
  fromCBOR = Coin . toInteger <$> Plain.decodeWord64

instance DecCBOR Coin where
  decCBOR = fromPlainDecoder fromCBOR
  {-# INLINE decCBOR #-}

newtype DeltaCoin = DeltaCoin Integer
  deriving (Eq, Ord, Generic, Enum, NoThunks)
  deriving (Show) via Quiet DeltaCoin
  deriving (Semigroup, Monoid, Group, Abelian) via Sum Integer
  deriving newtype (PartialOrd, NFData, ToCBOR, DecCBOR, EncCBOR, ToJSON, FromJSON)

instance Inject Coin DeltaCoin where
  inject = coerce

addDeltaCoin :: Coin -> DeltaCoin -> Coin
addDeltaCoin (Coin x) (DeltaCoin y) = Coin (x + y)

toDeltaCoin :: Coin -> DeltaCoin
toDeltaCoin (Coin x) = DeltaCoin x

fromDeltaCoin :: DeltaCoin -> Maybe Coin
fromDeltaCoin (DeltaCoin x)
  | x < 0 = Nothing
  | otherwise = Just $ Coin x

word64ToCoin :: Word64 -> Coin
word64ToCoin = Coin . toInteger

coinToRational :: Coin -> Rational
coinToRational (Coin c) = fromIntegral c

rationalToCoinViaFloor :: Rational -> Coin
rationalToCoinViaFloor = Coin . floor

rationalToCoinViaCeiling :: Rational -> Coin
rationalToCoinViaCeiling = Coin . ceiling

instance Compactible Coin where
  newtype CompactForm Coin = CompactCoin {unCompactCoin :: Word64}
    deriving stock (Show, Generic)
    deriving newtype (Eq, NoThunks, NFData, Prim, Ord, ToCBOR, ToJSON, FromJSON, HasZero, Storable)
    deriving (Semigroup, Monoid, Group, Abelian) via Sum Word64

  toCompact (Coin c) = CompactCoin <$> integerToWord64 c
  {-# INLINE toCompact #-}
  fromCompact (CompactCoin c) = word64ToCoin c
  {-# INLINE fromCompact #-}

-- | This instance prefixes with a 0 Tag for binary compatibility with compact form of multiassets.
-- In other words, `CompactForm` `Coin` from Shelley and Allegra is forward compatible in binary
-- representation with `CompactForm` `Cardano.Ledger.Mary.Value.MaryValue`, for Mary era onwards.
instance MemPack (CompactForm Coin) where
  packedByteCount (CompactCoin c) =
    packedTagByteCount + packedByteCount (VarLen c)
  {-# INLINE packedByteCount #-}
  packM (CompactCoin c) = packTagM 0 >> packM (VarLen c)
  {-# INLINE packM #-}
  unpackM = do
    unpackTagM >>= \case
      0 -> CompactCoin . unVarLen <$> unpackM
      n -> unknownTagM @(CompactForm Coin) n
  {-# INLINE unpackM #-}

instance Compactible DeltaCoin where
  newtype CompactForm DeltaCoin = CompactDeltaCoin Word64
    deriving (Eq, Ord, Show, NoThunks, NFData, ToJSON, Prim)

  toCompact (DeltaCoin dc) = CompactDeltaCoin <$> integerToWord64 dc
  fromCompact (CompactDeltaCoin cdc) = DeltaCoin (unCoin (word64ToCoin cdc))

-- It's odd for this to live here. Where should it go?
integerToWord64 :: Integer -> Maybe Word64
integerToWord64 c
  | c < 0 || c > fromIntegral (maxBound :: Word64) = Nothing
  | otherwise = Just $! fromIntegral c
{-# INLINE integerToWord64 #-}

compactCoinOrError :: HasCallStack => Coin -> CompactForm Coin
compactCoinOrError c =
  case toCompact c of
    Nothing -> error $ "Invalid ADA value: " <> show c
    Just compactCoin -> compactCoin

instance EncCBOR (CompactForm Coin) where
  encCBOR (CompactCoin c) = encCBOR c

instance DecCBOR (CompactForm Coin) where
  decCBOR = CompactCoin <$> decCBOR

instance EncCBOR (CompactForm DeltaCoin) where
  encCBOR (CompactDeltaCoin c) = encCBOR c

instance DecCBOR (CompactForm DeltaCoin) where
  decCBOR = CompactDeltaCoin <$> decCBOR

addCompactCoin :: CompactForm Coin -> CompactForm Coin -> CompactForm Coin
addCompactCoin (CompactCoin x) (CompactCoin y) = CompactCoin (x + y)

sumCompactCoin :: Foldable t => t (CompactForm Coin) -> CompactForm Coin
sumCompactCoin = F.foldl' addCompactCoin (CompactCoin 0)

-- | /Warning/ - Be careful about integer overflow.
-- Amount to be subtracted must be smaller or equal to the value that is being adjusted.
-- This function does not protect against this.
subtractCompactCoin ::
  -- | Amount to be subtracted
  CompactForm Coin ->
  -- | Value from which it will be subtracted
  CompactForm Coin ->
  CompactForm Coin
subtractCompactCoin (CompactCoin amount) (CompactCoin source) =
  CompactCoin $ subtract amount source

newtype CoinPerByte = CoinPerByte {unCoinPerByte :: CompactForm Coin}
  deriving stock (Eq, Ord)
  deriving newtype (EncCBOR, DecCBOR, ToJSON, FromJSON, NFData, NoThunks, Show)

-- ================================

decodePositiveCoin :: String -> Decoder s Coin
decodePositiveCoin errorMessage = do
  n <- decodeWord64
  if n == 0
    then fail $ errorMessage ++ ": Expected a positive Coin. Got 0 (zero)."
    else pure $ Coin (toInteger n)

instance Uniform Coin where
  uniformM g = fromCompact <$> uniformM g

instance Uniform (CompactForm Coin) where
  uniformM g = CompactCoin <$> uniformM g

instance UniformRange Coin where
  uniformRM (l, h) g = fromCompact <$> uniformRM (compactCoinOrError l, compactCoinOrError h) g

instance UniformRange (CompactForm Coin) where
  uniformRM (CompactCoin l, CompactCoin h) g = CompactCoin <$> uniformRM (l, h) g

instance HasZero Coin where
  isZero = (== Coin 0)

toCompactCoinNonZero :: NonZero Coin -> Maybe (NonZero (CompactForm Coin))
toCompactCoinNonZero = fmap unsafeNonZero . toCompact . unNonZero

fromCompactCoinNonZero :: NonZero (CompactForm Coin) -> NonZero Coin
fromCompactCoinNonZero = unsafeNonZero . fromCompact . unNonZero

unCoinNonZero :: NonZero Coin -> NonZero Integer
unCoinNonZero = unsafeNonZero . unCoin . unNonZero

toCoinNonZero :: Integral a => NonZero a -> NonZero Coin
toCoinNonZero = unsafeNonZero . Coin . toInteger . unNonZero

compactCoinNonZero :: NonZero Word64 -> NonZero (CompactForm Coin)
compactCoinNonZero = unsafeNonZero . CompactCoin . unNonZero

partialCompactCoinL :: HasCallStack => Lens' (CompactForm Coin) Coin
partialCompactCoinL = lens fromCompact $ const compactCoinOrError

coinPerByteL :: Lens' CoinPerByte (CompactForm Coin)
coinPerByteL = lens unCoinPerByte $ const CoinPerByte

coinPerByteFL :: Functor f => Lens' (f CoinPerByte) (f (CompactForm Coin))
coinPerByteFL = lens (fmap unCoinPerByte) $ const (fmap CoinPerByte)

hkdPartialCompactCoinL ::
  forall f. (HasCallStack, HKDFunctor f) => Lens' (HKD f (CompactForm Coin)) (HKD f Coin)
hkdPartialCompactCoinL = lens (hkdMap (Proxy @f) (fromCompact @Coin)) (\_compact -> hkdMap (Proxy @f) compactCoinOrError)

hkdCoinPerByteL :: forall f. HKDFunctor f => Lens' (HKD f CoinPerByte) (HKD f (CompactForm Coin))
hkdCoinPerByteL = lens (hkdMap (Proxy @f) unCoinPerByte) (\_cpb -> hkdMap (Proxy @f) CoinPerByte)

knownNonZeroCoin ::
  forall (n :: Nat).
  (KnownNat n, 1 <= n) =>
  NonZero Coin
knownNonZeroCoin = toCoinNonZero (knownNonZero @n)

knownNonZeroCompactCoin ::
  forall (n :: Nat).
  (KnownNat n, 1 <= n, WithinBounds n Word64) =>
  NonZero (CompactForm Coin)
knownNonZeroCompactCoin = compactCoinNonZero (knownNonZeroBounded @n)

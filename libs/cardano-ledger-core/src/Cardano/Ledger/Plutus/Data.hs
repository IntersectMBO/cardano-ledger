{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE EmptyDataDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}

module Cardano.Ledger.Plutus.Data (
  PlutusData (..),
  Data (Data, MkData),
  unData,
  DataHash,
  upgradeData,
  hashData,
  getPlutusData,
  dataHashSize,
  BinaryData,
  hashBinaryData,
  makeBinaryData,
  binaryDataToData,
  dataToBinaryData,
  Datum (..),
  mkInlineDatum,
  mkHashedDatum,
  datumDataHash,
  translateDatum,
  binaryDataToPlutusData,
  binaryDataToBuiltinData,
  resetBinaryData,
) where

import Cardano.Base.Bytes (
  byteArrayFromByteString,
  byteArrayToLazyByteString,
 )
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Binary (
  Annotator,
  DecCBOR (..),
  EncCBOR (..),
  ToCBOR (..),
  decodeFullAnnotator,
  decodeNestedCborBytes,
  encodeTag,
  fromPlainDecoder,
  fromPlainEncoding,
  ifDecoderVersionAtLeast,
  natVersion,
 )
import Cardano.Ledger.Binary.Coders
import Cardano.Ledger.Core
import Cardano.Ledger.MemoBytes (
  Mem,
  MemoBytes (..),
  MemoHashIndex,
  Memoized (RawType),
  getMemoRawType,
  getMemoSafeHash,
  mkMemoizedEra,
 )
import Cardano.Ledger.MemoBytes.Internal (mkMemoBytesByteArray)
import qualified Codec.Serialise as Cborg (Serialise (..))
import Control.Applicative (asum, (<|>))
import Control.DeepSeq (NFData)
import Control.Monad ((<$!>))
import Control.Monad.Trans.Fail (runFail)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (Null), object, withObject, (.:), (.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser)
import Data.Array.Byte (ByteArray)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as BS16
import qualified Data.ByteString.Lazy as BSL
import Data.Coerce (coerce)
import Data.MemPack
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Text.Encoding as Text (decodeUtf8)
import Data.Typeable (Typeable)
import GHC.Generics (Generic)
import NoThunks.Class (AllowThunksIn (..), NoThunks (..))
import PlutusLedgerApi.Common (BuiltinData, dataToBuiltinData)
import qualified PlutusLedgerApi.V1 as PV1

-- ============================================================================
-- the newtype Data is a wrapper around the type that Plutus expects as data.
-- The newtype will memoize the serialized bytes.

-- | This is a wrapper with a phantom era for PV1.Data, since we need
-- something with kind (* -> *) for MemoBytes
newtype PlutusData era = PlutusData PV1.Data
  deriving newtype (Eq, Ord, Generic, Show, NFData, NoThunks, Cborg.Serialise)

instance EncCBOR (PlutusData era) where
  encCBOR (PlutusData d) = fromPlainEncoding $ Cborg.encode d

instance Typeable era => DecCBOR (Annotator (PlutusData era)) where
  decCBOR = pure <$> fromPlainDecoder Cborg.decode

instance ToJSON (PlutusData era) where
  toJSON (PlutusData d) = plutusDataToJson d

instance FromJSON (PlutusData era) where
  parseJSON v = PlutusData <$> plutusDataFromJson v

newtype Data era = MkData (MemoBytes (PlutusData era))
  deriving (Eq, Ord, Generic)
  deriving newtype (SafeToHash, ToCBOR, NFData)

-- | Encodes memoized bytes created upon construction.
instance Typeable era => EncCBOR (Data era)

instance Memoized (Data era) where
  type RawType (Data era) = PlutusData era

deriving via
  Mem (PlutusData era)
  instance
    Era era =>
    DecCBOR (Annotator (Data era))

deriving instance Show (Data era)

type instance MemoHashIndex (PlutusData era) = EraIndependentData

instance HashAnnotated (Data era) EraIndependentData where
  hashAnnotated = getMemoSafeHash

instance Typeable era => NoThunks (Data era)

instance ToJSON (Data era) where
  toJSON = toJSON . getMemoRawType

instance Era era => FromJSON (Data era) where
  parseJSON v = mkMemoizedEra @era <$> parseJSON v

plutusDataToJson :: PV1.Data -> Aeson.Value
plutusDataToJson = \case
  PV1.Constr n fields ->
    object ["constructor" .= n, "fields" .= map plutusDataToJson fields]
  PV1.Map kvs ->
    object
      [ "map"
          .= [ object ["k" .= plutusDataToJson k, "v" .= plutusDataToJson v]
             | (k, v) <- kvs
             ]
      ]
  PV1.List elems ->
    object ["list" .= map plutusDataToJson elems]
  PV1.I n ->
    object ["int" .= n]
  PV1.B bs ->
    object ["bytes" .= Text.decodeUtf8 (BS16.encode bs)]

plutusDataFromJson :: Aeson.Value -> Parser PV1.Data
plutusDataFromJson = withObject "Data" $ \o ->
  asum
    [ do
        !n <- o .: "constructor"
        !fields <- o .: "fields" >>= mapM plutusDataFromJson
        pure $ PV1.Constr n fields
    , do
        !kvs <-
          o .: "map"
            >>= mapM
              ( withObject "MapEntry" $ \kv -> do
                  !k <- kv .: "k" >>= plutusDataFromJson
                  !v <- kv .: "v" >>= plutusDataFromJson
                  pure (k, v)
              )
        pure $ PV1.Map kvs
    , PV1.List <$!> (o .: "list" >>= mapM plutusDataFromJson)
    , PV1.I <$!> o .: "int"
    , PV1.B <$!> (o .: "bytes" >>= parsePlutusByteStringData)
    ]
  where
    parsePlutusByteStringData t = case BS16.decode (encodeUtf8 t) of
      Left e -> fail $ "bytes: invalid hex: " <> e
      Right bs -> pure bs

pattern Data :: forall era. Era era => PV1.Data -> Data era
pattern Data p <- (getMemoRawType -> PlutusData p)
  where
    Data p = mkMemoizedEra @era $ PlutusData p

{-# COMPLETE Data #-}

unData :: Data era -> PV1.Data
unData eraData =
  case getMemoRawType eraData of
    PlutusData plutusData -> plutusData

-- | Upgrade 'Data' from one era to another. While the underlying data will
-- remain the same, the memoised serialisation may change to reflect the
-- versioned serialisation of the new era.
upgradeData :: (Era era1, Era era2) => Data era1 -> Data era2
upgradeData (Data d) = Data d

getPlutusData :: Data era -> PV1.Data
getPlutusData (getMemoRawType -> PlutusData d) = d

-- | Inlined data must be stored in the most compact form because it contributes
-- to the memory overhead of the ledger state. Constructor is intentionally not
-- exported, in order to prevent invalid creation of data from arbitrary binary
-- data. Use `makeBinaryData` for smart construction.
data BinaryData era = BinaryData
  { bdByteArray :: !ByteArray
  , bdPlutusData :: PlutusData era
  -- ^ Decoded version of Data. Lazy on purpose
  , bdPlutusBuiltinData :: BuiltinData
  -- ^ Decoded and converted version of Data, suitable for passing in plutus context. Lazy on purpose
  }
  deriving (Show, Generic)

binaryDataToPlutusData :: BinaryData era -> PlutusData era
binaryDataToPlutusData = bdPlutusData

binaryDataToBuiltinData :: BinaryData era -> BuiltinData
binaryDataToBuiltinData = bdPlutusBuiltinData

instance Eq (BinaryData era) where
  BinaryData ba1 _ _ == BinaryData ba2 _ _ = ba1 == ba2

instance Ord (BinaryData era) where
  compare (BinaryData ba1 _ _) (BinaryData ba2 _ _) = compare ba1 ba2

deriving via
  AllowThunksIn '["bdPlutusData", "bdPlutusBuiltinData"] (BinaryData era)
  instance
    Typeable era => NoThunks (BinaryData era)

instance SafeToHash (BinaryData era) where
  originalByteArray = bdByteArray
  originalBytesSize = originalBytesSize . bdByteArray

instance HashAnnotated (BinaryData era) EraIndependentData

instance Era era => MemPack (BinaryData era) where
  packedByteCount = packedByteCount . bdByteArray
  {-# INLINE packedByteCount #-}
  packM = packM . bdByteArray
  {-# INLINE packM #-}
  unpackM = unsafeMakeBinaryData <$> unpackM
  {-# INLINE unpackM #-}

instance EncCBOR (BinaryData era) where
  encCBOR (BinaryData ba _ _) = encodeTag 24 <> encCBOR ba

instance Era era => DecCBOR (BinaryData era) where
  decCBOR = do
    pd :: BinaryData era <- makeBinaryDataFromByteStringM =<< decodeNestedCborBytes
    pure $! unsafeMakeBinaryData (bdByteArray pd)

-- | Construct `BinaryData` from a buffer of bytes, while ensuring that it can be later
-- safely converted to `Data` with `binaryDataToData`
makeBinaryData :: Era era => ByteArray -> Either String (BinaryData era)
makeBinaryData = runFail . makeBinaryDataM

unsafeMakeBinaryData :: forall era. Era era => ByteArray -> BinaryData era
unsafeMakeBinaryData ba =
  BinaryData
    { bdByteArray = ba
    , bdPlutusData = plutusData
    , bdPlutusBuiltinData = dataToBuiltinData d
    }
  where
    plutusData@(PlutusData d) =
      either (error . show) id $
        decodeFullAnnotator (eraProtVerLow @era) "PlutusData" decCBOR (byteArrayToLazyByteString ba)

makeBinaryDataM :: forall era m. (MonadFail m, Era era) => ByteArray -> m (BinaryData era)
makeBinaryDataM ba = do
  plutusData@(PlutusData d) <-
    either (fail . show) pure $
      decodeFullAnnotator (eraProtVerLow @era) "PlutusData" decCBOR (byteArrayToLazyByteString ba)
  pure $
    BinaryData
      { bdByteArray = ba
      , bdPlutusData = plutusData
      , bdPlutusBuiltinData = dataToBuiltinData d
      }

makeBinaryDataFromByteStringM ::
  forall era m. (MonadFail m, Era era) => BS.ByteString -> m (BinaryData era)
makeBinaryDataFromByteStringM bs = do
  let ba = byteArrayFromByteString bs
  plutusData@(PlutusData d) <-
    either (fail . show) pure $
      decodeFullAnnotator (eraProtVerLow @era) "PlutusData" decCBOR (BSL.fromStrict bs)
  pure $
    BinaryData
      { bdByteArray = ba
      , bdPlutusData = plutusData
      , bdPlutusBuiltinData = dataToBuiltinData d
      }

-- | It is safe to convert `BinaryData` to `Data` because the only way to
-- construct `BinaryData` is through the smart constructor `makeBinaryData` that
-- takes care of validation.
binaryDataToData :: BinaryData era -> Data era
binaryDataToData binaryData =
  MkData (mkMemoBytesByteArray (bdPlutusData binaryData) (bdByteArray binaryData))

dataToBinaryData :: Data era -> BinaryData era
dataToBinaryData (MkData (Memo pd@(PlutusData d) ba)) = BinaryData ba pd (dataToBuiltinData d)

hashBinaryData :: BinaryData era -> DataHash
hashBinaryData = hashAnnotated

-- | Drop the decoded `Data` that may have been cached in `BinaryData`. The result shares
-- the bytes with the original, but its decoded fields are fresh thunks, so forcing them
-- never forces anything in the original. This lets a transaction decode a datum once
-- without the decoded value staying behind in the UTxO.
--
-- This is safe because the bytes were already validated when the original was constructed.
resetBinaryData :: Era era => BinaryData era -> BinaryData era
resetBinaryData = unsafeMakeBinaryData . bdByteArray
-- Not inlined, so GHC can't common up the result with an original that was built from the
-- same bytes in the same scope, which would bring the shared cache back.
{-# NOINLINE resetBinaryData #-}

-- =============================================================================

hashData :: Data era -> DataHash
hashData = hashAnnotated

-- Size of the datum hash attached to the output (could be Nothing)
dataHashSize :: StrictMaybe DataHash -> Integer
dataHashSize SNothing = 0
dataHashSize (SJust _) = 10

-- ============================================================================
-- Datum

-- | Datum can be described by a either a data hash or binary data, but not
-- both. It can also be neither one of them.
data Datum era
  = NoDatum
  | DatumHash !DataHash
  | Datum !(BinaryData era)
  deriving (Eq, Generic, NoThunks, Ord, Show)

instance Era era => MemPack (Datum era) where
  packedByteCount = \case
    NoDatum -> packedTagByteCount
    DatumHash dataHash -> packedTagByteCount + packedByteCount dataHash
    Datum binaryData -> packedTagByteCount + packedByteCount binaryData
  {-# INLINE packedByteCount #-}
  packM = \case
    NoDatum -> packTagM 0
    DatumHash dataHash -> packTagM 1 >> packM dataHash
    Datum binaryData -> packTagM 2 >> packM binaryData
  {-# INLINE packM #-}
  unpackM =
    unpackM >>= \case
      0 -> pure NoDatum
      1 -> DatumHash <$> unpackM
      2 -> Datum <$> unpackM
      n -> unknownTagM @(Datum era) n
  {-# INLINE unpackM #-}

instance Era era => EncCBOR (Datum era) where
  encCBOR d = encode $ case d of
    DatumHash dh -> Sum DatumHash 0 !> To dh
    Datum d' -> Sum Datum 1 !> To d'
    NoDatum -> OmitC NoDatum

instance Era era => DecCBOR (Datum era) where
  decCBOR =
    ifDecoderVersionAtLeast (natVersion @12) decodeDatumPv12 $
      decode (Summands "Datum" decodeDatum)
    where
      decodeDatum 0 = SumD DatumHash <! From
      decodeDatum 1 = SumD Datum <! From
      decodeDatum k = Invalid k
      decodeDatumPv12 = decodeRecordSum "Datum" $ \case
        0 -> do
          dh <- decCBOR
          pure (2, DatumHash dh)
        1 -> do
          d <- decCBOR
          pure (2, Datum d)
        k -> invalidKey k

instance Era era => ToJSON (Datum era) where
  toJSON NoDatum = Null
  toJSON (DatumHash dh) = object ["datumhash" .= dh]
  toJSON (Datum bd) = object ["datum" .= binaryDataToData @era bd]

instance Era era => FromJSON (Datum era) where
  parseJSON Null = pure NoDatum
  parseJSON v =
    withObject "DatumHash" (\o -> DatumHash <$> o .: "datumhash") v
      <|> withObject "Datum" (\o -> Datum . dataToBinaryData <$> o .: "datum") v

mkInlineDatum :: forall era. Era era => PV1.Data -> Datum era
mkInlineDatum = Datum . dataToBinaryData . Data @era

mkHashedDatum :: forall era. Era era => PV1.Data -> Datum era
mkHashedDatum = DatumHash . hashData . Data @era

-- | Get the Hash of the datum.
datumDataHash :: Datum era -> StrictMaybe DataHash
datumDataHash = \case
  NoDatum -> SNothing
  DatumHash dh -> SJust dh
  Datum bd -> SJust (hashBinaryData bd)

translateDatum ::
  Datum era1 ->
  Datum era2
translateDatum = \case
  NoDatum -> NoDatum
  DatumHash dh -> DatumHash dh
  Datum bd -> Datum (coerce bd)

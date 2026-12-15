{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

module Cardano.Ledger.Mary.Value (
  PolicyID (..),
  AssetName,
  mkAssetName,
  assetNameToByteArray,
  assetNameToByteString,
  MaryValue (MaryValue),
  MultiAsset (MultiAsset),
  insertMultiAsset,
  lookupMultiAsset,
  multiAssetFromList,
  policies,
  mapMaybeMultiAsset,
  filterMultiAsset,
  representationSize,
  flattenMultiAsset,
  valueFromList,
  CompactValue (..),
  CompactForm (CompactValue),
  isMultiAssetSmallEnough,
  assetNameToTextAsHex,
  MaryValueInternal,
  -- Constructor for this internal type is only exported for the sake of constrained-generators
  MultiAssetInternal (..),
) where

import Cardano.Base.Bytes (
  byteArrayFromByteString,
  byteArrayToByteString,
 )
import qualified Cardano.Crypto.Hash.Class as Hash
import Cardano.Ledger.BaseTypes (Inject (..), KeyValuePairs (..), ToKeyValuePairs (..))
import Cardano.Ledger.Binary (
  DecCBOR (..),
  Decoder,
  EncCBOR (..),
  TokenType (..),
  decodeInteger,
  decodeMap,
  decodeRecordNamed,
  decodeWord64,
  ifDecoderVersionAtLeast,
  peekTokenType,
 )
import Cardano.Ledger.Binary.Coders (
  Decode (D, RecD),
  Encode (Rec, To),
  decode,
  encode,
  (!>),
  (<!),
 )
import Cardano.Ledger.Binary.Version (natVersion)
import Cardano.Ledger.Coin (Coin (..), CompactForm (..))
import Cardano.Ledger.Compactible (Compactible (..))
import Cardano.Ledger.Core
import Cardano.Ledger.Val (Val (..))
import Control.DeepSeq (NFData (..), deepseq, rwhnf)
import Control.Exception (Exception, handle, throwIO)
import Control.Monad (guard, unless, when)
import Control.Monad.ST
import Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO)
import Data.Aeson (FromJSON, FromJSONKey (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (ToJSONKey (..), toJSONKeyText)
import Data.Bits
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as BS16
import Data.CanonicalMaps (
  canonicalMap,
  canonicalMapUnion,
 )
import qualified Data.CanonicalMaps as CM
import Data.Foldable (foldMap')
import Data.Group (Abelian, Group (..))
import Data.Int (Int64)
import Data.Map (Map)
import Data.Map.Internal (link, link2)
import Data.Map.Strict (assocs)
import qualified Data.Map.Strict as Map
import Data.MapExtras (
  replicateDistinctDescM,
  traverseDescWithKey_,
 )
import Data.MemPack
import Data.MemPack.Buffer
import Data.Monoid (Sum (..))
import qualified Data.Primitive.ByteArray as BA
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Typeable
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Exts
import GHC.Generics (Generic)
import NoThunks.Class (NoThunks (..), OnlyCheckWhnfNamed (..))
import Prelude hiding (lookup)

-- | Asset Name
newtype AssetName = AssetName {assetNameBytes :: BA.ByteArray}
  deriving newtype
    ( Eq
    , EncCBOR
    , NoThunks
    , NFData
    )

-- | Lexicographic ordering of the bytes. Both the serialization of `MultiAsset` and the layout of
-- `CompactValue` depend on it.
instance Ord AssetName where
  compare (AssetName ba1) (AssetName ba2) =
    -- Note that `Ord` instance for `BA.ByteArray` compares the lengths
    -- first, therefore it cannot be used here.
    compare (byteArrayToShortByteString ba1) (byteArrayToShortByteString ba2)

instance Show AssetName where
  show = show . assetNameToBytesAsHex

-- | Construct `AssetName`. Fails for input larger than 32 bytes
mkAssetName :: MonadFail m => BA.ByteArray -> m AssetName
mkAssetName ba = do
  when (BA.sizeofByteArray ba > 32) $ do
    fail $ "AssetName exceeds 32 bytes: " <> show (BS16.encode $ byteArrayToByteString ba)
  pure $ AssetName ba

assetNameToByteArray :: AssetName -> BA.ByteArray
assetNameToByteArray = assetNameBytes

assetNameToByteString :: AssetName -> BS.ByteString
assetNameToByteString = byteArrayToByteString . assetNameBytes

assetNameToBytesAsHex :: AssetName -> BS.ByteString
assetNameToBytesAsHex = BS16.encode . assetNameToByteString

assetNameToTextAsHex :: AssetName -> Text
assetNameToTextAsHex = decodeLatin1 . assetNameToBytesAsHex

assetNameFromText :: MonadFail m => Text -> m AssetName
assetNameFromText t =
  either fail (mkAssetName . byteArrayFromByteString) $ BS16.decode (encodeUtf8 t)

instance DecCBOR AssetName where
  decCBOR = decCBOR >>= mkAssetName

-- | Policy ID
newtype PolicyID = PolicyID {policyID :: ScriptHash}
  deriving
    ( Show
    , Eq
    , Ord
    , Generic
    , NoThunks
    , NFData
    , EncCBOR
    , DecCBOR
    , ToJSON
    , FromJSON
    , ToJSONKey
    , FromJSONKey
    )

-- GNTD doesn't add INLINE pragmas, so we have to define this instance manually
instance MemPack PolicyID where
  sizedPackM (PolicyID (ScriptHash pid)) = sizedPackM (Hash.hashToPackedBytes pid)
  {-# INLINE sizedPackM #-}
  unpackM = PolicyID . ScriptHash . Hash.hashFromPackedBytes <$> unpackM
  {-# INLINE unpackM #-}

-- | The MultiAssets map
--
-- Note that the `Ord` instance isn't semantically meaningful and is used only
-- to satisfy constraints on Haskell containers such as `Set` and `Map`.
-- Do not use it for any purpose that would directly affect chain behavior.
newtype MultiAsset = MkMultiAsset {unMultiAsset :: MultiAssetInternal Integer}
  deriving newtype
    (Eq, Ord, Show, FromJSON, ToJSON, EncCBOR, NFData, NoThunks, Semigroup, Monoid, Group)
  deriving (Generic)

-- GNTD doesn't add INLINE pragmas, so we have to define this instance manually
instance MemPack MultiAsset where
  sizedPackM (MkMultiAsset mai) = sizedPackM mai
  {-# INLINE sizedPackM #-}
  unpackM = MkMultiAsset <$> unpackM
  {-# INLINE unpackM #-}

pattern MultiAsset :: Map PolicyID (Map AssetName Integer) -> MultiAsset
pattern MultiAsset m = MkMultiAsset (MultiAssetInternal m)
{-# INLINE MultiAsset #-}

{-# COMPLETE MultiAsset #-}

newtype MultiAssetInternal a = MultiAssetInternal (Map PolicyID (Map AssetName a))
  deriving (Ord, Show, Generic, FromJSON, ToJSON, EncCBOR)

instance (CM.CanonicalZero a, Eq a) => Eq (MultiAssetInternal a) where
  MultiAssetInternal x == MultiAssetInternal y = CM.pointwise (CM.pointwise (==)) x y

instance NFData a => NFData (MultiAssetInternal a) where
  rnf (MultiAssetInternal m) = rnf m

instance NoThunks a => NoThunks (MultiAssetInternal a)

instance (CM.CanonicalZero a, Num a) => Semigroup (MultiAssetInternal a) where
  MultiAssetInternal m1 <> MultiAssetInternal m2 =
    MultiAssetInternal (canonicalMapUnion (canonicalMapUnion (+)) m1 m2)

instance (CM.CanonicalZero a, Num a) => Monoid (MultiAssetInternal a) where
  mempty = MultiAssetInternal mempty

instance Group (MultiAssetInternal Integer) where
  invert (MultiAssetInternal m) =
    MultiAssetInternal (canonicalMap (canonicalMap ((-1 :: Integer) *)) m)

-- | Decoder for the `mintTxBodyL` field.
instance DecCBOR MultiAsset where
  decCBOR = MkMultiAsset <$> decodeMultiAssetInternal decodeIntegerBounded64

-- | The Value representing MultiAssets
--
-- Note that the `Ord` instance isn't semantically meaningful and is used only
-- to satisfy constraints on Haskell containers such as `Set` and `Map`.
-- Do not use it for any purpose that would directly affect chain behavior.
newtype MaryValue = MkMaryValue {unMaryValue :: MaryValueInternal Integer}
  deriving newtype (Show, Ord, Eq, NoThunks)
  deriving (Generic)
  deriving (ToJSON) via KeyValuePairs MaryValue

pattern MaryValue :: Coin -> MultiAsset -> MaryValue
pattern MaryValue c ma <-
  ((\(MkMaryValue (MaryValueInternal ci mai)) -> (Coin ci, MkMultiAsset mai)) -> (c, ma))
  where
    MaryValue (Coin ci) (MkMultiAsset mai) = MkMaryValue (MaryValueInternal ci mai)
{-# INLINE MaryValue #-}

{-# COMPLETE MaryValue #-}

data MaryValueInternal a = MaryValueInternal !a !(MultiAssetInternal a)
  deriving (Show, Ord, Generic)

instance (CM.CanonicalZero a, Eq a) => Eq (MaryValueInternal a) where
  x == y = pointwiseMaryValueInternal (==) x y

pointwiseMaryValueInternal ::
  CM.CanonicalZero v =>
  (v -> v -> Bool) ->
  MaryValueInternal v ->
  MaryValueInternal v ->
  Bool
pointwiseMaryValueInternal p (MaryValueInternal c (MultiAssetInternal x)) (MaryValueInternal d (MultiAssetInternal y)) =
  p c d && CM.pointwise (CM.pointwise p) x y

instance NFData MaryValue where
  rnf (MaryValue c m) = c `deepseq` rnf m

instance NoThunks a => NoThunks (MaryValueInternal a)

instance Semigroup MaryValue where
  MaryValue c1 m1 <> MaryValue c2 m2 =
    MaryValue (c1 <> c2) (m1 <> m2)

instance Monoid MaryValue where
  mempty = MaryValue mempty mempty

instance Group MaryValue where
  invert (MaryValue c m) =
    MaryValue
      (invert c)
      (invert m)

instance Abelian MaryValue

instance Inject Coin MaryValue where
  inject c = MaryValue c (MultiAsset Map.empty)

-- ===================================================
-- Make the Val instance of MaryValue

instance Val MaryValue where
  s <×> MaryValue c (MultiAsset m) =
    MaryValue
      (s <×> c)
      (MultiAsset (canonicalMap (canonicalMap (fromIntegral s *)) m))
  isZero (MaryValue c (MultiAsset m)) = c == zero && Map.null m
  coin (MaryValue c _) = c
  modifyCoin f (MaryValue c m) = MaryValue (f c) m
  pointwise p (MaryValue (Coin c) (MultiAsset x)) (MaryValue (Coin d) (MultiAsset y)) =
    p c d && CM.pointwise (CM.pointwise p) x y

  -- returns the size, in Word64's, of the CompactValue representation of MaryValue
  size vv@(MaryValue _ (MultiAsset m))
    -- when MaryValue contains only ada
    -- !WARNING! This branch is INCORRECT in the Mary era and should ONLY be
    -- used in the Alonzo ERA.
    -- TODO - find a better way to reconcile the mistakes in Mary with what needs
    -- to be the case in Alonzo.
    | Map.null m = 2
    -- when MaryValue contains ada as well as other tokens
    -- sums up :
    -- i) adaWords : the space taken up by the ada amount
    -- ii) numberMulAssets : the space taken by number of words used to store
    --    number of non-ada assets in a value
    -- iii) the space taken up by the rest of the representation (quantities,
    --    PIDs, AssetNames, indeces)
    | otherwise =
        fromIntegral
          ( roundupBytesToWords (representationSize (snd $ gettriples vv))
              + repOverhead
          )

  isAdaOnly (MaryValue _ (MultiAsset m)) = Map.null m

  isAdaOnlyCompact = \case
    CompactValue (CompactValueAdaOnly _) -> True
    CompactValue CompactValueMultiAsset {} -> False

  coinCompact = \case
    CompactValue (CompactValueAdaOnly cc) -> cc
    CompactValue (CompactValueMultiAsset cc _) -> cc

  injectCompact = CompactValue . CompactValueAdaOnly

  modifyCompactCoin f = \case
    CompactValue (CompactValueAdaOnly cc) ->
      CompactValue (CompactValueAdaOnly (f cc))
    CompactValue (CompactValueMultiAsset cc ba) ->
      CompactValue (CompactValueMultiAsset (f cc) ba)

-- space (in Word64s) taken up by the ada amount
adaWords :: Int
adaWords = 1

-- 64 bit machine Word64 length
wordLength :: Int
wordLength = 8

-- overhead in MA compact rep
repOverhead :: Int
repOverhead = 4 + adaWords + numberMulAssets

-- number of words used to store number of MAs in a value
numberMulAssets :: Int
numberMulAssets = 1

-- converts bytes to words (rounding up)
roundupBytesToWords :: Int -> Int
roundupBytesToWords b = quot (b + wordLength - 1) wordLength

-- ==============================================================
-- CBOR

decodeMaryValueInternal ::
  (Eq a, Num a, Typeable a) => (forall t. Decoder t a) -> Decoder s (MaryValueInternal a)
decodeMaryValueInternal decodeAmount = do
  tt <- peekTokenType
  case tt of
    TypeUInt -> MaryValueInternal <$> decodeAmount <*> pure (MultiAssetInternal mempty)
    TypeUInt64 -> MaryValueInternal <$> decodeAmount <*> pure (MultiAssetInternal mempty)
    TypeListLen -> decodeMaryValueInternalPair decodeAmount
    TypeListLen64 -> decodeMaryValueInternalPair decodeAmount
    TypeListLenIndef -> decodeMaryValueInternalPair decodeAmount
    _ -> fail $ "MaryValue: expected array or int, got " ++ show tt

decodeMaryValueInternalPair ::
  (Eq a, Num a, Typeable a) => (forall t. Decoder t a) -> Decoder s (MaryValueInternal a)
decodeMaryValueInternalPair decodeAmount =
  ifDecoderVersionAtLeast (natVersion @12) decodeMaryValue' $
    decode $
      RecD MaryValueInternal
        <! D decodeAmount
        <! D (decodeMultiAssetInternal decodeAmount)
  where
    decodeMaryValue' =
      decodeRecordNamed "MaryValue" (const 2) $
        MaryValueInternal
          <$> decodeAmount
          <*> (decodeMultiAssetInternal decodeAmount)

decodeMaryValue :: Decoder s MaryValue
decodeMaryValue = do
  MaryValueInternal ci mai <- decodeMaryValueInternal (toInteger <$> decodeWord64)
  pure $ MaryValue (Coin ci) (MkMultiAsset mai)

-- | `MultiAsset` can be used in two different circumstances:
--
-- 1. In `MaryValue` while sending, where amounts must be positive.
-- 2. During minting, both negative and positive are allowed, but not zero.
--
-- In both cases MultiAsset cannot contain empty Maps or zero quantities. Pre PV12 they also cannot
-- be too big for compact representation
decodeMultiAssetInternal ::
  (Num a, Eq a) => (forall t. Decoder t a) -> Decoder s (MultiAssetInternal a)
decodeMultiAssetInternal decodeAmount = do
  ifDecoderVersionAtLeast
    (natVersion @12)
    decodeDijkstra
    $ do
      ma <-
        ifDecoderVersionAtLeast
          (natVersion @9)
          decodeConway
          decodeWithPrunning
      ma <$ unless (isMultiAssetSmallEnoughInternal ma) (fail "MultiAsset is too big to compact")
  where
    decodeConway = MultiAssetInternal <$> decodeMap decCBOR (decodeNonEmptyMap decodeNonZeroAmount)
    decodeDijkstra = MultiAssetInternal <$> decodeNonEmptyMap (decodeNonEmptyMap decodeNonZeroAmount)
    decodeWithPrunning =
      pruneZeroMultiAssetInternal . MultiAssetInternal
        <$> decodeMap decCBOR (decodeMap decCBOR decodeAmount)
    decodeNonZeroAmount = do
      amount <- decodeAmount
      amount <$ when (amount == 0) (fail "MultiAsset cannot contain zeros")
    decodeNonEmptyMap valueDecoder = do
      m <- decodeMap decCBOR valueDecoder
      m <$ when (Map.null m) (fail "Empty Assets are not allowed")

instance EncCBOR MaryValue where
  encCBOR (MaryValue c ma@(MultiAsset m)) =
    if Map.null m
      then encCBOR c
      else
        encode $
          Rec MaryValue
            !> To c
            !> To ma

instance DecCBOR MaryValue where
  decCBOR = decodeMaryValue

-- Note: we do not use `decodeInt64` from the cborg library here because the
-- implementation contains "-- TODO FIXME: overflow"
decodeIntegerBounded64 :: Decoder s Integer
decodeIntegerBounded64 = do
  tt <- peekTokenType
  case tt of
    TypeUInt -> pure ()
    TypeUInt64 -> pure ()
    TypeNInt -> pure ()
    TypeNInt64 -> pure ()
    _ -> fail "expected major type 0 or 1 when decoding mint field"
  x <- decodeInteger
  if minval <= x && x <= maxval
    then pure x
    else
      fail $
        concat
          [ "overflow when decoding mint field. min value: "
          , show minval
          , " max value: "
          , show maxval
          , " got: "
          , show x
          ]
  where
    maxval = fromIntegral (maxBound :: Int64)
    minval = fromIntegral (minBound :: Int64)

-- ========================================================================
-- JSON

instance FromJSON MaryValue where
  parseJSON = Aeson.withObject "MaryValue" $ \o ->
    MaryValue
      <$> o .: "lovelace"
      <*> o .: "policies"

instance ToKeyValuePairs MaryValue where
  toKeyValuePairs (MaryValue l ps) =
    [ "lovelace" .= l
    , "policies" .= ps
    ]

instance ToJSON AssetName where
  toJSON = Aeson.String . assetNameToTextAsHex

instance ToJSONKey AssetName where
  toJSONKey = toJSONKeyText assetNameToTextAsHex

instance FromJSON AssetName where
  parseJSON = Aeson.withText "AssetName" assetNameFromText

instance FromJSONKey AssetName where
  fromJSONKey = Aeson.FromJSONKeyTextParser assetNameFromText

-- ========================================================================
-- Compactible
-- This is used in the TxOut which stores the (CompactForm MaryValue).

instance Compactible MaryValue where
  newtype CompactForm MaryValue = CompactValue CompactValue
    deriving (Eq, Ord, Show, NoThunks, EncCBOR, DecCBOR, NFData, MemPack)
  toCompact = coerce compactMaryValue
  {-# INLINE toCompact #-}
  fromCompact = coerce uncompactMaryValue
  {-# INLINE fromCompact #-}

instance EncCBOR CompactValue where
  encCBOR = encCBOR . uncompactMaryValue

instance DecCBOR CompactValue where
  decCBOR = compactMaryValueInternal64 <$> decodeMaryValueInternal decodeWord64

data CompactValue
  = CompactValueAdaOnly {-# UNPACK #-} !(CompactForm Coin)
  | CompactValueMultiAsset
      {-# UNPACK #-} !(CompactForm Coin) -- ada
      {-# UNPACK #-} !BA.ByteArray -- packed `MultiAsset` as per `MemPack` instance
  deriving (Generic, Show, Eq, Ord)

-- | We need to manually pack/unpack `CompactForm Coin` here because its MemPack instance can't be
-- used due to the requirement of it being compatible with the first case of
-- `CompactValueAdaOnly`. In other words `MemPack` instance for `CompactForm Coin` also prefixes a
-- zero Tag for binary compatibility with `CompactValueAdaOnly` case.
instance MemPack CompactValue where
  packedByteCount = \case
    CompactValueAdaOnly c ->
      packedTagByteCount + compactCoinByteCount c
    CompactValueMultiAsset c rep -> do
      packedTagByteCount
        + compactCoinByteCount c
        + packedByteCount rep
    where
      compactCoinByteCount (CompactCoin c) = packedByteCount (VarLen c)
  {-# INLINE packedByteCount #-}
  packM = \case
    CompactValueAdaOnly c ->
      packTagM 0 >> packCompactCoinM c
    CompactValueMultiAsset c rep -> do
      packTagM 1 >> packCompactCoinM c >> packM rep
    where
      -- See note on the instance for why `MemPack` instance for `CompactForm Coin` can't be used.
      packCompactCoinM (CompactCoin c) = packM (VarLen c)
      {-# INLINE packCompactCoinM #-}
  {-# INLINE packM #-}
  unpackM = do
    unpackTagM >>= \case
      0 -> CompactValueAdaOnly <$> unpackCompactCoinM
      1 -> CompactValueMultiAsset <$> unpackCompactCoinM <*> unpackM
      n -> unknownTagM @CompactValue n
    where
      unpackCompactCoinM = CompactCoin . unVarLen <$> unpackM
      {-# INLINE unpackCompactCoinM #-}
  {-# INLINE unpackM #-}

instance NFData CompactValue where
  rnf = rwhnf

deriving via
  OnlyCheckWhnfNamed "CompactValue" CompactValue
  instance
    NoThunks CompactValue

-- | This is a historical artefact of the old compaction mechanism and will be removed, once we
-- enter Dijkstra era.
--
-- Unlike `representationSize`, this function cheaply checks whether any offset within a MultiAsset
-- compact representation is likely to overflow Word16.
--
-- compact form inequality:
--   8n (Word64) + 2n (Word16) + 2n (Word16) + 28p (policy ids) + sum of lengths of unique asset names <= 65535
-- maximum size for the asset name is 32 bytes, so:
-- 8n + 2n + 2n + 28p + 32n <= 65535
-- where: n = total number of assets, p = number of unique policy ids
isMultiAssetSmallEnough :: MultiAsset -> Bool
isMultiAssetSmallEnough (MkMultiAsset ma) = isMultiAssetSmallEnoughInternal ma

isMultiAssetSmallEnoughInternal :: MultiAssetInternal a -> Bool
isMultiAssetSmallEnoughInternal (MultiAssetInternal ma) =
  44 * getSum (foldMap' (Sum . length) ma) + 28 * length ma <= 65535

compactMaryValue :: MaryValue -> Maybe CompactValue
compactMaryValue (MaryValue c ma@(MultiAsset m))
  | Map.null m = CompactValueAdaOnly <$> toCompact c
  | otherwise = do
      cc <- toCompact c
      runST $
        handleST (\_ -> pure Nothing) $
          case sizedPackM ma of
            (# byteCount, packerM #) ->
              Just . CompactValueMultiAsset cc
                <$> ( BA.unsafeFreezeByteArray
                        =<< packWithMutableByteArray False "MultiAsset" byteCount packerM
                    )
{-# INLINE compactMaryValue #-}

compactMaryValueInternal64 :: MaryValueInternal Word64 -> CompactValue
compactMaryValueInternal64 (MaryValueInternal cc64 ma@(MultiAssetInternal m))
  | Map.null m = CompactValueAdaOnly (CompactCoin cc64)
  | otherwise = CompactValueMultiAsset (CompactCoin cc64) $ pack ma
{-# INLINE compactMaryValueInternal64 #-}

uncompactMaryValue :: CompactValue -> MaryValue
uncompactMaryValue = \case
  CompactValueAdaOnly c -> MaryValue (fromCompact c) (MultiAsset Map.empty)
  CompactValueMultiAsset c ba -> MaryValue (fromCompact c) (unpackError ba)
{-# INLINE uncompactMaryValue #-}

representationSize ::
  [(PolicyID, AssetName, Integer)] ->
  Int
representationSize xs = abcRegionSize + pidBlockSize + anameBlockSize
  where
    len = length xs
    abcRegionSize = len * 12

    numPids = Set.size . Set.fromList $ (\(pid, _, _) -> pid) <$> xs
    pidSize = fromIntegral (Hash.hashSize (Proxy :: Proxy ADDRHASH))
    pidBlockSize = numPids * pidSize

    assetNames = Set.fromList $ (\(_, an, _) -> an) <$> xs
    anameBlockSize =
      getSum $ foldMap' (Sum . BA.sizeofByteArray . assetNameBytes) assetNames

-- ========================================================================
-- Operations on Values

-- | Extract the set of policies in the Value.
--
--   This function is equivalent to computing the support of the value in the
--   spec.
policies :: MultiAsset -> Set PolicyID
policies (MultiAsset m) = Map.keysSet m

lookupMultiAsset :: PolicyID -> AssetName -> MaryValue -> Integer
lookupMultiAsset pid aid (MaryValue _ (MultiAsset m)) =
  case Map.lookup pid m of
    Nothing -> 0
    Just m2 -> Map.findWithDefault 0 aid m2

-- | insertMultiAsset comb policy asset n v,
--   if comb = \ old new -> old, the integer in the MultiAsset is prefered over n
--   if comb = \ old new -> new, then n is prefered over the integer in the MultiAsset
--   if (comb old new) == 0, then that value should not be stored in the MultiAsset
insertMultiAsset ::
  (Integer -> Integer -> Integer) ->
  PolicyID ->
  AssetName ->
  Integer ->
  MultiAsset ->
  MultiAsset
insertMultiAsset combine pid aid new (MultiAsset m1) =
  case Map.splitLookup pid m1 of
    (l1, Just m2, l2) ->
      case Map.splitLookup aid m2 of
        (v1, Just old, v2) ->
          if n == 0
            then
              let m3 = link2 v1 v2
               in if Map.null m3
                    then MultiAsset (link2 l1 l2)
                    else MultiAsset (link pid m3 l1 l2)
            else MultiAsset (link pid (link aid n v1 v2) l1 l2)
          where
            n = combine old new
        (_, Nothing, _) ->
          MultiAsset
            ( link
                pid
                ( if new == 0
                    then m2
                    else Map.insert aid new m2
                )
                l1
                l2
            )
    (l1, Nothing, l2) ->
      MultiAsset
        ( if new == 0
            then link2 l1 l2
            else link pid (Map.singleton aid new) l1 l2
        )

-- ========================================================

-- | Remove all assets with that have zero amount specified
pruneZeroMultiAssetInternal :: (Num a, Eq a) => MultiAssetInternal a -> MultiAssetInternal a
pruneZeroMultiAssetInternal = filterMultiAssetInternal (\_ _ -> (/= 0))

-- | Filter multi assets. Canonical form is preserved.
filterMultiAssetInternal ::
  -- | Predicate that needs to return `True` whenever an asset should be retained.
  (PolicyID -> AssetName -> a -> Bool) ->
  MultiAssetInternal a ->
  MultiAssetInternal a
filterMultiAssetInternal f (MultiAssetInternal ma) =
  MultiAssetInternal $ Map.mapMaybeWithKey modifyAsset ma
  where
    modifyAsset policyId assetMap = do
      let newAssetMap = Map.filterWithKey (f policyId) assetMap
      guard (not (null newAssetMap))
      Just newAssetMap

-- | Filter multi assets. Canonical form is preserved.
filterMultiAsset ::
  -- | Predicate that needs to return `True` whenever an asset should be retained.
  (PolicyID -> AssetName -> Integer -> Bool) ->
  MultiAsset ->
  MultiAsset
filterMultiAsset f (MkMultiAsset ma) = MkMultiAsset $ filterMultiAssetInternal f ma

-- | Map a function over each multi asset value while optionally filtering values
-- out. Canonical form is preserved.
mapMaybeMultiAsset ::
  (PolicyID -> AssetName -> Integer -> Maybe Integer) ->
  MultiAsset ->
  MultiAsset
mapMaybeMultiAsset f (MultiAsset ma) =
  MultiAsset $ Map.mapMaybeWithKey modifyAsset ma
  where
    modifyAsset policyId assetMap = do
      let newAssetMap = Map.mapMaybeWithKey (modifyValue policyId) assetMap
      guard (not (null newAssetMap))
      Just newAssetMap
    modifyValue policyId assetName assetValue = do
      newAssetValue <- f policyId assetName assetValue
      guard (newAssetValue /= 0)
      Just newAssetValue

-- | Rather than using prune to remove 0 assets, when can avoid adding them in the
--   first place by using valueFromList to construct a MultiAsset
multiAssetFromList :: [(PolicyID, AssetName, Integer)] -> MultiAsset
multiAssetFromList = foldr (\(p, n, i) ans -> insertMultiAsset (+) p n i ans) mempty

valueFromList :: Coin -> [(PolicyID, AssetName, Integer)] -> MaryValue
valueFromList ada triples = MaryValue ada (multiAssetFromList triples)

-- | Turn the nested 'MaryValue' map-of-maps representation into a flat sequence
-- of policyID, asset name and quantity, plus separately the ada quantity.
gettriples :: MaryValue -> (Coin, [(PolicyID, AssetName, Integer)])
gettriples (MaryValue c ma) = (c, flattenMultiAsset ma)

flattenMultiAsset :: MultiAsset -> [(PolicyID, AssetName, Integer)]
flattenMultiAsset (MultiAsset m) =
  [ (policyId, aname, amount)
  | (policyId, m2) <- assocs m
  , (aname, amount) <- assocs m2
  ]

instance MemPack MaryValue where
  sizedPackM (MaryValue (Coin c) ma@(MultiAsset m))
    | Map.null m =
        (#
          packedTagByteCount + coinByteCount
          , packTagM 0 >> packM (VarLen (fromIntegral @Integer @Word64 c))
        #)
    | otherwise =
        (#
          packedTagByteCount
            + coinByteCount
            + packedByteCount (Length byteCountMultiAsset)
            + byteCountMultiAsset
          , packTagM 1
              >> packM (VarLen (fromIntegral @Integer @Word64 c))
              >> packM (Length byteCountMultiAsset)
              >> packM ma
        #)
    where
      byteCountMultiAsset = packedByteCount ma
      coinByteCount = packedByteCount (VarLen (fromIntegral @Integer @Word64 c))
  {-# INLINE sizedPackM #-}
  unpackM =
    unpackTagM >>= \case
      0 -> do
        VarLen c <- unpackM
        pure $ MaryValue (Coin (toInteger @Word64 c)) mempty
      1 -> do
        VarLen c <- unpackM
        Length _ <- unpackM -- This is only for sake of compatibility with CompactValue
        ma <- unpackM
        pure $ MaryValue (Coin (toInteger @Word64 c)) ma
      n -> unknownTagM @MaryValue n
  {-# INLINE unpackM #-}

-- | Depending on the size of the value, `sizeBucket` places it in one of the four buckets:
-- x1: 0x 0000 0000 0000 00ff - asset name header: 0bXXXXXX00
-- x2: 0x 0000 0000 0000 ffff - asset name header: 0bXXXXXX01
-- x3: 0x 0000 0000 ffff ffff - asset name header: 0bXXXXXX10
-- x4: 0x ffff ffff ffff ffff - asset name header: 0bXXXXXX11
sizeBucket :: Word64 -> a -> a -> a -> a -> a
sizeBucket value x1 x2 x3 x4 =
  let numZeros = countLeadingZeros value
   in if numZeros >= 48
        then
          if numZeros >= 56
            then x1
            else x2
        else
          if numZeros >= 32
            then x3
            else x4
{-# INLINE sizeBucket #-}

-- | MemPack format for MultiAsset:
--
-- - 1-2 bytes: number of policies
-- - per policy (stored in descending order):
--   - 28 bytes: policyID
--   - 1-2 bytes: number of asset names
--   - per asset name (stored in descending order):
--     - 1 byte: header indicating length of the asset name and the width of the upcoming quantity
--     - [0-32] bytes: number of bytes for the asset name
--     - 1-8 bytes: amount, size depends on the value
instance MemPack (MultiAssetInternal Integer) where
  packedByteCount = packedByteCountMultiAsset
  {-# INLINE packedByteCount #-}
  packM = packMultiAssetM fromIntegerST
  {-# INLINE packM #-}
  unpackM = unpackMultiAssetM toInteger
  {-# INLINE unpackM #-}

instance MemPack (MultiAssetInternal Word64) where
  packedByteCount = packedByteCountMultiAsset
  {-# INLINE packedByteCount #-}
  packM = packMultiAssetM pure
  {-# INLINE packM #-}
  unpackM = unpackMultiAssetM id
  {-# INLINE unpackM #-}

data IntegerOverflowException = IntegerOverflowException
  deriving (Eq, Show)

instance Exception IntegerOverflowException

fromIntegerST :: Integer -> ST s Word64
fromIntegerST i
  | i < 0 || i > toInteger (maxBound :: Word64) = throwST IntegerOverflowException
  | otherwise = pure $! fromInteger i
{-# INLINE fromIntegerST #-}

-- | Calculate the size of a packed version of a MultiAsset. Must not be applied to MultiAssets
-- that can hold negative values, such as the mint field.
packedByteCountMultiAsset :: forall a. Integral a => MultiAssetInternal a -> Int
packedByteCountMultiAsset (MultiAssetInternal ma) =
  packedByteCount (Length policyIdCount) + 28 * policyIdCount + totalAssetCountBytes
  where
    toAssetCountBytes (AssetName assetName) assetAmount =
      Sum $
        1 + sizeBucket (fromIntegral @a @Word64 assetAmount) 1 2 4 8 + BA.sizeofByteArray assetName
    {-# INLINE toAssetCountBytes #-}
    policyIdCount = Map.size ma
    Sum totalAssetCountBytes =
      foldMap'
        (\m -> Sum (packedByteCount (Length (Map.size m))) <> Map.foldMapWithKey toAssetCountBytes m)
        ma
{-# INLINE packedByteCountMultiAsset #-}

packMultiAssetM :: (a -> ST s Word64) -> MultiAssetInternal a -> Pack s ()
packMultiAssetM toWord64 (MultiAssetInternal ma) = do
  let
    packAsset (AssetName assetName) assetAmount = do
      assetAmount64 <- packLiftST $ toWord64 assetAmount
      let
        -- Asset name is at most 32 bytes, so its length is guaranteed to fit into 6 bits.
        !assetNameLen = fromIntegral @Int @Word8 $ BA.sizeofByteArray assetName
        -- Asset name header format is: 0bXXXXXXYY
        -- - Top most 6 bits are for the AssetName length,
        -- - while the bottom 2 bits indicate the number of bytes used for the amount:
        --   - 0b00: - 1 byte
        --   - 0b01: - 2 bytes
        --   - 0b10: - 4 bytes
        --   - 0b11: - 8 bytes
        packHeader amountSize = packM (assetNameLen `shiftL` 2 .|. amountSize)
        {-# INLINE packHeader #-}
      sizeBucket
        assetAmount64
        (packHeader 0b00 >> packM (fromIntegral @Word64 @Word8 assetAmount64))
        (packHeader 0b01 >> packM (fromIntegral @Word64 @Word16 assetAmount64))
        (packHeader 0b10 >> packM (fromIntegral @Word64 @Word32 assetAmount64))
        (packHeader 0b11 >> packM assetAmount64)
      packByteArrayM assetName
    {-# INLINE packAsset #-}
    packPolicy pid assetMap = do
      packM pid
      packM $ Length $ Map.size assetMap
      traverseDescWithKey_ packAsset assetMap
    {-# INLINE packPolicy #-}

  -- PolicyIDs
  packM $ Length $ Map.size ma
  traverseDescWithKey_ packPolicy ma
{-# INLINE packMultiAssetM #-}

unpackMultiAssetM :: Buffer b => (Word64 -> a) -> Unpack s b (MultiAssetInternal a)
unpackMultiAssetM fromWord64 = do
  Length policyIdCount <- unpackM
  ma <- replicateDistinctDescM policyIdCount $ do
    pid <- unpackM
    Length assetCount <- unpackM
    assets <-
      replicateDistinctDescM assetCount $ do
        header :: Word8 <- unpackM
        let
          !assetNameLen = fromIntegral @Word8 @Int (header `shiftR` 2)
          !width = header .&. 0b11
        assetQuantity64 <-
          if width <= 0b01
            then
              if width == 0b00
                then fromIntegral @Word8 @Word64 <$> unpackM
                else fromIntegral @Word16 @Word64 <$> unpackM
            else
              if width == 0b10
                then fromIntegral @Word32 @Word64 <$> unpackM
                else unpackM
        let !assetQuantity = fromWord64 assetQuantity64
        assetName <- unpackByteArrayM False assetNameLen
        pure (AssetName assetName, assetQuantity)
    pure (pid, assets)
  pure $ MultiAssetInternal ma
{-# INLINE unpackMultiAssetM #-}

throwST :: Exception e => e -> ST s a
throwST = unsafeIOToST . throwIO

-- | It safe to handle exceptions in ST, provided exception that is being caught is not visible to
-- the outside world (i.e. nobody else can throw it)
handleST :: (IntegerOverflowException -> ST s a) -> ST s a -> ST s a
handleST handler st =
  unsafeIOToST (handle (unsafeSTToIO . handler) (unsafeSTToIO st))
{-# INLINE handleST #-}

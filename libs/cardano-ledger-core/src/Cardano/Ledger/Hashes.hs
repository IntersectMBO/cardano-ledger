{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE UndecidableInstances #-}

module Cardano.Ledger.Hashes (
  -- * Hashing algorithms
  Hash.Hash,
  Hash.HashAlgorithm,
  HASH,
  ADDRHASH,

  -- * Era-independent hash type identifiers.

  -- | Various identifiers in the ledger are hashes of particular structures.
  -- While the structures may change from era to era, the hash will remain the
  -- same, and we can refer to the hash of, say, a transaction, without knowing
  -- the actual transaction type. As such, we define a number of these hashes
  -- here.
  -- $eraIndep
  EraIndependentTx,
  EraIndependentTxBody,
  EraIndependentTxWits,
  EraIndependentBlockHeader,
  EraIndependentBlockHeaderBody,
  EraIndependentBlockBody,
  EraIndependentMetadata,
  EraIndependentScript,
  EraIndependentData,
  EraIndependentScriptData,
  EraIndependentTxAuxData,
  EraIndependentPParamView,
  EraIndependentScriptIntegrity,
  EraIndependentEbReferences,

  -- * Hashes

  -- ** `@DSIGN@ Verification Key Hashes
  KeyHash (..),
  KeyRole (..),
  hashKey,
  hashTxBodySignature,

  -- ** Script Hashes
  ScriptHash (..),
  DataHash,

  -- ** AuxiliaryData
  TxAuxDataHash (..),

  -- ** @VRF@ Verification Key Hashes
  KeyRoleVRF (..),
  VRFVerKeyHash (..),
  toVRFVerKeyHash,
  fromVRFVerKeyHash,

  -- ** @BLS@ Verification Key Hashes
  BlsVerKeyHash (..),

  -- ** Genesis @DSIGN@ and @VRF@ Verification Key Hashes
  GenDelegPair (..),
  GenDelegs (..),

  -- * SafeHash
  -- $SAFEHASH
  SafeHash,
  SafeToHash (..),
  originalBytesSize32,

  -- * Header Hash
  HashHeader (..),

  -- ** Creating SafeHash
  HashAnnotated,
  hashAnnotated,
  unsafeMakeSafeHash,

  -- ** Other operations
  castSafeHash,
  extractHash,
  standardHashSize,
  standardAddrHashSize,
) where

import Cardano.Base.Bytes (
  byteArrayFromByteString,
  byteArrayFromShortByteString,
  byteArrayToByteString,
 )
import qualified Cardano.Crypto.DSIGN as DSIGN
import Cardano.Crypto.Hash (hashSize)
import qualified Cardano.Crypto.Hash as Hash
import qualified Cardano.Crypto.VRF as VRF
import Cardano.Ledger.Binary (
  DecCBOR (..),
  EncCBOR (..),
  FixedSizeCodec (..),
  ToCBOR (..),
  decodeRecordNamed,
  encodeListLen,
 )
import Cardano.Ledger.Keys.Internal (ADDRHASH, DSIGN, KeyHash (..), KeyRole (..), hashKey)
import Cardano.Ledger.Orphans ()
import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), FromJSONKey, ToJSON (..), ToJSONKey, (.:), (.=))
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS (length)
import qualified Data.ByteString.Lazy as BSL
import Data.ByteString.Short (ShortByteString)
import qualified Data.ByteString.Short as SBS (length)
import Data.Default (Default (..))
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.MemPack
import Data.Primitive.ByteArray (ByteArray, sizeofByteArray)
import Data.Typeable
import Data.Word (Word32)
import Foreign.Storable (Storable)
import GHC.Generics (Generic)
import GHC.Stack (HasCallStack)
import NoThunks.Class (NoThunks (..))
import Quiet

-- | Hashing algorithm used for hashing everything, except addresses, for which `ADDRHASH`
-- is used.
type HASH = Hash.Blake2b_256

--   $eraIndep
--
--   Hashes carry around a phantom type parameter to identify the sort of thing
--   they are hashing. This is useful to allow us to distinguish, say, a place
--   where we expect the hash for a block from the hash for a script. However,
--   the exact structure that makes up a "block" will differ from era to era. We
--   still want to share the same namespace for the identifiers. Consequently we
--   define some era-independent indices here.

data EraIndependentTx

data EraIndependentTxBody

data EraIndependentTxWits

data EraIndependentBlockHeader

data EraIndependentBlockHeaderBody

data EraIndependentBlockBody

data EraIndependentMetadata

data EraIndependentTxAuxData

data EraIndependentScript

data EraIndependentData

type DataHash = SafeHash EraIndependentData

data EraIndependentScriptData

data EraIndependentPParamView

data EraIndependentScriptIntegrity

data EraIndependentEbReferences

--------------------------------------------------------------------------------
-- Signature Hashes
--------------------------------------------------------------------------------

-- | Hash a given signature
hashTxBodySignature ::
  DSIGN.SignedDSIGN DSIGN (Hash.Hash HASH EraIndependentTxBody) ->
  Hash.Hash HASH (DSIGN.SignedDSIGN DSIGN (Hash.Hash HASH EraIndependentTxBody))
hashTxBodySignature (DSIGN.SignedDSIGN sigDSIGN) = Hash.castHash $ Hash.hashWith rawEncodeFixedSized sigDSIGN
{-# INLINE hashTxBodySignature #-}

--------------------------------------------------------------------------------
-- Script Hashes
--------------------------------------------------------------------------------

newtype ScriptHash
  = ScriptHash (Hash.Hash ADDRHASH EraIndependentScript)
  deriving (Show, Eq, Ord, Generic)
  deriving newtype
    ( NFData
    , NoThunks
    , ToCBOR
    , EncCBOR
    , DecCBOR
    , ToJSON
    , FromJSON
    , ToJSONKey
    , FromJSONKey
    , MemPack
    , Storable
    )

--------------------------------------------------------------------------------
-- VRF Key Hashes
--------------------------------------------------------------------------------

type data KeyRoleVRF
  = StakePoolVRF
  | GenDelegVRF
  | BlockIssuerVRF

-- | Discriminated hash of VRF Verification Key
newtype VRFVerKeyHash (r :: KeyRoleVRF) = VRFVerKeyHash
  {unVRFVerKeyHash :: Hash.Hash HASH KeyRoleVRF}
  deriving (Show, Eq, Ord)
  deriving newtype
    ( NFData
    , NoThunks
    , Generic
    , EncCBOR
    , DecCBOR
    , ToJSONKey
    , FromJSONKey
    , ToJSON
    , FromJSON
    , Default
    )

toVRFVerKeyHash :: Hash.Hash HASH (VRF.VerKeyVRF v) -> VRFVerKeyHash (r :: KeyRoleVRF)
toVRFVerKeyHash = VRFVerKeyHash . Hash.castHash

fromVRFVerKeyHash :: VRFVerKeyHash (r :: KeyRoleVRF) -> Hash.Hash HASH (VRF.VerKeyVRF v)
fromVRFVerKeyHash = Hash.castHash . unVRFVerKeyHash

--------------------------------------------------------------------------------
-- BLS Key Hashes
--------------------------------------------------------------------------------

-- | Hash of a BLS verification key. The hash stands in for the key where an 'Ord'
-- instance is needed, which 'DSIGN.VerKeyDSIGN' does not have.
newtype BlsVerKeyHash = BlsVerKeyHash
  {unBlsVerKeyHash :: Hash.Hash HASH (DSIGN.VerKeyDSIGN DSIGN.BLS12381MinSigDSIGN)}
  deriving (Show, Eq, Ord, Generic)
  deriving newtype
    ( NFData
    , NoThunks
    , EncCBOR
    , DecCBOR
    , ToJSONKey
    , FromJSONKey
    , ToJSON
    , FromJSON
    )

--------------------------------------------------------------------------------
-- Auxiliary Data Hashes
--------------------------------------------------------------------------------

newtype TxAuxDataHash = TxAuxDataHash
  { unTxAuxDataHash :: SafeHash EraIndependentTxAuxData
  }
  deriving (Show, Eq, Ord, Generic, NoThunks, NFData, EncCBOR, DecCBOR, ToJSON, FromJSON)

--------------------------------------------------------------------------------
-- Genesis Keys Hashes
--------------------------------------------------------------------------------

-- TODO: Move to cardano-ledger-shelley, whenever CertState will become era parametric
data GenDelegPair = GenDelegPair
  { genDelegKeyHash :: !(KeyHash GenesisDelegate)
  , genDelegVrfHash :: !(VRFVerKeyHash GenDelegVRF)
  }
  deriving (Show, Eq, Ord, Generic)

instance NoThunks GenDelegPair

instance NFData GenDelegPair

instance EncCBOR GenDelegPair where
  encCBOR (GenDelegPair hk vrf) =
    encodeListLen 2 <> encCBOR hk <> encCBOR vrf

instance DecCBOR GenDelegPair where
  decCBOR = do
    decodeRecordNamed
      "GenDelegPair"
      (const 2)
      (GenDelegPair <$> decCBOR <*> decCBOR)
  {-# INLINE decCBOR #-}

instance ToJSON GenDelegPair where
  toJSON (GenDelegPair d v) =
    Aeson.object
      [ "delegate" .= d
      , "vrf" .= v
      ]

instance FromJSON GenDelegPair where
  parseJSON =
    Aeson.withObject "GenDelegPair" $ \obj ->
      GenDelegPair
        <$> obj .: "delegate"
        <*> obj .: "vrf"

newtype GenDelegs = GenDelegs
  { unGenDelegs :: Map (KeyHash GenesisRole) GenDelegPair
  }
  deriving (Eq, EncCBOR, DecCBOR, NoThunks, NFData, Generic, FromJSON, ToJSON)
  deriving (Show) via Quiet GenDelegs

--------------------------------------------------------------------------------
-- Safe Hashes
--------------------------------------------------------------------------------

-- $SAFEHASH
--
-- In cardano-ledger, hashing a type @X@ is based upon the serialization of
-- @X@. Serialization is based upon the 'EncCBOR' and 'DecCBOR' type classes, and the
-- serialization that can be handled by 'DecCBOR' instances for a particular type, are not
-- necessarily unique. For this reason, when an @X@ object comes over the network in
-- serialized form, we must preserve the original bytes that arrived over the network,
-- otherwise when the system hashes that object, the hash in the ledger, and the hash of
-- that object from the other side of the network may not agree. In otherwords
-- reserialization for the purpose of hash calculation is not an option. The 'SafeToHash'
-- type class ensures that types with a @(SafeToHash X)@ instance store the original bytes
-- that arrived over the network for the value of @X@. The recommended way to store the
-- original bytes is to use the type 'MemoBytes', although there are a few types that
-- store their original bytes in other ways. In order to encourage the use of newtype over
-- 'Cardano.Ledger.MemoBytes.MemoBytes' newtype defined as a 'MemoBytes', which would get
-- the functionality of retaining bytes and deriving of 'SafeToHash' instance for free.

-- | A 'SafeHash' is a hash of something that is safe to hash. Such types store their own
-- serialisation bytes. The prime example is @('MemoBytes' t)@, but other examples are
-- things that consist of only ByteStrings (i.e. they are their own serialization) or for
-- some other reason store their original bytes.
--
-- We do NOT export the constructor 'SafeHash', but instead export other functions such as
-- 'hashAnnotated' and 'extractHash' which have constraints that limit their application
-- to types which preserve their original serialization bytes.
newtype SafeHash i = SafeHash (Hash.Hash HASH i)
  deriving
    ( Show
    , Eq
    , Ord
    , NoThunks
    , NFData
    , SafeToHash
    , EncCBOR
    , DecCBOR
    , ToJSON
    , FromJSON
    , MemPack
    , Storable
    )

instance Default (SafeHash i) where
  def = unsafeMakeSafeHash def

-- | Extract the hash out of a 'SafeHash'
extractHash :: SafeHash i -> Hash.Hash HASH i
extractHash (SafeHash h) = h

-- | Don't use this except in Testing to make Arbitrary instances, etc. or in cases when
-- it can be guaranteed that original bytes were used for computing the hash.
unsafeMakeSafeHash :: Hash.Hash HASH i -> SafeHash i
unsafeMakeSafeHash = SafeHash

-- =====================================================================

-- | Only Types that preserve their serialisation bytes are members of the class 'SafeToHash'. There
--   are only a limited number of primitive direct instances of 'SafeToHash', all but two of them
--   are present in this file. Instead of making explicit instances, we almost always use a newtype
--   (around a type @S@) where there is already an instance @(SafeToHash S)@. In that case the
--   newtype has its SafeToHash instance derived using newtype deriving. The prime example of @s@ is
--   'MemoBytes'.
--
--  'SafeToHash' is a superclass requirement of the 'HashAnnotated' class which provides more
--   convenient ways to construct SafeHashes than using 'makeHashWithExplicitProxys'.
class SafeToHash t where
  {-# MINIMAL (originalBytes | originalByteArray) #-}

  -- | Extract the original bytes from 't'
  originalBytes :: t -> ByteString
  originalBytes = byteArrayToByteString . originalByteArray

  -- | Extract the original bytes from 't' as a `ByteArray`
  --
  -- /Note/ - when this is the only method that is defined, make sure to also define
  -- 'originalBytesSize', otherwise its default will go through 'originalBytes' and
  -- potentially allocate a copy just to compute the length.
  originalByteArray :: t -> ByteArray
  originalByteArray = byteArrayFromByteString . originalBytes

  -- | Number of bytes in 'originalBytes'.
  --
  -- Default implementation only needs to be overridden when the instance defines
  -- `originalByteArray` or there is another way to get the size more efficiently than going through
  -- the `ByteString`, eg. size is known statically, like for hashes for instance.
  originalBytesSize :: t -> Int
  originalBytesSize = BS.length . originalBytes

  -- | Build a @(SafeHash index)@ value given a proxy determining @i@, and the
  --   value to be hashed.
  makeHashWithExplicitProxys :: Proxy i -> t -> SafeHash i
  makeHashWithExplicitProxys _ x = SafeHash $ Hash.castHash (Hash.hashWith originalBytes x)

instance SafeToHash ByteArray where
  originalByteArray = id
  originalBytesSize = sizeofByteArray

instance SafeToHash ShortByteString where
  originalByteArray = byteArrayFromShortByteString
  originalBytesSize = SBS.length

instance SafeToHash ByteString where
  originalBytes x = x

instance SafeToHash BSL.ByteString where
  originalBytes = BSL.toStrict

  -- TODO: switch to `Cardano.Base.Bytes.byteArrayFromLazyByteString`, once `cardano-base-0.1.8` is released
  originalByteArray = byteArrayFromByteString . BSL.toStrict
  originalBytesSize = fromIntegral @Int64 @Int . BSL.length
  makeHashWithExplicitProxys p lbs =
    case BSL.toChunks lbs of
      -- Common case of a single chunk lazy ByteString will likely be faster to process without
      -- using incremental interface
      [chunk] -> makeHashWithExplicitProxys p chunk
      chunks ->
        SafeHash . snd $
          Hash.withHashContextST @HASH $ \ctx ->
            mapM_ (Hash.hashUpdate ctx) chunks

-- | Hash of a hash. Hash is always safe to hash. Do you even hash?
instance Hash.HashAlgorithm h => SafeToHash (Hash.Hash h i) where
  originalBytes = Hash.hashToBytes
  originalByteArray = Hash.hashToByteArray
  originalBytesSize _ = fromIntegral @Word @Int $ Hash.hashSize (Proxy @h)

-- | Types that are 'SafeToHash' AND have the type uniquely determines the 'index' type
-- tag of @`SafeHash` index@
--
-- The 'SafeToHash' and the 'HashAnnotated' classes are designed so that their instances
-- can be easily derived (because their methods have default methods when the type is a
-- newtype around a type that is 'SafeToHash'). For example,
class SafeToHash x => HashAnnotated x i | x -> i where
  -- | Create a @('SafeHash' i)@, given @(`HashAnnotated` x i)@ instance.
  hashAnnotated :: x -> SafeHash i
  hashAnnotated = makeHashWithExplicitProxys (Proxy @i)
  {-# INLINE hashAnnotated #-}

--------------------------------------------------------------------------------
-- Block Header Hash
--------------------------------------------------------------------------------
newtype HashHeader = HashHeader {unHashHeader :: Hash.Hash HASH EraIndependentBlockHeader}
  deriving stock (Show, Eq, Generic, Ord)
  deriving newtype (NFData, NoThunks)

deriving newtype instance EncCBOR HashHeader

deriving newtype instance DecCBOR HashHeader

-- OTHER

-- | To change the index parameter of SafeHash (which is a phantom type) use castSafeHash
castSafeHash :: forall i j. SafeHash i -> SafeHash j
castSafeHash (SafeHash h) = SafeHash (Hash.castHash h)

standardHashSize :: Int
standardHashSize = fromIntegral . hashSize $ Proxy @HASH

standardAddrHashSize :: Int
standardAddrHashSize = fromIntegral . hashSize $ Proxy @ADDRHASH

-- | Same as `originalBytesSize`, but producing @`Word32`@. It is partial only
-- for types that are larger than 4GiB, which do not exist on Cardano.
originalBytesSize32 :: (HasCallStack, SafeToHash t) => t -> Word32
originalBytesSize32 x
  | sz > fromIntegral @Word32 @Int maxBound =
      error $ "Original bytes size does not fit in Word32: " <> show sz
  | otherwise = fromIntegral @Int @Word32 sz
  where
    -- Note that we do not need to check negative numbers, because
    -- `originalBytesSize` is guaranteed to return a non-negative value
    sz = originalBytesSize x

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Hashes (
  safeToHashSpec,
  hashAnnotatedSpec,
) where

import Cardano.Base.Bytes (byteArrayFromShortByteString)
import qualified Cardano.Crypto.Hash as Hash
import Cardano.Ledger.Hashes (
  HASH,
  HashAnnotated,
  SafeHash,
  SafeToHash (..),
  hashAnnotated,
  unsafeMakeSafeHash,
 )
import qualified Data.ByteString as BS
import qualified Data.ByteString.Short as SBS
import Data.Typeable (Proxy (..), Typeable, typeRep)
import Test.Cardano.Ledger.Common

-- | Check all `SafeToHash` properties for values of type @t@ generated with `Arbitrary`.
safeToHashSpec :: forall t. (SafeToHash t, Arbitrary t, Show t, Typeable t) => Spec
safeToHashSpec = describe (show (typeRep (Proxy @t))) $ safeToHashSpecNoName @t

safeToHashSpecNoName :: forall t. (SafeToHash t, Arbitrary t, Show t) => Spec
safeToHashSpecNoName = do
  prop "originalByteArray contains the same bytes as originalBytes" $ \(x :: t) ->
    originalByteArray x `shouldBe` byteArrayFromShortByteString (SBS.toShort (originalBytes x))
  prop "originalBytesSize is the number of original bytes" $ \(x :: t) -> do
    originalBytesSize x `shouldBe` BS.length (originalBytes x)
  prop "makeHashWithExplicitProxys hashes originalBytes" $ \(x :: t) ->
    makeHashWithExplicitProxys (Proxy @()) x === hashOriginalBytes x

-- | Same as `safeToHashSpec`, but also check that `hashAnnotated` agrees with the original
-- bytes.
hashAnnotatedSpec :: forall t i. (HashAnnotated t i, Arbitrary t, Show t, Typeable t) => Spec
hashAnnotatedSpec = do
  describe (show (typeRep (Proxy @t))) $ do
    safeToHashSpecNoName @t
    prop "hashAnnotated hashes originalBytes" $ \(x :: t) ->
      hashAnnotated x `shouldBe` hashOriginalBytes x

-- | Reference hash, which is computed in the same way as the default implementation of
-- `makeHashWithExplicitProxys`.
hashOriginalBytes :: SafeToHash t => t -> SafeHash i
hashOriginalBytes = unsafeMakeSafeHash . Hash.castHash . Hash.hashWith @HASH originalBytes

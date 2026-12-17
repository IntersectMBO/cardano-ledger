{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}

module Cardano.Ledger.Huddle.Gen (
  -- * MonadGen
  module GenT,

  -- * Custom core
  module CustomCore,

  -- * Term generators
  module CustomGen,
  Term (..),
  RuleTerm (..),
  Name (..),
  genRule,
  generateFromName,
  generateFromGRef,
  unwrapSingleOrError,
  twiddleArray,
  twiddleMap,
  twiddleText,
  twiddleBytes,
  genNBytes,
  genBytes,
  genNBytesText,
  genText,
  genTerm,
  forceDefinite,
  validateAgainstRule,
  validateAgainstRuleM,
  genMismatchingValue,
  genMismatchingValueByName,

  -- * Term validators
  module CustomValidator,
  validateFromName,
  validateFromGRef,
  validateInt,
  validateUInt,
  validateNInt,
  validateArrayTerm,
  validateBytesTerm,
  validateStringTerm,
  validateMapTerm,
  unwrapSingle,
  validateDefinite,
  validateNoDuplicates,
  validateAssocMap,

  -- * Lifted generators
  arbitrary,
  scale,
  shuffle,

  -- * Antigen
  module AntiGen,
  antiVectorOfUnique,
  antiVectorOfUniqueBy,
  antiVectorOfUniqueOn,

  -- * Helpers
  toCanonical,
  withDefiniteOnly,
) where

import Cardano.Ledger.Binary (Term (..))
import Cardano.Ledger.Huddle (
  HuddleRule (),
  withOverrideGenerator,
  withOverrideValidator,
 )
import Codec.CBOR.Cuddle.CBOR.Canonical (toCanonical)
import Codec.CBOR.Cuddle.CBOR.Generator
import Codec.CBOR.Cuddle.CBOR.Validator (
  validateAssocMap,
  validateFromGRef,
  validateFromName,
  validateNoDuplicates,
 )
import Codec.CBOR.Cuddle.CDDL (Name (..))
import Codec.CBOR.Cuddle.CDDL.CTree (CTree, nintMin, uintMax)
import Codec.CBOR.Cuddle.CDDL.Custom.Core as CustomCore
import Codec.CBOR.Cuddle.CDDL.Custom.Generator as CustomGen
import Codec.CBOR.Cuddle.CDDL.Custom.Validator as CustomValidator
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Function (on)
import Data.Maybe (fromJust)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import GHC.TypeLits (symbolVal)
import Test.AntiGen as AntiGen
import qualified Test.QuickCheck as QC
import Test.QuickCheck.GenT as GenT

-- | A function for generating a term from a rule. The @HuddleRule@ constraint
-- ensures that the rule is actually defined in that era.
genRule :: forall rule era. HuddleRule rule era => CBORGen Term
genRule = generateFromName (Name . T.pack . symbolVal $ Proxy @rule)

-- Lifted Gen functions

arbitrary :: forall a m. (MonadGen m, QC.Arbitrary a) => m a
arbitrary = liftGen QC.arbitrary

scale :: MonadGen m => (Int -> Int) -> m a -> m a
scale f m = sized $ \sz -> resize (f sz) m

shuffle :: MonadGen m => [a] -> m [a]
shuffle = liftGen . QC.shuffle

-- Term generators

-- | Generate a list of @n@ pairwise-distinct elements. Returns 'Nothing' if
-- the underlying generator could not produce enough distinct elements within
-- the per-element retry budget.
antiVectorOfUnique :: Eq a => Int -> AntiGen a -> AntiGen [a]
antiVectorOfUnique = antiVectorOfUniqueBy (==)

-- | Like 'antiVectorOfUnique', but compares elements by a key projection.
antiVectorOfUniqueOn :: Eq b => (a -> b) -> Int -> AntiGen a -> AntiGen [a]
antiVectorOfUniqueOn key = antiVectorOfUniqueBy ((==) `on` key)

-- | Like 'antiVectorOfUnique', but takes a user-supplied equivalence relation.
antiVectorOfUniqueBy :: (a -> a -> Bool) -> Int -> AntiGen a -> AntiGen [a]
antiVectorOfUniqueBy eq n gen = scaleWeight (/ fromIntegral n) $ go n []
  where
    go m elems
      | m <= 0 = pure elems
      | not (null elems) = do
          let isUnique x = not $ any (eq x) elems
          e <- (gen `commitSuchThat` isUnique) ||! elements elems
          go (m - 1) (e : elems)
      | otherwise = do
          e <- gen
          go (m - 1) (e : elems)

-- Term validators

validateInt :: Term -> Validator Integer
validateInt (TInt (toInteger -> x))
  | x >= nintMin && x <= uintMax = pure x
  | otherwise = fail "Number not in int range"
validateInt _ = fail "Expected int"

validateUInt :: Term -> Validator Integer
validateUInt (TInt (toInteger -> x))
  | x >= 0 && x <= uintMax = pure x
  | otherwise = fail "Number not in uint range"
validateUInt _ = fail "Expected uint"

validateNInt :: Term -> Validator Integer
validateNInt (TInt (toInteger -> x))
  | x >= nintMin && x < 0 = pure x
  | otherwise = fail "Number not in nint range"
validateNInt _ = fail "Expected nint"

validateArrayTerm :: Term -> Validator [Term]
validateArrayTerm (TList xs) = pure xs
validateArrayTerm (TListI xs) = pure xs
validateArrayTerm _ = fail "Expected list"

validateBytesTerm :: Term -> Validator ByteString
validateBytesTerm (TBytes bs) = pure bs
validateBytesTerm (TBytesI bs) = pure $ LBS.toStrict bs
validateBytesTerm _ = fail "Expected bytes"

validateStringTerm :: Term -> Validator Text
validateStringTerm (TString x) = pure x
validateStringTerm (TStringI x) = pure $ LT.toStrict x
validateStringTerm _ = fail "Expected string"

validateMapTerm :: Term -> Validator [(Term, Term)]
validateMapTerm (TMap xs) = pure xs
validateMapTerm (TMapI xs) = pure xs
validateMapTerm _ = fail "Expected map"

unwrapSingle :: RuleTerm -> Validator Term
unwrapSingle (SingleTerm x) = pure x
unwrapSingle _ = fail "Expected a single term"

unwrapSingleOrError :: RuleTerm -> Term
unwrapSingleOrError (SingleTerm x) = x
unwrapSingleOrError _ = error "Expected a single term"

forceDefinite :: RuleTerm -> CBORGen RuleTerm
forceDefinite = \case
  SingleTerm (TListI es) -> do
    toListTerm <- pure TList |! pure TListI
    pure $ SingleTerm $ toListTerm es
  SingleTerm (TMapI kvs) -> do
    toMapTerm <- pure TMap |! pure TMapI
    pure $ SingleTerm $ toMapTerm kvs
  SingleTerm (TBytesI bs) -> do
    toBytesTerm <- pure (TBytes . LBS.toStrict) |! pure TBytesI
    pure $ SingleTerm $ toBytesTerm bs
  SingleTerm (TStringI s) -> do
    toTextTerm <- pure (TString . LT.toStrict) |! pure TStringI
    pure $ SingleTerm $ toTextTerm s
  x -> pure x

genMismatchingValue :: CTree GenPhase -> CBORGen RuleTerm
genMismatchingValue rule = do
  root <- getRoot
  let
    failsValidation term = isInvalid $ validateAgainstRule root term rule
  fmap SingleTerm (genTerm `commitSuchThat` failsValidation)

genMismatchingValueByName :: Name -> CBORGen RuleTerm
genMismatchingValueByName name = do
  rule <- fromJust <$> lookupCddl name
  genMismatchingValue rule

validateDefinite :: TermValidator -> TermValidator
validateDefinite prev term =
  case term of
    TBytesI _ -> failIndef
    TListI _ -> failIndef
    TStringI _ -> failIndef
    TMapI _ -> failIndef
    _ -> prev term
  where
    failIndef = fail "Expected definite-length encoding"

withDefiniteOnly :: (HasGenerator a, HasValidator a) => a -> a
withDefiniteOnly = withOverrideValidator validateDefinite . withOverrideGenerator go
  where
    go (TermGenerator gen con) = TermGenerator (forceDefinite =<< gen) (fmap go . con)

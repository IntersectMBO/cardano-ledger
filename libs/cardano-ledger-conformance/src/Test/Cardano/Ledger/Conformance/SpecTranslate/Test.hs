{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Test.Cardano.Ledger.Conformance.SpecTranslate.Test where

import Data.List (isInfixOf)
import Data.Typeable (Proxy (..), Typeable, typeRep)
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Conformance.SpecTranslate

hashDisplayProp ::
  forall era a.
  ( Typeable a
  , Arbitrary a
  , SpecTranslate era a
  , SpecContext era a ~ ()
  , SpecNormalize (SpecRep era a)
  , ToExpr (SpecRep era a)
  , ToExpr a
  ) =>
  Spec
hashDisplayProp = prop (show $ typeRep (Proxy @a)) $ do
  someHash <- arbitrary @a
  let
    specRes =
      case runSpecTransM () (specNormalize <$> toSpecRep @era someHash) of
        Left e -> error $ "Failed to translate hash: " <> show e
        Right x -> x
  pure
    . counterexample ("impl expr: " <> showExpr someHash)
    . counterexample ("spec expr: " <> showExpr specRes)
    $ takeWhile (/= '"') (dropWhile (/= '"') (showExpr specRes)) `isInfixOf` showExpr someHash

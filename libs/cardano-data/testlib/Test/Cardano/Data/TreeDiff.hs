{-# LANGUAGE ImportQualifiedPost #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Data.TreeDiff where

import Data.Foldable (Foldable (..))
import Data.Foldable qualified as F
import Data.ListMap qualified as LM
import Data.Map.NonEmpty (NonEmptyMap)
import Data.Map.NonEmpty qualified as NEM
import Data.OMap.Strict
import Data.OSet.Strict
import Data.Set.NonEmpty (NonEmptySet)
import Data.Set.NonEmpty qualified as NES
import Test.Cardano.Ledger.Binary.TreeDiff (Expr (..), ToExpr (..))

instance ToExpr a => ToExpr (OSet a) where
  toExpr x = App "OSet.fromList" [toExpr $ toList x]

instance (HasOKey k v, ToExpr v) => ToExpr (OMap k v) where
  listToExpr = listToExpr . F.toList
  toExpr = toExpr . F.toList

instance ToExpr a => ToExpr (NonEmptySet a) where
  toExpr = toExpr . NES.toList

instance (Ord k, ToExpr k, ToExpr v) => ToExpr (NonEmptyMap k v) where
  listToExpr = listToExpr . F.toList
  toExpr = toExpr . NEM.toList

instance (ToExpr k, ToExpr v) => ToExpr (LM.ListMap k v)

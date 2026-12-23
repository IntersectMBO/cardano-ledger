# Version history for `cardano-data`

## 1.4.2.1

*

## 1.4.2.0

* Add `replicateDistinctAscM`, `replicateDistinctDescM`, `traverseAscWithKey_` and `traverseDescWithKey_`

## 1.4.1.0

* Add `keysSet` to `NonEmptyMap`
* Add `Data.SimpleOMap.Strict`, a variant of `Data.OMap.Strict` without the `HasOKey` constraint

### `testlib`

* Add `ToExpr` instance for `ListMap`
* Add `Arbitrary` instance for `Data.SimpleOMap.Strict.OMap`

## 1.4.0.0

* Add `Ord` instances for `NonEmptyMap`, `NonEmptySet`
* Add `Semigroup` instance for `NonEmptySet`
* Rename `Data.CanonicalMaps.pointWise` to `pointwise`

## 1.3.1.0

* Add `ToJSON` and `FromJSON` instances for `Data.Map.NonEmpty` and `Data.Set.NonEmpty`

## 1.3.0.0

* Add `Data.Map.NonEmpty`
* Add `Data.Set.NonEmpty`
* Add `lookupInternMap`
* Add `Data.MapExtras.boundedEnumMap`
* Add `Data.MapExtras.lookupMapFail`
* Replace `okeyL` with `toOKey`

## 1.2.4.1

* Add `mapMaybeR`, `mapMaybeL`
* Add `decodeOSet`

## 1.2.4.0

* Add `decodeOMap`

## 1.2.3.1

*

## 1.2.3.0

* Add `mapUnsafe`

## 1.2.2.0

* Add `assocList`, `elems`
* Add module Data.MonoTuple

### `testlib`

* Add `genOSet`

## 1.2.1.0

* Add `ToJSON` instance for `OSet` #4112
* Add `fromKeys`, `fromElems`
* Add `OSet.fromList`
* Add `fromFoldableDuplicates`

## 1.2.0.0

* Add `toSet`
* Add `fromFoldable`
* Moved `ToExpr` instances out of the main library and into the testlib.

## 1.1.2.0

* Add Data.OMap.Strict #3791

## 1.1.1.0

* Add Data.OSet.Strict #3779

## 1.1.0.0

* Remove `Data.UMap` #3371

## 1.0.1.0

* Fix - A bug was fixed in the `canonicalInsert` function.
  The bug manifested by creating an unbalanced tree in the `Data.Map` internals of the
  'CanonicalMap', which can result in a crash.
  This was the root cause of https://github.com/input-output-hk/cardano-node/issues/4826.
* Added New module Data.Universe, reusable code for defining closed singleton types.

## 1.0.0.0

* First properly versioned released.

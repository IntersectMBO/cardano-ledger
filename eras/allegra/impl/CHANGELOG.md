# Version history for `cardano-ledger-allegra`

## 1.11.0.1

*

## 1.11.0.0

* Add `NFData` for `TransitionConfig AllegraEra`
* Replace `TranslateEra AllegraEra (Tx TopTx)` with `TranslateEra AllegraEra MempoolTx`
* Move `EncCBOR`, `ToCBOR` and annotator `DecCBOR` instances from `Tx l AllegraEra` to `MempoolTx AllegraEra`
* Generalize the `wireSizeTxF` re-export and remove the `binaryUpgradeTx` re-export from `Cardano.Ledger.Allegra.Core`

### `cddl`

* Rename `auxiliaryDataArrayRule` to `allegraAuxiliaryDataArrayRule`
* Change the constraint on `allegraMetadatumRule` from `Era era` to `HuddleRule "metadatum" era`
* Add the `assoc_map` generic rule, with a `HuddleRule1 "assoc_map"` instance

### `testlib`

* Add `EraSpec` instance for `AllegraEra` into new `Test.Cardano.Ledger.Allegra.Spec` module
* Add `Arbitrary` instance for `MempoolTx AllegraEra`
* Replace the `DecCBOR` instance for `Tx TopTx AllegraEra` with one for `MempoolTx AllegraEra`

## 1.10.2.0

* Add `Semigroup` and `Monoid` instances for `ValidityInterval`
* Fix `shelleyToAllegraUtxoPredFailure` converting `OutputBootAddrAttrsTooBig` into `OutputTooBigUTxO`
* Add `EncCBOR`, `ToCBOR` for `Block`
* Add `DecCBOR` instances for `Annotator Block`

### `testlib`

* Add `DecCBOR` instance for `Block`

### `cddl`

* Add `HuddleRule "vrf_cert"` instance

## 1.10.1.0

*

## 1.10.0.0

* Add `Ord` instances for `AllegraUtxoPredFailure`, `Timelock`, `TimelockRaw`
* Add `TranslateEra` instance for `SnapShots`
* Rename rule types and deprecate the old names:
  - `AllegraUTXO` -> `UTXO`
  - `AllegraUTXOW` -> `UTXOW`
* Change `Signal` to `StAnnTx TopTx era` for: `AllegraUTXOW`, `AllegraUTXO`
* Add `FromJSON` instance for `ValidityInterval`
* Add `ApplyTick` instance for `AllegraEra`
* Add `EraForecast` and `ShelleyEraForecast` instances for `AllegraEra`.
* Remove `NoThunks` instance for `AllegraUtxoPredFailure`
* Add `ToJSON` and `FromJSON` instances for
  - `AllegraTxAuxData era`
  - `Timelock era`
  - `TxBody TopTx AllegraEra`
  - `Tx TopTx AllegraEra`
* Export `allegraBasedEraNativeScriptToJSON` and `allegraBasedEraNativeScriptJSONParser` from `Cardano.Ledger.Allegra.Scripts`

### `cddl`

* Remove re-exported `genByteString`, `distinct`, `genHash28`, `majorProtocolVersionRule`, `ipRule` and `ipValidator`
* Change `ipv4` and `ipv6` to use exact byte sizes (4 and 16 respectively), no longer allowing leftover bytes

### `testlib`

* Export `shelleyToBabbageSpec`
* Make `Test.Cardano.Ledger.Allegra.Imp.spec` accept `Proxy era`
* In `Test.Cardano.Ledger.Allegra.Examples`:
  - Remove `mkAllegraBasedExampleTx`, `exampleAllegraBasedTxBody`, `exampleAllegraBasedShelleyTxBody`
  - Add `exampleAllegraBasedTx`, `exampleAllegraTx`

## 1.9.0.0

* Add `Generic` instance for `ApplyTxError`
* Add `AllegraApplyTxError` constructor for `ApplyTxError era`
* Change sets containing errors into `NonEmptySet` for `AllegraUtxoPredFailure`
* Change all lists into `NonEmpty` for `AllegraUtxoPredFailure`
* Add `cddl` sub-library, and `generate-cddl` executable.
* Remove deprecated type `Allegra`
* Remove deprecated type `TimelockConstr`
* Add `invalidBeforeL`, `invalidHereAfterL`
* Add `basicAllegraTxBody`
* Add `TxLevel` argument to `Tx` and `TxBody`
* Add `HasEraTxLevel` instances for `Tx` and `TxBody`
* Add `EraTxLevel` instance
* Remove deprecated `timelockScriptsTxAuxDataL`

### `cddl`

* Move `cddl-files` to `cddl/data`.
* Make `max_int64`, `min_int64` and `int64` era generic.
* Export for cross-era reuse:
  - `auxiliaryScriptsRule`, `auxiliaryDataArrayRule`, `auxiliaryDataRule`
  - `minInt64Rule`, `maxInt64Rule`, `int64Rule`
  - `nativeScriptRule`
  - `scriptNOfKGroup`, `scriptInvalidBeforeGroup`, `scriptInvalidHereafterGroup`
* Add `HuddleSpec` module with `Huddle{Rule|Group}` instances for all types.
* Add smart constructors `mkBlock` and `mkTransaction`.
* Add `generate-cddl` executable target to test the generation of `.cddl` files against the existing `huddle-cddl` executable.

### `testlib`

* Remove `huddle-cddl` and the `CDDL` modules.
* Add `Test.Cardano.Ledger.Allegra.Binary.Golden`
* Add `allegraDecodeDuplicateDelegCertSucceeds`
* Add CDDL definitions for int64 types: `int64`, `min_int64`, `max_int64`, `negative_int64`, `positive_int64`, `nonzero_int64`
* Rename `native_script` -> `allegra_native_script` in CDDL
* Add `auxiliary_data_array` to CDDL for simplification
* Remove `metadata` redefinition in CDDL
* Use fixed-sized `uint .size 8` for `slot` in CDDL for timelock validity intervals
* Add `impSatisfyMNativeScripts`
* Add `impSatisfySignature`

## 1.8.0.0

* Replace `timelockScriptsTxAuxDataL` with `nativeScriptsTxAuxDataL`
* Replace `timelockScriptsAllegraTxAuxDataL` with `nativeScriptsAllegraTxAuxDataL`
* Changed `MaxTxSizeUTxO` to use `Word32`
* Remove `TriesToForgeADA`
* Change the type of `actualSize` and `PParameterMaxValue` fields in `OutputTooBigUTxO` to `Int`
* Added `COMPLETE` pragma for `TxCert AllegraEra`
* Added `COMPLETE` pragma for `NativeScript AllegraEra`
* Move to `testlib` `DecCBOR` instances for: `TxBody AllegraEra`, `AllegraTxAuxDataRaw`, `AllegraTxAuxData`, `TimelockRaw`, `Timelock`
* Remove `AllegraTxBody`
* Removed `era` parameter from `AllegraTxBodyRaw`
* Expose access to `AllegraTxBodyRaw`, `AllegraTxAuxData` and `TimelockRaw`
* Expose constructor `MkAllegraTxBody`, `MkTxAuxData` and `MkTimelock`
* Deprecate `TimelockConstr`
* Rename `atbrTxFee` to `atbrFee` for consistency

### `testlib`

* Added `EraSpecificSpec AllegraEra` instance
* Added `Examples` module with: `ledgerExamples`, `exampleAllegraTxBody`, `exampleAllegraTxAuxData`
* Added `Arbitrary` instance for `TransitionConfig AllegraEra`
* Added `Era` module with `AllegraEraTest` class

## 1.7.0.0

* Add `DecCBOR` instances for:
  - `Timelock`
  - `AllegraTxAuxData`
  - `AllegraTxBody`
* Converted `CertState` to a type family
* Made the fields of predicate failures and environments lazy
* Add `Era era` constraint to `NoThunks` instance for `TimeLock`
* Remove `Era era` constraint from:
  - `getRequireSignatureTimelock`
  - `getRequireAllOfTimelock`
  - `getRequireAnyOfTimelock`
  - `getRequireMOfTimelock`
  - `getTimeStartTimelock`
  - `getTimeExpireTimelock`
* Add `MemPack` instance for `Timelock`
* Remove deprecated `AuxiliaryData` type synonym
* Deprecate `Allegra` type synonym
* Remove crypto parametrization from `AllegraEra`

## 1.6.1.0

* Use `Mismatch` to clarify predicate failures. #4711

### `testlib`

* Switch to using `ImpSpec` package

## 1.6.0.1

*

## 1.6.0.0

* Change instance of `TranslationContext` to `NoGenesis`

## 1.5.0.0

* Replace patterns within `Timelock` with `AllegraEraScript`- constrained ones:
  - `RequireTimeExpire`
  - `RequireTimeStart`
* Remove `Timelock` patterns:
  - `RequireSignature`
  - `RequireAllOf`
  - `RequireAnyOf`
  - `RequireMOf`
* Introduce `AllegraEraScript` class
* Add `AllegraEraScript` and `ShelleyEraScript` instances for `AllegraEra`
* Change signatures of `evalTimelock` and `validateTimelock`:
  - replace `Era` constraint with `AllegraEraScript`
  - replace `Timelock` with `NativeScript`

### testlib

* Change signatures of `Arbitrary` instances for `Timelock` and `AllegraTxAuxData era`:
  - replace `Era` constraint with `AllegraEraScript`
  - add `NativeScript era ~ Timelock era` constraint

## 1.4.1.0

* Add a `ToJSON` instance for `ValidityInterval`
* Add `metadataAllegraTxAuxDataL`
* Add `AllegraEraTxAuxData` with `timelockScriptsTxAuxDataL` and helper
  `timelockScriptsAllegraTxAuxDataL`

## 1.4.0.0

* Add type `EraRuleEvent` instances for `LEDGER` and `TICK` events
* Add `Eq` and `NFData` instances for `AllegraUtxoEvent`
* Add instances for `InjectRuleFailure` and switch to using `injectFailure`
* Add `shelleyToAllegraUtxoPredFailure`
* Add `NFData` instance for `AllegraUtxoPredFailure`
* Add implementation for `getMinFeeTxUtxo`

### `testlib`

* Add `ToExpr` instance for `AllegraUtxoEvent`
* Add `RuleListEra` instance for Allegra

## 1.3.0.0

* Remove `ShelleyEraTxBody` superclass constraint on `AllegraEraTxBody`
* Stop exporting all of the internal `hkd*` functions and `PParamsHKD` from
  `Cardano.Ledger.Allegra.Core`.
* Export `ValidityInterval` from `Cardano.Ledger.Allegra.Core`
* Moved `ToExpr` instances out of the main library and into the testlib.
* Add `TxUTxODiff (UTxO era) (UTxO era)` inhabitant to the `AllegraUtxoEvent era` data type.

### `testlib`

* Add `impAllegraSatisfyNativeScript`

## 1.2.5.1

* Update `cardano-ledger-core` bounds

## 1.2.5.0

### `testlib`

* Provide CDDL spec files with `readBabbageCddlFileNames` and `readBabbageCddlFiles` from
  `Test.Cardano.Ledger.Babbage.Binary.Cddl`

## 1.2.4.0

* Add `NFData` instance for `AllegraUtxoPredFailure`
* Implement `getScriptsProvided`
* Flip arguments on `validateTimelock` (breaking change, but mistakenly only minor version
  was bumped)

### `testlib`

* Add `Test.Cardano.Ledger.Allegra.ImpTest`
* Add `EraImpTest` instance for `AllegraEra`

## 1.2.3.0

* Add `ToExpr` instance for `AllegraTxBody`
* Add `EraTransition` instance.

## 1.2.2.0

* Add `EqRaw` instance for `Timelock`, `AllegraTxAuxData` and `AllegraTxBody`
* Add `ToExpr` instance for `AllegraTxAuxData`

## 1.2.1.1

*

## 1.2.1.0

* Add implementation for `spendableInputsTxBodyL`

## 1.2.0.3

*

## 1.2.0.2

*

## 1.2.0.1

*

## 1.2.0.0

* Introduction of `TxCert` and `EraTxCert`
* Add `EraTxCert` and `ShelleyEraTxCert` instances to `AllegraEra`
* Fix an issue where `TotalDeposits` didn't appear on Allegra and Mary era

## 1.1.1.0

* Add `TranslateEra` instances for:
  - `DState`
  - `PState`
  - `VState`

## 1.1.0.0

* Remove redundant pattern synonym `AllegraTxAuxData'`
* Hide internal `AllegraTxAuxDataRaw` constructor with `atadrMetadata` and `atadrTimelock`
  record fields.

### `testlib`

* Consolidate all `Arbitrary` instances from the test package to under a new `testlib`. #3285

## 1.0.0.0

* First properly versioned release.

# Version history for `cardano-ledger-alonzo`

## 1.20.0.0

* Add `ToData (PlutusTxInfo l)` superclass constraint to `EraPlutusTxInfo`
* Use the types from `PlutusLedgerApi.Data.V*` instead of `PlutusLedgerApi.V*` in `PlutusTxInfo`,
  `PlutusTxCert`, `PlutusScriptPurpose` and `PlutusTxInInfo`
* Change `transTxBodyCerts` and `transTxBodyReqSignerHashes` to return `PlutusTx.Data.List.List`

## 1.19.1.1

* `mkAlonzoStAnnTx` now gives `LedgerTxInfo` only the outputs the transaction reads
  (`allInputsTxBodyF`), with `resetUTxOCache` applied

## 1.19.1.0

* Add `getAdaOnlyCompact`

## 1.19.0.0

* Require `ApplyTx` constraint on `evalTxExUnits` and `evalTxExUnitsWithLogs`
* Add `ledgerTxInfoStAnnTx` method to `AlonzoEraUTxO`
* Add `ledgerTxInfoAlonzoStAnnTx`
* Add `asatLedgerTxInfo` field to `AlonzoStAnnTx`
* Add `Eq (TxInfoResult era)` and `Show (TxInfoResult era)` constraints to the `Eq` and `Show` instances of `AlonzoStAnnTx`
* Add `Eq` and `Show` instances for `LedgerTxInfo`, `LedgerLevelTxInfo`, `PlutusTxInfoResult` and `TxInfoResult AlonzoEra`
* Add `NFData` for `TransitionConfig AlonzoEra`
* Add `Generic` instance for `AlonzoExtraConfig`
* Remove `HashAnnotated (AlonzoTxWits era) EraIndependentTxWits` type class instance
* Remove `MemoHashIndex (AlonzoTxWitsRaw era)` type family instance
* Change `validateExUnits` to take `PParams` and the total `ExUnits` of the block instead of the transactions, and to return a `Test` instead of a `Rule`
* Add `asatUTxO` field to `AlonzoStAnnTx`
* Replace the `Tx l era` argument of `validateExUnitsTooBigUTxO` with `StAnnTx TopTx era`
* Add `ExUnits` argument to `alonzoMinFeeTx`
* Add `asatExUnits` field to `AlonzoStAnnTx`
* Add `exUnitsStAnnTx` method to `AlonzoEraUTxO`
* Add `exUnitsAlonzoStAnnTx`
* Add `asatRefScriptsSize` field to `AlonzoStAnnTx`
* Add `Int` argument to the signature of `mkAlonzoStAnnTx`
* Add `refScriptsSizeStAnnTx` method to `AlonzoEraUTxO`
* Add `refScriptsSizeAlonzoStAnnTx`
* Replace `TranslateEra AlonzoEra (Tx TopTx)` with `TranslateEra AlonzoEra MempoolTx`
* Move `EncCBOR`, `ToCBOR` and annotator `DecCBOR` instances from `Tx l AlonzoEra` to `MempoolTx AlonzoEra`
* Generalize the `wireSizeTxF` re-export and remove the `binaryUpgradeTx` re-export from `Cardano.Ledger.Alonzo.Core`
* Change the `STS` state of `LEDGER` rule to `LedgerStateWithLimits`
* Add `AlonzoBlockBodyLimits`, `abblTxsSize`, `abblExUnits`
* Reject duplicate keys in the map encoding of `Redeemers`, starting with protocol version 12

### `testlib`

* Add `impSlotToPOSIXTime`
* Add `impAddPlutusScript` to register Plutus scripts at runtime, e.g. scripts with applied parameters
* Change `impLookupScriptContext` and `impLookupPlutusScript` to run in `ImpTestM`, so they also find the scripts registered with `impAddPlutusScript`
* Add `ToExpr` instance for `UpgradeAlonzoPParams`, `AlonzoExtraConfig` and `AlonzoGenesis`
* Add `EraSpec` instance for `AlonzoEra` into new `Test.Cardano.Ledger.Alonzo.Spec` module
* Add `nonUnitReturnValueNoDatum` Plutus script to `plutusTestScripts`
* Add `mkTestLedgerTxInfoWithScripts`
* Restrict `mkTestLedgerTxInfo` to `TopTx` transactions
* Add `Arbitrary` instance for `MempoolTx AlonzoEra`
* Replace the `DecCBOR` instance for `Tx TopTx AlonzoEra` with one for `MempoolTx AlonzoEra`
* Change the CBOR instance constraints of `TranslationInstance` to use `MempoolTx era` instead of `Tx TopTx era`
* Add an `EncCBOR (MempoolTx era)` constraint to `generateGoldenFile`
* Replace the `DecCBOR (Tx TopTx era)` constraint on `assertTranslationResultsMatchGolden` and `deserializeTranslationInstances` with `DecCBOR (MempoolTx era)`
* Add `freshAssetOutput`, `restrictMaxValSizeToAdaOnly` and `outputTooBigEntry`
* Add `Test.Cardano.Ledger.Alonzo.TxInfoSpec` module with:
  - `genGoodBound`
  - `genBadBound`
  - `genOrderedPair`
  - `genGoodValidityInterval`
  - `genBadValidityInterval`
  - `validBetweenEpochInfo`
  - `testEpochInfo`
  - `testSystemStart`
* Change `scriptTestContexts` into a standalone top-level function
* Change `mkTxWithPlutusAndBootstrapAddress` and `mkTokenMintingTx` to return `AnyLevelTx`
* Add `DecCBOR` instances for `PlutusData` and `Data`
* Add `mkTokenMintingTx`
* Add `makeFixupCollateralInput` and `requiredCollateral`, and use `makeFixupCollateralInput` in `addCollateralInput` to cover the fee set by the fixup

## 1.18.0.0

* Require `Inject (AlonzoContextError era) (ContextError era)` constraint on `mkAlonzoStAnnTx`, `mkPlutusWithContext`, `collectPlutusScriptsWithContext`, `scriptsWithContextFromLedgerTxInfo`, `scriptsWithContextFromLedgerTxInfoWithResult`, `evalTxExUnits`, `evalTxExUnitsWithLogs`

## 1.17.0.0

* Add `alonzoSpendableInputsTxBodyF`
* Add an `ImpossibleContextError` case to `AlonzoContextError`
* Remove nested `Either` in `PlutusTxInfoResult` and remove `PlutusPurpose` argument
* Deprecate `mkPlutusTxInfoFromResult` as no longer needed
* Make `LedgerTxInfo` level aware
* Add `HasEraTxLevel` for `LedgerTxInfo`
* Add `LedgerLevelTxInfo`
* Replace optional `ltiMemoizedSubTransactions` field with required `ltiLevelTxInfo`
* Make `collectPlutusScriptsWithContext` restricted to `TopTx` level only
* Change `BBODY` signal to `TPraosBbodySignal`
* Replace `alonzoBbodyTransition` with `bbodyTransition`
* Add `HashAnnotated (AlonzoTxWits era) EraIndependentTxWits` instance.
* Add `getTotalExUnits` to `AlonzoEraTx`, with the existing own-redeemer total as its default.
* Deprecate `totExUnits` in favor of `getTotalExUnits`; require `AlonzoEraTx` in `totExUnits`, `alonzoMinFeeTx` and `validateExUnitsTooBigUTxO`.
* Add `CertificateNotSupported` and `PlutusPurposeNotSupported` constructors to `AlonzoContextError`
* Stop re-exporting `TxOutSource` from `Cardano.Ledger.Alonzo.Plutus.TxInfo` (it remains available from `Cardano.Ledger.Plutus.TxInfo`)
* Change `transTxCert` to return `Either (ContextError era) PV1.DCert` instead of `PV1.DCert` and add an `Inject (AlonzoContextError era) (ContextError era)` constraint; unsupported certificates now produce `CertificateNotSupported` instead of a partial `error`
* Change `transTxCertCommon` to return `Either (ContextError era) PV1.DCert` instead of `Maybe PV1.DCert`
* Change `transPlutusPurpose` to accept `PlutusPurpose AsIxItem era` instead of `AlonzoPlutusPurpose AsIxItem era`; unsupported purposes now produce `PlutusPurposeNotSupported`
* Add `AlonzoEraTransition` class with a `tcAlonzoGenesisL` lens
* Change `alonzoInjectCostModels` to accept the `TransitionConfig` of the current era instead of `TransitionConfig AlonzoEra`
* Switch `toPlutusScriptPurpose` to accept `LedgerTxInfo` instead of `ProtVer`
* Add `ltiScriptsUsed` and `ltiScriptHashesUsed` to `LedgerTxInfo`
* Add `toScriptHashByPurpose` helper
* Remove no longer necessary argument from `scriptsWithContextFromLedgerTxInfoWithResult` and `scriptsWithContextFromLedgerTxInfo`, since it is now available as `ltiScriptsUsed`
* Add `FromJSON` instance for `AlonzoTxOut era`
* Remove `AlonzoEraUTxO` constraint from `mkPlutusWithContext`
* Change `toPlutusArgs` and `toPlutusV1Args` to accept `LedgerTxInfo era` and `ScriptHash` arguments instead of `ProtVer` and `Maybe (Data era)`
* Change the `PlutusV4` instances of the `PlutusTxCert`, `PlutusScriptPurpose`, `PlutusTxInfo` and `PlutusTxInInfo` type families to point to `PlutusLedgerApi.V4` types instead of `PlutusLedgerApi.V3`
* Add `EncCBOR`, `ToCBOR` for `Block`
* Add `DecCBOR` instances for `Annotator Block`

### `testlib`

* Export `makeCollateralInput` and `txWithMaxRedeemers`
* Use annotated transaction script collection in `impPlutusWithContexts` so phase-2 test expectations include subtransactions.
* Add `Inject (AlonzoContextError era) (ContextError era)` superclass constraint to the `AlonzoEraTest` type class
* Add `mkTestLedgerTxInfo` helper
* Add `Serialise` instance for `PV4.POSIXTimeRange`
* Add `Serialise` instances for `PlutusLedgerApi.V4` script context types
* Change `TxInfoPV4` constructor of `VersionedTxInfo` to contain `PV4.TxInfo` instead of `PV3.TxInfo`
* Add `DecCBOR` instance for `Block`

### `cddl`

* Add `HuddleRule "vrf_cert"` instance

## 1.16.0.0

* Add `Ord` constraints to `AlonzoEraScript` and `EraPlutusContext` classes
* Add `Ord` instances for `AlonzoBbodyPredFailure`, `AlonzoUtxoPredFailure`,
  `AlonzoUtxosPredFailure`, `AlonzoUtxowPredFailure`
* Add `Ord` instances for `Addr28Extra`, `AlonzoContextError`, `AlonzoPlutusPurpose AsItem`,
  `AlonzoPlutusPurpose AsIxItem`, `AlonzoScript`, `AlonzoTxOut`, `CollectError`, `DataHash32`,
  `FailureDescription`, `IsValid`, `TagMismatchDescription`
* Convert `IsValid` into the `IsPhase2Valid` sum type (`Phase2Valid`/`Phase2Invalid`) and rename its lens and field, deprecating the old names:
  - `isValidTxL` -> `isPhase2ValidTxL`
  - `isValidAlonzoTxL` -> `isPhase2ValidAlonzoTxL`
  - `atIsValid` -> `atIsPhase2Valid`
  - `IsValid` is retained as a deprecated type alias and `pattern`
  - Add `Semigroup`/`Monoid` instances for `IsPhase2Valid`
* Rename `validScript` to `isValidScript`, move it to `Cardano.Ledger.Alonzo.TxAuxData` and add two more arguments to it.
* Add `asatPlutusRunnableCache` field to `AlonzoStAnnTx`, holding `Map ScriptHash (SupportedPlutusRunnable era)`
* Add `SupportedPlutusRunnable` type and add `mkSupportedPlutusRunnable` to `EraPlutusContext`
* Remove `mkPlutusWithContext` from `EraPlutusContext`
* Make `AlonzoTx` decoder that used for Mempool backwards compatible with prior-eras
* Add `TranslateEra` instance for `SnapShots`
* Change `extraConfig` and `agExtraConfig` from `Maybe` to `StrictMaybe`
* Remove `ueUtxo` field from `UtxoEnv`
* Introduce `LEDGERS` and `STS` instance and wire it to `EraRule LEDGERS`
* Export `alonzoPlutusScriptDecoder` from `Cardano.Ledger.Alonzo.TxWits`
* Rename the `Rewarding` verb to `Withdrawing` and deprecate the old names:
  - `AlonzoRewarding` -> `AlonzoWithdrawing`
  - `RewardingPurpose` -> `WithdrawingPurpose`
  - `mkRewardingPurpose` -> `mkWithdrawingPurpose`
  - `toRewardingPurpose` -> `toWithdrawingPurpose`
  - `getRewardingScriptsNeeded` -> `getWithdrawingScriptsNeeded`
* Rename rule types and deprecate the old names:
  - `AlonzoBBODY` -> `BBODY`
  - `AlonzoLEDGER` -> `LEDGER`
  - `AlonzoUTXO` -> `UTXO`
  - `AlonzoUTXOS` -> `UTXOS`
  - `AlonzoUTXOW` -> `UTXOW`
* Replace `scriptsProvided` and `scriptsNeeded` in `mkScriptIntegrity` signature with `Set Language`
* Add `plutusLanguagesUsedStAnnTx` to `AlonzoEraUTxO` and a helper to implement it `plutusLanguagesUsedAlonzoStAnnTx`
* Add `plutusScriptsWithContextStAnnTx` to `AlonzoEraUTxO` and a helper to implement it `plutusScriptsWithContextAlonzoStAnnTx`
* Add `ScriptsProvided` argument to `missingRequiredDatums`
* Add `scriptsNeededStAnnTx` to `AlonzoEraUTxO` and a helper to implement it `scriptsNeededAlonzoStAnnTx`
* Add `AlonzoEraTxAuxData` as a superclass to `AlonzoEraTx`
* Add `NFData` instance for `AlonzoScriptsNeeded`
* Change `Signal` to `StAnnTx TopTx era` for: `AlonzoLEDGER`, `AlonzoUTXOW`, `AlonzoUTXO`, `AlonzoUTXOS`
* Add `FromJSON` instance for `IsPhase2Valid`
* Add `ltiMemoizedSubTransactions` to `LedgerTxInfo`
* Add `resolveNeededPlutusScriptsWithPurpose`, which takes a `ProtVer` and a `Map ScriptHash (SupportedPlutusRunnable era)` cache of previously resolved scripts, and returns the updated cache together with `[(PlutusPurpose AsIxItem era, SupportedPlutusRunnable era)]`
* Add `unAlonzoScriptsNeeded` record accessor to `AlonzoScriptsNeeded`
* Add `scriptsWithContextFromLedgerTxInfo` and `scriptsWithContextFromLedgerTxInfoWithResult`
* Add `AlonzoStAnnTx`
* Move and rename `toPlutusWithContext` from `Cardano.Ledger.Alonzo.Plutus.Context` to `mkPlutusWithContext` in `Cardano.Ledger.Alonzo.Plutus.TxInfo`, changing its signature to accept a `SupportedPlutusRunnable era` with separate `Data era` and `ExUnits` arguments
* Add `scriptsProvidedStAnnTx` to `AlonzoEraUTxO` and a helper to implement it `scriptsProvidedAlonzoStAnnTx`
* Remove `ToCBOR` and `FromCBOR` instances for `AlonzoExtraConfig` and `AlonzoTxOut`
* Add `ApplyTick` instance for `AlonzoEra`
* Add `mkPlutusTxInfoFromResult` and `toPlutusTxInfoForPurpose` helpers
* Make `PlutusPurpose` injective in the selector type.
* `LedgerTxInfo` now supports any transaction level
* Add new type `PlutusTxInfoResult`
* `toPlutusTxInfo` changed its return type to `PlutusTxInfoResult`
* Support for both transaction levels in `collectPlutusScriptsWithContext`
* Add `AsPurpose` and `toAsPurpose`
* `AlonzoTxInfoResult` changed its content type to `PlutusTxInfoResult`
* `AlonzoPlutusPurpose` supplied to `transPlutusPurpose` changed from `AsItem` to `AsIxItem`
* Add `EraForecast` and `ShelleyEraForecast` instances for `AlonzoEra`.
* Change `AlonzoBBODY` `Signal` to `BbodySignal`.
* Add `validateExUnits`.
* Remove `NoThunks` instances for all predicate failure types:
  - `AlonzoBbodyPredFailure`
  - `AlonzoUtxoPredFailure`
  - `AlonzoUtxosPredFailure`
  - `AlonzoUtxowPredFailure`
* Remove `NoThunks` instance for `AlonzoContextError`
* Remove `NoThunks (ContextError era)` constraint from `EraPlutusContext` class
* Remove `NoThunks` deriving instance for `CollectError`
* Make `AlonzoContextError` constructors lazy
* Add `FromJSON (AlonzoScript era)` instance
* Add `EncCBOR` and `ToCBOR` instances for `PlutusScript era`
* Add `ToJSON` and `FromJSON` instances for `AlonzoTxAuxData era`
* Add `ToJSON` and `FromJSON` instances for
  - `TxDats era`
  - `Redeemers era`
  - `AlonzoTxWits era`
  - `TxBody TopTx AlonzoEra`
  - `Tx TopTx AlonzoEra`
* Add `FromJSON` instance for
  - `AsIx ix it`
  - `AlonzoPlutusPurpose AsIx era`

### `cddl`

* Remove re-exported `genByteString`, `distinct`, `genHash28`, `majorProtocolVersionRule`, `ipRule` and `ipValidator`
* Change `ipv4` and `ipv6` to use exact byte sizes (4 and 16 respectively), no longer allowing leftover bytes
* Fix `ex_unit_prices` CDDL to use `nonnegative_interval` instead of `positive_interval`
* Extend `constr` CDDL rule to include tags 1280–1400 for Plutus `Data` constructor indexes

### `testlib`

* Add `Arbitrary` instance for `AlonzoBbodyPredFailure`
* Add to `Test.Cardano.Ledger.Alonzo.Examples`:
  - `exampleAlonzoPParams`
  - `exampleAlonzoPParamsUpdate`
  - `exampleAlonzoOnwardsEraPParams`
  - `exampleAlonzoOnwardsEraPParamsUpdate`
* Add `proxy era` argument to `alonzoEraSpecificSpec`
* Make `Test.Cardano.Ledger.Alonzo.Imp.spec` accept `Proxy era`
* Add `genDatumPresent`
* Added `Proxy era` argument to `exUnitsRule`
* `TranslationInstance` has a new field `tiPlutusPurpose`
* In `Test.Cardano.Ledger.Alonzo.Examples`:
  - Remove `mkAlonzoBasedExampleTx`, `exampleAlonzoBasedShelleyTxBody`, `exampleAlonzoBasedTxBody`, `exampleRedeemer`
  - Add `exampleAlonzoTx`, `exampleAlonzoBasedTopTx`, `exampleAlonzoBasedTopTx`, `addAlonzoToConwayExampleReqSigners`

## 1.15.0.0

* Change return type of lenses in `AlonzoEraPParams`:
  - `hkdMaxValSizeL` to `Word32`
  - `hkdCollateralPercentageL` to `Word16`
  - `hkdMaxCollateralInputsL` to `Word16`
* Change return type of `ppMaxValSizeL `to `Word32`
* Change teturn type of `ppCollateralPercentageL` to `Word16`
* Change return type of `ppMaxCollateralInputsL` to `Word16`
* Move `TotalDeposits` and `TxUTxODiff` data constructors from `AlonzoUtxosEvent` to `AlonzoUtxoEvent`
* Add `UtxosEnv`
* Change `STS` instance of `AlonzoUTXOS`: use `UtxosEnv` as `Environment` and `ShelleyGovState` as `State`
* Add `Generic` instance for `ApplyTxError`
* Change `ScriptsNotPaidUTxO` to use `NonEmptyMap TxIn (TxOut era)` instead of `UTxO era`
* Change `atadrPlutus`, `atadPlutus` and `atadPlutus'` to `atadrPlutusScripts`, `atadPlutusScripts` and `atadPlutusScripts'` respectively
* Add `AlonzoApplyTxError` constructor for `ApplyTxError era`
* Renamed:
  - `appMinFeeA` -> `appTxFeePerByte`
  - `appMinFeeB` -> `appTxFeeFixed`
* Changed type of `appMinFeeA` to `CoinPerByte`
* Change sets containing errors into `NonEmptySet` for `AlonzoUtxoPredFailure`, `AlonzoUtxowPredFailure`
* Change all lists into `NonEmpty` for `AlonzoUtxoPredFailure`, `AlonzoUtxosPredFailure`, `AlonzoUtxowPredFailure`
* Change `collectPlutusScriptsWithContext` to return a `NonEmpty` list of failures
* Changed the type of `dappMinUTxOValue` to `CompactForm Coin` in `DowngradeAlonzoPParams`
* Changed the type of the following fields to `CompactForm Coin` in `AlonzoPParams`:
  - `appMinFeeB`
  - `appKeyDeposit`
  - `appMinPoolCost`
* Re-export `AlonzoBlockBody` from `Cardano.Ledger.Alonzo.Core`
* Add `cddl` sub-library, and `generate-cddl` executable.
* Renamed `uappCostModels` to `uappPlutusV1CostModel`
  and changed its type from `CostModels` to `CostModel`
* Renamed `agCostModels` to `agPlutusV1CostModel`
  and changed its type from `CostModels` to `CostModel`
* Updated `AlonzoGenesis` with `extraConfig` field
* Added `AlonzoExtraConfig` and its instances
* Remove deprecated functions `nullRedeemers`, `lookupRedeemers`, `nullDats`
* Remove deprecated type `AlonzoTxWits'` and its accessor functions:
  - `txwitsVKey'`
  - `txwitsBoot'`
  - `txscripts'`
  - `txdats'`
  - `txrdmrs'`
* Remove deprecated type `TxDats'`
* Remove deprecated function `toAlonzoGenesisPairs`
* Remove deprecated function `toAlonzoTransitionConfigPairs`
* Remove deprecated function `hashAlonzoTxAuxData`
* Remove deprecated type `Alonzo`
* Remove deprecated module `Cardano.Ledger.TxSeq`
* Remove deprecated accessor functions:
  - `inputs'`
  - `collateral'`
  - `outputs'`
  - `certs'`
  - `txfee'`
  - `withdrawals'`
  - `vldt'`
  - `update'`
  - `reqSignerHashes'`
  - `adHash'`
  - `mint'`
  - `scriptIntegrityHash'`
  - `txnetworkid'`
* Add `TxLevel` argument to `Tx` and `TxBody`
* Add `HasEraTxLevel` instances for `Tx` and `TxBody`
* Add `EraTxLevel` instance
* Change `reqSignerHashesTxBodyL` and `reqSignerHashesTxBodyG` to return a set of `Guard` instead of `Witness`
* Add `PlutusTxInInfo` type family
* Add `toPlutusTxInInfo` method to `EraPlutusTxInfo`

### `cddl`

* Move `cddl-files` to `cddl/data`.
* Export `exUnitPricesRule` and `requiredSignersRule` for reuse.
* Make `plutus_v1_script` and `plutus_data` era generic.
* Add full `HuddleSpec`.

### `testlib`

* Remove `huddle-cddl` and the `CDDL` modules.
* Add `Test.Cardano.Ledger.Alonzo.Binary.Golden`
* Add `witsEmptyField`
* Added `Arbitrary` instance for `AlonzoExtraConfig`
* Add CDDL definitions for Plutus V1 types: `big_int`, `big_uint`, `big_nint`, `bounded_bytes`
* Rename `plutus_script` -> `plutus_v1_script` in CDDL
* Add `plutus_v1_script` to CDDL exports
* Add `auxiliary_data_map` to CDDL for simplification
* Remove redefinition of `auxiliary_data_hash` from CDDL
* Remove deprecated function `mkPlutusScript'`
* Use fixed-sized `uint .size 8` for `slot` and `block_number` in CDDL for header
* Remove CDDL `protocol_version` redefinition
* Add `NativeScript` parameter to `exampleTx`

## 1.14.0.0

* Replace `timelockScriptsAlonzoTxAuxDataL` with `nativeScriptsAlonzoTxAuxDataL`
* Replace `atadTimelock` with `atadNativeScript` and `atadTimelock'` with `atadNativeScript'`
* Replace `TimelockScript` constructor of `AlonzoScript` with a new constructor `NativeScript`
* Changed `MaxTxSizeUTxO` to use `Word32`
* Make `transValidityInterval` based on eras instead of protocol versions.
  - Remove `hardforkConwayTranslateUpperBoundForPlutusScripts` from `Cardano.Ledger.Alonzo.Era`.
  - Remove protocol version from arguments to `transValidityInterval`.
* Add `NFData` instance for `AlonzoGenesis`
* Add `reqSignerHashesTxBodyG`
* Add `mkScriptIntegrity`
* Changed the type of `hashScriptIntegrity`
* Add `ScriptIntegrityHashMismatch`
* Rename `ppViewHashesMatch` to `checkScriptIntegrityHash`
* Add `emptyUpgradePParamsUpdate` method to `AlonzoEraPParams`
* Add `mkBasicBlockBodyAlonzo` and `txSeqBlockBodyAlonzoL` to use in Babbage, Conway and Dijkstra.
* Added `eraUnsupportedLanguage`
* Changed return type of `mkPlutusScript` and `mkBinaryPlutusScript` from `Maybe` to `MonadFail`
* Deprecate `Alonzo.TxSeq` in favour of `Alonzo.BlockBody`. #5156
  - Rename `AlonzoTxSeq` to `AlonzoBlockBody`
* Rename `alonzoEqTxRaw` to `alonzoTxEqRaw`
* Add `Generic` instance to `TransactionScriptFailure`
* Add `Generic` instance for `AlonzoBbodyEvent`
* Fix `AlonzoPlutusPurpose` CBOR(Group) instances. #5135
  - Reset shuffled serialization indexes for `AlonzoPlutusPurpose AsItem`.
* Deprecated `toAlonzoTransitionConfigPairs`
* Fixed `FromJSON` instance for `TransitionConfig AlonzoEra`
* Added `COMPLETE` pragma for `TxCert AlonzoEra`
* Added `COMPLETE` pragma for `NativeScript AlonzoEra`
* Deprecated `toAlonzoGenesisPairs`
* Removed `MissingRequiredSigners` from `AlonzoUtxowPredFailure`
* Renamed fields of `AlonzoTx`
  - `body` to `atBody`
  - `wits` to `atWits`
  - `auxiliaryData` to `atAuxData`
  - `isValid` to `atIsValid`
* Added `Generic` instance for `AlonzoScriptsNeeded`
* Move to `testlib` `DecCBOR` instances for: `AlonzoTxSeq`, `AlonzoTx`, `TxBody AlonzoEra`, `AlonzoTxAuxDataRaw`, `AlonzoTxAuxData`, `AlonzoScript`, `AlonzoTxWitsRaw`, `AlonzoTxWits`, `RedeemersRaw`, `Redeemers`, `TxDatsRaw`, `TxDats`
* Added to `PParams`: `ppCollateralPercentage`,`ppCostModels`,`ppMaxBlockExUnits`,`ppMaxCollateralInputs`,`ppMaxTxExUnits`,`ppMaxValSize`,`ppPrices`
* Removed `alonzoCommonPParamsHKDPairs` from `PParams`
* Added error-throwing `ToPlutusData` instance for `CoinPerWord`
* Add `supportedLanguages` to `EraPlutusContext`
* Add `SupportedLanguage`, `mkSupportedBinaryPlutusScript` and `mkSupportedPlutusScript`.
* Deprecate `inputs'`, `collateral'`, `outputs'`, `certs'`, `withdrawals'`, `txfee'`,
  `vldt'`, `update'`, `reqSignerHashes'`, `adHash'`, `mint'`, `scriptIntegrityHash'`,
  and `txnetworkid'`
* Expose `addScriptsTxWitsRaw`, `decodeAlonzoPlutusScript` and `asHashedScriptPair`
* Expose `emptyAlonzoTxAuxDataRaw`, `decodeTxAuxDataByTokenType` and `addPlutusScripts`
* Expose `alonzoEqTxWitsRaw` and `emptyTxWitsRaw`
* Expose access to `AlonzoTxAuxDataRaw`, `AlonzoTxBodyRaw`, `AlonzoTxWitsRaw`, `RedeemersRaw` and `TxDatsRaw`
* Expose constructors `MkAlonzoTxAuxData`, `MkAlonzoTxBody`, `MkAlonzoTxWits`, `MkRedeemers` and `MkTxDats`
* Deprecate `TxDats'` and `AlonzoTxWits'`
* Deprecate `txwitsVKey'`, `txwitsBoot'`, `txscripts'`, `txdats'` and `txrdmrs'`

### `testlib`

* Added `EraSpecificSpec AlonzoEra` instance
* Added shrinking to `AlonzoTxAuxData`, `Redeemers`, `TxDats`
* Added `Examples` module with: `ledgerExamples`, `mkLedgerExamples`, `exampleTx`, `exampleDatum`, `exampleAlonzoGenesis`
* Added `Twiddle` instances for Alonzo core types
* Add `Arbitrary` instance for `LangDepView`
* Add `computeScriptIntegrityPure`, `computeScriptIntegrity` and `computeScriptIntegrityHash`
* Added `TxInfoPV4` to `VersionedTxInfo`
* Added `Arbitrary` instance for `TransitionConfig BabbageEra`
* Added `ToExpr` instances for:
  - `AsIxItem`
  - `AlonzoScriptsNeeded`
  - `AlonzoPlutusPurpose AsIxItem`
  - `AlonzoBbodyPredFailure`
* Deprecated `mkPlutusScript'`
* Change type signature of `genPlutusScript`, `genNativeScript`, `genAlonzoScript`, `alwaysSucceedsLang` and `alwaysFailsLang`.
* Remove `TxInfoLanguage` and `mkTxInfoLanguage`
* Added `Era` module with `AlonzoEraTest` class

## 1.13.0.0

* Add `DecCBOR` instances for:
  - `MaryTxBody`
  - `TxDats`
  - `AlonzoTxAuxData`
  - `AlonzoScript`
  - `Redeemers`
  - `AlonzoTxWits`
  - `AlonozTxBody`
  - `AlonzoTx`
  - `AlonzoTxSeq`
* Remove redundant `EncCBOR (Data era)` constraint from `DecCBOR` instance for `Annotator (AlonzoTxWits era)`
* Converted `CertState` to a type family
* Remove `reapplyAlonzoTx` as no longer needed.
* Add `TxInfoResult` data family, `mkTxInfoResult` and `lookupTxInfoResult` to `EraPlutusContext`
* Add `lookupTxInfoResultImpossible` helper
* Add `TxInfoResult era` parameter to `toPlutusWithContext` and `mkPlutusWithContext`
* Made the fields of predicate failures and environments lazy
* Add `MemPack` instance for `Addr28Extra`, `DataHash32`, `AlonzoTxOut` and `PlutusScript AlonzoEra`
* Deprecate `hashAlonzoTxAuxData`
* Stop re-exporting deprecated `AuxiliaryDataHash` from `Cardano.Ledger.Alonzo.TxAuxData`
* Deprecate `Alonzo` type synonym
* Remove crypto parametrization from `AlonzoEra`
* Add `unRedeemersL`, `unTxDatsL`
* Deprecate `lookupRedeemer`, `nullRedeemers`, `nullDats`

### `testlib`

* Add `genNonEmptyTxDats` and `genNonEmptyRedeemers` to `Arbitrary`
* Renamed:
  - `impLookupPlutusScriptMaybe` -> `impLookupPlutusScript`
  - `impGetScriptContextMaybe` -> `impLookupScriptContext`
* Add `DecCBOR` instances for `TranslationInstance`
* Converted `CertState` to a type family
* Expose `alonzoFixupFees`
* Move `Arbitrary` instances for `Data`, `BinaryData` and `Datum` to `cardano-ledger-core`
* Move `Arbitrary` instance for `PV1.Data` to `cardano-ledger-core`

## 1.12.0.0

* Remove deprecated `lookupPlutusScript`
* Remove deprecated `translateTxOut`, `requiredSignersAreWitnessed`
* Remove deprecated `getCoin`, `minfee`, `getMapFromValue`, `indexRedeemers` and `isTwoPhaseScriptAddressFromMap`
* Remove deprecated `AuxiliaryData`, `TxSeq`, `hashTxSeq` and `getAlonzoSpendingTxIn`
* Remove deprecated `alonzoGenesisAesonPairs`, `coinsPerUTxOWord`, `costmdls`, `prices`, `maxTxExUnits`, `maxBlockExUnits`, `maxValSize`, `collateralPercentage` and `maxCollateralInputs`
* Remove deprecated module `Cardano.Ledger.Alonzo.Data`
* Remove deprecated module `Cardano.Ledger.Alonzo.Scripts.Data`
* Remove deprecated module `Cardano.Ledger.Alonzo.Language`
* Use `Mismatch` to clarify predicate failures. #4711

### `testlib`

* Switch to using `ImpSpec` package
* Rename `expectPhase2Invalid` to `submitPhase2Invalid_`
* Add `submitPhase2Invalid`
* Add `expectTxSuccess`

## 1.11.0.0

* Add `ProtVer` argument to functions in `EraPlutusTxInfo` class:
  - `toPlutusTxCert` of
  - `toPlutusScriptPurpose`
  - `toPlutusArgs`
* Add `ProtVer` argument to `TxInfo` functions:
  - `transTxBodyCerts`
  - `transPlutusPurpose`
  - `toPlutusV1Args`
  - `toLegacyPlutusArgs`

### `testlib`

* Move `TxInfo` golden tests over from the older `-test` package. #4599
  - Also move the `gen-golden` executable over.

## 1.10.2.0

* Added `wireSizeAlonzoTxF`

### `testlib`

* Export `fixupRedeemerIndices` from `Alonzo.ImpTest`
* Enhance the `addCollateralInput` fixup function to not add collateral if it's already present

## 1.10.0.0

* Rename `bbodyTransition` to `alonzoBbodyTransition` and change its type signature

## 1.9.0.0

* Add `LedgerTxInfo` to `Cardano.Ledger.Alonzo.Plutus.Context`
* `EraPlutusTxInfo` class:
  - replace params in `toPlutusTxInfo` signature with `LedgerTxInfo`
  - replace `toPlutusScriptContext` with `toPlutusArgs`
* `EraPlutusContext` class:
  - remove `mkPlutusScriptContext`, `mkPlutusLanguageContext`
  - add `mkPlutusWithContext`
* add `toPlutusWithContext` to `Cardano.Ledger.Alonzo.Plutus.Context`
* Move `PlutusScriptContext` type family to core
* Add `ContextError` inhabitant to `TransactionScriptFailure`
* Change return type of `evalTxExUnits` and `evalTxExUnitsWithLogs` to not be `Either`s
* Add `lookupPlutusScript` and `eraLanguages` to Alonzo `Scripts`
* Deprecate `lookupPlutusScript` in Alonzo `Evaluate`
* Add `AllegraEraScript` and `ShelleyEraScript` instances for `AlonzoEra`
* Add `Inject` instance for `AlonzoTx`
* Move these functions and types from `cardano-ledger-api`, so they can be used in the
  test suite:
  - `TransactionScriptFailure`
  - `evalTxExUnits`
  - `RedeemerReport`
  - `evalTxExUnitsWithLogs`
  - `RedeemerReportWithLogs`

### `testlib`

* Change signatures of `Arbitrary` instances for `AlonzoScript`:
  - replace `Era` constraint with `AllegraEraScript`
  - replace `Timelock` with `NativeScript`

## 1.8.0.0

* Change the type of the balance field in `InsufficientCollateral` to `DeltaCoin`
* Add `ToJSON` instances for `FailureDescription` and `TagMismatchDescription`
* Undeprecate `redeemerPointer`.
* Add `AlonzoEraTxAuxData` with `plutusScriptsTxAuxDataL`
* Add `metadataAlonzoTxAuxDataL`, `timelockScriptsAlonzoTxAuxDataL` and `plutusScriptsAllegraTxAuxDataL`

## 1.7.0.0

* Add type `EraRuleEvent` instances for `PPUP`, `LEDGER` and `TICK` events
* Add `Eq` and `NFData` instances for `AlonzoUtxoEvent`, `AlonzoUtxowEvent` and `AlonzoUtxosEvent`
* Add instances for `InjectRuleFailure` and switch to using `injectFailure`
* Add `allegraToAlonzoUtxoPredFailure`
* Add `NFData` instances for:
  - `CollectError`
  - `AlonzoUtxoPredFailure`
  - `FailureDescription`
  - `TagMismatchDescription`
  - `AlonzoUtxosPredFailure`
  - `AlonzoUtxowPredFailure`
* Add `Semigroup` and `Monoid` instances for `Redeemers`
* Add `alonzoScriptPrefixTag`
* Add implementation for `getMinFeeTxUtxo`
* Deprecated `indexRedeemers` and `redeemerPointer`.
* Add `lookupRedeemer`
* Rename `AsIndex` to `AsIx` and `upgradePlutusPurposeAsIndex` to `upgradePlutusPurposeAsIx`
* Add `AsIxItem` as well as `toAsItem`, `toAsIx`.
* Switch `PlutusPurpose` to `AsIxItem` in `AlonzoScriptsNeeded`
* Add `hoistPlutusPurpose`, `toSpendingPurpose`, `toMintingPurpose`,
  `toCertifyingPurpose`, `toRewardingPurpose`, `fromSpendingPurpose`,
  `fromMintingPurpose`, `fromCertifyingPurpose`, `fromRewardingPurpose` to `AlonzoEraScript`
* Add `SpendingPurpose`, `MintingPurpose`, `CertifyingPurpose`, `RewardingPurpose` pattern synonyms.
* Add `getSpendingScriptsNeeded`, `getRewardingScriptsNeeded`, `getMintingScriptsNeeded`
* Add `zipAsIxItem`
* Modify `PParams` JSON instances to match `cardano-api`

### `testlib`

* Add `ToExpr` instances for `AlonzoUtxoEvent`, `AlonzoUtxowEvent` and `AlonzoUtxosEvent`
* Add `RuleListEra` instance for Alonzo
* Add:
  - `impLookupPlutusScriptMaybe`
  - `fixupOutputDatums`
* Remove root coin argument from `initAlonzoImpNES`
* Rename `fixupPlutusScripts` to `fixupRedeemers`
* Add:
  - `fixupPPHash`
  - `fixupPlutusScripts`
  - `addCollateralInput`
  - `impGetPlutusContexts`
  - `fixupDatums`
* Add `Test.Cardano.Ledger.Alonzo.Imp.UtxosSpec`
* Add `alonzoFixupTx`

## 1.6.0.0

* Deprecated `getAlonzoSpendingTxIn` in favor of `plutusPurposeSpendingTxIn`
* Add `PlutusPurpose`, `plutusPurposeSpendingTxIn` and `upgradePlutusPurposeAsIndex` to
  `AlonzoEraScript`.
* Add `AsIndex`, `AsItem` and `AlonzoPlutusPurpose`
* Remove `RdmrPtr` and `Tag` in favor of `PlutusPurpose AsIndex`
* Remove `ScriptPurpose` in favor of `PlutusPurpose AsItem`
* Add `AlonzoTxAuxData'`, `atadMetadata'`, `atadTimelock'`, `atadPlutus'`
* Add `alonzoRedeemerPointer`, `alonzoRedeemerPointerInverse`
* Remove `rdptr` and `rdptrInv` in favor of `redeemerPointer` and `redeemerPointerInverse`
  respectively
* Rename `indexedRdmrs` to `indexRedeemers` and change the type of one of its arguments
* Deprecate `requiredSignersAreWitnessed`
* Add `ToJSON` for `AlonzoContextError` and `CollectError`
* Stop exporting all of the internal `hkd*` functions and `PParamsHKD` from
  `Cardano.Ledger.Alonzo.Core`.
* Export `AlonzoEraTx` from `Cardano.Ledger.Alonzo.Core`
* Add `transTxBodyId`, `transTxBodyCerts`, `transTxBodyWithdrawals`, `transTxBodyReqSignerHashes`,
  `transTxWitsDatums`
* Remove deprecated `VersionedTxInfo`,  `getDatum`, `getAllowedSupplimentalDataHashes`, `txscripts`
* Remove `ExtendedUTxO` in favor of `PlutusEraTxInfo` and `txInfo` in favor of `toPlutusTxInfo`
* Rename `alonzoTransTxCert` to `transTxCert`
* Remove `alonzoTxInfo` and `languages` as unnecessary.
* Remove `transTxOutAddr` in favor of `transAddr`
* Remove `txInfoIn'`, `txInfoIn` as unnecessary
* Rename `txInfoOut` to `transTxOut` for consistency
* Replace `valContext` with `toPlutusContext`,
* Stop exporting from `Cardano.Ledger.Alonzo.Plutus.TxInfo`: `getWitVKeyHash`,
  `transKeyHash`, `transKeyHash`, `transSafeHash`, `transStakeReference`,
  `slotToPOSIXTime`, `transCred`, `transProtocolVersion`, `validScript`, `transDataHash'`,
  `transDataHash`, `transExUnits`, `ScriptFailure`, `ScriptResult`, `scriptPass`,
  `scriptFail`, `PlutusDebugLang`, `PlutusDebug`, `PlutusData`, `PlutusError`,
  `PlutusDebugInfo`, `EraPlutusContext`, `PlutusWithContext`, `PlutusTxCert`,
  `unTxCertV1`, `unTxCertV2`, `unTxCertV3`, `debugPlutus`, `runPlutusScript`,
  `runPlutusScriptWithLogs`, `deserialiseAndEvaluateScript` and
  `explainPlutusEvaluationError`.
* Add new module `Cardano.Ledger.Alonzo.Plutus.Context` that contains new type classes for
  plutus context translation: `EraPlutusTxInfo` and `EraPlutusContext` as well as the type
  families for plutus specific types: `PlutusTxInfo`, `PlutusTxCert`,
  `PlutusScriptPurpose`, `PlutusScriptContext`
* Remove deprecated module `Cardano.Ledger.Alonzo.TxInfo`
* Add `lookupPlutusScript` and `transLookupTxOut`
* Add `transValidityInterval`
* Remove `transVITime` in favor of `transValidityInterval`.
* Remove deprecated `scriptsNeeded`, `scriptsNeededFromBody`, `evalScripts`,
  `evalScriptsWithLogs`, `collectTwoPhaseScriptInputs` `getDatumAlonzo`, `getSpendingTxIn`.
* Remove `language` in favor of two separate functions `plutusScriptLanguage` and `toPlutusScript`
* Remove  `knownToNotBe1Phase` in favor of `lookupPlutusScript`.
* Rename `Cardano.Ledger.Alonzo.PlutusScriptApi` to `Cardano.Ledger.Alonzo.Plutus.Evaluate`
* Turn `TranslationError` sum type into a `ContextError` data family
* Add `AlonzoEraScript` type class with associated data family `PlutusScript` and functions:
  `eraMaxLanguage`, `toPlutusScript`, `fromplutusScript`, `mkPlutusScript` and `withPlutusScript`
* Add `withPlutusScriptLanguage`, `plutusScriptLanguage`, `decodePlutusScript`,
  `plutusScriptBinary`, `mkBinaryPlutusScript`, `isValidPlutusScript` and
  `toPlutusSLanguage`
* Remove `Cardano.Ledger.Alonzo.TxInfo` module
* Remove `ExtendedUTxO`
* Instead of accepting `UTxO` the validation function `ppViewHashesMatch` now accepts
  `ScriptsProvided` and remove the no longer needed `languages` function.
* Delete `utxoPredFailMaToAlonzo`, `utxoPredFailShelleyToAlonzo`
* Moved `ToExpr` instances out of the main library and into the testlib.
* Changed the type of the ConwayPParams field appEMax
* Add `TxUTxODiff (UTxO era) (UTxO era)` inhabitant to the `AlonzoUtxosEvent era` data type.

### `testlib`

* Added `ShelleyEraImp` constraint to `emptyAlonzoImpNES`
* Rename `emptyAlonzoImpNES` to `initAlonzoImpNES`
* Remove `Test.Cardano.Ledger.Alonzo.CostModel` in favor of `Test.Cardano.Ledger.Plutus`
* Move `costModelParamsCount` to `Cardano.Ledger.Plutus.CostModels`
* Add `mkPlutusScript'`
* Add `alwaysSucceedsLang` and `alwaysFailsLang`
* Change `alwaysSucceeds` and `alwaysFails` to accept the language version at the type level.
* Export `genNativeScript` and `genPlutusScript` from Arbitrary

## 1.5.1.0

* Move `Cardano.Ledger.Alonzo.Scripts.Data` to `Cardano.Ledger.Plutus.Data`
* Deprecated `Cardano.Ledger.Alonzo.Language`
* Move `Cardano.Ledger.Alonzo.TxInfo` to `Cardano.Ledger.Alonzo.Plutus.TxInfo` with
  deprecation of the former.
* Add `evalScriptsWithLogs`, `evalPlutusScriptsWithLogs` and `runPlutusScriptWithLogs`: #3843

### `testlib`

* Provide CDDL spec files with `readAlonzoCddlFileNames` and `readAlonzoCddlFiles` from
  `Test.Cardano.Ledger.Alonzo.Binary.Cddl`
* Expose `genValidAndUnknownCostModels` in `Arbitrary`

## 1.5.0.0

* Add `Test.Cardano.Ledger.Alonzo.CostModel`
* Add `updateCostModels`
* Add `AlonzoEraUTxO` and use in the rules.
* Deprecate `getDatum` in favor of `getSpendingDatum`
* Deprecate `getDatumAlonzo` in favor of `getAlonzoSpendingDatum`
* Deprecate `getSpendingTxIn` in favor of `getAlonzoSpendingTxIn`
* Deprecate `getAllowedSupplimentalDataHashes` in favor of `getSupplementalDataHashes`
* Rename `NonOutputSupplimentaryDatums` to `NotAllowedSupplementalDatums`
* Remove unused `isTwoPhaseScriptAddress`
* Change arguments to `hasExactSetOfRedeemers`

### `testlib`

* Add `emptyAlonzoImpNES`
* Add `Test.Cardano.Ledger.Alonzo.ImpTest`
* Add `EraImpTest` instance for `AlonzoEra`
* Add `ToExpr` instances for:
  - `CollectError`
  - `AlonzoUtxoPredFailure`
  - `FailureDescription`
  - `TagMismatchDescription`
  - `AlonzoUtxosPredFailure`
  - `AlonzoUtxowPredFailure`
  - `BinaryData`
  - `Datum`
  - `IsValid`
  - `ScriptPurpose`
  - `TxOutSource`
  - `TranslationError`
  - `Addr28Extra`
  - `DataHash32`
  - `RdmrPtr`
* Expose `genValidCostModel` in `Arbitrary`

## 1.4.2.0

* Add `ToExpr` instance for:
  - `PlutusData`
  - `Data`
  - `BinaryData`
  - `Datum`
  - `AlonzoTx`
  - `AlonzoTxBody`
  - `AlonzoTxOut`
  - `AlozoTxWits`
  - `IsValid`
  - `Addr28Extra`
  - `DataHash32`
  - `RdmrPtr`
  - `Redeemers`
* Add `Generic` instance for :
  - `AlonzoTxBody`
  - `Redeemers`
  - `TxDats`
* Add `upgradeData`, `upgradeRedeemers` and `upgradeTxDats`
* Add `TxUpgradeError` type to `EraTx`
* Add `AlonzoTxBodyUpgradeError`, `AlonzoTxUpgradeError`
* Add `toAlonzoTransitionConfigPairs` and `EraTransition` instance.
* Rename `alonzoGenesisAesonPairs` -> `toAlonzoGenesisPairs` for consistency.

### `testlib`

* Add `Test.Cardano.Ledger.Alonzo.Binary.RoundTrip` module with:
  - `roundTripAlonzoCommonSpec`
  - `roundTripAlonzoEraTypesSpec`

## 1.4.1.0

* Made `isPlutusScript` more general.
* Add `alonzoEqTxRaw` and `alonzoEqTxWitsRaw`
* Add `EqRaw` instance for `AlonzoScript`, `AlonzoTxWits`, `AlonzoTxAuxData`,
  `AlonzoTxBody` and `AlonzoTx`

## 1.4.0.0

* Add `translateAlonzoTxAuxData`, `translateAlonzoScript` and `translateDatum`
* Deprecated `translateTxOut` in favor of `upgradeTxOut`
* Deprecated `transStakeCred` in favor of `transCred`
* Rename `transShelleyTxCert` to `alonzoTransTxCert`
* Change type of `Plutus` to use `BinaryPlutus` instead of `ShortByteString`
* Deprecate `runPLCScript` in favor of `runPlutusScript`
* Addition of `PlutusWithContext`
* Deprecation of `collectTwoPhaseScriptInputs` in favor of `collectPlutusScriptsWithContext`
* Deprecation of `evalScripts` in favor of `evalPlutusScripts`
* Deprecation of `runPLCScript` in favor of `runPlutusScript`
* Deprecation of `explainPlutusFailure` in favor of `explainPlutusEvaluationError`
* Move `BinaryPlutus` into `cardano-ledger-core` package in `Cardano.Ledger.Language` module
* Change `PlutusScript` constructor of the `AlonzoScript` type. It now accepts the new
  `Plutus` type instead of a `Language` and `ShortByteString`
* Rename `pdSBS` field to `pdPlutusScript` in the `PlutusDebugLang` data type

## 1.3.3.0

* Export `transMintValue`

## 1.3.2.0

* Add implementation for `spendableInputsTxBodyL`

## 1.3.1.1

*

## 1.3.1.0

* Added `Semigroup` and `Monoid` instances to `AlonzoScriptsNeeded`

## 1.3.0.0

* Introduction of `TxCert` and `EraTxCert`
* Add `EraTxCert` and `ShelleyEraTxCert` instances to `AlonzoEra`
* Add `PlutusTxCert`
* Add `unTxCertV1`, `unTxCertV2`, `unTxCertV3`
* Add `EraPlutusContext`
* Add `EraPlutusContext 'PlutusV1` instance to `AlonzoEra`
* Rename `transTxCert` to `transShelleyTxCert`
* Remove `witsVKeyNeeded`, in favor of the one from `cardano-ledger-shelley`
* Fix an issue where `TotalDeposits` didn't appear on Alonzo era

## 1.2.1.0

* Fix `PParams AlonzoEra` serialization. [#3440](https://github.com/intersectmbo/cardano-ledger/pull/3440)

## 1.2.0.0

* Replace `DPState c` with `CertState era`
* Add `TranslateEra` instances for:
  - `DState`
  - `PState`
  - `VState`
* Added support for Plutus V3 in the types and functions that use `Language`.
  (Note that the Alonzo ledger era rules do not allow V3 scripts, however.).
* Fix a bug of converting a mint field to the plutus context: [#3398](https://github.com/intersectmbo/cardano-ledger/pull/3398)
* Change parametrization of `ScriptPurpose`, `CollectError` and `TransactionScriptFailure`
  from `c`rypto to `era`

## 1.1.0.0

* Add `ToJSON` instance for `AlonzoTxOut`, `AlonzoScript` and `Datum`
* Add `ToJSON` instance for `AlonzoPParams StrictMaybe`
* Stop exporting an internal function `decodeBinaryData`
* Remove redundant `Redeemers'` pattern synonym.
* Move `Cardano.Ledger.Alonzo.Tools` module into `cardano-ledger-api:Cardano.Ledger.Api.Scripts`
* Add helper lens `hashDataTxWitsL`
* Rename `smMap` to `cmValues`
* Remove redundant pattern synonym `AlonzoTxAuxData'{atadMetadata',atadTimelock',atadPlutus'}`
* Addition of `costModelToMap`, `costModelFromMap` and `costModelParamNames`
* Made it possible for `FromJSON` to decode `CostModels` both as the new approach:
  1. as a list of cost models values,
  2. and the old approach of mapping from the parameter name to the cost model value

### `testlib`

* Consolidate all `Arbitrary` instances from the test package to under a new `testlib`. #3285

## 1.0.0.0

* First properly versioned release.

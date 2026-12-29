# Version history for `cardano-ledger-babbage`

## 1.18.0.0

* Use the types from `PlutusLedgerApi.Data.V*` instead of `PlutusLedgerApi.V*` in
  `Cardano.Ledger.Babbage.TxInfo`

## 1.17.0.0

* Drop decoded inline datums from outputs decoded from CBOR by `DecShareCBOR` for `BabbageTxOut`
* Add `resetBabbageTxOutCache` and `resetBabbageUTxOCache`
* Add `EraUTxO` constraint to `updateUTxOState`, which now adds collateral return outputs to the
  UTxO with `resetUTxOCache` applied

## 1.16.0.1

*

## 1.16.0.0

* Add `Eq` and `Show` instances for `TxInfoResult BabbageEra`
* Add `NFData` for `TransitionConfig BabbageEra`
* Add `getTxOutsReferenceScripts`
* Remove `feesOK`
* Replace `TranslateEra BabbageEra (Tx TopTx)` with `TranslateEra BabbageEra MempoolTx`
* Move `EncCBOR`, `ToCBOR` and annotator `DecCBOR` instances from `Tx l BabbageEra` to `MempoolTx BabbageEra`
* Generalize the `wireSizeTxF` re-export and remove the `binaryUpgradeTx` re-export from `Cardano.Ledger.Babbage.Core`
* Change the `STS` state of `LEDGER` rule to `LedgerStateWithLimits`

### `testlib`

* Add `ToExpr` instance for `TransitionConfig BabbageEra`
* Add `EraSpec` instance for `BabbageEra` into new `Test.Cardano.Ledger.Babbage.Spec` module
* Add `Arbitrary` instance for `MempoolTx BabbageEra`
* Replace the `DecCBOR` instance for `Tx TopTx BabbageEra` with one for `MempoolTx BabbageEra`

## 1.15.0.0

* Add `BBODY` rule that reuses all of the logic from Alonzo era
* Require `AlonzoEraTx` in `babbageUtxoValidation` so execution limits use the era's total execution units.
* Encode a wrapped `AlonzoContextError` under tag 8 in `BabbageContextError`, and add `TxCert era` and `PlutusPurpose AsItem era` constraints to its `NFData` and `EncCBOR` instances
* Add `DecCBOR (TxCert era)` and `DecCBOR (PlutusPurpose AsItem era)` constraints to the `DecCBOR (BabbageContextError era)` instance
* Add `AlonzoEraTransition` instance for `BabbageEra`
* Add `FromJSON` instance for `BabbageTxOut era`
* Add `ToJSON` and `FromJSON` instances for
  - `TxBody TopTx BabbageEra`
  - `Tx TopTx BabbageEra`
* Change `toPlutusV2Args` to accept `LedgerTxInfo era` argument instead of `ProtVer` and `Maybe (Data era)`
* Rename `transRedeemerPtr` to `transRedeemerPointerV2V3`
* Add `EncCBOR`, `ToCBOR` for `Block`
* Add `DecCBOR` instances for `Annotator Block`

### `testlib`

* Expose `fixupCollateralReturn`
* Add `DecCBOR` instance for `Block`

### `cddl`

* Add `HuddleRule "vrf_cert"` instance

## 1.14.0.0

* Add `Ord` instances for `BabbageContextError`, `BabbageTxOut`, `BabbageUtxoPredFailure`, `BabbageUtxowPredFailure`
* Rename `updateUTxOStateByTxValidity` to `updateUTxOState`
* `validateScriptsWellFormed` / `validateScriptsWellFormedTxOuts` gained a cache parameter
* Introduce `LEDGERS` rule with `STS` and `Embed (LEDGER era) (LEDGERS era)` instances, and wire it to `EraRule "LEDGERS" BabbageEra` (previously `Shelley.LEDGERS`)
* Export `LEDGERS` from `Cardano.Ledger.Babbage.Era` and `Cardano.Ledger.Babbage.Rules`
* Add `TranslateEra` instance for `SnapShots`
* Rename rule types and deprecate the old names:
  - `BabbageLEDGER` -> `LEDGER`
  - `BabbageUTXO` -> `UTXO`
  - `BabbageUTXOS` -> `UTXOS`
  - `BabbageUTXOW` -> `UTXOW`
* Replace arguments of `babbageEvalScriptsTxInvalid` with `StAnnTx`
* Replace arguments of `expectScriptsToPass` with `StAnnTx`
* Change `Signal` to `StAnnTx TopTx era` for: `BabbageLEDGER`, `BabbageUTXOW`, `BabbageUTXO`, `BabbageUTXOS`
* Remove `ToCBOR` and `FromCBOR` instances for `BabbageTxOut`
* Add `ApplyTick` instance for `BabbageEra`
* `BabbageTxInfoResult` changed its content type to `PlutusTxInfoResult`
* Deprecate the use of `GetLedgerView`:
  - Add `BabbageForecast` to deprecate `LedgerView` for Praos.
    + `mkBabbageForecast`
    + `bfPoolDistrL`
    + `bfMaxBlockHeaderSizeL`
    + `bfMaxBlockBodySizeL`
    + `bfProtocolVersionL`
  - Add `EraForecast` instance with `BabbageForecast`.
* Add `validateScriptsWellFormedTxOuts`
* Remove `NoThunks` instances for predicate failure types:
  - `BabbageUtxoPredFailure`
  - `BabbageUtxowPredFailure`
* Remove `NoThunks` instance for `BabbageContextError`
* Make `BabbageContextError` constructors lazy

### `cddl`

* Remove re-exported `genByteString`, `distinct`, `genHash28`, `majorProtocolVersionRule`, `ipRule` and `ipValidator`
* Remove `babbageProtocolVersionRule`
* Change `ipv4` and `ipv6` to use exact byte sizes (4 and 16 respectively), no longer allowing leftover bytes
* Fix `ex_unit_prices` CDDL to use `nonnegative_interval` instead of `positive_interval`
* Extend `constr` CDDL rule to include tags 1280–1400 for Plutus `Data` constructor indexes

### `testlib`

* Add  to `Test.Cardano.Ledger.Babbage.Examples`:
  - `exampleBabbagePParamsUpdate`
  - `exampleBabbageOnwardsEraPParams`
  - `exampleBabbageOnwardsEraPParamsUpdate`
* Add `proxy era` argument to `babbageEraSpecificSpec`
* Make `Test.Cardano.Ledger.Babbage.Imp.spec` accept `Proxy era`
* Add `Test.Cardano.Ledger.Babbage.Imp.PoolSpec` module with `babbageEraSpecificSpec`
* In `Test.Cardano.Ledger.Babbage.Examples`:
  - Remove `mkBabbageBasedExampleTx`, `exampleBabbageBasedTxBody`
  - Add `exampleBabbageBasedTx`, `exampleBabbageBasedTopTx`, `exampleBabbageTx`

## 1.13.0.0

* Add `updateUTxOStateByTxValidity`
* Change `babbageEvalScriptsTxInvalid` to return a `Rule` instead of `TransitionRule`
* Change `STS` instance of `BabbageUTXOS`: use `UtxosEnv` as `Environment` and `ShelleyGovState` as `State`
* Add `Generic` instance for `ApplyTxError`
* Add `BabbageApplyTxError` constructor for `ApplyTxError era`
* Renamed:
  - `bppMinFeeA` -> `bppTxFeePerByte`
  - `bppMinFeeB` -> `bppTxFeeFixed`
* Changed type of `bppMinFeeA` to `CoinPerByte`
* Moved `CoinPerByte` to `cardano-ledger-core`
* Change sets containing errors into `NonEmptySet` for `BabbageUtxowPredFailure`
* Change all lists into `NonEmpty` for `BabbageUtxoPredFailure`
* Add `babbageUtxoValidation`
* Add `babbageUtxoTests`
* Changed the type of the following fields to `CompactForm Coin` in `BabbagePParams`:
  - `bppMinFeeB`
  - `bppKeyDeposit`
  - `bppMinPoolCost`
* Add `cddl` sub-library, and `generate-cddl` executable.
* Remove deprecated functions `txOutData`, `txOutDataHash`, `txOutScript`
* Remove deprecated type `Babbage`
* Removed deprecated accessor functions:
  - `spendInputs'`
  - `collateralInputs'`
  - `referenceInputs'`
  - `outputs'`
  - `collateralReturn'`
  - `totalCollateral'`
  - `certs'`
  - `withdrawals'`
  - `txfee'`
  - `vldt'`
  - `update'`
  - `reqSignerHashes'`
  - `mint'`
  - `scriptIntegrityHash'`
  - `adHash'`
  - `txnetworkid'`
* Add `TxLevel` argument to `Tx` and `TxBody`
* Add `HasEraTxLevel` instances for `Tx` and `TxBody`
* Add `EraTxLevel` instance
* Add `mkCollateralTxIn`

### `cddl`

* Move `cddl-files` to `cddl/data`.
* Export `alonzoTransactionOutputRule`, `dataRule`, `datumOptionRule` for reuse.
* Add full `HuddleSpec`.

### `testlib`

* Moved `Arbitrary` and `ToExpr` instances of `CoinPerByte` to `cardano-ledger-core`
* Remove `huddle-cddl` and the `CDDL` modules.
* Add `plutus_v2_script` to CDDL exports
* Hide Shelley CDDL `protocol_version` and re-export a new one for Babbage
* Use fixed-sized `uint .size 8` for `slot` and `block_number` in CDDL for header
* Add `BabbageEraImp`
* Removed `babbageEraSpecificSpec`

## 1.12.0.0

* Hide `Cardano.Ledger.Babbage.Translation` module
* Fixed `FromJSON` instance for `TransitionConfig BabbageEra`
* Added `COMPLETE` pragma for `TxCert BabbageEra`
* Added `COMPLETE` pragma for `NativeScript BabbageEra`
* Move to `testlib` the `DecCBOR` instance for `TxBody BabbageEra`
* Remove `BabbageNonDisjointRefInputs` for protocol versions >10
* Added `ppCoinsPerUTxOByte` to `PParams`
* Removed `babbagePParamsHKDPairs` and `babbageCommonPParamsHKDPairs` from `PParams`
* Remove `BabbageTxBody`
* Removed `era` parameter from `BabbageTxBodyRaw`
* Expose access to `BabbageTxBodyRaw`
* Expose constructor `MkBabbageTxBody`
* Deprecate `spendInputs'`, `collateralInputs'`, `referenceInputs'`, `outputs'`, `collateralReturn'`, `totalCollateral'`, `certs'`, `txfee'`, `withdrawals'`, `vldt'`, `update'`, `reqSignerHashes'`, `adHash'`, `mint'`, `scriptIntegrityHash'`, `spendInputs'`, `txnetworkid'`.

### `testlib`

* Added `EraSpecificSpec BabbageEra` instance
* Added `Examples` module with: `ledgerExamples`, `exampleBabbageNewEpochState`, `exampleCollateralOutput`
* Added `Twiddle` instances for Babbage core types
* Added `TxInfoSpec` (moved from `cardano-ledger-babbage-test`)
* Added `Arbitrary` instance for `TransitionConfig BabbageEra`
* Added `Era` module with `BabbageEraTest` class

## 1.11.0.0

* Add `DecCBOR` instance for `BabbageTxBody`
* Converted `CertState` to a type family
* Made the fields of predicate failures and environments lazy
* Add `MemPack` instance for `BabbageTxOut` and `PlutusScript BabbageEra`
* Deprecate `Babbage` type synonym
* Remove crypto parametrization from `BabbageEra`

### `testlib`

* Add `babbageFixupTx`

## 1.10.1.0

* Use `Mismatch` to clarify predicate failures. #4711

### `testlib`

* Switch to using `ImpSpec` package

## 1.10.0.0

* Add `ProtVer` argument to `TxInfo` functions:
  - `transTxRedeemers`
  - `toPlutusV2Args`

### `testlib`

* Move `TxInfo` golden tests over from the older `-test` package. #4599
  - Also move the `gen-golden` executable over.

## 1.9.0.0

* Change instance of `TranslationContext` to `NoGenesis`

## 1.8.2.0

### `testlib`

* Add `produceRefScript` and `produceRefScripts`

## 1.8.1.0

* Add `AllegraEraScript` and `ShelleyEraScript` instances for `BabbageEra`

## 1.8.0.0

* Make `utxoTransition` more general
* Change the return type of `collAdaBalance` to `DeltaCoin`
* Change the type of the provided collateral field in `IncorrectTotalCollateralField` to `DeltaCoin`
* Change the type of `validateCollateralEqBalance`

## 1.7.0.0

* Add type `EraRuleEvent` instances for the event type of:
  - `UTXOS`
  - `PPUP`
  - `LEDGER`
  - `TICK`
* Add instances for `InjectRuleFailure` and switch to using `injectFailure`
* Add `NFData` instance for `BabbageUtxoPredFailure`, `BabbageUtxowPredFailure`
* Add implementation for `getMinFeeTxUtxo`
* Add `getReferenceScriptsNonDistinct`
* Add the constructor `BabbageNonDisjointRefInputs` to `BabbageUtxoPredFailure`
  - Utxo rule raises that `PredicateFailure` in Conway and future Eras when they are not disjoint.
* Modify `PParams` JSON instances to match `cardano-api`

### `testlib`

* Add `RuleListEra` instance for Babbage

## 1.6.0.0

* Remove deprecated `getDatumBabbage`, `babbageTxScripts`, `refScripts`
* Add `ToJSON` for `BabbageContextError`
* `FromJSON` instance for `PParamsUPdate`: #3949
* Fixed JSON serialization of `PParams` to include the `protocolVersion`: #3953
* Stop exporting all of the internal `hkd*` functions and `PParamsHKD` from
  `Cardano.Ledger.Babbage.Core`.
* Stop exporting `AllegraEraTxBody`, `AlonzoEraTxBody`,`AlonzoTxBody`,
  `MaryEraTxBody`,`ShelleyEraTxBody`, `addrEitherBabbageTxOutL`,
  `valueEitherBabbageTxOutL`, `dataHashBabbageTxOutL`, `dataBabbageTxOutL`,
  `datumBabbageTxOutL`, `referenceScriptBabbageTxOutL`, `getDatumBabbageTxOut`, `Datum`
  `mkBabbageTxBody`, `inputsBabbageTxBodyL`, `outputsBabbageTxBodyL`, `feeBabbageTxBodyL`,
  `auxDataHashBabbageTxBodyL`, `mintedBabbageTxBodyF`, `mintValueBabbageTxBodyF`,
  `withdrawalsBabbbageTxBodyL`, `notSupportedInThisEraL`, `updateBabbageTxBodyL`,
  `certsBabbageTxBodyL`, `vldtBabbageTxBodyL`, `mintBabbageTxBodyL`,
  `collateralInputsBabbageTxBodyL`, `reqSignerHashesBabbageTxBodyL`,
  `scriptIntegrityHashBabbageTxBodyL`, `networkIdBabbageTxBodyL`,
  `sizedOutputsBabbageTxBodyL`, `referenceInputsBabbageTxBodyL`,
  `totalCollateralBabbageTxBodyL`, `collateralReturnBabbageTxBodyL`,
  `sizedCollateralReturnBabbageTxBodyL` from `Cardano.Ledger.Babbage.TxBody`
* Remove `txInfoOutV1`, `txInfoOutV2`, `txInfoInV1` and `txInfoInV2`.
* Add `transTxOutV1`, `transTxOutV2`, `transTxInInfoV1`, `transTxInInfoV2` and `transTxRedeemers`
* Remove `babbageScriptPrefixTag`
* Moved `ToExpr` instances out of the main library and into the testlib.
* Change the type of `ppEMaxL`

## 1.5.1.0

### `testlib`

* Provide CDDL spec files with `readBabbageCddlFileNames` and `readBabbageCddlFiles` from
  `Test.Cardano.Ledger.Babbage.Binary.Cddl`

## 1.5.0.0

* Add `Generic` instance for:
  - `BabbageUtxoPredFailure`
  - `BabbageUtxowPredFailure`
* Add `ToExpr` instance for:
  - `BabbageUtxoPredFailure`
  - `BabbageUtxowPredFailure`
  - `BabbageTxOut`
* Switch to using `AlonzoEraUTxO` in rules
* Deprecate `getDatumBabbage` in favor of `getBabbageSpendingDatum`
* Add `getBabbageSupplementalDataHashes`
* Remove unused `isTwoPhaseScriptAddress`
* Deprecate `babbageTxScripts` and `refScripts`

### `testlib`

* Add `Test.Cardano.Ledger.Babbage.ImpTest`
* Add `EraImpTest` instance for `BabbageEra`

## 1.4.5.0

* Add `ToExpr` instance for:
  - `BabbageTxBody`
  - `BabbageTxOut`
* Add `Generic` instance for `BabbageTxBody`
* Add `BabbageTxUpgradeError` and `BabbageTxBodyUpgradeError`
* Add `EraTransition` instance.

## 1.4.4.0

* Add `EqRaw` instance for `BabbageTxBody`

## 1.4.3.0

* Deprecate `translateTxOut`
* Added `babbagePParamsHKDPairs`

## 1.4.2.0

* Fix `mint` field Plutus translation bug.

## 1.4.1.0

* Add implementation for `spendableInputsTxBodyL`

## 1.4.0.0

* Added a protocol version constraint to:
  - `STS (BabbageUTXOS era)` instance
  - `STS (BabbageUTXOW era)` instance
  - `utxosTransition`
  - `babbageUtxowTransition`

## 1.3.0.0

* Introduction of `TxCert` and `EraTxCert`
* Add `EraTxCert` and `ShelleyEraTxCert` instances to `BabbageEra`
* Add `EraPlutusContext 'PlutusV1` instance to `BabbageEra`
* Add `EraPlutusContext 'PlutusV2` instance to `BabbageEra`
* Fix an issue where `TotalDeposits` didn't appear on Babbage era

## 1.2.1.0

* Fix `PParams BabbageEra` serialization. [#3440](https://github.com/intersectmbo/cardano-ledger/pull/3440)

## 1.2.0.0

* Replace `DPState c` with `CertState era`
* Add `TranslateEra` instances for:
  - `DState`
  - `PState`
  - `VState`
* Added support for Plutus V3 in the types and functions that use `Language`.
  (Note that the Alonzo and Babbage ledger era rules do not allow V3 scripts, however.).
  Addition of `babbageTxInfoV1` and `babbageTxInfoV2`

## 1.1.0.0

* Add `ToJSON` instance for `BabbageTxOut`.
* Add `ToJSON` instance for `BabbagePParams Identity` and `BabbagePParams StrictMaybe`
* Removed validation function `validateOutputTooBigUTxO`, in favor of the same function
  from `cardano-ledger-alonzo`.

### `testlib`

* Consolidate all `Arbitrary` instances from the test package to under a new `testlib`. #3285

## 1.0.0.0

* First properly versioned release.

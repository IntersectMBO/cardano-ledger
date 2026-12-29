# Revision history for `cardano-ledger-dijkstra`

## 0.8.0.0

* Use the types from `PlutusLedgerApi.Data.V*` instead of `PlutusLedgerApi.V*` in
  `Cardano.Ledger.Dijkstra.TxInfo`
* Change `transTxBodyGuards` to return `PlutusTx.Data.List.List`

### `testlib`

* Add `TranslatableGen DijkstraEra` instance

## 0.7.0.0

* Require `EraUTxO` instead of `EraTx` for `STS (SUBUTXO era)`
* `mkDijkstraStAnnTopTx` now gives `LedgerTxInfo` of the transaction and all of its
  sub-transactions only the outputs they read (`allInputsTxBodyF`), with `resetUTxOCache` applied
* Require `cardano-ledger-core` 1.26, `cardano-ledger-shelley` 1.22 and
  `cardano-ledger-babbage` 1.17

## 0.6.0.1

* Require `cardano-ledger-core` 1.25

### `testlib`

* Require `cardano-ledger-shelley` 1.21.1

## 0.6.0.0

* Add `StartingAccountBalanceIntervalsNotSupported` and reject transactions with PlutusV1-V3 that have this field populated
* Limit the number of transactions in the `DijkstraBlockBody` and `DijkstraEbReferences` decoders, and in `snocValidatedTxEbBuilderDijkstra`, to `maxTxsPerBlock`:
  - Add `maxTxsPerBlock` and `guardMaxTxsPerBlock` to `Cardano.Ledger.Dijkstra.BlockBody`
  - Add `EbBuilderTxCountLimitReached` constructor to `EbBuilderResult`
* Rename `WithdrawalAmountsInexactInLegacyMode` -> `WithdrawalPositiveNonDrainingAmountsInLegacyMode`
* Add `nonZeroWithdrawalsThatDoNotDrainAccounts`
* Allow a top-level withdrawal of zero in legacy mode, whatever the account balance ([CIP-0159](https://github.com/cardano-foundation/CIPs/pull/1367))
* Add `dsattLedgerTxInfo` and `dsastLedgerTxInfo` fields to `DijkstraStAnnTx`
* Add `Eq` and `Show` instances for `TxInfoResult DijkstraEra`
* Replace Conway's `HARDFORK` rule with a blank Dijkstra `HARDFORK` rule, which only emits the new `DijkstraHardForkEvent`
* Validate in the `EBLEDGERS` rule that the transactions of an `EndorserBlock` match its references in number, hash and size, stopping at the first transaction that does not match its reference:
  - Add `EbTxsCountMismatch`, `EbTxHashMismatch` and `EbTxSizeMismatch` to `Cardano.Ledger.Dijkstra.Rules.EbLedgers`, and `InjectRuleFailure "EBLEDGERS"` and `InjectRuleFailure "EB"` instances for them
  - Add `validateEbTxsCount`, `validateEbTxHash` and `validateEbTxSize` to `Cardano.Ledger.Dijkstra.Rules.EbLedgers`
  - Add `EbLedgersEbTxsCountMismatch`, `EbLedgersEbTxHashMismatch` and `EbLedgersEbTxSizeMismatch` constructors to `EbLedgersPredFailure`
  - Add the `HashAnnotated (Tx TopTx era) EraIndependentTx` constraint to the `STS` instance of `EBLEDGERS`
* Add `NFData` for `TransitionConfig DijkstraEra`
* Remove redundant `era` parameter from `UpgradeDijkstraPParams`
* Add `validateOutsideForecast` that can return an `OutsideForecast` failure:
  - Add `InjectRuleFailure "SUBUTXO" DijkstraUtxoPredFailure era` constraint to the `STS (SUBUTXO era)` instance
* Move the activation of future stake pool parameters from `POOLREAP` to the new `POOLUPDATE` rule, which runs after `SNAP` and after the DRep pulser is initialized, so that delegators get an entire epoch to respond to the changes:
  - Add `Cardano.Ledger.Dijkstra.Rules.PoolUpdate` module
  - Add `POOLUPDATE` and the `EraRule "POOLUPDATE" DijkstraEra` type instance to `Cardano.Ledger.Dijkstra.Era`
  - Add `Embed (POOLUPDATE era) (EPOCH era)` instance
  - Add `Embed (EraRule "POOLUPDATE" era) (EPOCH era)` and the `Environment`, `State` and `Signal` equalities for `EraRule "POOLUPDATE" era` to the `STS (EPOCH era)` instance
  - Retire stake pools with their active parameters, so `POOLREAP` refunds the deposit to the reward account of those parameters, and drop the future parameters of retired stake pools
  - Record a BLS key that a re-registration adds as registered in the epoch after the boundary that activates it, which is when it first enters the mark snapshot
* Add `neededTxInsForEndorserBlock`
* Add `dijkstraAllTxIdsTx`
* Add `EraEndorserBlockReBuilder` class and `DijkstraEra` instance
* Add `EbReBuilderState`, `EbReBuilderResult`, `EbReBuilderInitError`, `EbReBuilderError` and `EbReBuilderFinalizerError`
* Add `reBuildFullEndorserBlock` and `FullEbReBuilderError`
* Add `validateEbReferencesSize`, `validateEbAnnouncementHash`, `validateEbAnnouncementSize` and `validateEbNotApplied` to `Cardano.Ledger.Dijkstra.Rules.Eb`
* Add `Eq (EndorserBlock era)` and `Show (EndorserBlock era)` constraints to `EraEndorserBlock`
* Add `Cardano.Ledger.Dijkstra.Block.Endorser.Builder` module with the `EraEndorserBlockBuilder` type class:
  - Add `mkInitEbBuilderState`, `snocValidatedTxEbBuilder` and `finalizeEbBuilder` methods
  - Add `EbBuilderState` and `EbBuilderResult`
  - Add `mkInitEbBuilderStateDijkstra`, `snocValidatedTxEbBuilderDijkstra` and `finalizeEbBuilderDijkstra`
  - Add `EraEndorserBlockBuilder DijkstraEra` instance
  - Export `EraEndorserBlockBuilder`, `EbBuilderState` and `EbBuilderResult` from `Cardano.Ledger.Dijkstra`
* Add `validateEbReferencesSize` to `Cardano.Ledger.Dijkstra.Rules.Eb`
* Remove `TooManyExUnits` and `BodyRefScriptsSizeTooBig` from `DijkstraBbodyPredFailure`
* Use `ConwayLedgersPredFailure` as the predicate failure of the `LEDGERS` rule
* Change `EraRule "LEDGERS"` from Babbage's `LEDGERS` to Conway's
* Enforce the `ppMaxEndorserBlockTxsSizeL`, `ppMaxEndorserBlockExUnitsL` and `ppMaxRefScriptSizePerEndorserBlockL` limits in the `EBLEDGERS` rule, stopping at the first failing transaction:
  - Add `EbTxsSizeTooBig`, `EbExUnitsTooBig` and `EbRefScriptsSizeTooBig` to `Cardano.Ledger.Dijkstra.Rules.EbLedgers`, and `InjectRuleFailure "EBLEDGERS"` and `InjectRuleFailure "EB"` instances for them
  - Add `validateEbTxsSize`, `validateEbExUnits` and `validateEbRefScriptsSize` to `Cardano.Ledger.Dijkstra.Rules.EbLedgers`
  - Add `EbLedgersEbTxsSizeTooBig`, `EbLedgersEbExUnitsTooBig` and `EbLedgersEbRefScriptsSizeTooBig` constructors to `EbLedgersPredFailure`
  - Add `EraRuleFailure "EBLEDGERS" DijkstraEra` type instance and `InjectRuleFailure "EBLEDGERS" EbLedgersPredFailure DijkstraEra` instance
* Rename `upgradeTimelock` to `upgradeNativeScript`, deprecate the old name, and fix it to retain the original bytes of a native script
* Reject maximum pledge leverage updates below `1` in `ppuWellFormed` to prevent negative rewards.
* Add `maxTxSizeForecastL` method to `DijkstraEraForecast` class and add `dfMaxTxSize` field to `DijkstraForecast` record type. It's the existing `maxTxSize` protocol parameter, which wasn't forecasted before Leios.
* Validate the references of an `EndorserBlock` in the `EB` rule and in `applyEndorserBlockNoValidation`:
  - Add `EbWasNotAnnounced`, `EbReferencesSizeTooBig`, `EbAnnouncementSlotMismatch`, `EbAnnouncementHashMismatch`, `EbAnnouncementSizeMismatch` and `EbAlreadyApplied` to `Cardano.Ledger.Dijkstra.Rules.Eb`, and `InjectRuleFailure "EB"` instances for them
  - Add `validateEbReferences` and `validateEbAnnouncementSlot` to `Cardano.Ledger.Dijkstra.Rules.Eb`
  - Add `EbWasNotAnnouncedInEB`, `EbReferencesSizeTooBigInEB`, `EbAnnouncementSlotMismatchInEB`, `EbAnnouncementHashMismatchInEB`, `EbAnnouncementSizeMismatchInEB` and `EbAlreadyAppliedInEB` constructors to `EbPredFailure`
  - Add `InvalidEndorserBlockReferences`, thrown by `applyEndorserBlockNoValidation`
  - Add `LeiosCertEbNotApplied` constructor to `DijkstraBbodyPredFailure`, so `BBODY` rejects a certificate for an `EndorserBlock` that was not applied
* Add `getRefScriptsFromCreatedTxOuts`
* Change the `Tx l era` argument of `getDijkstraScriptsProvided` to `Tx TopTx era`
* Add `dsattUTxO` to `DijkstraStAnnTopTx`
* Add `exUnitsDijkstraStAnnTx`
* Add `dsattExUnits` to `DijkstraStAnnTopTx`
* Add `refScriptsSizeDijkstraStAnnTx`
* Add `dsattRefScriptsSize` to `DijkstraStAnnTopTx`
* Change `Environment` of `BBODY` rule from `Shelley.BbodyEnv` to the Dijkstra-specific `BbodyEnv`
* Add `BbodyEnv`
* Add `mkDijkstraBlockEnv`
* Add `DijkstraApplyBlock` type class, an extension of `ApplyBlock` that applies an `EndorserBlock` with the `EB` rule:
  - Add `applyEndorserBlock` method
  - Add `DijkstraApplyBlock h DijkstraEra` instance
  - Add `applyEndorserBlockEither`, `applyEndorserBlockNoValidation` and `EndorserBlockTransitionError`
* Do not require the witnesses of the owners for a stake pool re-registration that changes nothing but the BLS key:
  - Add `validateDijkstraNeededWitnesses`
  - Add `poolOwnersWitnessRequired`
  - Add the `EraCertState` constraint to the `STS` instance of `SUBUTXOW`
* Generalize the `wireSizeTxF` re-export and remove the `binaryUpgradeTx` re-export from `Cardano.Ledger.Dijkstra.Core`
* Replace `TranslateEra DijkstraEra (Tx TopTx)` with `TranslateEra DijkstraEra MempoolTx`
* Add `EncCBOR`, `ToCBOR` and annotator `DecCBOR` instances for `MempoolTx DijkstraEra` using the mempool transaction format
* Change the `EncCBOR`, `ToCBOR` and annotator `DecCBOR` instances for `Tx TopTx DijkstraEra` and `DijkstraTx TopTx era` to use the block transaction format
* Remove `certsTx` from `SubCertsEnv`
* Change the `STS` state of `LEDGER` and `MEMPOOL` rules to `LedgerStateWithLimits`
* Add `LEIOSCERT` rule, `LeiosCertEnv` and `DijkstraLeiosCertPredFailure`
* Add `LeiosCertFailure` and `LeiosCertWithoutEbAnnouncement` constructors to `DijkstraBbodyPredFailure`
* Add `PredicateFailure (EraRule "LEIOSCERT" era)` constraints to the `Eq`, `Ord`, `Show`, `NFData`, `EncCBOR` and `DecCBOR` instances for `DijkstraBbodyPredFailure`
* Replace the `ConwayEraPParams era` constraint on the `STS (BBODY era)` instance with `DijkstraEraPParams era`, and add `Embed (EraRule "LEIOSCERT" era) (EraRule "BBODY" era)` and the `Environment`, `State` and `Signal` equalities for `EraRule "LEIOSCERT" era` to it
* Replace the generic `Embed ledgers (BBODY era)` instance with `Embed (Babbage.LEDGERS era) (BBODY era)`, and add `Embed (LEIOSCERT era) (BBODY era)`
* Add `InjectRuleFailure` instances that inject `DijkstraSubPoolPredFailure` into the `SUBCERTS`, `SUBENTITIES`, `SUBLEDGER`, `SUBLEDGERS` and `LEDGER` rules
* Add `SafeToHash` instance for `DijkstraBlockBody`
* Add the `EB` and `EBLEDGERS` rules
* Add `mkBasicEndorserBlock` to `EraEndorserBlock`
* Remove the `StakePoolCostTooLowPOOL` predicate failure
* Add `getDijkstraMinFeeTxUtxo` and use it in `getMinFeeTxUtxo`
* Add `DecCBOR (Annotator (DijkstraEbReferences era))` and `ToCBOR (DijkstraEbReferences era)`, so that `DijkstraEbReferences` can be decoded without the full input at hand, eg from the network
* Add `LeiosCertBlockHeaderFlagMismatch` and `LeiosCertBlockBodyHasTxs` constructors to `DijkstraBbodyPredFailure`
* Rename `decodeDijkstraTopTx` to `decodeDijkstraTopTxInMempool`
* Remove the `DijkstraEraTx` type class and its `hashTx` method in favour of `HashAnnotated (Tx TopTx DijkstraEra) EraIndependentTx`
* Add `DijkstraTopTx` and `DijkstraTopTxRaw`
* Replace the `DijkstraTx` constructor of `DijkstraTx TopTx era`, and its `dtBody`, `dtWits`, `dtIsPhase2Valid` and `dtAuxData` fields, with the `DijkstraTopTx` constructor
* Add `SafeToHash` and `HashAnnotated` instances for `DijkstraTx TopTx era`, and a `SafeToHash` instance for `Tx TopTx DijkstraEra`
* Replace the `AlonzoEraTx era` constraint with `SafeToHash (Tx TopTx era)` on `toCBORForBlockInclusion`, on the `DijkstraBlockBody` pattern and on `EncCBOR (DijkstraBlockBodyRaw era)`, and with `Era era` and `SafeToHash (Tx TopTx era)` on `mkBasicBlockBodyDijkstra`
* Add `BlsKeyAlreadyRegistered` constructor to `DijkstraPoolPredFailure`
* Change the field type of `RequiredTopLevelGuardsNotSupported` to `NonEmptySet (Credential Guard)`
* Add `Cardano.Ledger.Dijkstra.Block.Endorser`, with `DijkstraEndorserBlock`, `DijkstraEbReferences` and related types, the `EraEndorserBlock` class with the `EbReferences` and `EndorserBlock` type families, and the `EbReferences` pattern synonym
* Extend `DijkstraEraForecast` with Peras protocol parameters
* Validate the treasury value and the reference scripts size in `LEDGER`, and the treasury value in `SUBLEDGER`, regardless of phase-2 validity
* Add `POOLREAP` rule for Dijkstra:
  - Add `Cardano.Ledger.Dijkstra.Rules.PoolReap` module
  - Change `EraRule "POOLREAP" DijkstraEra` from `Shelley.POOLREAP` to `POOLREAP`
  - Add `EraRuleEvent "POOLREAP" DijkstraEra` type instance
* Add `DijkstraEraForecast`, exposing the Leios voting committee and the Leios protocol parameters from a forecast
* Replace the reused `BabbageForecast` with `DijkstraForecast`, which additionally carries the Leios voting committee and the Leios protocol parameters, and instantiates `DijkstraEraForecast`
* Add `getDijkstraSupplementalDataHashes` and use it for `getSupplementalDataHashes`, so that,
  outside legacy mode, a top-level transaction can supply datums for the outputs and reference
  inputs of its sub-transactions
* Add `kesMaxKeyAgeEpochs` to compute how many epochs a registered Leios voting key (CIP-0164) stays valid from the KES parameters
* Change `seatInitialLeiosCommittee` to accept a `TransitionConfig` and also seat the Leios voting committee (CIP-0164) in the set and go snapshots
* Add `Embed (SNAP era) (TICKF era)` instance, so that `TICKF` runs the Dijkstra `SNAP` rule
* Change `eraMaxLanguage` to `PlutusV4`
* Rename `requiredTopLevelGuardsL` to `requiredTopLevelGuardsTxBodyL`
* Export `transGuardingTopTxInfo`, `transProposal`, `transVotingProcedures`, `transTxInInfoV4`, `transTxOutV4`, `transWithdrawals` and `transDirectDeposits` from `Cardano.Ledger.Dijkstra.TxInfo`

### `cddl`

* Limit the number of transactions in the `block_body` rule to `maxTxsPerBlock`
* Change the `bls_key` rule to uncompressed points: `bls_pubkey` is now 192 bytes and `bls_possession_proof` 96 bytes
* Add the `eb_references` rule, a `nonempty_omap_sized16` from transaction hash to transaction size

### `testlib`

* Add `InjectRuleFailure "EB"` superclasses for `EbTxsCountMismatch`, `EbTxHashMismatch` and `EbTxSizeMismatch` to `DijkstraEraImp`, and `Arbitrary` and `ToExpr` instances for them
* Add `exampleLeiosVerificationKey`, `exampleLeiosSigningKey`
* Add `ToExpr` instance for `TransitionConfig DijkstraEra`, `UpgradeDijkstraPParams` and `DijkstraGenesis`
* Add `InjectRuleFailure "EB"` superclasses for `EbTxsSizeTooBig`, `EbExUnitsTooBig` and `EbRefScriptsSizeTooBig` to `DijkstraEraImp`, and `Arbitrary` and `ToExpr` instances for them
* Add `EraSpec` instance for `DijkstraEra` into new `Test.Cardano.Ledger.Dijkstra.Spec` module
* Add `submitBlockWithLeiosCert` and `submitFailingBlockWithLeiosCert`
* Add `withForecastHorizon`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.EpochSpec`
* Add `InjectRuleFailure "EB"` superclasses for `EbTxsSizeTooBig`, `EbExUnitsTooBig` and `EbRefScriptsSizeTooBig` to `DijkstraEraImp`, and `Arbitrary` and `ToExpr` instances for them
* Add `EraEndorserBlockBuilder` superclass to `DijkstraEraImp`
* Add `announceEndorserBlock`
* Add `InjectRuleFailure "EB"` superclasses for `EbWasNotAnnounced`, `EbReferencesSizeTooBig`, `EbAnnouncementSlotMismatch`, `EbAnnouncementHashMismatch`, `EbAnnouncementSizeMismatch` and `EbAlreadyApplied`, and the `Show (PredicateFailure (EraRule "EBLEDGERS" era))` superclass, to `DijkstraEraImp`
* Add `Arbitrary` and `ToExpr` instances for `EbWasNotAnnounced`, `EbReferencesSizeTooBig`, `EbAnnouncementSlotMismatch`, `EbAnnouncementHashMismatch`, `EbAnnouncementSizeMismatch` and `EbAlreadyApplied`
* Add `roundTripDijkstraCommonSpec` and `roundTripDijkstraEraTypesSpec`
* Add `EraEndorserBlock`, `Arbitrary (EbReferences era)` and `DecCBOR (EbReferences era)` as superclasses of `DijkstraEraTest`
* Add `DijkstraApplyBlock TestBlockHeader era`, `EncCBOR (PredicateFailure (EraRule "EB" era))` and `DecCBOR (PredicateFailure (EraRule "EB" era))` superclasses to `DijkstraEraImp`
* Add `Arbitrary` and `DecCBOR` instances for `MempoolTx DijkstraEra`
* Change the `DecCBOR` instances for `Tx TopTx DijkstraEra` and `DijkstraTx TopTx DijkstraEra` to use the block transaction format
* Add `setupLeiosCommittee` and `mkLeiosCert`
* Add `InjectRuleFailure "BBODY" DijkstraLeiosCertPredFailure era` superclass to `DijkstraEraImp`
* Add `Arbitrary` and `ToExpr` instances for `DijkstraLeiosCertPredFailure`
* Add `Arbitrary (PredicateFailure (EraRule "LEIOSCERT" era))` and `ToExpr (PredicateFailure (EraRule "LEIOSCERT" era))` constraints to the respective instances for `DijkstraBbodyPredFailure`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.LeiosCertSpec`
* Add `InjectRuleFailure "LEDGER" DijkstraSubPoolPredFailure era` and
  `InjectRuleFailure "LEDGER" DijkstraSubGovCertPredFailure era` as superclasses of `DijkstraEraImp`
* Add `InjectRuleFailure` instances that inject `DijkstraSubGovCertPredFailure` into the `SUBCERTS`, `SUBENTITIES`, `SUBLEDGER`, `SUBLEDGERS` and `LEDGER` rules
* Add `registerDRepSubTx`
* Re-export `goldenMapRedeemers` from `Test.Cardano.Ledger.Conway.Binary.Golden`
* Add `submitEndorserBlock`, `submitFailingEndorserBlock`, `makeEndorserBlock` and `mkEbReferencesAnnouncement`
* Add missing superclasses to `DijkstraEraImp`
* Add `Arbitrary` and `ToExpr` instances for `EbPredFailure` and `EbLedgersPredFailure`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.EbSpec`
* Add `ToExpr` instances for `DijkstraTopTx DijkstraEra` and `DijkstraTopTxRaw DijkstraEra`
* Add the `SafeToHash (Tx TopTx era)` constraint to `genSmallDijkstraTxsBlockBody`, and replace the `AlonzoEraTx era` constraint with it on `genSmallDijkstraCertBlockBody`
* Replace the `EraBlockBody era`, `AlonzoEraTx era` and `SafeToHash (TxWits era)` constraints on `Arbitrary (DijkstraBlockBody era)` with `SafeToHash (Tx TopTx era)`
* Add `Arbitrary` instance for `DijkstraEbReferences DijkstraEra`
* Add `DijkstraEraForecast` superclass to `DijkstraEraImp`
* Add `Test.Cardano.Ledger.Dijkstra.Translation.TranslatableGen` module with `genTranslatableTxWithNestedTxs`
* Change `Arbitrary (DijkstraTxCert era)` and `Arbitrary DijkstraDelegCert` to generate every constructor

## 0.5.0.0

* Require `Inject (AlonzoContextError era) (ContextError era)` constraint on `mkDijkstraStAnnTopTx`

## 0.4.0.0

* Introduce `DijkstraPoolPredFailure` as the predicate failure type for the Dijkstra era's
  `POOL` rule, replacing `ShelleyPoolPredFailure`:
  - `EraRuleFailure "POOL" DijkstraEra` is now `DijkstraPoolPredFailure DijkstraEra`
  - Add `BLSKeyInvalidProofOfPossession` constructor to `DijkstraPoolPredFailure`
  - Verify BLS proof of possession when (re-)registering a pool with a BLS key set
* Add `refInputsCostPerMultiAssetPolicy` and `refInputsCostPerDatumByte` protocol parameters:
  - Add `dppRefInputsCostPerMultiAssetPolicy` and `dppRefInputsCostPerDatumByte` fields to `DijkstraPParams`
  - Add `udppRefInputsCostPerMultiAssetPolicy` and `udppRefInputsCostPerDatumByte` fields to `UpgradeDijkstraPParams`
  - Add `hkdRefInputsCostPerMultiAssetPolicyL` and `hkdRefInputsCostPerDatumByteL` to `DijkstraEraPParams`
  - Add `ppRefInputsCostPerMultiAssetPolicyL`, `ppRefInputsCostPerDatumByteL`, `ppuRefInputsCostPerMultiAssetPolicyL` and `ppuRefInputsCostPerDatumByteL`
* Add the Peras protocol parameters:
  - `perasMinCandidateBlockAge`
  - `perasCertBoost`
  - `perasTargetCommitteeSize`
  - `perasBootstrapRound`
  - `perasHealingFactor`
  - `perasQuorumThresholdSafetyMargin`
* Add `HeaderProtVerTooLow` constructor to `DijkstraBbodyPredFailure`
* Change `BBODY` signal to `LeiosBbodySignal`
* Remove `DijkstraBbodySignal` in favor of new `LeiosBbodySignal`
* Remove `DijkstraEraBlockHeader` in favor of new `LeiosEraBlockHeader` type class.
* Make sure `validatePerasCert` always returns `False`, thus effectively disabling unimplemented
  `Peras` specific certificate in the block body.
* Add `DijkstraEraTx` type class with `hashTx` function.
* Add `ConwayEraPParams` as a superclass `DijkstraEraPParams`.
* Evaluate Plutus scripts and propagate script collection errors across the full transaction batch.
* Include subtransaction execution units in transaction and block limits and minimum script fees.
* Remove `WithdrawalsExceedAccountBalance` constructor from `DijkstraUtxoPredFailure`
* Add `WithdrawalAccountsMissingFromOriginal` constructor to `EntitiesPredFailure`
* Rename `EntitiesPredFailure` constructors:
  - `MissingAccountsInWithdrawals` to `WithdrawalAccountsMissing`
  - `IncompleteWithdrawals` to `WithdrawalAmountsInexactInLegacyMode`
  - `ExceededBalancesInWithdrawals` to `WithdrawalAmountsExceedingOriginalBalance`
  - `WrongNetworkInWithdrawals` to `WithdrawalAddressesWithWrongNetwork`
  - `MissingAccountsInDirectDeposits` to `DirectDepositAccountsMissing`
  - `WrongNetworkInDirectDeposits` to `DirectDepositAddressesWithWrongNetwork`
* Rename `SubEntitiesPredFailure` constructors:
  - `SubMissingAccountsInWithdrawals` to `SubWithdrawalAccountsMissing`
  - `SubMissingOriginalAccountsInWithdrawals` to `SubWithdrawalAccountsMissingFromOriginal`
  - `SubWrongNetworkInWithdrawals` to `SubWithdrawalAddressesWithWrongNetwork`
  - `SubMissingAccountsInDirectDeposits` to `SubDirectDepositAccountsMissing`
  - `SubWrongNetworkInDirectDeposits` to `SubDirectDepositAddressesWithWrongNetwork`
* Add `POOL` rule type and add `poolTransition` to `Cardano.Ledger.Dijkstra.Rules.Pool`
* Add `AlonzoEraTransition` instance for `DijkstraEra`
* Re-export `GuardingPurpose` from `Cardano.Ledger.Dijkstra.Core` for consistency with prior eras.
* Adapt to `plutus-ledger-api` v1.38: remove `txInfoFee` from PV4 `TxInfo`, convert `txInfoValidRange` via `transPOSIXTimeRange`, use `Credential` instead of `AccountId` for withdrawals and direct deposits
* Add `era` parameter to `PoolCert`s
* Enforce `accountBalanceIntervals` in `ENTITIES` and `SUBENTITIES`, and `startingAccountBalanceIntervals` in `ENTITIES`:
  - Add `validateAccountBalanceIntervals` and `validateStartingAccountBalanceIntervals`
  - Add `WrongNetworkInAccountBalanceIntervals`, `MissingAccountsInAccountBalanceIntervals`, and `BalancesOutsideAccountBalanceIntervals` to `EntitiesPredFailure`
  - Add `WrongNetworkInStartingAccountBalanceIntervals`, `MissingAccountsInStartingAccountBalanceIntervals`, and `BalancesOutsideStartingAccountBalanceIntervals` to `EntitiesPredFailure`
  - Add `SubWrongNetworkInAccountBalanceIntervals`, `SubMissingAccountsInAccountBalanceIntervals`, and `SubBalancesOutsideAccountBalanceIntervals` to `SubEntitiesPredFailure`
* Key `AccountBalanceIntervals` by `AccountAddress` (reward account) instead of `AccountId` (bare credential), consistent with `withdrawals`/`direct_deposits`:
  - Change `AccountBalanceIntervals` to `Map AccountAddress (AccountBalanceInterval era)`
* Restructure `EntitiesEnv`:
  - Remove `eePlutusLegacyMode` and `eeCertsEnv` fields
  - Add `eeCurrentEpoch`, `eePParams`, `eeCurrentCommittee`, `eeCommitteeProposals`, `eeOriginalAccounts`
* Change the `STS` `Signal` of `ENTITIES` to `StAnnTx TopTx era`
* Add `localProducedValue` helper in `UTxO` module
* Add `ValueNotConservedInLegacy` constructor to `DijkstraUtxoPredFailure`
* Change the block body serialization: each transaction in a block now carries its `is_valid` flag as the trailing element and the `invalid_transactions` field was removed from the block body:
  - Add `toCBORForBlockInclusion` and `decodeDijkstraTopTxInBlock`
  - Change `decodeDijkstraTopTx` to only decode the mempool format, by removing its `Bool` parameter
  - Remove `alignedValidFlags`
* Add a Dijkstra `EPOCH` rule
  - Take the stake snapshot at the end of the transition after stake pool and governance-action refunds and treasury withdrawals are applied, so that stake pool voting stake is consistent with DRep voting stake (#5014)
* Add a Dijkstra `SNAP` rule that runs Shelley's snapshot rotation and then seats the Leios voting committee (CIP-0164) on the fresh mark snapshot: the top `leiosCommitteeSize` pools by stake, carrying their registered BLS keys
* Add `localProducedValue` helper in `UTxO` module
* Add `ValueNotConservedInLegacyInLegacyMode` constructor to `DijkstraUtxoPredFailure`
* Rename:
  - `DijkstraUtxoEnv` -> `UtxoEnv` and add `uePState` field
  - `dueSlot` -> `ueSlot`
  - `duePParams` -> `uePParams`
  - `dueCertState` -> `ueOriginalCertState`
  - `dueOriginalUtxo` -> `ueOriginalUtxo`
* Add `ScriptHashNotFoundForPurpose` constructor to `DijkstraContextError`
* Change `PointerPresentInOutput` constructor of `DijkstraContextError` to contain a `TxOutSource` instead of `NonEmpty (TxOut era)`
* Add `udppPlutusV4CostModel` field to `UpgradeDijkstraPParams`
* Add `HKDSemialign` constraint to `upgradeDijkstraPParams`
* Add `EncCBOR`, `ToCBOR` for `Block`
* Add `DecCBOR` instances for `Annotator Block`
* Remove `EncCBORGroup` instance for `DijkstraBlockBody`
* Add the `maxPledgeLeverage` protocol parameter (serializes as `nonnegative_interval / nil`):
  - Add `dppMaxPledgeLeverage` field to `DijkstraPParams`
  - Add `udppMaxPledgeLeverage` field to `UpgradeDijkstraPParams`
  - Add `hkdMaxPledgeLeverageL` to `DijkstraEraPParams`
  - Add `ppMaxPledgeLeverageL` and `ppuMaxPledgeLeverageL`
* Add `validateMissingAccountsInDirectDeposits`
* Remove `SubExceededBalancesInWithdrawals` constructor from `SubEntitiesPredFailure`
* Add `SubMissingOriginalAccountsInWithdrawals` constructor to `SubEntitiesPredFailure`
* Add `SubEntitiesEnv` and use it as `Environment` in the `SUBENTITIES` `STS` instance
* Change the `STS` `Signal` of `SUBENTITIES` to `Tx SubTx era`
* Add `sleOriginalAccounts` to `SubLedgerEnv`
* Memoize `getScriptsHashesNeeded` for subtransactions:
  - Add `dsastScriptsHashesNeeded` field to `DijkstraStAnnTx SubTx`, holding `Set ScriptHash`
  - Add `scriptsHashesNeededStAnnTx` method to `DijkstraEraUTxO`
* Add `minPoolMargin` protocol parameter (CIP-0023):
  - Add `dppMinPoolMargin` to `DijkstraPParams`
  - Add `udppMinPoolMargin` to `UpgradeDijkstraPParams`
  - Add `hkdMinPoolMarginL` to `DijkstraEraPParams`
  - Add `ppMinPoolMarginL` and `ppuMinPoolMarginL`
  - Override `ppMinPoolMarginG` in `EraPParams` instance
* Add the nine Leios protocol parameters of CIP-164:
  - Add `dppLeiosAnnouncementPeriodLength`, `dppLeiosVotePeriodLength`,
    `dppLeiosDiffusionPeriodLength`, `dppLeiosCommitteeSize`, `dppLeiosQuorumStakeThreshold`,
    `dppMaxEndorserBlockReferencesSize`, `dppMaxEndorserBlockTxsSize`,
    `dppMaxEndorserBlockExUnits`, `dppMaxRefScriptSizePerEndorserBlock` to `DijkstraPParams`
  - Add corresponding fields to `UpgradeDijkstraPParams`
  - Add corresponding HKD lenses, pp/ppu lenses to `DijkstraEraPParams`

### `cddl`

* Add a field for `plutus_v4_script`s in `transaction_witness_set`
* Add `refInputsCostPerMultiAssetPolicy` and `refInputsCostPerDatumByte` entries (tags 55-56) in `protocol_param_update`
* Add Peras protocol parameter entries (tags 49-54) in `protocol_param_update`
* Rename the `eb_announcement` rule to `eb_references_announcement`
* Add `header_version_info` rule and use it in `header_body` in place of `protocol_version`
* Key `account_balance_intervals` and `starting_account_balance_intervals` by `reward_account` instead of `credential`
* Replace the `transaction` and `transaction_mempool` rules with `block_transaction` and `mempool_transaction`
* Remove the `invalid_transactions` rule and drop the field from `block_body`
* Add `HuddleRule "vrf_cert"` instance
* Add Leios protocol parameter entries (tags 40-48) in `protocol_param_update`
* Add `max_pledge_leverage` rule and its entry in `protocol_param_update`

### `testlib`

* Fix `Arbitrary` instance for `DijkstraPoolPredFailure` to preserve the CBOR round-trip
  invariant of `StakePoolRetirementWrongEpochPOOL`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.SubLedgerSpec`
* Add `declareTreasurySubTx`
* Add `InjectRuleFailure "LEDGER" DijkstraSubLedgerPredFailure era` as a superclass of `DijkstraEraImp`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.BbodySpec`
* Add `DijkstraEraBlockBody era` and `InjectRuleFailure "BBODY" DijkstraBbodyPredFailure era` superclasses to `DijkstraEraImp`
* Add `switchTxToPhase2InvalidLegacyMode`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.MempoolSpec`
* Add `submitFailingMempoolTx` and `expectMempoolRejection`
* Add `ToExpr` instance for `ApplyTxError DijkstraEra`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.SubGovSpec`
* Add `voteSubTx`
* Add `InjectRuleFailure "LEDGER" DijkstraGovPredFailure era` and
  `InjectRuleFailure "LEDGER" DijkstraSubGovPredFailure era` as superclasses of `DijkstraEraImp`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.SubUtxoSpec`
* Add `submitFailingSubTx`
* Preserve explicitly supplied redeemers when fixing up subtransactions.
* Add `InjectRuleFailure "LEDGER" DijkstraSubUtxowPredFailure era` as a superclass of `DijkstraEraImp`
* Add `mkTopTxWithSubTxs`, `traverseSubTxs` and `withPostFixupSubTxs`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.SubUtxowSpec`
* Add `switchTxToLegacyMode` helper
* Add `balanceSubTransactions`
* Expose `fixupSubTransactions`
* Add `Inject (DijkstraContextError era) (ContextError era)` as a superclass of `DijkstraEraTest`
* Add `DecCBOR` instance for `Block`
* Add `DijkstraEraPParams` as a superclass of `DijkstraEraTest`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.PoolSpec`

## 0.3.0.0

* Add `Ord` instances for `DijkstraBbodyPredFailure`, `DijkstraGovCertPredFailure`,
  `DijkstraGovPredFailure`, `DijkstraLedgerPredFailure`, `DijkstraMempoolPredFailure`,
  `DijkstraSubCertPredFailure`, `DijkstraSubCertsPredFailure`, `DijkstraSubDelegPredFailure`,
  `DijkstraSubGovCertPredFailure`, `DijkstraSubGovPredFailure`, `DijkstraSubLedgerPredFailure`,
  `DijkstraSubLedgersPredFailure`, `DijkstraSubPoolPredFailure`, `DijkstraSubUtxoPredFailure`,
  `DijkstraSubUtxowPredFailure`, `DijkstraUtxoPredFailure`, `DijkstraUtxowPredFailure`
* Add `Ord` instances for `DijkstraContextError`, `DijkstraNativeScriptRaw`, `DijkstraNativeScript`,
  `PerasCert`
* Rename constructors of `SubEntitiesPredFailure`:
  - `SubWithdrawalsMissingAccounts` -> `SubMissingAccountsInWithdrawals`
  - `SubWithdrawalAmountsExceedAccountBalances` -> `SubExceededBalancesInWithdrawals`
  - `SubDirectDepositsToMissingAccounts` -> `SubMissingAccountsInDirectDeposits`
* Add `SubWrongNetworkInWithdrawals` and `SubWrongNetworkInDirectDeposits` constructors to `SubEntitiesPredFailure`
* Rename constructors of `EntitiesPredFailure`:
  - `WithdrawalsMissingAccounts` -> `MissingAccountsInWithdrawals`
  - `WithdrawalAmountsExceedAccountBalances` -> `ExceededBalancesInWithdrawals`
  - `DirectDepositsToMissingAccounts` -> `MissingAccountsInDirectDeposits`
* Add `WrongNetworkInWithdrawals` and `WrongNetworkInDirectDeposits` constructors to `EntitiesPredFailure`
* Add `validateWrongNetworkInDirectDeposit`
* Remove `WrongNetworkWithdrawal` and `WrongNetworkInDirectDeposit `constructors from `DijkstraUtxoPredFailure`
* Remove `SubWrongNetworkWithdrawal` and `SubWrongNetworkInDirectDeposit` constructors from `DijkstraSubUtxoPredFailure`
* Remove `sleTxIx` from `SubLedgerEnv`
* Rename the phase-2 validity field on `DijkstraTx`: `dtIsValid` -> `dtIsPhase2Valid`
* Add `dsattPlutusRunnableCache` field to `DijkstraStAnnTx TopTx`, holding `Map ScriptHash (SupportedPlutusRunnable era)`
* Restrict `dijkstraCertsTotalDepositsTxBody` to `TxBody TopTx era` type
* Add `encodeLeiosCert`, `decodeLeiosCert`
* Add `startingAccountBalanceIntervals` to the top-level transaction body:
  - Add `startingAccountBalanceIntervalsTxBodyL` to the `DijkstraEraTxBody` typeclass
  - Add `dtbStartingAccountBalanceIntervals` to `TxBody`
  - Add `dtbrStartingAccountBalanceIntervals` to `DijkstraTxBodyRaw`
  - Add `startingAccountBalanceIntervalsDijkstraTxBodyRawL`
* Add `dsastPlutusRunnableCache` field to `DijkstraStAnnTx SubTx` and `dsattPlutusRunnableCache` field to `DijkstraStAnnTx TopTx`, holding `Map ScriptHash (SupportedPlutusRunnable era)`
* Change `EraRule "LEDGERS" DijkstraEra` from `Shelley.LEDGERS` to `Babbage.LEDGERS`
* Add `TranslateEra` instance for `SnapShots`
* Add `dijkstraConsumed` and `validateValueNotConservedUTxO`
* Add `AccountBalanceExact` constructor to `AccountBalanceInterval`
* Make `requiredTopLevelGuards` available on the top-level transaction body:
  - Change the type of `requiredTopLevelGuardsL` to `Lens' (TxBody l era) (Map (Credential Guard) (StrictMaybe (Data era)))`
  - Change the type of `requiredTopLevelGuardsDijkstraTxBodyRawL` to `Lens' (DijkstraTxBodyRaw l era) (Map (Credential Guard) (StrictMaybe (Data era)))`
  - Add `dtbRequiredTopLevelGuards` to `TxBody`
  - Add `dtbrRequiredTopLevelGuards` to `DijkstraTxBodyRaw`
* Add `MalformedGuardDatums` constructor to `DijkstraUtxowPredFailure`
* Add `validateGuardDatums`
* Add `RequiredTopLevelGuardsNotSupported` constructor to `DijkstraContextError`
* Add `SubEntitiesEvent` to `DijkstraSubLedgerEvent`
* Remove `SubCertsEvent` from `DijkstraSubLedgerEvent`
* Add `SubEntitiesFailure` to `DijkstraSubLedgerPredFailure`
* Remove constructors from `DijkstraSubLedgerPredFailure`:
  - `SubCertsFailure`
  - `SubWdrlNotDelegatedToDRep`
* Add `plutusLegacyModeStAnnTxG` method to `DijkstraEraUTxO`
* Remove constructors from `DijkstraLedgerPredicateFailure`:
  - `DijkstraCertsFailure`
  - `DijkstraWdrlNotDelegatedToDRep`
  - `DijkstraWithdrawalsMissingAccounts`
  - `DijkstraIncompleteWithdrawals`
* Remove `CertsEvent` constructor from `DijkstraLedgerEvent`
* Add:
  - `SUBENTITIES` and `STS` instance for it
  - `SubEntitiesPredFailure`
  - `SubEntitiesEvent`
* Add:
  - `ENTITIES` and `STS` instance for it
  - `EntitiesPredFailure`
  - `EntitiesEvent`
  - `EntitiesEnv`
* Rename `DijkstraRewarding` to `DijkstraWithdrawing` and deprecate the old name
* Rename rule types and deprecate the old names:
  - `DijkstraBBODY` -> `BBODY`
  - `DijkstraCERT` -> `CERT`
  - `DijkstraGOV` -> `GOV`
  - `DijkstraGOVCERT` -> `GOVCERT`
  - `DijkstraLEDGER` -> `LEDGER`
  - `DijkstraMEMPOOL` -> `MEMPOOL`
  - `DijkstraSUBCERT` -> `SUBCERT`
  - `DijkstraSUBCERTS` -> `SUBCERTS`
  - `DijkstraSUBDELEG` -> `SUBDELEG`
  - `DijkstraSUBGOV` -> `SUBGOV`
  - `DijkstraSUBGOVCERT` -> `SUBGOVCERT`
  - `DijkstraSUBLEDGER` -> `SUBLEDGER`
  - `DijkstraSUBLEDGERS` -> `SUBLEDGERS`
  - `DijkstraSUBPOOL` -> `SUBPOOL`
  - `DijkstraSUBUTXO` -> `SUBUTXO`
  - `DijkstraSUBUTXOW` -> `SUBUTXOW`
  - `DijkstraUTXO` -> `UTXO`
  - `DijkstraUTXOW` -> `UTXOW`
* Add `DijkstraEraUTxO` type class with `subTransactionsStAnnTx` method
* Add `TranslateEra` instance for `DijkstraEra VState`
* Fix `TranslateEra` instance for `DijkstraEra CertState`
* Add `GuardScriptHashesNotSupported` constructor to `DijkstraContextError`
* Add `decodeDijkstraTopTx`
* Change `Signal` to `StAnnTx TopTx era` for: `DijkstraLEDGER`, `DijkstraMEMPOOL`, `DijkstraUTXOW`, `DijkstraUTXO`
* Change `Signal` to `StAnnTx SubTx era` for: `DijkstraSUBLEDGER`, `DijkstraSUBUTXOW`, `DijkstraSUBUTXO`
* Change `DijkstraSUBLEDGERS` `Signal` to `[StAnnTx SubTx era]`
* Add `WithdrawalsExceedAccountBalance` to `DijkstraLedgerPredFailure`
* Removed `DijkstraSpendingOutputFromSameTx` from `DijkstraLedgerPredFailure`
* Added `batchNonDistinctRefScriptsSize`
* Add `guardDijkstraFeaturesForPlutusV1toV3`
* Add `DirectDepositsNotSupported` and `AccountBalanceIntervalsNotSupported` constructors to `DijkstraContextError`
* Add `SubTxContextError`
* Add `DijkstraStAnnTx`
* Add `scriptsProvidedDijkstraStAnnTx`
* Add `mkDijkstraStAnnTopTx`
* Remove `ToCBOR` and `FromCBOR` instances for `DijkstraGovPredFailure`
* Add `getDijkstraScriptsProvided`
* Add `MissingRequiredGuards` constructor to `DijkstraUtxowPredFailure`
* Add `DijkstraUtxoEnv` and use it as `Environemnt` in `STS` instance of `UTXOW`
* Refactor `DijkstraBlockBody` to use `MemoBytes` for memoized serialization
* Add `blockBodySize` implementation for `DijkstraEra`
* Add `DijkstraBlockBodyRaw`, `MkDijkstraBlockBody`
* Add `ApplyTick` instance for `DijkstraEra`
* Add `WrongNetworkInDirectDeposit` constructor to `DijkstraUtxoPredFailure`
* Add `SubWrongNetworkInDirectDeposit` constructor to `DijkstraSubUtxoPredFailure`
* Add `validateWrongNetworkInDirectDeposit`
* Add `checkPointerPresentInOutput`
* Add `UnsupportedScriptInSubTx` and `transFailUnsupportedScriptInSubTx`
* Remove `transPlutusPurposeV3` and `transPlutusPurposeV1V2`.
* `DijkstraTxInfoResult` changed its content type to `PlutusTxInfoResult`
* Add `EraForecast` instance for `DijkstraEra`.
* Deprecate `BHeaderView` in favour of `DijkstraEraBlockHeader` typeclass.
  - Add `PerasCert`, `PerasKey` and `validatePerasCert` to `Dijkstra.BlockBody` (moved from core).
  - Add `DijkstraEraBlockHeader` typeclass and the `DijkstraBbodySignal` GADT.
  - Remove `PrevEpochNonceNotPresent` from `DijkstraBbodyPredFailure`.
* Add `SubLedgerEnv` and `SubUtxoEnv`
* Remove `OutputTooSmallUTxO` constructor from `DijkstraUtxoPredFailure`
* Remove `SubOutputTooSmallUTxO` constructor from `DijkstraSubUtxoPredFailure`
* Remove `NoThunks` instances for all predicate failure types:
  - `DijkstraBbodyPredFailure`
  - `DijkstraGovPredFailure`
  - `DijkstraGovCertPredFailure`
  - `DijkstraLedgerPredFailure`
  - `DijkstraSubCertPredFailure`
  - `DijkstraSubCertsPredFailure`
  - `DijkstraSubDelegPredFailure`
  - `DijkstraSubGovPredFailure`
  - `DijkstraSubGovCertPredFailure`
  - `DijkstraSubLedgerPredFailure`
  - `DijkstraSubLedgersPredFailure`
  - `DijkstraSubPoolPredFailure`
  - `DijkstraSubUtxoPredFailure`
  - `DijkstraSubUtxowPredFailure`
  - `DijkstraUtxoPredFailure`
  - `DijkstraUtxowPredFailure`
* Remove `NoThunks` instance for `DijkstraContextError`
* Make `DijkstraContextError` constructors lazy
* Add `ToJSON` and `FromJSON` instances for
  - `DijkstraNativeScript era`
  - `AccountBalanceInterval era`
  - `TxBody TopTx DijkstraEra`
  - `TxBody SubTx DijkstraEra`
  - `Tx TopTx DijkstraEra`
  - `Tx SubTx DijkstraEra`
* Add `FromJSON` instance for
  - `DijkstraScript era`
  - `DijkstraDelegCert`
  - `DijkstraTxCert era`
* Export `dijkstraBasedEraNativeScriptToJSON` and `dijkstraBasedEraNativeScriptJSONParser` from `Cardano.Ledger.Dijkstra.Scripts`
* Remove DRep requirement for reward withdrawals
  - Remove `WdrlNotDelegatedToDRep` constructor from `EntitiesPredFailure`
  - Remove `SubWdrlNotDelegatedToDRep` constructor from `SubEntitiesPredFailure`

### `cddl`

* Add `eb_announcement` rule and extend `header_body` with `block_body_contains_leios_cert` and `eb_announcement` for the Leios block header
* Remove re-exported `genByteString`, `distinct`, `genHash28`, `majorProtocolVersionRule`, `ipRule` and `ipValidator`
* Remove `dijkstraProtocolVersionRule`
* Add `transaction_mempool` rule
* Add `peras_certificate`, `block_body`
* Extend `constr` CDDL rule to include tags 1280–1400 for Plutus `Data` constructor indexes
* Add optional `bls_key` field to `pool_params`
* Add `bls_key` rule with `bls_pubkey` (96 bytes) and `bls_possession_proof` (48 bytes)

### `testlib`

* Add `exampleBlsKey` to `Test.Cardano.Ledger.Dijkstra.Examples`
* Add `genSmallDijkstraBlockBody`
* Add to `Test.Cardano.Ledger.Dijkstra.Examples`:
  - `exampleDijkstraOnwardsEraPParams`
  - `exampleDijkstraOnwardsEraPParamsUpdate`
* Move `exampleDijkstraGenesis` from `Test.Cardano.Ledger.Dijkstra.ImpTest` to `Test.Cardano.Ledger.Dijkstra.Examples` (still re-exported from `ImpTest`).
* Make `Test.Cardano.Ledger.Dijkstra.Imp.spec` accept `Proxy era`
* Add `ToExpr` instance for `DijkstraBlockBody`
* Add `DecCBOR` instance for `DijkstraBlockBodyRaw`
* Add `genNonEmptyAccountBalanceIntervals`
* In `Test.Cardano.Ledger.Dijkstra.Examples`:
  - Remove `mkDijkstraBasedExampleTx`, `mkDijkstraBasedExampleTxBody`
  - Add `exampleDijkstraBasedTopTx`, `exampleDijkstraBasedSubTx`, `exampleDijkstraTx`, `exampleDijkstraGenesis`
* Move `exampleDijkstraGenesis` from `Test.Cardano.Ledger.Dijkstra.ImpTest` to `Test.Cardano.Ledger.Dijkstra.Examples`

## 0.2.0.0

* Expose `conwayToDijkstraUtxowPredFailure`
* Add `accountBalanceIntervalsTxBodyL` lens to `DijkstraEraTxBody` typeclass.
  - Add the corresponding field to both `TopTx` and `SubTx` levels of `TxBody`.
  - Add `AccountBalanceInterval` and `AccountBalanceIntervals` data types.
* Add `Generic` instance for `ApplyTxError`
* Change `ScriptsNotPaidUTxO` to use `NonEmptyMap TxIn (TxOut era)` instead of `UTxO era`
* Add `dijkstraToConwayDelegCert`
* Add:
  - `DijkstraLedgerEvent`
  - `DijkstraSubLedgersEvent`
  - `DijkstraSubLedgerEvent`
  - `DijkstraSubCertsEvent`
  - `DijkstraSubCertEvent`
  - `DijkstraSubPoolEvent`
  - `DijkstraSubGovEvent`
  - `DijkstraSubUtxowEvent`
  - `DijkstraSubUtxoEvent`
* Add `DijkstraLedgerEvent`
* Add `DirectDeposits` to transaction bodies at both (top and sub) levels.
  - Add `directDepositsTxBodyL` lens to the `DijkstraEraTxBody` typeclass.
* Add `DijkstraSpendingOutputFromSameTx` to `DijkstraLedgerPredFailure`, to report when a sub-tx-id is being spent within the same transaction.
* Add:
  - `DijkstraSUBCERT`
  - `DijkstraSUBCERTS`
  - `DijkstraSUBDELEG`
  - `DijkstraSUBGOV`
  - `DijkstraSUBGOVCERT`
  - `DijkstraSUBLEDGER`
  - `DijkstraSUBLEDGERS`
  - `DijkstraSUBPOOL`
  - `DijkstraSUBUTXOW`
  - `DijkstraSUBUTXO`
    and `STS` instances for them
* Add:
  - `DijkstraSubCertPredFailure`
  - `DijkstraSubCertsPredFailure`
  - `DijkstraSubDelegPredFailure`
  - `DijkstraSubGovPredFailure`
  - `DijkstraSubGovCertPredFailure`
  - `DijkstraSubLedgerPredFailure`
  - `DijkstraSubLedgersPredFailure`
  - `DijkstraSubPoolPredFailure`
  - `DijkstraSubUtxoPredFailure`
  - `DijkstraSubUtxowPredFailure`
* Add `DijkstraSubLedgersFailure` to `DijkstraLedgerPredFailure`
* Add `SubCertsEnv`
* Deprecate `InvalidPolicyHash` in favor of new `InvalidGuardrailsScriptHash`
* Move the `DijkstraMempoolFailure` constructor from `DijkstraLedgerPredFailure` to `DijkstraMempoolPredFailure`
* Add the `DijkstraMempoolPredFailure` predicate failure for the MEMPOOL rule
* Add `DijkstraApplyTxError` constructor for `ApplyTxError era`
* Renamed:
  - `dppMinFeeA` -> `dppTxFeePerByte`
  - `dppMinFeeB` -> `dppTxFeeFixed`
* Changed type of `dppMinFeeA` to `CoinPerByte`
* Change sets containing errors into `NonEmptySet` for `DijkstraGovPredFailure`, `DijkstraUtxoPredFailure`, `DijkstraUtxowPredFailure`
* Change all maps into `NonEmptyMap` for `DijkstraGovPredFailure` and `DijkstraLedgerPredFailure`
* Change Dijkstra BBODY rule to validate Peras certificates when present
* Add new block body predicate falures for Dijkstra:
  - `PrevEpochNonceNotPresent` for missing optional nonce needed for validation
  - `PerasCertValidationFailed` for certification validation failures
* Change all lists into `NonEmpty` for `DijkstraUtxoPredFailure`, `DijkstraUtxowPredFailure`
* Add `cddl` sub-library, and `generate-cddl` executable.
* Add `bhviewPrevEpochNonce` to `BHeaderView`
* Change `makeHeaderView` to expect an additional `Maybe Nonce`
* Add `dijkstraBbodyTransition` to the BBODY rule
* Add `DijkstraBlockBody` type and pattern
* Add `mkBasicBlockBodyDijkstra`
* Add `DijkstraEraBlockBody` class and instance for `DijkstraEraBlockBody`
* Add `EraBlockBody` instance for `DijkstraEra`
* Re-export `DijkstraBlockBody` from `Cardano.Ledger.Dijkstra.Core`
* Add `DijkstraUtxoPredFailure`
* Add `DijkstraUTXO`
* Changed the type of the following fields to `CompactForm Coin` in `DijkstraPParams`:
  - `dppMinFeeB`
  - `dppKeyDeposit`
  - `dppMinPoolCost`
  - `dppGovActionDeposit`
* Change some rule transitions to use Dijkstra's own rules instead of reusing Conway's:
  - `DijkstraBBODY`
  - `DijkstraGOV`
  - `DijkstraGOVCERT`
  - `DijkstraLEDGER`
  - `DijkstraMEMPOOL`
  - `DijkstraUTXO`
  - `DijkstraUTXOW`
* Change some rule predicate failures to use Dijkstra-era versions:
  - `DijkstraBbodyPredFailure` for the BBODY rule
  - `DijkstraGovPredFailure` for the GOV rule
  - `DijkstraGovCertPredFailure` for the GOVCERT rule
  - `DijkstraLedgerPredFailure` for the LEDGER rule
  - `DijkstraUtxoPredFailure` for the UTXO rule
  - `DijkstraUtxowPredFailure` for the UTXOW rule
* Add `requiredTopLevelGuardsDijkstraTxBodyRawL`
* Add `dstbRequiredTopLevelGuards` to `TxBody`
* Add `dstbrRequiredTopLevelGuards` to `DijkstraSubTxBodyRaw`
* Add `requiredTopLevelGuardsL` to `DijkstraEraTxBody` class
* Add `DijkstraContextError`
* Add `dtbSubTransactions` to `TxBody`
* Add `subTransactionsTxBodyL` method to `DijkstraEraTxBody` class
* Add `DijkstraTx` type with `DijkstraTx` and `DijkstraSubTx` constructors
* Add `DijkstraSubTxBody` constructor to `DijkstraTxBodyRaw`
* Add `TxLevel` argument to `Tx` and `TxBody`
* Add `HasEraTxLevel` instances for `Tx` and `TxBody`
* Add `EraTxLevel` instance
* Add `DijkstraNativeScript` and `DijkstraNativeScriptRaw` along with type instances
* Change `NativeScript` type family to `DijkstraNativeScript`
* Add `evalDijkstraNativeScript` to `Scripts` module
* Add `upgradeTimelock` to `Scripts` module
* Add `validateDijkstraNativeScript` to `Tx` module
* Add `RequireGuard` pattern to `Scripts` module
* Add `ConwayEraScript` constraint to `DijkstraEraScript`

### `cddl`

* Add `account_balance_intervals` to `transaction_body` and `sub_transaction_body`.
  - Add `accountBalanceInterval` and `accountBalanceIntervals` rules.
* Remove `account_registration_cert` and `account_unregistration_cert`.
* Add `directDepositsRule` to the transaction body.
* Constrain `protocol_version` minor field to `uint .size 4`.
* Renamed `policy_hash` to `guardrails_script_hash` in governance actions to avoid confusion with multi-asset policy IDs
* Move `cddl-files` to `cddl/data`.
* Add full `HuddleSpec`.

### `testlib`

* Add `Test.Cardano.Ledger.Dijkstra.Imp.LedgerSpec`
* Add `Test.Cardano.Ledger.Dijkstra.Imp.UtxoSpec`
* Remove `huddle-cddl` and the `CDDL` modules.
* Re-export `Test.Cardano.Ledger.Conway.Binary.Golden`
* Remove CDDL `certificate` redefinition to reuse from conway.
* Add CDDL exports for `plutus_v4_script`, `dijkstra_native_script`, `script_require_guard`
* Remove CDDL `protocol_version` redefinition
* Add `impDijkstraSatisfyNativeScript`
* Add `DijkstraEraTxBody` and `DijkstraEraScript` constraints to `DijkstraEraTest`

## 0.1.0.0

* First version. Released on an unsuspecting world.

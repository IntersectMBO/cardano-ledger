{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Dijkstra.ImpTest (
  module Test.Cardano.Ledger.Conway.ImpTest,
  DijkstraEraImp,
  impDijkstraSatisfyNativeScript,
  fixupSubTransactions,
  balanceSubTransactions,
  switchTxToLegacyMode,
  switchTxToPhase2InvalidLegacyMode,
  mkTopTxWithSubTxs,
  mkTopTxWithDistinctSubTxs,
  distinctSubTxs,
  traverseSubTxs,
  withPostFixupSubTxs,
  submitFailingSubTx,
  submitFailingMempoolTx,
  expectMempoolRejection,
  voteSubTx,
  declareTreasurySubTx,
  registerDRepSubTx,
  setupLeiosCommittee,
  mkLeiosCert,
  submitEndorserBlock,
  submitFailingEndorserBlock,
  makeEndorserBlock,
  makeEndorserBlockFrom,
  mkEbReferencesAnnouncement,
  announceEndorserBlock,
  announceEndorserBlockWith,
  forgeRbAnnouncingEndorserBlock,
  forgeRbAnnouncingEndorserBlockWith,
) where

import Cardano.Base.Typeable (Typeable)
import Cardano.Crypto.DSIGN (createPossessionProofDSIGN, deriveVerKeyDSIGN, signDSIGN)
import Cardano.Crypto.Hash.Class (hashToBytes)
import Cardano.Crypto.Leios (
  LeiosCert,
  LeiosSigningKey,
  aggregateLeiosCert,
  getLeiosSeatId,
  leiosSignContext,
 )
import Cardano.Ledger.Allegra.Scripts (
  pattern RequireTimeExpire,
  pattern RequireTimeStart,
 )
import Cardano.Ledger.Babbage.Collateral (collOuts)
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Binary (DecCBOR, EncCBOR)
import Cardano.Ledger.Block (
  Block,
  EbReferencesAnnouncement (..),
  ebReferencesAnnouncementBlockHeaderL,
 )
import Cardano.Ledger.Coin
import Cardano.Ledger.Compactible
import Cardano.Ledger.Conway.Governance (
  ConwayEraGov (..),
  GovActionId,
  Vote,
  Voter,
  VotingProcedure (..),
  VotingProcedures (..),
  committeeMembersL,
 )
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Conway.TxCert
import Cardano.Ledger.Credential
import Cardano.Ledger.Dijkstra (
  ApplyTxError,
  DijkstraApplyBlock,
  DijkstraEra,
  DijkstraEraForecast,
  EndorserBlockTransitionError (..),
  EraEndorserBlockBuilder,
  applyEndorserBlockEither,
 )
import Cardano.Ledger.Dijkstra.Block.Endorser (
  EbTransactions (..),
  EraEndorserBlock (..),
  pattern EbReferences,
 )
import Cardano.Ledger.Dijkstra.Block.Endorser.ReBuilder (EraEndorserBlockReBuilder)
import Cardano.Ledger.Dijkstra.BlockBody (DijkstraEraBlockBody)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Rules
import Cardano.Ledger.Dijkstra.Scripts (
  DijkstraNativeScript,
  evalDijkstraNativeScript,
  pattern RequireGuard,
 )
import Cardano.Ledger.Dijkstra.UTxO
import Cardano.Ledger.Plutus
import Cardano.Ledger.Shelley.API (mkStAnnTx)
import Cardano.Ledger.Shelley.LedgerState
import qualified Cardano.Ledger.Shelley.Rules as Shelley
import Cardano.Ledger.Shelley.Scripts (
  pattern RequireAllOf,
  pattern RequireAnyOf,
  pattern RequireMOf,
  pattern RequireSignature,
 )
import Cardano.Ledger.State
import Cardano.Ledger.Tools (ensureMinCoinTxOut)
import Cardano.Ledger.Val
import Control.Monad (foldM, forM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State (gets)
import Control.State.Transition.Extended (SingEP (..), ValidationPolicy (..))
import Data.Foldable
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.OMap.Strict as OMap
import Data.Sequence.Strict (StrictSeq)
import qualified Data.Set as Set
import qualified Data.SimpleOMap.Strict as SimpleOMap
import Data.Traversable (mapAccumM)
import Lens.Micro
import Lens.Micro.Extras (view)
import Test.Cardano.Ledger.BlockHeader (TestBlockHeader)
import Test.Cardano.Ledger.Conway.ImpTest
import Test.Cardano.Ledger.Core.Binary.RoundTrip (roundTripEraExpectation)
import Test.Cardano.Ledger.Dijkstra.Era
import Test.Cardano.Ledger.Dijkstra.Examples (exampleDijkstraGenesis)
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Plutus (ScriptTestContext (..))
import Test.Cardano.Ledger.Plutus.Examples (alwaysFailsWithDatum, alwaysSucceedsWithDatum)

instance ShelleyEraImp DijkstraEra where
  initGenesis = pure exampleDijkstraGenesis

  initNewEpochState = defaultInitNewEpochState $ \nes ->
    nes
      & nesEsL . epochStateGovStateL . committeeGovStateL %~ fmap updateCommitteeExpiry
    where
      updateCommitteeExpiry =
        committeeMembersL
          %~ fmap (const $ addEpochInterval (impEraStartEpochNo @DijkstraEra) (EpochInterval 15))

  impSatisfyNativeScript = impDijkstraSatisfyNativeScript

  modifyPParams = conwayModifyPParams

  fixupTx = dijkstraFixupTx
  impWitsPState tx = do
    pState <- getPState
    withBothTxLevels
      tx
      ( \topTx ->
          if topTx ^. isPhase2ValidTxL == Phase2Valid
            then foldM applyPoolRegistrations pState (topTx ^. bodyTxL . subTransactionsTxBodyL)
            else pure pState
      )
      (const (pure pState))
  impScriptsProvided utxo tx =
    withBothTxLevels tx (getScriptsProvided utxo) $ \subTx ->
      getScriptsProvided utxo (mkTopTxWithSubTxs [subTx])
  expectTxSuccess = impDijkstraExpectTxSuccess
  modifyImpInitProtVer = conwayModifyImpInitProtVer
  genRegTxCert = dijkstraGenRegTxCert
  genUnRegTxCert = dijkstraGenUnRegTxCert
  delegStakeTxCert = conwayDelegStakeTxCert
  topTxFromAnyLevel = dijkstraTopTxFromAnyLevel

dijkstraTopTxFromAnyLevel ::
  forall era. DijkstraEraImp era => (forall l. Typeable l => Tx l era) -> ImpTestM era (Tx TopTx era)
dijkstraTopTxFromAnyLevel atx = do
  let topTx = atx @TopTx
      isLegacy (_, _, ScriptTestContext plutus _) = plutusLanguage plutus < PlutusV4
  contexts <- impGetPlutusContexts topTx
  if any isLegacy contexts
    then pure topTx
    else
      elements
        [ mkTopTxWithSubTxs @era [atx]
        , topTx
        ]

impDijkstraExpectTxSuccess ::
  ( HasCallStack
  , AlonzoEraImp era
  , DijkstraEraTxBody era
  ) =>
  Tx TopTx era -> ImpTestM era ()
impDijkstraExpectTxSuccess tx = do
  utxo <- getsNES utxoL
  let allInputs = tx ^. bodyTxL . allInputsTxBodyF
      spendInputs =
        foldMap (view (bodyTxL . inputsTxBodyL)) (OMap.elems (tx ^. bodyTxL . subTransactionsTxBodyL))
          <> (tx ^. bodyTxL . inputsTxBodyL)
      collaterals = tx ^. bodyTxL . collateralInputsTxBodyL
      outputs =
        Map.toList . unUTxO $
          foldMap (txouts . view bodyTxL) (OMap.elems (tx ^. bodyTxL . subTransactionsTxBodyL))
            <> txouts (tx ^. bodyTxL)
      returns = Map.toList . unUTxO . collOuts $ tx ^. bodyTxL
  if tx ^. isPhase2ValidTxL == Phase2Valid
    then do
      impAnn "Spending inputs should be gone from UTxO" $
        expectUTxOContent utxo [(txIn, isNothing) | txIn <- Set.toList spendInputs]
      impAnn "Outputs should be in UTxO" $
        expectUTxOContent utxo [(txIn, (== Just txOut)) | (txIn, txOut) <- outputs]
      impAnn "Collateral return should not be in UTxO" $
        expectUTxOContent utxo [(txIn, isNothing) | (txIn, _txOut) <- returns]
    else do
      impAnn "Non-collateral inputs should still be in UTxO" $
        expectUTxOContent utxo [(txIn, isJust) | txIn <- Set.toList $ allInputs Set.\\ collaterals]
      impAnn "Outputs should not be in UTxO" $
        expectUTxOContent utxo [(txIn, isNothing) | (txIn, _txOut) <- outputs]
      impAnn "Collateral inputs should not be in UTxO" $
        expectUTxOContent utxo [(txIn, isNothing) | txIn <- Set.toList collaterals]
      impAnn "Collateral return should be in UTxO" $
        expectUTxOContent utxo [(txIn, (== Just txOut)) | (txIn, txOut) <- returns]

instance AllegraEraImp DijkstraEra

instance MaryEraImp DijkstraEra

instance AlonzoEraImp DijkstraEra

instance BabbageEraImp DijkstraEra

instance ConwayEraImp DijkstraEra

class
  ( ConwayEraImp era
  , DijkstraEraTest era
  , DijkstraEraForecast era
  , DijkstraEraBlockBody era
  , EraEndorserBlock era
  , EraEndorserBlockBuilder era
  , EraEndorserBlockReBuilder era
  , InjectRuleFailure "BBODY" DijkstraBbodyPredFailure era
  , InjectRuleFailure "BBODY" DijkstraLeiosCertPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraLedgerPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraPoolPredFailure era
  , InjectRuleFailure "LEDGER" EntitiesPredFailure era
  , InjectRuleFailure "LEDGER" SubEntitiesPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraUtxoPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraUtxowPredFailure era
  , InjectRuleFailure "MEMPOOL" DijkstraMempoolPredFailure era
  , InjectRuleFailure "MEMPOOL" DijkstraUtxoPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraSubUtxoPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraGovPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraSubGovPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraSubUtxowPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraSubPoolPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraSubDelegPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraSubLedgerPredFailure era
  , InjectRuleFailure "LEDGER" DijkstraSubGovCertPredFailure era
  , InjectRuleFailure "EB" EbPredFailure era
  , InjectRuleFailure "EB" EbWasNotAnnounced era
  , InjectRuleFailure "EB" EbReferencesSizeTooBig era
  , InjectRuleFailure "EB" EbAnnouncementSlotMismatch era
  , InjectRuleFailure "EB" EbAnnouncementHashMismatch era
  , InjectRuleFailure "EB" EbAnnouncementSizeMismatch era
  , InjectRuleFailure "EB" EbAlreadyApplied era
  , InjectRuleFailure "EB" EbTxsSizeTooBig era
  , InjectRuleFailure "EB" EbExUnitsTooBig era
  , InjectRuleFailure "EB" EbRefScriptsSizeTooBig era
  , Show (PredicateFailure (EraRule "EBLEDGERS" era))
  , Show (BlockBodyLimits era)
  , Show (StAnnTxCache era)
  , Inject (NonEmpty (Conway.PredicateFailure (EraRule "MEMPOOL" era))) (ApplyTxError era)
  , STS (EraRule "EB" era)
  , ToExpr (PredicateFailure (EraRule "EB" era))
  , EncCBOR (PredicateFailure (EraRule "EB" era))
  , DecCBOR (PredicateFailure (EraRule "EB" era))
  , EraRuleFailure "EB" era ~ PredicateFailure (EraRule "EB" era)
  , DijkstraApplyBlock TestBlockHeader era
  ) =>
  DijkstraEraImp era

instance DijkstraEraImp DijkstraEra

-- Partial implementation used for checking predicate failures
instance InjectRuleFailure "LEDGER" Shelley.ShelleyDelegPredFailure DijkstraEra where
  injectFailure = DijkstraEntitiesFailure . injectFailure @"ENTITIES"

instance InjectRuleFailure "ENTITIES" Shelley.ShelleyDelegPredFailure DijkstraEra where
  injectFailure = CertsFailure . injectFailure @"CERTS"

instance InjectRuleFailure "CERTS" Shelley.ShelleyDelegPredFailure DijkstraEra where
  injectFailure = Conway.CertFailure . injectFailure

instance InjectRuleFailure "CERT" Shelley.ShelleyDelegPredFailure DijkstraEra where
  injectFailure = Conway.DelegFailure . injectFailure

instance InjectRuleFailure "DELEG" Shelley.ShelleyDelegPredFailure DijkstraEra where
  injectFailure (Shelley.DelegAccountAlreadyRegistered c) = Conway.DelegAccountAlreadyRegistered c
  injectFailure (Shelley.StakeKeyNotRegisteredDELEG c) = Conway.StakeKeyNotRegisteredDELEG c
  injectFailure (Shelley.StakeKeyNonZeroAccountBalanceDELEG c) = Conway.StakeKeyHasNonZeroAccountBalanceDELEG c
  injectFailure _ = error "Cannot inject ShelleyDelegPredFailure into DijkstraEra"

instance InjectRuleFailure "LEDGER" DijkstraSubUtxowPredFailure DijkstraEra where
  injectFailure = DijkstraSubLedgersFailure . injectFailure @"SUBLEDGERS"

instance InjectRuleFailure "SUBLEDGERS" DijkstraSubUtxowPredFailure DijkstraEra where
  injectFailure = SubLedgerFailure . injectFailure @"SUBLEDGER"

instance InjectRuleFailure "LEDGER" DijkstraSubUtxoPredFailure DijkstraEra where
  injectFailure = DijkstraSubLedgersFailure . injectFailure @"SUBLEDGERS"

instance InjectRuleFailure "SUBLEDGERS" DijkstraSubUtxoPredFailure DijkstraEra where
  injectFailure = SubLedgerFailure . injectFailure @"SUBLEDGER"

instance InjectRuleFailure "SUBLEDGER" DijkstraSubUtxoPredFailure DijkstraEra where
  injectFailure = SubUtxowFailure . injectFailure @"SUBUTXOW"

instance InjectRuleFailure "LEDGER" DijkstraSubGovPredFailure DijkstraEra where
  injectFailure = DijkstraSubLedgersFailure . injectFailure @"SUBLEDGERS"

instance InjectRuleFailure "SUBLEDGERS" DijkstraSubGovPredFailure DijkstraEra where
  injectFailure = SubLedgerFailure . injectFailure @"SUBLEDGER"

instance InjectRuleFailure "LEDGER" DijkstraSubDelegPredFailure DijkstraEra where
  injectFailure = DijkstraSubLedgersFailure . injectFailure @"SUBLEDGERS"

instance InjectRuleFailure "SUBLEDGERS" DijkstraSubDelegPredFailure DijkstraEra where
  injectFailure = SubLedgerFailure . injectFailure @"SUBLEDGER"

instance InjectRuleFailure "SUBLEDGER" DijkstraSubDelegPredFailure DijkstraEra where
  injectFailure = SubEntitiesFailure . injectFailure @"SUBENTITIES"

instance InjectRuleFailure "SUBENTITIES" DijkstraSubDelegPredFailure DijkstraEra where
  injectFailure = SubCertsFailure . injectFailure @"SUBCERTS"

instance InjectRuleFailure "SUBCERTS" DijkstraSubDelegPredFailure DijkstraEra where
  injectFailure = SubCertFailure . injectFailure @"SUBCERT"

instance InjectRuleFailure "LEDGER" DijkstraSubLedgerPredFailure DijkstraEra where
  injectFailure = DijkstraSubLedgersFailure . injectFailure @"SUBLEDGERS"

instance InjectRuleFailure "LEDGER" DijkstraSubGovCertPredFailure DijkstraEra where
  injectFailure = DijkstraSubLedgersFailure . injectFailure

instance InjectRuleFailure "SUBLEDGERS" DijkstraSubGovCertPredFailure DijkstraEra where
  injectFailure = SubLedgerFailure . injectFailure

instance InjectRuleFailure "SUBLEDGER" DijkstraSubGovCertPredFailure DijkstraEra where
  injectFailure = SubEntitiesFailure . injectFailure

instance InjectRuleFailure "SUBENTITIES" DijkstraSubGovCertPredFailure DijkstraEra where
  injectFailure = SubCertsFailure . injectFailure

instance InjectRuleFailure "SUBCERTS" DijkstraSubGovCertPredFailure DijkstraEra where
  injectFailure = SubCertFailure . injectFailure

-- | A top level transaction that nests the given sub-transactions and
-- is otherwise empty.
mkTopTxWithSubTxs :: DijkstraEraImp era => [Tx SubTx era] -> Tx TopTx era
mkTopTxWithSubTxs subTxs =
  mkBasicTx mkBasicTxBody & bodyTxL . subTransactionsTxBodyL .~ OMap.fromFoldable subTxs

mkTopTxWithDistinctSubTxs :: DijkstraEraImp era => [Tx SubTx era] -> ImpTestM era (Tx TopTx era)
mkTopTxWithDistinctSubTxs subTxs = mkTopTxWithSubTxs <$> distinctSubTxs subTxs

-- | Give each sub-transaction a fresh input, so that otherwise identical
-- sub-transactions get distinct transaction ids
distinctSubTxs :: DijkstraEraImp era => [Tx SubTx era] -> ImpTestM era [Tx SubTx era]
distinctSubTxs = traverse addFreshInput
  where
    addFreshInput subTx = do
      input <- freshFundedTxIn
      pure $ subTx & bodyTxL . inputsTxBodyL <>~ [input]

-- | Apply an effectful modification to every sub-transaction of a top
-- level transaction.
--
-- Sub-transactions are keyed by their transaction id, so a modification
-- that makes two of them equal keeps only the first.
traverseSubTxs ::
  ( Applicative m
  , EraTx era
  , DijkstraEraTxBody era
  ) =>
  (Tx SubTx era -> m (Tx SubTx era)) ->
  Tx TopTx era ->
  m (Tx TopTx era)
traverseSubTxs f tx =
  replaceSubTxs <$> traverse f (OMap.elems (tx ^. bodyTxL . subTransactionsTxBodyL))
  where
    replaceSubTxs subTxs =
      tx & bodyTxL . subTransactionsTxBodyL .~ OMap.fromFoldable subTxs

-- | Apply a modification to every sub-transaction, after the given
-- fixup `f` has run, in order to provoke a failure that `f` otherwise
-- repairs.
--
-- The top level transaction is signed again afterwards, since
-- sub-transactions are part of its body and modifying one invalidates
-- its witnesses.
withPostFixupSubTxs ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  (Tx SubTx era -> ImpTestM era (Tx SubTx era)) ->
  ImpTestM era a ->
  ImpTestM era a
withPostFixupSubTxs f = withPostFixup $ traverseSubTxs f >=> rederiveAddrTxWits

-- | Submit a sub-transaction, nested in an otherwise empty top level
-- transaction, that is expected to be rejected with exactly the given
-- predicate failures.
submitFailingSubTx ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  Tx SubTx era ->
  NonEmpty (PredicateFailure (EraRule "LEDGER" era)) ->
  ImpTestM era ()
submitFailingSubTx subTx = submitFailingTx $ mkTopTxWithSubTxs [subTx]

-- | Submit a transaction through the mempool that is expected to be rejected
-- with exactly the given predicate failures.
submitFailingMempoolTx ::
  (HasCallStack, DijkstraEraImp era) =>
  Tx TopTx era ->
  NonEmpty (DijkstraMempoolPredFailure era) ->
  ImpTestM era ()
submitFailingMempoolTx tx expectedFailures = do
  result <- tryApplyMempoolTx tx
  expectMempoolRejection result expectedFailures

-- | Expect the result of a mempool submission to be a rejection with exactly
-- the given predicate failures.
expectMempoolRejection ::
  (HasCallStack, DijkstraEraImp era) =>
  Either (ApplyTxError era) a ->
  NonEmpty (DijkstraMempoolPredFailure era) ->
  ImpTestM era ()
expectMempoolRejection result expectedFailures = case result of
  Left applyTxError ->
    applyTxError `shouldBeExpr` inject (injectFailure @"MEMPOOL" <$> expectedFailures)
  Right _ ->
    assertFailure $ "Expected a mempool rejection with: " <> show expectedFailures

-- | A sub-transaction that casts a single vote.
voteSubTx :: DijkstraEraImp era => Vote -> Voter -> GovActionId -> Tx SubTx era
voteSubTx vote voter govActionId =
  mkBasicTx $
    mkBasicTxBody
      & votingProceduresTxBodyL
        .~ VotingProcedures
          ( Map.singleton voter . Map.singleton govActionId $
              VotingProcedure {vProcVote = vote, vProcAnchor = SNothing}
          )

-- | A sub-transaction that declares the given value as the current treasury value.
declareTreasurySubTx :: DijkstraEraImp era => Coin -> Tx SubTx era
declareTreasurySubTx declaredTreasury =
  mkBasicTx $ mkBasicTxBody & currentTreasuryValueTxBodyL .~ SJust declaredTreasury

impDijkstraSatisfyNativeScript ::
  ( DijkstraEraImp era
  , NativeScript era ~ DijkstraNativeScript era
  ) =>
  Set.Set (KeyHash Witness) ->
  TxBody l era ->
  NativeScript era ->
  ImpTestM era (Maybe (Map.Map (KeyHash Witness) (KeyPair Witness)))
impDijkstraSatisfyNativeScript providedVKeyHashes txBody script = do
  let vi = txBody ^. vldtTxBodyL
  let guards = txBody ^. guardsTxBodyL
  case script of
    RequireSignature keyHash -> impSatisfySignature keyHash providedVKeyHashes
    RequireAllOf ss -> impSatisfyMNativeScripts providedVKeyHashes txBody (length ss) ss
    RequireAnyOf ss -> do
      m <- frequency [(9, pure 1), (1, choose (1, length ss))]
      impSatisfyMNativeScripts providedVKeyHashes txBody m ss
    RequireMOf m ss -> impSatisfyMNativeScripts providedVKeyHashes txBody m ss
    lock@(RequireTimeStart _)
      | evalDijkstraNativeScript mempty vi guards lock -> pure $ Just mempty
      | otherwise -> pure Nothing
    lock@(RequireTimeExpire _)
      | evalDijkstraNativeScript mempty vi guards lock -> pure $ Just mempty
      | otherwise -> pure Nothing
    -- TODO: actual satisfy the native scripts by updating the transaction's guards
    ns@(RequireGuard _)
      | evalDijkstraNativeScript mempty vi guards ns -> pure $ Just mempty
      | otherwise -> pure Nothing
    _ -> error "Impossible: All NativeScripts should have been accounted for"

dijkstraGenRegTxCert ::
  forall era.
  ( ShelleyEraImp era
  , ConwayEraTxCert era
  ) =>
  Credential Staking ->
  ImpTestM era (TxCert era)
dijkstraGenRegTxCert stakingCredential =
  RegDepositTxCert stakingCredential
    <$> getsNES (nesEsL . curPParamsEpochStateL . ppKeyDepositL)

dijkstraGenUnRegTxCert ::
  forall era.
  ( ShelleyEraImp era
  , ConwayEraTxCert era
  ) =>
  Credential Staking ->
  ImpTestM era (TxCert era)
dijkstraGenUnRegTxCert stakingCredential = do
  accounts <- getsNES $ nesEsL . esLStateL . lsCertStateL . certDStateL . accountsL
  deposit <- case lookupAccountState stakingCredential accounts of
    Nothing -> getsNES $ nesEsL . curPParamsEpochStateL . ppKeyDepositL
    Just accountState -> pure (fromCompact (accountState ^. depositAccountStateL))
  pure $ UnRegDepositTxCert stakingCredential deposit

switchTxToLegacyMode ::
  DijkstraEraImp era =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
switchTxToLegacyMode tx = do
  txIn <- produceScript . hashPlutusScript $ alwaysSucceedsWithDatum SPlutusV3
  pure $ tx & bodyTxL . inputsTxBodyL <>~ [txIn]

switchTxToPhase2InvalidLegacyMode ::
  DijkstraEraImp era =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
switchTxToPhase2InvalidLegacyMode tx = do
  txIn <- produceScript . hashPlutusScript $ alwaysFailsWithDatum SPlutusV3
  pure $ tx & bodyTxL . inputsTxBodyL <>~ [txIn]

dijkstraFixupTx ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
dijkstraFixupTx tx = do
  -- add top-level Plutus script witnesses so legacy detection sees them
  fixedUp <- fixupScriptWits =<< addCollateralInputForSubTxs =<< fixupSubTransactions tx
  isLegacy <- detectLegacyMode fixedUp
  balancedInLegacy <- if isLegacy then balanceSubTransactions fixedUp else pure fixedUp
  babbageFixupTx balancedInLegacy

applyPoolRegistrations ::
  DijkstraEraImp era =>
  PState era ->
  Tx l era ->
  ImpTestM era (PState era)
applyPoolRegistrations pState tx = do
  epochNo <- getsNES nesELL
  deposit <- getsNES $ nesEsL . curPParamsEpochStateL . ppPoolDepositCompactL
  let register ps = \case
        RegPoolTxCert spp
          | Map.member (sppId spp) (psStakePools ps) ->
              ps & psFutureStakePoolParamsL %~ Map.insert (sppId spp) spp
          | otherwise ->
              ps
                & psStakePoolsL
                  %~ Map.insert (sppId spp) (mkStakePoolState epochNo SNothing deposit mempty spp)
        _ -> ps
  pure $ foldl' register pState (tx ^. bodyTxL . certsTxBodyL)

detectLegacyMode ::
  DijkstraEraImp era =>
  Tx TopTx era ->
  ImpTestM era Bool
detectLegacyMode tx = do
  Globals {systemStart, epochInfo} <- gets (^. impGlobalsL)
  pp <- getsNES $ nesEsL . curPParamsEpochStateL
  utxo <- getUTxO
  let stAnnTx = mkStAnnTx epochInfo systemStart pp utxo mempty tx
  pure $ stAnnTx ^. plutusLegacyModeStAnnTxG

-- | Add a collateral input to the top-level transaction when a sub-transaction
-- needs a Plutus script.
--
-- Collateral is validated across the whole batch but the inherited
-- `addCollateralInput` step only inspects the top-level transaction's own
-- script needs. This step covers the sub-transactions. Both skip when a
-- collateral input is already present, so at most one collateral input is added
-- for the whole batch, and neither step overrides collateral that a test
-- already set. The collateral input covers the fee of the whole batch, as
-- explained in `addCollateralInput`.
addCollateralInputForSubTxs :: DijkstraEraImp era => Tx TopTx era -> ImpTestM era (Tx TopTx era)
addCollateralInputForSubTxs tx
  | not $ null $ tx ^. bodyTxL . collateralInputsTxBodyL = pure tx
  | otherwise = do
      subTxContexts <-
        traverse impGetPlutusContexts . OMap.elems $ tx ^. bodyTxL . subTransactionsTxBodyL
      if all null subTxContexts
        then pure tx
        else impAnn "addCollateralInputForSubTxs" $ do
          collateralInput <- makeFixupCollateralInput tx
          pure $ tx & bodyTxL . collateralInputsTxBodyL %~ Set.insert collateralInput

fixupSubTransactions ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
fixupSubTransactions tx = impAnn "fixupSubTransactions" $ do
  pState <- getPState
  (_, fixedUp) <-
    mapAccumM fixupSubTransaction pState (OMap.elems (tx ^. bodyTxL . subTransactionsTxBodyL))
  pure $ tx & bodyTxL . subTransactionsTxBodyL .~ OMap.fromFoldable fixedUp
  where
    fixupSubTransaction pState subTx = do
      fixedUp <- fixupSubTransactionSteps pState subTx
      -- Certificates of a phase-2 invalid transaction are not applied
      pStateAfter <-
        if tx ^. isPhase2ValidTxL == Phase2Valid
          then applyPoolRegistrations pState fixedUp
          else pure pState
      pure (pStateAfter, fixedUp)
    fixupSubTransactionSteps pState =
      addSubTxIn
        >=> addNativeScriptTxWits
        >=> fixupAuxDataHash
        >=> fixupScriptWits
        >=> fixupOutputDatums
        >=> fixupDatums
        >=> fixupTxOuts
        >=> addMissingRedeemers
        >=> fixupPPHash
        >=> updateAddrTxWitsWith pState
    addMissingRedeemers subTx = do
      let originalRedeemers = subTx ^. witsTxL . rdmrsTxWitsL
      withMaxRedeemers <- txWithMaxRedeemers subTx
      pure $ withMaxRedeemers & witsTxL . rdmrsTxWitsL %~ (originalRedeemers <>)
    addSubTxIn subTx
      | not (Set.null (subTx ^. bodyTxL . inputsTxBodyL)) = pure subTx
      | otherwise = do
          addr <- freshKeyAddrNoPtr_
          -- restore default fixup behaviour temporarily,
          -- to make sure it isn't affected by any higher-level fixup modifications
          newTxIn <- withFixup fixupTx $ sendCoinTo addr (Coin 1_000_000)
          pure $ subTx & bodyTxL . inputsTxBodyL .~ Set.singleton newTxIn

balanceSubTransactions ::
  DijkstraEraImp era =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
balanceSubTransactions topTx = do
  pp <- getsNES $ nesEsL . curPParamsEpochStateL
  pools <- Map.keysSet <$> getsNES (nesEsL . epochStateStakePoolsL)
  utxo <- getUTxO
  let
    subTransactions = topTx ^. bodyTxL . subTransactionsTxBodyL
    subsCerts = foldMap' (^. bodyTxL . certsTxBodyL) subTransactions
    subsConsumed = coin $ foldMap' (dijkstraConsumed pp utxo . (^. bodyTxL)) subTransactions
    subsProduced =
      foldMap' (coin . localProducedValue pp . (^. bodyTxL)) subTransactions
        <> getTotalDepositsTxCerts pp (`Set.member` pools) subsCerts
  balancer <- mkBalancerSubTx subsConsumed subsProduced
  case balancer of
    Nothing -> pure topTx
    Just b -> pure $ topTx & bodyTxL . subTransactionsTxBodyL %~ (OMap.|> b)

mkBalancerSubTx ::
  DijkstraEraImp era =>
  -- | Cumulated consumed value by all sub-transactions
  Coin ->
  -- | Cumulated produced value by all sub-transactions
  Coin ->
  ImpTestM era (Maybe (Tx SubTx era))
mkBalancerSubTx consumed produced = do
  pp <- getsNES $ nesEsL . curPParamsEpochStateL
  case consumed `compare` produced of
    EQ -> pure Nothing
    ord -> do
      addr <- freshKeyAddrNoPtr_
      let
        (surplus, shortfall) = case ord of
          GT -> (consumed <-> produced, mempty)
          LT -> (mempty, produced <-> consumed)
        -- a buffer to make both the input UTxO and the change output satisfy minCoin. It's added on both sides, so it cancels out.
        minChangeCoin = ensureMinCoinTxOut pp (mkBasicTxOut addr mempty) ^. coinTxOutL
        inputCoin = minChangeCoin <> shortfall
        changeCoin = minChangeCoin <> surplus
        changeOut = mkBasicTxOut addr (inject changeCoin)
      newTxIn <- withFixup fixupTx $ sendCoinTo addr inputCoin
      let subTx =
            mkBasicTx mkBasicTxBody
              & bodyTxL . inputsTxBodyL .~ [newTxIn]
              & bodyTxL . outputsTxBodyL .~ [changeOut]
      Just <$> updateAddrTxWits subTx

registerDRepSubTx :: DijkstraEraImp era => ImpTestM era (Credential DRepRole)
registerDRepSubTx = do
  drepCred <- KeyHashObj <$> freshKeyHash
  drepDeposit <- getsPParams ppDRepDepositL
  anchor <- arbitrary
  submitTxAnn_ "Registering the DRep" $
    mkTopTxWithSubTxs
      [ mkBasicTx mkBasicTxBody
          & bodyTxL . certsTxBodyL .~ [RegDRepTxCert drepCred drepDeposit anchor]
      ]
  expectDRepRegistered drepCred
  pure drepCred

-- | Sets up the given number of stake pools with BLS keys and equal stake delegated to them, and
-- passes the two epochs it takes for them to be seated in the Leios committee. Returns the keys
-- the pools vote with.
setupLeiosCommittee ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  Int ->
  ImpTestM era [LeiosSigningKey]
setupLeiosCommittee n = impAnn "Set up Leios committee" $ do
  signKeys <- replicateM n $ do
    signKey <- arbitrary
    let blsKey =
          BlsKey (deriveVerKeyDSIGN signKey) (createPossessionProofDSIGN leiosSignContext signKey)
    khPool <- freshKeyHash
    registerPoolWithParams (\pps -> pps {sppBlsKey = SJust blsKey}) khPool
      =<< registerAccountAddress
    stakingCred <- KeyHashObj <$> freshKeyHash
    _ <- registerStakeCredential stakingCred
    delegateStake stakingCred khPool
    paymentKeyHash <- freshKeyHash @Payment
    sendCoinTo_ (mkAddr paymentKeyHash stakingCred) (Coin 1_000_000_000)
    pure signKey
  passNEpochs 2
  pure signKeys

-- | Certifies the endorser block announced in the given block header with the votes of the
-- given keys, each of which has to hold a seat in the current Leios committee.
mkLeiosCert ::
  HasCallStack =>
  [LeiosSigningKey] ->
  SafeHash EraIndependentBlockHeader ->
  ImpTestM era LeiosCert
mkLeiosCert signKeys headerHash = do
  committee <- getsNES $ nesEsL . esSnapshotsL . ssStakeSetL . ssLeiosCommitteeL
  votes <- forM signKeys $ \signKey -> do
    seatId <- expectJust $ getLeiosSeatId (deriveVerKeyDSIGN signKey) committee
    pure (seatId, signDSIGN leiosSignContext msg signKey)
  expectRightDeep . aggregateLeiosCert committee $ Map.fromList votes
  where
    msg = hashToBytes $ extractHash headerHash

-- | Submit an endorser block through `applyEndorserBlockEither`, the consensus endpoint, instead
-- of running the EB rule directly.
trySubmitEndorserBlock ::
  forall era.
  DijkstraEraImp era =>
  EndorserBlock era ->
  ImpTestM era [PredicateFailure (EraRule "EB" era)]
trySubmitEndorserBlock eb = do
  st <- getsNES id
  globals <- gets (^. impGlobalsL)
  case applyEndorserBlockEither @TestBlockHeader @era EPDiscard ValidateAll globals st eb of
    Right (newSt, _) -> do
      modifyNES $ const newSt
      pure []
    Left (EndorserBlockTransitionError failures) -> do
      -- Verify that produced predicate failures are ready for the node-to-client protocol
      liftIO $ forM_ failures $ roundTripEraExpectation @era
      pure $ toList failures

submitEndorserBlock ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  EndorserBlock era ->
  ImpTestM era ()
submitEndorserBlock eb = do
  res <- trySubmitEndorserBlock eb
  case res of
    [] -> pure ()
    _ : _ -> expectationFailure $ "Expected success, got\n" <> showExpr res

submitFailingEndorserBlock ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  EndorserBlock era ->
  NonEmpty (PredicateFailure (EraRule "EB" era)) ->
  ImpTestM era ()
submitFailingEndorserBlock eb expected = do
  res <- trySubmitEndorserBlock eb
  case res of
    [] -> expectationFailure "Expected a failure, got success"
    e : es -> (e :| es) `shouldBeExpr` expected

makeEndorserBlock ::
  DijkstraEraImp era =>
  StrictSeq (Tx TopTx era) ->
  ImpTestM era (EndorserBlock era)
makeEndorserBlock txs = do
  let
    refs = SimpleOMap.fromFoldable $ (\tx -> (hashAnnotated tx, originalBytesSize32 tx)) <$> txs
  pure $
    mkBasicEndorserBlock
      & transactionsEndorserBlockL .~ EbTransactions txs
      & referencesEndorserBlockL .~ EbReferences refs

-- | Makes an endorser block of the transactions the action submits. The state is restored
-- afterwards, so the transactions are valid on top of the current state, but not yet applied.
makeEndorserBlockFrom ::
  DijkstraEraImp era =>
  ImpTestM era () ->
  ImpTestM era (EndorserBlock era)
makeEndorserBlockFrom act =
  simulateThenRestore $ impRecordSubmittedTxs act >>= makeEndorserBlock

mkEbReferencesAnnouncement :: EraEndorserBlock era => EndorserBlock era -> EbReferencesAnnouncement
mkEbReferencesAnnouncement eb =
  EbReferencesAnnouncement
    { ebReferencesAnnouncementSize = originalBytesSize32 references
    , ebReferencesAnnouncementHash = hashAnnotated references
    }
  where
    references = eb ^. referencesEndorserBlockL

-- | Applies an empty ranking block that announces the given endorser block, and returns the RB.
announceEndorserBlock ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  EndorserBlock era ->
  ImpTestM era (Block TestBlockHeader era)
announceEndorserBlock = fmap snd . forgeRbAnnouncingEndorserBlock (pure ()) . pure

-- | Applies an empty RB block that carries the given announcement.
announceEndorserBlockWith ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  EbReferencesAnnouncement ->
  ImpTestM era (Block TestBlockHeader era)
announceEndorserBlockWith announcement = do
  tickToCurSlot
  withTxsInModifiedBlock
    (ebReferencesAnnouncementBlockHeaderL .~ SJust announcement)
    (pure ())

-- | Applies a ranking block whose header announces an endorser block.
-- The EB is not applied, so it can be submitted next.
forgeRbAnnouncingEndorserBlock ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  -- | Submits the transactions of the announcing ranking block
  ImpTestM era () ->
  -- | Makes the endorser block, on top of the state that the announcing block's transactions lead to
  ImpTestM era (EndorserBlock era) ->
  ImpTestM era (EndorserBlock era, Block TestBlockHeader era)
forgeRbAnnouncingEndorserBlock = forgeRbAnnouncingEndorserBlockWith mkEbReferencesAnnouncement

-- | Like `forgeRbAnnouncingEndorserBlock`, but the announcement is made from the endorser block
-- by the given function, so it can be one that does not match it.
forgeRbAnnouncingEndorserBlockWith ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  -- | Makes the announcement that the announcing block's header carries
  (EndorserBlock era -> EbReferencesAnnouncement) ->
  -- | Submits the transactions of the announcing ranking block
  ImpTestM era () ->
  -- | Makes the endorser block, on the state that the announcing block's transactions lead to
  ImpTestM era (EndorserBlock era) ->
  ImpTestM era (EndorserBlock era, Block TestBlockHeader era)
forgeRbAnnouncingEndorserBlockWith mkAnnouncement rbTxs mkEb = do
  tickToCurSlot
  expectRightExpr =<< withTxsInBlockModifiedAfterEither (announce <$> mkEb) Nothing rbTxs
  where
    announce eb = (eb, ebReferencesAnnouncementBlockHeaderL .~ SJust (mkAnnouncement eb))

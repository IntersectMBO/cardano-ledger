{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Test.Cardano.Ledger.Api.State.QuerySpec (spec) where

import Cardano.Ledger.Api.Era
import Cardano.Ledger.Api.Scripts (AlonzoEraScript)
import Cardano.Ledger.Api.State.Query
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Binary (DecCBOR, EncCBOR)
import Cardano.Ledger.Coin
import Cardano.Ledger.Conway.Governance (
  Committee (..),
  ConwayEraGov (..),
  ConwayGovState,
  DRepPulsingState (..),
  RatifyState (..),
  ensCommitteeL,
  newEpochStateDRepPulsingStateL,
  rsEnactStateL,
 )
import Cardano.Ledger.Conway.PParams (ConwayEraPParams)
import Cardano.Ledger.Conway.State (
  ConwayEraCertState (..),
  vsCommitteeStateL,
 )
import Cardano.Ledger.Credential (Credential)
import Cardano.Ledger.Shelley.Core
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.State
import Data.Aeson (ToJSON)
import Data.Char (toLower)
import Data.Default (Default (..))
import Data.Foldable (foldMap')
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.VMap as VMap
import Lens.Micro ((&), (.~), (<&>), (^.))
import Paths_cardano_ledger_api (getDataFileName)
import System.FilePath ((<.>), (</>))
import Test.Cardano.Ledger.Api.Arbitrary ()
import Test.Cardano.Ledger.Api.State.Query.Examples (
  queryAccountsDepositsExamples,
  queryChainAccountStateExamples,
  queryCommitteeMembersStateExamples,
  queryConstitutionExamples,
  queryConstitutionHashExamples,
  queryCurrentEpochNoExamples,
  queryCurrentPParamsExamples,
  queryDRepDelegateesExamples,
  queryDRepDelegationsExamples,
  queryDRepStakeDistrExamples,
  queryDRepStateExamples,
  queryFuturePParamsExamples,
  queryGovStateExamples,
  queryLeiosCommitteeExamples,
  queryPoolParametersExamples,
  queryPoolStateExamples,
  queryProposalsExamples,
  queryRatifyStateExamples,
  queryRegisteredDRepStakeDistrExamples,
  querySPOStakeDistrExamples,
  querySetSnapshotStakePoolDistrExamples,
  queryStakePoolDefaultVoteExamples,
  queryStakePoolDelegsAndRewardsExamples,
  queryStakePoolRelaysExamples,
  queryStakePoolStateExamples,
  queryStakeSnapshotsExamples,
 )
import Test.Cardano.Ledger.Binary.Golden (cborGoldenSpec)
import Test.Cardano.Ledger.Binary.Random
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Conway.Arbitrary ()
import Test.Cardano.Ledger.Conway.TreeDiff ()
import Test.Cardano.Ledger.Core.Arbitrary
import Test.Cardano.Ledger.Core.Binary.RoundTrip (roundTripEraExpectation)
import Test.Cardano.Ledger.Dijkstra.Era (EraTest)
import Test.Cardano.Ledger.Shelley.Arbitrary ()
import Test.Cardano.Slotting.Numeric ()

spec :: Spec
spec = do
  describe "QuerySpec" $ do
    latestErasSpec @(PreviousEra LatestKnownEra)
    latestErasSpec @LatestKnownEra

goldenFilePath :: forall era. Era era => String -> String -> String
goldenFilePath ext fname = "golden" </> (toLower <$> eraName @era) </> ext </> fname <.> ext

eraLedgerStateQueryGoldenSpec ::
  forall era q.
  (Era era, Eq q, Show q, ToJSON q, EncCBOR q, DecCBOR q) =>
  String -> [q] -> Spec
eraLedgerStateQueryGoldenSpec qname xs = describe qname $ do
  cborGoldenSpec getDataFileName (goldenFilePath @era "cbor" qname) (eraProtVerHigh @era) xs
  itGoldenToJSON getDataFileName (goldenFilePath @era "json" qname) xs

latestErasSpec ::
  forall era.
  ( ConwayEraGov era
  , AlonzoEraScript era
  , Default (StashedAVVMAddresses era)
  , GovState era ~ ConwayGovState era
  , ConwayEraCertState era
  , ConwayEraPParams era
  , EraTest era
  ) =>
  Spec
latestErasSpec =
  describe (eraName @era) $ do
    describe "Golden" $ do
      eraLedgerStateQueryGoldenSpec @era "queryAccountsDeposits" queryAccountsDepositsExamples
      eraLedgerStateQueryGoldenSpec @era
        "queryChainAccountState"
        queryChainAccountStateExamples
      eraLedgerStateQueryGoldenSpec @era
        "queryCommitteeMembersState"
        queryCommitteeMembersStateExamples
      eraLedgerStateQueryGoldenSpec @era "queryConstitution" (queryConstitutionExamples @era)
      eraLedgerStateQueryGoldenSpec @era "queryConstitutionHash" queryConstitutionHashExamples
      eraLedgerStateQueryGoldenSpec @era "queryCurrentEpochNo" queryCurrentEpochNoExamples
      eraLedgerStateQueryGoldenSpec @era "queryCurrentPParams" (queryCurrentPParamsExamples @era)
      eraLedgerStateQueryGoldenSpec @era "queryDRepDelegatees" queryDRepDelegateesExamples
      eraLedgerStateQueryGoldenSpec @era "queryDRepDelegations" queryDRepDelegationsExamples
      eraLedgerStateQueryGoldenSpec @era "queryDRepStakeDistr" queryDRepStakeDistrExamples
      eraLedgerStateQueryGoldenSpec @era "queryDRepState" queryDRepStateExamples
      eraLedgerStateQueryGoldenSpec @era "queryFuturePParams" (queryFuturePParamsExamples @era)
      eraLedgerStateQueryGoldenSpec @era "queryGovState" (queryGovStateExamples @era)
      eraLedgerStateQueryGoldenSpec @era "queryLeiosCommittee" queryLeiosCommitteeExamples
      eraLedgerStateQueryGoldenSpec @era "queryPoolParameters" (queryPoolParametersExamples @era)
      eraLedgerStateQueryGoldenSpec @era "queryPoolState" (queryPoolStateExamples @era)
      eraLedgerStateQueryGoldenSpec @era "queryProposals" (queryProposalsExamples @era)
      eraLedgerStateQueryGoldenSpec @era "queryRatifyState" (queryRatifyStateExamples @era)
      eraLedgerStateQueryGoldenSpec @era
        "queryRegisteredDRepStakeDistr"
        queryRegisteredDRepStakeDistrExamples
      eraLedgerStateQueryGoldenSpec @era "querySPOStakeDistr" querySPOStakeDistrExamples
      eraLedgerStateQueryGoldenSpec @era
        "querySetSnapshotStakePoolDistr"
        (querySetSnapshotStakePoolDistrExamples @era)
      eraLedgerStateQueryGoldenSpec @era
        "queryStakePoolDefaultVote"
        queryStakePoolDefaultVoteExamples
      eraLedgerStateQueryGoldenSpec @era
        "queryStakePoolDelegsAndRewards"
        queryStakePoolDelegsAndRewardsExamples
      eraLedgerStateQueryGoldenSpec @era "queryStakePoolRelays" queryStakePoolRelaysExamples
      eraLedgerStateQueryGoldenSpec @era "queryStakePoolState" (queryStakePoolStateExamples @era)
      eraLedgerStateQueryGoldenSpec @era "queryStakeSnapshots" queryStakeSnapshotsExamples
    describe "Roundtrip" $ do
      prop "QueryPoolStateResult" $ roundTripEraExpectation @era @(QueryPoolStateResult era)
      prop "QueryResultLeiosCommittee" $ roundTripEraExpectation @era @QueryResultLeiosCommittee
      prop "QueryResultNonMyopicMemberRewards" $
        roundTripEraExpectation @era @QueryResultNonMyopicMemberRewards
      prop "StakeSnapshots" $ roundTripEraExpectation @era @StakeSnapshots
    describe "Queries" $ do
      committeeMembersStateSpec @era
      queryStakeSnapshotsSpec @era
      queryStakePoolStateSpec @era

committeeMembersStateSpec ::
  forall era.
  ( ConwayEraGov era
  , Default (StashedAVVMAddresses era)
  , GovState era ~ ConwayGovState era
  , ConwayEraCertState era
  ) =>
  Spec
committeeMembersStateSpec =
  prop "GetCommitteeMembersState" $ \statusFilter -> do
    forAll genCommittee $ \committee ->
      -- half of the committee members in the next epoch will overlap with the current ones
      forAll (genNextCommittee @era committee) $ \nextCommittee ->
        -- replace some arbitrary number of cold keys from the committeeState with the
        -- ones from the committee so we can have Active members
        forAll (genRelevantCommitteeState @era committee nextCommittee) $ \committeeState -> do
          let nes =
                defNewEpochState
                  & nesEpochStateL . esLStateL . lsCertStateL . certVStateL . vsCommitteeStateL
                    .~ committeeState
                  & newEpochStateDRepPulsingStateL .~ DRComplete def nextRatifyState
                  & nesEpochStateL . esLStateL . lsUTxOStateL . utxosGovStateL . committeeGovStateL
                    .~ maybeToStrictMaybe committee
              nextRatifyState =
                (def @(RatifyState era))
                  & rsEnactStateL . ensCommitteeL .~ maybeToStrictMaybe nextCommittee
              defNewEpochState = def @(NewEpochState era)
          -- replace some cold and hot keys from the filter with known ones from both
          -- committee and committeeState
          forAll (genRelevantColdCredsFilter committee committeeState) $ \ckFilter ->
            forAll (genRelevantHotCredsFilter committeeState) $ \hkFilter -> do
              propEmpty nes
              propComplete nes
              propAuthorized nes
              propActiveAuthorized nes
              propNotAuthorized nes
              propResigned nes
              propUnrecognized nes
              propNextEpoch nes
              propNoExpiration nes
              propFilters ckFilter hkFilter statusFilter nes

propEmpty ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propEmpty nes = do
  withCommitteeInfo nes $
    \comMembers (CommitteeState comStateMembers) nextComMembers noFilterResult -> do
      Map.null (csCommittee noFilterResult)
        `shouldBe` (Map.null comMembers && Map.null comStateMembers && Map.null nextComMembers)

propComplete ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propComplete nes = do
  withCommitteeInfo nes $
    \comMembers (CommitteeState comStateMembers) nextComMembers noFilterResult -> do
      -- if a credential appears in either Committee or CommitteeState, it should appear
      -- in the result
      Set.unions [Map.keysSet comMembers, Map.keysSet nextComMembers, Map.keysSet comStateMembers]
        `shouldBe` Map.keysSet (csCommittee noFilterResult)

propNotAuthorized ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propNotAuthorized nes = do
  withCommitteeInfo nes $
    \_ (CommitteeState comStateMembers) _ noFilterResult -> do
      let notAuthorized =
            Map.filter
              ( \case
                  CommitteeMemberState MemberNotAuthorized _ _ _ -> True
                  _ -> False
              )
              (csCommittee noFilterResult)
      -- if the member is NotAuthorized, it should not have an associated hot credential in the committeeState
      Map.intersection comStateMembers notAuthorized `shouldBe` Map.empty

propAuthorized ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propAuthorized nes = do
  withCommitteeInfo nes $
    \_ (CommitteeState comStateMembers) _ noFilterResult -> do
      let ckHk =
            [ (ck, hk)
            | (ck, CommitteeMemberState (MemberAuthorized hk) _ _ _) <- Map.toList (csCommittee noFilterResult)
            ]
      -- if the member is Authorized, it should appear in the committeeState
      ckHk `shouldBe` [(ck, hk) | (ck, CommitteeHotCredential hk) <- Map.toList comStateMembers]

propResigned ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propResigned nes = do
  withCommitteeInfo nes $
    \_ (CommitteeState comStateMembers) _ noFilterResult -> do
      let resigned =
            [ ck
            | (ck, CommitteeMemberState (MemberResigned _) _ _ _) <- Map.toList (csCommittee noFilterResult)
            ]
      -- if the member is Resignd, it should appear in the committeeState as Nothing
      resigned `shouldBe` [ck | (ck, CommitteeMemberResigned _) <- Map.toList comStateMembers]

propUnrecognized ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propUnrecognized nes = do
  withCommitteeInfo nes $
    \comMembers (CommitteeState comStateMembers) nextComMembers' noFilterResult -> do
      let unrecognized =
            Map.filter
              ( \case
                  CommitteeMemberState _ Unrecognized _ _ -> True
                  _ -> False
              )
              (csCommittee noFilterResult)
      let nextComMembers = Map.keysSet nextComMembers'
      -- if the member is Unrecognized, it should not be in the committe, but it should be
      -- in the committeeState or in the nextCommittee
      Map.intersection comMembers unrecognized `shouldBe` Map.empty
      Map.keysSet unrecognized
        `shouldSatisfy` (`Set.isSubsetOf` (Map.keysSet comStateMembers `Set.union` nextComMembers))
      -- all Unrecognized members will be either enacted or removed in the next epoch
      Set.fromList (cmsNextEpochChange <$> Map.elems unrecognized)
        `shouldSatisfy` (`Set.isSubsetOf` Set.fromList [ToBeEnacted, ToBeRemoved])
      Map.keysSet (Map.filter (\x -> cmsNextEpochChange x == ToBeEnacted) unrecognized)
        `shouldSatisfy` (`Set.isSubsetOf` nextComMembers)
      Map.keysSet (Map.filter (\x -> cmsNextEpochChange x == ToBeRemoved) unrecognized)
        `shouldSatisfy` (\s -> Set.null s || not (s `Set.isSubsetOf` nextComMembers))

propActiveAuthorized ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propActiveAuthorized nes = do
  withCommitteeInfo nes $
    \comMembers (CommitteeState comStateMembers) _ noFilterResult -> do
      let activeAuthorized =
            Map.mapMaybe
              ( \case
                  CommitteeMemberState (MemberAuthorized hk) Active _ _ -> Just hk
                  _ -> Nothing
              )
              (csCommittee noFilterResult)
      let epochNo = nes ^. nesELL

      -- if a member is active and authorized, then it should be:
      --   - in Committee and not expired
      --   - in CommitteeState, not empty
      Map.keysSet activeAuthorized
        `shouldSatisfy` (`Set.isSubsetOf` Map.keysSet comMembers)
      Map.keysSet activeAuthorized
        `shouldSatisfy` (`Set.isSubsetOf` Map.keysSet comStateMembers)
      Map.intersection comMembers activeAuthorized
        `shouldSatisfy` all (>= epochNo)
      Map.intersection comStateMembers activeAuthorized
        `shouldSatisfy` all
          ( \case
              CommitteeHotCredential _ -> True
              _ -> False
          )

      csEpochNo noFilterResult `shouldBe` epochNo

propFilters ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  Set (Credential ColdCommitteeRole) ->
  Set (Credential HotCommitteeRole) ->
  Set MemberStatus ->
  NewEpochState era ->
  Expectation
propFilters ckFilter hkFilter statusFilter nes = do
  let (CommitteeMembersState result _ _) = queryCommitteeMembersState @era ckFilter hkFilter statusFilter nes
  let allCks = Map.keysSet result
  let (allHks, allMemberStatuses) =
        foldMap'
          ( \case
              CommitteeMemberState (MemberAuthorized hk) ms _ _ -> (Set.singleton hk, Set.singleton ms)
              CommitteeMemberState _ ms _ _ -> (Set.empty, Set.singleton ms)
          )
          result
  unless (Set.null ckFilter) $
    result `shouldSatisfy` const (allCks `Set.isSubsetOf` ckFilter)
  unless (Set.null hkFilter) $
    result `shouldSatisfy` const (allHks `Set.isSubsetOf` hkFilter)
  unless (Set.null statusFilter) $
    result `shouldSatisfy` const (allMemberStatuses `Set.isSubsetOf` statusFilter)

propNextEpoch ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propNextEpoch nes = do
  withCommitteeInfo nes $
    \comMembers' (CommitteeState comStateMembers') nextComMembers' noFilterResult -> do
      let comMembers = Map.keysSet comMembers'
      let comStateMembers = Map.keysSet comStateMembers'
      let nextComMembers = Map.keysSet nextComMembers'

      filterNext ToBeEnacted noFilterResult
        `shouldSatisfy` (\res -> Map.keysSet res == nextComMembers `Set.difference` comMembers)

      filterNext ToBeRemoved noFilterResult
        `shouldSatisfy` (\res -> Map.keysSet res == (comMembers `Set.union` comStateMembers) `Set.difference` nextComMembers)

      -- members who are both in current and nextCommittee are either ToBeExpired, TermAdjusted or NoChangeExpected
      Set.unions
        [ Map.keysSet (filterNext NoChangeExpected noFilterResult)
        , Map.keysSet (filterNext ToBeExpired noFilterResult)
        , Map.keysSet (termAdjusted noFilterResult)
        ]
        `shouldSatisfy` (== (comMembers `Set.intersection` nextComMembers))

      let currentEpoch = csEpochNo noFilterResult
      let expiring =
            Map.keysSet $
              Map.union
                (Map.filter (== currentEpoch) comMembers')
                (Map.filter (== currentEpoch) nextComMembers')

      -- members ToBeExpired have the expiry set to currentEpoch, either in the current committee or in the next one
      Map.keysSet (filterNext ToBeExpired noFilterResult)
        `shouldSatisfy` (`Set.isSubsetOf` expiring)

      cmsExpiration
        <$> filterNext NoChangeExpected noFilterResult
          `shouldSatisfy` all (all (>= currentEpoch + 1))
  where
    filterNext nextEpochChange cms =
      Map.filter
        ( \case
            CommitteeMemberState _ _ _ nextEpochChange' ->
              nextEpochChange == nextEpochChange'
        )
        (csCommittee cms)
    termAdjusted cms =
      Map.mapMaybeWithKey
        ( \k cm ->
            case cm of
              CommitteeMemberState _ _ _ (TermAdjusted _) -> Just k
              _ -> Nothing
        )
        (csCommittee cms)

propNoExpiration ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  Expectation
propNoExpiration nes =
  withCommitteeInfo nes $
    \_ _ _ noFilterResult -> do
      let noExpiration = Map.filter (isNothing . cmsExpiration) (csCommittee noFilterResult)
      unless (Map.null noExpiration) $
        -- only Unrecognized members should have no expiration
        Set.fromList (cmsStatus <$> Map.elems noExpiration) `shouldBe` Set.singleton Unrecognized

genCommittee ::
  forall era.
  Gen (Maybe (Committee era))
genCommittee = frequency [(1, pure Nothing), (9, Just <$> genCommittee' arbitrary)]

genRelevantCommitteeState ::
  forall era.
  Maybe (Committee era) ->
  Maybe (Committee era) ->
  Gen (CommitteeState era)
genRelevantCommitteeState maybeCm maybeNextCm = do
  membersRetaining <-
    (++)
      <$> genMembersRetaining maybeCm
      <*> genMembersRetaining maybeNextCm
  pairs <- zip membersRetaining <$> arbitrary
  pure $ CommitteeState $ Map.fromList pairs

genNextCommittee ::
  forall era.
  Maybe (Committee era) ->
  Gen (Maybe (Committee era))
genNextCommittee maybeCm =
  oneof [pure Nothing, Just <$> genCommittee' (genMembersRetaining maybeCm)]

genCommittee' :: Gen [Credential ColdCommitteeRole] -> Gen (Committee era)
genCommittee' genCreds = do
  creds <- genCreds
  m <- zip creds <$> listOf (EpochNo <$> chooseBoundedIntegral (0, 20))
  Committee (Map.fromList m) <$> arbitrary

genRelevantColdCredsFilter ::
  forall era.
  Maybe (Committee era) ->
  CommitteeState era ->
  Gen (Set.Set (Credential ColdCommitteeRole))
genRelevantColdCredsFilter maybeCm (CommitteeState comStateMembers) = do
  creds <-
    (++)
      <$> genMembersRetaining maybeCm
      <*> genRetaining (Map.keys comStateMembers)
  pure $ Set.fromList creds

genRelevantHotCredsFilter ::
  forall era.
  CommitteeState era ->
  Gen (Set.Set (Credential HotCommitteeRole))
genRelevantHotCredsFilter (CommitteeState comStateMembers) =
  Set.fromList
    <$> genRetaining
      [hk | (_, CommitteeHotCredential hk) <- Map.toList comStateMembers]

genMembersRetaining ::
  forall era.
  Maybe (Committee era) ->
  Gen [Credential ColdCommitteeRole]
genMembersRetaining maybeCm =
  genRetaining $ Map.keys $ foldMap' committeeMembers maybeCm

genRetaining :: Arbitrary a => [a] -> Gen [a]
genRetaining ret = do
  retSize <- choose (0, length ret)
  new <- arbitrary
  pure $ new <> take retSize ret

withCommitteeInfo ::
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  ( Map.Map (Credential ColdCommitteeRole) EpochNo -> -- current committee members
    CommitteeState era ->
    Map.Map (Credential ColdCommitteeRole) EpochNo -> -- next epoch committee members
    CommitteeMembersState ->
    Expectation
  ) ->
  Expectation
withCommitteeInfo nes expectation = expectation comMembers comState nextComMembers noFilterQueryResult
  where
    noFilterQueryResult = queryCommitteeMembersStateNoFilters nes
    (comMembers, comState, nextComMembers) = committeeInfo nes

committeeInfo ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  ( Map.Map (Credential ColdCommitteeRole) EpochNo
  , CommitteeState era
  , Map.Map (Credential ColdCommitteeRole) EpochNo
  )
committeeInfo nes =
  let ledgerState = nes ^. nesEpochStateL . esLStateL
      govState = ledgerState ^. lsUTxOStateL . utxosGovStateL
      comMembers =
        foldMap' committeeMembers $
          strictMaybeToMaybe (govState ^. committeeGovStateL)
      comState = ledgerState ^. lsCertStateL . certVStateL . vsCommitteeStateL
      nextCommitteeMembers = getNextEpochCommitteeMembers nes
   in (comMembers, comState, nextCommitteeMembers)

queryCommitteeMembersStateNoFilters ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  CommitteeMembersState
queryCommitteeMembersStateNoFilters =
  queryCommitteeMembersState @era
    Set.empty
    Set.empty
    Set.empty

queryStakeSnapshotsSpec ::
  forall era.
  ( EraCertState era
  , EraGov era
  , EraStake era
  , Default (StashedAVVMAddresses era)
  ) =>
  Spec
queryStakeSnapshotsSpec =
  describe "GetStakeSnapshots" $ do
    prop "ssStakeSnapshots has all poolIds" $ \ss -> do
      let
        nes = (def :: NewEpochState era) & nesEsL . esSnapshotsL .~ ss
        result = queryStakeSnapshots nes Nothing
        -- The per-stage base snapshots; the query reads through the split.
        markSnap = ss ^. ssStakeMarkL . msSnapShotL
        setSnap = ss ^. ssStakeSetL . ssSnapShotL
        goSnap = ss ^. ssStakeGoL . gsSnapShotL
        getPoolIdsWithNonZeroDelegators =
          Map.filter ((> 0) . spssNumDelegators) . VMap.toMap . ssStakePoolsSnapShot
        getPoolIdsWithNonZeroStake =
          Map.filter ((> mempty) . spssStake) . VMap.toMap . ssStakePoolsSnapShot
        allPoolIdsFiltered with =
          foldMap
            (Map.keysSet . with)
            [markSnap, setSnap, goSnap]
        version = pvMajor (nes ^. nesEsL . curPParamsEpochStateL . ppProtocolVersionL)
        allPoolIds
          | version >= natVersion @11 = allPoolIdsFiltered getPoolIdsWithNonZeroStake
          | otherwise = allPoolIdsFiltered getPoolIdsWithNonZeroDelegators
        nonZeroTotal = ssTotalActiveStake
        nonZeroSubTotal ssWhich =
          nonZeroOr (foldMap ssWhich (ssStakeSnapshots result)) (knownNonZeroCoin @1)
      subPoolIds <- uniformSubSet Nothing allPoolIds QC
      -- Tricky bit about the query is when all pool ids are requested then ones that do not have
      -- delegations are filtered out, while when poolIds are specified, then they are retained even
      -- if they don't have any delegations
      let
        subResult = queryStakeSnapshots nes (Just subPoolIds)
      pure @Gen $
        conjoin
          [ counterexample "AllPoolIds" $
              Map.keysSet (ssStakeSnapshots result) === allPoolIds
          , counterexample "SubTotal Mark" $ nonZeroSubTotal ssMarkPool === ssMarkTotal result
          , counterexample "SubTotal Set" $ nonZeroSubTotal ssSetPool === ssSetTotal result
          , counterexample "SubTotal Go" $ nonZeroSubTotal ssGoPool === ssGoTotal result
          , counterexample "Total Mark" $ ssMarkTotal result === nonZeroTotal markSnap
          , counterexample "Total Set" $ ssSetTotal result === nonZeroTotal setSnap
          , counterexample "Total Go" $ ssGoTotal result === nonZeroTotal goSnap
          , counterexample "subPoolIds" $ Map.keysSet (ssStakeSnapshots subResult) === subPoolIds
          ]

queryStakePoolStateSpec ::
  forall era.
  ( EraCertState era
  , EraGov era
  , EraStake era
  , Default (StashedAVVMAddresses era)
  ) =>
  Spec
queryStakePoolStateSpec =
  describe "GetStakePoolState" $
    prop "reports each requested pool state when it is registered" $
      \arbitraryPState network includeDelegators -> do
        pState <- (psStakePoolsL . traverse . spsBlsKeyStateL) (const arbitrary) arbitraryPState
        let stakePools = psStakePools pState
        mPoolKeys <-
          oneof
            [ pure Nothing
            , Just <$> ((<>) <$> uniformSubSet Nothing (Map.keysSet stakePools) QC <*> arbitrary)
            ]
        let
          nes =
            def @(NewEpochState era) & nesEsL . esLStateL . lsCertStateL . certPStateL .~ pState
          result = queryStakePoolState nes mPoolKeys includeDelegators
          poolStateResult = queryPoolState nes mPoolKeys network
          expected = Map.mapWithKey toExpected $ qpsrStakePoolParams poolStateResult
          toExpected poolId stakePoolParams =
            let stakePoolState = stakePools Map.! poolId
             in QueryResultStakePoolState
                  { qrspsVrf = sppVrf stakePoolParams
                  , qrspsBlsKeyState = spsBlsKey stakePoolState <&> mkQueryResultBlsKeyState
                  , qrspsPledge = sppPledge stakePoolParams
                  , qrspsCost = sppCost stakePoolParams
                  , qrspsMargin = sppMargin stakePoolParams
                  , qrspsAccountId = aaId $ sppAccountAddress stakePoolParams
                  , qrspsOwners = sppOwners stakePoolParams
                  , qrspsRelays = sppRelays stakePoolParams
                  , qrspsMetadata = sppMetadata stakePoolParams
                  , qrspsDeposit = qpsrDeposits poolStateResult Map.! poolId
                  , qrspsNumDelegators = Set.size $ spsDelegators stakePoolState
                  , qrspsDelegators =
                      if includeDelegators then SJust $ spsDelegators stakePoolState else SNothing
                  , qrspsRetiring = maybeToStrictMaybe $ Map.lookup poolId $ qpsrRetiring poolStateResult
                  , qrspsFutureStakePoolParams =
                      maybeToStrictMaybe $ Map.lookup poolId $ qpsrFutureStakePoolParams poolStateResult
                  }
          mkQueryResultBlsKeyState BlsKeyState {..} =
            QueryResultBlsKeyState
              { qrbksKey = bksKey
              , qrbksRegisteredIn = bksRegisteredIn
              }
        pure @Gen $ result === expected

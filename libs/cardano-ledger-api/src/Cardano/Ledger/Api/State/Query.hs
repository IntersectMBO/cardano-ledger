{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

module Cardano.Ledger.Api.State.Query (
  module Account,
  module Governance,

  -- * @GetEpochNo@
  queryCurrentEpochNo,

  -- * @GetAccountState@
  queryChainAccountState,

  -- * @GetFilteredDelegationsAndRewardAccounts@
  queryStakePoolDelegsAndRewards,

  -- * @GetGovState@
  queryGovState,

  -- * @GetConstitution@
  queryConstitution,

  -- * @GetConstitutionHash@
  queryConstitutionHash,

  -- * @GetDRepState@
  queryDRepState,

  -- * @GetDRepDelegations@
  queryDRepDelegations,

  -- * @GetDRepStakeDistr@
  queryDRepStakeDistr,

  -- * @GetRegisteredDRepStakeDistr@
  queryRegisteredDRepStakeDistr,

  -- * @GetSPOStakeDistr@
  querySPOStakeDistr,

  -- * @GetCommitteeMembersState@
  queryCommitteeMembersState,

  -- * @GetCurrentPParams@
  queryCurrentPParams,

  -- * @GetFuturePParams@
  queryFuturePParams,

  -- * @GetProposals@
  queryProposals,

  -- * @GetRatifyState@
  queryRatifyState,

  -- * @GetStakePoolDefaultVote@
  queryStakePoolDefaultVote,
  DefaultVote (..),

  -- * @GetPoolState@
  queryPoolParameters,
  queryPoolState,
  QueryPoolStateResult (..),
  mkQueryPoolStateResult,

  -- * @GetStakePoolState@
  queryStakePoolState,
  QueryResultStakePoolState (..),
  QueryResultBlsKeyState (..),
  toQueryResultBlsKeyState,

  -- * @GetPoolDistr2@
  querySetSnapshotStakePoolDistr,
  QueryResultPoolDistr (..),
  QueryResultIndividualPoolStake (..),
  toQueryResultPoolDistr,
  toQueryResultIndividualPoolStake,

  -- * @GetStakeSnapshots@
  queryStakeSnapshots,
  StakeSnapshot (..),
  StakeSnapshots (..),

  -- * @GetLedgerPeerSnapshot@
  queryStakePoolRelays,

  -- * @GetNonMyopicMemberRewards@
  queryNonMyopicMemberRewards,
  QueryResultNonMyopicMemberRewards (..),

  -- * @GetLeiosCommittee@
  queryLeiosCommittee,
  QueryResultLeiosCommittee (..),
  QueryResultLeiosSeat (..),

  -- * For testing
  getNextEpochCommitteeMembers,
) where

import Cardano.Ledger.Api.State.Query.Account as Account
import Cardano.Ledger.Api.State.Query.Governance as Governance
import Cardano.Ledger.BaseTypes (
  EpochNo,
  Globals,
  KeyValuePairs (..),
  Network,
  NonZero,
  ProtVer (..),
  StrictMaybe (..),
  ToKeyValuePairs (..),
  UnitInterval,
  maybeToStrictMaybe,
  strictMaybeToMaybe,
 )
import Cardano.Ledger.Binary
import Cardano.Ledger.Coin (Coin (..), CompactForm (..))
import Cardano.Ledger.Compactible (fromCompact)
import Cardano.Ledger.Conway.Governance (
  Committee (committeeMembers),
  Constitution (constitutionAnchor),
  ConwayEraGov (..),
  DRepPulser (..),
  DRepPulsingState (..),
  DefaultVote (..),
  GovActionId,
  GovActionState (..),
  PulsingSnapshot,
  RatifyState,
  committeeThresholdL,
  defaultStakePoolVote,
  ensCommitteeL,
  finishDRepPulser,
  proposalsDeposits,
  psDRepDistr,
  psPoolDistr,
  psProposalsL,
  rsEnactStateL,
 )
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Conway.State
import Cardano.Ledger.Core
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.DRep (credToDRep, dRepToCred)
import qualified Cardano.Ledger.Shelley.API.Wallet as Wallet
import Cardano.Ledger.Shelley.LedgerState
import Control.DeepSeq
import Control.Monad (guard)
import Data.Aeson (ToJSON (..), object, pairs, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Base16 as B16
import Data.Foldable (fold, foldMap')
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (Down (..))
import Data.Sequence (Seq (..))
import qualified Data.Sequence as Seq
import Data.Sequence.Strict (StrictSeq (..))
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text.Encoding as Text
import qualified Data.VMap as VMap
import Data.Vector (Vector)
import qualified Data.Vector as V
import qualified Data.Vector.Algorithms.Intro as Intro
import qualified Data.Vector.Strict as VS
import GHC.Generics (Generic)
import Lens.Micro

-- | Implementation for @GetFilteredDelegationsAndRewardAccounts@ query.
queryStakePoolDelegsAndRewards ::
  EraCertState era =>
  NewEpochState era ->
  Set (Credential Staking) ->
  ( Map (Credential Staking) (KeyHash StakePool)
  , Map (Credential Staking) Coin
  )
queryStakePoolDelegsAndRewards nes creds =
  let accountsMap = nes ^. nesEsL . esLStateL . lsCertStateL . certDStateL . accountsL . accountsMapL
      accountsMapFiltered = accountsMap `Map.restrictKeys` creds
   in ( Map.mapMaybe (^. stakePoolDelegationAccountStateL) accountsMapFiltered
      , Map.map (fromCompact . (^. balanceAccountStateL)) accountsMapFiltered
      )

queryConstitution :: ConwayEraGov era => NewEpochState era -> Constitution era
queryConstitution = (^. constitutionGovStateL) . queryGovState

queryConstitutionHash ::
  ConwayEraGov era =>
  NewEpochState era ->
  SafeHash AnchorData
queryConstitutionHash nes =
  anchorDataHash . constitutionAnchor $ queryConstitution nes

-- | This query returns all of the state related to governance
queryGovState :: NewEpochState era -> GovState era
queryGovState nes = nes ^. nesEpochStateL . epochStateGovStateL

-- | Query DRep state.
queryDRepState ::
  ConwayEraCertState era =>
  NewEpochState era ->
  -- | Specify a set of DRep credentials whose state should be returned. When this set is
  -- empty, states for all of the DReps will be returned.
  Set (Credential DRepRole) ->
  Map (Credential DRepRole) DRepState
queryDRepState nes creds
  | null creds = updateDormantDRepExpiry' vState ^. vsDRepsL
  | otherwise = updateDormantDRepExpiry' vStateFiltered ^. vsDRepsL
  where
    vStateFiltered = vState & vsDRepsL %~ (`Map.restrictKeys` creds)
    vState = nes ^. nesEsL . esLStateL . lsCertStateL . certVStateL
    updateDormantDRepExpiry' = Conway.updateDormantDRepExpiry (nes ^. nesELL)

-- | Query the delegators delegated to each DRep, including
-- @AlwaysAbstain@ and @NoConfidence@.
queryDRepDelegations ::
  forall era.
  ConwayEraCertState era =>
  NewEpochState era ->
  -- | Specify a set of DReps whose state should be returned. When this set is
  -- empty, states for all of the DReps will be returned.
  Set DRep ->
  Map DRep (Set (Credential Staking))
queryDRepDelegations nes dreps =
  case getDRepCreds dreps of
    Just creds ->
      Map.map drepDelegs $
        Map.mapKeys credToDRep ((vState ^. vsDRepsL) `Map.restrictKeys` creds)
    Nothing ->
      -- Whenever predefined `AlwaysAbstain` or `AlwaysNoConfidence` are
      -- requested we are forced to iterate over all accounts and find those
      -- delegations.
      Map.foldlWithKey'
        ( \m cred cas ->
            case cas ^. dRepDelegationAccountStateL of
              Just drep
                | Set.null dreps || drep `Set.member` dreps ->
                    Map.insertWith (<>) drep (Set.singleton cred) m
              _ ->
                m
        )
        Map.empty
        (dState ^. accountsL . accountsMapL)
  where
    dState = nes ^. nesEsL . esLStateL . lsCertStateL . certDStateL
    vState = nes ^. nesEsL . esLStateL . lsCertStateL . certVStateL
    -- Find all credentials for requested DReps, but only when we don't care
    -- about predefined DReps
    getDRepCreds ds = do
      guard $ not $ Set.null ds
      Set.fromList <$> traverse dRepToCred (Set.elems ds)

-- | Query DRep stake distribution. Note that this can be an expensive query because there
-- is a chance that current distribution has not been fully computed yet.
queryDRepStakeDistr ::
  ConwayEraGov era =>
  NewEpochState era ->
  -- | Specify DRep Ids whose stake distribution should be returned. When this set is
  -- empty, distributions for all of the DReps will be returned.
  Set DRep ->
  Map DRep Coin
queryDRepStakeDistr nes creds
  | null creds = Map.map fromCompact distr
  | otherwise = Map.map fromCompact $ distr `Map.restrictKeys` creds
  where
    distr = psDRepDistr . fst $ finishedPulserState nes

-- | Query the stake distribution of the registered DReps. This does not
-- include the @AlwaysAbstain@ and @NoConfidence@ DReps.
queryRegisteredDRepStakeDistr ::
  (ConwayEraGov era, ConwayEraCertState era) =>
  NewEpochState era ->
  -- | Specify DRep Ids whose stake distribution should be returned. When this set is
  -- empty, distributions for all of the registered DReps will be returned.
  Set (Credential DRepRole) ->
  Map (Credential DRepRole) Coin
queryRegisteredDRepStakeDistr nes creds =
  Map.foldlWithKey' computeDistr mempty selectedDReps
  where
    selectedDReps
      | null creds = registeredDReps
      | otherwise = registeredDReps `Map.restrictKeys` creds
    registeredDReps = nes ^. nesEsL . esLStateL . lsCertStateL . certVStateL . vsDRepsL
    computeDistr distrAcc dRepCred (DRepState {..}) =
      Map.insert dRepCred (totalDelegations drepDelegs) distrAcc
    totalDelegations =
      fromCompact . foldMap stakeAndDeposits
    instantStake = nes ^. instantStakeL . instantStakeCredentialsL
    proposalDeposits = proposalsDeposits $ nes ^. newEpochStateGovStateL . proposalsGovStateL
    stakeAndDeposits stakeCred =
      fromMaybe (CompactCoin 0) $
        Map.lookup stakeCred instantStake <> Map.lookup stakeCred proposalDeposits

-- | Query pool stake distribution.
querySPOStakeDistr ::
  ConwayEraGov era =>
  NewEpochState era ->
  Set (KeyHash StakePool) ->
  -- | Specify pool key hashes whose stake distribution should be returned. When this set is
  -- empty, distributions for all of the pools will be returned.
  Map (KeyHash StakePool) Coin
querySPOStakeDistr nes keys
  | null keys = Map.map fromCompact distr
  | otherwise = Map.map fromCompact $ distr `Map.restrictKeys` keys
  where
    distr = psPoolDistr . fst $ finishedPulserState nes

-- | Query committee members. Whenever the system is in No Confidence mode this query will
-- return `Nothing`.
queryCommitteeMembersState ::
  forall era.
  (ConwayEraGov era, ConwayEraCertState era) =>
  -- | filter by cold credentials (don't filter when empty)
  Set (Credential ColdCommitteeRole) ->
  -- | filter by hot credentials (don't filter when empty)
  Set (Credential HotCommitteeRole) ->
  -- | filter by status (don't filter when empty)
  -- (useful, for discovering, for example, only active members)
  Set MemberStatus ->
  NewEpochState era ->
  CommitteeMembersState
queryCommitteeMembersState coldCredsFilter hotCredsFilter statusFilter nes =
  let
    committee = queryGovState nes ^. committeeGovStateL
    comMembers = foldMap' committeeMembers committee
    nextComMembers = getNextEpochCommitteeMembers nes
    comStateMembers =
      csCommitteeCreds $
        nes ^. nesEpochStateL . esLStateL . lsCertStateL . certVStateL . vsCommitteeStateL

    withFilteredColdCreds s
      | Set.null coldCredsFilter = s
      | otherwise = s `Set.intersection` coldCredsFilter

    relevantColdKeys
      | Set.null statusFilter || Set.member Unrecognized statusFilter =
          withFilteredColdCreds $
            Set.unions
              [ Map.keysSet comMembers
              , Map.keysSet comStateMembers
              , Map.keysSet nextComMembers
              ]
      | otherwise = withFilteredColdCreds $ Map.keysSet comMembers

    relevantHotKeys =
      Set.fromList
        [ ck
        | (ck, CommitteeHotCredential hk) <- Map.toList comStateMembers
        , hk `Set.member` hotCredsFilter
        ]

    relevant
      | Set.null hotCredsFilter = relevantColdKeys
      | otherwise = relevantColdKeys `Set.intersection` relevantHotKeys

    cms = Map.mapMaybe id $ Map.fromSet mkMaybeMemberState relevant
    currentEpoch = nes ^. nesELL

    mkMaybeMemberState ::
      Credential ColdCommitteeRole ->
      Maybe CommitteeMemberState
    mkMaybeMemberState coldCred = do
      let mbExpiry = Map.lookup coldCred comMembers
      let status = case mbExpiry of
            Nothing -> Unrecognized
            Just expiry
              | currentEpoch > expiry -> Expired
              | otherwise -> Active
      guard (null statusFilter || status `Set.member` statusFilter)
      let hkStatus =
            case Map.lookup coldCred comStateMembers of
              Nothing -> MemberNotAuthorized
              Just (CommitteeMemberResigned anchor) -> MemberResigned (strictMaybeToMaybe anchor)
              Just (CommitteeHotCredential hk) -> MemberAuthorized hk
      pure $ CommitteeMemberState hkStatus status mbExpiry (nextEpochChange coldCred)

    nextEpochChange :: Credential ColdCommitteeRole -> NextEpochChange
    nextEpochChange ck
      | not inCurrent && inNext = ToBeEnacted
      | not inNext = ToBeRemoved
      | Just curTerm <- lookupCurrent
      , Just nextTerm <- lookupNext
      , curTerm /= nextTerm
      , -- if the term is adjusted such that it expires in the next epoch,
        -- we set it to ToBeExpired instead of TermAdjusted
        not expiringNext =
          TermAdjusted nextTerm
      | expiringCurrent || expiringNext = ToBeExpired
      | otherwise = NoChangeExpected
      where
        lookupCurrent = Map.lookup ck comMembers
        lookupNext = Map.lookup ck nextComMembers
        inCurrent = isJust lookupCurrent
        inNext = isJust lookupNext
        expiringCurrent = lookupCurrent == Just currentEpoch
        expiringNext = lookupNext == Just currentEpoch
   in
    CommitteeMembersState
      { csCommittee = cms
      , csThreshold = strictMaybeToMaybe $ (^. committeeThresholdL) <$> committee
      , csEpochNo = currentEpoch
      }

getNextEpochCommitteeMembers ::
  ConwayEraGov era =>
  NewEpochState era ->
  Map (Credential ColdCommitteeRole) EpochNo
getNextEpochCommitteeMembers nes =
  let ratifyState = queryRatifyState nes
      committee = ratifyState ^. rsEnactStateL . ensCommitteeL
   in foldMap' committeeMembers committee

-- | This is a simple lookup into the state for the values of current protocol
-- parameters. These values can change on the epoch boundary. Use `queryFuturePParams` to
-- see if we are aware of any upcoming changes.
queryCurrentPParams :: EraGov era => NewEpochState era -> PParams era
queryCurrentPParams nes = queryGovState nes ^. curPParamsGovStateL

-- | This query will return values for protocol parameters that are likely to be adopted
-- at the next epoch boundary. It is only when we passed 2 stability windows before the
-- end of the epoch that users can rely on this query to produce stable results.
queryFuturePParams :: EraGov era => NewEpochState era -> Maybe (PParams era)
queryFuturePParams nes =
  case queryGovState nes ^. futurePParamsGovStateL of
    NoPParamsUpdate -> Nothing
    PotentialPParamsUpdate mpp -> mpp
    DefinitePParamsUpdate pp -> Just pp

-- | Query proposals that are considered for ratification.
queryProposals ::
  ConwayEraGov era =>
  NewEpochState era ->
  -- | Specify a set of Governance Action IDs to filter the proposals. When this set is
  -- empty, all the proposals considered for ratification will be returned.
  Set GovActionId ->
  Seq (GovActionState era)
queryProposals nes gids
  | null gids = proposals
  -- TODO: Add `filter` to `cardano-strict-containers`
  | otherwise =
      Seq.filter (\GovActionState {..} -> gasId `Set.member` gids) proposals
  where
    proposals = fromStrict $ case nes ^. newEpochStateGovStateL . drepPulsingStateGovStateL of
      DRComplete snap _rs -> snap ^. psProposalsL
      DRPulsing DRepPulser {..} -> dpProposals

-- | Query ratification state.
queryRatifyState :: ConwayEraGov era => NewEpochState era -> RatifyState era
queryRatifyState = snd . finishedPulserState

finishedPulserState ::
  ConwayEraGov era =>
  NewEpochState era ->
  (PulsingSnapshot era, RatifyState era)
finishedPulserState nes = finishDRepPulser (nes ^. newEpochStateGovStateL . drepPulsingStateGovStateL)

-- | Query a stake pool's account address delegatee which determines the pool's default vote
-- in absence of an explicit vote. Note that this is different from the delegatee determined
-- by the credential of the stake pool itself.
queryStakePoolDefaultVote ::
  (EraCertState era, ConwayEraAccounts era) =>
  NewEpochState era ->
  -- | Specify the key hash of the pool whose default vote should be returned.
  KeyHash StakePool ->
  DefaultVote
queryStakePoolDefaultVote nes poolId =
  defaultStakePoolVote poolId (nes ^. nesEsL . epochStateStakePoolsL) $
    nes ^. nesEsL . esLStateL . lsCertStateL . certDStateL . accountsL

-- | Used only for the `queryPoolState` query. This resembles the older way of
-- representing StakePoolState in Ledger.
data QueryPoolStateResult era = QueryPoolStateResult
  { qpsrStakePoolParams :: !(Map (KeyHash StakePool) (StakePoolParams era))
  , qpsrFutureStakePoolParams :: !(Map (KeyHash StakePool) (StakePoolParams era))
  , qpsrRetiring :: !(Map (KeyHash StakePool) EpochNo)
  , qpsrDeposits :: !(Map (KeyHash StakePool) Coin)
  }
  deriving (Show, Eq, Generic)
  deriving (ToJSON) via KeyValuePairs (QueryPoolStateResult era)

instance EncCBOR (QueryPoolStateResult era) where
  encCBOR (QueryPoolStateResult a b c d) =
    encodeListLen 4 <> encCBOR a <> encCBOR b <> encCBOR c <> encCBOR d

instance Era era => DecCBOR (QueryPoolStateResult era) where
  decCBOR = decodeRecordNamed "QueryPoolStateResult" (const 4) $ do
    qpsrStakePoolParams <- decCBOR
    qpsrFutureStakePoolParams <- decCBOR
    qpsrRetiring <- decCBOR
    qpsrDeposits <- decCBOR
    pure
      QueryPoolStateResult {qpsrStakePoolParams, qpsrFutureStakePoolParams, qpsrRetiring, qpsrDeposits}

instance ToKeyValuePairs (QueryPoolStateResult era) where
  toKeyValuePairs qpsr@(QueryPoolStateResult _ _ _ _) =
    let QueryPoolStateResult {..} = qpsr
     in [ "stakePoolParams" .= qpsrStakePoolParams
        , "futureStakePoolParams" .= qpsrFutureStakePoolParams
        , "retiring" .= qpsrRetiring
        , "deposits" .= qpsrDeposits
        ]

mkQueryPoolStateResult ::
  (forall x. Map.Map (KeyHash StakePool) x -> Map.Map (KeyHash StakePool) x) ->
  PState era ->
  Network ->
  QueryPoolStateResult era
mkQueryPoolStateResult f ps network =
  QueryPoolStateResult
    { qpsrStakePoolParams =
        Map.mapWithKey (stakePoolStateToStakePoolParams network) restrictedStakePools
    , qpsrFutureStakePoolParams = f $ psFutureStakePoolParams ps
    , qpsrRetiring = f $ psRetiring ps
    , qpsrDeposits = Map.map (fromCompact . spsDeposit) restrictedStakePools
    }
  where
    restrictedStakePools = f $ psStakePools ps

-- | Query the QueryPoolStateResult. This is slightly different from the internal
-- representation used by Ledger and is intended to resemble how the internal
-- representation used to be.
queryPoolState ::
  EraCertState era =>
  NewEpochState era -> Maybe (Set (KeyHash StakePool)) -> Network -> QueryPoolStateResult era
queryPoolState nes mPoolKeys network =
  let pstate = nes ^. nesEsL . esLStateL . lsCertStateL . certPStateL
      f :: forall x. Map.Map (KeyHash StakePool) x -> Map.Map (KeyHash StakePool) x
      f = case mPoolKeys of
        Nothing -> id
        Just keys -> (`Map.restrictKeys` keys)
   in mkQueryPoolStateResult f pstate network

-- | Query the current StakePoolParams.
queryPoolParameters ::
  EraCertState era =>
  Network ->
  NewEpochState era ->
  Set (KeyHash StakePool) ->
  Map (KeyHash StakePool) (StakePoolParams era)
queryPoolParameters network nes poolKeys =
  let pools = nes ^. nesEsL . esLStateL . lsCertStateL . certPStateL . psStakePoolsL
   in Map.mapWithKey (stakePoolStateToStakePoolParams network) $ Map.restrictKeys pools poolKeys

-- | State of a registered stake pool, as reported by `queryStakePoolState`.
data QueryResultStakePoolState era = QueryResultStakePoolState
  { qrspsVrf :: !(VRFVerKeyHash StakePoolVRF)
  , qrspsBlsKeyState :: !(StrictMaybe QueryResultBlsKeyState)
  , qrspsPledge :: !Coin
  , qrspsCost :: !Coin
  , qrspsMargin :: !UnitInterval
  , qrspsAccountId :: !AccountId
  , qrspsOwners :: !(Set (KeyHash Staking))
  , qrspsRelays :: !(StrictSeq StakePoolRelay)
  , qrspsMetadata :: !(StrictMaybe PoolMetadata)
  , qrspsDeposit :: !Coin
  , qrspsNumDelegators :: !Int
  , qrspsDelegators :: !(StrictMaybe (Set (Credential Staking)))
  , qrspsRetiring :: !(StrictMaybe EpochNo)
  , qrspsFutureStakePoolParams :: !(StrictMaybe (StakePoolParams era))
  }
  deriving (Eq, Show, Generic)
  deriving (ToJSON) via KeyValuePairs (QueryResultStakePoolState era)

instance EncCBOR (QueryResultStakePoolState era) where
  encCBOR x@(QueryResultStakePoolState _ _ _ _ _ _ _ _ _ _ _ _ _ _) =
    let QueryResultStakePoolState {..} = x
     in encodeListLen 14
          <> encCBOR qrspsVrf
          <> encodeNullStrictMaybe encCBOR qrspsBlsKeyState
          <> encCBOR qrspsPledge
          <> encCBOR qrspsCost
          <> encCBOR qrspsMargin
          <> encCBOR qrspsAccountId
          <> encCBOR qrspsOwners
          <> encCBOR qrspsRelays
          <> encodeNullStrictMaybe encCBOR qrspsMetadata
          <> encCBOR qrspsDeposit
          <> encCBOR qrspsNumDelegators
          <> encodeNullStrictMaybe encCBOR qrspsDelegators
          <> encodeNullStrictMaybe encCBOR qrspsRetiring
          <> encodeNullStrictMaybe encCBOR qrspsFutureStakePoolParams

instance Era era => DecCBOR (QueryResultStakePoolState era) where
  decCBOR =
    decodeRecordNamed "QueryResultStakePoolState" (const 14) $
      QueryResultStakePoolState
        <$> decCBOR
        <*> decodeNullStrictMaybe decCBOR
        <*> decCBOR
        <*> decCBOR
        <*> decCBOR
        <*> decCBOR
        <*> decCBOR
        <*> decCBOR
        <*> decodeNullStrictMaybe decCBOR
        <*> decCBOR
        <*> decCBOR
        <*> decodeNullStrictMaybe decCBOR
        <*> decodeNullStrictMaybe decCBOR
        <*> decodeNullStrictMaybe decCBOR

instance ToKeyValuePairs (QueryResultStakePoolState era) where
  toKeyValuePairs x@(QueryResultStakePoolState _ _ _ _ _ _ _ _ _ _ _ _ _ _) =
    let QueryResultStakePoolState {..} = x
     in [ "vrf" .= qrspsVrf
        , "blsKey" .= qrspsBlsKeyState
        , "pledge" .= qrspsPledge
        , "cost" .= qrspsCost
        , "margin" .= qrspsMargin
        , "accountId" .= qrspsAccountId
        , "owners" .= qrspsOwners
        , "relays" .= qrspsRelays
        , "metadata" .= qrspsMetadata
        , "deposit" .= qrspsDeposit
        , "numDelegators" .= qrspsNumDelegators
        , "delegators" .= qrspsDelegators
        , "retiring" .= qrspsRetiring
        , "futureStakePoolParams" .= qrspsFutureStakePoolParams
        ]

data QueryResultBlsKeyState = QueryResultBlsKeyState
  { qrbksKey :: !(LeiosVerificationKey ProvenPossession)
  , qrbksRegisteredIn :: !EpochNo
  }
  deriving (Eq, Show, Generic)
  deriving (ToJSON) via KeyValuePairs QueryResultBlsKeyState

instance EncCBOR QueryResultBlsKeyState where
  encCBOR x@(QueryResultBlsKeyState _ _) =
    let QueryResultBlsKeyState {..} = x
     in encodeListLen 2
          <> encCBOR qrbksKey
          <> encCBOR qrbksRegisteredIn

instance DecCBOR QueryResultBlsKeyState where
  decCBOR =
    decodeRecordNamed "QueryResultBlsKeyState" (const 2) $
      QueryResultBlsKeyState
        <$> decCBOR
        <*> decCBOR

instance ToKeyValuePairs QueryResultBlsKeyState where
  toKeyValuePairs x@(QueryResultBlsKeyState _ _) =
    let QueryResultBlsKeyState {..} = x
     in [ "key" .= qrbksKey
        , "registeredIn" .= qrbksRegisteredIn
        ]

toQueryResultBlsKeyState :: BlsKeyState -> QueryResultBlsKeyState
toQueryResultBlsKeyState BlsKeyState {..} =
  QueryResultBlsKeyState
    { qrbksKey = bksKey
    , qrbksRegisteredIn = bksRegisteredIn
    }

-- | Query the state of all registered stake pools, or only of the requested ones when
-- pool ids are supplied, in which case requested pools that are not registered are left
-- out. The delegators of each pool are only included when the last argument is `True`.
queryStakePoolState ::
  EraCertState era =>
  NewEpochState era ->
  Maybe (Set (KeyHash StakePool)) ->
  Bool ->
  Map (KeyHash StakePool) (QueryResultStakePoolState era)
queryStakePoolState nes mPoolKeys includeDelegators =
  Map.mapWithKey toQueryResultStakePoolState $
    maybe stakePools (Map.restrictKeys stakePools) mPoolKeys
  where
    pState = nes ^. nesEsL . esLStateL . lsCertStateL . certPStateL
    stakePools = psStakePools pState
    toQueryResultStakePoolState poolId stakePoolState =
      QueryResultStakePoolState
        { qrspsVrf = spsVrf stakePoolState
        , qrspsBlsKeyState = spsBlsKey stakePoolState <&> toQueryResultBlsKeyState
        , qrspsPledge = spsPledge stakePoolState
        , qrspsCost = spsCost stakePoolState
        , qrspsMargin = spsMargin stakePoolState
        , qrspsAccountId = spsAccountId stakePoolState
        , qrspsOwners = spsOwners stakePoolState
        , qrspsRelays = spsRelays stakePoolState
        , qrspsMetadata = spsMetadata stakePoolState
        , qrspsDeposit = fromCompact $ spsDeposit stakePoolState
        , qrspsNumDelegators = Set.size $ spsDelegators stakePoolState
        , qrspsDelegators =
            if includeDelegators then SJust $ spsDelegators stakePoolState else SNothing
        , qrspsRetiring = maybeToStrictMaybe $ Map.lookup poolId $ psRetiring pState
        , qrspsFutureStakePoolParams =
            maybeToStrictMaybe $ Map.lookup poolId $ psFutureStakePoolParams pState
        }

-- | The stake snapshot returns information about the mark, set, go ledger snapshots for a pool,
-- plus the total active stake for each snapshot that can be used in a 'sigma' calculation.
--
-- Each snapshot is taken at the end of a different era. The go snapshot is the current one and
-- was taken two epochs earlier, set was taken one epoch ago, and mark was taken immediately
-- before the start of the current epoch.
data StakeSnapshot = StakeSnapshot
  { ssMarkPool :: !Coin
  , ssSetPool :: !Coin
  , ssGoPool :: !Coin
  }
  deriving (Eq, Show, Generic)

instance NFData StakeSnapshot

instance EncCBOR StakeSnapshot where
  encCBOR
    StakeSnapshot
      { ssMarkPool
      , ssSetPool
      , ssGoPool
      } =
      encodeListLen 3
        <> encCBOR ssMarkPool
        <> encCBOR ssSetPool
        <> encCBOR ssGoPool

instance DecCBOR StakeSnapshot where
  decCBOR = do
    enforceSize "StakeSnapshot" 3
    StakeSnapshot
      <$> decCBOR
      <*> decCBOR
      <*> decCBOR

instance ToJSON StakeSnapshot where
  toJSON = object . stakeSnapshotToPair
  toEncoding = pairs . mconcat . stakeSnapshotToPair

stakeSnapshotToPair :: Aeson.KeyValue e a => StakeSnapshot -> [a]
stakeSnapshotToPair
  StakeSnapshot
    { ssMarkPool
    , ssSetPool
    , ssGoPool
    } =
    [ "stakeMark" .= ssMarkPool
    , "stakeSet" .= ssSetPool
    , "stakeGo" .= ssGoPool
    ]

data StakeSnapshots = StakeSnapshots
  { ssStakeSnapshots :: !(Map (KeyHash StakePool) StakeSnapshot)
  , ssMarkTotal :: !(NonZero Coin)
  , ssSetTotal :: !(NonZero Coin)
  , ssGoTotal :: !(NonZero Coin)
  }
  deriving (Eq, Show, Generic)

instance NFData StakeSnapshots

instance EncCBOR StakeSnapshots where
  encCBOR
    StakeSnapshots
      { ssStakeSnapshots
      , ssMarkTotal
      , ssSetTotal
      , ssGoTotal
      } =
      encodeListLen 4
        <> encCBOR ssStakeSnapshots
        <> encCBOR ssMarkTotal
        <> encCBOR ssSetTotal
        <> encCBOR ssGoTotal

instance DecCBOR StakeSnapshots where
  decCBOR = do
    enforceSize "StakeSnapshots" 4
    StakeSnapshots
      <$> decCBOR
      <*> decCBOR
      <*> decCBOR
      <*> decCBOR

instance ToJSON StakeSnapshots where
  toJSON = object . stakeSnapshotsToPair
  toEncoding = pairs . mconcat . stakeSnapshotsToPair

stakeSnapshotsToPair ::
  Aeson.KeyValue e a => StakeSnapshots -> [a]
stakeSnapshotsToPair
  StakeSnapshots
    { ssStakeSnapshots
    , ssMarkTotal
    , ssSetTotal
    , ssGoTotal
    } =
    [ "pools" .= ssStakeSnapshots
    , "total"
        .= object
          [ "stakeMark" .= ssMarkTotal
          , "stakeSet" .= ssSetTotal
          , "stakeGo" .= ssGoTotal
          ]
    ]

-- | Report stake per pool per snapshot as well as total active stake per snapshot.
--
-- /Note/ - Whenever poolIds are not supplied, we collect all of the pools, even if they don't have
-- any delegations. Otherwise we filter out for exact poolIds that were supplied. In both cases it
-- means that there can be pools that have zero stake in all three snapshot, but the meaning of that
-- can be very different:
--
-- * either the pool has no delegations, or
-- * it was explicitly requested even though it has no stake or not even registered
--
-- However, starting with Protocol Version 11 we remove this strange inconsistency and only ever
-- report stake pools with non-zero stake, which means pools without delegations (hence without any stake in any of the three snapshots) are no longer included in the results.
queryStakeSnapshots ::
  EraGov era =>
  NewEpochState era ->
  Maybe (Set (KeyHash StakePool)) ->
  StakeSnapshots
queryStakeSnapshots nes mPoolIds =
  let snaps = esSnapshots $ nesEs nes
      markSnap = snaps ^. ssStakeMarkL . msSnapShotL
      setSnap = snaps ^. ssStakeSetL . ssSnapShotL
      goSnap = snaps ^. ssStakeGoL . gsSnapShotL

      mkStakeSnapshotMaybe poolId = do
        let
          markPoolStake = spssStake <$> VMap.lookup poolId (ssStakePoolsSnapShot markSnap)
          setPoolStake = spssStake <$> VMap.lookup poolId (ssStakePoolsSnapShot setSnap)
          goPoolStake = spssStake <$> VMap.lookup poolId (ssStakePoolsSnapShot goSnap)
        -- Non-registered stake pools or ones that have no stake are of no interest to us.
        guard (fold [markPoolStake, setPoolStake, goPoolStake] > Just mempty)
        Just
          StakeSnapshot
            { ssMarkPool = maybe mempty fromCompact markPoolStake
            , ssSetPool = maybe mempty fromCompact setPoolStake
            , ssGoPool = maybe mempty fromCompact goPoolStake
            }
      mkStakeSnapshot poolId =
        let
          lookupStake =
            maybe mempty (fromCompact . spssStake) . VMap.lookup poolId . ssStakePoolsSnapShot
         in
          StakeSnapshot
            { ssMarkPool = lookupStake markSnap
            , ssSetPool = lookupStake setSnap
            , ssGoPool = lookupStake goSnap
            }
      version = pvMajor (nes ^. nesEsL . curPParamsEpochStateL . ppProtocolVersionL)
      poolIds =
        case mPoolIds of
          Nothing
            | version < natVersion @11 ->
                foldMap
                  (VMap.keysSet . VMap.filter (\_ -> (> 0) . spssNumDelegators) . ssStakePoolsSnapShot)
                  [markSnap, setSnap, goSnap]
            | otherwise ->
                foldMap
                  (VMap.keysSet . VMap.filter (\_ -> (> mempty) . spssStake) . ssStakePoolsSnapShot)
                  [markSnap, setSnap, goSnap]
          Just ids -> ids
   in StakeSnapshots
        { ssStakeSnapshots =
            if version < natVersion @11
              then Map.fromSet mkStakeSnapshot poolIds
              else Map.mapMaybe id $ Map.fromSet mkStakeSnapshotMaybe poolIds
        , ssMarkTotal = ssTotalActiveStake markSnap
        , ssSetTotal = ssTotalActiveStake setSnap
        , ssGoTotal = ssTotalActiveStake goSnap
        }

-- | Query the current epoch number.
queryCurrentEpochNo :: NewEpochState era -> EpochNo
queryCurrentEpochNo = nesEL

-- | Query chain account state (treasury and reserves).
queryChainAccountState ::
  NewEpochState era ->
  ChainAccountState
queryChainAccountState nes = nes ^. chainAccountStateL

-- | Query pool relay information with associated stake fractions.
-- Returns pools that have at least one registered relay, combining
-- relays from both current and pending (future) pool registrations.
--
-- This provides the ledger-side data needed by consensus for
-- peer discovery (GetLedgerPeerSnapshot). Consensus applies
-- networking-specific transformations (relay type conversion, big-peer
-- stake accumulation) on top of this result.
queryStakePoolRelays ::
  EraCertState era =>
  NewEpochState era ->
  Map (KeyHash StakePool) (Rational, StrictSeq StakePoolRelay)
queryStakePoolRelays nes =
  Map.mapMaybeWithKey getRelays (unPoolDistr (nes ^. nesStakePoolDistrG))
  where
    pstate = nes ^. nesEsL . esLStateL . lsCertStateL . certPStateL
    pools = psStakePools pstate
    futureParams = psFutureStakePoolParams pstate
    getRelays poolId ips =
      let curRelays = maybe mempty spsRelays $ Map.lookup poolId pools
          futRelays = maybe mempty sppRelays $ Map.lookup poolId futureParams
          allRelays = curRelays <> futRelays
       in if null allRelays
            then Nothing
            else Just (individualPoolStake ips, allRelays)

data QueryResultIndividualPoolStake = QueryResultIndividualPoolStake
  { qripsStake :: !Rational
  , qripsTotalStake :: !(CompactForm Coin)
  , qripsVrf :: !(VRFVerKeyHash StakePoolVRF)
  , qripsBls :: !(StrictMaybe QueryResultBlsKeyState)
  }
  deriving (Eq, Show, Generic)
  deriving (ToJSON) via KeyValuePairs QueryResultIndividualPoolStake

data QueryResultPoolDistr = QueryResultPoolDistr
  { qrpdDistr :: !(Map (KeyHash StakePool) QueryResultIndividualPoolStake)
  , qrpdTotalActiveStake :: !(NonZero Coin)
  }
  deriving (Eq, Show, Generic)
  deriving (ToJSON) via KeyValuePairs QueryResultPoolDistr

toQueryResultIndividualPoolStake :: IndividualPoolStake -> QueryResultIndividualPoolStake
toQueryResultIndividualPoolStake ips =
  QueryResultIndividualPoolStake
    (individualPoolStake ips)
    (individualTotalPoolStake ips)
    (individualPoolStakeVrf ips)
    (toQueryResultBlsKeyState <$> individualPoolStakeBls ips)

toQueryResultPoolDistr :: PoolDistr -> QueryResultPoolDistr
toQueryResultPoolDistr pd =
  QueryResultPoolDistr
    (Map.map toQueryResultIndividualPoolStake (unPoolDistr pd))
    (pdTotalActiveStake pd)

instance ToKeyValuePairs QueryResultIndividualPoolStake where
  toKeyValuePairs (QueryResultIndividualPoolStake stake totalStake vrf blsKey) =
    [ "individualPoolStake" .= stake
    , "individualTotalPoolStake" .= totalStake
    , "individualPoolStakeVrf" .= vrf
    ]
      <> ["individualPoolStakeBls" .= bls | SJust bls <- [blsKey]]

instance ToKeyValuePairs QueryResultPoolDistr where
  toKeyValuePairs (QueryResultPoolDistr distr total) =
    [ "unPoolDistr" .= distr
    , "pdTotalActiveStake" .= total
    ]

-- Gated identically to `IndividualPoolStake`, so the two stay byte-identical
-- and this query's wire format is unchanged for pre-Dijkstra eras.
instance EncCBOR QueryResultIndividualPoolStake where
  encCBOR (QueryResultIndividualPoolStake stake totalStake vrf blsKey) =
    mconcat
      [ ifEncodingVersionAtLeast (natVersion @12) (encodeListLen 4) (encodeListLen 3)
      , encCBOR stake
      , encCBOR totalStake
      , encCBOR vrf
      , ifEncodingVersionAtLeast (natVersion @12) (encCBOR blsKey) mempty
      ]

instance DecCBOR QueryResultIndividualPoolStake where
  decCBOR = do
    blsKeySupported <- getDecoderVersion <&> (>= natVersion @12)
    decodeRecordNamed "QueryResultIndividualPoolStake" (const (if blsKeySupported then 4 else 3)) $
      QueryResultIndividualPoolStake
        <$> decCBOR
        <*> decCBOR
        <*> decCBOR
        <*> if blsKeySupported then decCBOR else pure SNothing

instance EncCBOR QueryResultPoolDistr where
  encCBOR (QueryResultPoolDistr distr total) =
    encodeListLen 2
      <> encCBOR distr
      <> encCBOR total

instance DecCBOR QueryResultPoolDistr where
  decCBOR =
    decodeRecordNamed "QueryResultPoolDistr" (const 2) $
      QueryResultPoolDistr <$> decCBOR <*> decCBOR

-- | Query the pool distribution derived from the set-snapshot.
--
-- Returns the pre-computed 'PoolDistr' stored in the set snapshot
-- (@nesStakePoolDistrG@), optionally filtered to the given set of pools. Empty set
-- returns all pools.
querySetSnapshotStakePoolDistr ::
  NewEpochState era ->
  Set (KeyHash StakePool) ->
  QueryResultPoolDistr
querySetSnapshotStakePoolDistr nes poolIds
  | Set.null poolIds = toQueryResultPoolDistr pd
  | otherwise =
      toQueryResultPoolDistr (pd {unPoolDistr = Map.restrictKeys (unPoolDistr pd) poolIds})
  where
    pd = nes ^. nesStakePoolDistrG

data QueryResultNonMyopicMemberRewards = QueryResultNonMyopicMemberRewards
  { unNonMyopicMemberRewards ::
      !(Map (Either Coin (Credential Staking)) (Map (KeyHash StakePool) Coin))
  }
  deriving (Eq, Show, Generic)

instance NFData QueryResultNonMyopicMemberRewards

instance EncCBOR QueryResultNonMyopicMemberRewards where
  encCBOR (QueryResultNonMyopicMemberRewards m) = encCBOR m

instance DecCBOR QueryResultNonMyopicMemberRewards where
  decCBOR = QueryResultNonMyopicMemberRewards <$> decCBOR

queryNonMyopicMemberRewards ::
  (EraGov era, EraStake era, EraCertState era) =>
  Globals ->
  NewEpochState era ->
  Set (Either Coin (Credential Staking)) ->
  QueryResultNonMyopicMemberRewards
queryNonMyopicMemberRewards g st s =
  QueryResultNonMyopicMemberRewards $ Wallet.getNonMyopicMemberRewards g st s

-- | A committee seat: a weight and an optional BLS key (e.g. when not yet
-- registered).
data QueryResultLeiosSeat = QueryResultLeiosSeat
  { qrlsWeight :: !Rational
  , qrlsVKey :: !(StrictMaybe (LeiosVerificationKey ProvenPossession))
  , qrlsPoolId :: !(KeyHash StakePool)
  }
  deriving (Show, Eq, Generic)
  deriving (ToJSON) via KeyValuePairs QueryResultLeiosSeat

instance NFData QueryResultLeiosSeat

instance EncCBOR QueryResultLeiosSeat where
  encCBOR (QueryResultLeiosSeat weight vKey poolId) =
    encodeListLen 3
      <> encCBOR weight
      <> encCBOR vKey
      <> encCBOR poolId

instance DecCBOR QueryResultLeiosSeat where
  decCBOR =
    decodeRecordNamed "QueryResultLeiosSeat" (const 3) $
      QueryResultLeiosSeat <$> decCBOR <*> decCBOR <*> decCBOR

instance ToKeyValuePairs QueryResultLeiosSeat where
  toKeyValuePairs (QueryResultLeiosSeat weight vKey poolId) =
    [ "poolId" .= poolId
    , "vKey" .= (vkeyToHex <$> vKey)
    , "weight" .= weight
    ]
    where
      vkeyToHex = Text.decodeLatin1 . B16.encode . rawEncodeFixedSized

toQueryResultLeiosSeat :: LeiosSeat -> KeyHash StakePool -> QueryResultLeiosSeat
toQueryResultLeiosSeat LeiosSeat {..} poolId =
  QueryResultLeiosSeat
    { qrlsWeight = seatWeight
    , qrlsVKey = seatVKey
    , qrlsPoolId = poolId
    }

data QueryResultLeiosCommittee = QueryResultLeiosCommittee
  { qrlcCurrentLeiosCommittee :: !(Vector QueryResultLeiosSeat)
  -- ^ Committee voting on Leios endorser blocks in the current epoch, from the "Set" snapshot.
  , qrlcFutureLeiosCommittee :: !(StrictMaybe (Vector QueryResultLeiosSeat))
  -- ^ Committee from the "Mark" snapshot that will be used for Leios voting next epoch.
  -- It is marked as Maybe, because with full utilization of LedgerHD an answer for this field
  -- will not be available until somewhere in the middle of the epoch.
  }
  deriving (Eq, Show, Generic)
  deriving (ToJSON) via KeyValuePairs QueryResultLeiosCommittee

instance NFData QueryResultLeiosCommittee

instance ToKeyValuePairs QueryResultLeiosCommittee where
  toKeyValuePairs (QueryResultLeiosCommittee current mFuture) =
    [ "currentLeiosCommittee" .= current
    , "futureLeiosCommittee" .= mFuture
    ]

instance EncCBOR QueryResultLeiosCommittee where
  encCBOR (QueryResultLeiosCommittee current mFuture) =
    encodeListLen 2
      <> encCBOR current
      <> encCBOR mFuture

instance DecCBOR QueryResultLeiosCommittee where
  decCBOR =
    decodeRecordNamed "QueryResultLeiosCommittee" (const 2) $
      QueryResultLeiosCommittee <$> decCBOR <*> decCBOR

queryLeiosCommittee :: NewEpochState era -> QueryResultLeiosCommittee
queryLeiosCommittee nes =
  QueryResultLeiosCommittee
    { qrlcCurrentLeiosCommittee = toQueryResultLeiosSeats currentCommittee currentDistr
    , qrlcFutureLeiosCommittee = SJust $ toQueryResultLeiosSeats futureCommittee futureDistr
    }
  where
    snapShots = nes ^. nesEsL . esSnapshotsL
    ss = snapShots ^. ssStakeSetL
    ms = snapShots ^. ssStakeMarkL
    currentCommittee = ss ^. ssLeiosCommitteeL
    currentDistr = ss ^. ssStakePoolDistrL
    futureCommittee = ms ^. msLeiosCommitteeL
    futureDistr = ms ^. msStakePoolDistrL

toQueryResultLeiosSeats :: LeiosCommittee -> PoolDistr -> Vector QueryResultLeiosSeat
toQueryResultLeiosSeats (leiosCommitteeSeats -> seats) (unPoolDistr -> distr) =
  let
    poolStakes = V.fromListN (Map.size distr) . map toSortablePoolStake $ Map.toList distr
    toSortablePoolStake (poolId, IndividualPoolStake {..}) =
      (Down . unCompactCoin $ individualTotalPoolStake, poolId)
    size = VS.length seats
    -- Only the top @size@ need to be in order, so partial-sort them in place
    -- and leave the rest untouched instead of ordering the whole vector.
    topStakes = V.take size $ V.modify (`Intro.partialSort` size) poolStakes
    seatIds = VS.fromLazy $ snd <$> topStakes
   in
    VS.toLazy $ VS.zipWith toQueryResultLeiosSeat seats seatIds

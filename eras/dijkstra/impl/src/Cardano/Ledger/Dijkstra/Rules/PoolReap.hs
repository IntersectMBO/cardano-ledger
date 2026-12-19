{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Dijkstra.Rules.PoolReap (
  POOLREAP,
) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Coin (Coin, CompactForm)
import Cardano.Ledger.Compactible (fromCompact)
import Cardano.Ledger.Conway.Governance (
  ConwayEraGov,
  gasStakePoolVotesL,
  mapProposals,
  proposalsGovStateL,
 )
import Cardano.Ledger.Credential (Credential)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Era (DijkstraEra, POOLREAP)
import Cardano.Ledger.Shelley.LedgerState (utxosDepositedL, utxosGovStateL)
import Cardano.Ledger.Shelley.Rules (
  ShelleyPoolreapEvent (..),
  ShelleyPoolreapState (..),
  poolReapAssertions,
  renderPoolReapViolation,
 )
import Cardano.Ledger.State
import Cardano.Ledger.Val ((<+>), (<->))
import Control.State.Transition (
  STS (..),
  TRC (..),
  TransitionRule,
  judgmentContext,
  tellEvent,
 )
import Data.Default (Default)
import Data.Foldable (fold)
import qualified Data.Foldable as F (foldl')
import qualified Data.Map.Merge.Strict as Map
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Void (Void)
import Lens.Micro

-- The `POOLREAP` rule of the Dijkstra era mirrors the Shelley one, except for how it keeps
-- `psVRFKeyHashes` and `psBlsKeyHashes` in sync with the registered stake pools. Dropping
-- the VRF key hashes that a re-registration supersedes, the way Shelley does, loses the
-- references that other pools still hold to the same hash. Instead, every pool that
-- switches to a different VRF key hash releases a single reference to its active one,
-- just like every retired pool releases a single reference to the VRF key hash it uses.
-- The BLS key hashes that pools stop using in the same way are removed from
-- `psBlsKeyHashes`.
-- Unlike Shelley, it does not activate future stake pool parameters: all stake pools
-- activate theirs in the `POOLUPDATE` rule, after `SNAP`.
type instance EraRuleEvent "POOLREAP" DijkstraEra = ShelleyPoolreapEvent DijkstraEra

instance
  ( Default (ShelleyPoolreapState era)
  , EraPParams era
  , ConwayEraGov era
  , EraCertState era
  ) =>
  STS (POOLREAP era)
  where
  type State (POOLREAP era) = ShelleyPoolreapState era
  type Signal (POOLREAP era) = EpochNo
  type Environment (POOLREAP era) = ()
  type BaseM (POOLREAP era) = ShelleyBase
  type PredicateFailure (POOLREAP era) = Void
  type Event (POOLREAP era) = ShelleyPoolreapEvent era
  transitionRules = [poolReapTransition]

  renderAssertionViolation = renderPoolReapViolation
  assertions = poolReapAssertions

poolReapTransition ::
  forall era. (ConwayEraGov era, EraCertState era) => TransitionRule (POOLREAP era)
poolReapTransition = do
  TRC (_, PoolreapState utxoState chainAccountState certState, currentEpochNo) <- judgmentContext

  let
    pState = certState ^. certPStateL

    retiringPoolIds :: Set (KeyHash StakePool)
    retiringPoolIds =
      Set.fromDistinctAscList
        [ poolId
        | (poolId, retirementEpochNo) <- Map.toAscList (psRetiring pState)
        , retirementEpochNo == currentEpochNo
        ]

    retiringPools :: Map.Map (KeyHash StakePool) StakePoolState
    retiringPools = Map.restrictKeys (psStakePools pState) retiringPoolIds

    -- Every pool releases a single reference to each VRF key hash it stops
    -- using, and the BLS key hashes that pools stop using are removed, which
    -- keeps the invariants documented in "Cardano.Ledger.Dijkstra.Rules.Pool".
    (vrfKeyHashes, blsKeyHashes) =
      let
        -- For retiring pools only, we need to release their futureKey
        -- occurrence _also_ because their future parameters haven't been
        -- adopted yet and never will be. While for non-retiring pools, future
        -- parameters _will_ be later adopted in POOLUPDATE.
        releasedKeys :: Eq k => (StakePoolState -> k) -> (StakePoolParams era -> k) -> [k]
        releasedKeys activeKey futureKey =
          concat . Map.elems $
            Map.merge
              ( Map.mapMissing $ \poolId stakePoolState ->
                  [activeKey stakePoolState | poolId `Set.member` retiringPoolIds]
              )
              Map.dropMissing
              ( Map.zipWithMatched $ \poolId stakePoolState stakePoolParams ->
                  let
                    active = activeKey stakePoolState
                    future = futureKey stakePoolParams
                   in
                    [active | active /= future] <> [future | poolId `Set.member` retiringPoolIds]
              )
              (pState ^. psStakePoolsL)
              (pState ^. psFutureStakePoolParamsL)
       in
        ( F.foldl'
            (flip removeVRFKeyHashOccurrence)
            (psVRFKeyHashes pState)
            (releasedKeys spsVrf sppVrf)
        , psBlsKeyHashes pState
            `Set.difference` Set.fromList
              [ blsKeyHash
              | SJust blsKeyHash <-
                  releasedKeys (fmap (hashLeiosVerificationKey . bksKey) . spsBlsKey) (fmap hashBlsKey . sppBlsKey)
              ]
        )

    -- Deposits that can be refunded and those that are unclaimed (to be
    -- deposited into the treasury).
    refunds, unclaimedDeposits :: Map.Map (Credential Staking) (CompactForm Coin)
    (refunds, unclaimedDeposits) =
      Map.partitionWithKey
        (\stakeCredential _ -> isAccountRegistered stakeCredential $ certState ^. certDStateL . accountsL)
        ( Map.fromListWith
            (<>)
            [ (unAccountId $ spsAccountId stakePoolState, spsDeposit stakePoolState)
            | stakePoolState <- Map.elems retiringPools
            ]
        )
    refundsTotal, unclaimedDepositsTotal :: CompactForm Coin
    refundsTotal = fold refunds
    unclaimedDepositsTotal = fold unclaimedDeposits

    (refundPools, unclaimedPools) =
      let
        rewardAccountsWithPool =
          Map.foldrWithKey'
            ( \poolId stakePoolState ->
                Map.insertWith
                  (Map.unionWith (<>))
                  (unAccountId $ spsAccountId stakePoolState)
                  (Map.singleton poolId (spsDeposit stakePoolState))
            )
            Map.empty
            retiringPools
       in
        Map.partitionWithKey
          (\credential _ -> isAccountRegistered credential $ certState ^. certDStateL . accountsL)
          rewardAccountsWithPool

  let
    cleanupProposalsStakePoolVotes
      -- optimization: avoid iterating over proposals when there is nothing to cleanup
      | Set.null retiringPoolIds = id
      | otherwise = mapProposals (gasStakePoolVotesL %~ (`Map.withoutKeys` retiringPoolIds))
  tellEvent $
    RetiredPools
      { refundPools
      , unclaimedPools
      , epochNo = currentEpochNo
      }
  pure $
    PoolreapState
      ( utxoState
          & utxosDepositedL %~ (<-> (fromCompact $ unclaimedDepositsTotal <> refundsTotal))
          & utxosGovStateL . proposalsGovStateL %~ cleanupProposalsStakePoolVotes
      )
      (chainAccountState & casTreasuryL %~ (<+> fromCompact unclaimedDepositsTotal))
      ( certState
          & certDStateL . accountsL
            %~ removeStakePoolDelegations (foldMap spsDelegators retiringPools)
              . addToBalanceAccounts refunds
          & certPStateL . psStakePoolsL %~ (`Map.withoutKeys` retiringPoolIds)
          & certPStateL . psRetiringL %~ (`Map.withoutKeys` retiringPoolIds)
          & certPStateL . psVRFKeyHashesL .~ vrfKeyHashes
          & certPStateL . psBlsKeyHashesL .~ blsKeyHashes
      )

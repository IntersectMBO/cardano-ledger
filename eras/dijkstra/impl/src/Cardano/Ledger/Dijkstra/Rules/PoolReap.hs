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
import Cardano.Ledger.Credential (Credential)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Era (DijkstraEra, POOLREAP)
import Cardano.Ledger.Shelley.LedgerState (utxosDepositedL)
import Cardano.Ledger.Shelley.Rules (
  ShelleyPoolreapEvent (..),
  ShelleyPoolreapState (..),
  poolReapAssertions,
  renderPoolReapViolation,
 )
import Cardano.Ledger.State
import Cardano.Ledger.Val ((<+>), (<->))
import Control.State.Transition (
  Assertion (..),
  AssertionViolation (..),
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
type instance EraRuleEvent "POOLREAP" DijkstraEra = ShelleyPoolreapEvent DijkstraEra

instance
  ( Default (ShelleyPoolreapState era)
  , EraPParams era
  , EraGov era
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

  renderAssertionViolation assertionViolation =
    renderPoolReapViolation assertionViolation
      <> foldMap renderKeyHashes (avState assertionViolation)
  assertions =
    poolReapAssertions
      <> [ PostCondition
             "VRF and BLS key hashes must match those recomputed from the stake pools (POOLREAP)"
             (\_trc -> uncurry (==) . recomputedKeyHashes)
         ]

-- | The pool state that @POOLREAP@ leaves behind, together with the same state with its VRF
-- and BLS key hashes recomputed from the stake pools that remain registered. Its
-- post-condition requires them to be equal.
recomputedKeyHashes :: EraCertState era => ShelleyPoolreapState era -> (PState era, PState era)
recomputedKeyHashes poolreapState =
  let pState = prCertState poolreapState ^. certPStateL
   in (pState, populateBlsKeyHashes $ populateVRFKeyHashes pState)

renderKeyHashes :: EraCertState era => ShelleyPoolreapState era -> String
renderKeyHashes poolreapState =
  let (pState, recomputedPState) = recomputedKeyHashes poolreapState
   in "\nVRF key hash counts (psVRFKeyHashes) = "
        <> show (unNonZero <$> psVRFKeyHashes pState)
        <> "\nVRF key hash counts recomputed from the stake pools (populateVRFKeyHashes) = "
        <> show (unNonZero <$> psVRFKeyHashes recomputedPState)
        <> "\nBLS key hashes (psBlsKeyHashes) = "
        <> show (psBlsKeyHashes pState)
        <> "\nBLS key hashes recomputed from the stake pools (populateBlsKeyHashes) = "
        <> show (psBlsKeyHashes recomputedPState)

poolReapTransition :: forall era. EraCertState era => TransitionRule (POOLREAP era)
poolReapTransition = do
  TRC (_, PoolreapState utxoState chainAccountState certState, currentEpochNo) <- judgmentContext

  let
    pState = certState ^. certPStateL

    -- activate future stakePools
    adoptedStakePools :: Map.Map (KeyHash StakePool) StakePoolState
    adoptedStakePools =
      Map.merge
        Map.dropMissing
        Map.preserveMissing
        ( Map.zipWithMatched $ \_ stakePoolParams stakePoolState ->
            mkStakePoolState
              currentEpochNo
              -- the pool keeps the epoch its voting key was registered in unless the re-registration actually rotates it
              (stakePoolState ^. spsBlsKeyL)
              (stakePoolState ^. spsDepositL)
              (stakePoolState ^. spsDelegatorsL)
              stakePoolParams
        )
        (pState ^. psFutureStakePoolParamsL)
        (pState ^. psStakePoolsL)

    retiringPoolIds :: Set (KeyHash StakePool)
    retiringPoolIds =
      Set.fromDistinctAscList
        [ poolId
        | (poolId, retirementEpochNo) <- Map.toAscList (psRetiring pState)
        , retirementEpochNo == currentEpochNo
        ]

    retiringPools :: Map.Map (KeyHash StakePool) StakePoolState
    retiringPools = Map.restrictKeys adoptedStakePools retiringPoolIds

    -- Every pool releases a single reference to each VRF key hash it stops using, and the BLS
    -- key hashes that pools stop using are removed, which keeps the invariants documented in
    -- "Cardano.Ledger.Dijkstra.Rules.Pool".
    (vrfKeyHashes, blsKeyHashes) =
      -- The keys that pools stop using, as given by `activeKey` and `futureKey` for their
      -- active and future parameters: a pool whose future parameters change its key stops
      -- using the active one once they are adopted, and a retiring pool stops using the one
      -- it has by then. A key that several of these pools share is listed once for each of
      -- them.
      let
        releasedKeys :: Eq k => (StakePoolState -> k) -> (StakePoolParams era -> k) -> [k]
        releasedKeys activeKey futureKey =
          Map.elems
            ( Map.merge
                Map.dropMissing
                Map.dropMissing
                ( Map.zipWithMaybeMatched $ \_ stakePoolState stakePoolParams ->
                    let key = activeKey stakePoolState
                     in if key /= futureKey stakePoolParams then Just key else Nothing
                )
                (pState ^. psStakePoolsL)
                (pState ^. psFutureStakePoolParamsL)
            )
            <> (activeKey <$> Map.elems retiringPools)
       in
        ( F.foldl'
            (flip removeVRFKeyHashOccurrence)
            (psVRFKeyHashes pState)
            (releasedKeys spsVrf sppVrf)
        , psBlsKeyHashes pState
            `Set.difference` Set.fromList
              [ blsKeyHash
              | SJust blsKeyHash <-
                  releasedKeys (fmap (hashBlsKey . bksKey) . spsBlsKey) (fmap hashBlsKey . sppBlsKey)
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

  tellEvent $
    RetiredPools
      { refundPools
      , unclaimedPools
      , epochNo = currentEpochNo
      }
  pure $
    PoolreapState
      (utxoState & utxosDepositedL %~ (<-> (fromCompact $ unclaimedDepositsTotal <> refundsTotal)))
      (chainAccountState & casTreasuryL %~ (<+> fromCompact unclaimedDepositsTotal))
      ( certState
          & certDStateL . accountsL
            %~ removeStakePoolDelegations (foldMap spsDelegators retiringPools)
              . addToBalanceAccounts refunds
          & certPStateL . psStakePoolsL .~ (adoptedStakePools `Map.withoutKeys` retiringPoolIds)
          & certPStateL . psFutureStakePoolParamsL .~ Map.empty
          & certPStateL . psRetiringL %~ (`Map.withoutKeys` retiringPoolIds)
          & certPStateL . psVRFKeyHashesL .~ vrfKeyHashes
          & certPStateL . psBlsKeyHashesL .~ blsKeyHashes
      )

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Dijkstra.Rules.PoolUpdate (
  POOLUPDATE,
  recomputedKeyHashes,
  renderKeyHashes,
) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Era (POOLUPDATE)
import Cardano.Ledger.State
import Control.State.Transition (
  Assertion (..),
  AssertionViolation (..),
  STS (..),
  TRC (..),
  TransitionRule,
  judgmentContext,
 )
import Data.Foldable as F (foldl')
import qualified Data.Map.Merge.Strict as Map
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Void (Void)
import Lens.Micro

-- In `POOLUPDATE` we activate the future parameters of non-retiring stake pools
-- only. It runs after `SNAP`, whereas the Dijkstra `POOLREAP` rule runs before
-- it, which gives delegators an entire epoch to respond to changes in stake
-- pool parameters, as the Shelley specification promises.
--
-- The stake pools that retire activate their future parameters in `POOLREAP`
-- instead, right before they retire.
--
-- It relies on `POOLREAP` having already retired those stake pools and removed
-- their future parameters, so every future parameter it adopts belongs to a
-- stake pool that stays registered. The rules that `EPOCH` runs in between
-- leave the pool state as it is.
instance Era era => STS (POOLUPDATE era) where
  type State (POOLUPDATE era) = PState era
  type Signal (POOLUPDATE era) = EpochNo
  type Environment (POOLUPDATE era) = ()
  type BaseM (POOLUPDATE era) = ShelleyBase
  type PredicateFailure (POOLUPDATE era) = Void
  type Event (POOLUPDATE era) = Void
  transitionRules = [poolUpdateTransition]

  renderAssertionViolation av@(AssertionViolation sts msg _ _) =
    "AssertionViolation (" <> sts <> "): " <> msg <> foldMap renderKeyHashes (avState av)
  assertions =
    [ PostCondition
        "VRF and BLS key hashes must match those recomputed from the stake pools (PoolUpdate)"
        (\_trc -> uncurry (==) . recomputedKeyHashes)
    ]

-- | A pool state, together with the same state with its VRF and BLS key hashes recomputed from
-- its stake pools. The post-conditions of @POOLREAP@ and @POOLUPDATE@ require them to be equal.
recomputedKeyHashes :: PState era -> (PState era, PState era)
recomputedKeyHashes ps = (ps, populateBlsKeyHashes (populateVRFKeyHashes ps))

-- | Show the VRF and BLS key hashes of a pool state next to those recomputed from its stake
-- pools, for the violations of the post-conditions that use 'recomputedKeyHashes'.
renderKeyHashes :: PState era -> String
renderKeyHashes pState =
  "\nVRF key hash counts (psVRFKeyHashes) = "
    <> show (unNonZero <$> psVRFKeyHashes ps)
    <> "\nVRF key hash counts recomputed from the stake pools (populateVRFKeyHashes) = "
    <> show (unNonZero <$> psVRFKeyHashes recomputed)
    <> "\nBLS key hashes (psBlsKeyHashes) = "
    <> show (psBlsKeyHashes ps)
    <> "\nBLS key hashes recomputed from the stake pools (populateBlsKeyHashes) = "
    <> show (psBlsKeyHashes recomputed)
  where
    (ps, recomputed) = recomputedKeyHashes pState

poolUpdateTransition :: forall era. TransitionRule (POOLUPDATE era)
poolUpdateTransition = do
  TRC (_, ps0, e) <- judgmentContext
  let
    -- The keys that pools stop using, as given by `activeKey` and `futureKey` for their
    -- active and future parameters: a pool whose future parameters change its key stops
    -- using the active one once they are adopted. A key that several of these pools share
    -- is listed once for each of them.
    releasedKeys :: Eq k => (StakePoolState -> k) -> (StakePoolParams era -> k) -> [k]
    releasedKeys activeKey futureKey =
      Map.elems
        ( Map.merge
            Map.dropMissing
            Map.dropMissing
            ( Map.zipWithMaybeMatched $ \_ sps sppF ->
                let key = activeKey sps in if key /= futureKey sppF then Just key else Nothing
            )
            (ps0 ^. psStakePoolsL)
            (ps0 ^. psFutureStakePoolParamsL)
        )

    -- activate future stakePools
    ps =
      ps0
        { psStakePools =
            Map.merge
              Map.dropMissing
              Map.preserveMissing
              ( Map.zipWithMatched $ \_ futureParams currentState ->
                  mkStakePoolState
                    -- the new parameters enter the mark snapshot at the next
                    -- epoch boundary
                    (succ e)
                    -- the pool keeps the epoch its voting key was registered in
                    -- unless the re-registration actually rotates it
                    (currentState ^. spsBlsKeyL)
                    (currentState ^. spsDepositL)
                    (currentState ^. spsDelegatorsL)
                    futureParams
              )
              (ps0 ^. psFutureStakePoolParamsL)
              (ps0 ^. psStakePoolsL)
        , psFutureStakePoolParams = Map.empty
        }

    -- Every pool releases a single reference to each VRF key hash it stops
    -- using, and the BLS key hashes that pools stop using are removed, which
    -- keeps the invariants documented in "Cardano.Ledger.Dijkstra.Rules.Pool".
    vrfKeyHashes =
      F.foldl'
        (flip removeVRFKeyHashOccurrence)
        (psVRFKeyHashes ps0)
        (releasedKeys spsVrf sppVrf)
    blsKeyHashes =
      psBlsKeyHashes ps0
        `Set.difference` Set.fromList
          [ blsKeyHash
          | SJust blsKeyHash <-
              releasedKeys (fmap (hashLeiosVerificationKey . bksKey) . spsBlsKey) (fmap hashBlsKey . sppBlsKey)
          ]
  pure $
    ps
      & psVRFKeyHashesL .~ vrfKeyHashes
      & psBlsKeyHashesL .~ blsKeyHashes

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Dijkstra.Rules.PoolUpdate (
  POOLUPDATE,
) where

import Cardano.Crypto.Leios (unsafeProveLeiosVerificationKey)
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
import qualified Data.Map.Merge.Strict as Map
import qualified Data.Map.Strict as Map
import Data.Void (Void)
import Lens.Micro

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
        "VRF and BLS key hashes must match those recomputed from the stake pools (POOLUPDATE)"
        (\_trc -> uncurry (==) . recomputedKeyHashes)
    ]

-- | A pool state, together with the same state with its VRF and BLS key hashes
-- recomputed from its stake pools. The post-condition of @POOLUPDATE@ requires
-- them to be equal.
recomputedKeyHashes :: PState era -> (PState era, PState era)
recomputedKeyHashes ps = (ps, populateBlsKeyHashes $ populateVRFKeyHashes ps)

-- | Show the VRF and BLS key hashes of a pool state next to those recomputed
-- from its stake pools, for the violations of the post-condition that uses
-- 'recomputedKeyHashes'.
renderKeyHashes :: PState era -> String
renderKeyHashes pState =
  let (activePState, recomputedPState) = recomputedKeyHashes pState
   in "\nVRF key hash counts (psVRFKeyHashes) = "
        <> show (unNonZero <$> psVRFKeyHashes activePState)
        <> "\nVRF key hash counts recomputed from the stake pools (populateVRFKeyHashes) = "
        <> show (unNonZero <$> psVRFKeyHashes recomputedPState)
        <> "\nBLS key hashes (psBlsKeyHashes) = "
        <> show (psBlsKeyHashes activePState)
        <> "\nBLS key hashes recomputed from the stake pools (populateBlsKeyHashes) = "
        <> show (psBlsKeyHashes recomputedPState)

poolUpdateTransition :: TransitionRule (POOLUPDATE era)
poolUpdateTransition = do
  TRC (_, pState, currentEpochNo) <- judgmentContext
  pure $
    pState
      & psStakePoolsL
        .~ Map.merge
          Map.dropMissing
          Map.preserveMissing
          ( Map.zipWithMatched $ \_ stakePoolParams stakePoolState ->
              mkStakePoolState
                (succ currentEpochNo)
                (stakePoolState ^. spsBlsKeyStateL)
                (stakePoolState ^. spsDepositL)
                (stakePoolState ^. spsDelegatorsL)
                -- The BLS key was verified previously in `poolTransition` when its `RegPool`
                -- cert was processed
                (unsafeProveLeiosVerificationKey . blsPubKey <$> sppBlsKey stakePoolParams)
                stakePoolParams
          )
          (pState ^. psFutureStakePoolParamsL)
          (pState ^. psStakePoolsL)
      & psFutureStakePoolParamsL .~ Map.empty

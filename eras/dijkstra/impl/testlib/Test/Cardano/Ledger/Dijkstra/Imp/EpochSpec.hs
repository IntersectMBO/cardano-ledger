{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Imp.EpochSpec (spec) where

import Cardano.Crypto.Leios (unproveLeiosVerificationKey)
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway.Governance (
  GovAction (..),
  GovActionState (..),
  RatifyEnv (..),
  Vote (..),
  Voter (..),
  VotingStakePoolDistr (..),
 )
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Dijkstra.PParams (ppLeiosCommitteeSizeL)
import Cardano.Ledger.Dijkstra.Rules (maxKeyAgeEpochs)
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.State
import Data.Foldable (for_)
import qualified Data.Map.Strict as Map
import Lens.Micro (to, (&), (.~))
import Lens.Micro.Mtl (use, (%=))
import Test.Cardano.Ledger.Conway.Imp.EpochSpec (
  expectStakePoolVotes,
  setupReRegisteredPoolNoConfidenceScenario,
  setupRetiredVoterScenario,
 )
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Shelley.Imp.EpochSpec (
  changeStakePoolParams,
  delegateStakeOf,
  expectActiveParams,
  expectRetired,
  getMarkStakePoolSnapShot,
  registerFreshPool,
  registerPoolTx,
  setupReRegisterAndRetireScenario,
  unRegisterAccount,
 )

spec :: forall era. DijkstraEraImp era => SpecWith (ImpInit (LedgerSpec era))
spec = describe "EPOCH" $ do
  describe "Stake pools that re-register" $ do
    it
      "vote by default according to their new reward account from the epoch boundary after the next one"
      $ do
        initialMembers <- setupReRegisteredPoolNoConfidenceScenario
        passNEpochs 2
        getCommitteeMembers `shouldReturn` initialMembers
        passEpoch
        getCommitteeMembers `shouldReturn` mempty

  describe "Stake pools that re-register with a new BLS key" $ do
    it "are in the mark snapshot with it from the epoch boundary after the next one" $ do
      stakePoolParams <- registerFreshPoolWithBlsKey
      _ <- delegateStakeOf (Coin 1_000_000_000) $ sppId stakePoolParams
      newBlsKey <- freshBlsKey
      let newStakePoolParams = stakePoolParams & sppBlsKeyL .~ SJust newBlsKey
      submitTx_ $ registerPoolTx newStakePoolParams
      passEpoch
      expectMarkBlsKey stakePoolParams
      passEpoch
      expectMarkBlsKey newStakePoolParams

    disableInConformanceIt "are seated with it for as long as its age allows" $ do
      modifyPParams $ ppLeiosCommitteeSizeL .~ 1_000
      impGlobalsL %= \globals -> globals {maxKESEvo = 1, slotsPerKESPeriod = 4_320}
      globals <- use impGlobalsL
      currentEpochNo <- getsNES nesELL
      maxKeyAgeEpochs globals currentEpochNo `shouldBe` EpochInterval 3
      stakePoolParams <- registerFreshPoolWithBlsKey
      _ <- delegateStakeOf (Coin 1_000_000_000) $ sppId stakePoolParams
      passEpoch
      newBlsKey <- freshBlsKey
      let newStakePoolParams = stakePoolParams & sppBlsKeyL .~ SJust newBlsKey
      submitTx_ $ registerPoolTx newStakePoolParams
      passEpoch
      isSeatedInMark newBlsKey `shouldReturn` False
      passEpoch
      isSeatedInMark newBlsKey `shouldReturn` True
      passEpoch
      isSeatedInMark newBlsKey `shouldReturn` True
      passEpoch
      isSeatedInMark newBlsKey `shouldReturn` False
      expectMarkBlsKey newStakePoolParams

  describe "Stake pools that re-register and retire in the same epoch" $ do
    it "retire with their active parameters at the next epoch boundary" $ do
      (stakePoolParams, newStakePoolParams, deposit) <- setupReRegisterAndRetireScenario
      passEpoch
      expectRetired $ sppId stakePoolParams
      getAccountBalance (sppAccountAddress stakePoolParams) `shouldReturn` deposit
      getAccountBalance (sppAccountAddress newStakePoolParams) `shouldReturn` mempty

    it
      "send their deposit to the treasury when the reward account of their active parameters is unregistered"
      $ do
        disableTreasuryExpansion
        (stakePoolParams, _, deposit) <- setupReRegisterAndRetireScenario
        unRegisterAccount $ sppAccountAddress stakePoolParams
        initialTreasury <- getsNES treasuryL
        passEpoch
        expectRetired $ sppId stakePoolParams
        expectTreasury $ initialTreasury <> deposit

  describe "Stake pools that retire" $ do
    disableInConformanceIt "lose their votes on all proposals at the epoch boundary they retire at" $ do
      retiringSoon <- registerFreshPool
      retiringLater <- registerFreshPool
      staying <- registerFreshPool
      drep <- KeyHashObj <$> registerDRep
      govActionIds <- replicateM 2 (submitGovAction InfoAction)
      for_ govActionIds $ \govActionId -> do
        submitYesVote_ (StakePoolVoter (sppId retiringSoon)) govActionId
        submitVote_ VoteNo (StakePoolVoter (sppId retiringLater)) govActionId
        submitVote_ Abstain (StakePoolVoter (sppId staying)) govActionId
        submitYesVote_ (DRepVoter drep) govActionId
      retirePool (sppId retiringSoon) (EpochInterval 1)
      retirePool (sppId retiringLater) (EpochInterval 2)
      for_ govActionIds $ \govActionId ->
        expectStakePoolVotes govActionId $
          Map.fromList
            [ (sppId retiringSoon, VoteYes)
            , (sppId retiringLater, VoteNo)
            , (sppId staying, Abstain)
            ]
      passEpoch
      expectRetired (sppId retiringSoon)
      for_ govActionIds $ \govActionId -> do
        expectStakePoolVotes govActionId $
          Map.fromList [(sppId retiringLater, VoteNo), (sppId staying, Abstain)]
        gasDRepVotes <$> getGovActionState govActionId `shouldReturn` Map.singleton drep VoteYes
      passEpoch
      expectRetired (sppId retiringLater)
      for_ govActionIds $ \govActionId -> do
        expectStakePoolVotes govActionId $ Map.singleton (sppId staying) Abstain
        gasDRepVotes <$> getGovActionState govActionId `shouldReturn` Map.singleton drep VoteYes

    it "keep their votes if they re-register before the epoch they were to retire at" $ do
      stakePoolParams <- registerFreshPool
      govActionId <- submitGovAction InfoAction
      submitYesVote_ (StakePoolVoter (sppId stakePoolParams)) govActionId
      retirePool (sppId stakePoolParams) (EpochInterval 2)
      passEpoch
      newStakePoolParams <- changeStakePoolParams stakePoolParams
      submitTx_ $ registerPoolTx newStakePoolParams
      passNEpochs 2
      expectActiveParams newStakePoolParams
      expectStakePoolVotes govActionId $ Map.singleton (sppId stakePoolParams) VoteYes

    disableInConformanceIt "do not get their votes back when they register again" $ do
      (stakePoolParams, delegator, govActionId) <- setupRetiredVoterScenario
      expectStakePoolVotes govActionId mempty
      -- Register the same stake pool again and give it back its stake, so that it is in the
      -- voting stake distribution again: a vote left over from before it retired would count.
      submitTx_ $ registerPoolTx stakePoolParams
      delegateStake delegator (sppId stakePoolParams)
      passEpoch
      votingStake <- vspdIndividualStake . reVotingStakePoolDistr <$> getRatifyEnv
      Map.member (sppId stakePoolParams) votingStake `shouldBe` True
      expectStakePoolVotes govActionId mempty
      calculatePoolAcceptedRatio govActionId `shouldReturn` 0
      submitVote_ VoteNo (StakePoolVoter (sppId stakePoolParams)) govActionId
      expectStakePoolVotes govActionId $ Map.singleton (sppId stakePoolParams) VoteNo

-- | Registers a fresh stake pool that has a fresh BLS key.
registerFreshPoolWithBlsKey ::
  (HasCallStack, DijkstraEraImp era) => ImpTestM era (StakePoolParams era)
registerFreshPoolWithBlsKey = do
  blsKey <- freshBlsKey
  stakePoolParams <- (& sppBlsKeyL .~ SJust blsKey) <$> freshStakePool
  submitTx_ $ registerPoolTx stakePoolParams
  pure stakePoolParams

-- | The mark snapshot has the BLS key of these parameters for the stake pool.
expectMarkBlsKey :: HasCallStack => StakePoolParams era -> ImpTestM era ()
expectMarkBlsKey stakePoolParams = do
  stakePoolSnapShot <- getMarkStakePoolSnapShot $ sppId stakePoolParams
  unproveLeiosVerificationKey . bksKey
    <$> spssBlsKey stakePoolSnapShot
      `shouldBe` blsPubKey
    <$> sppBlsKey stakePoolParams

isSeatedInMark :: BlsKey -> ImpTestM era Bool
isSeatedInMark blsKey =
  isSeated blsKey <$> getsNES (nesEsL . esSnapshotsL . ssStakeMarkL . to msLeiosCommittee)

isSeated :: BlsKey -> LeiosCommittee -> Bool
isSeated blsKey =
  any ((== SJust (blsPubKey blsKey)) . fmap unproveLeiosVerificationKey . seatVKey)
    . leiosCommitteeSeats

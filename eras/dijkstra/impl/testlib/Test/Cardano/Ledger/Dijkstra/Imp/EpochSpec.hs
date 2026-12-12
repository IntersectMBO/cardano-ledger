{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Imp.EpochSpec (spec) where

import Cardano.Crypto.Leios (unproveLeiosVerificationKey)
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Compactible (Compactible (..))
import Cardano.Ledger.Conway.Governance (GovAction (..))
import Cardano.Ledger.Conway.PParams (
  dvtMotionNoConfidenceL,
  pvtMotionNoConfidenceL,
 )
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.PParams (ppLeiosCommitteeSizeL)
import Cardano.Ledger.Dijkstra.Rules (maxKeyAgeEpochs)
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.State
import Cardano.Ledger.Val (zero)
import Data.Foldable (for_)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as SSeq
import qualified Data.Set as Set
import qualified Data.VMap as VM
import Lens.Micro (to, (&), (.~))
import Lens.Micro.Mtl (use, (%=))
import Test.Cardano.Ledger.Core.Rational ((%!))
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common

spec :: forall era. DijkstraEraImp era => SpecWith (ImpInit (LedgerSpec era))
spec = describe "EPOCH" $ do
  describe "Stake pools that re-register" $ do
    it
      "adopt their new parameters at the next epoch boundary and are in the mark snapshot with them from the one after"
      $ do
        pps <- registerFreshPool
        delegator <- delegateBillion (sppId pps)
        owner <- case delegator of
          KeyHashObj kh -> pure kh
          ScriptHashObj _ -> assertFailure "Expected a key hash credential"
        newPps <- (\p -> p {sppOwners = Set.insert owner (sppOwners p)}) <$> changeParams pps
        submitTx_ $ regPoolTx newPps
        deposit <- poolDeposit (sppId pps)
        passEpoch
        expectActiveParams newPps
        poolDeposit (sppId newPps) `shouldReturn` deposit
        expectDelegatedToPool delegator (sppId newPps)
        expectKeysReleased pps
        expectKeysInUse newPps
        expectMarkParams pps
        expectMarkOwners (sppId pps) mempty mempty
        passEpoch
        expectMarkParams newPps
        expectMarkOwners (sppId pps) (Set.singleton owner) (Coin 1_000_000_000)

    it
      "vote by default according to their new reward account from the epoch boundary after the next one"
      $ do
        modifyPParams $ \pp ->
          pp
            & ppDRepVotingThresholdsL . dvtMotionNoConfidenceL .~ 0 %! 1
            & ppPoolVotingThresholdsL . pvtMotionNoConfidenceL .~ 1 %! 2
        (_, _, committeeGovId) <- electBasicCommittee
        pps <- registerFreshPool
        _ <- delegateStakeOf (Coin 100_000_000_000) (sppId pps)
        passEpoch
        accountAddress <- registerAccountAddress
        _ <- delegateToDRep (unAccountId (aaId accountAddress)) zero DRepAlwaysNoConfidence
        submitTx_ $ regPoolTx pps {sppAccountAddress = accountAddress}
        _ <- submitGovAction $ NoConfidence (SJust committeeGovId)
        initialMembers <- getCommitteeMembers
        passNEpochs 2
        getCommitteeMembers `shouldReturn` initialMembers
        passEpoch
        getCommitteeMembers `shouldReturn` mempty

  describe "Stake pools that re-register with a new BLS key" $ do
    it "are seated with it for as long as its age allows" $ do
      modifyPParams $ ppLeiosCommitteeSizeL .~ 1_000
      impGlobalsL %= \globals -> globals {maxKESEvo = 1, slotsPerKESPeriod = 4_320}
      globals <- use impGlobalsL
      curEpochNo <- getsNES nesELL
      maxKeyAgeEpochs globals curEpochNo `shouldBe` EpochInterval 3
      pps <- registerFreshPool
      _ <- delegateBillion (sppId pps)
      passEpoch
      newPps <- changeParams pps
      newKey <- blsKeyOf newPps
      submitTx_ $ regPoolTx newPps
      passEpoch
      isSeatedInMark newKey `shouldReturn` False
      passEpoch
      isSeatedInMark newKey `shouldReturn` True
      passEpoch
      isSeatedInMark newKey `shouldReturn` True
      passEpoch
      isSeatedInMark newKey `shouldReturn` False
      expectActiveParams newPps

  describe "Stake pools that re-register and retire in the same epoch" $ do
    it "retire with their active parameters at the next epoch boundary" $ do
      pps <- registerFreshPool
      delegator <- delegateBillion (sppId pps)
      passEpoch
      newPps <- changeParams pps
      submitTx_ $ regPoolTx newPps
      retirePool (sppId pps) (EpochInterval 1)
      deposit <- poolDeposit (sppId pps)
      passEpoch
      expectRetired (sppId pps)
      expectKeysReleased pps
      expectKeysReleased newPps
      getAccountBalance (sppAccountAddress pps) `shouldReturn` deposit
      getAccountBalance (sppAccountAddress newPps) `shouldReturn` mempty
      expectNotDelegatedToAnyPool delegator

  describe "Stake pools that re-register, retire, or both, at the same epoch boundary" $ do
    it "end up with the right parameters and keys" $ do
      reRegistering <- registerFreshPool
      retiring <- registerFreshPool
      reRegisteringAndRetiring <- registerFreshPool
      untouched <- registerFreshPool
      reRegistered <- changeParams reRegistering
      submitTx_ $ regPoolTx reRegistered
      retirePool (sppId retiring) (EpochInterval 1)
      reRegisteredAndRetired <- changeParams reRegisteringAndRetiring
      submitTx_ $ regPoolTx reRegisteredAndRetired
      retirePool (sppId reRegisteringAndRetiring) (EpochInterval 1)
      passEpoch
      expectActiveParams reRegistered
      expectActiveParams untouched
      expectRetired (sppId retiring)
      expectRetired (sppId reRegisteringAndRetiring)
      for_ [reRegistering, retiring, reRegisteringAndRetiring, reRegisteredAndRetired] expectKeysReleased
      for_ [reRegistered, untouched] expectKeysInUse
      ps <- getPState
      for_ [reRegistering, untouched] $ \pps ->
        Map.member (sppId pps) (psFutureStakePoolParams ps) `shouldBe` False

-- | Registers a fresh stake pool that has a BLS key.
registerFreshPool :: DijkstraEraImp era => ImpTestM era (StakePoolParams era)
registerFreshPool = do
  blsKey <- freshBlsKey
  pps <- (\pps -> pps {sppBlsKey = SJust blsKey}) <$> freshStakePool
  submitTx_ $ regPoolTx pps
  pure pps

-- | Changes all the parameters of a stake pool that the snapshots and the keys depend on.
changeParams :: DijkstraEraImp era => StakePoolParams era -> ImpTestM era (StakePoolParams era)
changeParams pps = do
  vrf <- freshKeyHashVRF
  blsKey <- freshBlsKey
  accountAddress <- registerAccountAddress
  owner <- freshKeyHash
  pure
    pps
      { sppVrf = vrf
      , sppBlsKey = SJust blsKey
      , sppPledge = sppPledge pps <> Coin 1
      , sppCost = sppCost pps <> Coin 1
      , sppMargin = 1 %! 2
      , sppAccountAddress = accountAddress
      , sppOwners = Set.insert owner (sppOwners pps)
      }

-- | Delegates some fresh stake to a stake pool.
delegateBillion :: DijkstraEraImp era => KeyHash StakePool -> ImpTestM era (Credential Staking)
delegateBillion = delegateStakeOf (Coin 1_000_000_000)

-- | Delegates the given amount of fresh stake to a stake pool.
delegateStakeOf ::
  DijkstraEraImp era => Coin -> KeyHash StakePool -> ImpTestM era (Credential Staking)
delegateStakeOf amount poolId = do
  cred <- KeyHashObj <$> freshKeyHash
  _ <- registerStakeCredential cred
  delegateStake cred poolId
  paymentKeyHash <- freshKeyHash @Payment
  sendCoinTo_ (mkAddr paymentKeyHash cred) amount
  pure cred

regPoolTx :: DijkstraEraImp era => StakePoolParams era -> Tx TopTx era
regPoolTx pps =
  mkBasicTx mkBasicTxBody
    & bodyTxL . certsTxBodyL .~ SSeq.singleton (RegPoolTxCert pps)

-- | Schedules a stake pool to retire the given number of epochs from now.
retirePool :: DijkstraEraImp era => KeyHash StakePool -> EpochInterval -> ImpTestM era ()
retirePool poolId retirementInterval = do
  curEpochNo <- getsNES nesELL
  submitTx_ $
    mkBasicTx mkBasicTxBody
      & bodyTxL . certsTxBodyL
        .~ SSeq.singleton (RetirePoolTxCert poolId (addEpochInterval curEpochNo retirementInterval))

blsKeyOf :: StakePoolParams era -> ImpTestM era BlsKey
blsKeyOf = expectJust . strictMaybeToMaybe . sppBlsKey

poolDeposit :: DijkstraEraImp era => KeyHash StakePool -> ImpTestM era Coin
poolDeposit poolId =
  fromCompact . spsDeposit <$> (expectJust . Map.lookup poolId . psStakePools =<< getPState)

expectActiveParams :: DijkstraEraImp era => StakePoolParams era -> ImpTestM era ()
expectActiveParams spp = do
  sps <- expectJust . Map.lookup (sppId spp) . psStakePools =<< getPState
  let activeParams =
        stakePoolStateToStakePoolParams (aaNetworkId (sppAccountAddress spp)) (sppId spp) sps
      originalParams =
        spp & sppBlsKeyL .~ SNothing -- stakePoolStateToStakePoolParams doesn't return the BLS key
  activeParams `shouldBe` originalParams

-- | The mark snapshot has the given parameters for the stake pool, both in its stake pool
-- snapshot and in its stake distribution.
expectMarkParams :: StakePoolParams era -> ImpTestM era ()
expectMarkParams pps = do
  let bksKey' = unproveLeiosVerificationKey . bksKey
  spss <- expectJust =<< lookupMarkStakePoolSnapShot (sppId pps)
  spssVrf spss `shouldBe` sppVrf pps
  bksKey' <$> spssBlsKey spss `shouldBe` blsPubKey <$> sppBlsKey pps
  spssPledge spss `shouldBe` sppPledge pps
  spssCost spss `shouldBe` sppCost pps
  spssMargin spss `shouldBe` sppMargin pps
  spssAccountId spss `shouldBe` aaId (sppAccountAddress pps)
  mark <- getsNES $ nesEsL . esSnapshotsL . ssStakeMarkL
  individualPoolStakeVrf
    <$> Map.lookup (sppId pps) (unPoolDistr (msStakePoolDistr mark))
      `shouldBe` Just (sppVrf pps)

-- | The mark snapshot has the given owners for the stake pool, which only counts those that
-- delegate to it, and the stake that they delegate.
expectMarkOwners :: KeyHash StakePool -> Set.Set (KeyHash Staking) -> Coin -> ImpTestM era ()
expectMarkOwners poolId owners ownersStake = do
  spss <- expectJust =<< lookupMarkStakePoolSnapShot poolId
  spssSelfDelegatedOwners spss `shouldBe` owners
  spssSelfDelegatedOwnersStake spss `shouldBe` ownersStake

-- | The stake pool is neither registered, nor has future parameters, nor is retiring.
expectRetired :: DijkstraEraImp era => KeyHash StakePool -> ImpTestM era ()
expectRetired poolId = do
  ps <- getPState
  Map.member poolId (psStakePools ps) `shouldBe` False
  Map.member poolId (psFutureStakePoolParams ps) `shouldBe` False
  Map.member poolId (psRetiring ps) `shouldBe` False

-- | Exactly one stake pool uses the VRF key hash and the BLS key of these parameters.
expectKeysInUse :: DijkstraEraImp era => StakePoolParams era -> ImpTestM era ()
expectKeysInUse pps = do
  ps <- getPState
  unNonZero <$> Map.lookup (sppVrf pps) (psVRFKeyHashes ps) `shouldBe` Just 1
  for_ (sppBlsKey pps) $ \blsKey ->
    Set.member (hashBlsKey blsKey) (psBlsKeyHashes ps) `shouldBe` True

-- | No stake pool uses the VRF key hash or the BLS key of these parameters any more.
expectKeysReleased :: DijkstraEraImp era => StakePoolParams era -> ImpTestM era ()
expectKeysReleased pps = do
  ps <- getPState
  Map.member (sppVrf pps) (psVRFKeyHashes ps) `shouldBe` False
  for_ (sppBlsKey pps) $ \blsKey ->
    Set.member (hashBlsKey blsKey) (psBlsKeyHashes ps) `shouldBe` False

-- | The stake pool snapshot of a stake pool in the mark snapshot, if it is in there.
lookupMarkStakePoolSnapShot :: KeyHash StakePool -> ImpTestM era (Maybe StakePoolSnapShot)
lookupMarkStakePoolSnapShot poolId = do
  mark <- getsNES $ nesEsL . esSnapshotsL . ssStakeMarkL
  pure $ VM.lookup poolId $ ssStakePoolsSnapShot (msSnapShot mark)

isSeatedInMark :: BlsKey -> ImpTestM era Bool
isSeatedInMark blsKey =
  isSeated blsKey <$> getsNES (nesEsL . esSnapshotsL . ssStakeMarkL . to msLeiosCommittee)

isSeated :: BlsKey -> LeiosCommittee -> Bool
isSeated blsKey =
  any ((== SJust (blsPubKey blsKey)) . fmap unproveLeiosVerificationKey . seatVKey)
    . leiosCommitteeSeats

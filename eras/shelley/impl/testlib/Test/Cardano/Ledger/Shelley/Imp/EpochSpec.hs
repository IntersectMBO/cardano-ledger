{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Shelley.Imp.EpochSpec (
  spec,
  shelleyToConwaySpec,
  registerFreshPool,
  changeStakePoolParams,
  delegateStakeOf,
  registerPoolTx,
  unRegisterAccount,
  setupReRegisterAndRetireScenario,
  expectActiveParams,
  expectRetired,
  getMarkStakePoolSnapShot,
) where

import Cardano.Ledger.Address (accountAddressCredentialL)
import Cardano.Ledger.BaseTypes (
  EpochInterval (..),
  StrictMaybe (..),
  addEpochInterval,
  epochInfoPure,
  unNonZero,
 )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Compactible (fromCompact)
import Cardano.Ledger.Core
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Shelley.API.Forecast (futureForecast, poolDistrForecastL)
import Cardano.Ledger.Shelley.LedgerState (
  esLStateL,
  esSnapshotsL,
  gsSnapShotL,
  lsCertStateL,
  lsUTxOStateL,
  msSnapShotL,
  nesELL,
  nesEsL,
  nesStakePoolDistrG,
  ssSnapShotL,
  ssStakeGoL,
  ssStakeMarkL,
  ssStakeSetL,
  totalObligation,
  utxosDepositedL,
  utxosGovStateL,
 )
import Cardano.Ledger.Slot (epochInfoFirst)
import Cardano.Ledger.State (
  MarkSnapShot (..),
  PState (..),
  PoolDistr (..),
  SnapShot (..),
  StakePoolParams (..),
  StakePoolSnapShot (..),
  StakePoolState (..),
  sppAccountAddressL,
  sppBlsKeyL,
  sppCostL,
  sppMarginL,
  sppOwnersL,
  sppPledgeL,
  sppVrfL,
  stakePoolStateToStakePoolParams,
  treasuryL,
 )
import Cardano.Ledger.Val (Val (..))
import Data.Foldable (fold)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence.Strict as SSeq
import qualified Data.Set as Set
import qualified Data.VMap as VMap
import Lens.Micro ((%~), (&), (.~), (<>~), (^.))
import Lens.Micro.Mtl (use)
import Test.Cardano.Ledger.Core.Rational ((%!))
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Shelley.ImpTest

spec ::
  forall era.
  ShelleyEraImp era =>
  SpecWith (ImpInit (LedgerSpec era))
spec = describe "EPOCH" $ do
  it "Runs basic transaction" $ do
    do
      certState <- getsNES $ nesEsL . esLStateL . lsCertStateL
      govState <- getsNES $ nesEsL . esLStateL . lsUTxOStateL . utxosGovStateL
      totalObligation certState govState `shouldBe` zero
    do
      deposited <- getsNES $ nesEsL . esLStateL . lsUTxOStateL . utxosDepositedL
      deposited `shouldBe` zero
    submitTxAnn_ "simple transaction" $ mkBasicTx mkBasicTxBody
    passEpoch

  it "Crosses epoch boundaries" $ do
    startEpochNo <- getsNES nesELL
    Positive n <- arbitrary
    passNEpochs $ fromIntegral n
    getsNES nesELL `shouldReturn` addEpochInterval startEpochNo (EpochInterval n)

  it "Forecast across the epoch boundary agrees with TICK" $ do
    -- Delegate stake to a fresh pool and cross a boundary, so that the mark snapshot holds that
    -- stake while the set snapshot does not
    pool <- freshKeyHash
    registerPool pool
    _ <- delegateStakeOf (Coin 1_000_000_000) pool
    passEpoch
    markSnapShot <- getsNES $ nesEsL . esSnapshotsL . ssStakeMarkL . msSnapShotL
    setSnapShot <- getsNES $ nesEsL . esSnapshotsL . ssStakeSetL . ssSnapShotL
    markSnapShot `shouldNotBe` setSnapShot

    globals <- use impGlobalsL
    nes <- getsNES id
    -- The first slot of the next epoch, where TICKF crosses the boundary
    let nextEpochFirstSlot = epochInfoFirst (epochInfoPure globals) (succ (nes ^. nesELL))
        forecastPoolDistr = futureForecast globals nextEpochFirstSlot nes ^. poolDistrForecastL
    forecastPoolDistr `shouldNotBe` (nes ^. nesStakePoolDistrG)

    passEpoch
    getsNES nesStakePoolDistrG `shouldReturn` forecastPoolDistr

  it "Genesis staking seeds the mark, set and go snapshots" $ do
    poolStake <- injectFreshGenesisStakePools 3
    snapShots <- getsNES $ nesEsL . esSnapshotsL
    let markSnapShot = snapShots ^. ssStakeMarkL . msSnapShotL
    -- SNAP rotates the snapshots, but at genesis there is nothing to rotate yet, so all of
    -- them are seeded with the same stake distribution
    snapShots ^. ssStakeSetL . ssSnapShotL `shouldBe` markSnapShot
    snapShots ^. ssStakeGoL . gsSnapShotL `shouldBe` markSnapShot
    -- the total active stake agrees with the sum of the delegated stake pools (#5788)
    fromCompact . spssStake
      <$> VMap.toMap (ssStakePoolsSnapShot markSnapShot)
        `shouldBe` poolStake
    unNonZero (ssTotalActiveStake markSnapShot) `shouldBe` fold poolStake
    -- every genesis pool is in the stake distribution that leader election uses right away
    poolDistr <- getsNES nesStakePoolDistrG
    Map.keysSet (unPoolDistr poolDistr) `shouldBe` Map.keysSet poolStake

  describe "Stake pools that re-register" $ do
    it
      "adopt their new parameters at the next epoch boundary and are in the mark snapshot with them from the one after"
      $ do
        stakePoolParams <- registerFreshPool
        owner <- delegateStakeOf (Coin 1_000_000_000) $ sppId stakePoolParams
        newStakePoolParams <-
          (& sppOwnersL %~ Set.insert owner) <$> changeStakePoolParams stakePoolParams
        submitTx_ $ registerPoolTx newStakePoolParams
        deposit <- getPoolDeposit $ sppId stakePoolParams
        passEpoch
        expectActiveParams newStakePoolParams
        getPoolDeposit (sppId stakePoolParams) `shouldReturn` deposit
        expectMarkParams stakePoolParams
        spssSelfDelegatedOwners
          <$> getMarkStakePoolSnapShot (sppId stakePoolParams)
            `shouldReturn` mempty
        passEpoch
        expectMarkParams newStakePoolParams
        stakePoolSnapShot <- getMarkStakePoolSnapShot $ sppId stakePoolParams
        spssSelfDelegatedOwners stakePoolSnapShot `shouldBe` Set.singleton owner
        spssSelfDelegatedOwnersStake stakePoolSnapShot `shouldBe` Coin 1_000_000_000

shelleyToConwaySpec ::
  forall era.
  ShelleyEraImp era =>
  SpecWith (ImpInit (LedgerSpec era))
shelleyToConwaySpec = describe "EPOCH" $ do
  describe "Stake pools that re-register and retire in the same epoch" $ do
    it "retire with their new parameters at the next epoch boundary" $ do
      (stakePoolParams, newStakePoolParams, deposit) <- setupReRegisterAndRetireScenario
      passEpoch
      expectRetired $ sppId stakePoolParams
      getAccountBalance (sppAccountAddress stakePoolParams) `shouldReturn` mempty
      getAccountBalance (sppAccountAddress newStakePoolParams) `shouldReturn` deposit

    it
      "send their deposit to the treasury when the reward account of their new parameters is unregistered"
      $ do
        disableTreasuryExpansion
        (stakePoolParams, newStakePoolParams, deposit) <- setupReRegisterAndRetireScenario
        unRegisterAccount $ sppAccountAddress newStakePoolParams
        initialTreasury <- getsNES treasuryL
        passEpoch
        expectRetired $ sppId stakePoolParams
        expectTreasury $ initialTreasury <> deposit

-- | Registers a fresh stake pool.
registerFreshPool :: (HasCallStack, ShelleyEraImp era) => ImpTestM era (StakePoolParams era)
registerFreshPool = do
  stakePoolParams <- freshStakePool
  submitTx_ $ registerPoolTx stakePoolParams
  pure stakePoolParams

-- | Changes the VRF key hash, the pledge, the cost, the margin and the reward account of a
-- stake pool.
changeStakePoolParams ::
  (HasCallStack, ShelleyEraImp era) => StakePoolParams era -> ImpTestM era (StakePoolParams era)
changeStakePoolParams stakePoolParams = do
  vrf <- freshKeyHashVRF
  accountAddress <- registerAccountAddress
  pure $
    stakePoolParams
      & sppVrfL .~ vrf
      & sppPledgeL <>~ Coin 1
      & sppCostL <>~ Coin 1
      & sppMarginL .~ 1 %! 2
      & sppAccountAddressL .~ accountAddress

-- | Registers a fresh stake pool, re-registers it with changed parameters and schedules it to
-- retire at the next epoch boundary. Returns both sets of parameters and its deposit.
setupReRegisterAndRetireScenario ::
  (HasCallStack, ShelleyEraImp era) =>
  ImpTestM era (StakePoolParams era, StakePoolParams era, Coin)
setupReRegisterAndRetireScenario = do
  stakePoolParams <- registerFreshPool
  newStakePoolParams <- changeStakePoolParams stakePoolParams
  submitTx_ $ registerPoolTx newStakePoolParams
  retirePool (sppId stakePoolParams) (EpochInterval 1)
  deposit <- getPoolDeposit $ sppId stakePoolParams
  pure (stakePoolParams, newStakePoolParams, deposit)

-- | Delegates the given amount of fresh stake to a stake pool, and returns the staking key
-- hash of that stake.
delegateStakeOf ::
  (HasCallStack, ShelleyEraImp era) => Coin -> KeyHash StakePool -> ImpTestM era (KeyHash Staking)
delegateStakeOf amount poolId = do
  stakingKeyHash <- freshKeyHash
  let stakingCredential = KeyHashObj stakingKeyHash
  _ <- registerStakeCredential stakingCredential
  delegateStake stakingCredential poolId
  paymentKeyHash <- freshKeyHash @Payment
  sendCoinTo_ (mkAddr paymentKeyHash stakingCredential) amount
  pure stakingKeyHash

-- | A transaction that registers or re-registers a stake pool with the given parameters.
registerPoolTx :: ShelleyEraImp era => StakePoolParams era -> Tx TopTx era
registerPoolTx stakePoolParams =
  mkBasicTx mkBasicTxBody
    & bodyTxL . certsTxBodyL .~ SSeq.singleton (RegPoolTxCert stakePoolParams)

-- | Unregisters an account.
unRegisterAccount :: (HasCallStack, ShelleyEraImp era) => AccountAddress -> ImpTestM era ()
unRegisterAccount accountAddress = do
  unRegTxCert <- genUnRegTxCert $ accountAddress ^. accountAddressCredentialL
  submitTx_ $ mkBasicTx mkBasicTxBody & bodyTxL . certsTxBodyL .~ SSeq.singleton unRegTxCert

-- | The state of a registered stake pool.
getStakePoolState ::
  (HasCallStack, ShelleyEraImp era) => KeyHash StakePool -> ImpTestM era StakePoolState
getStakePoolState poolId = expectJust . Map.lookup poolId . psStakePools =<< getPState

-- | The deposit of a registered stake pool.
getPoolDeposit :: (HasCallStack, ShelleyEraImp era) => KeyHash StakePool -> ImpTestM era Coin
getPoolDeposit poolId = fromCompact . spsDeposit <$> getStakePoolState poolId

-- | The stake pool is registered with the given parameters as its active parameters.
expectActiveParams :: (HasCallStack, ShelleyEraImp era) => StakePoolParams era -> ImpTestM era ()
expectActiveParams stakePoolParams = do
  stakePoolState <- getStakePoolState $ sppId stakePoolParams
  stakePoolStateToStakePoolParams
    (aaNetworkId $ sppAccountAddress stakePoolParams)
    (sppId stakePoolParams)
    stakePoolState
    `shouldBe` (stakePoolParams & sppBlsKeyL .~ SNothing)

-- | The mark snapshot has the given parameters for the stake pool.
expectMarkParams :: HasCallStack => StakePoolParams era -> ImpTestM era ()
expectMarkParams stakePoolParams = do
  stakePoolSnapShot <- getMarkStakePoolSnapShot $ sppId stakePoolParams
  spssVrf stakePoolSnapShot `shouldBe` sppVrf stakePoolParams
  spssPledge stakePoolSnapShot `shouldBe` sppPledge stakePoolParams
  spssCost stakePoolSnapShot `shouldBe` sppCost stakePoolParams
  spssMargin stakePoolSnapShot `shouldBe` sppMargin stakePoolParams
  spssAccountId stakePoolSnapShot `shouldBe` aaId (sppAccountAddress stakePoolParams)

-- | The stake pool is neither registered, nor has future parameters, nor is retiring.
expectRetired :: (HasCallStack, ShelleyEraImp era) => KeyHash StakePool -> ImpTestM era ()
expectRetired poolId = do
  pState <- getPState
  Map.member poolId (psStakePools pState) `shouldBe` False
  Map.member poolId (psFutureStakePoolParams pState) `shouldBe` False
  Map.member poolId (psRetiring pState) `shouldBe` False

-- | The stake pool snapshot of a stake pool in the mark snapshot.
getMarkStakePoolSnapShot :: HasCallStack => KeyHash StakePool -> ImpTestM era StakePoolSnapShot
getMarkStakePoolSnapShot poolId = do
  markSnapShot <- getsNES $ nesEsL . esSnapshotsL . ssStakeMarkL
  expectJust $ VMap.lookup poolId $ ssStakePoolsSnapShot $ msSnapShot markSnapShot

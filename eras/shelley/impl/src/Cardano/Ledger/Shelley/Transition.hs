{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstrainedClassMethods #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- | Besides capturing all configuration that is necessary to progress to a specific era,
-- this interface also provides fast forward functionality that is used in testing and
-- benchmarking in order to initilize a chain in a particular era without going through
-- the trouble of generating all the history for preceeding eras.
module Cardano.Ledger.Shelley.Transition (
  EraTransition (
    TransitionConfig,
    mkTransitionConfig,
    injectIntoTestState,
    tcPreviousEraConfigL,
    tcTranslationContextL,
    tcShelleyGenesisL,
    tcInitialPParamsG
  ),
  pattern ShelleyTransitionConfig,
  tcInitialFundsL,
  tcInitialStakingL,
  mkShelleyTransitionConfig,
  createInitialState,
  shelleyRegisterInitialFundsThenStaking,
  injectInitialFundsAndStaking,
  shelleyRegisterInitialAccounts,
  injectStakePools,
  injectStakeCredentials,
  registerInitialStakePools,
  registerInitialFunds,
  resolveInjectionSource,
  resetStakeDistribution,
  tcNetworkIDG,
  protectMainnet,
  protectMainnetLens,
) where

import Cardano.Ledger.Address
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Coin
import Cardano.Ledger.Core
import Cardano.Ledger.Credential
import Cardano.Ledger.Genesis
import Cardano.Ledger.Keys
import Cardano.Ledger.Shelley.Era
import Cardano.Ledger.Shelley.Genesis
import Cardano.Ledger.Shelley.Governance
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.Shelley.State
import Cardano.Ledger.Shelley.Translation (
  FromByronTranslationContext (..),
  toFromByronTranslationContext,
 )
import Cardano.Ledger.Val
import Control.Monad (unless, when)
import Control.Monad.Class.MonadST (MonadST)
import Control.Monad.Class.MonadThrow (MonadThrow (throwIO))
import Data.Aeson (FromJSON (..), KeyValue (..), ToJSON (..), object, withObject, (.:))
import qualified Data.Aeson as Aeson (Value (..))
import Data.Aeson.Key (Key, fromString)
import Data.Aeson.Types (Parser)
import Data.Char (toLower)
import Data.Coerce (coerce)
import Data.Default
import Data.Kind
import qualified Data.ListMap as ListMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Typeable
import Data.Void (Void)
import GHC.Generics (Generic)
import GHC.Stack
import Lens.Micro
import NoThunks.Class (NoThunks (..))
import System.FS.API (HasFS)

-- | Register the initial information in the 'NewEpochState'.
--
-- HERE BE DRAGONS! This interface is intended to help in testing and benchmarking.
--
-- In production, the genesis should /not/ contain any initial information about accounts, stake
-- pools or dreps.
--
-- /Warning/ - Should only be used in testing and benchmarking. Will result in an error
-- when NetworkId is set to Mainnet
class
  ( EraTxOut era
  , EraGov era
  , EraStake era
  , EraGenesis era
  , EraCertState era
  , Eq (TransitionConfig era)
  , Show (TransitionConfig era)
  , FromJSON (TransitionConfig era)
  , Default (StashedAVVMAddresses era)
  ) =>
  EraTransition era
  where
  -- | Cumulative configuration that is needed to be able to start in a current era
  data TransitionConfig era :: Type

  mkTransitionConfig ::
    -- | Translation context necessary for advancing from previous era into the current
    -- one. This will usually be the contents of genesis file, if one exists for the
    -- current era
    TranslationContext era ->
    -- | Transition configuration for the previous era.
    TransitionConfig (PreviousEra era) ->
    TransitionConfig era

  -- | Extract data from the given transition configuration and store it in the given state.
  --
  -- /Warning/ - Should only be used in testing and benchmarking. Will result in an error
  -- when 'NetworkId' is set to 'Mainnet'.
  injectIntoTestState ::
    (HasCallStack, MonadST m, MonadThrow m) =>
    HasFS m h ->
    TransitionConfig era ->
    NewEpochState era ->
    m (NewEpochState era)

  -- | In case when a previous era is available, we should always be able to access
  -- `TransitionConfig` for the previous era, from within the current era's
  -- `TransitionConfig`
  tcPreviousEraConfigL ::
    EraTransition (PreviousEra era) =>
    Lens' (TransitionConfig era) (TransitionConfig (PreviousEra era))

  -- | Lens for the `TranslationContext` for the current era from the `TransitionConfig`
  -- Translation context is a different name for the Genesis type for each era, they are
  -- one and the same concept.
  tcTranslationContextL ::
    Lens' (TransitionConfig era) (TranslationContext era)

  -- | Lens for the `ShelleyGenesis` from the `TransitionConfig`. Default implementation
  -- looks in the previous era's config
  tcShelleyGenesisL :: Lens' (TransitionConfig era) ShelleyGenesis
  default tcShelleyGenesisL ::
    EraTransition (PreviousEra era) =>
    Lens' (TransitionConfig era) ShelleyGenesis
  tcShelleyGenesisL = tcPreviousEraConfigL . tcShelleyGenesisL

  -- | Get the initial PParams for the current era from the `TransitionConfig`. Note that
  -- this is only useful for testing and fast forward functionality, because this function
  -- assumes no on-chain changes to PParams through PParamsUpdate functionality.
  --
  -- Default implementation will use the PParams from the Previous era and the current
  -- `TranslationContext` to construct PParams for the current era.
  --
  -- /Warning/ - Should only be used in testing and benchmarking
  tcInitialPParamsG :: SimpleGetter (TransitionConfig era) (PParams era)
  default tcInitialPParamsG ::
    ( EraTransition (PreviousEra era)
    , TranslateEra era PParams
    , TranslationError era PParams ~ Void
    ) =>
    SimpleGetter (TransitionConfig era) (PParams era)
  tcInitialPParamsG =
    to $ \tc ->
      translateEra'
        (tc ^. tcTranslationContextL)
        (tc ^. tcPreviousEraConfigL . tcInitialPParamsG)

  toTransitionConfigKeyValuePairs ::
    KeyValue e a =>
    TransitionConfig era ->
    [a]
  default toTransitionConfigKeyValuePairs ::
    ( EraTransition (PreviousEra era)
    , ToKeyValuePairs (TranslationContext era)
    , ToKeyValuePairs (TransitionConfig (PreviousEra era))
    , Typeable (TranslationContext era)
    , KeyValue e a
    ) =>
    TransitionConfig era ->
    [a]
  toTransitionConfigKeyValuePairs config =
    toKeyValuePairs (config ^. tcPreviousEraConfigL) ++ translationContextPairs
    where
      translationContextPairs =
        case eqT :: Maybe (TranslationContext era :~: NoGenesis era) of
          Nothing ->
            [ eraNameKey @era .= object (toKeyValuePairs (config ^. tcTranslationContextL))
            ]
          Just Refl -> []

  parseTransitionConfigJSON :: Aeson.Value -> Parser (TransitionConfig era)
  default parseTransitionConfigJSON ::
    ( Typeable (TranslationContext era)
    , FromJSON (TranslationContext era)
    , FromJSON (TransitionConfig (PreviousEra era))
    ) =>
    Aeson.Value ->
    Parser (TransitionConfig era)
  parseTransitionConfigJSON = withObject (eraName @era <> "TransitionConfig") $ \o -> do
    prevTransitionConfig :: TransitionConfig (PreviousEra era) <- parseJSON (Aeson.Object o)
    genesis <- mkGenesisWith @era (o .: eraNameKey @era)
    pure $ mkTransitionConfig genesis prevTransitionConfig

eraNameKey :: forall era. Era era => Key
eraNameKey = fromString (map toLower (eraName @era))

instance EraTransition era => ToKeyValuePairs (TransitionConfig era) where
  toKeyValuePairs = toTransitionConfigKeyValuePairs

deriving via
  KeyValuePairs (TransitionConfig era)
  instance
    ToKeyValuePairs (TransitionConfig era) => ToJSON (TransitionConfig era)

instance EraTransition era => FromJSON (TransitionConfig era) where
  parseJSON = parseTransitionConfigJSON

tcNetworkIDG :: EraTransition era => SimpleGetter (TransitionConfig era) Network
tcNetworkIDG = tcShelleyGenesisL . to sgNetworkId

-- | Register initial funds, stake pools, and stake credentials from the Shelley
-- genesis configuration. Credentials injection is a parameter because Shelley
-- and Conway have incompatible account representations ('ShelleyEraAccounts'
-- vs 'ConwayEraAccounts').
injectInitialFundsAndStaking ::
  (EraTransition era, HasCallStack, MonadST m, MonadThrow m) =>
  HasFS m h ->
  ( Network ->
    HasFS m h ->
    InjectionData (KeyHash Staking) (KeyHash StakePool) ->
    NewEpochState era ->
    m (NewEpochState era)
  ) ->
  TransitionConfig era ->
  NewEpochState era ->
  m (NewEpochState era)
injectInitialFundsAndStaking hasFS injectCreds cfg nes = do
  let network = cfg ^. tcNetworkIDG
  when (network == Mainnet) $ throwIO InjectionNotAllowedOnMainnet

  let sg = cfg ^. tcShelleyGenesisL
      staking = sg ^. sgStakingL

  poolsSource <-
    resolveInjectionSource "stakePools" (sgExtraConfig sg) secStakePools (sgsPools staking)
  credsSource <-
    resolveInjectionSource "stakeCredentials" (sgExtraConfig sg) secStakeCredentials (sgsStake staking)

  -- We must first register the initial funds, because the stake
  -- information depends on it.
  registerInitialFunds hasFS cfg nes
    >>= injectStakePools network hasFS (coerce poolsSource)
    >>= injectCreds network hasFS credsSource

-- | Folds over an 'InjectionData' source of stake credentials and registers them
injectStakeCredentials ::
  (ShelleyEraAccounts era, EraCertState era, EraGov era, MonadST m, MonadThrow m) =>
  Network ->
  HasFS m h ->
  InjectionData (KeyHash Staking) (KeyHash StakePool) ->
  NewEpochState era ->
  m (NewEpochState era)
injectStakeCredentials network fs source nes = do
  when (network == Mainnet) $ throwIO InjectionNotAllowedOnMainnet
  let stakePools = nes ^. nesEsL . esLStateL . lsCertStateL . certPStateL . psStakePoolsL
      initialAccounts = nes ^. nesEsL . esLStateL . lsCertStateL . certDStateL . accountsL
      deposit = nes ^. nesEsL . curPParamsEpochStateL . ppKeyDepositCompactL
      certIxRange = fromIntegral (unCertIx maxBound) + 1 :: Int
      indexToPtr i =
        Ptr
          minBound
          (TxIx (fromIntegral (i `div` certIxRange)))
          (CertIx (fromIntegral (i `mod` certIxRange)))
      registerAndDelegate (!accounts, !stakePoolMap, !ptrIdx) (stakeKeyHash, stakePool)
        | stakePool `Map.member` stakePools =
            ( registerShelleyAccount
                (KeyHashObj stakeKeyHash)
                (indexToPtr ptrIdx)
                deposit
                (Just stakePool)
                accounts
            , Map.adjust (spsDelegatorsL %~ Set.insert (KeyHashObj stakeKeyHash)) stakePool stakePoolMap
            , ptrIdx + 1
            )
        | otherwise = error $ delegationInvariantMsg stakeKeyHash stakePool
  (!updatedAccounts, !updatedPools, _) <-
    foldInjectionData fs source registerAndDelegate (initialAccounts, stakePools, 0 :: Int)
  pure $
    nes
      & nesEsL . esLStateL . lsCertStateL . certDStateL . accountsL .~ updatedAccounts
      & nesEsL . esLStateL . lsCertStateL . certPStateL . psStakePoolsL .~ updatedPools

shelleyRegisterInitialFundsThenStaking ::
  (EraTransition era, ShelleyEraAccounts era, HasCallStack, MonadST m, MonadThrow m) =>
  HasFS m h ->
  TransitionConfig era ->
  NewEpochState era ->
  m (NewEpochState era)
shelleyRegisterInitialFundsThenStaking hasFS cfg newEpochState =
  resetStakeDistribution
    <$> injectInitialFundsAndStaking hasFS injectStakeCredentials cfg newEpochState

instance EraTransition ShelleyEra where
  newtype TransitionConfig ShelleyEra = ShelleyTransitionConfig
    { stcShelleyGenesis :: ShelleyGenesis
    }
    deriving (Eq, Show, Generic)

  mkTransitionConfig =
    error "Impossible: There is no EraTransition instance for ByronEra"

  injectIntoTestState = shelleyRegisterInitialFundsThenStaking

  tcPreviousEraConfigL = notSupportedInThisEraL

  tcTranslationContextL =
    tcShelleyGenesisL . lens toFromByronTranslationContext setFBTC
    where
      setFBTC shelleyGenesis FromByronTranslationContext {..} =
        shelleyGenesis
          { sgGenDelegs = fbtcGenDelegs
          , sgProtocolParams = fbtcProtocolParams
          , sgMaxLovelaceSupply = fbtcMaxLovelaceSupply
          }

  tcShelleyGenesisL = lens stcShelleyGenesis (\tc sg -> tc {stcShelleyGenesis = sg})

  tcInitialPParamsG = to (sgProtocolParams . stcShelleyGenesis)

  toTransitionConfigKeyValuePairs stc@(ShelleyTransitionConfig _) =
    ["shelley" .= object (toKeyValuePairs (stcShelleyGenesis stc))]

  parseTransitionConfigJSON = withObject "ShelleyTransitionConfig" $ \o -> do
    sg <- o .: "shelley"
    pure $ ShelleyTransitionConfig {stcShelleyGenesis = sg}

-- | Get the initial funds from the `TransitionConfig`. This value must be non-empty
-- only during testing and benchmarking, it must never contain anything on a real system.
--
-- /Warning/ - Should only be used in testing and benchmarking. Will result in an error
-- when NetworkId is set to Mainnet
tcInitialFundsL ::
  (HasCallStack, EraTransition era) =>
  Lens' (TransitionConfig era) (ListMap.ListMap Addr Coin)
tcInitialFundsL =
  protectMainnetLens "InitialFunds" null $
    tcShelleyGenesisL . sgInitialFundsL

-- | Get the initial staking from the `TransitionConfig`. This value must be non-empty
-- only during testing and benchmarking, it must never contain anything on a real system.
--
-- /Warning/ - Should only be used in testing and benchmarking. Will result in an error
-- when NetworkId is set to Mainnet
tcInitialStakingL ::
  (HasCallStack, EraTransition era) =>
  Lens' (TransitionConfig era) ShelleyGenesisStaking
tcInitialStakingL =
  protectMainnetLens "InitialStaking" (== mempty) $
    tcShelleyGenesisL . sgStakingL

-- | Constructor for the base Shelley `TransitionConfig`
mkShelleyTransitionConfig :: ShelleyGenesis -> TransitionConfig ShelleyEra
mkShelleyTransitionConfig = ShelleyTransitionConfig

protectMainnetLens ::
  (HasCallStack, EraTransition era) =>
  String ->
  (a -> Bool) ->
  Lens' (TransitionConfig era) a ->
  Lens' (TransitionConfig era) a
protectMainnetLens name isMainnetSafe l =
  lens
    (\g -> protectMainnet name g isMainnetSafe $ g ^. l)
    (\g x -> g & l .~ x)

protectMainnet ::
  (HasCallStack, EraTransition era) =>
  String ->
  TransitionConfig era ->
  (a -> Bool) ->
  a ->
  a
protectMainnet name g isMainnetSafe m =
  if g ^. tcNetworkIDG == Mainnet && not (isMainnetSafe m)
    then error $ "Injection of " ++ name ++ " is not possible on Mainnet"
    else m

deriving instance NoThunks (TransitionConfig ShelleyEra)

-- | Helper function for constructing the initial state for any era
--
-- /Warning/ - Should only be used in testing and benchmarking. Will result in an error
-- when
--  * 'NetworkId' is set to 'Mainnet'
--  * protocol version in `curPParams` is not within the bounds of what the era expects
--
-- This function does not register any initial funds or delegates.
createInitialState ::
  forall era.
  (EraTransition era, HasCallStack) =>
  TransitionConfig era ->
  NewEpochState era
createInitialState tc =
  either error id $
    validateProtVerBounds $
      protectMainnet
        "InitialState"
        tc
        (const False)
        nes
  where
    nes :: NewEpochState era
    nes =
      NewEpochState
        { nesEL = initialEpochNo
        , nesBprev = BlocksMade mempty
        , nesBcur = BlocksMade mempty
        , nesEs =
            EpochState
              { esChainAccountState =
                  ChainAccountState
                    { casTreasury = zero
                    , casReserves = reserves
                    }
              , esSnapshots = emptySnapShots
              , esLState =
                  LedgerState
                    { lsUTxOState =
                        smartUTxOState pp initialUtxo zero zero govState zero
                    , lsCertState =
                        def & certDStateL . dsGenDelegsL .~ GenDelegs (sgGenDelegs sg)
                    , lsLastEbAnnouncement = SNothing
                    }
              , esNonMyopic = def
              }
        , nesRu = SNothing
        , stashedAVVMAddresses = def
        , nesLastTickSlotNo = minBound
        }
    govState :: GovState era
    govState =
      emptyGovState
        & curPParamsGovStateL .~ pp
        & prevPParamsGovStateL .~ pp
    pp :: PParams era
    pp = tc ^. tcInitialPParamsG
    sg :: ShelleyGenesis
    sg = tc ^. tcShelleyGenesisL
    initialEpochNo :: EpochNo
    initialEpochNo = EpochNo 0
    initialUtxo :: UTxO era
    initialUtxo = mempty
    reserves :: Coin
    reserves = word64ToCoin (sgMaxLovelaceSupply sg) <-> sumCoinUTxO initialUtxo

-- | Validate protocol version bounds in the initial state.
--
-- This function ensures that protocol versions in current PParams
-- are within acceptable ranges for the era. This prevents incorrect protocol versions
-- during era transitions.
validateProtVerBounds ::
  forall era.
  EraTransition era =>
  NewEpochState era ->
  Either String (NewEpochState era)
validateProtVerBounds nes = do
  let curProtVerLow = eraProtVerLow @era
      curProtVerHigh = eraProtVerHigh @era
      curProtVer = nes ^. nesEsL . curPParamsEpochStateL . ppProtocolVersionL
  unless (pvMajor curProtVer >= curProtVerLow && pvMajor curProtVer <= curProtVerHigh) $
    Left $
      "Current protocol version "
        <> show (pvMajor curProtVer)
        <> " is out of current era bounds: ["
        <> show curProtVerLow
        <> ", "
        <> show curProtVerHigh
        <> "]"
  pure nes

-- TODO: remove this once we move over to the extraConfig fields exclusively

-- | Resolve an injection data source from extraConfig vs legacy field, with conflict detection.
resolveInjectionSource ::
  MonadThrow m =>
  String ->
  StrictMaybe extraConfig ->
  (extraConfig -> InjectionData k v) ->
  ListMap.ListMap k v ->
  m (InjectionData k v)
resolveInjectionSource name mExtraConfig getExtra legacy =
  case mExtraConfig of
    SJust extraConfig
      | NoInjection <- getExtra extraConfig ->
          pure $ EmbeddedInjection legacy
      | null legacy -> pure $ getExtra extraConfig
      | otherwise ->
          throwIO $
            InjectionConflictingSources $
              "Both legacy and 'extraConfig."
                <> name
                <> "' are specified. "
                <> "Please use only one source."
    SNothing -> pure $ EmbeddedInjection legacy

delegationInvariantMsg :: (Show a, Show b) => a -> b -> String
delegationInvariantMsg stakeKeyHash stakePool =
  "Delegation of "
    ++ show stakeKeyHash
    ++ " to an unregistered stake pool "
    ++ show stakePool

-- | Folds over an 'InjectionData' source of stake pools and registers them.
injectStakePools ::
  (EraCertState era, EraGov era, MonadST m, MonadThrow m) =>
  Network ->
  HasFS m h ->
  InjectionData (KeyHash StakePool) (StakePoolParams era) ->
  NewEpochState era ->
  m (NewEpochState era)
injectStakePools network fs source nes = do
  when (network == Mainnet) $ throwIO InjectionNotAllowedOnMainnet
  let
    deposit = nes ^. nesEsL . curPParamsEpochStateL . ppPoolDepositCompactL
    mkInitialPoolState pp =
      case traverse verifyBlsKey $ pp ^. sppBlsKeyL of
        Right mbBls -> Just $ mkStakePoolState (nes ^. nesELL) SNothing deposit mempty mbBls pp
        Left _ -> Nothing
  poolsMap <-
    foldInjectionData
      fs
      source
      -- We silently reject any pool that has an invalid BLS key
      (\ !acc (poolId, params) -> maybe id (Map.insert poolId) (mkInitialPoolState params) acc)
      -- Note: we start from empty map so this drops any pre-existing pools in the state
      Map.empty
  pure $ nes & nesEsL . esLStateL . lsCertStateL . certPStateL . psStakePoolsL .~ poolsMap

-- | Register initial stake pools from a 'ShelleyGenesisStaking'.
registerInitialStakePools ::
  forall era.
  (EraCertState era, EraGov era) =>
  ShelleyGenesisStaking ->
  NewEpochState era ->
  NewEpochState era
registerInitialStakePools ShelleyGenesisStaking {sgsPools} nes =
  nes
    & nesEsL . esLStateL . lsCertStateL . certPStateL . psStakePoolsL
      -- We silently reject any pool that has an invalid BLS key
      .~ Map.mapMaybe mkInitialPoolState (ListMap.toMap sgsPools)
  where
    deposit = nes ^. nesEsL . curPParamsEpochStateL . ppPoolDepositCompactL
    mkInitialPoolState pp =
      case traverse verifyBlsKey $ pp ^. sppBlsKeyL of
        Right mbBls -> Just $ mkStakePoolState (nes ^. nesELL) SNothing deposit mempty mbBls pp
        Left _ -> Nothing
{-# DEPRECATED registerInitialStakePools "Use `injectStakePools` instead" #-}

-- | Register all staking credentials and apply delegations. Make sure StakePools that are being
-- delegated to are already registered, which can be done with `registerInitialStakePools`.
shelleyRegisterInitialAccounts ::
  forall era.
  (HasCallStack, ShelleyEraAccounts era, EraCertState era, EraGov era) =>
  ShelleyGenesisStaking ->
  NewEpochState era ->
  NewEpochState era
shelleyRegisterInitialAccounts ShelleyGenesisStaking {sgsStake} nes =
  nes
    & nesEsL . esLStateL . lsCertStateL . certDStateL . accountsL .~ updatedAccounts
    & nesEsL . esLStateL . lsCertStateL . certPStateL . psStakePoolsL .~ updatedStakePoolStates
  where
    stakePools = nes ^. nesEsL . esLStateL . lsCertStateL . certPStateL . psStakePoolsL
    initialAccounts = nes ^. nesEsL . esLStateL . lsCertStateL . certDStateL . accountsL
    deposit = compactCoinOrError $ nes ^. nesEsL . curPParamsEpochStateL . ppKeyDepositL

    !(!updatedAccounts, !updatedStakePoolStates) =
      foldr registerAndDelegate (initialAccounts, stakePools) (zip (ListMap.toList sgsStake) ptrs)
    registerAndDelegate ((stakeKeyHash, stakePool), ptr) (!accounts, !stakePoolMap)
      | stakePool `Map.member` stakePools =
          ( registerShelleyAccount (KeyHashObj stakeKeyHash) ptr deposit (Just stakePool) accounts
          , Map.adjust (spsDelegatorsL %~ Set.insert (KeyHashObj stakeKeyHash)) stakePool stakePoolMap
          )
      | otherwise = error $ delegationInvariantMsg stakeKeyHash stakePool
    ptrs =
      [ Ptr minBound txIx certIx | txIx <- [minBound .. maxBound], certIx <- [minBound .. maxBound]
      ]
{-# DEPRECATED shelleyRegisterInitialAccounts "Use `injectStakeCredentials` instead" #-}

-- | Having initial funds, stake pools and accounts with delegations, we need to reset the stake
-- distribution, otherwise those initial stake pools will not be able to produce blocks
resetStakeDistribution ::
  (EraCertState era, EraStake era) =>
  NewEpochState era ->
  NewEpochState era
resetStakeDistribution nes =
  nes
    & nesEsL . esSnapshotsL . ssStakeMarkL .~ markSnapShot
    & nesEsL . esSnapshotsL . ssStakeSetL .~ setSnapShot
    & nesEsL . esSnapshotsL . ssStakeGoL .~ mkGoSnapShot setSnapShot
  where
    dState = nes ^. nesEsL . esLStateL . lsCertStateL . certDStateL
    pState = nes ^. nesEsL . esLStateL . lsCertStateL . certPStateL
    -- we set the snapshots to the same seed snapshot to initialise stake distribution since
    -- we don't have a previous epoch when starting out
    initSnapShot :: SnapShot
    initSnapShot =
      snapShotFromInstantStake (addInstantStake (nes ^. utxoL) mempty) dState pState
    markSnapShot :: MarkSnapShot
    markSnapShot = nes ^. nesEsL . esSnapshotsL . ssStakeMarkL & msSnapShotL .~ initSnapShot
    setSnapShot :: SetSnapShot
    setSnapShot = mkSetSnapShot markSnapShot

-- | Register the initial funds in the 'NewEpochState'.
--
-- HERE BE DRAGONS! This function is intended to help in testing.
--
-- In production, the genesis should /not/ contain any initial funds.
--
-- The given funds are /added/ to the existing UTxO.
--
-- PRECONDITION: the given funds must not be part of the existing UTxO.
-- > forall (addr, _) in initialFunds.
-- >    Map.notElem (initialFundsPseudoTxIn addr) existingUTxO
--
-- PROPERTY:
-- >    genesisUTxO genesis
-- > == <genesisUTxO'> (sgInitialFunds genesis)
-- > == <extractUTxO> (registerInitialFunds (sgInitialFunds genesis)
-- >                                        <empty NewEpochState>)
--
-- /Warning/ - Should only be used in testing and benchmarking. Will result in an error
-- when NetworkId is set to Mainnet
registerInitialFunds ::
  forall era m h.
  ( EraTransition era
  , HasCallStack
  , MonadST m
  , MonadThrow m
  ) =>
  HasFS m h ->
  TransitionConfig era ->
  NewEpochState era ->
  m (NewEpochState era)
registerInitialFunds hasFS tc newEpochState = do
  -- Guard against mainnet injection before processing
  when (tc ^. tcNetworkIDG == Mainnet) $
    throwIO InjectionNotAllowedOnMainnet
  let sg = tc ^. tcShelleyGenesisL
      addInitialFund (!acc, !coins) (addr, amount) =
        let txIn = initialFundsPseudoTxIn addr
            txOut = mkBasicTxOut addr (inject amount)
         in (Map.insert txIn txOut acc, coins <> amount)
  source <-
    resolveInjectionSource "initialFunds" (sgExtraConfig sg) secInitialFunds (sgInitialFunds sg)

  -- fold over the stream of initial funds, accumulating state changes
  (newUtxoEntries, totalCoins) <-
    foldInjectionData hasFS source addInitialFund (Map.empty, mempty)

  -- Forced: left lazy, this thunk retains both inputs of `mergeUtxoNoOverlap`.
  pure $! applyFunds newUtxoEntries totalCoins
  where
    epochState = nesEs newEpochState
    accountState = esChainAccountState epochState
    ledgerState = esLState epochState
    utxoState = lsUTxOState ledgerState
    utxo = utxosUtxo utxoState

    applyFunds newUtxoEntries totalCoins =
      newEpochState
        { nesEs =
            epochState
              { esChainAccountState = accountState'
              , esLState = ledgerState'
              }
        }
      where
        initialFundsUtxo = UTxO newUtxoEntries
        utxo' = mergeUtxoNoOverlap utxo initialFundsUtxo

        -- Update the reserves
        accountState' =
          accountState
            { casReserves = casReserves accountState <-> totalCoins
            }

        ledgerState' =
          ledgerState
            { lsUTxOState =
                utxoState
                  { utxosUtxo = utxo'
                  , -- Normally we would incrementally update here. But since we pass
                    -- the full UTxO as "toAdd" rather than a delta, we simply
                    -- reinitialise the full instant stake.
                    utxosInstantStake = addInstantStake utxo' mempty
                  }
            }

    -- Merge two UTxOs, throw an 'error' in case of overlap
    mergeUtxoNoOverlap ::
      HasCallStack =>
      UTxO era ->
      UTxO era ->
      UTxO era
    mergeUtxoNoOverlap (UTxO m1) (UTxO m2) =
      UTxO $
        Map.unionWithKey
          (\k _ _ -> error $ "initial fund part of UTxO: " <> show k)
          m1
          m2

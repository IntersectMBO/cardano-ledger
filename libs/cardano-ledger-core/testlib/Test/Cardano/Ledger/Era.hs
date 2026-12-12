{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstrainedClassMethods #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Test.Cardano.Ledger.Era (
  EraTest (..),
  EraSpec (..),
  ledgerEraTestMain,
  registerTestAccount,
) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Binary (Annotator, DecCBOR, EncCBOR)
import Cardano.Ledger.Coin
import Cardano.Ledger.Core
import Cardano.Ledger.Credential
import Cardano.Ledger.Genesis
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (..))
import Cardano.Ledger.Plutus (CostModels)
import Cardano.Ledger.State
import Data.Aeson (FromJSON, ToJSON)
import Data.Functor.Identity
import Data.Kind (Constraint, Type)
import qualified Data.Map.Strict as Map
import Data.Typeable
import GHC.TypeLits (Symbol, symbolVal)
import Test.Cardano.Ledger.Binary.Golden (cborAnnGoldenSpec)
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Core.Arbitrary ()
import Test.Cardano.Ledger.Core.Binary.RoundTrip (roundTripEraSpec)
import Test.Cardano.Ledger.Era.Rules
import Test.Cardano.Ledger.Hashes
import Test.Cardano.Ledger.TreeDiff ()

class
  ( -- Core
    EraBlockBody era
  , -- State
    EraCertState era
  , EraGov era
  , EraStake era
  , EraUTxO era
  , EraAccounts era
  , EraGenesis era
  , -- Arbitrary Core
    Arbitrary (Tx TopTx era)
  , Arbitrary (MempoolTx era)
  , Arbitrary (TxBody TopTx era)
  , Arbitrary (TxWits era)
  , Arbitrary (TxOut era)
  , Arbitrary (TxAuxData era)
  , Arbitrary (NativeScript era)
  , Arbitrary (Script era)
  , Arbitrary (PParamsHKD Identity era)
  , Arbitrary (PParamsHKD StrictMaybe era)
  , Arbitrary (TxCert era)
  , Arbitrary (Value era)
  , Arbitrary (CompactForm (Value era))
  , -- Arbitrary State
    Arbitrary (CertState era)
  , Arbitrary (GovState era)
  , Arbitrary (InstantStake era)
  , Arbitrary (Accounts era)
  , Arbitrary (AccountState era)
  , -- ToExpr Core
    ToExpr (Tx TopTx era)
  , ToExpr (TxBody TopTx era)
  , ToExpr (TxWits era)
  , ToExpr (TxOut era)
  , ToExpr (TxAuxData era)
  , ToExpr (NativeScript era)
  , ToExpr (Script era)
  , ToExpr (PParamsHKD Identity era)
  , ToExpr (PParamsHKD StrictMaybe era)
  , ToExpr (TxCert era)
  , ToExpr (Value era)
  , ToExpr (CompactForm (Value era))
  , ToExpr (TranslationContext era)
  , -- ToExpr State
    ToExpr (CertState era)
  , ToExpr (GovState era)
  , ToExpr (InstantStake era)
  , ToExpr (Accounts era)
  , ToExpr (AccountState era)
  , -- Un-annotated DecCBOR instances
    DecCBOR (Script era)
  , DecCBOR (NativeScript era)
  , DecCBOR (TxAuxData era)
  , DecCBOR (TxWits era)
  , DecCBOR (TxBody TopTx era)
  , DecCBOR (MempoolTx era)
  , -- Mempool transaction codec
    EncCBOR (MempoolTx era)
  , DecCBOR (Annotator (MempoolTx era))
  , -- TranslationContext
    Eq (TranslationContext era)
  , Show (TranslationContext era)
  , NFData (TranslationContext era)
  , Typeable (TranslationContext era)
  , ToJSON (TranslationContext era)
  , FromJSON (TranslationContext era)
  , Arbitrary (TranslationContext era)
  , UnliftRules era (EraRulesWithFailures era)
  ) =>
  EraTest era
  where
  -- | All Ledger rules with predicate failures
  type EraRulesWithFailures era :: [Symbol]

  zeroCostModels :: CostModels

  -- | This is a helper function that allows for creation of an `AccountState` in era agnostic
  -- fashion. There is no equivalent function outside of testing since arguments required for
  -- creation of `AccountState` varies between eras and we can get away with such function in
  -- testing because we allow for such function to be partial.
  mkTestAccountState ::
    HasCallStack =>
    Maybe Ptr ->
    CompactForm Coin ->
    Maybe (KeyHash StakePool) ->
    Maybe DRep ->
    AccountState era

  accountsFromAccountsMap :: Map.Map (Credential Staking) (AccountState era) -> Accounts era

  -- | Get the full path for the era directory.
  -- An use case for this is for saving golden files in a golden test directory
  -- for each era.
  mkEraFullPath :: FilePath -> IO FilePath

  -- | Example transaction that needs to be provided for each era. Doesn't need
  -- to be valid, but all possible fields must be set to some example value.
  exampleTx :: Tx TopTx era

  -- | Example PParams used for testing. All possible fields must be set.
  examplePParams :: PParams era

  -- | Example PParamsUpdate used for testing. All possible fields must be set.
  examplePParamsUpdate :: PParamsUpdate era

class (EraTest era, EraSpecConstraint era era) => EraSpec era where
  -- | This type family should always be set to `[EraName]EraTest` type class upon instantiation
  type EraSpecConstraint era :: Type -> Constraint

  -- | Spec that is applicable to current and all prior eras. Must not be overridden, except for Shelley era.
  allErasSpec :: (forall anyEra. EraSpecConstraint era anyEra => Proxy anyEra -> Spec)
  default allErasSpec ::
    EraSpec (PreviousEra era) =>
    ( forall anyEra.
      (EraSpecConstraint (PreviousEra era) anyEra, EraSpecConstraint era anyEra) => Proxy anyEra -> Spec
    )
  allErasSpec anyEra = do
    allErasSpec @(PreviousEra era) anyEra
    eraOnwardsSpec @era anyEra

  -- | Every spec that is applicable to current era and all eras that will follow
  eraOnwardsSpec :: EraSpecConstraint era anyEra => Proxy anyEra -> Spec
  eraOnwardsSpec = \_ -> pure ()

  -- | All of Imp spec that is applicable to this era
  eraImpSpec :: Proxy era -> Spec

-- | This is the main entry point for every era's test suite. It contains all tests that must be
-- supplied by each era through `EraSpec` type class and then some through the extra argument
ledgerEraTestMain ::
  forall era.
  EraSpec era =>
  -- | Tests that are specific to this era, if any.
  Spec ->
  IO ()
ledgerEraTestMain extraEraSpec =
  ledgerTestMain $
    describe (eraName @era) $ do
      describe "EraSpec" $ do
        allErasSpec @era (Proxy @era)
        describe "Imp" $ eraImpSpec (Proxy @era)
      describe "Binary" $ do
        describe "RoundTrip" $ do
          describe "Predicate Failures" $
            let
              go :: EraRuleProof era rs' -> Spec
              go EraRuleProofEmpty = pure ()
              go (EraRuleProofHead px@(Proxy :: Proxy r) nextRule) = do
                describe (symbolVal px) $ roundTripEraSpec @era @(EraRuleFailure r era)
                go nextRule
             in
              go $ unliftEraRuleProofs @era @(EraRulesWithFailures era)
        describe "Golden" $
          cborAnnGoldenSpec
            (mkEraFullPath @era)
            "golden/tx.cbor"
            (eraProtVerLow @era)
            (UnsafeMkMempoolTx (exampleTx @era))
      describe "JSON" $ do
        describe "RoundTrip" $ do
          roundTripAesonSpec @(NativeScript era)
          roundTripAesonSpec @(Script era)
          roundTripAesonSpec @(TxAuxData era)
          roundTripAesonSpec @(TxWits era)
          roundTripAesonSpec @(TxOut era)
          roundTripAesonSpec @(TxBody TopTx era)
          roundTripAesonSpec @(Tx TopTx era)
          roundTripAesonSpec @(TranslationContext era)
          roundTripAesonSpec @(StakePoolParams era)
          roundTripAesonSpec @(PParams era)
          roundTripAesonSpec @(PParamsUpdate era)
        describe "Golden" $ do
          aesonGoldenSpec (mkEraFullPath @era) "golden/pparams.json" (examplePParams @era)
          aesonGoldenSpec (mkEraFullPath @era) "golden/pparams-update.json" (examplePParamsUpdate @era)
      describe "HashAnnotated" $ do
        hashAnnotatedSpec @(TxBody TopTx era) @EraIndependentTxBody
        hashAnnotatedSpec @(TxAuxData era) @EraIndependentTxAuxData
      describe "Era-specific spec" extraEraSpec

-- | This is a helper function that uses `mkTestAccountState` to register an account.
registerTestAccount ::
  (HasCallStack, EraTest era) =>
  Credential Staking ->
  Maybe Ptr ->
  CompactForm Coin ->
  Maybe (KeyHash StakePool) ->
  Maybe DRep ->
  Accounts era ->
  Accounts era
registerTestAccount cred mPtr deposit mStakePool mDRep =
  addAccountState cred (mkTestAccountState mPtr deposit mStakePool mDRep)

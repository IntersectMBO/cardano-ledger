{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- | Interface to the Shelley ledger for the purposes of managing a Shelley
-- mempool.
module Cardano.Ledger.Shelley.API.Mempool (
  applyTxWithFullValidation,
  reapplyValidatedTx,
  ApplyTx (..),
  ApplyTxError (..),
  MempoolTx,
  unwrapMempoolTx,
  ValidatedTx,
  getValidatedMempoolTx,
  getValidatedTxProtocolVersion,
  getValidatedTxSlotNo,
  extractValidatedTx,
  ruleApplyTxValidation,
  defaultApplyTxWithValidation,
  defaultReapplyValidatedTx,

  -- * Exports for testing
  MempoolEnv,
  MempoolState,
  unsafeMakeValidatedTx,

  -- * Exports for compatibility
  mkMempoolEnv,
  mkMempoolState,
  overNewEpochState,
) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Binary (
  Annotator,
  DecCBOR (..),
  EncCBOR (..),
  ToCBOR (..),
  decodeRecordNamed,
  encodeListLen,
 )
import Cardano.Ledger.Core
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (UnsafeMkMempoolTx), unwrapMempoolTx)
import Cardano.Ledger.Rules.ValidationMode (lblStatic)
import Cardano.Ledger.Shelley.Era (ShelleyEra)
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.Shelley.Rules.Ledger (
  LedgerEnv (..),
  ShelleyLedgerPredFailure,
  ledgerPpL,
  ledgerSlotNoL,
 )
import Cardano.Ledger.State
import Cardano.Slotting.EpochInfo (EpochInfo)
import Cardano.Slotting.Time (SystemStart)
import Control.DeepSeq (NFData)
import Control.Monad.Trans.Reader (runReader)
import Control.State.Transition.Extended
import Data.Bifunctor (Bifunctor (first))
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Typeable (Typeable)
import GHC.Generics (Generic)
import Lens.Micro ((^.))
import NoThunks.Class (NoThunks)

-- | A transaction that has been validated against some chain state.
data ValidatedTx era = ValidatedTx
  { vtTx :: !(Tx TopTx era)
  -- ^ The transaction produced during validation
  , vtProtocolVersion :: !ProtVer
  -- ^ Protocol version under which the validation took place
  , vtSlotNo :: !SlotNo
  -- ^ Slot number under which the validation took place
  }
  deriving (Generic)

deriving instance Eq (Tx TopTx era) => Eq (ValidatedTx era)

deriving instance Show (Tx TopTx era) => Show (ValidatedTx era)

instance NFData (Tx TopTx era) => NFData (ValidatedTx era)

instance NoThunks (Tx TopTx era) => NoThunks (ValidatedTx era)

instance (Era era, EncCBOR (Tx TopTx era)) => ToCBOR (ValidatedTx era) where
  toCBOR = toEraCBOR @era

instance (Era era, EncCBOR (Tx TopTx era)) => EncCBOR (ValidatedTx era) where
  encCBOR vTx@(ValidatedTx _ _ _) =
    let ValidatedTx {..} = vTx
     in encodeListLen 3
          <> encCBOR vtTx
          <> encCBOR vtProtocolVersion
          <> encCBOR vtSlotNo

instance (Era era, DecCBOR (Annotator (Tx TopTx era))) => DecCBOR (Annotator (ValidatedTx era)) where
  decCBOR =
    decodeRecordNamed "ValidatedTx" (const 3) $ do
      annTx <- decCBOR
      pv <- decCBOR
      slotNo <- decCBOR
      pure $ ValidatedTx <$> annTx <*> pure pv <*> pure slotNo

-- | Recover the mempool representation of a transaction validated by the ledger.
getValidatedMempoolTx :: ValidatedTx era -> MempoolTx era
getValidatedMempoolTx = UnsafeMkMempoolTx . extractValidatedTx

getValidatedTxProtocolVersion :: ValidatedTx era -> ProtVer
getValidatedTxProtocolVersion = vtProtocolVersion

getValidatedTxSlotNo :: ValidatedTx era -> SlotNo
getValidatedTxSlotNo = vtSlotNo

extractValidatedTx :: ValidatedTx era -> Tx TopTx era
extractValidatedTx = vtTx

-- | Build a 'ValidatedTx' without running the LEDGER rule - should only be used for testing.
unsafeMakeValidatedTx ::
  EraPParams era =>
  MempoolEnv era ->
  Tx TopTx era ->
  ValidatedTx era
unsafeMakeValidatedTx env tx =
  ValidatedTx
    { vtTx = tx
    , vtProtocolVersion = env ^. ledgerPpL . ppProtocolVersionL
    , vtSlotNo = env ^. ledgerSlotNoL
    }

class
  ( EraTx era
  , EraUTxO era
  , Eq (ApplyTxError era)
  , Show (ApplyTxError era)
  , Typeable (ApplyTxError era)
  , Semigroup (ApplyTxError era)
  , EncCBOR (ApplyTxError era)
  , DecCBOR (ApplyTxError era)
  ) =>
  ApplyTx era
  where
  data ApplyTxError era

  mkStAnnTx ::
    EpochInfo (Either Text) ->
    SystemStart ->
    PParams era ->
    UTxO era ->
    StAnnTxCache era ->
    Tx TopTx era ->
    StAnnTx TopTx era

  -- | Validate a transaction against a mempool state for given STS options.
  --
  -- /Warning/ - This function is only safe when `ValidateAll` policy is supplied,
  -- otherwise invariant for `ValidatedTx` could be violated.
  -- It will always be safer to use `applyTxWithFullValidation` instead.
  internalApplyTxWithValidation ::
    ValidationPolicy ->
    Globals ->
    MempoolEnv era ->
    MempoolState era ->
    Tx TopTx era ->
    Either (ApplyTxError era) (MempoolState era, ValidatedTx era)

  -- | Reapply a previously validated transaction.
  --
  -- /Warning/ - Should not be used directly. `reapplyValidatedTx` should be used instead.
  internalReapplyValidatedTx ::
    Globals ->
    MempoolEnv era ->
    MempoolState era ->
    ValidatedTx era ->
    Either (ApplyTxError era) (MempoolState era)

ruleApplyTxValidation ::
  forall rule era.
  ( EraBlockBody era
  , STS (EraRule rule era)
  , BaseM (EraRule rule era) ~ ShelleyBase
  , Environment (EraRule rule era) ~ LedgerEnv era
  , State (EraRule rule era) ~ LedgerStateWithLimits era
  , Signal (EraRule rule era) ~ StAnnTx TopTx era
  ) =>
  ValidationPolicy ->
  Globals ->
  MempoolEnv era ->
  MempoolState era ->
  StAnnTx TopTx era ->
  Either (NonEmpty (PredicateFailure (EraRule rule era))) (MempoolState era, ValidatedTx era)
ruleApplyTxValidation validationPolicy globals env state stAnnTx =
  let opts =
        ApplySTSOpts
          { asoAssertions = globalAssertionPolicy
          , asoValidation = validationPolicy
          , asoEvents = EPDiscard
          }
      result =
        flip runReader globals
          . applySTSOptsEither @(EraRule rule era) opts
          $ TRC (env, LedgerStateWithLimits state mempty, stAnnTx)
      validatedTx =
        ValidatedTx
          { vtTx = stAnnTx ^. txStAnnTxG
          , vtProtocolVersion = env ^. ledgerPpL . ppProtocolVersionL
          , vtSlotNo = env ^. ledgerSlotNoL
          }
   in fmap ((,validatedTx) . lswlLedgerState) result

-- | A default implementation for 'internalApplyTxWithValidation', parameterised by the
-- STS rule to run and a wrapper that lifts predicate failures into the era's
-- 'ApplyTxError'.
defaultApplyTxWithValidation ::
  forall rule era.
  ( ApplyTx era
  , EraBlockBody era
  , STS (EraRule rule era)
  , BaseM (EraRule rule era) ~ ShelleyBase
  , Environment (EraRule rule era) ~ LedgerEnv era
  , State (EraRule rule era) ~ LedgerStateWithLimits era
  , Signal (EraRule rule era) ~ StAnnTx TopTx era
  ) =>
  (NonEmpty (PredicateFailure (EraRule rule era)) -> ApplyTxError era) ->
  ValidationPolicy ->
  Globals ->
  MempoolEnv era ->
  MempoolState era ->
  Tx TopTx era ->
  Either (ApplyTxError era) (MempoolState era, ValidatedTx era)
defaultApplyTxWithValidation wrap validationPolicy globals env state tx =
  let stAnnTx =
        mkStAnnTx
          (epochInfo globals)
          (systemStart globals)
          (env ^. ledgerPpL)
          (state ^. utxoG)
          mempty
          tx
   in first wrap $
        ruleApplyTxValidation @rule validationPolicy globals env state stAnnTx

-- | A default implementation for 'internalReapplyValidatedTx', parameterised by the
-- STS rule to run and a wrapper that lifts predicate failures into the era's
-- 'ApplyTxError'.
defaultReapplyValidatedTx ::
  forall rule era.
  ( ApplyTx era
  , EraBlockBody era
  , STS (EraRule rule era)
  , BaseM (EraRule rule era) ~ ShelleyBase
  , Environment (EraRule rule era) ~ LedgerEnv era
  , State (EraRule rule era) ~ LedgerStateWithLimits era
  , Signal (EraRule rule era) ~ StAnnTx TopTx era
  ) =>
  (NonEmpty (PredicateFailure (EraRule rule era)) -> ApplyTxError era) ->
  Globals ->
  MempoolEnv era ->
  MempoolState era ->
  ValidatedTx era ->
  Either (ApplyTxError era) (MempoolState era)
defaultReapplyValidatedTx wrap globals env state vtx =
  fst <$> defaultApplyTxWithValidation @rule wrap validationLevel globals env state (vtTx vtx)
  where
    validationLevel = ValidateSuchThat (notElem lblStatic)

instance ApplyTx ShelleyEra where
  newtype ApplyTxError ShelleyEra = ShelleyApplyTxError (NonEmpty (ShelleyLedgerPredFailure ShelleyEra))
    deriving (Eq, Show)
    deriving newtype (EncCBOR, DecCBOR, Semigroup, Generic)

  mkStAnnTx _ _ _ _ _ = id

  internalApplyTxWithValidation = defaultApplyTxWithValidation @"LEDGER" ShelleyApplyTxError

  internalReapplyValidatedTx = defaultReapplyValidatedTx @"LEDGER" ShelleyApplyTxError

type MempoolEnv era = LedgerEnv era

type MempoolState era = LedgerState era

-- | Construct the environment used to validate transactions from the full
-- ledger state.
--
-- Note that this function also takes a slot. During slot validation, the slot
-- given here is the slot of the block containing the transactions. This slot is
-- used for quite a number of things, but in general these do not determine the
-- validity of the transaction. There are two exceptions:
--
-- - Each transaction has a ttl (time-to-live) value. If the slot is beyond this
--   value, then the transaction is invalid.
-- - If the transaction contains a protocol update proposal, then it may only be
--   included until a certain number of slots before the end of the epoch. A
--   protocol update proposal submitted after this is considered invalid.
mkMempoolEnv ::
  EraGov era =>
  NewEpochState era ->
  SlotNo ->
  MempoolEnv era
mkMempoolEnv
  NewEpochState {nesEs}
  slot =
    LedgerEnv
      { ledgerSlotNo = slot
      , ledgerEpochNo = Nothing
      , ledgerIx = minBound
      , ledgerPp = nesEs ^. curPParamsEpochStateL
      , ledgerAccount = esChainAccountState nesEs
      }

-- | Construct a mempool state from the wider ledger state.
--
--   The given mempool state may then be evolved using 'applyTxs', but should be
--   regenerated when the ledger state gets updated (e.g. through application of
--   a new block).
mkMempoolState :: NewEpochState era -> MempoolState era
mkMempoolState NewEpochState {nesEs} = esLState nesEs

-- | Transform a function over mempool states to one over the full
-- 'NewEpochState'.
overNewEpochState ::
  Functor f =>
  (MempoolState era -> f (MempoolState era)) ->
  NewEpochState era ->
  f (NewEpochState era)
overNewEpochState f st = do
  f (mkMempoolState st)
    <&> \ls ->
      st
        { nesEs =
            (nesEs st)
              { esLState = ls
              }
        }

-- | Validate a transaction against a mempool state and return the new
-- mempool state together with a 'ValidatedTx'
applyTxWithFullValidation ::
  ApplyTx era =>
  Globals ->
  MempoolEnv era ->
  MempoolState era ->
  MempoolTx era ->
  Either (ApplyTxError era) (MempoolState era, ValidatedTx era)
applyTxWithFullValidation globals env state (UnsafeMkMempoolTx tx) =
  internalApplyTxWithValidation ValidateAll globals env state tx

-- | Reapply a previously validated transaction, skipping static checks.
-- If major protocol version has changed from when `ValidatedTx`
-- was constructed, then full validation is triggered again.
reapplyValidatedTx ::
  (ApplyTx era, EraGov era) =>
  Globals ->
  MempoolEnv era ->
  MempoolState era ->
  ValidatedTx era ->
  Either (ApplyTxError era) (MempoolState era)
reapplyValidatedTx globals env ledgerState vtx
  | pvMajor (vtProtocolVersion vtx) == pvMajor curProtVer =
      internalReapplyValidatedTx globals env ledgerState vtx
  | otherwise =
      fst <$> internalApplyTxWithValidation ValidateAll globals env ledgerState (vtTx vtx)
  where
    curProtVer = ledgerState ^. lsUTxOStateL . utxosGovStateL . curPParamsGovStateL . ppProtocolVersionL

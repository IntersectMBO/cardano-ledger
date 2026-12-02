{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- | Re-construction of an announced `EndorserBlock`, for Leios committee members that
-- need to decide whether to vote for it.
--
-- The committee member knows the `EbReferences` from the announcement, but not the
-- transactions themselves: those are fetched one by one.
-- This interface accepts them as they are resolved and reproduces, step by step, the verdict
-- that the EB rule will later reach on the same endorser block.
module Cardano.Ledger.Dijkstra.Block.Endorser.ReBuilder (
  EbReBuilderState,
  EbReBuilderInitError (..),
  EbReBuilderError (..),
  EbReBuilderResult (..),
  EbReBuilderTxError (..),
  EbReBuilderFinalizerError (..),
  EraEndorserBlockReBuilder (..),
  FullEbReBuilderError (..),
  reBuildFullEndorserBlock,
) where

import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra ()
import Cardano.Ledger.Dijkstra.Block.Endorser (
  EbTransactions (..),
  EraEndorserBlock (..),
 )
import Cardano.Ledger.Dijkstra.Era (DijkstraEra)
import Cardano.Ledger.Dijkstra.PParams (DijkstraEraPParams)
import Cardano.Ledger.Dijkstra.Rules (PredicateFailure)
import Cardano.Ledger.Dijkstra.Rules.Eb (
  EbAlreadyApplied (..),
  EbAnnouncementHashMismatch (..),
  EbAnnouncementSizeMismatch (..),
  EbAnnouncementSlotMismatch (..),
  EbReferencesSizeTooBig (..),
  EbWasNotAnnounced (..),
  validateEbAnnouncementHash,
  validateEbAnnouncementSize,
  validateEbAnnouncementSlot,
  validateEbNotApplied,
  validateEbReferencesSize,
 )
import Cardano.Ledger.Dijkstra.Rules.EbLedgers (
  EbExUnitsTooBig,
  EbRefScriptsSizeTooBig,
  EbTxsSizeTooBig,
 )
import Cardano.Ledger.Dijkstra.Rules.Ledger (DijkstraLedgerPredFailure)
import Cardano.Ledger.Rules.ValidationMode
import Cardano.Ledger.Shelley.API (ApplyTx (..), ValidatedTx)
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.State
import Data.Bifunctor (first)
import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.SimpleOMap.Strict as OMap
import qualified Data.Vector.Primitive as VP
import qualified Data.Vector.Storable as VS
import Data.Word (Word32)
import GHC.Generics (Generic)
import Lens.Micro
import Validation (Validation (..), validationToEither)

-- | Running state for the re-construction of an announced `EndorserBlock`.
data EbReBuilderState era = EbReBuilderState
  { ebrbsEbReferences :: !(EbReferences era)
  -- ^ The announced references, as supplied at initialisation.
  , ebrbsTxHashes :: !(VS.Vector (SafeHash EraIndependentTx))
  -- ^ The referenced transaction hashes, in the same order as in `EbReferences`
  , ebrbsTxSizes :: !(VP.Vector Word32)
  -- ^ The declared transaction sizes, in the same order as `ebrbsTxHashes`.
  , ebrbsTxs :: !(Map (SafeHash EraIndependentTx) (Tx TopTx era))
  -- ^ The transactions resolved so far.
  , ebrbsBlockBodyLimits :: !(BlockBodyLimits era)
  -- ^ Totals accumulated across the transactions applied so far.
  , ebrbsNewEpochState :: !(NewEpochState era)
  -- ^ The state the transactions applied so far have produced.
  }
  deriving (Generic)

instance
  ( NFData (EbReferences era)
  , NFData (Tx TopTx era)
  , NFData (BlockBodyLimits era)
  , NFData (NewEpochState era)
  , NFData (StAnnTxCache era)
  ) =>
  NFData (EbReBuilderState era)

data EbReBuilderInitError era
  = EbReBuilderInitNoAnnouncement !(EbWasNotAnnounced era)
  | EbReBuilderInitEbReferencesSizeTooBig !(EbReferencesSizeTooBig era)
  | EbReBuilderInitEbAnnouncementHashMismatch !(EbAnnouncementHashMismatch era)
  | EbReBuilderInitEbAnnouncementSizeMismatch !(EbAnnouncementSizeMismatch era)
  | EbReBuilderInitEbAnnouncementSlotMismatch !(EbAnnouncementSlotMismatch era)
  | EbReBuilderInitEbAlreadyApplied !(EbAlreadyApplied era)
  deriving (Eq, Show, Generic)

instance NFData (EbReBuilderInitError era)

-- | An inconsistency between the endorser block being re-constructed and the references
-- that were announced for it, or a limit that the transactions applied so far exceed.
data EbReBuilderError era
  = -- | The supplied transaction is not the one the references name at this position.
    EbReBuilderTxHashMismatch !TxIx !(Mismatch RelEQ (SafeHash EraIndependentTx))
  | -- | The supplied transaction is not the size the references declare for it.
    EbReBuilderTxSizeMismatch !TxIx !(Mismatch RelEQ Word32)
  | -- | No reference at this position: more transactions were supplied than the
    -- announced references name. The position is an `Int` rather than a `TxIx`,
    -- because it can also be out of `TxIx`'s range.
    EbReBuilderNoSuchReference !Int
  | EbReBuilderTxsSizeTooBig !(EbTxsSizeTooBig era)
  | EbReBuilderExUnitsTooBig !(EbExUnitsTooBig era)
  | EbReBuilderRefScriptsSizeTooBig !(EbRefScriptsSizeTooBig era)
  deriving (Eq, Show, Generic)

instance NFData (EbReBuilderError era)

data EbReBuilderResult era
  = EbReBuilderSuccess !(EbReBuilderState era) !(ValidatedTx era)
  | -- | The endorser block is inconsistent with its announced references.
    EbReBuilderError !(EbReBuilderError era) !(ValidatedTx era)
  | -- | The transaction itself did not validate.
    EbReBuilderTxError !TxIx !(EbReBuilderTxError era)
  deriving (Generic)

instance
  ( EraEndorserBlockReBuilder era
  , NFData (EbReBuilderState era)
  , NFData (ValidatedTx era)
  ) =>
  NFData (EbReBuilderResult era)

-- | Produced when finalisation is initiated, but transactions are still expected.
newtype EbReBuilderFinalizerError era
  = EbReBuilderMissingTxsError (NonEmpty (SafeHash EraIndependentTx))
  deriving (Eq, Show, Generic, NFData)

class
  ( ApplyTx era
  , EraEndorserBlock era
  , Eq (EbReBuilderTxError era)
  , NFData (EbReBuilderTxError era)
  , Show (EbReBuilderTxError era)
  ) =>
  EraEndorserBlockReBuilder era
  where
  data EbReBuilderTxError era

  -- | Derives the initial state from the ledger state and the announced references.
  mkInitEbReBuilderState ::
    NewEpochState era ->
    EbReferences era ->
    Either (EbReBuilderInitError era) (EbReBuilderState era)

  getEbReBuilderStateNewEpochState :: EbReBuilderState era -> NewEpochState era

  -- | Adjusts the `UTxO` that the re-builder validates against.
  modifyEbReBuilderStateUTxO :: EbReBuilderState era -> (UTxO era -> UTxO era) -> EbReBuilderState era

  -- | Resolves the next transaction, checking it against its reference and applying it via the LEDGER rule
  snocTxEbReBuilder ::
    Globals ->
    EbReBuilderState era ->
    Either (ValidatedTx era) (Tx TopTx era) ->
    EbReBuilderResult era

  -- | Assembles the `EndorserBlock` and returns the state its transactions produced.
  finalizeEbReBuilder ::
    EbReBuilderState era ->
    Either (EbReBuilderFinalizerError era) (EndorserBlock era, NewEpochState era)

  mkEbReBuilderTxError :: NonEmpty (PredicateFailure (EraRule "LEDGER" era)) -> EbReBuilderTxError era

instance EraEndorserBlockReBuilder DijkstraEra where
  newtype EbReBuilderTxError DijkstraEra
    = DijkstraEbReBuilderTxError (NonEmpty (DijkstraLedgerPredFailure DijkstraEra))
    deriving (Eq, Show, NFData)

  mkInitEbReBuilderState = mkInitEbReBuilderStateDijkstra

  getEbReBuilderStateNewEpochState = ebrbsNewEpochState

  modifyEbReBuilderStateUTxO ebReBuilderState@EbReBuilderState {ebrbsNewEpochState} f =
    ebReBuilderState {ebrbsNewEpochState = ebrbsNewEpochState & utxoL %~ f}

  snocTxEbReBuilder = error "snocTxEbReBuilder: not implemented yet"

  finalizeEbReBuilder = finalizeEbReBuilderDijkstra
  mkEbReBuilderTxError = DijkstraEbReBuilderTxError

mkInitEbReBuilderStateDijkstra ::
  forall era.
  ( DijkstraEraPParams era
  , EraBlockBody era
  , EraEndorserBlock era
  , EraGov era
  ) =>
  NewEpochState era ->
  EbReferences era ->
  Either (EbReBuilderInitError era) (EbReBuilderState era)
mkInitEbReBuilderStateDijkstra nes ebRefs =
  case nes ^. nesEsL . esLStateL . lsLastEbAnnouncementL of
    SNothing ->
      Left $ EbReBuilderInitNoAnnouncement $ EbWasNotAnnounced $ hashAnnotated ebRefs
    SJust ebA -> do
      let announcement = ebA ^. ebAnnouncementL
      runTestEither EbReBuilderInitEbReferencesSizeTooBig $
        validateEbReferencesSize pp (originalBytesSize32 ebRefs)
      runTestEither EbReBuilderInitEbAnnouncementHashMismatch $
        validateEbAnnouncementHash announcement ebRefs
      runTestEither EbReBuilderInitEbAnnouncementSizeMismatch $
        validateEbAnnouncementSize announcement ebRefs
      runTestEither EbReBuilderInitEbAlreadyApplied $
        validateEbNotApplied ebA
      runTestEither EbReBuilderInitEbAnnouncementSlotMismatch $
        validateEbAnnouncementSlot ebA lastTickSlotNo
      pure
        EbReBuilderState
          { ebrbsEbReferences = ebRefs
          , ebrbsTxHashes = txHashes
          , ebrbsTxSizes = txSizes
          , ebrbsTxs = Map.empty
          , ebrbsBlockBodyLimits = mempty
          , ebrbsNewEpochState = nes
          }
  where
    pp = nes ^. nesEsL . curPParamsEpochStateL
    lastTickSlotNo = nes ^. nesLastTickSlotNoL
    ebRefsCount = OMap.size (ebRefs ^. txRefsEbReferencesG)
    txSizes = VP.fromListN ebRefsCount $ Foldable.toList $ OMap.toStrictSeq (ebRefs ^. txRefsEbReferencesG)
    txHashes =
      VS.fromListN ebRefsCount $ Foldable.toList $ OMap.toStrictSeqOKeys (ebRefs ^. txRefsEbReferencesG)

finalizeEbReBuilderDijkstra ::
  forall era.
  EraEndorserBlock era =>
  EbReBuilderState era ->
  Either (EbReBuilderFinalizerError era) (EndorserBlock era, NewEpochState era)
finalizeEbReBuilderDijkstra EbReBuilderState {ebrbsEbReferences, ebrbsTxs, ebrbsNewEpochState} =
  case resolvedTxs of
    Failure missingTxs -> Left $ EbReBuilderMissingTxsError missingTxs
    Success txs -> Right (endorserBlock txs, newEpochState)
  where
    endorserBlock txs =
      mkBasicEndorserBlock
        & referencesEndorserBlockL .~ ebrbsEbReferences
        & transactionsEndorserBlockL .~ EbTransactions txs
    newEpochState =
      ebrbsNewEpochState & nesEsL . esLStateL . lsLastEbAnnouncementL %~ fmap (ebIsAppliedL .~ True)
    resolvedTxs =
      traverse resolveTx $ OMap.toStrictSeqOKeys (ebrbsEbReferences ^. txRefsEbReferencesG)
    resolveTx ::
      SafeHash EraIndependentTx -> Validation (NonEmpty (SafeHash EraIndependentTx)) (Tx TopTx era)
    resolveTx txHash = case Map.lookup txHash ebrbsTxs of
      Nothing -> Failure $ pure txHash
      Just tx -> Success tx

data FullEbReBuilderError era
  = FullEbInitError !(EbReBuilderInitError era)
  | FullEbReBuilderError !(EbReBuilderError era)
  | FullEbFinalizerError !(EbReBuilderFinalizerError era)
  deriving (Generic)

deriving instance EraEndorserBlockReBuilder era => Eq (FullEbReBuilderError era)

deriving instance EraEndorserBlockReBuilder era => Show (FullEbReBuilderError era)

instance EraEndorserBlockReBuilder era => NFData (FullEbReBuilderError era)

reBuildFullEndorserBlock ::
  Globals ->
  NewEpochState era ->
  EbReferences era ->
  Map (SafeHash EraIndependentTx) (Either (ValidatedTx era) (Tx TopTx era)) ->
  Either (FullEbReBuilderError era) (EndorserBlock era, NewEpochState era)
reBuildFullEndorserBlock = error "reBuildFullEndorserBlock: not implemented yet"

runTestEither :: (failure -> e) -> Test failure -> Either e ()
runTestEither toError = first (toError . NE.head) . validationToEither

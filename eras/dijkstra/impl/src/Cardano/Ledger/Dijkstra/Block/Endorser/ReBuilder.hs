{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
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
import Cardano.Ledger.Conway.BlockBody
import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra ()
import Cardano.Ledger.Dijkstra.Block.Endorser (
  EbTransactions (..),
  EraEndorserBlock (..),
 )
import Cardano.Ledger.Dijkstra.Era (DijkstraEra)
import Cardano.Ledger.Dijkstra.PParams (DijkstraEraPParams)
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
  validateEbExUnits,
  validateEbRefScriptsSize,
  validateEbTxsSize,
 )
import Cardano.Ledger.Dijkstra.Rules.Ledger (DijkstraLedgerPredFailure)
import Cardano.Ledger.Rules.ValidationMode
import Cardano.Ledger.Shelley.API (
  ApplyTx (..),
  LedgerEnv (..),
  ValidatedTx,
  extractValidatedTx,
  getValidatedTxProtocolVersion,
  getValidatedTxStAnnTx,
  unsafeMakeValidatedTxFromStAnnTx,
 )
import Cardano.Ledger.Shelley.LedgerState
import qualified Cardano.Ledger.Shelley.Rules as Shelley
import Cardano.Ledger.State
import Control.Monad (unless)
import Control.Monad.Trans.Reader (runReader)
import Control.State.Transition
import Data.Bifunctor (first)
import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Sequence.Strict (StrictSeq)
import qualified Data.SimpleOMap.Strict as OMap
import qualified Data.Vector.Primitive as P
import qualified Data.Vector.Storable as S
import Data.Word (Word32, Word64)
import GHC.Generics (Generic)
import Lens.Micro
import Validation (Validation (..), validationToEither)

-- | Running state for the re-construction of an announced `EndorserBlock`.
data EbReBuilderState era = EbReBuilderState
  { ebrbsEbReferences :: !(EbReferences era)
  -- ^ The announced references, as supplied at initialisation.
  , ebrbsTxHashes :: !(S.Vector (SafeHash EraIndependentTx))
  -- ^ The referenced transaction hashes, in the same order as in `EbReferences`
  , ebrbsTxSizes :: !(P.Vector Word32)
  -- ^ The declared transaction sizes, in the same order as `ebrbsTxHashes`.
  , ebrbsTxs :: !(Map (SafeHash EraIndependentTx) (Tx TopTx era))
  -- ^ The transactions resolved so far.
  , ebrbsBlockBodyLimits :: !(BlockBodyLimits era)
  -- ^ Totals accumulated across the transactions applied so far.
  , ebrbsNewEpochState :: !(NewEpochState era)
  -- ^ The state the transactions applied so far have produced.
  , ebrbsStAnnTxCache :: !(StAnnTxCache era)
  }
  deriving (Generic)

data EbReBuilderInitError era
  = EbReBuilderInitNoAnnouncement !(EbWasNotAnnounced era)
  | EbReBuilderInitEbReferencesSizeTooBig !(EbReferencesSizeTooBig era)
  | EbReBuilderInitEbAnnouncementHashMismatch !(EbAnnouncementHashMismatch era)
  | EbReBuilderInitEbAnnouncementSizeMismatch !(EbAnnouncementSizeMismatch era)
  | EbReBuilderInitEbAnnouncementSlotMismatch !(EbAnnouncementSlotMismatch era)
  | EbReBuilderInitEbAlreadyApplied !(EbAlreadyApplied era)
  | -- | The declared transaction sizes add up to more than `ppMaxEndorserBlockTxsSizeL`
    EbReBuilderInitEbTxsSizeTooBig !(EbTxsSizeTooBig era)
  deriving (Eq, Show, Generic)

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

data EbReBuilderResult era
  = EbReBuilderSuccess !(EbReBuilderState era) !(ValidatedTx era)
  | -- | The endorser block is inconsistent with its announced references.
    EbReBuilderError !(EbReBuilderError era) !(ValidatedTx era)
  | -- | The transaction itself did not validate.
    EbReBuilderTxError !Int !(EbReBuilderTxError era)
  deriving (Generic)

-- | Produced when finalisation is initiated, but transactions are still expected.
newtype EbReBuilderFinalizerError era
  = EbReBuilderMissingTxsError (NonEmpty (SafeHash EraIndependentTx))
  deriving (Eq, Show, Generic)

class
  ( ApplyTx era
  , EraEndorserBlock era
  , Eq (EbReBuilderTxError era)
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
    deriving (Eq, Show)

  mkInitEbReBuilderState = mkInitEbReBuilderStateDijkstra

  getEbReBuilderStateNewEpochState EbReBuilderState {ebrbsNewEpochState} = ebrbsNewEpochState

  modifyEbReBuilderStateUTxO ebReBuilderState@EbReBuilderState {ebrbsNewEpochState} f =
    ebReBuilderState {ebrbsNewEpochState = ebrbsNewEpochState & utxoL %~ f}

  snocTxEbReBuilder = snocTxEbReBuilderDijkstra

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
        validateEbReferencesSize pp ebRefs
      runTestEither EbReBuilderInitEbAnnouncementHashMismatch $
        validateEbAnnouncementHash announcement ebRefs
      runTestEither EbReBuilderInitEbAnnouncementSizeMismatch $
        validateEbAnnouncementSize announcement ebRefs
      runTestEither EbReBuilderInitEbAlreadyApplied $
        validateEbNotApplied ebA
      runTestEither EbReBuilderInitEbAnnouncementSlotMismatch $
        validateEbAnnouncementSlot ebA lastTickSlotNo
      runTestEither EbReBuilderInitEbTxsSizeTooBig $ validateEbTxsSize pp totalTxsSize
      pure
        EbReBuilderState
          { ebrbsEbReferences = ebRefs
          , ebrbsTxHashes = txHashes
          , ebrbsTxSizes = txSizes
          , ebrbsTxs = Map.empty
          , ebrbsBlockBodyLimits = mempty
          , ebrbsNewEpochState = nes
          , ebrbsStAnnTxCache = mempty
          }
  where
    pp = nes ^. nesEsL . curPParamsEpochStateL
    lastTickSlotNo = nes ^. nesLastTickSlotNoL
    ebRefsCount = OMap.size (ebRefs ^. txRefsEbReferencesG)
    txSizes = P.fromListN ebRefsCount $ Foldable.toList $ OMap.toStrictSeq (ebRefs ^. txRefsEbReferencesG)
    txHashes = S.fromListN ebRefsCount $ Foldable.toList $ OMap.toStrictSeqOKeys (ebRefs ^. txRefsEbReferencesG)
    -- We saturate the sum to Word32, because declared sizes come from the announced references
    -- so their sum can exceed `Word32`.
    totalTxsSize =
      fromIntegral @Word64 @Word32 $
        min
          (fromIntegral (maxBound @Word32))
          (P.foldl' (\acc sz -> acc + fromIntegral @Word32 @Word64 sz) 0 txSizes)

finalizeEbReBuilderDijkstra ::
  forall era.
  EraEndorserBlock era =>
  EbReBuilderState era ->
  Either (EbReBuilderFinalizerError era) (EndorserBlock era, NewEpochState era)
finalizeEbReBuilderDijkstra EbReBuilderState {ebrbsEbReferences, ebrbsTxs, ebrbsNewEpochState} = do
  let resolvedEbRefs = resolveEbReferences ebrbsEbReferences ebrbsTxs
  case resolvedEbRefs of
    Failure missingTxs -> Left $ EbReBuilderMissingTxsError missingTxs
    Success txs -> Right (endorserBlock txs, newEpochState)
  where
    endorserBlock txs =
      mkBasicEndorserBlock
        & referencesEndorserBlockL .~ ebrbsEbReferences
        & transactionsEndorserBlockL .~ EbTransactions txs
    newEpochState =
      ebrbsNewEpochState & nesEsL . esLStateL . lsLastEbAnnouncementL %~ fmap (ebIsAppliedL .~ True)

snocTxEbReBuilderDijkstra ::
  forall era.
  ( EraGov era
  , EraEndorserBlockReBuilder era
  , DijkstraEraPParams era
  , HashAnnotated (Tx TopTx era) EraIndependentTx
  , STS (EraRule "LEDGER" era)
  , Environment (EraRule "LEDGER" era) ~ Shelley.LedgerEnv era
  , State (EraRule "LEDGER" era) ~ LedgerStateWithLimits era
  , Signal (EraRule "LEDGER" era) ~ StAnnTx TopTx era
  , BaseM (EraRule "LEDGER" era) ~ ShelleyBase
  , BlockBodyLimits era ~ ConwayBlockBodyLimits era
  ) =>
  Globals ->
  EbReBuilderState era ->
  Either (ValidatedTx era) (Tx TopTx era) ->
  EbReBuilderResult era
snocTxEbReBuilderDijkstra globals ebrbState@EbReBuilderState {..} validatedOrTx =
  either id (uncurry EbReBuilderSuccess) $ do
    (LedgerStateWithLimits newLedgerState newLimits, validatedTx) <-
      case validatedOrTx of
        Left vTx
          | pvMajor (getValidatedTxProtocolVersion vTx) == pvMajor (pp ^. ppProtocolVersionL) -> do
              (txIx, claimedTxHash, claimedTxSize) <- lookupEbReference vTx
              validateClaimedSizeAndHash txIx vTx claimedTxHash claimedTxSize
              runLedgerRule (getValidatedTxStAnnTx vTx) (ValidateSuchThat (notElem lblStatic))
        _ -> do
          let stAnnTx =
                mkStAnnTx
                  (epochInfo globals)
                  (systemStart globals)
                  pp
                  (ledgerState ^. utxoG)
                  ebrbsStAnnTxCache
                  tx
          res@(_, vTx) <- runLedgerRule stAnnTx ValidateAll
          (txIx, claimedTxHash, claimedTxSize) <- lookupEbReference vTx
          validateClaimedSizeAndHash txIx vTx claimedTxHash claimedTxSize
          pure res
    validateBlockLimits newLimits validatedTx
    let newEbReBuilderState =
          ebrbState
            { ebrbsTxs = Map.insert txHash tx ebrbsTxs
            , ebrbsBlockBodyLimits = newLimits
            , ebrbsNewEpochState = ebrbsNewEpochState & nesEsL . esLStateL .~ newLedgerState
            , ebrbsStAnnTxCache =
                ebrbsStAnnTxCache
                  <> getValidatedTxStAnnTx validatedTx ^. cacheStAnnTxG
            }
    pure (newEbReBuilderState, validatedTx)
  where
    tx = either extractValidatedTx id validatedOrTx
    txHash = hashAnnotated tx
    expectedTxIx = Map.size ebrbsTxs
    lookupEbReference ::
      ValidatedTx era ->
      Either (EbReBuilderResult era) (TxIx, SafeHash EraIndependentTx, Word32)
    lookupEbReference vTx =
      let mbHashAndSize = do
            txIx <- txIxFromIntegral expectedTxIx
            hash <- ebrbsTxHashes S.!? expectedTxIx
            size <- ebrbsTxSizes P.!? expectedTxIx
            pure (txIx, hash, size)
       in case mbHashAndSize of
            Nothing -> Left (EbReBuilderError (EbReBuilderNoSuchReference expectedTxIx) vTx)
            Just res -> Right res
    runLedgerRule ::
      StAnnTx TopTx era ->
      ValidationPolicy ->
      Either (EbReBuilderResult era) (LedgerStateWithLimits era, ValidatedTx era)
    runLedgerRule stAnnTx validationPolicy = do
      let stsOpts =
            ApplySTSOpts
              { asoAssertions = globalAssertionPolicy
              , asoValidation = validationPolicy
              , asoEvents = EPDiscard
              }
          runLedger =
            flip runReader globals $
              applySTSOptsEither @(EraRule "LEDGER" era)
                stsOpts
                (TRC (ledgerEnv, LedgerStateWithLimits ledgerState ebrbsBlockBodyLimits, stAnnTx))
      case runLedger of
        Left predFailures ->
          Left (EbReBuilderTxError expectedTxIx (mkEbReBuilderTxError predFailures))
        Right lswl -> Right (lswl, unsafeMakeValidatedTxFromStAnnTx ledgerEnv stAnnTx)
    validateBlockLimits ::
      ConwayBlockBodyLimits era -> ValidatedTx era -> Either (EbReBuilderResult era) ()
    validateBlockLimits ConwayBlockBodyLimits {cbblTxsSize, cbblExUnits, cbblRefScriptsSize} validatedTx = do
      runTestEither (\e -> EbReBuilderError (EbReBuilderTxsSizeTooBig e) validatedTx) $
        validateEbTxsSize pp cbblTxsSize
      runTestEither (\e -> EbReBuilderError (EbReBuilderExUnitsTooBig e) validatedTx) $
        validateEbExUnits pp cbblExUnits
      runTestEither (\e -> EbReBuilderError (EbReBuilderRefScriptsSizeTooBig e) validatedTx) $
        validateEbRefScriptsSize pp cbblRefScriptsSize
    validateClaimedSizeAndHash ::
      TxIx -> ValidatedTx era -> SafeHash EraIndependentTx -> Word32 -> Either (EbReBuilderResult era) ()
    validateClaimedSizeAndHash txIx validatedTx claimedTxHash claimedTxSize = do
      unless (txHash == claimedTxHash) $
        Left $
          EbReBuilderError
            ( EbReBuilderTxHashMismatch
                txIx
                Mismatch {mismatchSupplied = txHash, mismatchExpected = claimedTxHash}
            )
            validatedTx
      let txSize = originalBytesSize32 tx
      unless (txSize == claimedTxSize) $
        Left $
          EbReBuilderError
            ( EbReBuilderTxSizeMismatch
                txIx
                Mismatch {mismatchSupplied = txSize, mismatchExpected = claimedTxSize}
            )
            validatedTx
    pp = ebrbsNewEpochState ^. nesEsL . curPParamsEpochStateL
    ledgerEnv =
      Shelley.LedgerEnv
        { ledgerSlotNo = ebrbsNewEpochState ^. nesLastTickSlotNoL
        , ledgerEpochNo = Nothing
        , ledgerIx = minBound -- this is not actually used in LEDGER rule starting with conway
        , ledgerPp = pp
        , ledgerAccount = ebrbsNewEpochState ^. chainAccountStateG
        }
    ledgerState = ebrbsNewEpochState ^. nesEsL . esLStateL

data FullEbReBuilderError era
  = FullEbInitError !(EbReBuilderInitError era)
  | FullEbReBuilderError !(EbReBuilderError era)
  | FullEbTxError !Int !(EbReBuilderTxError era)
  | FullEbFinalizerError !(EbReBuilderFinalizerError era)
  deriving (Generic)

deriving instance EraEndorserBlockReBuilder era => Eq (FullEbReBuilderError era)

deriving instance EraEndorserBlockReBuilder era => Show (FullEbReBuilderError era)

reBuildFullEndorserBlock ::
  EraEndorserBlockReBuilder era =>
  Globals ->
  NewEpochState era ->
  EbReferences era ->
  Map (SafeHash EraIndependentTx) (Either (ValidatedTx era) (Tx TopTx era)) ->
  Either (FullEbReBuilderError era) (EndorserBlock era, NewEpochState era)
reBuildFullEndorserBlock globals nes ebRefs txsByHash = do
  initState <- first FullEbInitError $ mkInitEbReBuilderState nes ebRefs
  let resolvedEbRefs = resolveEbReferences ebRefs txsByHash
  txs <-
    first (FullEbFinalizerError . EbReBuilderMissingTxsError) $
      validationToEither resolvedEbRefs
  finalState <- Foldable.foldlM snocTx initState txs
  first FullEbFinalizerError $ finalizeEbReBuilder finalState
  where
    snocTx ebReBuilderState tx =
      case snocTxEbReBuilder globals ebReBuilderState tx of
        EbReBuilderSuccess newEbReBuilderState _ -> Right newEbReBuilderState
        EbReBuilderError err _ -> Left $ FullEbReBuilderError err
        EbReBuilderTxError txIx err -> Left $ FullEbTxError txIx err

resolveEbReferences ::
  EraEndorserBlock era =>
  EbReferences era ->
  Map (SafeHash EraIndependentTx) a ->
  Validation (NonEmpty (SafeHash EraIndependentTx)) (StrictSeq a)
resolveEbReferences ebRefs txsByHash =
  traverse resolveTx $ OMap.toStrictSeqOKeys (ebRefs ^. txRefsEbReferencesG)
  where
    resolveTx txHash = case Map.lookup txHash txsByHash of
      Nothing -> Failure $ pure txHash
      Just tx -> Success tx

runTestEither :: (failure -> e) -> Test failure -> Either e ()
runTestEither toError = first (toError . NE.head) . validationToEither

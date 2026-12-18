{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- | Building the `EndorserBlock` that a ranking block announces, one validated transaction at a
-- time.
module Cardano.Ledger.Dijkstra.Block.Endorser.Builder (
  EraEndorserBlockBuilder (..),
  EbBuilderState,
  EbBuilderResult (..),
  mkInitEbBuilderStateDijkstra,
  snocValidatedTxEbBuilderDijkstra,
  finalizeEbBuilderDijkstra,
) where

import Cardano.Ledger.BaseTypes (Globals (..), Inject (..), ProtVer (..), ShelleyBase)
import Cardano.Ledger.Binary (EncCBOR (..), encodeMapLen, serializeShortlived)
import Cardano.Ledger.Conway.BlockBody (ConwayBlockBodyLimits (..))
import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra.Block.Endorser (
  EbTransactions (..),
  EraEndorserBlock (..),
  pattern EbReferences,
 )
import Cardano.Ledger.Dijkstra.BlockBody (maxTxsPerBlock)
import Cardano.Ledger.Dijkstra.PParams (DijkstraEraPParams)
import Cardano.Ledger.Dijkstra.Rules.Eb (EbPredFailure (..), validateEbReferencesSize)
import Cardano.Ledger.Dijkstra.Rules.EbLedgers (
  EbLedgersPredFailure (..),
  validateEbExUnits,
  validateEbRefScriptsSize,
  validateEbTxsSize,
 )
import Cardano.Ledger.Rules.ValidationMode (lblStatic)
import Cardano.Ledger.Shelley.API.Mempool (
  ApplyTx (..),
  ValidatedTx,
  extractValidatedTx,
  getValidatedTxProtocolVersion,
  getValidatedTxStAnnTx,
  mkMempoolEnv,
 )
import Cardano.Ledger.Shelley.LedgerState (
  LedgerStateWithLimits (..),
  NewEpochState,
  curPParamsEpochStateL,
  esLStateL,
  nesEsL,
  nesLastTickSlotNoL,
 )
import Cardano.Ledger.Shelley.Rules (LedgerEnv)
import Cardano.Ledger.State (EraGov, utxoG)
import Control.DeepSeq (NFData)
import Control.Monad (guard)
import Control.Monad.Trans.Reader (runReader)
import Control.State.Transition.Extended (
  ApplySTSOpts (..),
  STS (..),
  SingEP (..),
  TRC (..),
  ValidationPolicy (..),
  applySTSOptsEither,
  globalAssertionPolicy,
 )
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (sequenceA_)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Sequence.Strict (StrictSeq, (|>))
import qualified Data.SimpleOMap.Strict as SimpleOMap
import Data.Word (Word32)
import GHC.Generics (Generic)
import Lens.Micro ((&), (.~), (^.))
import Validation (Validation (..))

-- | The transactions added to an `EndorserBlock` so far, together with what is
-- needed to check the next one.
data EbBuilderState era = EbBuilderState
  { ebbsTxs :: !(StrictSeq (Tx TopTx era))
  , ebbsReferencesEntriesSize :: !Word32
  -- ^ Size of the encoded references of the transactions, without the map header
  , ebbsBlockBodyLimits :: !(BlockBodyLimits era)
  -- ^ Totals accumulated by @LEDGER@ over the transactions
  , ebbsNewEpochState :: !(NewEpochState era)
  -- ^ State after applying the transactions
  }
  deriving (Generic)

instance
  ( NFData (Tx TopTx era)
  , NFData (BlockBodyLimits era)
  , NFData (NewEpochState era)
  ) =>
  NFData (EbBuilderState era)

data EbBuilderResult era
  = -- | The transaction was added to the `EndorserBlock`
    EbBuilderSuccess !(EbBuilderState era)
  | -- | Adding the transaction would exceed a limit of the `EndorserBlock`, which is reported as
    -- the failures that applying it would produce
    EbBuilderLimitExceeded !(NonEmpty (PredicateFailure (EraRule "EB" era)))
  | -- | The transaction is no longer valid on top of the transactions added before it
    EbBuilderTxError !(ApplyTxError era)
  | -- | The `EndorserBlock` already has `maxTxsPerBlock` transactions
    EbBuilderTxCountLimitReached
  deriving (Generic)

-- | Interface for building `EndorserBlock`s for the purpose of announcing them
class (ApplyTx era, EraEndorserBlock era) => EraEndorserBlockBuilder era where
  -- | Start building an `EndorserBlock` on top of the state that it will be applied to.
  mkInitEbBuilderState ::
    -- | This is the state that was produced after applying an RB that will
    -- be announcing the new EB to be built with this initial state.
    NewEpochState era ->
    EbBuilderState era

  -- | Add a transaction validated by the mempool to the `EndorserBlock`. On failure the
  -- previous state can still be finalized.
  snocValidatedTxEbBuilder ::
    Globals -> EbBuilderState era -> ValidatedTx era -> EbBuilderResult era

  -- | The `EndorserBlock` with the transactions added so far, or `Nothing` when none were.
  --
  -- Final `NewEpochState` is discarded, because that EB cannot be properly applied to the
  -- ledger state, since it has not even been announced yet.
  finalizeEbBuilder :: EbBuilderState era -> Maybe (EndorserBlock era)

mkInitEbBuilderStateDijkstra :: EraBlockBody era => NewEpochState era -> EbBuilderState era
mkInitEbBuilderStateDijkstra nes =
  EbBuilderState
    { ebbsTxs = mempty
    , ebbsReferencesEntriesSize = 0
    , ebbsBlockBodyLimits = mempty
    , ebbsNewEpochState = nes
    }

-- | Apply the transaction with the @MEMPOOL@ rule, reusing its state-derived annotations and
-- skipping its static checks unless the major protocol version changed since it was validated,
-- as `Cardano.Ledger.Shelley.API.Mempool.reapplyValidatedTx` does. Then check the limits of the
-- `EndorserBlock` in the order in which the @EB@ rule checks them.
snocValidatedTxEbBuilderDijkstra ::
  forall era.
  ( ApplyTx era
  , EraGov era
  , DijkstraEraPParams era
  , HashAnnotated (Tx TopTx era) EraIndependentTx
  , BlockBodyLimits era ~ ConwayBlockBodyLimits era
  , STS (EraRule "MEMPOOL" era)
  , BaseM (EraRule "MEMPOOL" era) ~ ShelleyBase
  , Environment (EraRule "MEMPOOL" era) ~ LedgerEnv era
  , State (EraRule "MEMPOOL" era) ~ LedgerStateWithLimits era
  , Signal (EraRule "MEMPOOL" era) ~ StAnnTx TopTx era
  , Inject (NonEmpty (PredicateFailure (EraRule "MEMPOOL" era))) (ApplyTxError era)
  , PredicateFailure (EraRule "EB" era) ~ EbPredFailure era
  , PredicateFailure (EraRule "EBLEDGERS" era) ~ EbLedgersPredFailure era
  ) =>
  Globals -> EbBuilderState era -> ValidatedTx era -> EbBuilderResult era
snocValidatedTxEbBuilderDijkstra globals EbBuilderState {..} validatedTx
  | length ebbsTxs >= maxTxsPerBlock = EbBuilderTxCountLimitReached
  | otherwise = case runReader (applySTSOptsEither @(EraRule "MEMPOOL" era) opts trc) globals of
      Left failures -> EbBuilderTxError $ inject failures
      Right (LedgerStateWithLimits newLedgerState newBlockBodyLimits) ->
        let referencesEntriesSize = ebbsReferencesEntriesSize + encodedSize referenceEntry
            referencesSize =
              encodedSize (encodeMapLen . fromIntegral $ length ebbsTxs + 1)
                + referencesEntriesSize
            ConwayBlockBodyLimits {cbblTxsSize, cbblExUnits, cbblRefScriptsSize} = newBlockBodyLimits
            result =
              sequenceA_
                [ first (fmap EbReferencesSizeTooBigInEB) $
                    validateEbReferencesSize pp referencesSize
                , first (fmap (EbLedgersFailure . EbLedgersEbTxsSizeTooBig)) $
                    validateEbTxsSize pp cbblTxsSize
                , first (fmap (EbLedgersFailure . EbLedgersEbExUnitsTooBig)) $
                    validateEbExUnits pp cbblExUnits
                , first (fmap (EbLedgersFailure . EbLedgersEbRefScriptsSizeTooBig)) $
                    validateEbRefScriptsSize pp cbblRefScriptsSize
                ]
         in case result of
              Failure failures -> EbBuilderLimitExceeded failures
              Success () ->
                EbBuilderSuccess
                  EbBuilderState
                    { ebbsTxs = ebbsTxs |> tx
                    , ebbsReferencesEntriesSize = referencesEntriesSize
                    , ebbsBlockBodyLimits = newBlockBodyLimits
                    , ebbsNewEpochState = ebbsNewEpochState & nesEsL . esLStateL .~ newLedgerState
                    }
  where
    tx = extractValidatedTx validatedTx
    pp = ebbsNewEpochState ^. nesEsL . curPParamsEpochStateL
    ledgerState = ebbsNewEpochState ^. nesEsL . esLStateL
    (validationPolicy, stAnnTx)
      | pvMajor (getValidatedTxProtocolVersion validatedTx) == pvMajor (pp ^. ppProtocolVersionL) =
          (ValidateSuchThat (notElem lblStatic), getValidatedTxStAnnTx validatedTx)
      | otherwise =
          ( ValidateAll
          , mkStAnnTx (epochInfo globals) (systemStart globals) pp (ledgerState ^. utxoG) mempty tx
          )
    opts =
      ApplySTSOpts
        { asoAssertions = globalAssertionPolicy
        , asoValidation = validationPolicy
        , asoEvents = EPDiscard
        }
    trc =
      TRC
        ( mkMempoolEnv ebbsNewEpochState $ ebbsNewEpochState ^. nesLastTickSlotNoL
        , LedgerStateWithLimits ledgerState ebbsBlockBodyLimits
        , stAnnTx
        )
    minExpectedSize = 36 -- Approximates size for each encoded element in EbReferences
    encodedSize :: EncCBOR a => a -> Word32
    encodedSize =
      fromIntegral @Int64 @Word32
        . BSL.length
        . serializeShortlived minExpectedSize (eraProtVerLow @era)
    referenceEntry = encCBOR (hashAnnotated tx) <> encCBOR (originalBytesSize32 tx)

finalizeEbBuilderDijkstra ::
  ( EraEndorserBlock era
  , HashAnnotated (Tx TopTx era) EraIndependentTx
  ) =>
  EbBuilderState era -> Maybe (EndorserBlock era)
finalizeEbBuilderDijkstra EbBuilderState {ebbsTxs} = do
  guard . not $ null ebbsTxs
  pure $
    mkBasicEndorserBlock
      & transactionsEndorserBlockL .~ EbTransactions ebbsTxs
      & referencesEndorserBlockL
        .~ EbReferences
          (SimpleOMap.fromFoldable $ (\tx -> (hashAnnotated tx, originalBytesSize32 tx)) <$> ebbsTxs)

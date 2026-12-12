{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Dijkstra.TreeDiff (
  module Test.Cardano.Ledger.Conway.TreeDiff,
) where

import Cardano.Crypto.Leios (LeiosCert (..))
import Cardano.Crypto.Peras (
  PerasBlockRef (..),
  PerasBoostedBlock (..),
  PerasRoundNo (..),
  perasSignatureToBytes,
  perasVRFOutputToBytes,
 )
import Cardano.Crypto.Peras.Cert (PerasCert (..), PerasCertVoters (..), PerasVotersBitmap (..))
import Cardano.Ledger.Alonzo.Plutus.Context (ContextError)
import Cardano.Ledger.BaseTypes (StrictMaybe)
import Cardano.Ledger.Binary (EncCBOR (..), FixedSizeCodec (..), natVersion, serialize')
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Dijkstra (ApplyTxError (..), DijkstraEra)
import Cardano.Ledger.Dijkstra.BlockBody.Internal (DijkstraBlockBodyRaw)
import Cardano.Ledger.Dijkstra.Core (
  AlonzoEraScript (..),
  AlonzoEraTx,
  AsItem,
  AsIx,
  DijkstraBlockBody (..),
  Era,
  EraPParams (..),
  EraRule,
  EraTx (..),
  EraTxBody (..),
  EraTxCert (..),
  EraTxOut (..),
  PlutusScript,
  TopTx,
  Value,
 )
import Cardano.Ledger.Dijkstra.PParams (DijkstraPParams)
import Cardano.Ledger.Dijkstra.Rules
import Cardano.Ledger.Dijkstra.Scripts (
  AccountBalanceInterval,
  AccountBalanceIntervals,
  DijkstraNativeScript,
  DijkstraNativeScriptRaw,
  DijkstraPlutusPurpose,
 )
import Cardano.Ledger.Dijkstra.Tx (DijkstraTopTx (..), DijkstraTopTxRaw, DijkstraTx (..), Tx (..))
import Cardano.Ledger.Dijkstra.TxBody (DijkstraTxBodyRaw (..))
import Cardano.Ledger.Dijkstra.TxCert
import Cardano.Ledger.Dijkstra.TxInfo (DijkstraContextError)
import Cardano.Slotting.Slot (SlotNo (..), WithOrigin (..))
import Control.State.Transition (STS (..))
import Data.Array.Byte (ByteArray (..))
import qualified Data.Bitmap.Strict as Bitmap
import Data.ByteString.Short (ShortByteString (SBS))
import qualified Data.ByteString.Short as SBS
import Data.Functor.Identity (Identity)
import qualified Data.TreeDiff.OMap as OMap
import Test.Cardano.Ledger.Conway.TreeDiff (Expr (..), ToExpr)
import Test.Cardano.Ledger.TreeDiff (HexBytes (..), ToExpr (..))

instance
  (forall a b. (ToExpr a, ToExpr b) => ToExpr (f a b)) =>
  ToExpr (DijkstraPlutusPurpose f DijkstraEra)

instance ToExpr (PlutusScript DijkstraEra)

instance ToExpr (DijkstraNativeScript era)

instance ToExpr (DijkstraNativeScriptRaw era)

instance ToExpr (DijkstraPParams Identity DijkstraEra)

instance ToExpr (DijkstraPParams StrictMaybe DijkstraEra)

instance ToExpr (DijkstraTxBodyRaw l DijkstraEra) where
  toExpr = \case
    txBody@(DijkstraTxBodyRaw {}) ->
      let DijkstraTxBodyRaw {..} = txBody
       in Rec "DijkstraTxBodyRaw" $
            OMap.fromList
              [ ("dtbrSpendInputs", toExpr dtbrSpendInputs)
              , ("dtbrCollateralInputs", toExpr dtbrCollateralInputs)
              , ("dtbrReferenceInputs", toExpr dtbrReferenceInputs)
              , ("dtbrOutputs", toExpr dtbrOutputs)
              , ("dtbrCollateralReturn", toExpr dtbrCollateralReturn)
              , ("dtbrTotalCollateral", toExpr dtbrTotalCollateral)
              , ("dtbrCerts", toExpr dtbrCerts)
              , ("dtbrWithdrawals", toExpr dtbrWithdrawals)
              , ("dtbrFee", toExpr dtbrFee)
              , ("dtbrVldt", toExpr dtbrVldt)
              , ("dtbrGuards", toExpr dtbrGuards)
              , ("dtbrMint", toExpr dtbrMint)
              , ("dtbrScriptIntegrityHash", toExpr dtbrScriptIntegrityHash)
              , ("dtbrAuxDataHash", toExpr dtbrAuxDataHash)
              , ("dtbrNetworkId", toExpr dtbrNetworkId)
              , ("dtbrVotingProcedures", toExpr dtbrVotingProcedures)
              , ("dtbrProposalProcedures", toExpr dtbrProposalProcedures)
              , ("dtbrCurrentTreasuryValue", toExpr dtbrCurrentTreasuryValue)
              , ("dtbrTreasuryDonation", toExpr dtbrTreasuryDonation)
              , ("dtbrSubTransactions", toExpr dtbrSubTransactions)
              , ("dtbrRequiredTopLevelGuards", toExpr dtbrRequiredTopLevelGuards)
              , ("dtbrDirectDeposits", toExpr dtbrDirectDeposits)
              , ("dtbrAccountBalanceIntervals", toExpr dtbrAccountBalanceIntervals)
              , ("dtbrStartingAccountBalanceIntervals", toExpr dtbrStartingAccountBalanceIntervals)
              ]
    txBody@(DijkstraSubTxBodyRaw {}) ->
      let DijkstraSubTxBodyRaw {..} = txBody
       in Rec "DijkstraSubTxBodyRaw" $
            OMap.fromList
              [ ("dstbrSpendInputs", toExpr dstbrSpendInputs)
              , ("dstbrReferenceInputs", toExpr dstbrReferenceInputs)
              , ("dstbrOutputs", toExpr dstbrOutputs)
              , ("dstbrCerts", toExpr dstbrCerts)
              , ("dstbrWithdrawals", toExpr dstbrWithdrawals)
              , ("dstbrVldt", toExpr dstbrVldt)
              , ("dstbrGuards", toExpr dstbrGuards)
              , ("dstbrMint", toExpr dstbrMint)
              , ("dstbrScriptIntegrityHash", toExpr dstbrScriptIntegrityHash)
              , ("dstbrAuxDataHash", toExpr dstbrAuxDataHash)
              , ("dstbrNetworkId", toExpr dstbrNetworkId)
              , ("dstbrVotingProcedures", toExpr dstbrVotingProcedures)
              , ("dstbrProposalProcedures", toExpr dstbrProposalProcedures)
              , ("dstbrCurrentTreasuryValue", toExpr dstbrCurrentTreasuryValue)
              , ("dstbrTreasuryDonation", toExpr dstbrTreasuryDonation)
              , ("dstbrRequiredTopLevelGuards", toExpr dstbrRequiredTopLevelGuards)
              , ("dstbrDirectDeposits", toExpr dstbrDirectDeposits)
              , ("dstbrAccountBalanceIntervals", toExpr dstbrAccountBalanceIntervals)
              ]

instance ToExpr (TxBody l DijkstraEra)

instance ToExpr PerasCert where
  toExpr PerasCert {pcRoundNo, pcBoostedBlock, pcVoters, pcSignature} =
    Rec "PerasCert" $
      OMap.fromList
        [ ("pcRoundNo", toExpr (unPerasRoundNo pcRoundNo))
        , ("pcBoostedBlock", toExpr pcBoostedBlock)
        , ("pcVoters", toExpr pcVoters)
        , ("pcSignature", toExpr . HexBytes $ perasSignatureToBytes pcSignature)
        ]

instance ToExpr PerasBoostedBlock where
  toExpr (PerasBoostedBlock Origin) = App "Origin" []
  toExpr (PerasBoostedBlock (At ref)) = App "At" [toExpr ref]

instance ToExpr PerasBlockRef where
  toExpr PerasBlockRef {pbrSlot, pbrHash} =
    Rec "PerasBlockRef" $
      OMap.fromList
        [ ("pbrSlot", toExpr (unSlotNo pbrSlot))
        , ("pbrHash", toExpr . HexBytes $ SBS.fromShort pbrHash)
        ]

instance ToExpr PerasCertVoters where
  toExpr UnsafePerasCertVoters {perasCertVotersBitmap, perasCertNonPersistentVRFOutputs} =
    Rec "PerasCertVoters" $
      OMap.fromList
        [ ("maxIndex", toExpr (perasVotersMaxIndex perasCertVotersBitmap))
        ,
          ( "bitmap"
          , toExpr . HexBytes $
              SBS.fromShort
                (case Bitmap.bitmapRawByteArray (perasVotersBits perasCertVotersBitmap) of ByteArray ba -> SBS ba)
          )
        , ("vrfOutputs", toExpr (HexBytes . perasVRFOutputToBytes <$> perasCertNonPersistentVRFOutputs))
        ]

-- Manual ToExpr to avoid an orphan 'ToExpr (SigDSIGN BLS12381MinSigDSIGN)':
-- show the BLS signature as its raw byte representation, and the bitfield
-- as its CBOR encoding (since the wire-format bytes aren't separately
-- observable through the public API).
instance ToExpr LeiosCert where
  toExpr LeiosCert {leiosCertSigners, leiosCertSignature} =
    Rec "LeiosCert" $
      OMap.fromList
        [ ("leiosCertSigners", toExpr . HexBytes . serialize' (natVersion @12) $ encCBOR leiosCertSigners)
        , ("leiosCertSignature", toExpr . HexBytes $ rawEncodeFixedSized leiosCertSignature)
        ]

instance ToExpr (Tx TopTx era) => ToExpr (DijkstraBlockBodyRaw era)

instance (AlonzoEraTx era, ToExpr (Tx TopTx era)) => ToExpr (DijkstraBlockBody era)

instance ToExpr (DijkstraTopTxRaw DijkstraEra)

deriving newtype instance ToExpr (DijkstraTopTx DijkstraEra)

instance ToExpr (DijkstraTx l DijkstraEra) where
  toExpr = \case
    DijkstraTopTx t -> App "DijkstraTopTx" [toExpr t]
    txBody@(DijkstraSubTx {}) ->
      let DijkstraSubTx {..} = txBody
       in Rec "DijkstraSubTx" $
            OMap.fromList
              [ ("dstBody", toExpr dstBody)
              , ("dstWits", toExpr dstWits)
              , ("dstAuxData", toExpr dstAuxData)
              ]

deriving newtype instance ToExpr (Tx l DijkstraEra)

instance ToExpr DijkstraDelegCert

instance ToExpr (DijkstraTxCert era)

instance
  ( Era era
  , ToExpr (PParamsHKD StrictMaybe era)
  , ToExpr (PlutusPurpose AsIx era)
  , ToExpr (PlutusPurpose AsItem era)
  , ToExpr (TxCert era)
  , ToExpr (TxOut era)
  , ToExpr (ContextError era)
  ) =>
  ToExpr (DijkstraContextError era)

instance
  ( Era era
  , ToExpr (PredicateFailure (EraRule "UTXO" era))
  , ToExpr (PlutusPurpose AsIx era)
  , ToExpr (PlutusPurpose AsItem era)
  , ToExpr (TxCert era)
  ) =>
  ToExpr (DijkstraUtxowPredFailure era)

instance
  ( ToExpr (PredicateFailure (EraRule "UTXOW" era))
  , ToExpr (PredicateFailure (EraRule "GOV" era))
  , ToExpr (PredicateFailure (EraRule "ENTITIES" era))
  , ToExpr (PredicateFailure (EraRule "SUBLEDGERS" era))
  ) =>
  ToExpr (DijkstraLedgerPredFailure era)

instance
  ( ToExpr (Event (EraRule "UTXOW" era))
  , ToExpr (Event (EraRule "ENTITIES" era))
  , ToExpr (Event (EraRule "GOV" era))
  , ToExpr (Event (EraRule "SUBLEDGERS" era))
  ) =>
  ToExpr (DijkstraLedgerEvent era)

instance
  ToExpr (PredicateFailure (EraRule "CERTS" era)) =>
  ToExpr (EntitiesPredFailure era)

instance
  ToExpr (Event (EraRule "CERTS" era)) =>
  ToExpr (EntitiesEvent era)

instance
  ( ToExpr (Value era)
  , ToExpr (TxOut era)
  , ToExpr (PredicateFailure (EraRule "UTXOS" era))
  ) =>
  ToExpr (DijkstraUtxoPredFailure era)

instance
  (EraPParams era, ToExpr (PParamsHKD StrictMaybe era)) =>
  ToExpr (DijkstraGovPredFailure era)

instance ToExpr (DijkstraGovCertPredFailure era)

instance
  ( ToExpr (PredicateFailure (EraRule "LEDGERS" era))
  , ToExpr (PredicateFailure (EraRule "LEIOSCERT" era))
  ) =>
  ToExpr (DijkstraBbodyPredFailure era)

instance ToExpr (DijkstraLeiosCertPredFailure era)

instance
  ToExpr (PredicateFailure (EraRule "LEDGER" era)) =>
  ToExpr (DijkstraMempoolPredFailure era)

instance ToExpr (ApplyTxError DijkstraEra) where
  toExpr (DijkstraApplyTxError failures) = toExpr failures

instance
  ToExpr (Event (EraRule "LEDGER" era)) =>
  ToExpr (DijkstraMempoolEvent era)

instance
  ( ToExpr (PredicateFailure (EraRule "SUBDELEG" era))
  , ToExpr (PredicateFailure (EraRule "SUBPOOL" era))
  , ToExpr (PredicateFailure (EraRule "SUBGOVCERT" era))
  ) =>
  ToExpr (DijkstraSubCertPredFailure era)

instance
  ToExpr (Event (EraRule "SUBPOOL" era)) =>
  ToExpr (DijkstraSubCertEvent era)

instance
  ToExpr (PredicateFailure (EraRule "SUBCERT" era)) =>
  ToExpr (DijkstraSubCertsPredFailure era)

instance
  ToExpr (Event (EraRule "SUBCERT" era)) =>
  ToExpr (DijkstraSubCertsEvent era)

instance
  ToExpr (PredicateFailure (EraRule "SUBCERTS" era)) =>
  ToExpr (SubEntitiesPredFailure era)

instance
  ToExpr (Event (EraRule "SUBCERTS" era)) =>
  ToExpr (SubEntitiesEvent era)

instance ToExpr (DijkstraSubDelegPredFailure era)

instance
  ( ToExpr (PredicateFailure (EraRule "SUBGOV" era))
  , ToExpr (PredicateFailure (EraRule "SUBENTITIES" era))
  , ToExpr (PredicateFailure (EraRule "SUBUTXOW" era))
  ) =>
  ToExpr (DijkstraSubLedgerPredFailure era)

instance
  ( ToExpr (Event (EraRule "SUBGOV" era))
  , ToExpr (Event (EraRule "SUBENTITIES" era))
  , ToExpr (Event (EraRule "SUBUTXOW" era))
  ) =>
  ToExpr (DijkstraSubLedgerEvent era)

instance
  ToExpr (PredicateFailure (EraRule "SUBLEDGER" era)) =>
  ToExpr (DijkstraSubLedgersPredFailure era)

instance
  ToExpr (Event (EraRule "SUBLEDGER" era)) =>
  ToExpr (DijkstraSubLedgersEvent era)

instance
  ToExpr (DijkstraGovPredFailure era) =>
  ToExpr (DijkstraSubGovPredFailure era)

instance ToExpr (Conway.ConwayGovEvent era) => ToExpr (DijkstraSubGovEvent era)

instance ToExpr (DijkstraSubGovCertPredFailure era)

instance ToExpr (DijkstraPoolPredFailure era)

instance ToExpr (DijkstraSubPoolPredFailure era)

instance ToExpr (DijkstraSubPoolEvent era)

instance
  ( ToExpr (Value era)
  , ToExpr (TxOut era)
  ) =>
  ToExpr (DijkstraSubUtxoPredFailure era)

instance ToExpr (TxOut era) => ToExpr (DijkstraSubUtxoEvent era)

instance
  ( Era era
  , ToExpr (PredicateFailure (EraRule "SUBUTXO" era))
  , ToExpr (PlutusPurpose AsIx era)
  , ToExpr (PlutusPurpose AsItem era)
  , ToExpr (TxCert era)
  ) =>
  ToExpr (DijkstraSubUtxowPredFailure era)

instance
  ToExpr (Event (EraRule "SUBUTXO" era)) =>
  ToExpr (DijkstraSubUtxowEvent era)

instance ToExpr (AccountBalanceInterval era)

instance ToExpr (AccountBalanceIntervals era)

instance ToExpr (EbWasNotAnnounced era)

instance ToExpr (EbReferencesSizeTooBig era)

instance ToExpr (EbAnnouncementSlotMismatch era)

instance ToExpr (EbAnnouncementHashMismatch era)

instance ToExpr (EbAnnouncementSizeMismatch era)

instance ToExpr (EbAlreadyApplied era)

instance ToExpr (EbTxsSizeTooBig era)

instance ToExpr (EbExUnitsTooBig era)

instance ToExpr (EbRefScriptsSizeTooBig era)

instance
  ToExpr (PredicateFailure (EraRule "EBLEDGERS" era)) =>
  ToExpr (EbPredFailure era)

instance
  ToExpr (PredicateFailure (EraRule "LEDGER" era)) =>
  ToExpr (EbLedgersPredFailure era)

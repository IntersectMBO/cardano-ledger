{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Conformance.Conway.ExecSpecRule.Ledger (ConwayLedgerTranslateContext (..)) where

import Cardano.Ledger.BaseTypes (StrictMaybe)
import Cardano.Ledger.Binary.Decoding (sizedSize)
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Core (
  EraPParams (..),
  EraTx (..),
  EraTxAuxData (..),
  EraTxBody (..),
  EraTxOut (..),
  EraTxWits (..),
  ScriptHash,
  TxLevel (..),
  allSizedOutputsTxBodyF,
 )
import Cardano.Ledger.Conway.Governance
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Shelley.LedgerState
import qualified Cardano.Ledger.Shelley.Rules as Shelley
import Control.State.Transition.Extended (TRC (..))
import Data.Bifunctor (Bifunctor (..))
import Data.Functor.Identity (Identity)
import Data.Maybe (fromJust)
import Data.Sequence.Strict (StrictSeq, (!?))
import qualified Data.Text as T
import GHC.Generics (Generic)
import Lens.Micro
import qualified MAlonzo.Code.Ledger.Conway.Foreign.API as Agda
import Test.Cardano.Ledger.Common (NFData, ToExpr)
import Test.Cardano.Ledger.Conformance.Conway.ExecSpecRule.Utxow ()
import Test.Cardano.Ledger.Conformance.Conway.SpecTranslate ()
import qualified Test.Cardano.Ledger.Conformance.Core.ExternalFunctions as EF
import Test.Cardano.Ledger.Conformance.ExecSpecRule (
  ExecSpecRule (..),
  ExecSpecTopLevelRule (..),
  SpecTRC (..),
  runFromAgdaFunction,
 )
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  SpecTranslate (..),
  askSpecTransM,
  withCtxSpecTransM,
 )
import Test.Cardano.Ledger.Constrained.Conway (UtxoExecContext (..))
import Test.Cardano.Ledger.Conway.Arbitrary ()
import Test.Cardano.Ledger.Shelley.Utils (runSTS)

data ConwayLedgerTranslateContext era
  = ConwayLedgerTranslateContext
  { cltcGuardrailsScriptHash :: StrictMaybe ScriptHash
  , cltcEnactState :: Conway.EnactState era
  , cltcUtxoExecContext :: UtxoExecContext era
  }
  deriving (Generic)

instance
  ( EraPParams era
  , EraTx era
  , NFData (TxWits era)
  , NFData (TxAuxData era)
  , EraCertState era
  ) =>
  NFData (ConwayLedgerTranslateContext era)

instance
  ( EraTx era
  , ToExpr (Tx TopTx era)
  , ToExpr (TxOut era)
  , ToExpr (TxBody TopTx era)
  , ToExpr (TxWits era)
  , ToExpr (TxAuxData era)
  , ToExpr (PParamsHKD Identity era)
  , EraCertState era
  , ToExpr (CertState era)
  ) =>
  ToExpr (ConwayLedgerTranslateContext era)

data ConwayLedgerExecContext era = ConwayLedgerExecContext {clecTxOutSizes :: StrictSeq Integer}
  deriving (Generic)

instance NFData (ConwayLedgerExecContext era)

instance ToExpr (ConwayLedgerExecContext era)

instance ExecSpecRule "LEDGER" ConwayEra where
  type TranslateContext "LEDGER" ConwayEra = ConwayLedgerTranslateContext ConwayEra
  type ExecContext "LEDGER" ConwayEra = ConwayLedgerExecContext ConwayEra

  translateInputs (TRC (env, st, sig)) = do
    ConwayLedgerTranslateContext {..} <- askSpecTransM
    agdaEnv <- withCtxSpecTransM (cltcGuardrailsScriptHash, cltcEnactState) $ toSpecRep env
    agdaSt <- withCtxSpecTransM () $ toSpecRep st
    agdaSig <- withCtxSpecTransM () $ toSpecRep sig
    pure $ SpecTRC agdaEnv agdaSt agdaSig

  runAgdaRule (ConwayLedgerExecContext {..}) trc =
    runFromAgdaFunction (Agda.ledgerStep externalFunctions) trc
    where
      externalFunctions =
        EF.externalFunctions
          { Agda.extValidPlutusScript = Agda.isValid (strcSignal trc)
          , Agda.extTxOutSize = \_ txout -> fromJust . (clecTxOutSizes !?) $ fromIntegral txout
          }

  extraInfo
    globals
    ConwayLedgerTranslateContext {..}
    _
    (TRC (Shelley.LedgerEnv {..}, LedgerStateWithLimits LedgerState {..} _, sig))
    _ =
      extraInfo @"UTXOW" @ConwayEra
        globals
        cltcUtxoExecContext
        ()
        (TRC (utxoEnv, lsUTxOState, sig))
        stFinal
      where
        utxoEnv = Shelley.UtxoEnv ledgerSlotNo ledgerPp lsCertState
        stFinal =
          first (T.pack . show) $
            runSTS @"UTXOW" @ConwayEra globals utxoEnv lsUTxOState sig

instance ExecSpecTopLevelRule "LEDGER" ConwayEra where
  mkRuleTranslateContext (TRC (env, LedgerStateWithLimits state _, signal)) =
    pure
      ConwayLedgerTranslateContext
        { cltcGuardrailsScriptHash =
            state ^. lsUTxOStateL . utxosGovStateL . constitutionGovStateL . constitutionGuardrailsScriptHashL
        , cltcEnactState = mkEnactState $ state ^. lsUTxOStateL . utxosGovStateL
        , cltcUtxoExecContext =
            UtxoExecContext
              { uecTx = signal ^. txStAnnTxG
              , uecUTxO = state ^. utxoL
              , uecUtxoEnv =
                  Shelley.UtxoEnv
                    { Shelley.ueSlot = env ^. Shelley.ledgerSlotNoL
                    , Shelley.uePParams = state ^. lsUTxOStateL . utxosGovStateL . curPParamsGovStateL
                    , Shelley.ueCertState = state ^. lsCertStateL
                    }
              }
        }

  mkRuleExecContext (TRC (_, _, signal)) =
    let tx :: Tx TopTx ConwayEra
        tx = signal ^. txStAnnTxG
        txBody :: TxBody TopTx ConwayEra
        txBody = tx ^. bodyTxL
        txOuts = txBody ^. allSizedOutputsTxBodyF
     in pure
          ConwayLedgerExecContext
            { clecTxOutSizes = fmap (fromIntegral . sizedSize) txOuts
            }

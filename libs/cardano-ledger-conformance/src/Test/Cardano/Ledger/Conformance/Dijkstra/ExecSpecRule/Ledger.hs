{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Cardano.Ledger.Conformance.Dijkstra.ExecSpecRule.Ledger (DijkstraLedgerTranslateContext (..)) where

import Cardano.Ledger.Alonzo.Plutus.Context (ContextError)
import Cardano.Ledger.Alonzo.Scripts (AsItem)
import Cardano.Ledger.Alonzo.Tx (AlonzoEraTx)
import Cardano.Ledger.BaseTypes (Globals (networkId), Network, StrictMaybe)
import Cardano.Ledger.Binary.Decoding (sizedSize)
import Cardano.Ledger.Conway.Governance
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.Core (
  EraPParams (..),
  EraTx (..),
  EraTxAuxData (..),
  EraTxBody (..),
  EraTxOut (..),
  EraTxWits (..),
  PlutusPurpose,
  ScriptHash,
  SubTx,
  TxCert,
  TxLevel (..),
  allSizedOutputsTxBodyF,
  subTransactionsTxBodyL,
  txIdTx,
 )
import Cardano.Ledger.Dijkstra.Tx (DijkstraStAnnTx (..))
import Cardano.Ledger.Shelley.LedgerState
import qualified Cardano.Ledger.Shelley.Rules as Shelley
import Cardano.Ledger.State (ScriptsNeeded, ScriptsProvided)
import Cardano.Ledger.TxIn (TxId)
import Control.DeepSeq (deepseq, rnf)
import Control.State.Transition.Extended (TRC (..))
import Data.Either (fromRight)
import Data.Functor.Identity (Identity)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.OMap.Strict (toMap)
import Data.Sequence.Strict (StrictSeq, (!?))
import qualified Data.TreeDiff.OMap as OMap
import GHC.Generics (Generic)
import Lens.Micro
import Lens.Micro.Mtl (use)
import qualified MAlonzo.Code.Ledger.Dijkstra.Foreign.API as Agda
import qualified Test.Cardano.Ledger.Binary.TreeDiff as TD
import Test.Cardano.Ledger.Common (NFData, ToExpr (..))
import qualified Test.Cardano.Ledger.Conformance.Core.ExternalFunctions as EF
import Test.Cardano.Ledger.Conformance.Dijkstra.SpecTranslate ()
import Test.Cardano.Ledger.Conformance.ExecSpecRule (
  ExecSpecRule (..),
  ExecSpecTopLevelRule (..),
  SpecTRC (..),
  runFromAgdaFunction,
 )
import Test.Cardano.Ledger.Conformance.SpecTranslate (
  SpecTranslate (..),
  askSpecTransM,
  runSpecTransM,
  withCtxSpecTransM,
  withSpecTransM,
 )
import Test.Cardano.Ledger.Constrained.Conway (UtxoExecContext (..))
import Test.Cardano.Ledger.Dijkstra.Arbitrary ()
import Test.Cardano.Ledger.Dijkstra.ImpTest (impGlobalsL)

data DijkstraLedgerTranslateContext era
  = DijkstraLedgerTranslateContext
  { dltcGuardrailsScriptHash :: StrictMaybe ScriptHash
  , dltcEnactState :: Conway.EnactState era
  , dltcUtxoTranslateContext :: UtxoExecContext era
  , dltcNetworkId :: Network
  }
  deriving (Generic)

instance
  ( EraPParams era
  , EraTx era
  , NFData (TxWits era)
  , NFData (TxAuxData era)
  , EraCertState era
  ) =>
  NFData (DijkstraLedgerTranslateContext era)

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
  ToExpr (DijkstraLedgerTranslateContext era)

data DijkstraLedgerExecContext era = DijkstraLedgerExecContext {dlecTxOutSizes :: Map Integer (StrictSeq Integer)}
  deriving (Generic)

instance NFData (DijkstraLedgerExecContext era)

instance ToExpr (DijkstraLedgerExecContext era)

-- | Note: 'TxInfoResult' is forced only to WHNF since it contains thunks/functions
-- (via 'PlutusTxInfoResult') that cannot be fully evaluated.
instance
  ( AlonzoEraTx era
  , NFData (Tx TopTx era)
  , NFData (Tx SubTx era)
  , NFData (ScriptsNeeded era)
  , NFData (ScriptsProvided era)
  , NFData (ContextError era)
  ) =>
  NFData (DijkstraStAnnTx TopTx era)
  where
  rnf stAnnTx@(DijkstraStAnnTopTx _ _ _ _ _ _ _ _ _ _ _ _) =
    let DijkstraStAnnTopTx {..} = stAnnTx
     in dsattTx `deepseq`
          dsattRefScriptsSize `deepseq`
            dsattExUnits `deepseq`
              dsattScriptsNeeded `deepseq`
                dsattScriptsProvided `deepseq`
                  dsattPlutusLegacyMode `deepseq`
                    dsattPlutusLanguagesUsed `deepseq`
                      dsattPlutusRunnableCache `deepseq`
                        dsattPlutusScriptsWithContext `deepseq`
                          dsattUTxO `seq`
                            dsattLedgerTxInfo `seq`
                              rnf dsattSubTransactions

instance
  ( AlonzoEraTx era
  , NFData (Tx SubTx era)
  , NFData (ScriptsNeeded era)
  , NFData (ScriptsProvided era)
  , NFData (ContextError era)
  ) =>
  NFData (DijkstraStAnnTx SubTx era)
  where
  rnf stAnnTx@(DijkstraStAnnSubTx _ _ _ _ _ _ _ _ _) =
    let DijkstraStAnnSubTx {..} = stAnnTx
     in dsastTx `deepseq`
          dsastScriptsNeeded `deepseq`
            dsastScriptsHashesNeeded `deepseq`
              dsastScriptsProvided `deepseq`
                dsastTxInfoResult `seq`
                  dsastPlutusLanguagesUsed `deepseq`
                    dsastPlutusRunnableCache `deepseq`
                      dsastLedgerTxInfo `seq`
                        rnf dsastPlutusScriptsWithContext

instance
  ( ToExpr (Tx TopTx era)
  , ToExpr (Tx SubTx era)
  , ToExpr (ScriptsNeeded era)
  , ToExpr (ScriptsProvided era)
  , ToExpr (ContextError era)
  , ToExpr (PlutusPurpose AsItem era)
  , ToExpr (TxOut era)
  , ToExpr (TxCert era)
  ) =>
  ToExpr (DijkstraStAnnTx TopTx era)
  where
  toExpr stAnnTx@(DijkstraStAnnTopTx _ _ _ _ _ _ _ _ _ _ _ _) =
    let DijkstraStAnnTopTx {..} = stAnnTx
     in TD.Rec "DijkstraStAnnTopTx" $
          OMap.fromList
            [ ("dsattTx", toExpr dsattTx)
            , ("dsattRefScriptsSize", toExpr dsattRefScriptsSize)
            , ("dsattExUnits", toExpr dsattExUnits)
            , ("dsattScriptsNeeded", toExpr dsattScriptsNeeded)
            , ("dsattScriptsProvided", toExpr dsattScriptsProvided)
            , ("dsattPlutusLegacyMode", toExpr dsattPlutusLegacyMode)
            , ("dsattPlutusRunnableCache", toExpr dsattPlutusRunnableCache)
            , ("dsattPlutusLanguagesUsed", toExpr dsattPlutusLanguagesUsed)
            , ("dsattPlutusScriptsWithContext", toExpr dsattPlutusScriptsWithContext)
            , ("dsattSubTransactions", toExpr dsattSubTransactions)
            , ("dsattUTxO", toExpr dsattUTxO)
            , ("dsattLedgerTxInfo", TD.App "<LedgerTxInfo>" [])
            ]

-- | Note: 'dsastTxInfoResult' renders as a placeholder since 'TxInfoResult'
-- contains functions that cannot be turned into 'Expr'.
instance
  ( ToExpr (Tx SubTx era)
  , ToExpr (ScriptsNeeded era)
  , ToExpr (ScriptsProvided era)
  , ToExpr (ContextError era)
  , ToExpr (PlutusPurpose AsItem era)
  , ToExpr (TxCert era)
  ) =>
  ToExpr (DijkstraStAnnTx SubTx era)
  where
  toExpr stAnnTx@(DijkstraStAnnSubTx _ _ _ _ _ _ _ _ _) =
    let DijkstraStAnnSubTx {..} = stAnnTx
     in TD.Rec "DijkstraStAnnSubTx" $
          OMap.fromList
            [ ("dsastTx", toExpr dsastTx)
            , ("dsastScriptsNeeded", toExpr dsastScriptsNeeded)
            , ("dsastScriptsHashesNeeded", toExpr dsastScriptsHashesNeeded)
            , ("dsastScriptsProvided", toExpr dsastScriptsProvided)
            , ("dsastTxInfoResult", TD.App "<TxInfoResult>" [])
            , ("dsastPlutusRunnableCache", toExpr dsastPlutusRunnableCache)
            , ("dsastPlutusLanguagesUsed", toExpr dsastPlutusLanguagesUsed)
            , ("dsastPlutusScriptsWithContext", toExpr dsastPlutusScriptsWithContext)
            , ("dsastLedgerTxInfo", TD.App "<LedgerTxInfo>" [])
            ]

instance ExecSpecRule "LEDGER" DijkstraEra where
  type TranslateContext "LEDGER" DijkstraEra = DijkstraLedgerTranslateContext DijkstraEra
  type ExecContext "LEDGER" DijkstraEra = DijkstraLedgerExecContext DijkstraEra

  translateInputs (TRC (env, st, sig)) = do
    DijkstraLedgerTranslateContext {..} <- askSpecTransM
    agdaEnv <- withCtxSpecTransM (dltcGuardrailsScriptHash, dltcEnactState) $ toSpecRep env
    agdaSt <- withCtxSpecTransM dltcNetworkId $ toSpecRep st
    agdaSig <- withCtxSpecTransM () $ toSpecRep sig
    pure $ SpecTRC agdaEnv agdaSt agdaSig

  translateOutput _ = withSpecTransM dltcNetworkId . toSpecRep

  runAgdaRule (DijkstraLedgerExecContext {..}) trc =
    runFromAgdaFunction (Agda.ledgerStep externalFunctions) trc
    where
      externalFunctions =
        EF.externalFunctions
          { Agda.extValidPlutusScript = Agda.txtopIsValid (strcSignal trc)
          , Agda.extTxOutSize =
              \txid txout ->
                fromMaybe
                  (error $ "extTxOutSize: missing size of " ++ show (txid, txout))
                  (Map.lookup txid dlecTxOutSizes >>= (!? fromIntegral txout))
          }

instance ExecSpecTopLevelRule "LEDGER" DijkstraEra where
  mkRuleTranslateContext (TRC (env, LedgerStateWithLimits state _, signal)) = do
    netId <- use (impGlobalsL . to networkId)
    pure
      DijkstraLedgerTranslateContext
        { dltcGuardrailsScriptHash =
            state ^. lsUTxOStateL . utxosGovStateL . constitutionGovStateL . constitutionGuardrailsScriptHashL
        , dltcEnactState = mkEnactState $ state ^. lsUTxOStateL . utxosGovStateL
        , dltcUtxoTranslateContext =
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
        , dltcNetworkId = netId
        }
  mkRuleExecContext (TRC (_, _, signal)) =
    let tx :: Tx TopTx DijkstraEra
        tx = signal ^. txStAnnTxG
     in pure
          DijkstraLedgerExecContext
            { dlecTxOutSizes =
                Map.insert
                  (transTxId (txIdTx tx))
                  (txOutSizes tx)
                  (Map.mapKeys transTxId . Map.map txOutSizes . toMap $ tx ^. bodyTxL . subTransactionsTxBodyL)
            }
    where
      txOutSizes :: Tx l DijkstraEra -> StrictSeq Integer
      txOutSizes tx = fmap (fromIntegral . sizedSize) (tx ^. bodyTxL . allSizedOutputsTxBodyF)

      transTxId :: TxId -> Integer
      transTxId txid =
        fromRight (error "Error translating txid") $
          runSpecTransM @DijkstraEra () (toSpecRep txid)

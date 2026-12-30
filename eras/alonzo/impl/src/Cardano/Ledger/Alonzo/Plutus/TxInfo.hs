{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Alonzo.Plutus.TxInfo (
  mkPlutusWithContext,
  AlonzoContextError (..),
  transLookupTxOut,
  transTxOut,
  transValidityInterval,
  transPolicyID,
  transAssetName,
  transMultiAsset,
  transMintValue,
  transValue,
  transWithdrawals,
  transDataPair,
  transTxCert,
  transTxCertCommon,
  transPlutusPurpose,
  transTxBodyId,
  transTxBodyCerts,
  transTxBodyWithdrawals,
  transTxBodyReqSignerHashes,
  transTxWitsDatums,
  transDatums,

  -- * LegacyPlutusArgs helpers
  toPlutusV1Args,
  toLegacyPlutusArgs,
) where

import Cardano.Crypto.Hash.Class (hashToBytes)
import Cardano.Ledger.Alonzo.Core
import Cardano.Ledger.Alonzo.Era (AlonzoEra)
import Cardano.Ledger.Alonzo.Plutus.Context
import Cardano.Ledger.Alonzo.Scripts (PlutusScript (..), toAsItem)
import Cardano.Ledger.Alonzo.TxWits (TxDats, unTxDats)
import Cardano.Ledger.Alonzo.UTxO (AlonzoEraUTxO (getSpendingDatum))
import Cardano.Ledger.BaseTypes (
  ProtVer (..),
  StrictMaybe (..),
  kindObjectValue,
  strictMaybeToMaybe,
 )
import Cardano.Ledger.Binary (DecCBOR (..), EncCBOR (..))
import Cardano.Ledger.Binary.Coders (
  Decode (..),
  Encode (..),
  decode,
  encode,
  (!>),
  (<!),
 )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Mary.Value (
  AssetName,
  MaryValue (..),
  MultiAsset (..),
  PolicyID (..),
  assetNameToByteString,
 )
import Cardano.Ledger.Plutus
import Cardano.Ledger.Rules.ValidationMode (Inject (..))
import Cardano.Ledger.State (StakePoolParams (..), UTxO (..))
import Cardano.Ledger.TxIn (TxIn (..), txInToText)
import Cardano.Ledger.Val (zero)
import Cardano.Slotting.EpochInfo (EpochInfo)
import Cardano.Slotting.Time (SystemStart)
import Control.Arrow (left)
import Control.DeepSeq (NFData)
import Control.Monad (forM, guard)
import Data.Aeson (ToJSON (..), (.=), pattern String)
import Data.Bifunctor (first)
import Data.Coerce (coerce)
import Data.Foldable as F (Foldable (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T (pack)
import GHC.Generics (Generic)
import Lens.Micro ((^.))
import qualified PlutusLedgerApi.Data.V1 as PV1
import qualified PlutusLedgerApi.Data.V2 as PV2
import PlutusTx.Data.List (List)
import qualified PlutusTx.Data.List as List

mkPlutusWithContext ::
  forall era level.
  Inject (AlonzoContextError era) (ContextError era) =>
  SupportedPlutusRunnable era ->
  PlutusPurpose AsIxItem era ->
  LedgerTxInfo level era ->
  TxInfoResult era ->
  Data era ->
  ExUnits ->
  CostModel ->
  Either (ContextError era) PlutusWithContext
mkPlutusWithContext script plutusPurpose lti@LedgerTxInfo {ltiProtVer} txInfoResult redeemerData exUnits costModel =
  case script of
    SupportedPlutusRunnable plutusRunnable -> do
      let slang = isLanguage `asSameLanguage` plutusRunnable
      txInfo <- unPlutusTxInfoResult $ lookupTxInfoResult slang txInfoResult
      plutusArgs <-
        toPlutusArgs
          slang
          lti
          txInfo
          plutusPurpose
          redeemerData
      languageCostModel <-
        first (inject . ImpossibleContextError @era . T.pack . show) $ toLanguageCostModel costModel
      pure $
        PlutusWithContext
          { pwcProtocolVersion = pvMajor ltiProtVer
          , pwcScript = plutusRunnable
          , pwcArgs = plutusArgs
          , pwcExUnits = exUnits
          , pwcLanguageCostModel = languageCostModel
          }

instance EraPlutusTxInfo 'PlutusV1 AlonzoEra where
  toPlutusTxCert _ _ = transTxCert

  toPlutusScriptPurpose proxy lti = transPlutusPurpose proxy (ltiProtVer lti)

  toPlutusTxInfo proxy LedgerTxInfo {ltiProtVer, ltiEpochInfo, ltiSystemStart, ltiUTxO, ltiTx} =
    PlutusTxInfoResult $ withTopTxLevelOnly ltiTx $ \tx -> do
      let txBody = tx ^. bodyTxL
      timeRange <-
        transValidityInterval tx ltiEpochInfo ltiSystemStart (txBody ^. vldtTxBodyL)
      txInsMaybes <- forM (Set.toList (txBody ^. inputsTxBodyL)) $ toPlutusTxInInfo proxy ltiUTxO
      txCerts <- transTxBodyCerts proxy ltiProtVer txBody
      Right
        PV1.TxInfo
          { -- A mistake was made in Alonzo of filtering out Byron addresses, so we need to
            -- preserve this behavior by only retaining the Just case:
            PV1.txInfoInputs = List.fromSOP $ catMaybes txInsMaybes
          , PV1.txInfoOutputs = List.fromSOP $ mapMaybe transTxOut $ F.toList (txBody ^. outputsTxBodyL)
          , PV1.txInfoFee = transCoinToValue (txBody ^. feeTxBodyL)
          , PV1.txInfoMint = transMintValue (txBody ^. mintTxBodyL)
          , PV1.txInfoDCert = txCerts
          , PV1.txInfoWdrl = List.fromSOP $ transTxBodyWithdrawals txBody
          , PV1.txInfoValidRange = timeRange
          , PV1.txInfoSignatories = transTxBodyReqSignerHashes txBody
          , PV1.txInfoData = List.fromSOP $ transTxWitsDatums (tx ^. witsTxL)
          , PV1.txInfoId = transTxBodyId txBody
          }

  toPlutusArgs = toPlutusV1Args

  toPlutusTxInInfo _ utxo txIn = do
    txOut <- transLookupTxOut utxo txIn
    pure $ PV1.TxInInfo (transTxIn txIn) <$> transTxOut txOut

toPlutusV1Args ::
  ( AlonzoEraUTxO era
  , EraPlutusTxInfo 'PlutusV1 era
  ) =>
  proxy 'PlutusV1 ->
  LedgerTxInfo level era ->
  PV1.TxInfo ->
  PlutusPurpose AsIxItem era ->
  Data era ->
  Either (ContextError era) (PlutusArgs 'PlutusV1)
toPlutusV1Args proxy lti@LedgerTxInfo {..} txInfo plutusPurpose redeemerData =
  PlutusV1Args
    <$> toLegacyPlutusArgs
      proxy
      lti
      (PV1.ScriptContext txInfo)
      plutusPurpose
      maybeSpendingDatum
      redeemerData
  where
    maybeSpendingDatum =
      getSpendingDatum ltiUTxO ltiTx $ hoistPlutusPurpose toAsItem plutusPurpose

toLegacyPlutusArgs ::
  EraPlutusTxInfo l era =>
  proxy l ->
  LedgerTxInfo level era ->
  (PlutusScriptPurpose l -> PlutusScriptContext l) ->
  PlutusPurpose AsIxItem era ->
  Maybe (Data era) ->
  Data era ->
  Either (ContextError era) (LegacyPlutusArgs l)
toLegacyPlutusArgs proxy lti mkScriptContext scriptPurpose maybeSpendingData redeemerData = do
  scriptContext <- mkScriptContext <$> toPlutusScriptPurpose proxy lti scriptPurpose
  let redeemer = getPlutusData redeemerData
  pure $ case maybeSpendingData of
    Nothing -> LegacyPlutusArgs2 redeemer scriptContext
    Just spendingData -> LegacyPlutusArgs3 (getPlutusData spendingData) redeemer scriptContext

instance EraPlutusContext AlonzoEra where
  type ContextError AlonzoEra = AlonzoContextError AlonzoEra
  newtype TxInfoResult AlonzoEra
    = AlonzoTxInfoResult (PlutusTxInfoResult 'PlutusV1 AlonzoEra)
    deriving (Eq, Show)

  mkSupportedLanguage = \case
    PlutusV1 -> Just $ SupportedLanguage SPlutusV1
    _lang -> Nothing

  mkSupportedPlutusRunnable v = \case
    AlonzoPlutusV1 p -> SupportedPlutusRunnable $ decodePlutusRunnable v p

  mkTxInfoResult = AlonzoTxInfoResult . toPlutusTxInfo SPlutusV1

  lookupTxInfoResult SPlutusV1 (AlonzoTxInfoResult tirPlutusV1) = tirPlutusV1
  lookupTxInfoResult slang _ = lookupTxInfoResultImpossible slang

data AlonzoContextError era
  = TranslationLogicMissingInput TxIn
  | TimeTranslationPastHorizon Text
  | CertificateNotSupported (TxCert era)
  | PlutusPurposeNotSupported (PlutusPurpose AsItem era)
  | -- | This is a freeform failure message for impossible scenarios. It is better to produce an
    -- impossible message than crash with an `error` exception.
    ImpossibleContextError Text
  deriving (Generic)

deriving instance
  ( Eq (TxCert era)
  , Eq (PlutusPurpose AsItem era)
  , EraPParams era
  ) =>
  Eq (AlonzoContextError era)

deriving instance
  ( Ord (TxCert era)
  , Ord (PlutusPurpose AsItem era)
  , EraPParams era
  ) =>
  Ord (AlonzoContextError era)

deriving instance
  ( Show (TxCert era)
  , Show (PlutusPurpose AsItem era)
  , EraPParams era
  ) =>
  Show (AlonzoContextError era)

instance
  ( Era era
  , NFData (TxCert era)
  , NFData (PlutusPurpose AsItem era)
  ) =>
  NFData (AlonzoContextError era)

instance
  (Era era, EncCBOR (TxCert era), EncCBOR (PlutusPurpose AsItem era)) =>
  EncCBOR (AlonzoContextError era)
  where
  encCBOR = \case
    TranslationLogicMissingInput txIn ->
      encode $ Sum (TranslationLogicMissingInput @era) 1 !> To txIn
    TimeTranslationPastHorizon err ->
      encode $ Sum (TimeTranslationPastHorizon @era) 7 !> To err
    CertificateNotSupported txCert ->
      encode $ Sum CertificateNotSupported 9 !> To txCert
    PlutusPurposeNotSupported purpose ->
      encode $ Sum PlutusPurposeNotSupported 10 !> To purpose
    ImpossibleContextError msg ->
      encode $ Sum ImpossibleContextError 11 !> To msg

instance
  ( Era era
  , DecCBOR (TxCert era)
  , DecCBOR (PlutusPurpose AsItem era)
  ) =>
  DecCBOR (AlonzoContextError era)
  where
  decCBOR = decode $ Summands "ContextError" $ \case
    1 -> SumD (TranslationLogicMissingInput @era) <! From
    7 -> SumD (TimeTranslationPastHorizon @era) <! From
    9 -> SumD (CertificateNotSupported @era) <! From
    10 -> SumD (PlutusPurposeNotSupported @era) <! From
    11 -> SumD (ImpossibleContextError @era) <! From
    n -> Invalid n

instance
  (ToJSON (TxCert era), ToJSON (PlutusPurpose AsItem era)) =>
  ToJSON (AlonzoContextError era)
  where
  toJSON = \case
    TranslationLogicMissingInput txin ->
      String $ "Transaction input does not exist in the UTxO: " <> txInToText txin
    TimeTranslationPastHorizon msg ->
      String $ "Time translation requested past the horizon: " <> msg
    CertificateNotSupported txCert ->
      kindObjectValue "CertificateNotSupported" ["certificate" .= toJSON txCert]
    PlutusPurposeNotSupported purpose ->
      kindObjectValue "PlutusPurposeNotSupported" ["purpose" .= toJSON purpose]
    ImpossibleContextError msg ->
      kindObjectValue "ImpossibleContextError" ["error" .= toJSON msg]

transLookupTxOut ::
  forall era.
  Inject (AlonzoContextError era) (ContextError era) =>
  UTxO era ->
  TxIn ->
  Either (ContextError era) (TxOut era)
transLookupTxOut (UTxO utxo) txIn =
  case Map.lookup txIn utxo of
    Nothing -> Left $ inject $ TranslationLogicMissingInput @era txIn
    Just txOut -> Right txOut

-- | Translate a validity interval to POSIX time
transValidityInterval ::
  forall proxy era.
  Inject (AlonzoContextError era) (ContextError era) =>
  proxy era ->
  EpochInfo (Either Text) ->
  SystemStart ->
  ValidityInterval ->
  Either (ContextError era) PV1.POSIXTimeRange
transValidityInterval _ epochInfo systemStart = \case
  ValidityInterval SNothing SNothing -> pure PV1.always
  ValidityInterval (SJust i) SNothing -> PV1.from <$> transSlotToPOSIXTime i
  ValidityInterval SNothing (SJust i) -> PV1.to <$> transSlotToPOSIXTime i
  ValidityInterval (SJust i) (SJust j) -> do
    t1 <- transSlotToPOSIXTime i
    t2 <- transSlotToPOSIXTime j
    pure $
      PV1.Interval
        (PV1.lowerBound t1)
        (PV1.strictUpperBound t2)
  where
    transSlotToPOSIXTime =
      left (inject . TimeTranslationPastHorizon @era)
        . slotToPOSIXTime epochInfo systemStart

-- | Translate a TxOut. Returns `Nothing` if a Byron address is present in the TxOut.
transTxOut ::
  (Value era ~ MaryValue, AlonzoEraTxOut era) => TxOut era -> Maybe PV1.TxOut
transTxOut txOut = do
  -- Minor optimization:
  -- We can check for Byron address without decompacting the address in the TxOut
  guard $ isNothing (txOut ^. bootAddrTxOutF)
  let val = txOut ^. valueTxOutL
      dataHash = txOut ^. dataHashTxOutL
  address <- transAddr (txOut ^. addrTxOutL)
  pure $ PV1.TxOut address (transValue val) (transDataHash <$> strictMaybeToMaybe dataHash)

transTxBodyId :: EraTxBody era => TxBody l era -> PV1.TxId
transTxBodyId txBody = PV1.TxId (transSafeHash (hashAnnotated @_ @EraIndependentTxBody txBody))

-- | Translate all `TxCert`s from within a `TxBody`
transTxBodyCerts ::
  (EraPlutusTxInfo l era, EraTxBody era, PV1.ToData (PlutusTxCert l)) =>
  proxy l ->
  ProtVer ->
  TxBody t era ->
  Either (ContextError era) (List (PlutusTxCert l))
transTxBodyCerts proxy pv txBody =
  List.fromSOP <$> mapM (toPlutusTxCert proxy pv) (F.toList (txBody ^. certsTxBodyL))

transWithdrawals :: Withdrawals -> Map.Map PV1.StakingCredential Integer
transWithdrawals (Withdrawals mp) = Map.foldlWithKey' accum Map.empty mp
  where
    accum ans accountAddress (Coin n) =
      Map.insert (PV1.StakingHash (transAccountAddress accountAddress)) n ans

-- | Translate all `Withdrawal`s from within a `TxBody`
transTxBodyWithdrawals :: EraTxBody era => TxBody t era -> [(PV1.StakingCredential, Integer)]
transTxBodyWithdrawals txBody = Map.toList (transWithdrawals (txBody ^. withdrawalsTxBodyL))

-- | Translate all required signers produced by `reqSignerHashesTxBodyL`s from within a
-- `TxBody`
transTxBodyReqSignerHashes :: AlonzoEraTxBody era => TxBody t era -> List PV1.PubKeyHash
transTxBodyReqSignerHashes txBody =
  List.fromSOP $ transKeyHash <$> Set.toList (txBody ^. reqSignerHashesTxBodyG)

-- | Translate all `TxDats`s from within `TxWits`
transTxWitsDatums :: AlonzoEraTxWits era => TxWits era -> [(PV1.DatumHash, PV1.Datum)]
transTxWitsDatums txWits = transDatums (txWits ^. datsTxWitsL)

transDatums :: TxDats era -> [(PV1.DatumHash, PV1.Datum)]
transDatums = fmap transDataPair . Map.toList . unTxDats

-- ==================================
-- translate Values

transPolicyID :: PolicyID -> PV1.CurrencySymbol
transPolicyID (PolicyID (ScriptHash x)) = PV1.CurrencySymbol (PV1.toBuiltin (hashToBytes x))

transAssetName :: AssetName -> PV1.TokenName
transAssetName = PV1.TokenName . PV1.toBuiltin . assetNameToByteString

-- | The 'PV1.Data' encoding of an @a@.
newtype Encoded a = Encoded PV1.Data

toEncoded :: PV1.ToData a => a -> Encoded a
toEncoded = Encoded . PV1.toData

-- | Same as 'toEncoded', except that the result is already evaluated.
toEncodedInteger :: Integer -> Encoded Integer
toEncodedInteger = Encoded . PV1.I

-- | The keys have to be distinct, same as for 'PV2.unsafeFromSOPList'.
toEncodedMap :: [(Encoded k, Encoded v)] -> Encoded (PV2.Map k v)
toEncodedMap = Encoded . PV1.Map . coerce

fromEncodedMap :: Encoded (PV2.Map k v) -> PV2.Map k v
fromEncodedMap (Encoded d) = PV1.unsafeFromBuiltinData (PV1.dataToBuiltinData d)

transMultiAsset :: MultiAsset -> PV1.Value
transMultiAsset = PV1.Value . fromEncodedMap . toEncodedMap . transPolicies

-- | Encode the assets of every policy, in the ascending order of policy ids.
transPolicies ::
  MultiAsset -> [(Encoded PV1.CurrencySymbol, Encoded (PV2.Map PV1.TokenName Integer))]
transPolicies (MultiAsset policies) =
  [ (toEncoded (transPolicyID policyId), toEncodedMap (Map.foldrWithKey' consAsset [] assets))
  | (policyId, assets) <- Map.toList policies
  ]
  where
    consAsset assetName amount rest =
      (toEncoded (transAssetName assetName), toEncodedInteger amount) : rest

-- | Hysterical raisins:
--
-- Previously transaction body contained a mint field with MaryValue instead of a
-- MultiAsset, which has changed since then to just MultiAsset (because minting ADA
-- makes no sense). However, if we don't preserve previous translation, scripts that
-- previously succeeded will fail.
transMintValue :: MultiAsset -> PV1.Value
transMintValue = transValue . MaryValue zero

-- | The ADA entry always comes first and is present even when it is zero.
transValue :: MaryValue -> PV1.Value
transValue ~(MaryValue (Coin c) multiAsset) =
  PV1.Value . fromEncodedMap . toEncodedMap $
    (toEncoded PV1.adaSymbol, toEncodedMap [(toEncoded PV1.adaToken, toEncodedInteger c)])
      : transPolicies multiAsset

-- =============================================
-- translate fields like TxCert, Withdrawals, and similar

transTxCert ::
  ( ShelleyEraTxCert era
  , AtMostEra "Babbage" era
  , Inject (AlonzoContextError era) (ContextError era)
  ) =>
  TxCert era -> Either (ContextError era) PV1.DCert
transTxCert = \case
  GenesisDelegTxCert {} -> Right PV1.DCertGenesis
  MirTxCert {} -> Right PV1.DCertMir
  txCert -> transTxCertCommon txCert

-- | Just like `transTxCert`, but do not translate certificates that were deprecated in Conway
transTxCertCommon ::
  ( ShelleyEraTxCert era
  , Inject (AlonzoContextError era) (ContextError era)
  ) =>
  TxCert era -> Either (ContextError era) PV1.DCert
transTxCertCommon = \case
  RegTxCert stakeCred ->
    Right $ PV1.DCertDelegRegKey (PV1.StakingHash (transCred stakeCred))
  UnRegTxCert stakeCred ->
    Right $ PV1.DCertDelegDeRegKey (PV1.StakingHash (transCred stakeCred))
  DelegStakeTxCert stakeCred keyHash ->
    Right $ PV1.DCertDelegDelegate (PV1.StakingHash (transCred stakeCred)) (transKeyHash keyHash)
  RegPoolTxCert (StakePoolParams {sppId, sppVrf}) ->
    Right $
      PV1.DCertPoolRegister
        (transKeyHash sppId)
        (PV1.PubKeyHash (PV1.toBuiltin (hashToBytes (unVRFVerKeyHash sppVrf))))
  RetirePoolTxCert poolId retireEpochNo ->
    Right $ PV1.DCertPoolRetire (transKeyHash poolId) (transEpochNo retireEpochNo)
  txCert -> Left $ inject $ CertificateNotSupported txCert

transPlutusPurpose ::
  forall l era proxy.
  ( PlutusTxCert l ~ PV1.DCert
  , EraPlutusTxInfo l era
  , Inject (AlonzoContextError era) (ContextError era)
  ) =>
  proxy l ->
  ProtVer ->
  PlutusPurpose AsIxItem era ->
  Either (ContextError era) PV1.ScriptPurpose
transPlutusPurpose proxy pv = \case
  SpendingPurpose (AsIxItem _ txIn) -> pure $ PV1.Spending (transTxIn txIn)
  MintingPurpose (AsIxItem _ policyId) -> pure $ PV1.Minting (transPolicyID policyId)
  CertifyingPurpose (AsIxItem _ txCert) -> PV1.Certifying <$> toPlutusTxCert proxy pv txCert
  WithdrawingPurpose (AsIxItem _ accountAddress) ->
    pure $ PV1.Rewarding (PV1.StakingHash (transAccountAddress accountAddress))
  purpose -> Left $ inject $ PlutusPurposeNotSupported @era $ hoistPlutusPurpose toAsItem purpose

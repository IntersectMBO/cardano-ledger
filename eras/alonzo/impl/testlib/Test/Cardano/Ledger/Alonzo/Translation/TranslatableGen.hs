{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Test.Cardano.Ledger.Alonzo.Translation.TranslatableGen (
  TranslatableGen (..),
  translationInstances,
  epochInfo,
  toVersionedTxInfo,
  systemStart,
  mkPlutusTxInfo,
) where

import Cardano.Ledger.Alonzo (AlonzoEra)
import Cardano.Ledger.Alonzo.Plutus.Context (
  EraPlutusContext,
  EraPlutusTxInfo (..),
  LedgerLevelTxInfo (..),
  LedgerTxInfo (..),
  PlutusTxInfo,
  SupportedLanguage (..),
  toPlutusTxInfoForPurpose,
 )
import Cardano.Ledger.Alonzo.Scripts (AsIx, PlutusPurpose, hoistPlutusPurpose, toAsPurpose)
import Cardano.Ledger.Alonzo.TxWits (Redeemers)
import Cardano.Ledger.Alonzo.UTxO (AlonzoScriptsNeeded)
import Cardano.Ledger.BaseTypes (ProtVer (ProtVer))
import Cardano.Ledger.Core
import Cardano.Ledger.Plutus.Language (SLanguage (..))
import Cardano.Ledger.State (EraUTxO (..), UTxO (..))
import Cardano.Slotting.EpochInfo (EpochInfo, fixedEpochInfo)
import Cardano.Slotting.Slot (EpochSize (..))
import Cardano.Slotting.Time (SystemStart (..), mkSlotLength)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Lens.Micro ((^.))
import Test.Cardano.Ledger.Alonzo.Arbitrary ()
import Test.Cardano.Ledger.Alonzo.Era (mkTestLedgerTxInfo)
import Test.Cardano.Ledger.Alonzo.Translation.TranslationInstance (
  TranslationInstance (..),
  VersionedTxInfo (..),
 )
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Plutus (viaBuiltinData)

class
  ( EraUTxO era
  , EraPlutusContext era
  , ScriptsNeeded era ~ AlonzoScriptsNeeded era
  , Arbitrary (Script era)
  , Arbitrary (PlutusPurpose AsIx era)
  ) =>
  TranslatableGen era
  where
  tgRedeemers :: Gen (Redeemers era)
  tgTx :: SupportedLanguage era -> Gen (Tx TopTx era)
  tgUtxo :: SupportedLanguage era -> Tx TopTx era -> Gen (UTxO era)

instance TranslatableGen AlonzoEra where
  tgRedeemers = arbitrary
  tgTx _ = arbitrary
  tgUtxo _ tx = do
    let ins = tx ^. bodyTxL ^. inputsTxBodyL
    outs <- vectorOf (length ins) (arbitrary :: Gen (TxOut AlonzoEra))
    pure $ UTxO (Map.fromList $ Set.toList ins `zip` outs)

translationInstances ::
  TranslatableGen era =>
  Int ->
  Int ->
  [TranslationInstance era]
translationInstances size seed =
  runGen seed 30 $ vectorOf size genTranslationInstance

toVersionedTxInfo :: SLanguage l -> PlutusTxInfo l -> VersionedTxInfo
toVersionedTxInfo slang txInfo =
  case slang of
    SPlutusV1 -> TxInfoPV1 (viaBuiltinData txInfo)
    SPlutusV2 -> TxInfoPV2 (viaBuiltinData txInfo)
    SPlutusV3 -> TxInfoPV3 (viaBuiltinData txInfo)
    SPlutusV4 -> TxInfoPV4 (viaBuiltinData txInfo)

genTranslationInstance ::
  forall era.
  TranslatableGen era =>
  Gen (TranslationInstance era)
genTranslationInstance = do
  version <- choose (eraProtVerLow @era, eraProtVerHigh @era)
  protVer <- ProtVer version <$> arbitrary
  supportedLanguage :: SupportedLanguage era <- arbitrary
  tx <- tgTx supportedLanguage
  utxo <- tgUtxo supportedLanguage tx
  let lti = mkTestLedgerTxInfo protVer epochInfo systemStart utxo tx $ LedgerTopTxInfo mempty
  plutusPurpose <- arbitrary
  pure $ case supportedLanguage of
    SupportedLanguage slang ->
      let
        txInfo = mkPlutusTxInfo slang lti plutusPurpose
       in
        TranslationInstance
          { tiProtVer = protVer
          , tiLanguage = supportedLanguage
          , tiUtxo = utxo
          , tiTx = tx
          , tiPlutusPurpose = plutusPurpose
          , tiResult = toVersionedTxInfo slang txInfo
          }

mkPlutusTxInfo ::
  (HasCallStack, EraPlutusTxInfo l era) =>
  SLanguage l -> LedgerTxInfo level era -> PlutusPurpose AsIx era -> PlutusTxInfo l
mkPlutusTxInfo slang lti plutusPurpose =
  either (error . show) id $
    toPlutusTxInfoForPurpose slang lti (hoistPlutusPurpose toAsPurpose plutusPurpose)

epochInfo :: EpochInfo (Either a)
epochInfo = fixedEpochInfo (EpochSize 100) (mkSlotLength 1)

systemStart :: SystemStart
systemStart = SystemStart $ posixSecondsToUTCTime 1684445839000 -- 18/05/2023

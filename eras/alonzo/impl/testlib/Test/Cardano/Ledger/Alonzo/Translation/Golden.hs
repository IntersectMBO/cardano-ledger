{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Alonzo.Translation.Golden (
  generateGoldenFile,
  assertTranslationResultsMatchGolden,
) where

import Cardano.Ledger.Alonzo.Plutus.Context (LedgerLevelTxInfo (..), SupportedLanguage (..))
import Cardano.Ledger.Binary
import Cardano.Ledger.Core
import Cardano.Ledger.MempoolTx (MempoolTx)
import Control.Exception (throwIO)
import qualified Data.ByteString.Lazy as BSL
import PlutusLedgerApi.Common (ToData (toBuiltinData))
import Test.Cardano.Ledger.Alonzo.Binary.Annotator ()
import Test.Cardano.Ledger.Alonzo.Era (mkTestLedgerTxInfo)
import Test.Cardano.Ledger.Alonzo.Translation.TranslatableGen (
  TranslatableGen (..),
  epochInfo,
  mkPlutusTxInfo,
  systemStart,
  toVersionedTxInfo,
  translationInstances,
 )
import Test.Cardano.Ledger.Alonzo.Translation.TranslationInstance (
  TranslationInstance (..),
  deserializeTranslationInstances,
 )
import Test.Cardano.Ledger.Common
import Test.HUnit (Assertion, assertEqual)

-- | Generates arguments for `ExtendedUTxO.txInfo`, applies them to it
-- and serializes both arguments and result to golden/translations.cbor file
generateGoldenFile ::
  forall era.
  (TranslatableGen era, EncCBOR (MempoolTx era)) =>
  FilePath ->
  IO ()
generateGoldenFile file = do
  putStrLn $ "Generating golden file for TxInfo: " <> file
  let instances = translationInstances @era 100 100000 -- 100 instances with an arbitrary seed
  let cbor = serialize (eraProtVerHigh @era) instances
  BSL.writeFile file cbor

assertTranslationResultsMatchGolden ::
  forall era.
  ( TranslatableGen era
  , DecCBOR (MempoolTx era)
  , HasCallStack
  ) =>
  IO FilePath ->
  Assertion
assertTranslationResultsMatchGolden file = do
  bs <- file >>= BSL.readFile
  instances <- either throwIO pure (deserializeTranslationInstances @era bs)
  mapM_ assertTranslationComparison instances

assertTranslationComparison ::
  forall era.
  ( TranslatableGen era
  , HasCallStack
  ) =>
  TranslationInstance era ->
  Assertion
assertTranslationComparison (TranslationInstance protVer supportedLanguage utxo tx plutusPurpose expected) =
  case supportedLanguage of
    SupportedLanguage slang -> do
      let actual = mkPlutusTxInfo slang lti plutusPurpose
      assertEqual errorMessage expected (toVersionedTxInfo slang actual)
      -- Compare also through BuiltinData in order to make sure:
      -- - order of keys in Maps didn't get messed up.
      -- - ToData instances on Plutus side didn't change.
      assertEqual errorMessage (toBuiltinData expected) (toBuiltinData actual)
  where
    lti = mkTestLedgerTxInfo protVer epochInfo systemStart utxo tx $ LedgerTopTxInfo mempty
    errorMessage =
      unlines
        [ "Unexpected TxInfo with arguments: "
        , " ProtVer: " <> show protVer
        , " Language: " <> show supportedLanguage
        , " UTxO: " <> show utxo
        , " Tx: " <> show tx
        , " PlutusPurpose: " <> show plutusPurpose
        ]

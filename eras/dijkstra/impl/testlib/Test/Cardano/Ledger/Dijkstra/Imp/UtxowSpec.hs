{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Cardano.Ledger.Dijkstra.Imp.UtxowSpec (spec) where

import Cardano.Base.Typeable (Typeable)
import Cardano.Ledger.Alonzo.Plutus.Context (CollectError (..))
import Cardano.Ledger.Alonzo.Plutus.Evaluate (
  TransactionScriptFailure (ContextError, RedeemerPointsToUnknownScriptHash),
  evalStAnnTxExUnits,
 )
import qualified Cardano.Ledger.Alonzo.Rules as Alonzo
import Cardano.Ledger.Alonzo.Scripts (eraLanguages)
import Cardano.Ledger.Alonzo.TxWits (hashDataTxWitsL, unRedeemersL)
import Cardano.Ledger.BaseTypes (
  Globals (..),
  Inject (..),
  Mismatch (..),
  StrictMaybe (..),
  strictMaybeToMaybe,
 )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway.Rules (ConwayUtxosPredFailure (..))
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Core
import Cardano.Ledger.Credential
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Rules (
  DijkstraSubUtxowPredFailure (..),
  DijkstraUtxowPredFailure (..),
 )
import Cardano.Ledger.Dijkstra.Scripts
import Cardano.Ledger.Dijkstra.TxInfo (DijkstraContextError (..))
import Cardano.Ledger.Dijkstra.UTxO (DijkstraEraUTxO (..))
import Cardano.Ledger.Plutus (
  Data (..),
  ExUnits (..),
  Language (..),
  OrdExUnits (..),
  Plutus,
  PlutusLanguage,
  hashData,
  hashPlutusScript,
  withSLanguage,
 )
import Cardano.Ledger.Shelley.API.Mempool (ApplyTx (mkStAnnTx))
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.Shelley.Scripts
import Cardano.Ledger.TxIn (TxIn)
import Control.Monad.Reader (asks)
import qualified Data.Map.Merge.Strict as Map
import qualified Data.Map.Strict as Map
import qualified Data.OMap.Strict as OMap
import qualified Data.Set as Set
import qualified Data.Set.NonEmpty as NES
import Lens.Micro
import Lens.Micro.Mtl (use)
import qualified PlutusLedgerApi.Common as P
import Test.Cardano.Ledger.Alonzo.Arbitrary (alwaysSucceeds)
import Test.Cardano.Ledger.Core.Utils (txInAt)
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Plutus.Examples (
  alwaysFailsNoDatum,
  alwaysFailsWithDatum,
  alwaysSucceedsNoDatum,
  alwaysSucceedsWithDatum,
  purposeIsWellformedNoDatum,
 )

spec ::
  forall era.
  DijkstraEraImp era =>
  SpecWith (ImpInit (LedgerSpec era))
spec = describe "UTXOW" $ do
  describe "RequireGuard native scripts" $ do
    it "Spending inputs locked by script requiring a keyhash guard" $ do
      guardKeyHash <- KeyHashObj <$> freshKeyHash
      scriptHash <- impAddNativeScript (RequireGuard guardKeyHash)
      txIn <- produceScript scriptHash
      let tx :: forall l. Typeable l => Tx l era
          tx = mkBasicTx (mkBasicTxBody & inputsTxBodyL .~ [txIn])
      submitFailingTx
        tx
        [injectFailure $ Conway.ScriptWitnessNotValidatingUTXOW $ NES.singleton scriptHash]
      submitAnyTx_ $ tx & bodyTxL . guardsTxBodyL .~ [guardKeyHash]

    it "A native script required as guard needs to be witnessed " $ do
      let guardScript = RequireAllOf []
      let guardScriptHash = hashScript @era $ fromNativeScript guardScript
      scriptHash <- impAddNativeScript $ RequireGuard (ScriptHashObj guardScriptHash)
      txIn <- produceScript scriptHash
      let tx :: forall l. Typeable l => Tx l era
          tx = mkBasicTx (mkBasicTxBody & inputsTxBodyL .~ [txIn])
      submitFailingTx
        tx
        [injectFailure $ Conway.ScriptWitnessNotValidatingUTXOW $ NES.singleton scriptHash]

      let txWithGuards :: forall l. Typeable l => Tx l era
          txWithGuards = tx & bodyTxL . guardsTxBodyL .~ [ScriptHashObj guardScriptHash]
      submitFailingTx
        txWithGuards
        [injectFailure $ Conway.MissingScriptWitnessesUTXOW $ NES.singleton guardScriptHash]
      submitAnyTx_ $ txWithGuards & witsTxL . hashScriptTxWitsL .~ [fromNativeScript guardScript]

    it "A failing native script required as guard results in a predicate failure" $ do
      let guardScriptFailing = RequireAnyOf []
      let guardScriptHash = hashScript @era $ fromNativeScript guardScriptFailing
      scriptHash <- impAddNativeScript $ RequireGuard (ScriptHashObj guardScriptHash)
      expectedDeposit <- getsNES $ nesEsL . curPParamsEpochStateL . ppKeyDepositL
      let tx =
            mkBasicTx mkBasicTxBody
              & bodyTxL . certsTxBodyL .~ [RegDepositTxCert (ScriptHashObj scriptHash) expectedDeposit]
              & bodyTxL . guardsTxBodyL .~ [ScriptHashObj guardScriptHash]
              & witsTxL . hashScriptTxWitsL .~ [fromNativeScript guardScriptFailing]
      submitFailingTx
        tx
        [injectFailure $ Conway.ScriptWitnessNotValidatingUTXOW $ NES.singleton guardScriptHash]

    it "A redundant guard is ignored" $ do
      guardKeyHash <- KeyHashObj <$> freshKeyHash
      submitAnyTx_ $
        mkBasicTx mkBasicTxBody
          & bodyTxL . guardsTxBodyL .~ [guardKeyHash]

    it "Nested RequiredGuard scripts" $ do
      guardKeyHash <- KeyHashObj <$> freshKeyHash
      let guardScript = RequireGuard guardKeyHash
      let guardScriptHash = hashScript @era $ fromNativeScript guardScript
      scriptHash <- impAddNativeScript $ RequireGuard (ScriptHashObj guardScriptHash)
      txIn <- produceScript scriptHash
      let tx :: forall l. Typeable l => Tx l era
          tx = mkBasicTx (mkBasicTxBody & inputsTxBodyL .~ [txIn])
      submitFailingTx
        tx
        [injectFailure $ Conway.ScriptWitnessNotValidatingUTXOW $ NES.singleton scriptHash]
      submitAnyTx_ $
        tx
          & bodyTxL . guardsTxBodyL .~ [ScriptHashObj guardScriptHash, guardKeyHash]
          & witsTxL . hashScriptTxWitsL .~ [fromNativeScript guardScript]

  describe "Required top-level guards" $ do
    describe "MissingRequiredGuards" $ do
      it "A top-level required guard absent from the guards set is a predicate failure" $ do
        guardKeyHash <- KeyHashObj <$> freshKeyHash
        let tx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . requiredTopLevelGuardsTxBodyL .~ [(guardKeyHash, SNothing)]
        submitFailingTx
          tx
          [injectFailure $ MissingRequiredGuards $ NES.singleton guardKeyHash]
        -- TODO: Switch to `submitAnyTx_` once the wrapping top-level transaction in
        -- `dijkstraTopTxFromAnyLevel` includes the required top-level guards of the sub-transaction
        submitTx_ $ tx & bodyTxL . guardsTxBodyL .~ [guardKeyHash]

      it "A guard required by a sub-transaction must be present in the top-level guards" $ do
        guardKeyHash <- KeyHashObj <$> freshKeyHash
        let subTx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . requiredTopLevelGuardsTxBodyL .~ [(guardKeyHash, SNothing)]
            tx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . subTransactionsTxBodyL .~ OMap.singleton subTx
        submitFailingTx
          tx
          [injectFailure (MissingRequiredGuards (NES.singleton guardKeyHash))]

    describe "MalformedGuardDatums" $ do
      it "A key-hash guard carrying a datum is a predicate failure" $ do
        guardKeyHash <- KeyHashObj <$> freshKeyHash
        datum <- arbitrary @(Data era)
        let tx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . guardsTxBodyL .~ [guardKeyHash]
                & bodyTxL . requiredTopLevelGuardsTxBodyL .~ [(guardKeyHash, SJust datum)]
        submitFailingTx
          tx
          [injectFailure $ MalformedGuardDatums $ NES.singleton guardKeyHash]
        -- TODO: Switch to `submitAnyTx_` once the wrapping top-level transaction in
        -- `dijkstraTopTxFromAnyLevel` includes the required top-level guards of the sub-transaction
        submitTx_ $ tx & bodyTxL . requiredTopLevelGuardsTxBodyL .~ [(guardKeyHash, SNothing)]

      it "A native-script guard carrying a datum is a predicate failure" $ do
        datum <- arbitrary @(Data era)
        let guardScript = RequireAllOf []
            guardScriptHash = hashScript @era $ fromNativeScript guardScript
            guardCred = ScriptHashObj guardScriptHash
            tx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . guardsTxBodyL .~ [guardCred]
                & witsTxL . hashScriptTxWitsL .~ [fromNativeScript guardScript]
                & bodyTxL . requiredTopLevelGuardsTxBodyL .~ [(guardCred, SJust datum)]
        submitFailingTx
          tx
          [injectFailure $ MalformedGuardDatums $ NES.singleton guardCred]
        -- TODO: Switch to `submitAnyTx_` once the wrapping top-level transaction in
        -- `dijkstraTopTxFromAnyLevel` includes the required top-level guards of the sub-transaction
        submitTx_ $ tx & bodyTxL . requiredTopLevelGuardsTxBodyL .~ [(guardCred, SNothing)]

      it "A Plutus-script guard's datum presence is validated" $ do
        datum <- arbitrary @(Data era)
        let guardScript = alwaysSucceeds @'PlutusV3 3
            guardCred = ScriptHashObj (hashScript @era guardScript)
            malformed = injectFailure (MalformedGuardDatums (NES.singleton guardCred))
            mkTx mDatum =
              mkBasicTx mkBasicTxBody
                & bodyTxL . guardsTxBodyL .~ [guardCred]
                & witsTxL . hashScriptTxWitsL .~ [guardScript]
                & bodyTxL . requiredTopLevelGuardsTxBodyL .~ [(guardCred, mDatum)]
            -- TODO replace with `submitFailingTx` once we have fixup support for plutus scripts
            hasMalformed tx = do
              result <- trySubmitTx tx
              pure $ case result of
                Left (predFailures, _) -> malformed `elem` predFailures
                Right _ -> False
        hasMalformed (mkTx SNothing) `shouldReturn` True
        hasMalformed (mkTx (SJust datum)) `shouldReturn` False

  describe "SupplementalDatums" $ do
    let datum = Data @era $ P.I 30
        datumHash = hashData datum

    it "Datum of a sub-transaction output" $ do
      addr <- freshKeyAddr_
      submitTx_ $
        mkTopTxWithSubTxs
          [ mkBasicTx $
              mkBasicTxBody
                & outputsTxBodyL .~ [mkBasicTxOut addr mempty & dataHashTxOutL .~ SJust datumHash]
          ]
          & witsTxL . hashDataTxWitsL .~ [datum]

    it "Datum of a sub-transaction reference input spent by another sub-transaction" $ do
      txIn <- produceDatumHashOutput datumHash
      submitTx_ $
        mkTopTxWithSubTxs
          [ mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]
          , mkBasicTx $ mkBasicTxBody & referenceInputsTxBodyL .~ [txIn]
          ]
          & witsTxL . hashDataTxWitsL .~ [datum]

    it "NotAllowedSupplementalDatums reports only the datum unrelated to the batch" $ do
      addr <- freshKeyAddr_
      let secondDatum = Data @era $ P.I 32
          secondDatumHash = hashData secondDatum
          referencedDatum = Data @era $ P.I 33
          referencedDatumHash = hashData referencedDatum
          extraDatum = Data @era $ P.I 31
          extraDatumHash = hashData extraDatum
          outputSubTx outputDatumHash =
            mkBasicTx $
              mkBasicTxBody
                & outputsTxBodyL
                  .~ [mkBasicTxOut addr mempty & dataHashTxOutL .~ SJust outputDatumHash]
      txIn <- produceDatumHashOutput referencedDatumHash
      let tx =
            mkTopTxWithSubTxs
              [ outputSubTx datumHash
              , outputSubTx secondDatumHash
              , mkBasicTx $ mkBasicTxBody & referenceInputsTxBodyL .~ [txIn]
              ]
              & witsTxL . hashDataTxWitsL .~ [datum, secondDatum, referencedDatum, extraDatum]
      submitFailingTx
        tx
        [ injectFailure $
            NotAllowedSupplementalDatums
              (NES.singleton extraDatumHash)
              [datumHash, secondDatumHash, referencedDatumHash]
        ]

    it "NotAllowedSupplementalDatums reports only the datums of the sub-transactions, in legacy mode" $ do
      addr <- freshKeyAddr_
      let topLevelDatum = Data @era $ P.I 31
          topLevelDatumHash = hashData topLevelDatum
          referencedDatum = Data @era $ P.I 33
          referencedDatumHash = hashData referencedDatum
      txIn <- produceDatumHashOutput referencedDatumHash
      tx <-
        switchTxToLegacyMode $
          mkTopTxWithSubTxs
            [ mkBasicTx $
                mkBasicTxBody
                  & outputsTxBodyL .~ [mkBasicTxOut addr mempty & dataHashTxOutL .~ SJust datumHash]
            , mkBasicTx $ mkBasicTxBody & referenceInputsTxBodyL .~ [txIn]
            ]
            & bodyTxL . outputsTxBodyL
              .~ [mkBasicTxOut addr mempty & dataHashTxOutL .~ SJust topLevelDatumHash]
            & witsTxL . hashDataTxWitsL .~ [datum, topLevelDatum, referencedDatum]
      submitFailingTx
        tx
        [ injectFailure $
            NotAllowedSupplementalDatums
              (NES.singleton datumHash <> NES.singleton referencedDatumHash)
              [topLevelDatumHash]
        ]

    it "NotAllowedSupplementalDatums for the datum of an input spent by a sub-transaction" $ do
      txIn <- produceDatumHashOutput datumHash
      let tx =
            mkTopTxWithSubTxs [mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]]
              & witsTxL . hashDataTxWitsL .~ [datum]
      submitFailingTx tx [injectFailure $ NotAllowedSupplementalDatums (NES.singleton datumHash) []]

  describe "Reference scripts in outputs (CIP-0172)" $ do
    -- Scripts are not registered with `impAddNativeScript`, otherwise the fixup would also add
    -- them as witnesses to the transaction that does not have the providing output.
    let script = fromNativeScript @era $ RequireAllOf []
        scriptHash = hashScript script
        failingScript = fromNativeScript @era $ RequireAnyOf []
        failingScriptHash = hashScript failingScript
        mkRefScriptTxOut refScript addr =
          mkBasicTxOut addr mempty & referenceScriptTxOutL .~ SJust refScript

    it "A transaction can use a script from its own output" $ do
      txIn <- produceScript scriptHash
      addr <- freshKeyAddr_
      let tx :: forall l. Typeable l => Tx l era
          tx = mkBasicTx (mkBasicTxBody & inputsTxBodyL .~ [txIn])
      submitFailingTx
        tx
        [injectFailure $ Conway.MissingScriptWitnessesUTXOW $ NES.singleton scriptHash]
      submitAnyTx_ $ tx & bodyTxL . outputsTxBodyL .~ [mkRefScriptTxOut script addr]

    it "A top-level transaction can use a script from a sub-transaction output" $ do
      txIn <- produceScript scriptHash
      addr <- freshKeyAddr_
      submitTx_ $
        mkTopTxWithSubTxs
          [mkBasicTx $ mkBasicTxBody & outputsTxBodyL .~ [mkRefScriptTxOut script addr]]
          & bodyTxL . inputsTxBodyL .~ [txIn]

    it "A sub-transaction can use a script from a top-level transaction output" $ do
      txIn <- produceScript scriptHash
      addr <- freshKeyAddr_
      submitTx_ $
        mkTopTxWithSubTxs [mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]]
          & bodyTxL . outputsTxBodyL .~ [mkRefScriptTxOut script addr]

    it
      "A sub-transaction can use a script from an output of a later sub-transaction"
      $ do
        txIn <- produceScript scriptHash
        addr <- freshKeyAddr_
        submitTx_ $
          mkTopTxWithSubTxs
            [ mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]
            , mkBasicTx $ mkBasicTxBody & outputsTxBodyL .~ [mkRefScriptTxOut script addr]
            ]

    it
      "A sub-transaction can use a script from an output of a previous sub-transaction"
      $ do
        txIn <- produceScript scriptHash
        addr <- freshKeyAddr_
        submitTx_ $
          mkTopTxWithSubTxs
            [ mkBasicTx $ mkBasicTxBody & outputsTxBodyL .~ [mkRefScriptTxOut script addr]
            , mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]
            ]

    it "A script from an output can also be provided by a reference input" $ do
      txIn <- produceScript scriptHash
      addr <- freshKeyAddr_
      refTx <-
        submitTx $
          mkBasicTx mkBasicTxBody & bodyTxL . outputsTxBodyL .~ [mkRefScriptTxOut script addr]
      submitTx_ $
        mkBasicTx mkBasicTxBody
          & bodyTxL . inputsTxBodyL .~ [txIn]
          & bodyTxL . referenceInputsTxBodyL .~ [txInAt 0 refTx]
          & bodyTxL . outputsTxBodyL .~ [mkRefScriptTxOut script addr]

    -- The spec does not model the collateral return output yet
    -- https://github.com/IntersectMBO/formal-ledger-specifications/issues/724
    -- TODO: Re-enable after issues are resolved, by removing this override
    disableInConformanceIt "A transaction can use a script from its collateral return output" $ do
      txIn <- produceScript scriptHash
      addr <- freshKeyAddrNoPtr_
      submitTx_ $
        mkBasicTx mkBasicTxBody
          & bodyTxL . inputsTxBodyL .~ [txIn]
          & bodyTxL . collateralReturnTxBodyL .~ SJust (mkRefScriptTxOut script addr)

    describe "ExtraneousScriptWitnessesUTXOW for a script provided by an output" $ do
      it "witnessed by the top-level transaction" $ do
        txIn <- produceScript scriptHash
        addr <- freshKeyAddr_
        let tx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . inputsTxBodyL .~ [txIn]
                & bodyTxL . outputsTxBodyL .~ [mkRefScriptTxOut script addr]
                & witsTxL . hashScriptTxWitsL .~ [script]
        submitFailingTx
          tx
          [injectFailure $ Conway.ExtraneousScriptWitnessesUTXOW $ NES.singleton scriptHash]

      it "witnessed by a sub-transaction" $ do
        txIn <- produceScript scriptHash
        addr <- freshKeyAddr_
        let tx =
              mkTopTxWithSubTxs
                [ mkBasicTx (mkBasicTxBody & inputsTxBodyL .~ [txIn])
                    & witsTxL . hashScriptTxWitsL .~ [script]
                ]
                & bodyTxL . outputsTxBodyL .~ [mkRefScriptTxOut script addr]
        submitFailingTx
          tx
          [injectFailure $ Conway.ExtraneousScriptWitnessesUTXOW $ NES.singleton scriptHash]

    describe "A failing native script provided by an output is validated" $ do
      it "ScriptWitnessNotValidatingUTXOW" $ do
        txIn <- produceScript failingScriptHash
        addr <- freshKeyAddr_
        let tx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . inputsTxBodyL .~ [txIn]
                & bodyTxL . outputsTxBodyL .~ [mkRefScriptTxOut failingScript addr]
        submitFailingTx
          tx
          [injectFailure $ Conway.ScriptWitnessNotValidatingUTXOW $ NES.singleton failingScriptHash]

      it "SubScriptWitnessNotValidatingUTXOW" $ do
        txIn <- produceScript failingScriptHash
        addr <- freshKeyAddr_
        let tx =
              mkTopTxWithSubTxs [mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]]
                & bodyTxL . outputsTxBodyL .~ [mkRefScriptTxOut failingScript addr]
        submitFailingTx
          tx
          [ injectFailure . SubScriptWitnessNotValidatingUTXOW @era $
              NES.singleton failingScriptHash
          ]

    -- A top-level transaction that runs a script older than PlutusV4 is processed in legacy mode
    forM_ (eraLanguages @era) $ \lang ->
      withSLanguage lang $ \slang ->
        describe (show lang) $ do
          let plutus = alwaysSucceedsWithDatum slang
              -- An input locked by the script and an output that provides the script
              produceWithRefScriptTxOut plutusScript = do
                refScript <- fromPlutusScript <$> mkPlutusScript plutusScript
                txIn <- produceScript $ hashPlutusScript plutusScript
                addr <- freshKeyAddrNoPtr_
                pure (txIn, mkRefScriptTxOut refScript addr)

          it "A transaction can use a script from its own output" $ do
            (txIn, refScriptTxOut) <- produceWithRefScriptTxOut plutus
            submitTx_ $
              mkBasicTx mkBasicTxBody
                & bodyTxL . inputsTxBodyL .~ [txIn]
                & bodyTxL . outputsTxBodyL .~ [refScriptTxOut]

          it
            "A top-level transaction can use a script from a sub-transaction output"
            $ do
              (txIn, refScriptTxOut) <- produceWithRefScriptTxOut plutus
              submitTx_ $
                mkTopTxWithSubTxs [mkBasicTx $ mkBasicTxBody & outputsTxBodyL .~ [refScriptTxOut]]
                  & bodyTxL . inputsTxBodyL .~ [txIn]

          -- The spec does not model the collateral return output yet
          -- https://github.com/IntersectMBO/formal-ledger-specifications/issues/724
          -- TODO: Re-enable after issues are resolved, by removing this override
          disableInConformanceIt "A transaction can use a script from its collateral return output" $ do
            (txIn, refScriptTxOut) <- produceWithRefScriptTxOut plutus
            submitTx_ $
              mkBasicTx mkBasicTxBody
                & bodyTxL . inputsTxBodyL .~ [txIn]
                & bodyTxL . collateralReturnTxBodyL .~ SJust refScriptTxOut

          it "A failing script provided by an output is evaluated" $ do
            (txIn, refScriptTxOut) <- produceWithRefScriptTxOut $ alwaysFailsWithDatum slang
            submitPhase2Invalid_ $
              mkBasicTx mkBasicTxBody
                & bodyTxL . inputsTxBodyL .~ [txIn]
                & bodyTxL . outputsTxBodyL .~ [refScriptTxOut]

          -- Sub-transactions can only run scripts from PlutusV4 onwards
          when (lang >= PlutusV4) $ do
            -- The fixup of a sub-transaction does not see the scripts that the rest of the batch
            -- provides, so it adds the script as a witness, which the output makes extraneous
            let withoutSubTxScriptWits =
                  withPostFixupSubTxs $ pure . (witsTxL . scriptTxWitsL .~ mempty)

            it
              "A sub-transaction can use a script from a top-level transaction output"
              $ do
                (txIn, refScriptTxOut) <- produceWithRefScriptTxOut plutus
                withoutSubTxScriptWits . submitTx_ $
                  mkTopTxWithSubTxs [mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]]
                    & bodyTxL . outputsTxBodyL .~ [refScriptTxOut]

            it
              "A sub-transaction can use a script from an output of a later sub-transaction"
              $ do
                (txIn, refScriptTxOut) <- produceWithRefScriptTxOut plutus
                withoutSubTxScriptWits . submitTx_ $
                  mkTopTxWithSubTxs
                    [ mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]
                    , mkBasicTx $ mkBasicTxBody & outputsTxBodyL .~ [refScriptTxOut]
                    ]

            it
              "A sub-transaction can use a script from an output of a previous sub-transaction"
              $ do
                (txIn, refScriptTxOut) <- produceWithRefScriptTxOut plutus
                withoutSubTxScriptWits . submitTx_ $
                  mkTopTxWithSubTxs
                    [ mkBasicTx $ mkBasicTxBody & outputsTxBodyL .~ [refScriptTxOut]
                    , mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]
                    ]

  describe "PlutusV4" $ do
    forM_ [l | l <- eraLanguages @era, l >= PlutusV4] $ \lang ->
      withSLanguage lang $ \slang -> do
        it "Extra redeemer for a key-locked certificate fails" $ do
          let plutus = alwaysSucceedsNoDatum slang
          script <- fromPlutusScript <$> mkPlutusScript plutus
          refAddr <- freshKeyAddrNoPtr_
          txInitial <-
            impAnn "Sumbitting initial TX"
              . submitTx
              $ mkBasicTx mkBasicTxBody
                & bodyTxL . outputsTxBodyL
                  .~ [ mkBasicTxOut (mkAddr (hashPlutusScript plutus) StakeRefNull) mempty
                     , mkBasicTxOut refAddr mempty & referenceScriptTxOutL .~ SJust script
                     ]
          stakeCred <- KeyHashObj <$> freshKeyHash
          deposit <- getsNES $ nesEsL . curPParamsEpochStateL . ppKeyDepositL
          redeemerData <- arbitrary @(Data era)
          let prp = mkCertifyingPurpose $ AsIx 0
              tx :: forall l. Typeable l => Tx l era
              tx =
                mkBasicTx mkBasicTxBody
                  & bodyTxL . inputsTxBodyL .~ [txInAt 0 txInitial]
                  & bodyTxL . referenceInputsTxBodyL .~ [txInAt 1 txInitial]
                  & bodyTxL . certsTxBodyL .~ [RegDepositTxCert stakeCred deposit]
          -- The extra redeemer resolves to an existing item that is not script-locked. UTXOW
          -- reports it as ExtraRedeemers and, unlike earlier Plutus versions, PlutusV4 TxInfo
          -- translation also fails with ScriptHashNotFoundForPurpose.
          submitFailingTx
            (tx & witsTxL . rdmrsTxWitsL . unRedeemersL %~ Map.insert prp (redeemerData, ExUnits 0 0))
            [ injectFailure $ Alonzo.ExtraRedeemers [prp]
            , injectFailure $
                CollectErrors
                  [ BadTranslation . inject $ ScriptHashNotFoundForPurpose prp
                  ]
            ]
          submitAnyTx_ tx

  describe "ExUnits" $
    forM_ (filter (>= PlutusV4) $ eraLanguages @era) $ \lang ->
      describe (show lang) $ withSLanguage lang $ \slang -> do
        it "Attempt to calculate ExUnits with an invalid tx" $ do
          txIn <- produceScript . hashPlutusScript $ alwaysSucceedsWithDatum slang
          txFixed <- (mkBasicTx (mkBasicTxBody & inputsTxBodyL .~ [txIn]) &) =<< asks iteFixup
          logToExpr txFixed

          let txBody = txFixed ^. bodyTxL
          goodPurpose <-
            expectJust . strictMaybeToMaybe . redeemerPointer txBody $ mkSpendingPurpose (AsItem txIn)
          -- Point the extra redeemer at the fee input, which is not locked by a script
          feeTxIn <- expectJust . Set.lookupMin . Set.delete txIn $ txBody ^. inputsTxBodyL
          badPurpose <-
            expectJust . strictMaybeToMaybe . redeemerPointer txBody $ mkSpendingPurpose (AsItem feeTxIn)
          redeemerData <- arbitrary @(Data era)
          let txBorked =
                txFixed
                  & witsTxL . rdmrsTxWitsL . unRedeemersL
                    %~ Map.insert badPurpose (redeemerData, ExUnits 5000 5000)
          logToExpr txBorked

          report <- impEvalTxExUnits txBorked
          logToExpr report
          -- PlutusV4+ script purposes embed their script hash, so translating the dangling
          -- redeemer also fails the context of the valid one
          report
            `shouldBe` [ (badPurpose, Left $ RedeemerPointsToUnknownScriptHash badPurpose)
                       , (goodPurpose, Left . ContextError . inject $ ScriptHashNotFoundForPurpose badPurpose)
                       ]

        it "Calculate ExUnits for a top-level guard required by a sub-transaction" $ do
          datum <- arbitrary @(Data era)
          let overrideExUnits tx = do
                purposeUnits <- either (fail . show) pure . sequence =<< impEvalTxExUnits tx
                pure $ tx & witsTxL . rdmrsTxWitsL . unRedeemersL %~ spliceExUnits purposeUnits
              guardCred = ScriptHashObj . hashPlutusScript $ purposeIsWellformedNoDatum slang
          withPostFixup (overrideExUnits >=> fixupPPHash >=> rederiveAddrTxWits) $
            submitTx_ $
              mkTopTxWithSubTxs
                [mkBasicTx $ mkBasicTxBody & requiredTopLevelGuardsTxBodyL .~ [(guardCred, SJust datum)]]
                & bodyTxL . guardsTxBodyL .~ [guardCred]

        it "Calculate ExUnits for a script in a sub-transaction" $ do
          txIn <- produceScript . hashPlutusScript $ alwaysSucceedsWithDatum slang
          let overrideSubTxExUnits tx = do
                pp <- getsNES $ nesEsL . curPParamsEpochStateL
                utxo <- getUTxO
                Globals {epochInfo, systemStart} <- use impGlobalsL
                let stAnnTx = mkStAnnTx epochInfo systemStart pp utxo mempty tx
                    maxUnits = pp ^. ppMaxTxExUnitsL
                    costModels = pp ^. ppCostModelsL
                evalStAnnTxExUnits stAnnTx maxUnits costModels `shouldBe` mempty
                subTxsUnits <-
                  either (fail . show) pure . traverse sequence . Map.fromList $
                    [ (txIdTx (subStAnnTx ^. txStAnnTxG), evalStAnnTxExUnits subStAnnTx maxUnits costModels)
                    | subStAnnTx <- subTransactionsStAnnTx stAnnTx
                    ]
                flip traverseSubTxs tx $ \subTx -> do
                  let redeemers = subTx ^. witsTxL . rdmrsTxWitsL . unRedeemersL
                  subTxUnits <- expectJust $ Map.lookup (txIdTx subTx) subTxsUnits
                  Map.keysSet subTxUnits `shouldBe` Map.keysSet redeemers
                  let estimated = spliceExUnits subTxUnits redeemers
                  -- The builder starts from the maximum units, so the estimate must tighten them
                  fmap snd estimated `shouldNotBe` fmap snd redeemers
                  (fixupPPHash >=> rederiveAddrTxWits) $
                    subTx & witsTxL . rdmrsTxWitsL . unRedeemersL .~ estimated
          withPostFixup (overrideSubTxExUnits >=> rederiveAddrTxWits) $
            submitTx_ $
              mkTopTxWithSubTxs [mkBasicTx $ mkBasicTxBody & inputsTxBodyL .~ [txIn]]

  forM_ [l | l <- eraLanguages @era, l >= PlutusV4] $ \lang -> withSLanguage lang $ \slang ->
    describe "Sub-transaction Plutus evaluation" $ do
      it "Evaluates every sub-transaction script during phase 2" $ do
        passingSubTx <- mkPlutusSpendingTx $ alwaysSucceedsNoDatum slang
        failingSubTx <- mkPlutusSpendingTx $ alwaysFailsNoDatum slang
        submitPhase2Invalid_ =<< withSubTransactions [passingSubTx, failingSubTx]

      it "Enforces the transaction budget across sub-transactions" $ do
        subA <- mkPlutusSpendingTx $ alwaysSucceedsNoDatum slang
        subB <- mkPlutusSpendingTx $ alwaysSucceedsNoDatum slang
        tx <- withSubTransactions [subA, subB]
        let limit = ExUnits 1_500_000 200_000_000
        modifyPParams $ ppMaxTxExUnitsL .~ limit
        submitFailingTx
          tx
          [ injectFailure $
              Alonzo.ExUnitsTooBigUTxO $
                Mismatch
                  { mismatchSupplied = OrdExUnits $ ExUnits 2_000_000 200_000_000
                  , mismatchExpected = OrdExUnits limit
                  }
          ]

-- Reference scripts avoid the unfinished PlutusV4 witness serialization.
mkPlutusSpendingTx ::
  forall era l.
  (DijkstraEraImp era, PlutusLanguage l) =>
  Plutus l ->
  ImpTestM era (Tx SubTx era)
mkPlutusSpendingTx plutus = do
  script <- fromPlutusScript <$> mkPlutusScript plutus
  txIn <- produceScript $ hashPlutusScript plutus
  refAddr <- freshKeyAddrNoPtr_
  refTx <-
    submitTx $
      mkBasicTx mkBasicTxBody
        & bodyTxL . outputsTxBodyL
          .~ [mkBasicTxOut refAddr mempty & referenceScriptTxOutL .~ SJust script]
  redeemer <- arbitrary @(Data era)
  fixupPPHash $
    mkBasicTx mkBasicTxBody
      & bodyTxL . inputsTxBodyL .~ [txIn]
      & bodyTxL . referenceInputsTxBodyL .~ [txInAt 0 refTx]
      & witsTxL . rdmrsTxWitsL . unRedeemersL
        .~ Map.singleton (mkSpendingPurpose $ AsIx 0) (redeemer, ExUnits 1_000_000 100_000_000)

withSubTransactions ::
  DijkstraEraImp era =>
  [Tx SubTx era] ->
  ImpTestM era (Tx TopTx era)
withSubTransactions subTxs = do
  collateralAddr <- freshKeyAddrNoPtr_
  collateral <- sendCoinTo collateralAddr $ Coin 30_000_000
  pure $
    mkBasicTx mkBasicTxBody
      & bodyTxL . subTransactionsTxBodyL .~ OMap.fromFoldable subTxs
      & bodyTxL . collateralInputsTxBodyL .~ [collateral]

produceDatumHashOutput :: DijkstraEraImp era => DataHash -> ImpTestM era TxIn
produceDatumHashOutput datumHash = do
  addr <- freshKeyAddr_
  referencedTx <-
    submitTx $
      mkBasicTx mkBasicTxBody
        & bodyTxL . outputsTxBodyL
          .~ [mkBasicTxOut addr mempty & dataHashTxOutL .~ SJust datumHash]
  pure $ txInAt 0 referencedTx

-- | Replace the execution units of the redeemers that have an estimate, keeping their data.
spliceExUnits ::
  Ord k => Map.Map k ExUnits -> Map.Map k (Data era, ExUnits) -> Map.Map k (Data era, ExUnits)
spliceExUnits =
  Map.merge
    Map.dropMissing -- Ignore purposes not already in the redeemers
    Map.preserveMissing -- Don't touch purposes not being updated
    (Map.zipWithMatched $ \_ -> set _2) -- Replace the units, keep the datum

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Binary.Golden (
  spec,
  module Test.Cardano.Ledger.Conway.Binary.Golden,
) where

import Cardano.Ledger.Alonzo.Plutus.Context (EraPlutusTxInfo, SupportedLanguage (..))
import Cardano.Ledger.Alonzo.Scripts (plutusScriptBinary)
import Cardano.Ledger.Alonzo.TxWits (Redeemers)
import Cardano.Ledger.BaseTypes (Version)
import Cardano.Ledger.Binary (
  Annotator,
  DecCBOR,
  DecoderError (..),
  DeserialiseFailure (..),
  Tokens (..),
  shelleyProtVer,
 )
import qualified Cardano.Ledger.Binary as Binary
import qualified Cardano.Ledger.Binary.Plain as Plain
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Dijkstra.Block.Endorser (EraEndorserBlock (..))
import Cardano.Ledger.Dijkstra.BlockBody (maxTxsPerBlock)
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Tx (DijkstraTopTx)
import Cardano.Ledger.Keys (WitVKey (..))
import Cardano.Ledger.MempoolTx.Internal (MempoolTx (..))
import Cardano.Ledger.Plutus (SLanguage (..))
import Cardano.Ledger.TxIn (TxIn (..))
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import Data.Data (Proxy (..))
import Data.List (isSuffixOf)
import qualified Data.OMap.Strict as OMap
import qualified Data.OSet.Strict as OSet
import qualified Data.Sequence.Strict as SSeq
import qualified Data.Set as Set
import Data.Typeable (Typeable)
import Data.Word (Word32)
import Lens.Micro
import Test.Cardano.Ledger.Alonzo.Arbitrary (alwaysSucceedsLang)
import Test.Cardano.Ledger.Binary.Plain.Golden (Enc (..))
import Test.Cardano.Ledger.Common (Spec, ToExpr, describe, expectRight, it, shouldBe, shouldSatisfy)
import Test.Cardano.Ledger.Conway.Binary.Golden hiding (spec)
import Test.Cardano.Ledger.Core.KeyPair (mkKeyHash, mkKeyPair, mkWitnessVKey)
import Test.Cardano.Ledger.Core.Utils (mkDummySafeHash)
import Test.Cardano.Ledger.Dijkstra.Era (DijkstraEraTest)
import Test.Cardano.Ledger.Imp.Common (forEachEraVersion)

spec ::
  forall era.
  (DijkstraEraTest era, ToExpr (BlockBody era), DecCBOR (Annotator (Tx TopTx era))) =>
  Spec
spec = describe "Golden" . forEachEraVersion @era $ \version -> do
  describe "Redeemers" $ do
    goldenListRedeemersDisallowed @era version
    goldenMapRedeemers @era version
  describe "TxCert" $ do
    conwayDecodeDuplicateDelegCertFails @era version
  describe "TxWits" $ do
    goldenDuplicateVKeyWitsDisallowed @era version
    goldenBootstrapDuplicateWitsDisallowed @era version
    goldenDuplicateNativeScriptsDisallowed @era version
    goldenDuplicatePlutusScriptsDisallowed @era version SPlutusV1
    goldenDuplicatePlutusScriptsDisallowed @era version SPlutusV2
    goldenDuplicatePlutusScriptsDisallowed @era version SPlutusV3
    goldenDuplicatePlutusScriptsDisallowed @era version SPlutusV4
    goldenDuplicatePlutusDataDisallowed @era version
    goldenDuplicateRedeemersDisallowed @era version
    goldenEmptyFields @era version
  goldenGuards @era version
  describe "Subtransactions" $ do
    goldenSubTransactions @era
  describe "IsPhase2Valid flag" $ do
    goldenIsPhase2ValidFlag @era
  describe "Block transactions" $ do
    goldenBlockTransaction @era
  describe "Transaction count limit" $ do
    goldenTxCountLimit @era

goldenGuards :: forall era. DijkstraEraTest era => Version -> Spec
goldenGuards version = describe "Guards" $ do
  describe "TopTx" $ atLevel @TopTx STopTx
  describe "SubTx" $ atLevel @SubTx SSubTx
  where
    atLevel :: forall l. Typeable l => STxBothLevels l era -> Spec
    atLevel level = do
      let
        keyHash = mkKeyHash @Guard 0
        credential = KeyHashObj keyHash
        expected = mkBasicTxBody @era @l & guardsTxBodyL .~ OSet.singleton credential
        txBodyEnc guards =
          let
            fields =
              [ Em [E @Int 0, Ev version $ Set.empty @TxIn]
              , Em [E @Int 1, E $ TkListLen 0]
              ]
                <> (case level of STopTx -> [Em [E @Int 2, E $ Coin 0]]; SSubTx -> [])
                <> maybe [] (\value -> [Em [E @Int 14, value]]) guards
           in
            Em $ E (TkMapLen $ fromIntegral $ length fields) : fields
        tagForms =
          [ ("Untagged", id)
          , ("Tagged", \value -> Em [E $ TkTag 258, value])
          ]
        elementForms =
          [ ("Legacy key hashes", Ev version keyHash)
          , ("Credentials", Ev version credential)
          ]
      it "Omitted guards retain the empty default" $
        expectDecoderResultOn @(TxBody l era)
          version
          (txBodyEnc Nothing)
          (mkBasicTxBody @era @l)
          (^. guardsTxBodyL)
      forM_ tagForms $ \(tagName, tag) ->
        describe tagName $
          forM_ listForms $ \(listName, list) ->
            describe listName $ do
              it "Explicitly empty guards are rejected" $
                decodeEnc @(TxBody l era) version (txBodyEnc $ Just $ tag $ list [])
                  `shouldSatisfy` isFailureWith "TxBody: 'Guards' must be non-empty when supplied"
              forM_ elementForms $ \(elementName, element) ->
                describe elementName $ do
                  it "Nonempty guards decode as expected" $
                    expectDecoderResultOn @(TxBody l era)
                      version
                      (txBodyEnc $ Just $ tag $ list [element])
                      expected
                      (^. guardsTxBodyL)
                  it "Duplicate guards are rejected" $
                    decodeEnc @(TxBody l era) version (txBodyEnc $ Just $ tag $ list [element, element])
                      `shouldSatisfy` isFailureWith
                        "Final number of elements: 1 does not match the total count that was decoded: 2"

listForms :: [(String, [Enc] -> Enc)]
listForms =
  [ ("Definite", \values -> Em [E $ TkListLen $ fromIntegral $ length values, Em values])
  , ("Indefinite", \values -> Em [E TkListBegin, Em values, E TkBreak])
  ]

mapForms :: [(String, [Enc] -> Enc)]
mapForms =
  [ ("Definite", \entries -> Em [E $ TkMapLen $ fromIntegral $ length entries, Em entries])
  , ("Indefinite", \entries -> Em [E TkMapBegin, Em entries, E TkBreak])
  ]

isFailureWith :: String -> Either DecoderError a -> Bool
isFailureWith expected (Left (DecoderErrorDeserialiseFailure _ (DeserialiseFailure _ message))) =
  expected `isSuffixOf` message
isFailureWith _ _ = False

goldenEmptyFields :: forall era. DijkstraEraTest era => Version -> Spec
goldenEmptyFields version =
  describe "Empty fields not allowed" $ do
    let
      decoderFailure n msg =
        DecoderErrorDeserialiseFailure
          (Binary.label $ Proxy @(Annotator (TxWits era)))
          (DeserialiseFailure n msg)
    describe "Untagged" $ do
      it "addrTxWits" . expectFailureOnTxWitsEmptyField @era version 0 $
        decoderFailure 4 "Expected a non-empty set, but got an empty set"
      it "nativeScripts" . expectFailureOnTxWitsEmptyField @era version 1 $
        decoderFailure 4 "Empty list found, expected non-empty"
      it "bootstrapWitness" . expectFailureOnTxWitsEmptyField @era version 2 $
        decoderFailure 4 "Expected a non-empty set, but got an empty set"
      it "plutusV1Script" . expectFailureOnTxWitsEmptyField @era version 3 $
        decoderFailure 4 "Empty list of scripts is not allowed"
      it "plutusData" . expectFailureOnTxWitsEmptyField @era version 4 $
        decoderFailure 4 "Empty list found, expected non-empty"
      it "redeemers" . expectFailureOnTxWitsEmptyField @era version 5 $
        decoderFailure 2 "List encoding of redeemers not supported starting with PV 12"
      it "plutusV2Script" . expectFailureOnTxWitsEmptyField @era version 6 $
        decoderFailure 4 "Empty list of scripts is not allowed"
      it "plutusV3Script" . expectFailureOnTxWitsEmptyField @era version 7 $
        decoderFailure 4 "Empty list of scripts is not allowed"
      it "plutusV4Script" . expectFailureOnTxWitsEmptyField @era version 8 $
        decoderFailure 4 "Empty list of scripts is not allowed"
    describe "Tagged" $ do
      it "addrTxWits" . expectFailureOnTxWitsEmptyFieldWithTag @era version 0 $
        decoderFailure 7 "Expected a non-empty set, but got an empty set"
      it "nativeScripts" . expectFailureOnTxWitsEmptyFieldWithTag @era version 1 $
        decoderFailure 7 "Empty list found, expected non-empty"
      it "bootstrapWitness" . expectFailureOnTxWitsEmptyFieldWithTag @era version 2 $
        decoderFailure 7 "Expected a non-empty set, but got an empty set"
      it "plutusV1Script" . expectFailureOnTxWitsEmptyFieldWithTag @era version 3 $
        decoderFailure 7 "Empty list of scripts is not allowed"
      it "plutusData" . expectFailureOnTxWitsEmptyFieldWithTag @era version 4 $
        decoderFailure 7 "Empty list found, expected non-empty"
      it "plutusV2Script" . expectFailureOnTxWitsEmptyFieldWithTag @era version 6 $
        decoderFailure 7 "Empty list of scripts is not allowed"
      it "plutusV3Script" . expectFailureOnTxWitsEmptyFieldWithTag @era version 7 $
        decoderFailure 7 "Empty list of scripts is not allowed"
    txWitsDecodingFailsOnInvalidField @era version [0 .. 8]

witsDuplicateVKeyWits :: Enc
witsDuplicateVKeyWits =
  mconcat
    [ E $ TkMapLen 1
    , E @Int 0
    , Em
        [ E $ TkTag 258
        , E $ TkListLen 2
        , Ev shelleyProtVer vkeywit
        , Ev shelleyProtVer vkeywit
        ]
    ]
  where
    vkeywit = mkWitnessVKey (mkDummySafeHash 0) (mkKeyPair 0)

bootstrapDuplicateWits :: Enc
bootstrapDuplicateWits =
  Em
    [ E $ TkMapLen 1
    , E @Int 2
    , E $ TkTag 258
    , E $ TkListLen 2
    , bootstrapWitness
    , bootstrapWitness
    ]
  where
    WitVKey vkey signature = mkWitnessVKey (mkDummySafeHash 0) (mkKeyPair 0)
    bootstrapWitness =
      Em
        [ E $ TkListLen 4
        , Ev shelleyProtVer vkey
        , Ev shelleyProtVer signature
        , E $ BS.replicate 32 0
        , E BS.empty
        ]

witsDuplicateNativeScripts :: Enc
witsDuplicateNativeScripts =
  mconcat
    [ E $ TkMapLen 1
    , E @Int 1
    , Em
        [ E $ TkTag 258
        , E $ TkListLen 2
        , nativeScript
        , nativeScript
        ]
    ]
  where
    nativeScript = Em [E $ TkListLen 2, E @Int 1, E $ TkListLen 0]

witsDuplicatePlutus ::
  forall era l.
  EraPlutusTxInfo l era =>
  SLanguage l -> Enc
witsDuplicatePlutus slang =
  mconcat
    [ E $ TkMapLen 1
    , E @Int $ case slang of
        SPlutusV1 -> 3
        SPlutusV2 -> 6
        SPlutusV3 -> 7
        SPlutusV4 -> 8
    , Em
        [ E $ TkTag 258
        , E $ TkListLen 2
        , plutus
        , plutus
        ]
    ]
  where
    plutus = E . plutusScriptBinary $ alwaysSucceedsLang @era (SupportedLanguage slang) 0

witsDuplicatePlutusData :: Enc
witsDuplicatePlutusData =
  mconcat
    [ E $ TkMapLen 1
    , E @Int 4
    , Em
        [ E $ TkTag 258
        , E $ TkListLen 2
        , dat
        , dat
        ]
    ]
  where
    dat = E @Int 0

witsDuplicateRedeemers :: Enc
witsDuplicateRedeemers =
  mconcat
    [ E $ TkMapLen 1
    , E @Int 5
    , Em
        [ E $ TkMapLen 2
        , redeemer
        , redeemer
        ]
    ]
  where
    -- [spend, index 10] => [data 20, ex_units [30, 40]]
    redeemer =
      mconcat
        [ Em [E $ TkListLen 2, E @Int 0, E @Int 10]
        , Em [E $ TkListLen 2, E @Int 20, Em [E $ TkListLen 2, E @Int 30, E @Int 40]]
        ]

goldenListRedeemersDisallowed :: forall era. DijkstraEraTest era => Version -> Spec
goldenListRedeemersDisallowed version =
  it "Decoding Redeemers encoded as a list fails" $
    expectDecoderFailureAnn @(Redeemers era)
      version
      listRedeemersEnc
      ( DecoderErrorDeserialiseFailure
          "Annotator (MemoBytes (RedeemersRaw DijkstraEra))"
          (DeserialiseFailure 0 "List encoding of redeemers not supported starting with PV 12")
      )

goldenDuplicateVKeyWitsDisallowed :: forall era. DijkstraEraTest era => Version -> Spec
goldenDuplicateVKeyWitsDisallowed version =
  it "Decoding a TxWits with duplicate VKeyWits fails" $
    expectDecoderFailureAnn @(TxWits era)
      version
      witsDuplicateVKeyWits
      ( DecoderErrorDeserialiseFailure
          (Binary.label $ Proxy @(Annotator (TxWits era)))
          ( DeserialiseFailure
              208
              "Final number of elements: 1 does not match the total count that was decoded: 2"
          )
      )

goldenBootstrapDuplicateWitsDisallowed :: forall era. DijkstraEraTest era => Version -> Spec
goldenBootstrapDuplicateWitsDisallowed version =
  it "Decoding a TxWits with duplicate bootstrap witnesses fails" $
    expectDecoderFailureAnn @(TxWits era)
      version
      bootstrapDuplicateWits
      ( DecoderErrorDeserialiseFailure
          (Binary.label $ Proxy @(Annotator (TxWits era)))
          -- Six bytes of framing followed by two 136-byte witnesses.
          ( DeserialiseFailure
              278
              "Final number of elements: 1 does not match the total count that was decoded: 2"
          )
      )

goldenDuplicateNativeScriptsDisallowed :: forall era. DijkstraEraTest era => Version -> Spec
goldenDuplicateNativeScriptsDisallowed version =
  it "Decoding a TxWits with duplicate native scripts fails" $
    expectDecoderFailureAnn @(TxWits era)
      version
      witsDuplicateNativeScripts
      ( DecoderErrorCustom
          "Annotator"
          "Duplicates found, expected no duplicates"
      )

goldenDuplicatePlutusScriptsDisallowed ::
  forall era l.
  ( DijkstraEraTest era
  , EraPlutusTxInfo l era
  ) =>
  Version -> SLanguage l -> Spec
goldenDuplicatePlutusScriptsDisallowed version slang =
  it ("Decoding a TxWits with duplicate " <> show slang <> " scripts fails") $
    expectDecoderFailureAnn @(TxWits era)
      version
      (witsDuplicatePlutus @era slang)
      ( DecoderErrorDeserialiseFailure
          "Annotator (MemoBytes (AlonzoTxWitsRaw DijkstraEra))"
          ( DeserialiseFailure
              22
              "Final number of elements: 1 does not match the total count that was decoded: 2"
          )
      )

goldenDuplicatePlutusDataDisallowed :: forall era. DijkstraEraTest era => Version -> Spec
goldenDuplicatePlutusDataDisallowed version =
  it "Decoding a TxWits with duplicate plutus data fails" $
    expectDecoderFailureAnn @(TxWits era)
      version
      witsDuplicatePlutusData
      ( DecoderErrorCustom
          "Annotator"
          "Duplicates found, expected no duplicates"
      )

goldenDuplicateRedeemersDisallowed :: forall era. DijkstraEraTest era => Version -> Spec
goldenDuplicateRedeemersDisallowed version =
  it "Decoding a TxWits with duplicate redeemer keys fails" $
    expectDecoderFailureAnn @(TxWits era)
      version
      witsDuplicateRedeemers
      ( DecoderErrorDeserialiseFailure
          (Binary.label $ Proxy @(Annotator (TxWits era)))
          ( DeserialiseFailure
              23
              "Final number of elements: 1 does not match the total count that was decoded: 2"
          )
      )

goldenSubTransactions :: forall era. DijkstraEraTest era => Spec
goldenSubTransactions = do
  it "TxBody with subtransactions decoded as expected" $
    expectDecoderResultOn @(TxBody TopTx era)
      (eraProtVerLow @era)
      txBodySubTransactionsEnc
      ( mkBasicTxBody @era @TopTx
          & subTransactionsTxBodyL
            .~ OMap.singleton
              (mkBasicTx @era @SubTx (mkBasicTxBody @era @SubTx))
      )
      id
  it "Subtransactions have to be non-empty if the field is present" $
    expectDecoderFailureAnn @(TxBody TopTx era)
      version
      txBodyEmptySubTransactionsEnc
      ( DecoderErrorDeserialiseFailure
          "Annotator (MemoBytes (DijkstraTxBodyRaw TopTx DijkstraEra))"
          (DeserialiseFailure 12 "Empty list found, expected non-empty")
      )
  it "Subtransactions have to be distinct" $
    expectDecoderFailureAnn @(TxBody TopTx era)
      version
      txBodyDuplicateSubTransactionsEnc
      (DecoderErrorCustom "Annotator" "Duplicates found, expected no duplicates")
  where
    version = eraProtVerLow @era
    txBodyEnc =
      mconcat
        [ E $ TkMapLen 4
        , Em [E @Int 0, Ev version $ Set.empty @TxIn]
        , Em [E @Int 1, Ev version $ [] @(TxOut era)]
        , Em [E @Int 2, E $ Coin 0]
        ]
    txBodySubTransactionsEnc =
      txBodyEnc <> Em [E @Int 23, E (TkListLen 1), subTxEnc]
    txBodyEmptySubTransactionsEnc =
      txBodyEnc <> Em [E @Int 23, E (TkListLen 0)]
    txBodyDuplicateSubTransactionsEnc =
      txBodyEnc <> Em [E @Int 23, E (TkListLen 2), subTxEnc, subTxEnc]
    subTxEnc =
      mconcat
        [ E $ TkListLen 3
        , mconcat
            [ E $ TkMapLen 2
            , Em [E @Int 0, Ev version $ Set.empty @TxIn]
            , Em [E @Int 1, Ev version $ [] @(TxOut era)]
            ]
        , E (TkMapLen 0)
        , E TkNull
        ]

goldenIsPhase2ValidFlag :: forall era. DijkstraEraTest era => Spec
goldenIsPhase2ValidFlag = do
  it "Deserialize mempool transactions with missing `isPhase2Valid` flag" $
    expectDecoderResultOn @(MempoolTx era)
      version
      txWithoutFlagEnc
      basicValidTx
      id
  it "Deserialize mempool transactions with `isPhase2Valid` flag set to true" $
    expectDecoderResultOn @(MempoolTx era)
      version
      txWithFlagTrueEnc
      basicValidTx
      id
  it "Fail to deserialize mempool transactions with `isPhase2Valid` flag set to false" $
    expectDecoderFailureAnn @(MempoolTx era)
      version
      txWithFlagFalseEnc
      ( DecoderErrorDeserialiseFailure
          "Annotator (MempoolTx DijkstraEra)"
          (DeserialiseFailure 13 "Value `false` not allowed for `isPhase2Valid`")
      )
  where
    version = eraProtVerLow @era
    basicValidTx =
      UnsafeMkMempoolTx $
        mkBasicTx @era @TopTx (mkBasicTxBody @era @TopTx) & isPhase2ValidTxL .~ Phase2Valid
    txWithoutFlagEnc =
      mconcat
        [ E $ TkListLen 3
        , txBodyEnc
        , E (TkMapLen 0)
        , E TkNull
        ]
    txWithFlagTrueEnc =
      mconcat
        [ E $ TkListLen 4
        , txBodyEnc
        , E (TkMapLen 0)
        , E (TkBool True)
        , E TkNull
        ]
    txWithFlagFalseEnc =
      mconcat
        [ E $ TkListLen 4
        , txBodyEnc
        , E (TkMapLen 0)
        , E (TkBool False)
        , E TkNull
        ]
    txBodyEnc =
      mconcat
        [ E $ TkMapLen 3
        , Em [E @Int 0, Ev version $ Set.empty @TxIn]
        , Em [E @Int 1, Ev version $ [] @(TxOut era)]
        , Em [E @Int 2, E $ Coin 0]
        ]

goldenBlockTransaction ::
  forall era.
  (DijkstraEraTest era, ToExpr (BlockBody era), DecCBOR (Annotator (Tx TopTx era))) =>
  Spec
goldenBlockTransaction = do
  it "Deserialize a block body with a valid transaction" $
    expectDecoderResultOn @(BlockBody era)
      version
      (blockBodyEnc True)
      (blockBodyWithFlag Phase2Valid)
      id
  it "Deserialize a block body with an invalid transaction" $
    expectDecoderResultOn @(BlockBody era)
      version
      (blockBodyEnc False)
      (blockBodyWithFlag Phase2Invalid)
      id
  it "Deserialize a transaction in the block format with `isPhase2Valid` set to false" $
    expectDecoderResultOn @(Tx TopTx era)
      version
      (txInBlockEnc False)
      (mkBasicTx @era @TopTx (mkBasicTxBody @era @TopTx) & isPhase2ValidTxL .~ Phase2Invalid)
      id
  it "Fail to deserialize a block transaction with `isPhase2Valid` before auxiliary data" $
    expectDecoderFailureAnn @(BlockBody era)
      version
      blockBodyLegacyFlagEnc
      ( DecoderErrorDeserialiseFailure
          "Annotator (MemoBytes (DijkstraBlockBodyRaw DijkstraEra))"
          (DeserialiseFailure 14 "Failed to decode AlonzoTxAuxData")
      )
  -- The transaction encoder does not produce an indefinite-length list, so
  -- these bytes can only be the original ones
  it "Keep the bytes of a block transaction encoded as an indefinite-length list" $ do
    tx <- expectRight $ decodeEnc @(DijkstraTopTx era) version txInBlockIndefiniteEnc
    originalBytes tx `shouldBe` Plain.serialize' txInBlockIndefiniteEnc
  where
    version = eraProtVerLow @era
    blockBodyWithFlag isPhase2Valid =
      mkBasicBlockBody @era
        & txSeqBlockBodyL
          .~ SSeq.singleton
            (mkBasicTx @era @TopTx (mkBasicTxBody @era @TopTx) & isPhase2ValidTxL .~ isPhase2Valid)
    blockBodyEnc isValid =
      mconcat
        [ E $ TkListLen 3
        , E $ TkListLen 1
        , txInBlockEnc isValid
        , E TkNull
        , E TkNull
        ]
    -- The `isPhase2Valid` flag comes after the auxiliary data in a block transaction
    txInBlockEnc isPhase2Valid =
      mconcat
        [ E $ TkListLen 4
        , txBodyEnc
        , E (TkMapLen 0)
        , E TkNull
        , E (TkBool isPhase2Valid)
        ]
    -- The mempool position of the `isPhase2Valid` flag (before the auxiliary data)
    -- is not allowed in a block transaction
    blockBodyLegacyFlagEnc =
      mconcat
        [ E $ TkListLen 3
        , E $ TkListLen 1
        , E $ TkListLen 4
        , txBodyEnc
        , E (TkMapLen 0)
        , E (TkBool True)
        , E TkNull
        , E TkNull
        , E TkNull
        ]
    txInBlockIndefiniteEnc =
      mconcat
        [ E TkListBegin
        , txBodyEnc
        , E (TkMapLen 0)
        , E TkNull
        , E (TkBool True)
        , E TkBreak
        ]
    txBodyEnc =
      mconcat
        [ E $ TkMapLen 3
        , Em [E @Int 0, Ev version $ Set.empty @TxIn]
        , Em [E @Int 1, Ev version $ [] @(TxOut era)]
        , Em [E @Int 2, E $ Coin 0]
        ]

goldenTxCountLimit :: forall era. DijkstraEraTest era => Spec
goldenTxCountLimit = do
  describe "BlockBody" $ do
    forM_ listForms $ \(listName, list) ->
      describe listName $ do
        it "A block body with the maximum number of transactions decodes as expected" $ do
          blockBody <- expectRight $ decodeEnc @(BlockBody era) version $ blockBodyEnc list maxTxsPerBlock
          length (blockBody ^. txSeqBlockBodyL) `shouldBe` maxTxsPerBlock
        it "A block body with more than the maximum number of transactions is rejected" $
          decodeEnc @(BlockBody era) version (blockBodyEnc list $ maxTxsPerBlock + 1)
            `shouldSatisfy` isFailureWith tooManyTxsMessage
  describe "EbReferences" $ do
    forM_ mapForms $ \(mapName, omap) ->
      describe mapName $ do
        it "References with the maximum number of transactions decode as expected" $ do
          ebReferences <-
            expectRight $ decodeEnc @(EbReferences era) version $ omap $ ebReferenceEntries maxTxsPerBlock
          length (ebReferences ^. txRefsEbReferencesG) `shouldBe` maxTxsPerBlock
        it "References with more than the maximum number of transactions are rejected" $
          decodeEnc @(EbReferences era) version (omap $ ebReferenceEntries $ maxTxsPerBlock + 1)
            `shouldSatisfy` isFailureWith tooManyTxsMessage
        it "Empty references are rejected" $
          decodeEnc @(EbReferences era) version (omap [])
            `shouldSatisfy` isFailureWith "Empty EbReferences are not allowed"
        it "References with a duplicate transaction are rejected" $
          decodeEnc @(EbReferences era) version (omap $ ebReferenceEntries 1 <> ebReferenceEntries 1)
            `shouldSatisfy` isFailureWith duplicateTxMessage
  where
    version = eraProtVerLow @era
    tooManyTxsMessage =
      "Number of transactions " <> show (maxTxsPerBlock + 1) <> " exceeded " <> show maxTxsPerBlock
    duplicateTxMessage = "Final number of elements: 1 does not match the total count that was decoded: 2"
    blockBodyEnc list numTxs =
      mconcat
        [ E $ TkListLen 3
        , list $ replicate numTxs txInBlockEnc
        , E TkNull
        , E TkNull
        ]
    txInBlockEnc =
      mconcat
        [ E $ TkListLen 4
        , E $ TkMapLen 3
        , Em [E @Int 0, Ev version $ Set.empty @TxIn]
        , Em [E @Int 1, Ev version $ [] @(TxOut era)]
        , Em [E @Int 2, E $ Coin 0]
        , E $ TkMapLen 0
        , E TkNull
        , E $ TkBool True
        ]
    ebReferenceEntries numTxs =
      [ Em [Ev version $ mkDummySafeHash @EraIndependentTx txIndex, E @Word32 1]
      | txIndex <- [1 .. numTxs]
      ]

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Imp.UtxoSpec (spec) where

import Cardano.Ledger.Alonzo.Plutus.Context (CollectError (..))
import Cardano.Ledger.Alonzo.Plutus.TxInfo (AlonzoContextError (..))
import Cardano.Ledger.Alonzo.TxWits (unRedeemersL)
import Cardano.Ledger.BaseTypes
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway.PParams
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Core
import Cardano.Ledger.Credential (Credential (..), StakeReference (..))
import Cardano.Ledger.Dijkstra.Core
import Cardano.Ledger.Dijkstra.Rules (DijkstraUtxoPredFailure (..))
import Cardano.Ledger.Dijkstra.State
import Cardano.Ledger.Dijkstra.UTxO (dijkstraConsumed)
import Cardano.Ledger.Mary.Value (
  AssetName,
  MaryValue (..),
  PolicyID (..),
  multiAssetFromList,
 )
import Cardano.Ledger.Plutus
import qualified Cardano.Ledger.Shelley.AdaPots as AdaPots
import Cardano.Ledger.Shelley.LedgerState
import Cardano.Ledger.Shelley.Scripts (pattern RequireSignature)
import Cardano.Ledger.Shelley.UTxO (getShelleyMinFeeTxUtxo, produced)
import Cardano.Ledger.Tools (ensureMinCoinTxOut)
import Cardano.Ledger.TxIn
import Cardano.Ledger.Val
import Cardano.Slotting.EpochInfo (epochInfoSlotToUTCTime)
import Control.Monad.State (gets)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.OMap.Strict as OMap
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set
import Data.Typeable (Typeable)
import Lens.Micro
import Test.Cardano.Ledger.Core.Rational ((%!))
import Test.Cardano.Ledger.Core.Utils (txInAt)
import Test.Cardano.Ledger.Dijkstra.ImpTest
import Test.Cardano.Ledger.Imp.Common
import Test.Cardano.Ledger.Plutus.Examples (alwaysFailsWithDatum, alwaysSucceedsWithDatum)

spec ::
  forall era.
  DijkstraEraImp era =>
  SpecWith (ImpInit (LedgerSpec era))
spec = describe "UTXO" $ do
  describe "Collaterals" $ do
    -- https://github.com/IntersectMBO/formal-ledger-specifications/issues/1264
    -- TODO: Re-enable after issue is resolved, by removing this override
    disableInConformanceIt "Fails to submit a transaction containing a Ptr in collateral return" $ do
      cred <- KeyHashObj <$> freshKeyHash
      ptr <- arbitrary
      pp <- getsPParams id
      let
        ptrAddr = Addr Testnet cred (StakeRefPtr ptr)
        ptrOutput = ensureMinCoinTxOut pp $ mkBasicTxOut ptrAddr . inject $ Coin 100
        tx =
          mkBasicTx mkBasicTxBody
            & bodyTxL . collateralReturnTxBodyL .~ SJust ptrOutput
      submitFailingTx tx [injectFailure $ PtrPresentInCollateralReturn ptrOutput]

  describe "value produced by a transaction" $ do
    it "counts each new pool deposit at most once across the batch" $ do
      pp <- getsPParams id
      let genTx = do
            poolKh <- freshKeyHash
            tx <- registerPoolTxWithSubTxs [poolKh] [[poolKh], [poolKh]]
            -- just the pool deposits are in `produced` because the transaction is not fixed up
            expectProduced tx $ inject (pp ^. ppPoolDepositL)
            pure tx
      submitInAllModes genTx

    it "counts distinct pool deposits in top and sub separately" $ do
      let genTx = do
            pp <- getsPParams id
            poolA <- freshKeyHash
            poolB <- freshKeyHash
            tx <- registerPoolTxWithSubTxs [poolB, poolA, poolB] [[poolA, poolA, poolB], [poolA, poolB]]
            expectProduced tx $ inject ((2 :: Int) <×> (pp ^. ppPoolDepositL))
            pure tx
      submitInAllModes genTx

    it "includes sub-tx cert deposits when top has no certs" $ do
      pp <- getsPParams id
      let genTx = do
            poolKh <- freshKeyHash
            tx <- registerPoolTxWithSubTxs [] [[poolKh]]
            expectProduced tx $ inject (pp ^. ppPoolDepositL)
            pure tx
      submitInAllModes genTx

    it "does not count re-registrations of an already-registered pool across the batch" $ do
      let genTx = do
            poolKh <- freshKeyHash
            registerPool poolKh
            tx <- registerPoolTxWithSubTxs [poolKh] [[poolKh]]
            expectProduced tx mempty
            pure tx
      submitInAllModes genTx

    it "dedupes across multiple subtransactions registering the same fresh pool" $ do
      pp <- getsPParams id
      let genTx = do
            poolKh <- freshKeyHash
            tx <- registerPoolTxWithSubTxs [] [[poolKh], [poolKh]]
            expectProduced tx $ inject (pp ^. ppPoolDepositL)
            pure tx
      submitInAllModes genTx

    it "sums outputs, fee, treasury donations and deposits across the batch" $ do
      pp <- getsPParams id
      let genTx = do
            let poolDeposit = pp ^. ppPoolDepositL
                dRepDeposit = pp ^. ppDRepDepositL

            let freshPoolCert = do
                  poolKh <- freshKeyHash
                  pps <- freshPoolParams poolKh =<< registerAccountAddress
                  pure $ RegPoolTxCert @era pps
            topPoolCert <- freshPoolCert
            subPoolCert <- freshPoolCert

            let freshDRepCert = do
                  kh <- freshKeyHash
                  pure $ RegDRepTxCert @era (KeyHashObj kh) dRepDeposit SNothing
            topDRepCert <- freshDRepCert
            subDRepCert <- freshDRepCert

            subDDAccount <- registerAccountAddress
            subDDAmount <- (Coin 1 <>) <$> arbitrary

            topOut <- freshTxOut
            subOut <- freshTxOut
            topTreasury <- arbitrary
            subTreasury <- arbitrary
            -- we are setting the fee manually in order to verify the `produced` value before the fixup.
            topFee <- (Coin 3_000_000 <>) <$> arbitrary

            let subTx :: Tx SubTx era
                subTx =
                  mkBasicTx $
                    mkBasicTxBody
                      & outputsTxBodyL .~ [subOut]
                      & certsTxBodyL
                        .~ [subPoolCert, subDRepCert]
                      & treasuryDonationTxBodyL .~ subTreasury
                      & directDepositsTxBodyL .~ DirectDeposits [(subDDAccount, subDDAmount)]
                topTx :: Tx TopTx era
                topTx =
                  mkBasicTx $
                    mkBasicTxBody
                      & outputsTxBodyL .~ [topOut]
                      & feeTxBodyL .~ topFee
                      & certsTxBodyL
                        .~ [topPoolCert, topDRepCert]
                      & treasuryDonationTxBodyL .~ topTreasury
                      & subTransactionsTxBodyL .~ [subTx]
                -- we're not adding direct deposits at the top level
                -- in order to be able to submit this transaction when switched to legacy mode
                -- (which doesn't support direct deposits)
                expectedCoin =
                  (topOut ^. coinTxOutL)
                    <> (subOut ^. coinTxOutL)
                    <> topFee
                    <> topTreasury
                    <> subTreasury
                    <> ((2 :: Int) <×> poolDeposit)
                    <> ((2 :: Int) <×> dRepDeposit)
                    <> subDDAmount
            expectProduced topTx $ inject expectedCoin
            checkDepositCalculation
              (topTx ^. bodyTxL)
              (((2 :: Int) <×> poolDeposit) <> ((2 :: Int) <×> dRepDeposit))
              (poolDeposit <> dRepDeposit)
            pure topTx

      submitInAllModes genTx

    disableInConformanceIt "sums assets burned by the top and the sub transaction" $ do
      let genTx = do
            -- Mint upfront the tokens that the batch is going to burn: one output for the top
            -- transaction to spend and one for the sub transaction.
            policyId <- PolicyID <$> (impAddNativeScript . RequireSignature =<< freshKeyHash)
            assetName <- arbitrary @AssetName
            topBurnAmount <- getPositive <$> arbitrary
            subBurnAmount <- getPositive <$> arbitrary
            tokenAddr <- freshKeyAddr_
            let tokens n = multiAssetFromList [(policyId, assetName, n)]
            mintTx <-
              submitTx $
                mkBasicTx $
                  mkBasicTxBody
                    & mintTxBodyL .~ tokens (topBurnAmount + subBurnAmount)
                    & outputsTxBodyL
                      .~ [ mkBasicTxOut tokenAddr (MaryValue mempty (tokens topBurnAmount))
                         , mkBasicTxOut tokenAddr (MaryValue mempty (tokens subBurnAmount))
                         ]
            topOut <- freshTxOut
            subOut <- freshTxOut
            topFee <- (Coin 3_000_000 <>) <$> arbitrary
            let subTx :: Tx SubTx era
                subTx =
                  mkBasicTx $
                    mkBasicTxBody
                      & inputsTxBodyL .~ [txInAt (1 :: Int) mintTx]
                      & outputsTxBodyL .~ [subOut]
                      & mintTxBodyL .~ tokens (negate subBurnAmount)
                topTx :: Tx TopTx era
                topTx =
                  mkBasicTx $
                    mkBasicTxBody
                      & inputsTxBodyL .~ [txInAt (0 :: Int) mintTx]
                      & outputsTxBodyL .~ [topOut]
                      & feeTxBodyL .~ topFee
                      & mintTxBodyL .~ tokens (negate topBurnAmount)
                      & subTransactionsTxBodyL .~ [subTx]
                expected =
                  MaryValue
                    ((topOut ^. coinTxOutL) <> (subOut ^. coinTxOutL) <> topFee)
                    (tokens (topBurnAmount + subBurnAmount))
            expectProduced topTx expected
            pure topTx
      submitInAllModes genTx

  describe "value consumed by a transaction" $ do
    it "sums inputs, withdrawals and refunds across the batch" $ do
      let genTx = do
            keyDeposit <- getsPParams ppKeyDepositL
            dRepDeposit <- getsPParams ppDRepDepositL

            -- accounts and DReps that the batch unregisters, one of each in the top
            -- transaction and one of each in the sub-transaction
            topCred <- freshRegisteredStakeCred
            subCred <- freshRegisteredStakeCred
            topDRep <- KeyHashObj <$> registerDRep
            subDRep <- KeyHashObj <$> registerDRep

            -- accounts that the batch withdraws from. They are distinct from the ones
            -- above, because an account with a non-zero balance cannot be unregistered.
            (topAccount, topWithdrawal) <- freshFundedAccount
            (subAccount, subWithdrawal) <- freshFundedAccount

            topInAmount <- Coin <$> choose (1_000_000, 2_000_000)
            topIn <- txInWithFunds topInAmount
            subInAmount <- Coin <$> choose (1_000_000, 2_000_000)
            subIn <- txInWithFunds subInAmount

            let subTx :: Tx SubTx era
                subTx =
                  mkBasicTx $
                    mkBasicTxBody
                      & inputsTxBodyL .~ [subIn]
                      & withdrawalsTxBodyL .~ Withdrawals [(subAccount, subWithdrawal)]
                      & certsTxBodyL
                        .~ [ UnRegDepositTxCert subCred keyDeposit
                           , UnRegDRepTxCert subDRep dRepDeposit
                           ]
                topTx :: Tx TopTx era
                topTx =
                  mkBasicTx $
                    mkBasicTxBody
                      & inputsTxBodyL .~ [topIn]
                      & withdrawalsTxBodyL .~ Withdrawals [(topAccount, topWithdrawal)]
                      & certsTxBodyL
                        .~ [ UnRegDepositTxCert topCred keyDeposit
                           , UnRegDRepTxCert topDRep dRepDeposit
                           ]
                      & subTransactionsTxBodyL .~ [subTx]
                batchRefunds = ((2 :: Int) <×> keyDeposit) <> ((2 :: Int) <×> dRepDeposit)
                expectedCoin =
                  topInAmount
                    <> subInAmount
                    <> topWithdrawal
                    <> subWithdrawal
                    <> batchRefunds
            expectConsumed topTx $ inject expectedCoin
            checkRefundCalculation (topTx ^. bodyTxL) batchRefunds (keyDeposit <> dRepDeposit)
            pure topTx
      submitInAllModes genTx

    it "includes sub-tx cert refunds when top has no certs" $ do
      let genTx = do
            keyDeposit <- getsPParams ppKeyDepositL
            dRepDeposit <- getsPParams ppDRepDepositL
            subCred <- freshRegisteredStakeCred
            subDRep <- KeyHashObj <$> registerDRep
            let subTx :: Tx SubTx era
                subTx =
                  mkBasicTx $
                    mkBasicTxBody
                      & certsTxBodyL
                        .~ [ UnRegDepositTxCert subCred keyDeposit
                           , UnRegDRepTxCert subDRep dRepDeposit
                           ]
                topTx = mkTopTxWithSubTxs [subTx]
            expectConsumed topTx $ inject (keyDeposit <> dRepDeposit)
            checkRefundCalculation (topTx ^. bodyTxL) (keyDeposit <> dRepDeposit) mempty
            pure topTx
      submitInAllModes genTx

    -- Refunds are collected from the values in the certificates, rather than from the
    -- state, which is why a deposit that is only paid within the same batch can still be
    -- refunded by it.
    it "refunds deposits that are paid earlier in the same batch" $ do
      keyDeposit <- getsPParams ppKeyDepositL
      dRepDeposit <- getsPParams ppDRepDepositL
      cred <- KeyHashObj <$> freshKeyHash
      dRep <- KeyHashObj <$> freshKeyHash
      let subTx :: Tx SubTx era
          subTx =
            mkBasicTx $
              mkBasicTxBody
                & certsTxBodyL
                  .~ [ RegDepositTxCert cred keyDeposit
                     , RegDRepTxCert dRep dRepDeposit SNothing
                     ]
          -- the batch can unregister what it has just registered
          topTx :: Tx TopTx era
          topTx =
            mkBasicTx $
              mkBasicTxBody
                & certsTxBodyL
                  .~ [ UnRegDepositTxCert cred keyDeposit
                     , UnRegDRepTxCert dRep dRepDeposit
                     ]
                & subTransactionsTxBodyL .~ [subTx]
      expectConsumed topTx $ inject (keyDeposit <> dRepDeposit)
      expectProduced topTx $ inject (keyDeposit <> dRepDeposit)
      checkRefundCalculation (topTx ^. bodyTxL) (keyDeposit <> dRepDeposit) (keyDeposit <> dRepDeposit)

      depositedBefore <- getsNES $ nesEsL . esLStateL . lsUTxOStateL . utxosDepositedL
      submitTx_ topTx
      expectStakeCredNotRegistered cred
      depositedAfter <- getsNES $ nesEsL . esLStateL . lsUTxOStateL . utxosDepositedL
      depositedAfter `shouldBe` depositedBefore

    it "refunds the deposit in the certificate, not the one in the protocol parameters" $ do
      keyDeposit <- getsPParams ppKeyDepositL
      dRepDeposit <- getsPParams ppDRepDepositL
      topCred <- freshRegisteredStakeCred
      subCred <- freshRegisteredStakeCred
      topDRep <- KeyHashObj <$> registerDRep
      subDRep <- KeyHashObj <$> registerDRep
      -- Overwrite the deposit protocol parameters in order to ensure they do not affect
      -- the refunds that the batch collects
      modifyPParams $ \pp ->
        pp
          & ppKeyDepositL .~ Coin 1
          & ppDRepDepositL .~ Coin 2
      let subTx :: Tx SubTx era
          subTx =
            mkBasicTx $
              mkBasicTxBody
                & certsTxBodyL
                  .~ [ UnRegDepositTxCert subCred keyDeposit
                     , UnRegDRepTxCert subDRep dRepDeposit
                     ]
          topTx :: Tx TopTx era
          topTx =
            mkBasicTx $
              mkBasicTxBody
                & certsTxBodyL
                  .~ [ UnRegDepositTxCert topCred keyDeposit
                     , UnRegDRepTxCert topDRep dRepDeposit
                     ]
                & subTransactionsTxBodyL .~ [subTx]
          batchRefunds = ((2 :: Int) <×> keyDeposit) <> ((2 :: Int) <×> dRepDeposit)
      expectConsumed topTx $ inject batchRefunds
      checkRefundCalculation (topTx ^. bodyTxL) batchRefunds (keyDeposit <> dRepDeposit)
      submitTx_ topTx

  describe "Value preservation" $ do
    let mkSubTx :: BatchAmounts -> ImpTestM era (Tx SubTx era)
        mkSubTx BatchAmounts {..} = do
          txIn <- txInWithFunds baSubTxIn
          txOut <- mkTxOut baSubTxOut
          account <- registerAccountAddress
          pure $
            mkBasicTx $
              mkBasicTxBody
                & inputsTxBodyL .~ [txIn]
                & outputsTxBodyL .~ [txOut]
                & directDepositsTxBodyL .~ DirectDeposits [(account, baSubDirectDeposit)]

    let mkTopTx :: BatchAmounts -> ImpTestM era (Tx TopTx era)
        mkTopTx amounts@BatchAmounts {..} = do
          txIn <- txInWithFunds baTopTxIn
          txOut <- mkTxOut baTopTxOut
          account <- registerAccountAddress
          fundAccountBalance account baTopWithdrawal
          subTx <- mkSubTx amounts
          pure $
            mkBasicTx $
              mkBasicTxBody
                & inputsTxBodyL .~ [txIn]
                & outputsTxBodyL .~ [txOut]
                & feeTxBodyL .~ baFee
                & withdrawalsTxBodyL .~ Withdrawals [(account, baTopWithdrawal)]
                & subTransactionsTxBodyL .~ OMap.singleton subTx

    let mkTopTxLegacyMode :: BatchAmounts -> Tx TopTx era -> ImpTestM era (Tx TopTx era)
        mkTopTxLegacyMode BatchAmounts {..} tx = do
          scriptTxIn <- produceScriptAt (hashPlutusScript $ alwaysSucceedsWithDatum SPlutusV3) baScriptTxIn
          pure $
            tx
              & bodyTxL . inputsTxBodyL <>~ Set.singleton scriptTxIn
              & bodyTxL . feeTxBodyL <>~ baScriptTxIn

    let mkTopTxLegacyModePhase2Invalid :: BatchAmounts -> Tx TopTx era -> ImpTestM era (Tx TopTx era)
        mkTopTxLegacyModePhase2Invalid BatchAmounts {..} tx = do
          scriptTxIn <- produceScriptAt (hashPlutusScript $ alwaysFailsWithDatum SPlutusV3) baScriptTxIn
          pure $
            tx
              & bodyTxL . inputsTxBodyL <>~ Set.singleton scriptTxIn
              & bodyTxL . feeTxBodyL <>~ baScriptTxIn

    it "tx balanced across the batch and at the top level - normal mode" $ do
      amounts <- genFullyBalancedAmounts
      topTx <- mkTopTx amounts
      withFixup noBalanceFixup $ submitTx_ topTx

    it "tx balanced across the batch and at the top level - legacy mode" $ do
      amounts <- genFullyBalancedAmounts
      topTx <- mkTopTx amounts
      topTxLegacy <- mkTopTxLegacyMode amounts topTx
      withFixup noBalanceFixup $ submitTx_ topTxLegacy

    it "tx balanced across the batch and at the top level - legacy mode, phase2 invalid" $ do
      amounts <- genFullyBalancedAmounts
      topTxInvalid <- mkTopTxLegacyModePhase2Invalid amounts =<< mkTopTx amounts
      withFixup noBalanceFixup $ submitPhase2Invalid_ topTxInvalid

    it "tx balanced across the batch and unbalanced at the top level - normal mode" $ do
      amounts <- genBatchOnlyBalancedAmounts
      topTx <- mkTopTx amounts
      withFixup noBalanceFixup $ submitTx_ topTx

    it "tx balanced across the batch and unbalanced at the top level - legacy mode" $ do
      amounts <- genBatchOnlyBalancedAmounts
      topTx <- mkTopTx amounts
      topTxLegacy <- mkTopTxLegacyMode amounts topTx
      let balances = batchBalances True amounts
      withFixup noBalanceFixup $
        submitFailingTx
          topTxLegacy
          [ injectFailure $
              ValueNotConservedInLegacyMode
                Mismatch
                  { mismatchSupplied = inject (bbTopConsumed balances)
                  , mismatchExpected = inject (bbTopProduced balances)
                  }
          ]

    it "tx balanced at the top level and unbalanced across the batch - normal mode" $ do
      amounts <- genTopOnlyBalancedAmounts
      topTx <- mkTopTx amounts
      let balances = batchBalances False amounts
      withFixup noBalanceFixup $
        submitFailingTx
          topTx
          [ injectFailure $
              ValueNotConservedUTxO
                Mismatch
                  { mismatchSupplied = inject (bbBatchConsumed balances)
                  , mismatchExpected = inject (bbBatchProduced balances)
                  }
          ]
    it "tx balanced at the top level and unbalanced across the batch - legacy mode" $ do
      amounts <- genTopOnlyBalancedAmounts
      topTx <- mkTopTx amounts
      topTxLegacy <- mkTopTxLegacyMode amounts topTx
      let balances = batchBalances True amounts
      withFixup noBalanceFixup $
        submitFailingTx
          topTxLegacy
          [ injectFailure $
              ValueNotConservedUTxO
                Mismatch
                  { mismatchSupplied = inject (bbBatchConsumed balances)
                  , mismatchExpected = inject (bbBatchProduced balances)
                  }
          ]

    it "tx unbalanced across the batch and at the top level - normal mode" $ do
      amounts <- genFullyUnbalancedAmounts
      topTx <- mkTopTx amounts
      let balances = batchBalances False amounts
      withFixup noBalanceFixup $
        submitFailingTx
          topTx
          [ injectFailure $
              ValueNotConservedUTxO
                Mismatch
                  { mismatchSupplied = inject (bbBatchConsumed balances)
                  , mismatchExpected = inject (bbBatchProduced balances)
                  }
          ]

    it "tx unbalanced across the batch and at the top level - legacy mode" $ do
      amounts <- genFullyUnbalancedAmounts
      topTx <- mkTopTx amounts
      topTxLegacy <- mkTopTxLegacyMode amounts topTx
      let balances = batchBalances True amounts
      withFixup noBalanceFixup $
        submitFailingTx
          topTxLegacy
          [ injectFailure $
              ValueNotConservedUTxO
                Mismatch
                  { mismatchSupplied = inject (bbBatchConsumed balances)
                  , mismatchExpected = inject (bbBatchProduced balances)
                  }
          , injectFailure $
              ValueNotConservedInLegacyMode
                Mismatch
                  { mismatchSupplied = inject (bbTopConsumed balances)
                  , mismatchExpected = inject (bbTopProduced balances)
                  }
          ]

    it "a failing phase-1 check suppresses the script failure" $ do
      pp <- getsPParams id
      amounts <- do
        balanced <- genFullyBalancedAmounts
        pure balanced {baTopTxIn = baTopTxIn balanced <> pp ^. ppPoolDepositL}

      poolKh <- freshKeyHash
      poolParams <- freshPoolParams poolKh =<< registerAccountAddress
      let addPoolCert :: forall l. Tx l era -> Tx l era
          addPoolCert = bodyTxL . certsTxBodyL .~ [RegPoolTxCert poolParams]

      topTx <- mkTopTx amounts
      -- the sub-transaction registers the pool, the top-level transaction re-registers it
      withCerts <- traverseSubTxs (pure . addPoolCert) (addPoolCert topTx)
      withFailingScript <- mkTopTxLegacyModePhase2Invalid amounts withCerts

      -- exactly one failure: no `ValidationTagMismatch` alongside it
      let balances = batchBalances True amounts
      withFixup noBalanceFixup $
        submitFailingTx
          withFailingScript
          [ injectFailure $
              ValueNotConservedInLegacyMode
                Mismatch
                  { mismatchSupplied = inject (bbTopConsumed balances)
                  , mismatchExpected = inject (bbTopProduced balances)
                  }
          ]

    describe "fixup function for balancing subtransactions" $ do
      it "top-only balanced - normal mode" $ do
        amounts <- genTopOnlyBalancedAmounts
        topTx <- mkTopTx amounts
        balanced <- balanceSubTransactions topTx
        withFixup noBalanceFixup $ submitTx_ balanced

      it "top-only balanced - legacy mode" $ do
        amounts <- genTopOnlyBalancedAmounts
        topTx <- mkTopTx amounts
        topTxLegacy <- mkTopTxLegacyMode amounts topTx
        balanced <- balanceSubTransactions topTxLegacy
        withFixup noBalanceFixup $ submitTx_ balanced

      it "balanced on both levels keeps it balanced" $ do
        amounts <- genFullyBalancedAmounts
        topTx <- mkTopTx amounts
        balanced <- balanceSubTransactions topTx
        withFixup noBalanceFixup $ submitTx_ balanced

  describe "minFee calculation" $ do
    it "reference scripts in subtransactions, as reference inputs" $ do
      scripts <- freshNativeScriptsWithDuplicates
      refIns <- produceRefScripts (NE.fromList scripts)
      topTx <- mkTopTxWithDistinctSubTxs [mkTxWithInputsAndRefInputs [] (NE.toList refIns)]
      expectRefScriptsFee topTx scripts

    it "reference scripts in subtransactions, as spend inputs" $ do
      scripts <- freshNativeScriptsWithDuplicates
      refIns <- produceRefScripts (NE.fromList scripts)
      topTx <- mkTopTxWithDistinctSubTxs [mkTxWithInputsAndRefInputs (NE.toList refIns) []]
      expectRefScriptsFee topTx scripts

    it "reference scripts in subtransactions, same txIn as both input and refInput" $ do
      script <- freshNativeScript
      refIn <- produceRefScript script
      topTx <- mkTopTxWithDistinctSubTxs [mkTxWithInputsAndRefInputs [refIn] [refIn]]
      expectRefScriptsFee
        topTx
        -- counted just once
        [script]

    it "reference scripts at both levels" $ do
      topScripts <- freshNativeScriptsWithDuplicates
      subScripts <- freshNativeScriptsWithDuplicates
      topRefIns <- produceRefScripts (NE.fromList topScripts)
      subRefIns <- produceRefScripts (NE.fromList subScripts)
      topTx <- mkTopTxWithDistinctSubTxs [mkTxWithInputsAndRefInputs [] (NE.toList subRefIns)]
      expectRefScriptsFee
        ( topTx
            & bodyTxL . referenceInputsTxBodyL .~ Set.fromList (NE.toList topRefIns)
            & bodyTxL . inputsTxBodyL .~ Set.fromList (NE.toList topRefIns)
        )
        (topScripts <> subScripts)

    it "the same reference script at both levels" $ do
      script <- freshNativeScript
      topRefIn :| [subRefIn] <- produceRefScripts (script :| [script])
      topTx <- mkTopTxWithDistinctSubTxs [mkTxWithInputsAndRefInputs [] [subRefIn]]
      expectRefScriptsFee
        (topTx & bodyTxL . referenceInputsTxBodyL .~ [topRefIn])
        [script, script]

    it "reference scripts on collateral inputs are not paid for" $ do
      subScript <- freshNativeScript
      collateralScript <- freshNativeScript
      subRefIn :| [] <- produceRefScripts (subScript :| [])
      collateralIn :| [] <- produceRefScripts (collateralScript :| [])
      topTx <- mkTopTxWithDistinctSubTxs [mkTxWithInputsAndRefInputs [] [subRefIn]]
      expectRefScriptsFee
        (topTx & bodyTxL . collateralInputsTxBodyL .~ [collateralIn])
        [subScript]

    it "fee does not cover a sub-tx's reference scripts" $ do
      -- large enough that the reference script charge exceeds the 10% padding `fixupFees` adds
      modifyPParams $ ppMinFeeRefScriptCostPerByteL .~ (100_000 %! 1)
      pp <- getsPParams id
      let freshTopTx = do
            refIn <- freshFundedTxIn
            pure $ mkTopTxWithSubTxs [mkTxWithInputsAndRefInputs [] [refIn]]

      submitTx_ =<< freshTopTx

      topTx <- freshTopTx
      plutus <- mkPlutusScript $ alwaysSucceedsWithDatum SPlutusV4
      actualRefTxIn <- produceRefScript (fromPlutusScript plutus)

      -- we replace the reference inputs with ones that actually point to scripts only after the fixup
      -- so that they are not included by the minFee calculation
      withPostFixupSubTxs (replaceRefInputs [actualRefTxIn]) $ do
        submitFailingTxM topTx $ \fixedUpTx -> do
          pure
            [ injectFailure $
                FeeTooSmallUTxO
                  Mismatch
                    { mismatchSupplied = fixedUpTx ^. bodyTxL . feeTxBodyL
                    , mismatchExpected = getMinFeeTx pp fixedUpTx (originalBytesSize (fromPlutusScript plutus))
                    }
            ]

    it "fee covers just one of duplicate reference scripts" $ do
      modifyPParams $ ppMinFeeRefScriptCostPerByteL .~ (100_000 %! 1)
      pp <- getsPParams id
      plutus <- mkPlutusScript $ alwaysSucceedsWithDatum SPlutusV4
      let duplicationFactor = 3
          refScript = fromPlutusScript plutus
          -- the sub-transaction references the script once, so the fixup pays for one copy
          freshTopTx = do
            refIn <- produceRefScript refScript
            pure $ mkTopTxWithSubTxs [mkTxWithInputsAndRefInputs [] [refIn]]

      -- one occurrence: the fee the fixup paid covers it
      submitTx_ =<< freshTopTx

      -- the same script at three inputs, at that same fee: rejected, because every
      -- occurrence needs to be is paid for.
      topTx <- freshTopTx
      actualRefTxIns <- produceRefScripts (NE.fromList (replicate duplicationFactor refScript))
      withPostFixupSubTxs (replaceRefInputs actualRefTxIns) $
        submitFailingTxM topTx $ \fixedUpTx -> do
          pure
            [ injectFailure $
                FeeTooSmallUTxO
                  Mismatch
                    { mismatchSupplied = fixedUpTx ^. bodyTxL . feeTxBodyL
                    , mismatchExpected =
                        getMinFeeTx pp fixedUpTx (duplicationFactor * originalBytesSize refScript)
                    }
            ]

    it "fee does not cover a sub-tx's reference scripts - duplicate scripts in sub-tx" $ do
      modifyPParams $ ppMinFeeRefScriptCostPerByteL .~ (100_000 %! 1)
      pp <- getsPParams id
      let duplicationFactor = 3
      let freshTopTx = do
            refIns <- replicateM duplicationFactor freshFundedTxIn
            pure $ mkTopTxWithSubTxs [mkTxWithInputsAndRefInputs [] refIns]

      submitTx_ =<< freshTopTx

      topTx <- freshTopTx
      plutus <- mkPlutusScript $ alwaysSucceedsWithDatum SPlutusV4
      actualRefTxIns <-
        produceRefScripts (NE.fromList (replicate duplicationFactor (fromPlutusScript plutus)))

      withPostFixupSubTxs (replaceRefInputs actualRefTxIns) $ do
        submitFailingTxM topTx $ \fixedUpTx -> do
          pure
            [ injectFailure $
                FeeTooSmallUTxO
                  Mismatch
                    { mismatchSupplied = fixedUpTx ^. bodyTxL . feeTxBodyL
                    , mismatchExpected =
                        getMinFeeTx
                          pp
                          fixedUpTx
                          -- the fee is expected to cover each of the duplicate scripts
                          (duplicationFactor * originalBytesSize (fromPlutusScript plutus))
                    }
            ]

    it "fee does not cover a sub-tx's reference scripts - duplicate scripts across levels" $ do
      modifyPParams $ ppMinFeeRefScriptCostPerByteL .~ (100_000 %! 1)
      pp <- getsPParams id
      let duplicationFactor = 3
      let freshTopTx = do
            subRefIns <- replicateM duplicationFactor freshFundedTxIn
            topRefIns <- replicateM duplicationFactor freshFundedTxIn
            pure $
              mkTopTxWithSubTxs [mkTxWithInputsAndRefInputs [] subRefIns]
                & bodyTxL . referenceInputsTxBodyL .~ Set.fromList topRefIns

      submitTx_ =<< freshTopTx

      topTx <- freshTopTx
      plutus <- mkPlutusScript $ alwaysSucceedsWithDatum SPlutusV4
      actualTopRefTxIns <-
        produceRefScripts (NE.fromList (replicate duplicationFactor (fromPlutusScript plutus)))
      actualSubRefTxIns <-
        produceRefScripts (NE.fromList (replicate duplicationFactor (fromPlutusScript plutus)))

      withPostFixup
        (traverseSubTxs (replaceRefInputs actualSubRefTxIns) >=> replaceRefInputs actualTopRefTxIns)
        $ submitFailingTxM topTx
        $ \fixedUpTx -> do
          pure
            [ injectFailure $
                FeeTooSmallUTxO
                  Mismatch
                    { mismatchSupplied = fixedUpTx ^. bodyTxL . feeTxBodyL
                    , mismatchExpected =
                        getMinFeeTx
                          pp
                          fixedUpTx
                          (2 * duplicationFactor * originalBytesSize (fromPlutusScript plutus))
                    }
            ]

    it "execution units from subtransaction redeemers are accounted for in minFee" $ do
      modifyPParams $ ppTxFeePerByteL .~ CoinPerByte mempty
      pp <- getsPParams id
      exUnits <- (ExUnits 1 1 <>) <$> arbitrary
      let mkTxWithRedeemer :: Typeable l => ImpTestM era (Tx l era)
          mkTxWithRedeemer = do
            txIn <- produceScript . hashPlutusScript $ alwaysSucceedsWithDatum SPlutusV4
            dt <- arbitrary
            pure $
              mkBasicTx mkBasicTxBody
                & bodyTxL . inputsTxBodyL .~ [txIn]
                & witsTxL . rdmrsTxWitsL . unRedeemersL %~ Map.insert (mkSpendingPurpose (AsIx 0)) (dt, exUnits)
      subTxWithRedeemer <- mkTxWithRedeemer @SubTx
      utxo <- getUTxO

      let feeTxWithSubTxWithRedeemers =
            getMinFeeTxUtxo pp (mkTopTxWithSubTxs [subTxWithRedeemer]) utxo
      let feeTxWithSubTxNoRedeemers =
            getMinFeeTxUtxo pp (mkTopTxWithSubTxs [mkBasicTx mkBasicTxBody]) utxo
      let diff = feeTxWithSubTxWithRedeemers <-> feeTxWithSubTxNoRedeemers

      diff `shouldNotBe` mempty
      prices <- getsPParams ppPricesL
      diff `shouldBe` txscriptfee prices exUnits

  describe "OutsideForecast" $ do
    let mkPlutusTx :: SlotNo -> ImpTestM era (Tx TopTx era)
        mkPlutusTx upperBound = do
          txIn <- produceScript . hashPlutusScript $ alwaysSucceedsWithDatum SPlutusV4
          fixupTx $
            mkBasicTx mkBasicTxBody
              & bodyTxL . inputsTxBodyL .~ [txIn]
              & bodyTxL . vldtTxBodyL .~ ValidityInterval SNothing (SJust upperBound)

    it "accepts a Plutus tx whose upper bound is the last slot before the forecast horizon" $ do
      currentSlot <- gets (^. impCurSlotNoG)
      let horizon = currentSlot + 10
      tx <- mkPlutusTx (horizon - 1)
      withForecastHorizon horizon . withNoFixup $ submitTx_ tx

    disableInConformanceIt "rejects a Plutus tx whose upper bound is at the forecast horizon" $ do
      currentSlot <- gets (^. impCurSlotNoG)
      let horizon = currentSlot + 10
      tx <- mkPlutusTx horizon
      withForecastHorizon horizon $ do
        globals <- gets (^. impGlobalsL)
        err <- expectLeft $ epochInfoSlotToUTCTime (epochInfo globals) (systemStart globals) horizon
        withNoFixup $
          submitFailingTx
            tx
            [ injectFailure $ OutsideForecast @era horizon
            , injectFailure $
                Conway.CollectErrors [BadTranslation . inject $ TimeTranslationPastHorizon @era err]
            ]
  where
    submitInAllModes :: HasCallStack => ImpTestM era (Tx TopTx era) -> ImpTestM era ()
    submitInAllModes genTx = do
      submitTx_ =<< genTx
      submitTx_ =<< switchTxToLegacyMode =<< genTx
      submitPhase2Invalid_ =<< switchTxToPhase2InvalidLegacyMode =<< genTx
    -- TODO add switchTxToFailing, after Plutus V4 support is complete
    registerPoolTxWithSubTxs ::
      [KeyHash StakePool] -> -- top's pool certs
      [[KeyHash StakePool]] -> -- one sub-tx per inner list, with one pool cert per key
      ImpTestM era (Tx TopTx era)
    registerPoolTxWithSubTxs topKhs subKhs = do
      top <- registerPoolTx @TopTx topKhs
      subs <- traverse (registerPoolTx @SubTx) subKhs
      pure $ top & bodyTxL . subTransactionsTxBodyL .~ OMap.fromFoldable subs
    registerPoolTx :: forall l. Typeable l => [KeyHash StakePool] -> ImpTestM era (Tx l era)
    registerPoolTx khPools = do
      certs <-
        traverse
          ( \khPool ->
              RegPoolTxCert @era <$> (freshPoolParams khPool =<< registerAccountAddress)
          )
          khPools
      pure $ mkBasicTx mkBasicTxBody & bodyTxL . certsTxBodyL .~ StrictSeq.fromList certs
    expectProduced :: Tx TopTx era -> Value era -> ImpTestM era ()
    expectProduced tx expected = do
      pp <- getsPParams id
      pState <- getPState
      produced pp pState (tx ^. bodyTxL) `shouldBe` expected

    expectConsumed :: Tx TopTx era -> Value era -> ImpTestM era ()
    expectConsumed tx expected = do
      pp <- getsPParams id
      utxo <- getUTxO
      dijkstraConsumed pp utxo (tx ^. bodyTxL) `shouldBe` expected

    -- Check that `certsTotalDepositsTxBody` (used to set deposits in `UTxOState` and `AdaPots` calculations)
    -- returns the batch deposits, while `getTotalDepositsTxBody` returns the top-level deposits
    checkDepositCalculation topBody batchDeposits topLevelDeposits = do
      pp <- getsPParams id
      certState <- getsNES $ nesEsL . esLStateL . lsCertStateL
      AdaPots.proDeposits (AdaPots.producedTxBody topBody pp certState)
        `shouldBe` batchDeposits
      let isPoolReg = (`Map.member` (certState ^. certPStateL . psStakePoolsL))
      getTotalDepositsTxBody pp isPoolReg topBody `shouldBe` topLevelDeposits

    -- Check that `certsTotalRefundsTxBody` (used to update the deposits in `UTxOState` and in
    -- `AdaPots` calculations) returns the batch refunds, while `getTotalRefundsTxBody` returns
    -- the top-level refunds
    checkRefundCalculation topBody batchRefunds topLevelRefunds = do
      pp <- getsPParams id
      certState <- getsNES $ nesEsL . esLStateL . lsCertStateL
      utxo <- getUTxO
      AdaPots.conRefunds (AdaPots.consumedTxBody topBody pp certState utxo)
        `shouldBe` batchRefunds
      -- refunds do not depend on the state, hence the deposit lookup is irrelevant
      getTotalRefundsTxBody pp (const Nothing) topBody `shouldBe` topLevelRefunds

    freshRegisteredStakeCred = do
      cred <- KeyHashObj <$> freshKeyHash
      cred <$ registerStakeCredential cred

    -- An account with a freshly funded, non-zero balance
    freshFundedAccount = do
      account <- registerAccountAddress
      amount <- (Coin 1 <>) <$> arbitrary
      fundAccountBalance account amount
      pure (account, amount)

    freshTxOut = do
      pp <- getsPParams id
      addr <- freshKeyAddr_
      amount <- arbitrary @Coin
      pure $ ensureMinCoinTxOut pp (mkBasicTxOut addr (inject amount))
    fundAccountBalance :: AccountAddress -> Coin -> ImpTestM era ()
    fundAccountBalance account amount = do
      submitAnyTx_ $
        mkBasicTx $
          mkBasicTxBody
            & directDepositsTxBodyL .~ DirectDeposits [(account, amount)]
    txInWithFunds :: Coin -> ImpTestM era TxIn
    txInWithFunds amount = freshKeyAddr_ >>= \a -> sendCoinTo a amount
    mkTxOut :: Coin -> ImpTestM era (TxOut era)
    mkTxOut amount = freshKeyAddr_ >>= \a -> pure $ mkBasicTxOut a (inject amount)
    produceScriptAt :: ScriptHash -> Coin -> ImpTestM era TxIn
    produceScriptAt scriptHash amount = do
      let addr = mkAddr scriptHash StakeRefNull
      let tx =
            mkBasicTx mkBasicTxBody
              & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut addr (inject amount)]
      txInAt 0 <$> submitTx tx
    -- Check that the minimum fee accounts for exactly `scripts` worth of reference
    -- script bytes.
    expectRefScriptsFee :: HasCallStack => Tx TopTx era -> [Script era] -> ImpTestM era ()
    expectRefScriptsFee tx scripts = do
      pp <- getsPParams id
      utxo <- getUTxO
      let refScriptsSize = sum $ originalBytesSize <$> scripts
          costPerByte = pp ^. ppMinFeeRefScriptCostPerByteL

      -- the ledger counted our scripts' bytes: the same fee function on both sides,
      -- so the size is all that can differ
      getMinFeeTxUtxo pp tx utxo `shouldBe` getMinFeeTx pp tx refScriptsSize
      -- the only difference between the two fee computations is the reference scripts,
      -- so the difference between them is exactly what was charged for them
      (getMinFeeTxUtxo pp tx utxo <-> getShelleyMinFeeTxUtxo pp tx)
        `shouldBe` Coin
          -- our scripts fit in the first tier, where the price is a flat rate per byte
          (floor $ fromIntegral @Int @Rational refScriptsSize * unboundRational costPerByte)
    freshNativeScript :: ImpTestM era (Script era)
    freshNativeScript = fromNativeScript . RequireSignature <$> freshKeyHash
    freshNativeScriptsWithDuplicates = do
      m <- choose (1, 5)
      n <- choose (0, 3)
      let freshNativeScripts = replicateM m freshNativeScript
          duplicateNativeScripts = replicate n <$> freshNativeScript
      (<>) <$> freshNativeScripts <*> duplicateNativeScripts
    replaceRefInputs :: NonEmpty TxIn -> Tx l era -> ImpTestM era (Tx l era)
    replaceRefInputs refIns tx =
      rederiveAddrTxWits $ tx & bodyTxL . referenceInputsTxBodyL .~ Set.fromList (NE.toList refIns)

noBalanceFixup ::
  ( HasCallStack
  , DijkstraEraImp era
  ) =>
  Tx TopTx era ->
  ImpTestM era (Tx TopTx era)
noBalanceFixup =
  fixupSubTransactions
    >=> addNativeScriptTxWits
    >=> fixupAuxDataHash
    >=> addCollateralInput
    >=> fixupScriptWits
    >=> fixupOutputDatums
    >=> fixupDatums
    >=> fixupRedeemerIndices
    >=> fixupTxOuts
    >=> fixupCollateralReturn
    >=> fixupRedeemers
    >=> fixupPPHash
    >=> updateAddrTxWits

-- A template for creating a transaction with exactly one subtransaction,
-- with values for different fields that contribute to consumed and produced.
data BatchAmounts = BatchAmounts
  { baSubTxIn :: Coin
  , baSubTxOut :: Coin
  , baSubDirectDeposit :: Coin
  , baTopTxIn :: Coin
  , baTopWithdrawal :: Coin
  , baTopTxOut :: Coin
  , baFee :: Coin
  , baScriptTxIn :: Coin
  }

genBatchOnlyBalancedAmounts :: ImpTestM era BatchAmounts
genBatchOnlyBalancedAmounts = do
  -- we are restricted in the lower bound by min utxo size
  m <- Coin <$> choose (1_000_000, 2_000_000)
  pure $ mkAmounts m
  where
    mkAmounts m =
      -- These values create an unbalanced sub-transaction, with:
      --      consumed = subTxIn   = 1
      --      produced = subTxOut + subDirectDeposit  =  2 + 3
      -- and an unbalanced top transaction, with:
      --      consumed = topTxIn + topWithdrawal = 8 + 5
      --      produced = topTxOut + fee    = 6 + 3
      -- Legacy variant adds scriptTxIn on both sides (input + fee)
      -- On the batch level, the transaction is balancing out.
      let amounts =
            BatchAmounts
              { baSubTxIn = (1 :: Int) <×> m
              , baSubTxOut = (2 :: Int) <×> m
              , baSubDirectDeposit = (3 :: Int) <×> m
              , baTopTxIn = (8 :: Int) <×> m
              , baTopWithdrawal = (5 :: Int) <×> m
              , baTopTxOut = (6 :: Int) <×> m
              , baFee = (3 :: Int) <×> m
              , baScriptTxIn = (4 :: Int) <×> m
              }
       in assertBatchBalanced amounts

-- Amounts for a transaction that balances out both at batch level, and at top level
genFullyBalancedAmounts :: ImpTestM era BatchAmounts
genFullyBalancedAmounts = do
  batchBalanced@BatchAmounts {..} <- genBatchOnlyBalancedAmounts
  let BatchBalances {..} = batchBalances False batchBalanced
      mismatch = bbTopConsumed <-> bbTopProduced
      fullyBalanced =
        batchBalanced
          { -- because the batch is balanced, we can fix both top and sub balances with the same `mismatch`
            baTopTxOut = baTopTxOut <> mismatch
          , baSubTxIn = baSubTxIn <> mismatch
          }
  pure $
    fullyBalanced
      & assertBatchBalanced
      & assertTopBalanced
      & assertSubBalanced

-- Amounts for a transaction that doesn't balance out - neither at top or batch level
genFullyUnbalancedAmounts :: ImpTestM era BatchAmounts
genFullyUnbalancedAmounts = do
  balanced@BatchAmounts {..} <- genFullyBalancedAmounts
  extra <- Coin . getPositive <$> arbitrary
  pure $ balanced {baTopTxIn = baTopTxIn <> extra}

genTopOnlyBalancedAmounts :: ImpTestM era BatchAmounts
genTopOnlyBalancedAmounts = do
  balanced@BatchAmounts {..} <- genFullyBalancedAmounts
  extra <- Coin . getPositive <$> arbitrary
  pure $ balanced {baSubTxIn = baSubTxIn <> extra}

data BatchBalances = BatchBalances
  { bbSubConsumed :: Coin
  , bbSubProduced :: Coin
  , bbTopConsumed :: Coin
  , bbTopProduced :: Coin
  , bbBatchConsumed :: Coin
  , bbBatchProduced :: Coin
  }

assertBatchBalanced :: HasCallStack => BatchAmounts -> BatchAmounts
assertBatchBalanced ba
  | bbBatchConsumed bb == bbBatchProduced bb = ba
  | otherwise =
      error $
        "Impossible: batch amounts are not balanced: consumed = "
          <> show (bbBatchConsumed bb)
          <> ", produced = "
          <> show (bbBatchProduced bb)
  where
    bb = batchBalances False ba

assertTopBalanced :: HasCallStack => BatchAmounts -> BatchAmounts
assertTopBalanced ba
  | bbTopConsumed bb == bbTopProduced bb = ba
  | otherwise =
      error $
        "Impossible: top transaction amounts are not balanced: consumed = "
          <> show (bbTopConsumed bb)
          <> ", produced = "
          <> show (bbTopProduced bb)
  where
    bb = batchBalances False ba

assertSubBalanced :: HasCallStack => BatchAmounts -> BatchAmounts
assertSubBalanced ba
  | bbSubConsumed bb == bbSubProduced bb = ba
  | otherwise =
      error $
        "Impossible: sub-transaction amounts are not balanced: consumed = "
          <> show (bbSubConsumed bb)
          <> ", produced = "
          <> show (bbSubProduced bb)
  where
    bb = batchBalances False ba

batchBalances :: Bool -> BatchAmounts -> BatchBalances
batchBalances isLegacy BatchAmounts {..} =
  let script = if isLegacy then baScriptTxIn else mempty
      subConsumed = baSubTxIn
      subProduced = baSubTxOut <> baSubDirectDeposit
      topConsumed = baTopTxIn <> baTopWithdrawal <> script
      topProduced = baTopTxOut <> baFee <> script
   in BatchBalances
        { bbSubConsumed = subConsumed
        , bbSubProduced = subProduced
        , bbTopConsumed = topConsumed
        , bbTopProduced = topProduced
        , bbBatchConsumed = subConsumed <> topConsumed
        , bbBatchProduced = subProduced <> topProduced
        }

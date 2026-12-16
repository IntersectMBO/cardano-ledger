{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Imp.UtxosSpec (spec) where

import Cardano.Base.Typeable (Typeable)
import Cardano.Ledger.Address (
  AccountAddress,
  Addr (..),
  DirectDeposits (..),
  Withdrawals (..),
  accountAddressCredentialL,
 )
import Cardano.Ledger.Allegra.Scripts (invalidBeforeL, invalidHereAfterL)
import Cardano.Ledger.Alonzo.Plutus.TxInfo (transAssetName, transPolicyID)
import Cardano.Ledger.Alonzo.Scripts (eraLanguages)
import Cardano.Ledger.Alonzo.TxWits (unRedeemersL)
import Cardano.Ledger.BaseTypes (
  EpochInterval (..),
  Exclusive (..),
  Inclusive (..),
  Mismatch (..),
  StrictMaybe (..),
  addEpochInterval,
 )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway.Governance (
  GovAction (..),
  Vote (..),
  Voter (..),
  VotingProcedure (..),
  VotingProcedures (..),
  constitutionGovStateL,
  constitutionGuardrailsScriptHashL,
 )
import qualified Cardano.Ledger.Conway.Rules as Conway
import Cardano.Ledger.Conway.TxCert (Delegatee (..))
import Cardano.Ledger.Credential (Credential (..), StakeReference (..))
import Cardano.Ledger.Dijkstra.Core (
  AllegraEraTxBody (..),
  AlonzoEraTxWits (..),
  AsIx (..),
  BabbageEraTxBody (..),
  BabbageEraTxOut (..),
  ConwayEraTxBody (..),
  DijkstraEraTxBody (..),
  EraScript (..),
  EraTx (..),
  EraTxBody (..),
  EraTxOut (..),
  EraTxWits (..),
  InjectRuleFailure (..),
  MaryEraTxBody (..),
  Tx,
  TxLevel (..),
  TxOut,
  coinTxOutL,
  emptyPParamsUpdate,
  ppDRepDepositL,
  ppKeyDepositL,
  ppMaxTxExUnitsL,
  ppuGovActionLifetimeL,
  pattern DelegTxCert,
  pattern GuardingPurpose,
  pattern MintingPurpose,
  pattern RegDRepTxCert,
  pattern RegDepositTxCert,
  pattern UnRegDRepTxCert,
  pattern UnRegDepositTxCert,
 )
import Cardano.Ledger.Dijkstra.Rules (
  DijkstraUtxoPredFailure (..),
  DijkstraUtxowPredFailure (..),
  EntitiesPredFailure (..),
 )
import Cardano.Ledger.Dijkstra.Scripts (
  AccountBalanceInterval (..),
  AccountBalanceIntervals (..),
  pattern RequireGuard,
 )
import Cardano.Ledger.Dijkstra.TxInfo (transTxInV4, transTxOutV4)
import Cardano.Ledger.Dijkstra.UTxO (dijkstraConsumed)
import Cardano.Ledger.Hashes (ScriptHash, hashAnnotated)
import Cardano.Ledger.Keys (KeyHash, KeyRole (..), asWitness, witVKeyHash)
import Cardano.Ledger.Mary.Value (
  AssetName,
  MaryValue (..),
  MultiAsset (..),
  PolicyID (..),
  multiAssetFromList,
 )
import Cardano.Ledger.Plutus (
  Data (..),
  ExUnits (..),
  Language (..),
  PlutusLanguage,
  SLanguage,
  hashPlutusScript,
  transCred,
  transScriptHash,
  withSLanguage,
 )
import Cardano.Ledger.Plutus.Data (Datum (..), dataToBinaryData)
import Cardano.Ledger.Plutus.TxInfo (TxOutSource (..), transKeyHash)
import Cardano.Ledger.Shelley.LedgerState (epochStateGovStateL, nesELL, nesEsL)
import Cardano.Ledger.Shelley.Scripts (
  pattern RequireAllOf,
  pattern RequireMOf,
  pattern RequireSignature,
 )
import Cardano.Ledger.Shelley.UTxO (produced)
import Cardano.Ledger.Slot (SlotNo)
import Cardano.Ledger.Tools (ensureMinCoinTxOut)
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Ledger.Val (inject, (<->))
import Control.Monad (replicateM, (>=>))
import Control.Monad.State (gets)
import Data.Foldable (fold, toList)
import qualified Data.Map.NonEmpty as NEM
import qualified Data.Map.Strict as Map
import qualified Data.OSet.Strict as OSet
import Data.Ratio ((%))
import qualified Data.Sequence.Strict as SSeq
import qualified Data.Set as Set
import qualified Data.Set.NonEmpty as NES
import Lens.Micro ((%~), (&), (.~), (<&>), (<>~), (^.))
import qualified PlutusLedgerApi.Common as P
import qualified PlutusLedgerApi.V4 as PV4
import Test.Cardano.Ledger.Common (SpecWith, describe, forM_, it)
import Test.Cardano.Ledger.Core.KeyPair (mkAddr, mkWitnessesVKey)
import Test.Cardano.Ledger.Core.Utils (txInAt)
import Test.Cardano.Ledger.Dijkstra.ImpTest (
  DijkstraEraImp,
  ImpInit,
  ImpTestM,
  LedgerSpec,
  expectDRepRegistered,
  expectStakeCredRegistered,
  fixupPPHash,
  freshKeyAddrNoPtr_,
  freshKeyHash,
  getAccountAddressFor,
  getAccountBalance,
  getKeyPair,
  getPState,
  getUTxO,
  getsNES,
  getsPParams,
  impAddNativeScript,
  impAddPlutusScript,
  impCurSlotNoG,
  impEpochFirstSlot,
  impGetUTxO,
  impSlotToPOSIXTime,
  mkParameterChangeGovAction,
  mkProposal,
  mkTopTxWithSubTxs,
  modifyNES,
  passNEpochs,
  rederiveAddrTxWits,
  registerPool,
  registerStakeCredential,
  sendCoinTo,
  submitFailingTx,
  submitFailingTxM,
  submitGovAction,
  submitPhase2Invalid_,
  submitTxAnn,
  submitTxAnn_,
  withPostFixup,
 )
import Test.Cardano.Ledger.Imp.Common (choose, shouldBe, shouldReturn)
import Test.Cardano.Ledger.Plutus (PlutusArgs (..), applyPlutusParams)
import Test.Cardano.Ledger.Plutus.Examples (
  alwaysSucceedsNoDatum,
  inputSpendingGuard,
  mintBurnSameTxScript,
  oneShotNftPolicyScript,
  partialFillRfqScript,
  partialWithdrawalVestingScript,
  purposeIsWellformedNoDatum,
  treasuryPayeeGuardScript,
 )

spec :: forall era. DijkstraEraImp era => SpecWith (ImpInit (LedgerSpec era))
spec = describe "UTXOS" $ do
  describe "Plutus" $ do
    forM_ [l | l <- eraLanguages @era, l >= PlutusV4] $ \lang ->
      withSLanguage lang $ \slang -> do
        describe "purposeIsWellformedNoDatum" $ do
          it "Passes with guarding purpose" $ do
            let sh = hashPlutusScript $ purposeIsWellformedNoDatum slang
            submitTxAnn_ "Submit tx with a Plutus guard" $
              mkBasicTx mkBasicTxBody
                & bodyTxL . guardsTxBodyL .~ OSet.singleton (ScriptHashObj sh)
        -- Pre-Dijkstra, transactions which need to perform translation level
        -- validation (such as batcher transactions which process multiple order
        -- utxos in a single transaction) would use the withdraw-zero trick to
        -- perform tx level validation in order to save ExBudget.
        -- Dijkstra onwards, guard scripts can perform tx-level validation.
        -- This is better than the withdraw-zero trick because we don't need to
        -- perform stake credential registration and provide a deposit.
        --
        -- This scenario submits a tx which spends multiple script utxos that
        -- contain a specific protocol token. The script locking those utxos is
        -- also their guard: when spending, it only forwards validation to its
        -- guard execution, which verifies that each script utxo has the
        -- specific protocol token.

        -- This scenario shows the delegation mechanism, not a secure tx
        -- batcher. For example, a real batcher guard would also check that each
        -- order's owner is paid, in one pass over the inputs and outputs
        -- instead of one per spending script (which is why the withdraw-zero
        -- trick was used).
        describe "inputSpendingGuard" $ do
          let inputSpendingGuardScriptHash = hashPlutusScript $ inputSpendingGuard slang

              submitOrders :: Int -> Int -> ImpTestM era [TxIn]
              submitOrders nbOrdersWithToken nbOrdersWithoutToken = do
                let
                  protocolPolicyId = PolicyID $ hashPlutusScript $ alwaysSucceedsNoDatum slang
                  mkProtocolTokenMultiAsset = MultiAsset . Map.singleton protocolPolicyId . Map.singleton "protocol"
                  mkOrderTxOut = mkBasicTxOut (mkAddr inputSpendingGuardScriptHash StakeRefNull) . MaryValue mempty
                  orderTxOuts =
                    replicate nbOrdersWithToken (mkOrderTxOut $ mkProtocolTokenMultiAsset 1)
                      ++ replicate nbOrdersWithoutToken (mkOrderTxOut mempty)
                tx <-
                  submitTxAnn "Create order UTxOs" $
                    mkBasicTx mkBasicTxBody
                      & bodyTxL . mintTxBodyL .~ mkProtocolTokenMultiAsset (toInteger nbOrdersWithToken)
                      & bodyTxL . outputsTxBodyL .~ SSeq.fromList orderTxOuts
                pure [txInAt i tx | i <- [0 .. length orderTxOuts - 1]]

              mkOrderProcessingTx :: [TxIn] -> ImpTestM era (Tx TopTx era)
              mkOrderProcessingTx orderTxIns = do
                orderValues <- mapM (fmap (^. valueTxOutL) . impGetUTxO) orderTxIns
                protocolAddr <- freshKeyAddrNoPtr_
                pp <- getsPParams id
                pure $
                  mkBasicTx mkBasicTxBody
                    & bodyTxL . inputsTxBodyL .~ Set.fromList orderTxIns
                    -- A single order's ADA can be below the min ADA of the protocol address
                    & bodyTxL . outputsTxBodyL .~ [ensureMinCoinTxOut pp . mkBasicTxOut protocolAddr $ fold orderValues]
                    & bodyTxL . guardsTxBodyL .~ OSet.singleton (ScriptHashObj inputSpendingGuardScriptHash)

              -- The ExUnits of a failing script can't be estimated, so the fixup assigns it the whole
              -- `ppMaxTxExUnitsL`, which exceeds the tx limit as soon as any other script runs.
              -- Share the limit equally between all redeemers instead, which is still far more than
              -- these scripts need, so they can only fail on their own logic.
              submitPhase2InvalidSharingExUnits = do
                let
                  shareMaxTxExUnits :: Tx TopTx era -> ImpTestM era (Tx TopTx era)
                  shareMaxTxExUnits tx = do
                    ExUnits mem steps <- getsPParams ppMaxTxExUnitsL
                    let redeemers = tx ^. witsTxL . rdmrsTxWitsL . unRedeemersL
                        n = fromIntegral $ Map.size redeemers
                        sharedExUnits = ExUnits (mem `div` n) (steps `div` n)
                    pure $
                      tx
                        & witsTxL . rdmrsTxWitsL . unRedeemersL
                          .~ fmap (\(dat, _) -> (dat, sharedExUnits)) redeemers
                withPostFixup (shareMaxTxExUnits >=> fixupPPHash >=> rederiveAddrTxWits)
                  . submitPhase2Invalid_
          it "Batches orders validated once by the guard" $ do
            nbOrdersWithToken <- choose (1, 10)
            orderTxIns <- submitOrders nbOrdersWithToken 0
            mkOrderProcessingTx orderTxIns >>= submitTxAnn_ "Submit batch tx with the guard inputSpendingGuard"
          it "Fails when the guard is missing" $ do
            nbOrdersWithToken <- choose (1, 10)
            orderTxIns <- submitOrders nbOrdersWithToken 0
            orderProcessingTx <- mkOrderProcessingTx orderTxIns
            submitPhase2InvalidSharingExUnits $ orderProcessingTx & bodyTxL . guardsTxBodyL .~ mempty
          it "Fails when an order lacks the protocol token" $ do
            nbOrdersWithToken <- choose (1, 10)
            nbOrdersWithNoToken <- choose (1, 3)
            orderTxIns <- submitOrders nbOrdersWithToken nbOrdersWithNoToken
            mkOrderProcessingTx orderTxIns >>= submitPhase2InvalidSharingExUnits

        -- Scenario: an employer (or a project paying a grant) vests 12K ADA to
        -- an employee linearly over a year. The employee may claim whatever has
        -- vested, whenever they want.

        -- Pre-Dijkstra, vesting needs a state UTxO with a datum, and every
        -- claim spends it and recreates it with a continuing output which
        -- brings a set of issues such as utxo contention, min-ADA and datum
        -- bookkeeping. With Dijkstra, the vesting lives in a reward account and
        -- needs no state at all.
        --
        -- This scenario showcases:
        --
        -- \* Direct deposists in reward accounts
        -- \* Partial withdrawals
        -- \* Reward account balance interval checks
        --
        -- Implementation details:
        --
        -- \* Vesting account: a reward account whose credential is a withdrawing script parameterized by
        --   `{beneficiary, total, start, end}`. It must be registered before it can receive deposits.
        -- \* Funding: the employer direct-deposits `total` into the account.
        -- \* Claim: the beneficiary withdraws any amount `w` (partial withdrawal, outside legacy mode), as
        --   long as the remaining balance stays at or above
        --   `locked(t) = total × (end − t) / (end − start)`, clamped to `[0, total]` and rounded up.
        --   The script never tracks past claims: they are already reflected in the balance, so
        --   claimable is always `balance − locked(t)`. The withdrawing script checks:
        --   * the beneficiary signed the tx;
        --   * `t` is the lower bound of the tx's validity range, which must be finite. The ledger
        --     requires the current slot to be at or after it, so the beneficiary can only pick an
        --     earlier `t`, which locks more;
        --   * `txInfoAccountBalanceIntervals` has a lower bound `lo` for its own account with
        --     `lo ≥ locked(t) + w`, where `w` is its own entry in `txInfoWithdrawals`. The ledger checks
        --     the interval against the balance *before* this tx's withdrawals are applied, so this
        --     guarantees `balance − w ≥ lo − w ≥ locked(t)`.
        -- \* Bonus: reward account balances count towards the credential's stake, so if the account is
        --   delegated, the locked funds keep earning staking rewards. Those, and any extra direct
        --   deposits, are claimable immediately since only the `locked(t)` floor is enforced.
        -- \* Negative cases:
        --   * over-claiming by 1 Lovelace with the actual balance as `lo` (`lo < locked(t) + w`): script fails;
        --   * over-claiming with `lo` above the actual balance (`lo > balance`): `BalancesOutsideAccountBalanceIntervals`;
        --   * no interval for its own account: script fails;
        --   * an upper-bound-only interval for its own account: script fails;
        --   * validity range with no lower bound: script fails;
        --   * validity range starting in the future, to claim at a later `t`: `OutsideValidityIntervalUTxO`;
        --   * signed by someone other than the beneficiary: script fails;
        --   * delegating the account without the beneficiary's signature: script fails;
        --   * unregistering the account: script fails. The registration deposit is therefore locked
        --     forever, even for the beneficiary.
        statelessVestingAccountSpec slang

        mintBurnSameTxSpec slang

        partialFillRfqSpec slang

        treasuryPayeeBudgetsSpec slang

        oneShotNftPolicySpec slang

data VestingAccount = VestingAccount
  { vaBeneficiary :: KeyHash Guard
  , vaAccountAddress :: AccountAddress
  , vaTotalAmount :: Coin
  , vaStartTime :: Integer
  -- ^ POSIX time in milliseconds
  , vaEndTime :: Integer
  -- ^ POSIX time in milliseconds
  }

statelessVestingAccountSpec ::
  forall era l.
  (DijkstraEraImp era, PlutusLanguage l) =>
  SLanguage l ->
  SpecWith (ImpInit (LedgerSpec era))
statelessVestingAccountSpec slang = do
  describe "statelessVestingAccount" $ do
    describe "nominal scenario" $ do
      it "Beneficiary claims the vested funds with partial withdrawals" $ do
        va <- setupVestingAccount

        -- No time has passed since setting up vesting account, so withdraw
        -- should not be possible.
        slot <- gets (^. impCurSlotNoG)
        claimableAmountAt va slot `shouldReturn` mempty

        passNEpochs 1 >> claimFullWithdrawableAmount va
        passNEpochs 2 >> claimFullWithdrawableAmount va
        -- Past the end of the vesting schedule, everything left is claimable
        passNEpochs 2 >> claimFullWithdrawableAmount va
        getAccountBalance (vaAccountAddress va) `shouldReturn` mempty
      it "Beneficiary claims everything at once after the vesting ends" $ do
        va <- setupVestingAccount
        passNEpochs 4
        slot <- gets (^. impCurSlotNoG)
        claimableAmountAt va slot `shouldReturn` vaTotalAmount va
        claimFullWithdrawableAmount va
        getAccountBalance (vaAccountAddress va) `shouldReturn` mempty
      it "Beneficiary claims part of the vested funds and the rest later" $ do
        va <- setupVestingAccount
        passNEpochs 2
        slotNo <- gets (^. impCurSlotNoG)
        Coin claimableAmount <- claimableAmountAt va slotNo
        partialClaim <- Coin <$> choose (1, claimableAmount - 1)
        claim va slotNo partialClaim
        claimableAmountAt va slotNo `shouldReturn` (Coin claimableAmount <-> partialClaim)
        claimFullWithdrawableAmount va
        claimableAmountAt va slotNo `shouldReturn` mempty
      -- The extra deposit also simulates staking rewards paid into the vesting account: the
      -- script only enforces that the user can't withdraw more than the allowed
      -- vested amount.
      it "Extra direct deposits are claimable immediately" $ do
        va <- setupVestingAccount
        extraDeposit <- Coin <$> choose (1_000_000, 100_000_000)
        submitTxAnn_ "Employer deposits a bonus into the vesting account" $
          mkBasicTx mkBasicTxBody
            & bodyTxL . directDepositsTxBodyL .~ DirectDeposits [(vaAccountAddress va, extraDeposit)]
        -- Nothing has vested yet, so only the bonus is claimable
        slotNo <- gets (^. impCurSlotNoG)
        claimableAmountAt va slotNo `shouldReturn` extraDeposit
        claimFullWithdrawableAmount va
        getAccountBalance (vaAccountAddress va) `shouldReturn` vaTotalAmount va
      it "Beneficiary claims at an earlier time (i.e. earlier validity interval lower bound)" $ do
        va <- setupVestingAccount
        passNEpochs 1
        earlierSlot <- gets (^. impCurSlotNoG)
        passNEpochs 1
        -- The validity range starts before the current slot, so the script sees an earlier time
        claimableAmountAt va earlierSlot >>= claim va earlierSlot
        -- What vested in between is still claimable
        claimFullWithdrawableAmount va
      it "Beneficiary claims with any account balance interval that has a lower bound" $ do
        va <- setupVestingAccount
        let claimFullWithdrawableAmountWith mkInterval = do
              slotNo <- gets (^. impCurSlotNoG)
              claimable <- claimableAmountAt va slotNo
              claimWith mkInterval va slotNo claimable
        passNEpochs 1
        claimFullWithdrawableAmountWith $ \balance ->
          AccountBalanceBothBounds (Inclusive balance) (Exclusive $ balance <> Coin 1)
        passNEpochs 1
        claimFullWithdrawableAmountWith AccountBalanceExact
    describe "failure scenario" $ do
      -- Over-claiming by 1 Lovelace with the actual balance as the account balance lower bound: script fails
      it "over-claiming with the actual balance as lower bound" $ do
        va <- setupVestingAccount
        passNEpochs 1
        slot <- gets (^. impCurSlotNoG)
        claimable <- claimableAmountAt va slot
        balance <- getAccountBalance (vaAccountAddress va)
        submitPhase2Invalid_ $
          mkClaimTx va slot (claimable <> Coin 1) (AccountBalanceLowerBound (Inclusive balance))
      -- Over-claiming with a account balance lower bound above the actual balance: `BalancesOutsideAccountBalanceIntervals`
      it "over-claiming with a lower bound above the actual balance" $ do
        va <- setupVestingAccount
        passNEpochs 1
        slot <- gets (^. impCurSlotNoG)
        claimable <- claimableAmountAt va slot
        balance <- getAccountBalance (vaAccountAddress va)
        -- Inflating `lo` by the over-claimed amount satisfies the script, so only the ledger stops it
        let inflatedInterval = AccountBalanceLowerBound (Inclusive $ balance <> Coin 1)
        submitFailingTx
          (mkClaimTx va slot (claimable <> Coin 1) inflatedInterval)
          [ injectFailure $
              BalancesOutsideAccountBalanceIntervals @era
                (NEM.singleton (vaAccountAddress va) (balance, inflatedInterval))
          ]
      -- No account balance interval specified: script fails;
      it "no account balance interval specified in the tx" $ do
        va <- setupVestingAccount
        passNEpochs 1
        claimTx <- mkFullClaimTx va
        submitPhase2Invalid_ $
          claimTx & bodyTxL . accountBalanceIntervalsTxBodyL .~ AccountBalanceIntervals []
      -- Only specify upper bound in account balance interval: script fails;
      it "only specify upper bound in account balance interval" $ do
        va <- setupVestingAccount
        passNEpochs 1
        claimTx <- mkFullClaimTx va
        balance <- getAccountBalance (vaAccountAddress va)
        submitPhase2Invalid_ $
          claimTx
            & bodyTxL . accountBalanceIntervalsTxBodyL
              .~ AccountBalanceIntervals
                [(vaAccountAddress va, AccountBalanceUpperBound (Exclusive $ balance <> Coin 1))]
      -- validity range with no lower bound: script fails;
      it "validity range with no lower bound" $ do
        va <- setupVestingAccount
        passNEpochs 1
        claimTx <- mkFullClaimTx va
        submitPhase2Invalid_ $ claimTx & bodyTxL . vldtTxBodyL . invalidBeforeL .~ SNothing
      -- validity range starting in the future, to claim at a later `t`: `OutsideValidityIntervalUTxO`;
      it "validity range starting in the future" $ do
        va <- setupVestingAccount
        currentSlot <- gets (^. impCurSlotNoG)
        currentEpoch <- getsNES nesELL
        -- Pretending that the vesting has already ended would release everything
        vestingEndSlot <- impEpochFirstSlot (addEpochInterval currentEpoch (EpochInterval 4))
        balance <- getAccountBalance (vaAccountAddress va)
        let claimTx = mkClaimTx va vestingEndSlot balance (AccountBalanceLowerBound (Inclusive balance))
        submitFailingTx
          claimTx
          [ injectFailure $
              OutsideValidityIntervalUTxO @era (claimTx ^. bodyTxL . vldtTxBodyL) currentSlot
          ]
      -- signed by someone other than the beneficiary: script fails;
      it "signed by someone other than the beneficiary" $ do
        va <- setupVestingAccount
        passNEpochs 1
        claimTx <- mkFullClaimTx va
        someoneElse <- freshKeyHash
        submitPhase2Invalid_ $
          claimTx & bodyTxL . guardsTxBodyL .~ OSet.singleton (KeyHashObj someoneElse)
      -- delegating the account without the beneficiary's signature: script fails;
      it "delegating the account without the beneficiary's signature" $ do
        va <- setupVestingAccount
        pool <- freshKeyHash
        registerPool pool
        submitPhase2Invalid_ $
          mkBasicTx mkBasicTxBody
            & bodyTxL . certsTxBodyL
              .~ [DelegTxCert (vaAccountAddress va ^. accountAddressCredentialL) (DelegStake pool)]
      -- unregistering the account: script fails.
      it "unregistering the account" $ do
        va <- setupVestingAccount
        -- Only an empty account can be unregistered
        passNEpochs 4
        claimFullWithdrawableAmount va
        keyDeposit <- getsPParams ppKeyDepositL
        submitPhase2Invalid_ $
          mkBasicTx mkBasicTxBody
            & bodyTxL . certsTxBodyL
              .~ [UnRegDepositTxCert (vaAccountAddress va ^. accountAddressCredentialL) keyDeposit]
            & bodyTxL . guardsTxBodyL .~ OSet.singleton (KeyHashObj (vaBeneficiary va))
  where
    -- Vest `vaTotalAmount` linearly over 4 epochs, starting now
    setupVestingAccount :: ImpTestM era VestingAccount
    setupVestingAccount = do
      beneficiary <- freshKeyHash
      let totalVestingAmount = Coin 12_000_000_000
      vestingStartTime <- impSlotToPOSIXTime =<< gets (^. impCurSlotNoG)
      currentEpoch <- getsNES nesELL
      vestingEndTime <-
        impSlotToPOSIXTime =<< impEpochFirstSlot (addEpochInterval currentEpoch (EpochInterval 4))
      vestingScriptHash <-
        impAddPlutusScript
          ( partialWithdrawalVestingScript slang
              `applyPlutusParams` [ PV4.toData $ transKeyHash beneficiary
                                  , PV4.toData $ unCoin totalVestingAmount
                                  , PV4.toData vestingStartTime
                                  , PV4.toData vestingEndTime
                                  ]
          )
          (PlutusArgs (P.Constr 0 []) Nothing)
      vestingAccountAddress <- registerStakeCredential $ ScriptHashObj vestingScriptHash
      submitTxAnn_ "Employer funds the vesting account" $
        mkBasicTx mkBasicTxBody
          & bodyTxL . directDepositsTxBodyL .~ DirectDeposits [(vestingAccountAddress, totalVestingAmount)]
      getAccountBalance vestingAccountAddress `shouldReturn` totalVestingAmount
      pure
        VestingAccount
          { vaBeneficiary = beneficiary
          , vaAccountAddress = vestingAccountAddress
          , vaTotalAmount = totalVestingAmount
          , vaStartTime = vestingStartTime
          , vaEndTime = vestingEndTime
          }

    -- Claims everything that is claimable at the current slot
    claimFullWithdrawableAmount :: VestingAccount -> ImpTestM era ()
    claimFullWithdrawableAmount va = do
      slotNo <- gets (^. impCurSlotNoG)
      claimableAmountAt va slotNo >>= claim va slotNo

    -- Balance of the vesting account above what is still locked at `slot`
    claimableAmountAt :: VestingAccount -> SlotNo -> ImpTestM era Coin
    claimableAmountAt va slot = do
      time <- impSlotToPOSIXTime slot
      balance <- getAccountBalance (vaAccountAddress va)
      pure $ balance <-> lockedVestingAmount va time

    -- Mirrors the vesting script: Lovelace still locked at POSIX time `t`, rounded up
    lockedVestingAmount :: VestingAccount -> Integer -> Coin
    lockedVestingAmount VestingAccount {vaTotalAmount = Coin totalVestingAmount, vaStartTime, vaEndTime} time
      | time <= vaStartTime = Coin totalVestingAmount
      | time >= vaEndTime = Coin 0
      | otherwise = Coin $ (totalVestingAmount * (vaEndTime - time) + duration - 1) `div` duration
      where
        duration = vaEndTime - vaStartTime

    claim :: VestingAccount -> SlotNo -> Coin -> ImpTestM era ()
    claim = claimWith (AccountBalanceLowerBound . Inclusive)

    -- Claims with an account balance interval built from the current balance
    claimWith ::
      (Coin -> AccountBalanceInterval era) -> VestingAccount -> SlotNo -> Coin -> ImpTestM era ()
    claimWith mkInterval va slot claimAmount = do
      accountBalance <- getAccountBalance (vaAccountAddress va)
      let claimTx = mkClaimTx va slot claimAmount (mkInterval accountBalance)
      submitTxAnn_ "Beneficiary claims from the vesting account" claimTx
      getAccountBalance (vaAccountAddress va) `shouldReturn` (accountBalance <-> claimAmount)

    -- A valid claim of everything claimable at the current slot, for failure scenarios to break
    mkFullClaimTx :: VestingAccount -> ImpTestM era (Tx TopTx era)
    mkFullClaimTx va = do
      slotNo <- gets (^. impCurSlotNoG)
      claimableAmount <- claimableAmountAt va slotNo
      accountBalance <- getAccountBalance (vaAccountAddress va)
      pure $ mkClaimTx va slotNo claimableAmount (AccountBalanceLowerBound (Inclusive accountBalance))

    mkClaimTx :: VestingAccount -> SlotNo -> Coin -> AccountBalanceInterval era -> Tx TopTx era
    mkClaimTx VestingAccount {vaAccountAddress, vaBeneficiary} slotNo claimAmount accountBalanceInterval =
      mkBasicTx mkBasicTxBody
        & bodyTxL . withdrawalsTxBodyL .~ Withdrawals [(vaAccountAddress, claimAmount)]
        & bodyTxL . accountBalanceIntervalsTxBodyL
          .~ AccountBalanceIntervals [(vaAccountAddress, accountBalanceInterval)]
        -- The beneficiary signs the transaction through a key hash guard
        & bodyTxL . guardsTxBodyL .~ OSet.singleton (KeyHashObj vaBeneficiary)
        -- The vesting script reads the current time from the lower bound of the validity interval
        & bodyTxL . vldtTxBodyL . invalidBeforeL .~ SJust slotNo

-- Pre-Dijkstra, a tx has a single `mint` field, so a token cannot be minted and burned
-- in the same tx. With sub-txs, each sub-tx has its own `mint` field, and value is conserved across
-- the whole batch: mints count as produced and burns as consumed, summed over all sub-txs and the
-- top-level tx. This test submits transactions where a token can be minted and burned in
-- different sub-txs, but the net minted value across the whole transaction is
-- zero. By consequence, no UTxO ever holds that minted token.
mintBurnSameTxSpec ::
  forall era l.
  (DijkstraEraImp era, PlutusLanguage l) =>
  SLanguage l ->
  SpecWith (ImpInit (LedgerSpec era))
mintBurnSameTxSpec slang = do
  describe "mintBurnSameTx" $ do
    describe "nominal scenario" $ do
      it "mints in one sub-tx and burns in another" $ do
        submitTxAnn_ "Mint in sub-tx 1, burn in sub-tx 2" $
          mkMintBurnTopTx
            [mkMintBurnSubTx [(defaultTokenName, 10)], mkMintBurnSubTx [(defaultTokenName, -10)]]
      it "mints in a sub-tx and burns in the top-level tx" $ do
        submitTxAnn_ "Mint in sub-tx 1, burn in the top-level tx" $
          withMintTokens [(defaultTokenName, -10)] $
            mkMintBurnTopTx [mkMintBurnSubTx [(defaultTokenName, 10)]]
      it "burns in a sub-tx before minting in a later one" $ do
        submitTxAnn_ "Burn in sub-tx 1, mint in sub-tx 2" $
          mkMintBurnTopTx
            [mkMintBurnSubTx [(defaultTokenName, -10)], mkMintBurnSubTx [(defaultTokenName, 10)]]
      it "splits the burn over several sub-txs" $ do
        submitTxAnn_ "Mint 10 in sub-tx 1, burn 4 and 6 in sub-txs 2 and 3" $
          mkMintBurnTopTx
            [ mkMintBurnSubTx [(defaultTokenName, 10)]
            , mkMintBurnSubTx [(defaultTokenName, -4)]
            , mkMintBurnSubTx [(defaultTokenName, -6)]
            ]
      it "mints several token names together and burns each in its own sub-tx" $ do
        let tokenA = "tokenA"
            tokenB = "tokenB"
            mkMintTokensSubTx tokens = withMintTokens tokens $ mkBasicTx mkBasicTxBody
        submitTxAnn_ "Mint tokenA and tokenB in sub-tx 1, burn them in sub-txs 2 and 3" $
          mkMintBurnTopTx
            [ mkMintTokensSubTx [(tokenA, 10), (tokenB, 5)]
            , mkMintTokensSubTx [(tokenA, -10)]
            , mkMintTokensSubTx [(tokenB, -5)]
            ]
    describe "negative scenarios" $ do
      it "burns less than minted, with an output holding the rest" $ do
        addr <- freshKeyAddrNoPtr_
        let mintIntoOutputSubTx =
              mkMintBurnSubTx [(defaultTokenName, 10)]
                & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut addr (MaryValue mempty (mintedToken defaultTokenName 3))]
        submitPhase2Invalid_ $
          mkMintBurnTopTx [mintIntoOutputSubTx, mkMintBurnSubTx [(defaultTokenName, -7)]]
      it "mints without burning, with an output holding the token" $ do
        addr <- freshKeyAddrNoPtr_
        let mintIntoOutputSubTx =
              mkMintBurnSubTx [(defaultTokenName, 10)]
                & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut addr (MaryValue mempty (mintedToken defaultTokenName 10))]
        submitPhase2Invalid_ $ mkMintBurnTopTx [mintIntoOutputSubTx]
      it "minting sub-tx without the guard in requiredTopLevelGuards: policy fails" $ do
        let mintWithoutGuardSubTx = mkMintBurnSubTx [(defaultTokenName, 10)] & bodyTxL . requiredTopLevelGuardsTxBodyL .~ mempty
        submitPhase2Invalid_ $
          mkMintBurnTopTx [mintWithoutGuardSubTx, mkMintBurnSubTx [(defaultTokenName, -10)]]
      it "burning top-level tx without the guard in requiredTopLevelGuards: policy fails" $ do
        submitPhase2Invalid_ $
          withMintTokens
            [(defaultTokenName, -10)]
            (mkMintBurnTopTx [mkMintBurnSubTx [(defaultTokenName, 10)]])
            & bodyTxL . requiredTopLevelGuardsTxBodyL .~ mempty
      it "guard run inside a sub-tx" $ do
        let guardedSubTx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . guardsTxBodyL .~ [guardCred]
                & witsTxL . rdmrsTxWitsL . unRedeemersL .~ Map.singleton (GuardingPurpose (AsIx 0)) unitRedeemer
        submitPhase2Invalid_ $
          mkMintBurnTopTx
            [mkMintBurnSubTx [(defaultTokenName, 10)], mkMintBurnSubTx [(defaultTokenName, -10)], guardedSubTx]
      it "guard missing from the top-level guards: MissingRequiredGuards" $ do
        submitFailingTx
          ( mkTopTxWithSubTxs
              [mkMintBurnSubTx [(defaultTokenName, 10)], mkMintBurnSubTx [(defaultTokenName, -10)]]
          )
          [injectFailure $ MissingRequiredGuards $ NES.singleton guardCred]
      it "burns more than minted: ValueNotConservedUTxO" $ do
        submitFailingTxM
          ( mkMintBurnTopTx
              [mkMintBurnSubTx [(defaultTokenName, 10)], mkMintBurnSubTx [(defaultTokenName, -11)]]
          )
          $ \tx -> do
            pp <- getsPParams id
            utxo <- getUTxO
            pState <- getPState
            pure
              [ injectFailure $
                  ValueNotConservedUTxO
                    Mismatch
                      { mismatchSupplied = dijkstraConsumed pp utxo (tx ^. bodyTxL)
                      , mismatchExpected = produced pp pState (tx ^. bodyTxL)
                      }
              ]
  where
    policyHash = hashPlutusScript $ mintBurnSameTxScript slang
    guardCred = ScriptHashObj policyHash

    -- The fixup gives every sub-tx redeemer, and the top-level guard redeemer, the whole
    -- `ppMaxTxExUnitsL`, which exceeds the limit as soon as two scripts run in the batch. So the
    -- redeemers are set explicitly with ExUnits that are still far more than the script needs
    unitRedeemer :: (Data era, ExUnits)
    unitRedeemer = (Data (P.Constr 0 []), ExUnits 1_000_000 100_000_000)

    withMintTokens :: Map.Map AssetName Integer -> Tx level era -> Tx level era
    withMintTokens tokens tx =
      tx
        & bodyTxL . mintTxBodyL .~ MultiAsset (Map.singleton (PolicyID policyHash) tokens)
        & bodyTxL . requiredTopLevelGuardsTxBodyL
          .~ Map.singleton guardCred (SJust (Data (PV4.toData (transScriptHash policyHash))))
        & witsTxL . rdmrsTxWitsL . unRedeemersL %~ Map.insert (MintingPurpose (AsIx 0)) unitRedeemer

    defaultTokenName = "token"

    mintedToken :: AssetName -> Integer -> MultiAsset
    mintedToken tokenName quantity = MultiAsset $ Map.singleton (PolicyID policyHash) $ Map.singleton tokenName quantity

    mkMintBurnSubTx :: Map.Map AssetName Integer -> Tx SubTx era
    mkMintBurnSubTx tokens = withMintTokens tokens $ mkBasicTx mkBasicTxBody

    mkMintBurnTopTx :: [Tx SubTx era] -> Tx TopTx era
    mkMintBurnTopTx subTxs =
      mkTopTxWithSubTxs subTxs
        & bodyTxL . guardsTxBodyL .~ [guardCred]
        & witsTxL . rdmrsTxWitsL . unRedeemersL %~ Map.insert (GuardingPurpose (AsIx 0)) unitRedeemer

-- | The terms of a quote, as the market maker signs them. 'mkQuoteDatum' turns
-- them into the datum `[owner, asset, price, max, fee]` of the market maker's
-- sub-tx, `asset` being USDM in every quote.
data QuoteTerms = QuoteTerms
  { qtOwner :: Addr
  -- ^ Full address of the market maker, payment credential and staking part.
  -- Outputs count only if sent to exactly this address, so the user cannot
  -- choose the staking part of the market maker's funds
  , qtPrice :: Integer
  -- ^ Smallest units of USDM per ADA. USDM has 6 decimals, so 2 ADA per USDM
  -- (0.5 USDM per ADA) is 500_000
  , qtMax :: Coin
  -- ^ Most ADA the user can take. The market maker's UTxO can hold more, and
  -- **must** for a full fill since the output returning the unused ADA needs at
  -- least minAda lovelace in the utxo value.
  , qtFee :: Maybe (AccountAddress, Integer)
  -- ^ Fee terms of the venue that forwarded the request: its reward account,
  -- and its rate in basis points (1 basis point is 0.01%, so 30 is 0.3%).
  -- 'Nothing' for a direct quote
  }

-- | A signed quote: its terms, the ADA in the market maker's UTxO that the
-- sub-tx spends, and the sub-tx.
data Quote era = Quote
  { qTerms :: QuoteTerms
  , qUtxoAda :: Coin
  , qSubTx :: Tx SubTx era
  }

-- Real world example: a market maker (a professional trader keeping an
-- inventory of tokens) quotes a price to a user: "up to 2000 ADA at 2 ADA per
-- USDM, valid 30 s". The fill size (how much ADA the user takes, paying for it
-- in USDM; a full fill takes `max`, a partial fill less) is chosen by the user
-- after the market maker signs, so the market maker cannot fix the tx outputs
-- in advance.
--
-- What the test scenario shows: a sub-tx signer (the market maker) sets
-- conditions on a transaction (a top-tx specifically) it did not build, through
-- `requiredTopLevelGuards`. A script in the sub-tx could not check them, since
-- it cannot see the user's outputs (which are the top-tx or in another sub-tx).
-- The market maker's funds stay at its key address: nothing is locked in a
-- script beforehand, the quote is a short-lived sub-tx it signs off-chain.
--
-- Venues: users often request quotes through a venue, a web service that
-- forwards the request to market makers and charges a fee for it. The market
-- maker answers with a quote specifying that venue's fee terms. A user asking the
-- market maker directly gets a direct quote, with no fee. The fee terms are
-- part of what the market maker signs, so the user cannot drop them.
--
-- Example: the market maker's UTxO holds 2500 ADA, `max` is 2000 ADA, the price
-- is 2 ADA per USDM and the venue fee is 0.3%. The user decides to take 1000
-- ADA:
--   * sub-tx (signed by the market maker):
--     * spends the 2500 ADA UTxO, no outputs;
--     * `requiredTopLevelGuards` maps the RFQ guard to the quote's terms, as a
--       datum;
--   * top-level tx (signed by the user):
--     * spends 500 USDM, plus ADA for the venue fee and the tx fee;
--     * output to the market maker: 500 USDM, and the 1500 ADA left of the
--       2500 ADA UTxO once the user has taken 1000 ADA;
--     * output: 1000 ADA to the user;
--     * direct deposit: 3 ADA (0.3% of 1000 ADA) to the venue's reward account.
--
-- How it works:
--   * RFQ guard: one neutral, publicly known script shared by every market
--     maker and venue.
--   * Market maker signs a sub-tx: spends its ADA UTxO, no outputs, short
--     validity interval. `requiredTopLevelGuards` maps the RFQ guard to the
--     datum `[owner, asset, price, max, fee]`, built from 'QuoteTerms' by
--     'mkQuoteDatum' (see 'QuoteTerms' for each field). `asset` is the policy
--     ID and asset name of the token the user pays in, USDM in this example.
--     The datum is not on a transaction output: the guard sees it in
--     `topTxInfoDatums`, keyed by the sub-tx `TxId`, which the guard uses to find
--     the sub-tx's inputs (the ADA the user takes from).
--   * User's top-level tx: carries the market maker's signed sub-tx among its
--     sub-transactions, lists the guard in `guardsTxBodyL`, pays the market
--     maker in `asset`, returns the unused ADA to the market maker, pays the
--     venue fee, and pays the tx fee.
--   * One quote per tx: the guard rejects a tx carrying more than one quote.
--     Otherwise one output to a market maker quoting twice in the same tx
--     would count as payment for both quotes (double satisfaction).
--   * ADA taken: the ADA in the inputs of the quote's sub-tx, minus the ADA in
--     the outputs to the owner.
--   * Amounts: ADA taken is counted in Lovelace, and `price` in the smallest
--     units of `asset`. The payment owed is `⌈ADA taken × price / 1_000_000⌉`
--     units of `asset`, and the venue fee is `⌈ADA taken × rate / 10_000⌉`
--     Lovelace. Both round up, in favour of the market maker and the venue.
--   * Guard runs once with `TopTxInfo`: checks that `topTxInfoDatums` holds
--     exactly one quote, that ADA taken ≤ `max`, that the outputs to the owner
--     pay enough `asset` for the ADA taken, and that the direct deposits to the
--     venue's account (`ttisDirectDeposits`) cover the venue fee, if any.
--   * Venue fee: paid by direct deposit into the venue's reward account: no
--     output, so no min-ADA (the fee on a small fill can be below min-ADA). The
--     venue's reward account must be registered, since the ledger rejects
--     direct deposits to unregistered accounts.
--
-- Extending to several quotes in one tx, e.g. to fill a large order from
-- several market makers: the guard still runs once, over every quote's datum in
-- `topTxInfoDatums`, but needs more checks:
--   * tags: each output names the quote it settles, e.g. with an inline datum
--     holding the `TxId` of the quote's sub-tx (unique, and the key of the
--     quote's datum), so that one output cannot pay for two quotes from the
--     same market maker;
--   * venue fees summed per venue account: one deposit must cover the fees of
--     every quote naming that venue, not just the largest;
--   * negative fees rejected: anyone can sign a quote, so the user could add one
--     of their own naming the same venue, with a negative `rate`, or with
--     negative ADA taken (its outputs to its owner holding more ADA than its
--     sub-tx spends). Its negative fee, summed with the others for that venue,
--     would cancel the fees owed for the genuine quotes.
partialFillRfqSpec ::
  forall era l.
  (DijkstraEraImp era, PlutusLanguage l) =>
  SLanguage l ->
  SpecWith (ImpInit (LedgerSpec era))
partialFillRfqSpec slang = do
  describe "partialFillRfq" $ do
    describe "nominal scenarios" $ do
      it "direct quote, full fill: the ADA taken is exactly max" $ do
        quote <- mkQuote Nothing quoteMax quoteUtxoAda
        let adaTaken = qtMax $ qTerms quote
        prepareFill [(quote, adaTaken)]
          >>= submitTxAnn_ "User takes the whole quote"
      it "direct quote, partial fill: the unused ADA is returned to the market maker" $ do
        quote <- mkQuote Nothing quoteMax quoteUtxoAda
        -- Below max, so the fill is partial; any amount of Lovelace, so the
        -- payment owed is usually rounded up
        adaTaken <- chooseAdaTaken quote <&> (<-> Coin 1)
        prepareFill [(quote, adaTaken)]
          >>= submitTxAnn_ "User takes part of the quote"
      it "quote forwarded by a venue: the venue fee is deposited into its account" $ do
        venueAccount <- freshRegisteredVenueAccount
        quote <- mkQuote (Just (venueAccount, venueRateBps)) quoteMax quoteUtxoAda
        adaTaken <- chooseAdaTaken quote
        prepareFill [(quote, adaTaken)]
          >>= submitTxAnn_ "User takes the quote and pays the venue fee"
        getAccountBalance venueAccount
          `shouldReturn` Map.findWithDefault mempty venueAccount (venueFeeOwed (qTerms quote) adaTaken)
    describe "negative scenarios" $ do
      it "payment one unit of USDM short" $ do
        quote <- mkQuote Nothing quoteMax quoteUtxoAda
        adaTaken <- chooseAdaTaken quote
        fillTx <- prepareFill [(quote, adaTaken)]
        -- Move one unit of USDM from the market maker's output to the user's
        let oneUsdm = MaryValue mempty (mkUsdmAsset 1)
        submitPhase2Invalid_ $
          fillTx
            & adjustTxOutAt marketMakerOutputIx (valueTxOutL %~ (<-> oneUsdm))
            & adjustTxOutAt userOutputIx (valueTxOutL %~ (<> oneUsdm))
      it "ADA taken one Lovelace above max, fully paid for" $ do
        quote <- mkQuote Nothing quoteMax quoteUtxoAda
        prepareFill [(quote, qtMax (qTerms quote) <> Coin 1)] >>= submitPhase2Invalid_
      it "output to the market maker's payment credential with a different staking part" $ do
        quote <- mkQuote Nothing quoteMax quoteUtxoAda
        adaTaken <- chooseAdaTaken quote
        fillTx <- prepareFill [(quote, adaTaken)]
        otherStakingKeyHash <- freshKeyHash @Staking
        let otherStakingAddr =
              case qtOwner (qTerms quote) of
                Addr network payment _ -> Addr network payment (StakeRefBase (KeyHashObj otherStakingKeyHash))
                AddrBootstrap _ -> error "Market maker address is a bootstrap address"
        -- The market maker's output no longer counts: the whole UTxO counts as
        -- taken, above max and unpaid
        submitPhase2Invalid_ $
          fillTx & adjustTxOutAt marketMakerOutputIx (addrTxOutL .~ otherStakingAddr)
      it "venue deposit one Lovelace short of the fee" $ do
        venueAccount <- freshRegisteredVenueAccount
        quote <- mkQuote (Just (venueAccount, venueRateBps)) quoteMax quoteUtxoAda
        adaTaken <- chooseAdaTaken quote
        fillTx <- prepareFill [(quote, adaTaken)]
        submitPhase2Invalid_ $
          fillTx
            & bodyTxL . directDepositsTxBodyL
              .~ DirectDeposits (venueFeeOwed (qTerms quote) adaTaken <&> (<-> Coin 1))
      it "two quotes in one tx, each fully paid for" $ do
        quote1 <- mkQuote Nothing quoteMax quoteUtxoAda
        -- A smaller quote from a second market maker, with the same 500 ADA headroom
        quote2 <- mkQuote Nothing (Coin 1_000_000_000) (Coin 1_500_000_000)
        adaTaken1 <- chooseAdaTaken quote1
        adaTaken2 <- chooseAdaTaken quote2
        -- Different market makers, so no output counts twice: the guard rejects
        -- the tx only because `topTxInfoDatums` holds two quotes
        prepareFill [(quote1, adaTaken1), (quote2, adaTaken2)] >>= submitPhase2Invalid_
  where
    rfqGuard = ScriptHashObj $ hashPlutusScript $ partialFillRfqScript slang

    -- 2000 ADA: the most ADA the user may take from a quote
    quoteMax = Coin 2_000_000_000

    -- The market maker's UTxO holds 500 ADA more than `quoteMax`, so even a
    -- full fill leaves the market maker's output enough ADA for its min-ADA
    quoteUtxoAda = quoteMax <> Coin 500_000_000

    -- Basis points: 0.3% of the ADA taken
    venueRateBps = 30

    -- Price in the smallest units of USDM per ADA: 0.5 USDM per ADA, i.e. 2 ADA
    -- per USDM (USDM has 6 decimals)
    usdmPerAda = 500_000

    -- Output layout of a single-fill `mkFillTx`
    marketMakerOutputIx, userOutputIx :: Int
    marketMakerOutputIx = 0
    userOutputIx = 1

    -- Every quote is in USDM.
    usdmPolicy = PolicyID $ hashPlutusScript $ alwaysSucceedsNoDatum slang
    usdmAssetName = "USDM"

    mkUsdmAsset :: Integer -> MultiAsset
    mkUsdmAsset = MultiAsset . Map.singleton usdmPolicy . Map.singleton usdmAssetName

    -- `mkQuote venueFeeTerms maxTaken utxoAda`: the market maker funds a UTxO
    -- with `utxoAda` and signs a quote of up to `maxTaken` at 2 ADA per USDM,
    -- with the fee terms of the venue that forwarded it (if any), in a sub-tx
    -- spending that UTxO
    mkQuote :: Maybe (AccountAddress, Integer) -> Coin -> Coin -> ImpTestM era (Quote era)
    mkQuote venueFeeTerms maxTaken utxoAda = do
      marketMakerAddr <- mkAddr <$> freshKeyHash @Payment <*> freshKeyHash @Staking
      marketMakerTxIn <- sendCoinTo marketMakerAddr utxoAda
      currentSlot <- gets (^. impCurSlotNoG)
      let terms =
            QuoteTerms
              { qtOwner = marketMakerAddr
              , qtPrice = usdmPerAda
              , qtMax = maxTaken
              , qtFee = venueFeeTerms
              }
      pure
        Quote
          { qTerms = terms
          , qUtxoAda = utxoAda
          , qSubTx =
              mkBasicTx mkBasicTxBody
                & bodyTxL . inputsTxBodyL .~ [marketMakerTxIn]
                & bodyTxL . requiredTopLevelGuardsTxBodyL .~ Map.singleton rfqGuard (SJust (mkQuoteDatum terms))
                -- Quotes are short-lived
                & bodyTxL . vldtTxBodyL . invalidHereAfterL .~ SJust (currentSlot + 30)
          }

    -- `[owner, asset, price, max, fee]`, with `fee` as the guard sees the
    -- venue's account
    mkQuoteDatum :: QuoteTerms -> Data era
    mkQuoteDatum QuoteTerms {qtOwner, qtPrice, qtMax, qtFee} =
      Data $
        P.List
          [ PV4.toData $ transAddrV4 @era qtOwner
          , PV4.toData $ PV4.AssetClass (transPolicyID usdmPolicy, transAssetName usdmAssetName)
          , PV4.toData qtPrice
          , PV4.toData $ unCoin qtMax
          , PV4.toData $ fmap (\(venue, rate) -> (transCred (venue ^. accountAddressCredentialL), rate)) qtFee
          ]

    -- Mirrors the guard: units of USDM owed for `taken`,
    -- `⌈taken × price / 1_000_000⌉` (`price` is per ADA, `taken` in Lovelace)
    usdmOwed :: QuoteTerms -> Coin -> Integer
    usdmOwed QuoteTerms {qtPrice} (Coin taken) = ceiling ((taken * qtPrice) % 1_000_000)

    -- Mirrors the guard: venue fee owed for the ADA `taken`, if the quote names a
    -- venue: `⌈taken × rate / 10_000⌉` Lovelace (`rate` is in basis points)
    venueFeeOwed :: QuoteTerms -> Coin -> Map.Map AccountAddress Coin
    venueFeeOwed QuoteTerms {qtFee} (Coin taken) =
      foldMap (\(venue, rate) -> Map.singleton venue $ Coin $ ceiling ((taken * rate) % 10_000)) qtFee

    -- A fresh user is minted exactly the USDM owed for all fills, and builds
    -- the tx taking them. Left unsubmitted, so that negative scenarios can
    -- tamper with it first
    prepareFill :: [(Quote era, Coin)] -> ImpTestM era (Tx TopTx era)
    prepareFill fills = do
      userAddr <- freshKeyAddrNoPtr_
      usdmTxIn <- mintUsdmTo userAddr $ sum [usdmOwed (qTerms quote) taken | (quote, taken) <- fills]
      pure $ mkFillTx fills userAddr [usdmTxIn]

    -- The user's top-level tx taking the given amount from each quote, paid
    -- with `userTxIns`. The guard accepts a single fill only: several fills are
    -- for the negative scenario. Outputs: one market maker output per fill, in
    -- order, then the user's output with the ADA taken. The fixup appends a fee
    -- input and a change output after these
    mkFillTx :: [(Quote era, Coin)] -> Addr -> [TxIn] -> Tx TopTx era
    mkFillTx fills userAddr userTxIns =
      mkTopTxWithSubTxs (fmap (qSubTx . fst) fills)
        & bodyTxL . inputsTxBodyL .~ Set.fromList userTxIns
        & bodyTxL . outputsTxBodyL
          .~ SSeq.fromList
            (fmap mkMarketMakerTxOut fills <> [mkBasicTxOut userAddr $ inject $ foldMap snd fills])
        & bodyTxL . directDepositsTxBodyL
          .~ DirectDeposits (Map.unionsWith (<>) [venueFeeOwed (qTerms quote) taken | (quote, taken) <- fills])
        & bodyTxL . guardsTxBodyL .~ [rfqGuard]

    -- The output to the market maker, paying what is owed for `taken` and
    -- returning the unused ADA.
    mkMarketMakerTxOut :: (Quote era, Coin) -> TxOut era
    mkMarketMakerTxOut (Quote {qTerms, qUtxoAda}, taken) =
      mkBasicTxOut (qtOwner qTerms) $ MaryValue (qUtxoAda <-> taken) (mkUsdmAsset $ usdmOwed qTerms taken)

    mintUsdmTo :: Addr -> Integer -> ImpTestM era TxIn
    mintUsdmTo addr amount = do
      let asset = mkUsdmAsset amount
      tx <-
        submitTxAnn "Mint USDM" $
          mkBasicTx mkBasicTxBody
            & bodyTxL . mintTxBodyL .~ asset
            & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut addr (MaryValue mempty asset)]
      pure $ txInAt 0 tx

    -- The ledger rejects direct deposits to unregistered accounts
    freshRegisteredVenueAccount :: ImpTestM era AccountAddress
    freshRegisteredVenueAccount = registerStakeCredential . KeyHashObj =<< freshKeyHash

    -- Any amount of ADA the quote allows, from 1 ADA up to its max
    chooseAdaTaken :: Quote era -> ImpTestM era Coin
    chooseAdaTaken quote = Coin <$> choose (1_000_000, unCoin (qtMax (qTerms quote)))

-- | A multisig treasury with payee budgets, as set up for each scenario of
-- 'treasuryPayeeBudgetsSpec'
data Treasury = Treasury
  { trScriptHash :: ScriptHash
  -- ^ `RequireAllOf [RequireMOf 3 signers, RequireGuard payeeGuard]`, used as
  -- the treasury's payment and staking credential, and as its DRep
  , trAddress :: Addr
  , trSigners :: [KeyHash Witness]
  -- ^ The 5 signers of the multisig
  , trPayeeGuard :: Credential Guard
  -- ^ 'treasuryPayeeGuardScript' applied to the registry NFT's policy ID
  , trRegistryScriptHash :: ScriptHash
  -- ^ `RequireMOf 1 [RequireGuard payeeGuard, RequireMOf 4 signers]`: the pay
  -- path or the admin path
  , trRegistryAddress :: Addr
  , trRegistryTxIn :: TxIn
  -- ^ The registry UTxO as created, before any payment
  , trVendorA :: Addr
  , trVendorB :: Addr
  , trBudgets :: Map.Map Addr Coin
  -- ^ Initial budget of each payee, as held in the registry datum: 50K ADA for
  -- vendor A and 20K ADA for vendor B
  , trTokens :: MultiAsset
  -- ^ Tokens the treasury holds besides ADA, all in `trUtxoA`
  , trUtxoA :: TxIn
  -- ^ A UTxO of 100K ADA and `trTokens` at the treasury address
  , trUtxoB :: TxIn
  -- ^ A UTxO of 100K ADA at the treasury address, since each sub-tx of a
  -- batch spends its own
  }

-- | The treasury script as a credential: payment, staking, DRep, voter or guard
treasuryCredential :: Treasury -> Credential r
treasuryCredential = ScriptHashObj . trScriptHash

-- Real world scenario: a DAO, project or company treasury held by a
-- native-script multisig (3-of-5). Three compromised or colluding signers can
-- send the funds anywhere, so the treasury wants an on-chain rule that funds
-- only go to approved payees, and never more than each payee's budget. With
-- `RequireGuard`, the treasury stays a native multisig and delegates that check
-- to a Plutus guard.
--
-- How it works:
--   * Treasury: native script `RequireAllOf [RequireMOf 3 [k1..k5], RequireGuard payeeGuard]`,
--     used for every purpose, so every tx (sub-tx or top-level tx) using the
--     treasury lists the payee guard, which then runs in that tx.
--   * Registry: a UTxO holding a one-shot NFT (see 'oneShotNftPolicySpec'), with
--     the inline datum `(treasuryAddress, budgets)`, locked by
--     `RequireMOf 1 [RequireGuard payeeGuard, RequireMOf 4 [k1..k5]]`:
--     * pay path: anyone can spend it by listing the guard, which checks the
--       recreated registry;
--     * admin path: 4 of 5 signers change the budgets, without the guard.
--   * Payee guard ('treasuryPayeeGuardScript'): checks in each sub or top-tx that the
--     value taken from the treasury only goes back to the treasury or to
--     payees. At the top level, it sums the payments per payee across the
--     batch and checks that the registry is recreated with the budgets lowered
--     accordingly.
--   * Batched payroll: the multisig signs each payment's sub-tx whenever it is
--     ready, possibly days apart, and an operator later batches them with a
--     single registry update. A sub-tx cannot read the budgets, since the
--     registry may change before the batch, so it declares the payees it pays
--     in its datum in `requiredTopLevelGuards`, which the top level checks
--     against the registry.
treasuryPayeeBudgetsSpec ::
  forall era l.
  (DijkstraEraImp era, PlutusLanguage l) =>
  SLanguage l ->
  SpecWith (ImpInit (LedgerSpec era))
treasuryPayeeBudgetsSpec slang = do
  describe "treasuryPayeeBudgets" $ do
    describe "nominal scenarios" $ do
      it "registers the treasury's account and DRep" $ do
        treasury <- setupTreasury
        registerTreasury treasury
        expectStakeCredRegistered $ treasuryCredential treasury
        expectDRepRegistered $ treasuryCredential treasury
      it "pays a vendor, lowering its budget" $ do
        treasury <- setupTreasury
        let vendorA = trVendorA treasury
        payment <- Coin <$> choose (1_000_000, unCoin $ trBudgets treasury Map.! vendorA)
        tx <-
          submitTxAnn "Pay vendor A from the treasury"
            =<< mkPayTx treasury (trUtxoA treasury) [(vendorA, payment)]
        expectRegistryBudgets treasury (txInAt registryOutputIx tx) $
          Map.insert vendorA (trBudgets treasury Map.! vendorA <-> payment) (trBudgets treasury)
        -- Tokens can only stay in the treasury
        MaryValue _ treasuryTokens <- (^. valueTxOutL) <$> impGetUTxO (txInAt treasuryChangeOutputIx tx)
        treasuryTokens `shouldBe` trTokens treasury
      it "batched payroll: two sub-txs, signed days apart, pay two vendors" $ do
        treasury <- setupTreasury
        let vendorA = trVendorA treasury
            vendorB = trVendorB treasury
            paymentA = ada 10_000
            paymentB = ada 5_000
        subTxA <- mkPaySubTx treasury (trUtxoA treasury) [(vendorA, paymentA)]
        subTxB <- mkPaySubTx treasury (trUtxoB treasury) [(vendorB, paymentB)]
        -- The guard runs three times: in each sub-tx, and at the top level. The
        -- operator spends the registry on its pay path, without any signer
        tx <-
          withPostFixup (dropSignatures (trSigners treasury)) $
            submitTxAnn "Batch both payments with one registry update"
              =<< mkPayrollTx treasury [subTxA, subTxB]
        -- The registry is the only output of the top-level tx, before the fixup's change
        expectRegistryBudgets treasury (txInAt 0 tx) $
          trBudgets treasury
            & Map.insert vendorA (trBudgets treasury Map.! vendorA <-> paymentA)
            & Map.insert vendorB (trBudgets treasury Map.! vendorB <-> paymentB)
      it "batched payroll: payments to the same vendor add up across sub-txs" $ do
        treasury <- setupTreasury
        let vendorA = trVendorA treasury
            paymentA = ada 20_000
        subTxA <- mkPaySubTx treasury (trUtxoA treasury) [(vendorA, paymentA)]
        subTxB <- mkPaySubTx treasury (trUtxoB treasury) [(vendorA, paymentA)]
        tx <-
          submitTxAnn "Batch two payments to vendor A"
            =<< mkPayrollTx treasury [subTxA, subTxB]
        -- Vendor A is paid twice
        expectRegistryBudgets treasury (txInAt 0 tx) $
          Map.insert vendorA (trBudgets treasury Map.! vendorA <-> paymentA <-> paymentA) (trBudgets treasury)
      it "withdraws direct deposits from the treasury's account" $ do
        treasury <- setupTreasury
        account <- depositIntoTreasuryAccount treasury
        -- Nothing is paid, so the registry is only referenced
        submitTxAnn_ "Withdraw the deposits to the treasury" . referenceRegistry treasury $
          mkBasicTx mkBasicTxBody
            & bodyTxL . withdrawalsTxBodyL .~ Withdrawals (Map.singleton account treasuryAccountDeposit)
            & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut (trAddress treasury) (inject treasuryAccountDeposit)]
        getAccountBalance account `shouldReturn` mempty
      it "admins raise a budget and add a payee, without the guard" $ do
        treasury <- setupTreasury
        vendorC <- freshKeyAddrNoPtr_
        let newBudgets =
              trBudgets treasury
                & Map.adjust (<> ada 10_000) (trVendorB treasury)
                & Map.insert vendorC (ada 30_000)
        registryTxOut <- impGetUTxO (trRegistryTxIn treasury)
        -- Signed by 4 of the 5 keys; the guard is not listed
        tx <-
          withPostFixup (dropSignatures (take 1 (trSigners treasury))) $
            submitTxAnn "Update the registry on the admin path" $
              mkBasicTx mkBasicTxBody
                & bodyTxL . inputsTxBodyL .~ [trRegistryTxIn treasury]
                & bodyTxL . outputsTxBodyL
                  .~ [registryTxOut & datumTxOutL .~ mkRegistryDatum (trAddress treasury) newBudgets]
        expectRegistryBudgets treasury (txInAt 0 tx) newBudgets
      -- Coverage only tests: the treasury script with `RequireGuard` works for every
      -- purpose. Nothing is taken from the treasury, so the guard passes with
      -- the registry as a reference input. Spending, certifying and
      -- withdrawing are covered above.
      describe "the treasury script for other purposes" $ do
        it "minting" $ do
          treasury <- setupTreasury
          addr <- freshKeyAddrNoPtr_
          let token = multiAssetFromList [(PolicyID (trScriptHash treasury), "treasury", 1)]
          submitTxAnn_ "Mint a token under the treasury policy" . referenceRegistry treasury $
            mkBasicTx mkBasicTxBody
              & bodyTxL . mintTxBodyL .~ token
              & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut addr (MaryValue mempty token)]
        it "voting" $ do
          treasury <- setupTreasury
          registerTreasury treasury
          govActionId <- submitGovAction InfoAction
          submitTxAnn_ "The treasury votes as a DRep" . referenceRegistry treasury $
            mkBasicTx mkBasicTxBody
              & bodyTxL . votingProceduresTxBodyL
                .~ VotingProcedures
                  ( Map.singleton (DRepVoter (treasuryCredential treasury)) $
                      Map.singleton govActionId (VotingProcedure VoteYes SNothing)
                  )
        it "proposing, as the constitution's guardrail" $ do
          treasury <- setupTreasury
          modifyNES $
            nesEsL . epochStateGovStateL . constitutionGovStateL . constitutionGuardrailsScriptHashL
              .~ SJust (trScriptHash treasury)
          proposal <-
            mkParameterChangeGovAction
              SNothing
              (emptyPParamsUpdate & ppuGovActionLifetimeL .~ SJust (EpochInterval 10))
              >>= mkProposal
          submitTxAnn_ "Propose a parameter change, running the guardrail" . referenceRegistry treasury $
            mkBasicTx mkBasicTxBody & bodyTxL . proposalProceduresTxBodyL .~ [proposal]
        it "guarding" $ do
          treasury <- setupTreasury
          -- The payee guard stays first, at the index of the redeemer `setPayeeGuard` sets
          submitTxAnn_ "List the treasury script as a guard" $
            referenceRegistry treasury (mkBasicTx mkBasicTxBody)
              & bodyTxL . guardsTxBodyL .~ [trPayeeGuard treasury, treasuryCredential treasury]
    describe "negative scenarios" $ do
      describe "value taken from the treasury goes elsewhere" $ do
        it "pays an address that is not a payee" $ do
          treasury <- setupTreasury
          stranger <- freshKeyAddrNoPtr_
          mkPayTx treasury (trUtxoA treasury) [(stranger, ada 2_000)] >>= submitPhase2Invalid_
        it "sub-tx without outputs, the top-level tx paying its value elsewhere" $ do
          treasury <- setupTreasury
          stranger <- freshKeyAddrNoPtr_
          treasuryValue <- (^. valueTxOutL) <$> impGetUTxO (trUtxoA treasury)
          let subTx =
                mkBasicTx mkBasicTxBody
                  & bodyTxL . inputsTxBodyL .~ [trUtxoA treasury]
                  & setPayeeGuard treasury
                  & requirePayeeGuard treasury (trAddress treasury) []
          tx <- mkPayrollTx treasury [subTx]
          submitPhase2Invalid_ $
            tx & bodyTxL . outputsTxBodyL %~ (SSeq.:|> mkBasicTxOut stranger treasuryValue)
        it "pays the treasury's tokens to a payee" $ do
          treasury <- setupTreasury
          tx <- payVendorA treasury
          let tokens = MaryValue mempty (trTokens treasury)
          submitPhase2Invalid_ $
            tx
              & adjustTxOutAt treasuryChangeOutputIx (valueTxOutL %~ (<-> tokens))
              & adjustTxOutAt vendorOutputIx (valueTxOutL %~ (<> tokens))
        -- Regression guard against a guard that only rejects outputs to
        -- non-payees: direct deposits and treasury donations are not outputs.
        -- The guard checks that everything taken from the treasury goes back
        -- to it or to payees, so where the rest goes does not matter
        it "top-level tx sends part of the change to a direct deposit and a treasury donation" $ do
          treasury <- setupTreasury
          account <- registerStakeCredential . KeyHashObj =<< freshKeyHash
          let diverted = ada 1_000
          tx <- payVendorA treasury
          submitPhase2Invalid_ $
            tx
              & adjustTxOutAt treasuryChangeOutputIx (coinTxOutL %~ (<-> (diverted <> diverted)))
              & bodyTxL . directDepositsTxBodyL .~ DirectDeposits (Map.singleton account diverted)
              & bodyTxL . treasuryDonationTxBodyL .~ diverted
        it "withdraws the treasury's account to an address that is not a payee" $ do
          treasury <- setupTreasury
          account <- depositIntoTreasuryAccount treasury
          stranger <- freshKeyAddrNoPtr_
          submitPhase2Invalid_ . referenceRegistry treasury $
            mkBasicTx mkBasicTxBody
              & bodyTxL . withdrawalsTxBodyL .~ Withdrawals (Map.singleton account treasuryAccountDeposit)
              & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut stranger (inject treasuryAccountDeposit)]
        it "spends a UTxO locked by the treasury script at another staking address" $ do
          treasury <- setupTreasury
          otherStaking <- freshKeyHash @Staking
          stranger <- freshKeyAddrNoPtr_
          txIn <- sendCoinTo (mkAddr (trScriptHash treasury) otherStaking) (ada 10_000)
          submitPhase2Invalid_ . referenceRegistry treasury $
            mkBasicTx mkBasicTxBody
              & bodyTxL . inputsTxBodyL .~ [txIn]
              & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut stranger (inject (ada 10_000))]
        it "deregisters the treasury's account" $ do
          treasury <- setupTreasury
          registerTreasury treasury
          keyDeposit <- getsPParams ppKeyDepositL
          -- The fixup pays the refund to its change address
          submitPhase2Invalid_ . referenceRegistry treasury $
            mkBasicTx mkBasicTxBody
              & bodyTxL . certsTxBodyL .~ [UnRegDepositTxCert (treasuryCredential treasury) keyDeposit]
        it "deregisters the treasury's DRep" $ do
          treasury <- setupTreasury
          registerTreasury treasury
          drepDeposit <- getsPParams ppDRepDepositL
          -- The fixup pays the refund to its change address
          submitPhase2Invalid_ . referenceRegistry treasury $
            mkBasicTx mkBasicTxBody
              & bodyTxL . certsTxBodyL .~ [UnRegDRepTxCert (treasuryCredential treasury) drepDeposit]
      describe "sub-tx datums" $ do
        it "sub-tx pays a payee missing from its datum" $ do
          treasury <- setupTreasury
          let payment = (trVendorB treasury, ada 5_000)
          subTx <-
            payFromTreasury treasury (trUtxoA treasury) [payment]
              <&> requirePayeeGuard treasury (trAddress treasury) [trVendorA treasury]
          mkPayrollTx treasury [subTx] >>= submitPhase2Invalid_
        it "sub-tx datum listing a payee twice, to count its payment twice" $ do
          treasury <- setupTreasury
          stranger <- freshKeyAddrNoPtr_
          let vendorA = trVendorA treasury
          -- The sub-tx returns 10K ADA less to the treasury than it takes, as if
          -- vendor A were paid twice, and the top-level tx pays those 10K to a stranger
          subTx <-
            payFromTreasury treasury (trUtxoA treasury) [(vendorA, ada 10_000)]
              <&> adjustTxOutAt treasuryChangeOutputIx (coinTxOutL %~ (<-> ada 10_000))
              <&> requirePayeeGuard treasury (trAddress treasury) [vendorA, vendorA]
          tx <- mkPayrollTx treasury [subTx]
          submitPhase2Invalid_ $
            tx & bodyTxL . outputsTxBodyL %~ (SSeq.:|> mkBasicTxOut stranger (inject (ada 10_000)))
        it "sub-tx without the guard in requiredTopLevelGuards" $ do
          treasury <- setupTreasury
          let payment = (trVendorA treasury, ada 10_000)
          subTx <- payFromTreasury treasury (trUtxoA treasury) [payment]
          mkPayrollTx treasury [subTx] >>= submitPhase2Invalid_
        it "sub-tx declaring and paying an address that is not a payee" $ do
          treasury <- setupTreasury
          stranger <- freshKeyAddrNoPtr_
          -- Passes in the sub-tx; the top level rejects its datum
          subTx <- mkPaySubTx treasury (trUtxoA treasury) [(stranger, ada 10_000)]
          mkPayrollTx treasury [subTx] >>= submitPhase2Invalid_
        it "sub-tx datum naming another treasury address" $ do
          treasury <- setupTreasury
          otherAddress <- freshKeyAddrNoPtr_
          stranger <- freshKeyAddrNoPtr_
          -- Nothing is taken from `otherAddress`, so the sub-tx passes; the top
          -- level rejects its datum
          subTx <-
            payFromTreasury treasury (trUtxoA treasury) [(stranger, ada 10_000)]
              <&> requirePayeeGuard treasury otherAddress []
          mkPayrollTx treasury [subTx] >>= submitPhase2Invalid_
      describe "budgets" $ do
        it "two sub-txs paying vendor A 30K ADA each, against its 50K ADA budget" $ do
          treasury <- setupTreasury
          let payment = (trVendorA treasury, ada 30_000)
          subTxA <- mkPaySubTx treasury (trUtxoA treasury) [payment]
          subTxB <- mkPaySubTx treasury (trUtxoB treasury) [payment]
          -- Each sub-tx is within budget, but the batch takes vendor A's budget to -10K ADA
          mkPayrollTx treasury [subTxA, subTxB] >>= submitPhase2Invalid_
        it "registry lowered by less than was paid" $ do
          treasury <- setupTreasury
          let (vendorA, paid) = vendorAPayment treasury
              underLoweredBudgets = lowerBudgets [(vendorA, paid <-> ada 1)] (trBudgets treasury)
          payWithTamperedRegistry
            treasury
            (datumTxOutL .~ mkRegistryDatum (trAddress treasury) underLoweredBudgets)
            >>= submitPhase2Invalid_
        it "registry only referenced while paying" $ do
          treasury <- setupTreasury
          payFromTreasury treasury (trUtxoA treasury) [vendorAPayment treasury]
            >>= submitPhase2Invalid_ . referenceRegistry treasury
      describe "registry tampering" $ do
        it "registry spent and recreated unchanged, with nothing taken from the treasury" $ do
          -- Anyone could otherwise contend with the operator for the registry
          treasury <- setupTreasury
          spendRegistry treasury (trBudgets treasury) (mkBasicTx mkBasicTxBody) >>= submitPhase2Invalid_
        it "registry recreated at another address" $ do
          treasury <- setupTreasury
          addr <- freshKeyAddrNoPtr_
          payWithTamperedRegistry treasury (addrTxOutL .~ addr) >>= submitPhase2Invalid_
        it "registry recreated with 1 ADA less" $ do
          treasury <- setupTreasury
          payWithTamperedRegistry treasury (coinTxOutL %~ (<-> ada 1)) >>= submitPhase2Invalid_
        it "registry recreated with an extra token" $ do
          treasury <- setupTreasury
          let extraToken =
                multiAssetFromList
                  [(PolicyID (hashPlutusScript (alwaysSucceedsNoDatum slang)), "extra", 1)]
          payWithTamperedRegistry treasury (valueTxOutL %~ (<> MaryValue mempty extraToken))
            >>= submitPhase2Invalid_ . (bodyTxL . mintTxBodyL .~ extraToken)
        it "registry recreated with a reference script" $ do
          treasury <- setupTreasury
          payWithTamperedRegistry
            treasury
            (referenceScriptTxOutL .~ SJust (fromNativeScript (RequireAllOf [])))
            >>= submitPhase2Invalid_
        it "registry recreated with an extra payee" $ do
          treasury <- setupTreasury
          stranger <- freshKeyAddrNoPtr_
          let budgets = Map.insert stranger (ada 1_000_000) (budgetsAfterVendorAPayment treasury)
          payWithTamperedRegistry treasury (datumTxOutL .~ mkRegistryDatum (trAddress treasury) budgets)
            >>= submitPhase2Invalid_
        it "registry recreated naming another treasury address" $ do
          treasury <- setupTreasury
          otherAddress <- freshKeyAddrNoPtr_
          payWithTamperedRegistry
            treasury
            (datumTxOutL .~ mkRegistryDatum otherAddress (budgetsAfterVendorAPayment treasury))
            >>= submitPhase2Invalid_
        it "registry recreated with an extra datum field" $ do
          treasury <- setupTreasury
          let datum = mkRegistryDatumWithExtraFields [P.I 0] (trAddress treasury) (budgetsAfterVendorAPayment treasury)
          payWithTamperedRegistry treasury (datumTxOutL .~ datum) >>= submitPhase2Invalid_
        it "registry spent by the top-level tx, recreated by a sub-tx" $ do
          treasury <- setupTreasury
          let payment = (trVendorA treasury, ada 10_000)
          registryTxOut <- impGetUTxO (trRegistryTxIn treasury)
          let newRegistryTxOut =
                registryTxOut
                  & datumTxOutL .~ mkRegistryDatum (trAddress treasury) (lowerBudgets [payment] (trBudgets treasury))
          subTx <-
            mkPaySubTx treasury (trUtxoA treasury) [payment]
              <&> bodyTxL . outputsTxBodyL %~ (SSeq.:|> newRegistryTxOut)
          submitPhase2Invalid_ $
            mkTopTxWithSubTxs [subTx]
              & bodyTxL . inputsTxBodyL .~ [trRegistryTxIn treasury]
              & setPayeeGuard treasury
        it "sub-tx rewriting the registry, the top-level tx referencing it" $ do
          treasury <- setupTreasury
          registryTxOut <- impGetUTxO (trRegistryTxIn treasury)
          let raisedBudgets = Map.insert (trVendorA treasury) (ada 1_000_000) (trBudgets treasury)
          -- Nothing is paid, so the top level only needs to reference the
          -- registry, which still holds the old budgets
          submitPhase2Invalid_ . referenceRegistry treasury $
            mkTopTxWithSubTxs
              [ mkBasicTx mkBasicTxBody
                  & bodyTxL . inputsTxBodyL .~ [trRegistryTxIn treasury]
                  & bodyTxL . outputsTxBodyL
                    .~ [registryTxOut & datumTxOutL .~ mkRegistryDatum (trAddress treasury) raisedBudgets]
                  & setPayeeGuard treasury
                  & requirePayeeGuard treasury (trAddress treasury) []
              ]
        it "fake registry: same address and datum, without the NFT" $ do
          treasury <- setupTreasury
          fakeRegistryTx <-
            submitTxAnn "Create a fake registry" $
              mkBasicTx mkBasicTxBody
                & bodyTxL . outputsTxBodyL
                  .~ [ mkBasicTxOut (trRegistryAddress treasury) (inject (ada 10))
                         & datumTxOutL .~ mkRegistryDatum (trAddress treasury) (trBudgets treasury)
                     ]
          let fakeTreasury = treasury {trRegistryTxIn = txInAt 0 fakeRegistryTx}
          payVendorA fakeTreasury >>= submitPhase2Invalid_
      describe "native scripts" $ do
        it "registry spent with 3 signatures, without the guard" $ do
          treasury <- setupTreasury
          registryTxOut <- impGetUTxO (trRegistryTxIn treasury)
          withPostFixup (dropSignatures (drop 3 (trSigners treasury))) $
            submitFailingTx
              ( mkBasicTx mkBasicTxBody
                  & bodyTxL . inputsTxBodyL .~ [trRegistryTxIn treasury]
                  & bodyTxL . outputsTxBodyL .~ [registryTxOut]
              )
              [ injectFailure $
                  Conway.ScriptWitnessNotValidatingUTXOW $
                    NES.singleton (trRegistryScriptHash treasury)
              ]
        it "treasury spent with 3 signatures, without the guard" $ do
          treasury <- setupTreasury
          tx <- payFromTreasury treasury (trUtxoA treasury) [vendorAPayment treasury]
          withPostFixup (addSignatures (take 3 (trSigners treasury))) $
            submitFailingTx
              ( tx
                  & bodyTxL . guardsTxBodyL .~ mempty
                  & witsTxL . rdmrsTxWitsL .~ mempty
                  & bodyTxL . feeTxBodyL .~ feeForAddedSignatures
              )
              [injectFailure $ Conway.ScriptWitnessNotValidatingUTXOW $ NES.singleton (trScriptHash treasury)]
    -- A separate small treasury, with no payee guard and no registry: an
    -- oversight committee co-signs every spend. `RequireGuard` with a key hash
    -- only checks that the key hash is in the guards of the piece, and the
    -- ledger requires the signature of every key hash guard.
    describe "key-hash guard variant (oversight committee co-signing)" $ do
      it "pays any address with the oversight signature" $ do
        (oversight, _, _, payTx) <- setupOversightTreasury
        submitTxAnn_ "Pay from the treasury, co-signed by the oversight committee" $
          payTx & bodyTxL . guardsTxBodyL .~ [KeyHashObj oversight]
      it "oversight signature present, but its key hash not in the guards" $ do
        (oversight, signers, treasuryHash, payTx) <- setupOversightTreasury
        -- The multisig signs too, so only the guard is missing
        withPostFixup (addSignatures (asWitness oversight : take 3 signers)) $
          submitFailingTx
            (payTx & bodyTxL . feeTxBodyL .~ feeForAddedSignatures)
            [injectFailure $ Conway.ScriptWitnessNotValidatingUTXOW $ NES.singleton treasuryHash]
      it "oversight key hash in the guards, but no signature" $ do
        (oversight, _, _, payTx) <- setupOversightTreasury
        withPostFixup (dropSignatures [asWitness oversight]) $
          submitFailingTx
            (payTx & bodyTxL . guardsTxBodyL .~ [KeyHashObj oversight])
            [injectFailure $ MissingVKeyWitnessesUTXOW $ NES.singleton (asWitness oversight)]
  where
    -- Output layout of `mkPayTx`: the payments, then the treasury's change,
    -- then the recreated registry. Single payment only
    vendorOutputIx, treasuryChangeOutputIx, registryOutputIx :: Int
    vendorOutputIx = 0
    treasuryChangeOutputIx = 1
    registryOutputIx = 2

    -- Builds the scripts, mints the registry NFT, creates the registry and funds
    -- the treasury
    setupTreasury :: ImpTestM era Treasury
    setupTreasury = do
      signers <- replicateM 5 freshKeyHash
      let signatures m = RequireMOf m (SSeq.fromList (RequireSignature <$> signers))
      (seedTxIn, registryPolicyId) <- freshOneShotPolicy slang
      payeeGuardHash <-
        impAddPlutusScript
          (treasuryPayeeGuardScript slang `applyPlutusParams` [PV4.toData $ transPolicyID registryPolicyId])
          unitPlutusArgs
      let payeeGuard = ScriptHashObj payeeGuardHash
      treasuryHash <- impAddNativeScript $ RequireAllOf [signatures 3, RequireGuard payeeGuard]
      -- `RequireMOf 1` rather than the equivalent `RequireAnyOf`: the Imp fixup
      -- sometimes tries to satisfy every branch of a `RequireAnyOf`, which fails
      -- on the admin path, where the guard is not listed
      registryHash <- impAddNativeScript $ RequireMOf 1 [RequireGuard payeeGuard, signatures 4]
      vendorA <- freshKeyAddrNoPtr_
      vendorB <- freshKeyAddrNoPtr_
      let treasuryAddress = mkAddr treasuryHash treasuryHash
          registryAddress = mkAddr registryHash StakeRefNull
          budgets = Map.fromList [(vendorA, ada 50_000), (vendorB, ada 20_000)]
          registryNft = multiAssetFromList [(registryPolicyId, "registry", 1)]
          registryTxOut =
            mkBasicTxOut registryAddress (MaryValue (ada 10) registryNft)
              & datumTxOutL .~ mkRegistryDatum treasuryAddress budgets
          treasuryTokens =
            multiAssetFromList
              [(PolicyID (hashPlutusScript (alwaysSucceedsNoDatum slang)), "treasury", 1_000)]
          treasuryTxOut = mkBasicTxOut treasuryAddress (inject $ ada 100_000)
      -- Paying into the treasury needs no witness: the payee guard does not run
      tx <-
        submitTxAnn "Mint the registry NFT, create the registry and fund the treasury" $
          mkBasicTx mkBasicTxBody
            & bodyTxL . inputsTxBodyL .~ [seedTxIn]
            & bodyTxL . mintTxBodyL .~ registryNft <> treasuryTokens
            & bodyTxL . outputsTxBodyL
              .~ [registryTxOut, treasuryTxOut & valueTxOutL %~ (<> MaryValue mempty treasuryTokens), treasuryTxOut]
      pure
        Treasury
          { trScriptHash = treasuryHash
          , trAddress = treasuryAddress
          , trSigners = signers
          , trPayeeGuard = payeeGuard
          , trRegistryScriptHash = registryHash
          , trRegistryAddress = registryAddress
          , trRegistryTxIn = txInAt 0 tx
          , trVendorA = vendorA
          , trVendorB = vendorB
          , trBudgets = budgets
          , trTokens = treasuryTokens
          , trUtxoA = txInAt 1 tx
          , trUtxoB = txInAt 2 tx
          }

    -- Registers the treasury's account and DRep. Nothing is paid, so the registry
    -- is only referenced
    registerTreasury :: Treasury -> ImpTestM era ()
    registerTreasury treasury = do
      keyDeposit <- getsPParams ppKeyDepositL
      drepDeposit <- getsPParams ppDRepDepositL
      let credential = treasuryCredential treasury
      submitTxAnn_ "Register the treasury's account and DRep" . referenceRegistry treasury $
        mkBasicTx mkBasicTxBody
          & bodyTxL . certsTxBodyL
            .~ [RegDepositTxCert credential keyDeposit, RegDRepTxCert credential drepDeposit SNothing]

    -- Registers the treasury (step 2) and has the operator direct-deposit
    -- `treasuryAccountDeposit` into its account
    depositIntoTreasuryAccount :: Treasury -> ImpTestM era AccountAddress
    depositIntoTreasuryAccount treasury = do
      registerTreasury treasury
      account <- getAccountAddressFor $ treasuryCredential treasury
      submitTxAnn_ "The operator deposits into the treasury's account" $
        mkBasicTx mkBasicTxBody
          & bodyTxL . directDepositsTxBodyL .~ DirectDeposits (Map.singleton account treasuryAccountDeposit)
      pure account

    treasuryAccountDeposit :: Coin
    treasuryAccountDeposit = ada 3_000

    -- A tx paying each `(payee, amount)` from the treasury UTxO `treasuryTxIn`,
    -- and returning the change to the treasury
    payFromTreasury ::
      Typeable level => Treasury -> TxIn -> [(Addr, Coin)] -> ImpTestM era (Tx level era)
    payFromTreasury treasury treasuryTxIn payments = do
      treasuryValue <- (^. valueTxOutL) <$> impGetUTxO treasuryTxIn
      let change = treasuryValue <-> inject (foldMap snd payments)
      pure $
        mkBasicTx mkBasicTxBody
          & bodyTxL . inputsTxBodyL .~ [treasuryTxIn]
          & bodyTxL . outputsTxBodyL
            .~ SSeq.fromList
              ( [mkBasicTxOut payee (inject amount) | (payee, amount) <- payments]
                  <> [mkBasicTxOut (trAddress treasury) change]
              )
          & setPayeeGuard treasury

    -- A top-level tx paying from the treasury, with the registry recreated with
    -- the budgets lowered accordingly
    mkPayTx :: Treasury -> TxIn -> [(Addr, Coin)] -> ImpTestM era (Tx TopTx era)
    mkPayTx treasury treasuryTxIn payments =
      payFromTreasury treasury treasuryTxIn payments
        >>= spendRegistry treasury (lowerBudgets payments (trBudgets treasury))

    -- Pays vendor A 2K ADA, well within its budget: the transaction the negative
    -- scenarios tamper with
    payVendorA :: Treasury -> ImpTestM era (Tx TopTx era)
    payVendorA treasury = mkPayTx treasury (trUtxoA treasury) [vendorAPayment treasury]

    vendorAPayment :: Treasury -> (Addr, Coin)
    vendorAPayment treasury = (trVendorA treasury, ada 2_000)

    -- The budgets the registry must be recreated with by `payVendorA`
    budgetsAfterVendorAPayment :: Treasury -> Map.Map Addr Coin
    budgetsAfterVendorAPayment treasury = lowerBudgets [vendorAPayment treasury] (trBudgets treasury)

    -- A sub-tx paying from the treasury, declaring the payees it pays in its datum
    mkPaySubTx :: Treasury -> TxIn -> [(Addr, Coin)] -> ImpTestM era (Tx SubTx era)
    mkPaySubTx treasury treasuryTxIn payments =
      payFromTreasury treasury treasuryTxIn payments
        <&> requirePayeeGuard treasury (trAddress treasury) (fst <$> payments)

    -- The operator's top-level tx batching the sub-txs, with the registry
    -- recreated with the budgets lowered by what the sub-txs pay the payees.
    -- `lowerBudgets` ignores outputs to non-payees, such as the treasury's change
    mkPayrollTx :: Treasury -> [Tx SubTx era] -> ImpTestM era (Tx TopTx era)
    mkPayrollTx treasury subTxs =
      spendRegistry treasury (lowerBudgets payments (trBudgets treasury)) (mkTopTxWithSubTxs subTxs)
      where
        payments =
          [ (txOut ^. addrTxOutL, txOut ^. coinTxOutL)
          | subTx <- subTxs
          , txOut <- toList (subTx ^. bodyTxL . outputsTxBodyL)
          ]

    -- Requires the payee guard at the top level, with the datum `(treasuryAddress, payees)`
    requirePayeeGuard :: Treasury -> Addr -> [Addr] -> Tx SubTx era -> Tx SubTx era
    requirePayeeGuard treasury treasuryAddress payees subTx =
      subTx
        & bodyTxL . requiredTopLevelGuardsTxBodyL
          .~ Map.singleton
            (trPayeeGuard treasury)
            ( SJust . Data $
                P.Constr
                  0
                  [PV4.toData $ transAddrV4 @era treasuryAddress, P.List (PV4.toData . transAddrV4 @era <$> payees)]
            )

    -- Spends the registry on its pay path, recreating it with `newBudgets`
    spendRegistry :: Treasury -> Map.Map Addr Coin -> Tx TopTx era -> ImpTestM era (Tx TopTx era)
    spendRegistry treasury newBudgets tx = do
      registryTxOut <- impGetUTxO (trRegistryTxIn treasury)
      pure $
        tx
          & bodyTxL . inputsTxBodyL %~ Set.insert (trRegistryTxIn treasury)
          & bodyTxL . outputsTxBodyL
            %~ (SSeq.:|> (registryTxOut & datumTxOutL .~ mkRegistryDatum (trAddress treasury) newBudgets))
          & setPayeeGuard treasury

    referenceRegistry :: Treasury -> Tx TopTx era -> Tx TopTx era
    referenceRegistry treasury tx =
      tx
        & bodyTxL . referenceInputsTxBodyL %~ Set.insert (trRegistryTxIn treasury)
        & setPayeeGuard treasury

    -- Lists the payee guard as the only guard of the piece, with an explicit
    -- redeemer: the fixup gives every guard run in a batch the whole
    -- `ppMaxTxExUnitsL`, which exceeds the limit as soon as it runs twice. Just under a
    -- third of the Imp limit (10M memory, 10B steps) covers the largest batch, the
    -- payroll, with three runs
    setPayeeGuard :: Treasury -> Tx level era -> Tx level era
    setPayeeGuard treasury tx =
      tx
        & bodyTxL . guardsTxBodyL .~ [trPayeeGuard treasury]
        & witsTxL . rdmrsTxWitsL . unRedeemersL
          %~ Map.insert (GuardingPurpose (AsIx 0)) (Data (P.Constr 0 []), ExUnits 3_000_000 3_000_000_000)

    lowerBudgets :: [(Addr, Coin)] -> Map.Map Addr Coin -> Map.Map Addr Coin
    lowerBudgets payments budgets = foldr (\(payee, amount) -> Map.adjust (<-> amount) payee) budgets payments

    expectRegistryBudgets :: Treasury -> TxIn -> Map.Map Addr Coin -> ImpTestM era ()
    expectRegistryBudgets treasury registryTxIn budgets =
      ((^. datumTxOutL) <$> impGetUTxO registryTxIn)
        `shouldReturn` mkRegistryDatum (trAddress treasury) budgets

    -- Inline datum `(treasuryAddress, budgets)` of the registry
    mkRegistryDatum :: Addr -> Map.Map Addr Coin -> Datum era
    mkRegistryDatum = mkRegistryDatumWithExtraFields []

    mkRegistryDatumWithExtraFields :: [P.Data] -> Addr -> Map.Map Addr Coin -> Datum era
    mkRegistryDatumWithExtraFields extraFields treasuryAddress budgets =
      Datum . dataToBinaryData . Data . P.Constr 0 $
        [ PV4.toData $ transAddrV4 @era treasuryAddress
        , P.Map
            [(PV4.toData $ transAddrV4 @era addr, P.I $ unCoin budget) | (addr, budget) <- Map.toList budgets]
        ]
          <> extraFields

    -- The key-hash variant: the oversight key hash, the 5 signers, and a treasury locked by
    -- `RequireAllOf [RequireMOf 3 signers, RequireGuard oversight]`, with a tx
    -- paying 1K ADA from it to any address. The tx does not list the guard yet
    setupOversightTreasury :: ImpTestM era (KeyHash Guard, [KeyHash Witness], ScriptHash, Tx TopTx era)
    setupOversightTreasury = do
      signers <- replicateM 5 freshKeyHash
      oversight <- freshKeyHash
      treasuryHash <-
        impAddNativeScript $
          RequireAllOf
            [RequireMOf 3 (SSeq.fromList (RequireSignature <$> signers)), RequireGuard (KeyHashObj oversight)]
      treasuryTxIn <- sendCoinTo (mkAddr treasuryHash StakeRefNull) (ada 10_000)
      addr <- freshKeyAddrNoPtr_
      pure
        ( oversight
        , signers
        , treasuryHash
        , mkBasicTx mkBasicTxBody
            & bodyTxL . inputsTxBodyL .~ [treasuryTxIn]
            & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut addr (inject (ada 1_000))]
        )

    ada :: Integer -> Coin
    ada = Coin . (* 1_000_000)

    -- The fixup computes the fee before `addSignatures` adds witnesses, so tests
    -- adding them set a fee large enough for them
    feeForAddedSignatures :: Coin
    feeForAddedSignatures = ada 5

    -- Signs after the fixup, for signatures the fixup would not add
    addSignatures :: [KeyHash Witness] -> Tx TopTx era -> ImpTestM era (Tx TopTx era)
    addSignatures keyHashes tx = do
      keyPairs <- mapM getKeyPair keyHashes
      pure $ tx & witsTxL . addrTxWitsL <>~ mkWitnessesVKey (hashAnnotated (tx ^. bodyTxL)) keyPairs

    -- Removes signatures the fixup added
    dropSignatures :: [KeyHash Witness] -> Tx TopTx era -> ImpTestM era (Tx TopTx era)
    dropSignatures keyHashes tx =
      pure $ tx & witsTxL . addrTxWitsL %~ Set.filter ((`notElem` keyHashes) . witVKeyHash)

    -- Pays vendor A, with the recreated registry modified by `tamper`
    payWithTamperedRegistry :: Treasury -> (TxOut era -> TxOut era) -> ImpTestM era (Tx TopTx era)
    payWithTamperedRegistry treasury tamper = payVendorA treasury <&> adjustTxOutAt registryOutputIx tamper

-- | The one-shot NFT policy ('oneShotNftPolicyScript'), which the registry of
-- 'treasuryPayeeBudgetsSpec' uses, and any scenario needing an NFT. It can
-- only mint in a tx spending the seed UTxO it is parameterized by, so the NFT
-- is unique by construction, with no trust in whoever mints it. It never
-- allows burning, so nobody can destroy the NFT.
oneShotNftPolicySpec ::
  forall era l.
  (DijkstraEraImp era, PlutusLanguage l) =>
  SLanguage l ->
  SpecWith (ImpInit (LedgerSpec era))
oneShotNftPolicySpec slang = do
  describe "oneShotNftPolicy" $ do
    describe "nominal scenarios" $ do
      it "mints exactly one token in the tx spending the seed" $ do
        (seedTxIn, policyId) <- freshOneShotPolicy slang
        submitTxAnn_ "Mint the NFT, spending the seed" =<< mkMintTx [seedTxIn] [(policyId, assetName, 1)]
    describe "negative scenarios: policy fails" $ do
      it "mints without spending the seed" $ do
        (_seedTxIn, policyId) <- freshOneShotPolicy slang
        mkMintTx [] [(policyId, assetName, 1)] >>= submitPhase2Invalid_
      it "mints a second token after the seed is spent" $ do
        (seedTxIn, policyId) <- freshOneShotPolicy slang
        submitTxAnn_ "Mint the NFT, spending the seed" =<< mkMintTx [seedTxIn] [(policyId, assetName, 1)]
        mkMintTx [] [(policyId, assetName, 1)] >>= submitPhase2Invalid_
      it "mints two tokens of the asset name" $ do
        (seedTxIn, policyId) <- freshOneShotPolicy slang
        mkMintTx [seedTxIn] [(policyId, assetName, 2)] >>= submitPhase2Invalid_
      it "mints one token each of two asset names" $ do
        (seedTxIn, policyId) <- freshOneShotPolicy slang
        mkMintTx [seedTxIn] [(policyId, assetName, 1), (policyId, "other", 1)]
          >>= submitPhase2Invalid_
      it "burns the NFT" $ do
        (seedTxIn, policyId) <- freshOneShotPolicy slang
        mintTx <-
          submitTxAnn "Mint the NFT, spending the seed" =<< mkMintTx [seedTxIn] [(policyId, assetName, 1)]
        -- The seed is spent, so this also fails the seed check: no token can
        -- exist before the seed is spent, so the no-burn rule is defence in
        -- depth and cannot be tested on its own
        submitPhase2Invalid_ $
          mkBasicTx mkBasicTxBody
            & bodyTxL . inputsTxBodyL .~ [txInAt 0 mintTx]
            & bodyTxL . mintTxBodyL .~ multiAssetFromList [(policyId, assetName, -1)]
  where
    assetName = "nft"

    -- Mints `tokens`, spending `txIns`, into one output at a fresh address
    mkMintTx :: [TxIn] -> [(PolicyID, AssetName, Integer)] -> ImpTestM era (Tx TopTx era)
    mkMintTx txIns tokens = do
      addr <- freshKeyAddrNoPtr_
      let minted = multiAssetFromList tokens
      pure $
        mkBasicTx mkBasicTxBody
          & bodyTxL . inputsTxBodyL .~ Set.fromList txIns
          & bodyTxL . mintTxBodyL .~ minted
          & bodyTxL . outputsTxBodyL .~ [mkBasicTxOut addr (MaryValue mempty minted)]

-- | A fresh seed UTxO, and the one-shot NFT policy parameterized by it
freshOneShotPolicy ::
  forall era l. (DijkstraEraImp era, PlutusLanguage l) => SLanguage l -> ImpTestM era (TxIn, PolicyID)
freshOneShotPolicy slang = do
  seedTxIn <- freshKeyAddrNoPtr_ >>= (`sendCoinTo` Coin 10_000_000)
  policyHash <-
    impAddPlutusScript
      (oneShotNftPolicyScript slang `applyPlutusParams` [PV4.toData $ transTxInV4 seedTxIn])
      unitPlutusArgs
  pure (seedTxIn, PolicyID policyHash)

-- | Arguments for `impAddPlutusScript` that only checks the script runs: unit
-- redeemer and no datum
unitPlutusArgs :: PlutusArgs
unitPlutusArgs = PlutusArgs (P.Constr 0 []) Nothing

-- | Lets negative scenarios tamper with the output at index `ix` of the tx
adjustTxOutAt :: EraTx era => Int -> (TxOut era -> TxOut era) -> Tx l era -> Tx l era
adjustTxOutAt ix f =
  bodyTxL . outputsTxBodyL
    %~ SSeq.fromList . zipWith (\i txOut -> if i == ix then f txOut else txOut) [0 ..] . toList

-- | An address as a PlutusV4 script sees it in the address of a tx output.
transAddrV4 :: forall era. DijkstraEraImp era => Addr -> PV4.Address
transAddrV4 addr =
  case transTxOutV4 @era (TxOutFromOutput minBound) (mkBasicTxOut addr mempty) of
    Right txOut -> PV4.txOutAddress txOut
    Left err -> error $ "Untranslatable address: " <> show err

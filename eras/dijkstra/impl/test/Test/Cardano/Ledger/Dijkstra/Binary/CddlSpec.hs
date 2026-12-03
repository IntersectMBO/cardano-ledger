{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cardano.Ledger.Dijkstra.Binary.CddlSpec (spec) where

import Cardano.Ledger.Alonzo.Scripts (CostModels)
import Cardano.Ledger.Alonzo.TxWits (Redeemers)
import Cardano.Ledger.Block (Block (Block), EbReferencesAnnouncement)
import Cardano.Ledger.Conway.Governance (
  GovAction,
  ProposalProcedure,
  VotingProcedure,
  VotingProcedures,
 )
import Cardano.Ledger.Core
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.Block.Endorser (EraEndorserBlock (EbReferences))
import Cardano.Ledger.Dijkstra.HuddleSpec (dijkstraCDDL)
import Cardano.Ledger.Dijkstra.Scripts (AccountBalanceInterval, AccountBalanceIntervals)
import Cardano.Ledger.Dijkstra.Tx (Tx (..))
import Cardano.Ledger.MempoolTx (MempoolTx)
import Cardano.Ledger.Plutus.Data (Data, Datum)
import Cardano.Protocol.Crypto (StandardCrypto)
import qualified Cardano.Protocol.Leios.BlockHeader as Leios
import Data.OSet.Strict (OSet)
import Test.Cardano.Ledger.Alonzo.Arbitrary (genDatumPresent, genNonEmptyRedeemers)
import Test.Cardano.Ledger.Binary.Cuddle (
  huddleDecoderEquivalenceSpec,
  huddleRoundTripAnnCborSpec,
  huddleRoundTripCborSpec,
  huddleRoundTripGenValidate,
  noTwiddle,
  specWithHuddle,
 )
import Test.Cardano.Ledger.Common
import Test.Cardano.Ledger.Conway.Arbitrary (genNonEmptyVotingProcedures)
import Test.Cardano.Ledger.Core.Binary (
  fullAnnCddlSpec,
  fullAnnGenCddlSpec,
  fullCddlSpec,
  fullGenCddlSpec,
 )
import Test.Cardano.Ledger.Dijkstra.Arbitrary (
  genNonEmptyAccountBalanceIntervals,
  genSmallDijkstraCertBlockBody,
  genSmallDijkstraTxsBlockBody,
 )
import Test.Cardano.Ledger.Dijkstra.Binary.Annotator ()
import Test.Cardano.Protocol.Leios.BlockHeader.Arbitrary ()

genLeiosBlock :: Gen (Block (Leios.Header StandardCrypto) DijkstraEra)
genLeiosBlock = Block <$> arbitrary <*> genSmallDijkstraTxsBlockBody

spec :: Spec
spec = do
  describe "CDDL" $ do
    let v = eraProtVerHigh @DijkstraEra
    -- TODO: remove `noTwiddle` once the CDDL test rework lands. The twiddler generates
    -- indefinite-length bytes and text, which are no longer accepted by the decoders.
    describe "Huddle" $ specWithHuddle dijkstraCDDL . noTwiddle $ do
      describe "TxsRB" $
        fullAnnGenCddlSpec @(BlockBody DijkstraEra) genSmallDijkstraTxsBlockBody v "block_body"
      describe "CertRB" $
        fullAnnGenCddlSpec @(BlockBody DijkstraEra) genSmallDijkstraCertBlockBody v "block_body"
      fullCddlSpec @(AccountBalanceInterval DijkstraEra) v "account_balance_interval"
      fullGenCddlSpec @(AccountBalanceIntervals DijkstraEra)
        genNonEmptyAccountBalanceIntervals
        v
        "account_balance_intervals"
      modifyMaxSize (min 70) $
        fullCddlSpec @(Value DijkstraEra) v "value"
      fullAnnCddlSpec @(TxBody TopTx DijkstraEra) v "transaction_body"
      fullAnnCddlSpec @(TxBody SubTx DijkstraEra) v "sub_transaction_body"
      fullAnnCddlSpec @(TxAuxData DijkstraEra) v "auxiliary_data"
      fullAnnCddlSpec @(NativeScript DijkstraEra) v "native_script"
      fullAnnCddlSpec @(Data DijkstraEra) v "plutus_data"
      fullCddlSpec @(TxOut DijkstraEra) v "transaction_output"
      fullAnnCddlSpec @(Script DijkstraEra) v "script"
      fullGenCddlSpec @(Datum DijkstraEra) genDatumPresent v "datum_option"
      fullAnnCddlSpec @(TxWits DijkstraEra) v "transaction_witness_set"
      fullCddlSpec @(PParamsUpdate DijkstraEra) v "protocol_param_update"
      fullCddlSpec @CostModels v "cost_models"
      fullAnnGenCddlSpec @(Redeemers DijkstraEra) genNonEmptyRedeemers v "redeemers"
      fullAnnCddlSpec @(MempoolTx DijkstraEra) v "mempool_transaction"
      fullAnnCddlSpec @(Tx TopTx DijkstraEra) v "block_transaction"
      fullAnnCddlSpec @(Tx SubTx DijkstraEra) v "sub_transaction"
      fullCddlSpec @(VotingProcedure DijkstraEra) v "voting_procedure"
      fullCddlSpec @(ProposalProcedure DijkstraEra) v "proposal_procedure"
      fullCddlSpec @(GovAction DijkstraEra) v "gov_action"
      fullCddlSpec @(TxCert DijkstraEra) v "certificate"
      fullCddlSpec @(OSet (TxCert DijkstraEra)) v "certificates"
      fullCddlSpec @(OSet (ProposalProcedure DijkstraEra)) v "proposal_procedures"
      fullGenCddlSpec @(VotingProcedures DijkstraEra) genNonEmptyVotingProcedures v "voting_procedures"
      -- Leios block header
      huddleRoundTripAnnCborSpec @(Leios.Header StandardCrypto) v "header"
      huddleRoundTripCborSpec @(Leios.Header StandardCrypto) v "header"
      huddleRoundTripGenValidate @(Leios.Header StandardCrypto) arbitrary v "header"
      huddleDecoderEquivalenceSpec @(Leios.Header StandardCrypto) v "header"
      huddleRoundTripCborSpec @(Leios.HeaderBody StandardCrypto) v "header_body"
      huddleRoundTripGenValidate @(Leios.HeaderBody StandardCrypto) arbitrary v "header_body"
      huddleRoundTripGenValidate @(Block (Leios.Header StandardCrypto) DijkstraEra)
        genLeiosBlock
        v
        "block"
      fullCddlSpec @(EbReferences DijkstraEra) v "eb_references"
      fullCddlSpec @EbReferencesAnnouncement v "eb_references_announcement"

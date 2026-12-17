{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fno-omit-interface-pragmas #-}
{-# OPTIONS_GHC -fplugin-opt Plinth.Plugin:target-version=1.2.0 #-}

module Cardano.Ledger.Plutus.Preprocessor.Binary.V4 where

import Cardano.Ledger.Plutus.Language (PlutusBinary)
import Cardano.Ledger.Plutus.Preprocessor.Binary.Common (compiledCodeToPlutusBinary)
import Cardano.Ledger.Plutus.Preprocessor.Source.V4
import Language.Haskell.TH
import qualified PlutusTx as P (compile)

-- ==========================================================================
-- Turn the Template Haskell Declarations into real haskell functions

$alwaysSucceedsNoDatumQ
$alwaysSucceedsWithDatumQ
$alwaysFailsNoDatumQ
$alwaysFailsWithDatumQ
$redeemerSameAsDatumQ
$evenDatumQ
$evenRedeemerNoDatumQ
$evenRedeemerWithDatumQ
$purposeIsWellformedNoDatumQ
$purposeIsWellformedWithDatumQ
$datumIsWellformedQ
$inputsOutputsAreNotEmptyNoDatumQ
$inputsOutputsAreNotEmptyWithDatumQ
$inputsOverlapsWithRefInputsQ
$ensureTreasuryReserveQ
$inputSpendingGuardQ
$partialWithdrawalVestingScriptQ
$mintBurnSameTxScriptQ
$partialFillRfqScriptQ
$treasuryPayeeGuardScriptQ
$oneShotNftPolicyScriptQ

-- ================================================================
-- Compile and serialize the real functions as Plutus scripts.
-- Here is where we depend on plutus-plugin.

alwaysSucceedsNoDatumBytes :: (Q [Dec], PlutusBinary)
alwaysSucceedsNoDatumBytes =
  ( alwaysSucceedsNoDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||alwaysSucceedsNoDatum||])
  )

alwaysSucceedsWithDatumBytes :: (Q [Dec], PlutusBinary)
alwaysSucceedsWithDatumBytes =
  ( alwaysSucceedsWithDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||alwaysSucceedsWithDatum||])
  )

alwaysFailsNoDatumBytes :: (Q [Dec], PlutusBinary)
alwaysFailsNoDatumBytes =
  ( alwaysFailsNoDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||alwaysFailsNoDatum||])
  )

alwaysFailsWithDatumBytes :: (Q [Dec], PlutusBinary)
alwaysFailsWithDatumBytes =
  ( alwaysFailsWithDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||alwaysFailsWithDatum||])
  )

redeemerSameAsDatumBytes :: (Q [Dec], PlutusBinary)
redeemerSameAsDatumBytes =
  ( redeemerSameAsDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||redeemerSameAsDatum||])
  )

evenDatumBytes :: (Q [Dec], PlutusBinary)
evenDatumBytes =
  ( evenDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||evenDatum||])
  )

evenRedeemerNoDatumBytes :: (Q [Dec], PlutusBinary)
evenRedeemerNoDatumBytes =
  ( evenRedeemerNoDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||evenRedeemerNoDatum||])
  )

evenRedeemerWithDatumBytes :: (Q [Dec], PlutusBinary)
evenRedeemerWithDatumBytes =
  ( evenRedeemerWithDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||evenRedeemerWithDatum||])
  )

purposeIsWellformedNoDatumBytes :: (Q [Dec], PlutusBinary)
purposeIsWellformedNoDatumBytes =
  ( purposeIsWellformedNoDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||purposeIsWellformedNoDatum||])
  )

purposeIsWellformedWithDatumBytes :: (Q [Dec], PlutusBinary)
purposeIsWellformedWithDatumBytes =
  ( purposeIsWellformedWithDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||purposeIsWellformedWithDatum||])
  )

datumIsWellformedBytes :: (Q [Dec], PlutusBinary)
datumIsWellformedBytes =
  ( datumIsWellformedQ
  , compiledCodeToPlutusBinary $$(P.compile [||datumIsWellformed||])
  )

inputsOutputsAreNotEmptyNoDatumBytes :: (Q [Dec], PlutusBinary)
inputsOutputsAreNotEmptyNoDatumBytes =
  ( inputsOutputsAreNotEmptyNoDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||inputsOutputsAreNotEmptyNoDatum||])
  )

inputsOutputsAreNotEmptyWithDatumBytes :: (Q [Dec], PlutusBinary)
inputsOutputsAreNotEmptyWithDatumBytes =
  ( inputsOutputsAreNotEmptyWithDatumQ
  , compiledCodeToPlutusBinary $$(P.compile [||inputsOutputsAreNotEmptyWithDatum||])
  )

inputsOverlapsWithRefInputsBytes :: (Q [Dec], PlutusBinary)
inputsOverlapsWithRefInputsBytes =
  ( inputsOverlapsWithRefInputsQ
  , compiledCodeToPlutusBinary $$(P.compile [||inputsOverlapsWithRefInputs||])
  )

ensureTreasuryReserveBytes :: (Q [Dec], PlutusBinary)
ensureTreasuryReserveBytes =
  ( ensureTreasuryReserveQ
  , compiledCodeToPlutusBinary $$(P.compile [||ensureTreasuryReserve||])
  )

inputSpendingGuardBytes :: (Q [Dec], PlutusBinary)
inputSpendingGuardBytes =
  ( inputSpendingGuardQ
  , compiledCodeToPlutusBinary $$(P.compile [||inputSpendingGuard||])
  )

partialWithdrawalVestingScriptBytes :: (Q [Dec], PlutusBinary)
partialWithdrawalVestingScriptBytes =
  ( partialWithdrawalVestingScriptQ
  , compiledCodeToPlutusBinary $$(P.compile [||partialWithdrawalVestingScript||])
  )

mintBurnSameTxScriptBytes :: (Q [Dec], PlutusBinary)
mintBurnSameTxScriptBytes =
  ( mintBurnSameTxScriptQ
  , compiledCodeToPlutusBinary $$(P.compile [||mintBurnSameTxScript||])
  )

partialFillRfqScriptBytes :: (Q [Dec], PlutusBinary)
partialFillRfqScriptBytes =
  ( partialFillRfqScriptQ
  , compiledCodeToPlutusBinary $$(P.compile [||partialFillRfqScript||])
  )

treasuryPayeeGuardScriptBytes :: (Q [Dec], PlutusBinary)
treasuryPayeeGuardScriptBytes =
  ( treasuryPayeeGuardScriptQ
  , compiledCodeToPlutusBinary $$(P.compile [||treasuryPayeeGuardScript||])
  )

oneShotNftPolicyScriptBytes :: (Q [Dec], PlutusBinary)
oneShotNftPolicyScriptBytes =
  ( oneShotNftPolicyScriptQ
  , compiledCodeToPlutusBinary $$(P.compile [||oneShotNftPolicyScript||])
  )

{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Dijkstra.HuddleSpec (
  module Cardano.Ledger.Conway.HuddleSpec,
  DijkstraEra,
  dijkstraCDDL,
  dijkstraMultiasset,
  dijkstraValueRule,
  guardsRule,
  subTransactionsRule,
  subTransactionRule,
  subTransactionBodyRule,
  requiredTopLevelGuardsRule,
  directDepositsRule,
  dijkstraScriptRule,
  dijkstraNativeScriptRule,
  scriptRequireGuardGroup,
  dijkstraRedeemerTagRule,
  auxiliaryDataMapRule,
  ebReferencesRule,
  nonemptySizedOMap,
) where

import Cardano.Crypto.Leios (LeiosSignature, leiosSignatureSize, leiosSignatureToBytes)
import Cardano.Ledger.Binary (
  maxLeiosCertSignersBytes,
  rawDecodeFixedSized,
  rawEncodeFixedSized,
 )
import Cardano.Ledger.Conway.HuddleSpec hiding (poolParamsGroup)
import Cardano.Ledger.Dijkstra (DijkstraEra)
import Cardano.Ledger.Dijkstra.BlockBody (maxTxsPerBlock)
import Cardano.Ledger.Huddle.Gen (
  CBORGen,
  MonadGen (choose, liftGen),
  RuleTerm (..),
  TermValidator,
  annotate,
  antiChoose,
  commitSuchThat,
  elements,
  faultyBool,
  genNBytes,
  genRule,
  generateFromGRef,
  generateFromName,
  liftAntiGen,
  oneof,
  replicateMNorm,
  scale,
  toCanonical,
  twiddleArray,
  twiddleMap,
  unwrapSingleOrError,
  validateArrayTerm,
  validateBytesTerm,
  validateFromName,
  (||!),
 )
import Cardano.Ledger.Huddle.Gen qualified as Gen
import Cardano.Ledger.State (
  BlsKey (..),
 )
import Codec.CBOR.Term (Term (..))
import Control.Monad (unless, void)
import Data.Bits (finiteBitSize)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (traverse_)
import Data.Function ((&))
import Data.Maybe (fromJust, isNothing, mapMaybe, maybeToList)
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text ()
import Data.Text qualified as T
import Data.Word (Word16, Word64)
import GHC.TypeLits (KnownSymbol)
import Test.Cardano.Crypto.Leios.Gen (genLeiosSignature)
import Test.Cardano.Ledger.Core.Arbitrary ()
import Text.Heredoc
import Prelude hiding ((/))

dijkstraCDDL :: Huddle
dijkstraCDDL =
  collectFromInit
    [ HIRule $ huddleRule @"block" (Proxy @DijkstraEra)
    , HIRule $ huddleRule @"block_transaction" (Proxy @DijkstraEra)
    , HIRule $ huddleRule @"mempool_transaction" (Proxy @DijkstraEra)
    , HIRule $ huddleRule @"kes_signature" (Proxy @DijkstraEra)
    , HIRule $ huddleRule @"language" (Proxy @DijkstraEra)
    , HIRule $ huddleRule @"potential_languages" (Proxy @DijkstraEra)
    , HIRule $ huddleRule @"signkey_kes" (Proxy @DijkstraEra)
    , HIRule $ huddleRule @"certificate" (Proxy @DijkstraEra)
    , HIRule $ huddleRule @"eb_references" (Proxy @DijkstraEra)
    ]

ebReferencesRule ::
  forall era.
  ( HuddleRule "hash32" era
  , HuddleRule2 "nonempty_omap_sized16" era
  ) =>
  Proxy "eb_references" ->
  Proxy era ->
  Rule
ebReferencesRule pname p =
  comment
    [str| Transaction hash to transaction size in bytes, where the size is that of
        | the transaction as encoded in a block body, including the is_valid flag.
        | This is one byte more than the size the transaction fee is based on.
        | The order of entries is significant and must be preserved.
        | Duplicate transaction hashes are not allowed.
        |]
    $ pname
      =.= huddleRule2 @"nonempty_omap_sized16" p (huddleRule @"hash32" p) (VUInt `sized` (4 :: Word64))

nonemptySizedOMap ::
  (KnownSymbol name, IsType0 k, IsType0 v) => Word64 -> Proxy name -> k -> v -> GRuleCall
nonemptySizedOMap maxEntries pname = binding2 $ \k v ->
  comment
    [str| A non-empty map in which the order of entries is significant
        | and must be preserved. Duplicate keys are not allowed.
        | It also bounds the number of entries.
        |]
    . withCBORGen (generator k v)
    . withOverrideValidator validator
    $ pname =.= mp [1 <+ asKey k ==> v +> maxEntries]
  where
    hasNoDuplicates (TMapI kvs) = hasNoDuplicates $ TMap kvs
    hasNoDuplicates (TMap kvs) = length kvs == length (Set.fromList $ toCanonical . fst <$> kvs)
    hasNoDuplicates _ = False

    generator kRef vRef = do
      n <- liftAntiGen . Gen.sized $ \sz -> antiChoose (1, max 1 $ min (fromIntegral maxEntries) sz) (0, 0)
      let genTerm ref = scale (`div` (n + 1)) $ unwrapSingleOrError <$> generateFromGRef ref
      uniqueKeys <- nubOrd <$> replicateMNorm n (genTerm kRef)
      repeatFirst <- liftAntiGen $ faultyBool False
      let keys = if repeatFirst then uniqueKeys <> take 1 uniqueKeys else uniqueKeys
      values <- replicateMNorm (length keys) (genTerm vRef)
      SingleTerm <$> twiddleMap (zip keys values)

    validator :: TermValidator -> TermValidator
    validator oldValidator term = do
      oldValidator term
      unless (hasNoDuplicates term) $ fail "nonempty_omap has duplicate keys"

instance HuddleRule "eb_references" DijkstraEra where
  huddleRuleNamed = ebReferencesRule

guardsRule ::
  forall era.
  ( HuddleRule "addr_keyhash" era
  , HuddleRule "credential" era
  , HuddleRule1 "nonempty_set" era
  , HuddleRule1 "nonempty_oset" era
  ) =>
  Proxy "guards" ->
  Proxy era ->
  Rule
guardsRule pname p =
  pname
    =.= huddleRule1 @"nonempty_set" p (huddleRule @"addr_keyhash" p)
    / huddleRule1 @"nonempty_oset" p (huddleRule @"credential" p)

subTransactionsRule ::
  forall era.
  ( HuddleRule "sub_transaction" era
  , HuddleRule1 "nonempty_oset" era
  , HuddleRule "transaction_witness_set" era
  , HuddleRule "auxiliary_data" era
  ) =>
  Proxy "sub_transactions" ->
  Proxy era ->
  Rule
subTransactionsRule pname p =
  comment
    [str| All the subtransactions in the oset must have unique transaction body
        | hashes.
        |]
    $ withCBORGen generate
    $ withValidator validator
    $ pname =.= huddleRule1 @"nonempty_oset" p (huddleRule @"sub_transaction" p)
  where
    -- The Haskell representation is @OMap TxId (Tx SubTx era)@: dedup is by
    -- body hash, so both the generator and the validator must work in terms
    -- of body equality, not full-element equality (which is what the generic
    -- @nonempty_oset@ validator checks).
    validator term = do
      let
        bodyOf (TList (b : _)) = Just b
        bodyOf (TListI (b : _)) = Just b
        bodyOf _ = Nothing
        validateInner t = do
          elems <- validateArrayTerm t
          let bodies = mapMaybe bodyOf elems
          unless (length bodies == length (nubOrd bodies)) $
            fail "duplicate sub_transaction bodies"
          traverse_ (validateFromName "sub_transaction") elems
      case term of
        TTagged 258 x -> validateInner x
        x -> validateInner x
    generate = do
      nElems <- Gen.sized $ \sz -> choose (1, max 1 (min sz 3))
      let subTxGen = scale (`div` 2) $ genRule @"sub_transaction" @era
      txs <- uniqueByBody nElems subTxGen
      elemsArr <- twiddleArray txs
      tagged <- Gen.arbitrary
      pure $ SingleTerm $ if tagged then TTagged 258 elemsArr else elemsArr
    uniqueByBody :: Int -> CBORGen Term -> CBORGen [Term]
    uniqueByBody n gen = loop [] n
      where
        loop acc k
          | k <= 0 = pure acc
          | otherwise = do
              genUniqueBodies <-
                annotate "unique" $
                  if null acc
                    then pure True
                    else faultyBool True
              tx <-
                if genUniqueBodies
                  then gen `commitSuchThat` \tx -> bodyOf tx `notElem` map bodyOf acc
                  else do
                    txWitSet <- genRule @"transaction_witness_set" @era
                    mAuxData <-
                      oneof
                        [ pure Nothing
                        , Just <$> genRule @"auxiliary_data" @era
                        ]
                    body <- elements $ fromJust . bodyOf <$> acc
                    twiddleArray $ body : txWitSet : maybeToList mAuxData
              loop (tx : acc) (k - 1)

        bodyOf (TList (b : _)) = Just b
        bodyOf (TListI (b : _)) = Just b
        bodyOf _ = Nothing

subTransactionRule ::
  forall era.
  ( HuddleRule "sub_transaction_body" era
  , HuddleRule "transaction_witness_set" era
  , HuddleRule "auxiliary_data" era
  ) =>
  Proxy "sub_transaction" ->
  Proxy era ->
  Rule
subTransactionRule pname p =
  pname
    =.= arr
      [ a (huddleRule @"sub_transaction_body" p)
      , a (huddleRule @"transaction_witness_set" p)
      , a (huddleRule @"auxiliary_data" p / VNil)
      ]

subTransactionBodyRule ::
  forall era.
  ( HuddleRule "transaction_input" era
  , HuddleRule "transaction_output" era
  , HuddleRule "slot" era
  , HuddleRule "certificates" era
  , HuddleRule "withdrawals" era
  , HuddleRule "auxiliary_data_hash" era
  , HuddleRule "mint" era
  , HuddleRule "script_data_hash" era
  , HuddleRule "network_id" era
  , HuddleRule "voting_procedures" era
  , HuddleRule "proposal_procedures" era
  , HuddleRule "coin" era
  , HuddleRule "positive_coin" era
  , HuddleRule "guards" era
  , HuddleRule "required_top_level_guards" era
  , HuddleRule "direct_deposits" era
  , HuddleRule "account_balance_intervals" era
  , HuddleRule1 "set" era
  , HuddleRule1 "nonempty_set" era
  ) =>
  Proxy "sub_transaction_body" ->
  Proxy era ->
  Rule
subTransactionBodyRule pname p =
  pname
    =.= mp
      [ idx 0 ==> huddleRule1 @"set" p (huddleRule @"transaction_input" p)
      , idx 1 ==> arr [0 <+ a (huddleRule @"transaction_output" p)]
      , opt (idx 3 ==> huddleRule @"slot" p)
      , opt (idx 4 ==> huddleRule @"certificates" p)
      , opt (idx 5 ==> huddleRule @"withdrawals" p)
      , opt (idx 7 ==> huddleRule @"auxiliary_data_hash" p)
      , opt (idx 8 ==> huddleRule @"slot" p)
      , opt (idx 9 ==> huddleRule @"mint" p)
      , opt (idx 11 ==> huddleRule @"script_data_hash" p)
      , opt (idx 14 ==> huddleRule @"guards" p)
      , opt (idx 15 ==> huddleRule @"network_id" p)
      , opt (idx 18 ==> huddleRule1 @"nonempty_set" p (huddleRule @"transaction_input" p))
      , opt (idx 19 ==> huddleRule @"voting_procedures" p)
      , opt (idx 20 ==> huddleRule @"proposal_procedures" p)
      , opt (idx 21 ==> huddleRule @"coin" p)
      , opt (idx 22 ==> huddleRule @"positive_coin" p)
      , opt (idx 24 ==> huddleRule @"required_top_level_guards" p)
      , opt (idx 25 ==> huddleRule @"direct_deposits" p)
      , opt (idx 26 ==> huddleRule @"account_balance_intervals" p)
      ]

requiredTopLevelGuardsRule ::
  forall era.
  ( HuddleRule "credential" era
  , HuddleRule "plutus_data" era
  ) =>
  Proxy "required_top_level_guards" ->
  Proxy era ->
  Rule
requiredTopLevelGuardsRule pname p =
  pname
    =.= mp
      [ 1
          <+ asKey (huddleRule @"credential" p)
          ==> huddleRule1 @"nullable" p (huddleRule @"plutus_data" p)
      ]

directDepositsRule ::
  forall era.
  ( HuddleRule "reward_account" era
  , HuddleRule "coin" era
  ) =>
  Proxy "direct_deposits" ->
  Proxy era ->
  Rule
directDepositsRule pname p =
  pname
    =.= mp
      [ 1
          <+ asKey (huddleRule @"reward_account" p)
          ==> huddleRule @"coin" p
      ]

accountBalanceIntervals ::
  forall era name.
  ( HuddleRule "reward_account" era
  , HuddleRule "account_balance_interval" era
  , KnownSymbol name
  ) =>
  Proxy name ->
  Proxy era ->
  Rule
accountBalanceIntervals pname p =
  pname
    =.= mp
      [ 1
          <+ asKey (huddleRule @"reward_account" p)
          ==> huddleRule @"account_balance_interval" p
      ]

accountBalanceIntervalsRule ::
  forall era.
  ( HuddleRule "reward_account" era
  , HuddleRule "account_balance_interval" era
  ) =>
  Proxy "account_balance_intervals" ->
  Proxy era ->
  Rule
accountBalanceIntervalsRule = accountBalanceIntervals

startingAccountBalanceIntervalsRule ::
  forall era.
  ( HuddleRule "reward_account" era
  , HuddleRule "account_balance_interval" era
  ) =>
  Proxy "starting_account_balance_intervals" ->
  Proxy era ->
  Rule
startingAccountBalanceIntervalsRule = accountBalanceIntervals

accountBalanceIntervalRule ::
  forall era.
  HuddleRule "coin" era =>
  Proxy "account_balance_interval" ->
  Proxy era ->
  Rule
accountBalanceIntervalRule pname p =
  pname
    =.= sarr
      [ "inclusive_lower_bound" ==> huddleRule @"coin" p
      , "exclusive_upper_bound" ==> huddleRule @"coin" p
      ]
    / sarr
      [ "inclusive_lower_bound" ==> huddleRule @"coin" p
      , a VNil
      ]
    / sarr
      [ a VNil
      , "exclusive_upper_bound" ==> huddleRule @"coin" p
      ]
    / huddleRule @"coin" p

scriptRequireGuardGroup ::
  forall era.
  HuddleRule "credential" era => Proxy "script_require_guard" -> Proxy era -> GroupDef
scriptRequireGuardGroup pname p =
  comment
    [str| Dijkstra adds guard scripts for enhanced security.
        | A guard script requires a credential to authorize execution.
        |]
    $ pname =.~ grp [6, a (huddleRule @"credential" p)]

dijkstraNativeScriptRule ::
  forall era.
  ( HuddleGroup "script_pubkey" era
  , HuddleGroup "script_all" era
  , HuddleGroup "script_any" era
  , HuddleGroup "script_n_of_k" era
  , HuddleGroup "script_invalid_before" era
  , HuddleGroup "script_invalid_hereafter" era
  , HuddleGroup "script_require_guard" era
  ) =>
  Proxy "native_script" ->
  Proxy era ->
  Rule
dijkstraNativeScriptRule pname p =
  comment
    [str| Dijkstra native scripts extend Allegra's 6-variant format
        | with a 7th variant for guard scripts.
        |]
    $ pname
      =.= arr [a (huddleGroup @"script_pubkey" p)]
      / arr [a (huddleGroup @"script_all" p)]
      / arr [a (huddleGroup @"script_any" p)]
      / arr [a (huddleGroup @"script_n_of_k" p)]
      / arr [a (huddleGroup @"script_invalid_before" p)]
      / arr [a (huddleGroup @"script_invalid_hereafter" p)]
      / arr [a (huddleGroup @"script_require_guard" p)]

dijkstraScriptRule ::
  forall era.
  ( HuddleRule "native_script" era
  , HuddleRule "plutus_v1_script" era
  , HuddleRule "plutus_v2_script" era
  , HuddleRule "plutus_v3_script" era
  , HuddleRule "plutus_v4_script" era
  ) =>
  Proxy "script" ->
  Proxy era ->
  Rule
dijkstraScriptRule pname p =
  comment
    [str| Dijkstra supports five script types:
        |   0: Native scripts with guard support (7 variants)
        |   1: Plutus V1 scripts
        |   2: Plutus V2 scripts
        |   3: Plutus V3 scripts
        |   4: Plutus V4 scripts (NEW)
        |]
    $ pname
      =.= arr [0, a (huddleRule @"native_script" p)]
      / arr [1, a (huddleRule @"plutus_v1_script" p)]
      / arr [2, a (huddleRule @"plutus_v2_script" p)]
      / arr [3, a (huddleRule @"plutus_v3_script" p)]
      / arr [4, a (huddleRule @"plutus_v4_script" p)]

dijkstraRedeemerTagRule :: Proxy "redeemer_tag" -> Rule
dijkstraRedeemerTagRule pname =
  pname
    =.= (int 0 //- "spend")
    / (int 1 //- "mint")
    / (int 2 //- "cert")
    / (int 3 //- "reward")
    / (int 4 //- "voting")
    / (int 5 //- "proposing")
    / (int 6 //- "guarding")

auxiliaryDataMapRule ::
  forall era.
  ( HuddleRule "metadata" era
  , HuddleRule "native_script" era
  , HuddleRule "plutus_v1_script" era
  , HuddleRule "plutus_v2_script" era
  , HuddleRule "plutus_v3_script" era
  , HuddleRule "plutus_v4_script" era
  ) =>
  Proxy "auxiliary_data_map" ->
  Proxy era ->
  Rule
auxiliaryDataMapRule pname p =
  pname
    =.= tag
      259
      ( mp
          [ opt (idx 0 ==> huddleRule @"metadata" p)
          , opt (idx 1 ==> arr [0 <+ a (huddleRule @"native_script" p)])
          , opt (idx 2 ==> arr [0 <+ a (huddleRule @"plutus_v1_script" p)])
          , opt (idx 3 ==> arr [0 <+ a (huddleRule @"plutus_v2_script" p)])
          , opt (idx 4 ==> arr [0 <+ a (huddleRule @"plutus_v3_script" p)])
          , opt (idx 5 ==> arr [0 <+ a (huddleRule @"plutus_v4_script" p)])
          ]
      )

dijkstraValueRule ::
  forall era.
  ( HuddleRule "positive_coin" era
  , HuddleRule1 "multiasset" era
  ) =>
  Proxy "value" ->
  Proxy era ->
  Rule
dijkstraValueRule pname p =
  pname
    =.= huddleRule @"coin" p
    / sarr
      [ a $ huddleRule @"coin" p
      , a $ huddleRule1 @"multiasset" p (huddleRule @"positive_coin" p)
      ]

dijkstraMultiasset ::
  forall era a.
  (HuddleRule "policy_id" era, HuddleRule "asset_name" era, IsType0 a) =>
  Proxy "multiasset" ->
  Proxy era ->
  a ->
  GRuleCall
dijkstraMultiasset pname p =
  binding $ \x ->
    pname
      =.= mp
        [ 1
            <+ asKey (huddleRule @"policy_id" p)
            ==> mp [1 <+ asKey (huddleRule @"asset_name" p) ==> x]
        ]

dijkstraCertificateRule ::
  forall era.
  ( HuddleGroup "delegation_to_stake_pool_cert" era
  , HuddleGroup "pool_registration_cert" era
  , HuddleGroup "pool_retirement_cert" era
  , HuddleGroup "account_registration_deposit_cert" era
  , HuddleGroup "account_unregistration_deposit_cert" era
  , HuddleGroup "delegation_to_drep_cert" era
  , HuddleGroup "delegation_to_stake_pool_and_drep_cert" era
  , HuddleGroup "account_registration_delegation_to_stake_pool_cert" era
  , HuddleGroup "account_registration_delegation_to_drep_cert" era
  , HuddleGroup "account_registration_delegation_to_stake_pool_and_drep_cert" era
  , HuddleGroup "committee_authorization_cert" era
  , HuddleGroup "committee_resignation_cert" era
  , HuddleGroup "drep_registration_cert" era
  , HuddleGroup "drep_unregistration_cert" era
  , HuddleGroup "drep_update_cert" era
  ) =>
  Proxy "certificate" ->
  Proxy era ->
  Rule
dijkstraCertificateRule pname p =
  pname
    =.= arr [a $ huddleGroup @"delegation_to_stake_pool_cert" p]
    / arr [a $ huddleGroup @"pool_registration_cert" p]
    / arr [a $ huddleGroup @"pool_retirement_cert" p]
    / arr [a $ huddleGroup @"account_registration_deposit_cert" p]
    / arr [a $ huddleGroup @"account_unregistration_deposit_cert" p]
    / arr [a $ huddleGroup @"delegation_to_drep_cert" p]
    / arr [a $ huddleGroup @"delegation_to_stake_pool_and_drep_cert" p]
    / arr [a $ huddleGroup @"account_registration_delegation_to_stake_pool_cert" p]
    / arr [a $ huddleGroup @"account_registration_delegation_to_drep_cert" p]
    / arr [a $ huddleGroup @"account_registration_delegation_to_stake_pool_and_drep_cert" p]
    / arr [a $ huddleGroup @"committee_authorization_cert" p]
    / arr [a $ huddleGroup @"committee_resignation_cert" p]
    / arr [a $ huddleGroup @"drep_registration_cert" p]
    / arr [a $ huddleGroup @"drep_unregistration_cert" p]
    / arr [a $ huddleGroup @"drep_update_cert" p]

instance HuddleRule "bounded_bytes" DijkstraEra where
  huddleRuleNamed = boundedBytesRule

instance HuddleRule "big_uint" DijkstraEra where
  huddleRuleNamed = bigUintRule

instance HuddleRule "big_nint" DijkstraEra where
  huddleRuleNamed = bigNintRule

instance HuddleRule "big_int" DijkstraEra where
  huddleRuleNamed = bigIntRule

instance HuddleRule "network_id" DijkstraEra where
  huddleRuleNamed pname _ = networkIdRule pname

instance HuddleRule "dns_name" DijkstraEra where
  huddleRuleNamed = dnsNameRule

instance HuddleRule "url" DijkstraEra where
  huddleRuleNamed = urlRule

instance HuddleRule "genesis_hash" DijkstraEra where
  huddleRuleNamed = genesisHashRule

instance HuddleRule "genesis_delegate_hash" DijkstraEra where
  huddleRuleNamed = genesisDelegateHashRule

instance HuddleRule "transaction_id" DijkstraEra where
  huddleRuleNamed = transactionIdRule

instance HuddleRule "vkeywitness" DijkstraEra where
  huddleRuleNamed = vkeywitnessRule

dijkstraBootstrapWitnessRule :: Proxy "bootstrap_witness" -> Proxy DijkstraEra -> Rule
dijkstraBootstrapWitnessRule pname p =
  pname
    =.= arr
      [ "public_key" ==> huddleRule @"vkey" p
      , "signature" ==> huddleRule @"signature" p
      , "chain_code" ==> huddleRule @"definite_bytes" p `sized` (32 :: Word64)
      , "attributes" ==> huddleRule @"definite_bytes" p
      ]

instance HuddleRule "bootstrap_witness" DijkstraEra where
  huddleRuleNamed = dijkstraBootstrapWitnessRule

instance HuddleRule "ex_units" DijkstraEra where
  huddleRuleNamed pname era =
    pname
      =.= arr
        [ "mem" ==> (0 :: Integer) ... huddleRule @"max_int64" era
        , "steps" ==> (0 :: Integer) ... huddleRule @"max_int64" era
        ]

instance HuddleRule "positive_interval" DijkstraEra where
  huddleRuleNamed = positiveIntervalRule

instance HuddleRule "max_pledge_leverage" DijkstraEra where
  huddleRuleNamed pname p = pname =.= (huddleRule @"nonnegative_interval" p / VNil)

instance HuddleRule "vote" DijkstraEra where
  huddleRuleNamed pname _ = voteRule pname

instance HuddleRule "asset_name" DijkstraEra where
  huddleRuleNamed = assetNameRule

instance HuddleRule "drep_credential" DijkstraEra where
  huddleRuleNamed = drepCredentialRule

instance HuddleRule "committee_cold_credential" DijkstraEra where
  huddleRuleNamed = committeeColdCredentialRule

instance HuddleRule "committee_hot_credential" DijkstraEra where
  huddleRuleNamed = committeeHotCredentialRule

instance HuddleRule "anchor" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ "anchor_url" ==> huddleRule @"url" p
        , "anchor_data_hash" ==> huddleRule @"hash32" p
        ]

instance HuddleRule "drep" DijkstraEra where
  huddleRuleNamed = drepRule

instance HuddleRule "voter" DijkstraEra where
  huddleRuleNamed = voterRule

instance HuddleRule "operational_cert" DijkstraEra where
  huddleRuleNamed = babbageOperationalCertRule

instance HuddleRule "policy_id" DijkstraEra where
  huddleRuleNamed pname p = pname =.= huddleRule @"script_hash" p

instance HuddleRule "guardrails_script_hash" DijkstraEra where
  huddleRuleNamed = guardrailsScriptHashRule

instance HuddleGroup "script_pubkey" DijkstraEra where
  huddleGroupNamed = scriptPubkeyGroup

instance HuddleGroup "script_all" DijkstraEra where
  huddleGroupNamed = scriptAllGroup

instance HuddleGroup "script_any" DijkstraEra where
  huddleGroupNamed = scriptAnyGroup

instance HuddleGroup "script_n_of_k" DijkstraEra where
  huddleGroupNamed = scriptNOfKGroup

instance HuddleGroup "script_invalid_before" DijkstraEra where
  huddleGroupNamed = scriptInvalidBeforeGroup

instance HuddleGroup "script_invalid_hereafter" DijkstraEra where
  huddleGroupNamed = scriptInvalidHereafterGroup

instance HuddleGroup "script_require_guard" DijkstraEra where
  huddleGroupNamed = scriptRequireGuardGroup

instance HuddleGroup "single_host_addr" DijkstraEra where
  huddleGroupNamed = singleHostAddrGroup

instance HuddleGroup "single_host_name" DijkstraEra where
  huddleGroupNamed = singleHostNameGroup

instance HuddleGroup "multi_host_name" DijkstraEra where
  huddleGroupNamed = multiHostNameGroup

instance HuddleRule "relay" DijkstraEra where
  huddleRuleNamed = relayRule

instance HuddleRule "pool_metadata" DijkstraEra where
  huddleRuleNamed = poolMetadataRule

instance HuddleRule "bls_key" DijkstraEra where
  huddleRuleNamed pname era =
    withCBORGen blsKeyGen
      . withOverrideValidator blsKeyValidator
      $ ( pname
            =.= arr
              [ "bls_pubkey" ==> huddleRule @"definite_bytes" era `sized` (192 :: Word64)
              , "bls_possession_proof" ==> huddleRule @"definite_bytes" era `sized` (96 :: Word64)
              ]
        )
        //- "BLS key"
    where
      blsKeyGen = do
        lk <- Gen.arbitrary
        pk <- pure (rawEncodeFixedSized $ blsPubKey lk) ||! genInvalidPoint 192
        pop <- pure (rawEncodeFixedSized $ blsPossessionProof lk) ||! genInvalidPoint 96
        pure . SingleTerm $ TList [TBytes pk, TBytes pop]
      -- Random bytes are off the curve with overwhelming probability. 0x40 followed
      -- by zeros is the uncompressed encoding of the point at infinity, which
      -- decoding rejects explicitly.
      genInvalidPoint n = oneof [genNBytes n, pure . BS.cons 0x40 $ BS.replicate (n - 1) 0]
      -- CDDL can only check the sizes, so additionally require that both byte
      -- strings decode as curve points, just like the 'BlsKey' decoder does.
      blsKeyValidator :: TermValidator -> TermValidator
      blsKeyValidator structural term = do
        structural term
        [pk, pop] <- traverse validateBytesTerm =<< validateArrayTerm term
        void $ BlsKey <$> rawDecodeFixedSized pk <*> rawDecodeFixedSized pop

instance HuddleGroup "pool_params" DijkstraEra where
  huddleGroupNamed pname p =
    ( pname
        =.~ grp
          [ "operator" ==> huddleRule @"pool_keyhash" p
          , "vrf_keyhash" ==> huddleRule @"vrf_keyhash" p
          , opt ("bls_key" ==> huddleRule @"bls_key" p / VNil)
          , "pledge" ==> huddleRule @"coin" p
          , "cost" ==> huddleRule @"coin" p
          , "margin" ==> huddleRule @"unit_interval" p
          , "reward_account" ==> huddleRule @"reward_account" p
          , "pool_owners" ==> huddleRule1 @"set" p (huddleRule @"addr_keyhash" p)
          , "relays" ==> arr [0 <+ a (huddleRule @"relay" p)]
          , "pool_metadata" ==> huddleRule @"pool_metadata" p / VNil
          ]
    )
      //- "Pool parameters for stake pool registration"

instance HuddleGroup "account_registration_cert" DijkstraEra where
  huddleGroupNamed = accountRegistrationCertGroup

instance HuddleGroup "account_unregistration_cert" DijkstraEra where
  huddleGroupNamed = accountUnregistrationCertGroup

instance HuddleGroup "delegation_to_stake_pool_cert" DijkstraEra where
  huddleGroupNamed = delegationToStakePoolCertGroup

instance HuddleGroup "pool_registration_cert" DijkstraEra where
  huddleGroupNamed = poolRegistrationCertGroup

instance HuddleGroup "pool_retirement_cert" DijkstraEra where
  huddleGroupNamed = poolRetirementCertGroup

instance HuddleGroup "account_registration_deposit_cert" DijkstraEra where
  huddleGroupNamed = accountRegistrationDepositCertGroup

instance HuddleGroup "account_unregistration_deposit_cert" DijkstraEra where
  huddleGroupNamed = accountUnregistrationDepositCertGroup

instance HuddleGroup "delegation_to_drep_cert" DijkstraEra where
  huddleGroupNamed = delegationToDrepCertGroup

instance HuddleGroup "delegation_to_stake_pool_and_drep_cert" DijkstraEra where
  huddleGroupNamed = delegationToStakePoolAndDrepCertGroup

instance HuddleGroup "account_registration_delegation_to_stake_pool_cert" DijkstraEra where
  huddleGroupNamed = accountRegistrationDelegationToStakePoolCertGroup

instance HuddleGroup "account_registration_delegation_to_drep_cert" DijkstraEra where
  huddleGroupNamed = accountRegistrationDelegationToDrepCertGroup

instance HuddleGroup "account_registration_delegation_to_stake_pool_and_drep_cert" DijkstraEra where
  huddleGroupNamed = accountRegistrationDelegationToStakePoolAndDrepCertGroup

instance HuddleGroup "committee_authorization_cert" DijkstraEra where
  huddleGroupNamed = committeeAuthorizationCertGroup

instance HuddleGroup "committee_resignation_cert" DijkstraEra where
  huddleGroupNamed = committeeResignationCertGroup

instance HuddleGroup "drep_registration_cert" DijkstraEra where
  huddleGroupNamed = drepRegistrationCertGroup

instance HuddleGroup "drep_unregistration_cert" DijkstraEra where
  huddleGroupNamed = drepUnregistrationCertGroup

instance HuddleGroup "drep_update_cert" DijkstraEra where
  huddleGroupNamed = drepUpdateCertGroup

instance HuddleRule "certificate" DijkstraEra where
  huddleRuleNamed = dijkstraCertificateRule

instance HuddleRule "certificates" DijkstraEra where
  huddleRuleNamed = certificatesRule

instance HuddleRule "voting_procedure" DijkstraEra where
  huddleRuleNamed pname p =
    pname =.= arr [a (huddleRule @"vote" p), a (huddleRule @"anchor" p / VNil)]

instance HuddleRule "gov_action_id" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ "transaction_id" ==> huddleRule @"transaction_id" p
        , "gov_action_index" ==> VUInt `sized` (2 :: Word64)
        ]

instance HuddleRule "voting_procedures" DijkstraEra where
  huddleRuleNamed = votingProceduresRule

instance HuddleRule "constitution" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ a (huddleRule @"anchor" p)
        , a (huddleRule1 @"nullable" p (huddleRule @"guardrails_script_hash" p))
        ]

instance HuddleGroup "parameter_change_action" DijkstraEra where
  huddleGroupNamed = parameterChangeActionGroup

instance HuddleGroup "hard_fork_initiation_action" DijkstraEra where
  huddleGroupNamed = hardForkInitiationActionGroup

instance HuddleGroup "treasury_withdrawals_action" DijkstraEra where
  huddleGroupNamed = treasuryWithdrawalsActionGroup

instance HuddleGroup "no_confidence" DijkstraEra where
  huddleGroupNamed = noConfidenceGroup

instance HuddleGroup "update_committee" DijkstraEra where
  huddleGroupNamed = updateCommitteeGroup

instance HuddleGroup "new_constitution" DijkstraEra where
  huddleGroupNamed = newConstitutionGroup

instance HuddleRule "info_action" DijkstraEra where
  huddleRuleNamed pname _ = infoActionRule pname

instance HuddleRule "gov_action" DijkstraEra where
  huddleRuleNamed = govActionRule

instance HuddleRule "proposal_procedure" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ "deposit" ==> huddleRule @"coin" p
        , a (huddleRule @"reward_account" p)
        , a (huddleRule @"gov_action" p)
        , a (huddleRule @"anchor" p)
        ]

instance HuddleRule "proposal_procedures" DijkstraEra where
  huddleRuleNamed = proposalProceduresRule

instance HuddleRule "transaction_input" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ "transaction_id" ==> huddleRule @"transaction_id" p
        , "index" ==> VUInt `sized` (2 :: Word64)
        ]

instance HuddleRule "required_signers" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= huddleRule1 @"nonempty_set" p (huddleRule @"addr_keyhash" p)

instance HuddleRule "value" DijkstraEra where
  huddleRuleNamed = dijkstraValueRule

instance HuddleRule "mint" DijkstraEra where
  huddleRuleNamed = conwayMintRule

instance HuddleRule "withdrawals" DijkstraEra where
  huddleRuleNamed = conwayWithdrawalsRule

instance HuddleRule "direct_deposits" DijkstraEra where
  huddleRuleNamed = directDepositsRule

instance HuddleRule "account_balance_intervals" DijkstraEra where
  huddleRuleNamed = accountBalanceIntervalsRule

instance HuddleRule "account_balance_interval" DijkstraEra where
  huddleRuleNamed = accountBalanceIntervalRule

instance HuddleRule "starting_account_balance_intervals" DijkstraEra where
  huddleRuleNamed = startingAccountBalanceIntervalsRule

instance HuddleRule "data" DijkstraEra where
  huddleRuleNamed = dataRule

instance HuddleRule "datum_option" DijkstraEra where
  huddleRuleNamed = datumOptionRule

instance HuddleRule "script_ref" DijkstraEra where
  huddleRuleNamed = scriptRefRule

instance HuddleRule "alonzo_transaction_output" DijkstraEra where
  huddleRuleNamed = alonzoTransactionOutputRule

instance HuddleRule "babbage_transaction_output" DijkstraEra where
  huddleRuleNamed = babbageTransactionOutput

instance HuddleRule "transaction_output" DijkstraEra where
  huddleRuleNamed pname p =
    comment
      [str| Both of the Alonzo and Babbage style TxOut formats are equally valid
          | and can be used interchangeably
          |]
      $ pname
        =.= huddleRule @"alonzo_transaction_output" p
        / huddleRule @"babbage_transaction_output" p

instance HuddleRule "sub_transaction_body" DijkstraEra where
  huddleRuleNamed = subTransactionBodyRule

instance HuddleRule "sub_transaction" DijkstraEra where
  huddleRuleNamed = subTransactionRule

instance HuddleRule "sub_transactions" DijkstraEra where
  huddleRuleNamed = subTransactionsRule

instance HuddleRule "guards" DijkstraEra where
  huddleRuleNamed = guardsRule

instance HuddleRule "required_top_level_guards" DijkstraEra where
  huddleRuleNamed = requiredTopLevelGuardsRule

instance HuddleRule "potential_languages" DijkstraEra where
  huddleRuleNamed pname _ = potentialLanguagesRule pname

instance HuddleRule "redeemer_value" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ "data" ==> huddleRule @"plutus_data" p
        , "ex_units" ==> huddleRule @"ex_units" p
        ]

instance HuddleRule "redeemers" DijkstraEra where
  huddleRuleNamed pname p =
    comment
      [str| Dijkstra uses map format only for redeemers.
          | The flat array format has been removed.
          |]
      $ pname
        =.= mp
          [ 1
              <+ asKey (huddleRule @"redeemer_key" p)
              ==> huddleRule @"redeemer_value" p
          ]

instance HuddleRule "script_data_hash" DijkstraEra where
  huddleRuleNamed pname p =
    comment
      [str| This is a hash of data which may affect evaluation of a script.
          | This data consists of:
          |   - The redeemers from the transaction_witness_set (the value of field 5).
          |   - The datums from the transaction_witness_set (the value of field 4).
          |   - The value in the cost_models map corresponding to the script's language
          |     (in field 18 of protocol_param_update.)
          | (In the future it may contain additional protocol parameters.)
          |
          | Since this data does not exist in contiguous form inside a transaction, it needs
          | to be independently constructed by each recipient.
          |
          | The bytestring which is hashed is the concatenation of three things:
          |   redeemers || datums || language views
          | The redeemers are exactly the data present in the transaction witness set.
          | Similarly for the datums, if present. If no datums are provided, the middle
          | field is omitted (i.e. it is the empty/null bytestring).
          |
          | language views CDDL:
          | { * language => script_integrity_data }
          |
          | This must be encoded canonically, using the same scheme as in
          | RFC7049 section 3.9:
          |  - Maps, strings, and bytestrings must use a definite-length encoding
          |  - Integers must be as small as possible.
          |  - The expressions for map length, string length, and bytestring length
          |    must be as short as possible.
          |  - The keys in the map must be sorted as follows:
          |     -  If two keys have different lengths, the shorter one sorts earlier.
          |     -  If two keys have the same length, the one with the lower value
          |        in (byte-wise) lexical order sorts earlier.
          |
          | For PlutusV1 (language id 0), the language view is the following:
          |   - the value of cost_models map at key 0 (in other words, the script_integrity_data)
          |     is encoded as an indefinite length list and the result is encoded as a bytestring.
          |     (our apologies)
          |     For example, the script_integrity_data corresponding to the all zero costmodel for V1
          |     would be encoded as (in hex):
          |     58a89f00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000ff
          |   - the language ID tag is also encoded twice. first as a uint then as
          |     a bytestring. (our apologies)
          |     Concretely, this means that the language version for V1 is encoded as
          |     4100 in hex.
          | For PlutusV2 (language id 1), the language view is the following:
          |   - the value of cost_models map at key 1 is encoded as an definite length list.
          |     For example, the script_integrity_data corresponding to the all zero costmodel for V2
          |     would be encoded as (in hex):
          |     98af0000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
          |   - the language ID tag is encoded as expected.
          |     Concretely, this means that the language version for V2 is encoded as
          |     01 in hex.
          | For PlutusV3 (language id 2), the language view is the following:
          |   - the value of cost_models map at key 2 is encoded as a definite length list.
          |
          | Note that each Plutus language represented inside a transaction must have
          | a cost model in the cost_models protocol parameter in order to execute,
          | regardless of what the script integrity data is.
          |
          | Finally, note that in the case that a transaction includes datums but does not
          | include the redeemers field, the script data format becomes (in hex):
          | [ A0 | datums | A0 ]
          | corresponding to a CBOR empty map and an empty map for language view.
          | This empty redeeemer case has changed from the previous eras, since default
          | representation for redeemers has been changed to a map. Also whenever redeemers are
          | supplied either as a map or as an array they must contain at least one element,
          | therefore there is no way to override this behavior by providing a custom
          | representation for empty redeemers.
          |]
      $ scriptDataHashRule pname p

instance HuddleRule "mempool_transaction" DijkstraEra where
  huddleRuleNamed pname p =
    comment
      [str| In Dijkstra we're deprecating the `is_valid` flag in submitted
          | transactions, since it is set by the block producer rather than the
          | transaction author. For backwards compatibility we still allow this
          | flag to be present in incoming transactions, but only with its value
          | set to `true`. Once the transaction is added to a block, the flag is
          | moved to the end of the transaction (see the `block_transaction` rule).
          |
          | In the next era the `is_valid` flag will not be allowed in mempool
          | transactions at all, so it's strongly recommended to encode
          | transactions without the flag.
          |]
      $ pname
        =.= sarr
          [ a $ huddleRule @"transaction_body" p
          , a $ huddleRule @"transaction_witness_set" p
          , a (huddleRule @"auxiliary_data" p / VNil)
          ]
        / sarr
          [ a $ huddleRule @"transaction_body" p
          , a $ huddleRule @"transaction_witness_set" p
          , a $ bool True
          , a (huddleRule @"auxiliary_data" p / VNil)
          ]

instance HuddleRule "block_transaction" DijkstraEra where
  huddleRuleNamed pname p =
    comment
      [str| Transactions in a block carry a trailing `is_valid` flag, which is
          | set by the block producer. It is placed after all the fields that are
          | supplied by the transaction author.
          |]
      $ pname
        =.= arr
          [ a $ huddleRule @"transaction_body" p
          , a $ huddleRule @"transaction_witness_set" p
          , a (huddleRule @"auxiliary_data" p / VNil)
          , a VBool
          ]

instance HuddleRule "ex_unit_prices" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ "mem_price" ==> huddleRule @"nonnegative_interval" p
        , "step_price" ==> huddleRule @"nonnegative_interval" p
        ]

instance HuddleRule "pool_voting_thresholds" DijkstraEra where
  huddleRuleNamed = poolVotingThresholdsRule

instance HuddleRule "drep_voting_thresholds" DijkstraEra where
  huddleRuleNamed = drepVotingThresholdsRule

instance HuddleRule "protocol_param_update" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= mp
        [ opt (idx 0 ==> huddleRule @"coin" p) //- "minfeeA"
        , opt (idx 1 ==> huddleRule @"coin" p) //- "minfeeB"
        , opt (idx 2 ==> VUInt `sized` (4 :: Word64)) //- "max block body size"
        , opt (idx 3 ==> VUInt `sized` (4 :: Word64)) //- "max transaction size"
        , opt (idx 4 ==> VUInt `sized` (2 :: Word64)) //- "max block header size"
        , opt (idx 5 ==> huddleRule @"coin" p) //- "key deposit"
        , opt (idx 6 ==> huddleRule @"coin" p) //- "pool deposit"
        , opt (idx 7 ==> huddleRule @"epoch_interval" p) //- "maximum epoch"
        , opt (idx 8 ==> VUInt `sized` (2 :: Word64)) //- "n_opt: desired number of stake pools"
        , opt (idx 9 ==> huddleRule @"nonnegative_interval" p) //- "pool pledge influence"
        , opt (idx 10 ==> huddleRule @"unit_interval" p) //- "expansion rate"
        , opt (idx 11 ==> huddleRule @"unit_interval" p) //- "treasury growth rate"
        , opt (idx 16 ==> huddleRule @"coin" p) //- "min pool cost"
        , opt (idx 17 ==> huddleRule @"coin" p) //- "ada per utxo byte"
        , opt (idx 18 ==> huddleRule @"cost_models" p) //- "cost models for script languages"
        , opt (idx 19 ==> huddleRule @"ex_unit_prices" p) //- "execution costs"
        , opt (idx 20 ==> huddleRule @"ex_units" p) //- "max tx ex units"
        , opt (idx 21 ==> huddleRule @"ex_units" p) //- "max block ex units"
        , opt (idx 22 ==> VUInt `sized` (4 :: Word64)) //- "max value size"
        , opt (idx 23 ==> VUInt `sized` (2 :: Word64)) //- "collateral percentage"
        , opt (idx 24 ==> VUInt `sized` (2 :: Word64)) //- "max collateral inputs"
        , opt (idx 25 ==> huddleRule @"pool_voting_thresholds" p) //- "pool voting thresholds"
        , opt (idx 26 ==> huddleRule @"drep_voting_thresholds" p) //- "drep voting thresholds"
        , opt (idx 27 ==> VUInt `sized` (2 :: Word64)) //- "min committee size"
        , opt (idx 28 ==> huddleRule @"epoch_interval" p) //- "committee term limit"
        , opt (idx 29 ==> huddleRule @"epoch_interval" p) //- "goveranance action validity period"
        , opt (idx 30 ==> huddleRule @"coin" p) //- "governance action deposit"
        , opt (idx 31 ==> huddleRule @"coin" p) //- "drep deposit"
        , opt (idx 32 ==> huddleRule @"epoch_interval" p) //- "drep inactivity period"
        , opt (idx 33 ==> huddleRule @"nonnegative_interval" p) //- "minfee refScript coins per byte"
        , opt (idx 34 ==> VUInt `sized` (4 :: Word64)) //- "max refScript size per block"
        , opt (idx 35 ==> VUInt `sized` (4 :: Word64)) //- "max refScript size per tx"
        , opt (idx 36 ==> huddleRule @"positive_word32" p) //- "refScript cost stride"
        , opt (idx 37 ==> huddleRule @"positive_interval" p) //- "refScript cost multiplier"
        , opt (idx 38 ==> huddleRule @"max_pledge_leverage" p) //- "max pledge leverage"
        , opt (idx 39 ==> huddleRule @"unit_interval" p) //- "min pool margin"
        , opt (idx 40 ==> VUInt `sized` (4 :: Word64)) //- "leios announcement period length in ms"
        , opt (idx 41 ==> VUInt `sized` (4 :: Word64)) //- "leios vote period length in ms"
        , opt (idx 42 ==> VUInt `sized` (4 :: Word64)) //- "leios diffusion period length in ms"
        , opt (idx 43 ==> VUInt `sized` leiosCommitteeSizeBytes) //- "leios committee size"
        , opt (idx 44 ==> huddleRule @"unit_interval" p) //- "leios quorum stake threshold"
        , opt (idx 45 ==> VUInt `sized` (4 :: Word64)) //- "max endorser block references size"
        , opt (idx 46 ==> VUInt `sized` (4 :: Word64)) //- "max endorser block txs size"
        , opt (idx 47 ==> huddleRule @"ex_units" p) //- "max endorser block ex units"
        , opt (idx 48 ==> VUInt `sized` (4 :: Word64)) //- "max ref script size per endorser block"
        , opt (idx 49 ==> huddleRule @"slot_interval" p) //- "peras minimum candidate block age in slots"
        , opt (idx 50 ==> huddleRule @"positive_interval" p) //- "peras healing factor"
        , opt (idx 51 ==> VUInt `sized` (2 :: Word64)) //- "peras certificate boost"
        , opt (idx 52 ==> VUInt `sized` (2 :: Word64)) //- "peras target committee size"
        , opt (idx 53 ==> huddleRule1 @"nullable" p (VUInt `sized` (4 :: Word64))) //- "peras bootstrap round"
        , opt (idx 54 ==> huddleRule @"unit_interval" p) //- "peras quorum threshold safety margin"
        , opt (idx 55 ==> huddleRule @"coin" p) //- "minfee per multi-asset byte overhead in reference inputs"
        , opt (idx 56 ==> huddleRule @"coin" p) //- "minfee per datum byte in reference inputs"
        ]
    where
      -- The maximum addressable 'LeiosSeatId' in bytes.
      leiosCommitteeSizeBytes =
        fromIntegral @Int @Word64 $
          -- TODO: add FiniteBits and/or Bounded to LeiosSeatId
          finiteBitSize (maxBound :: Word16) `div` 8

instance HuddleRule "proposed_protocol_parameter_updates" DijkstraEra where
  huddleRuleNamed = proposedProtocolParameterUpdatesRule

instance HuddleRule "update" DijkstraEra where
  huddleRuleNamed = updateRule

leiosHeaderBodyRule ::
  forall era.
  ( HuddleRule "vrf_cert" era
  , HuddleRule "operational_cert" era
  , HuddleRule "header_version_info" era
  , HuddleRule "eb_references_announcement" era
  ) =>
  Proxy "header_body" ->
  Proxy era ->
  Rule
leiosHeaderBodyRule pname p =
  pname
    =.= arr
      [ "block_number" ==> huddleRule @"block_number" p
      , "slot" ==> huddleRule @"slot" p
      , "prev_hash" ==> (huddleRule @"hash32" p / VNil)
      , "issuer_vkey" ==> huddleRule @"vkey" p
      , "vrf_vkey" ==> huddleRule @"vrf_vkey" p
      , "vrf_result" ==> huddleRule @"vrf_cert" p
      , "block_body_size" ==> VUInt `sized` (4 :: Word64)
      , "block_body_hash" ==> huddleRule @"hash32" p //- "merkle triple root"
      , a $ huddleRule @"operational_cert" p
      , a $ huddleRule @"header_version_info" p
      , "block_body_contains_leios_cert" ==> VBool
      , "eb_references_announcement" ==> (huddleRule @"eb_references_announcement" p / VNil)
      ]

instance HuddleRule "vrf_cert" DijkstraEra where
  huddleRuleNamed pname era =
    pname
      =.= arr
        [ a (huddleRule @"definite_bytes" era `sized` (64 :: Word64))
        , a (huddleRule @"definite_bytes" era `sized` (80 :: Word64))
        ]

instance HuddleRule "header_body" DijkstraEra where
  huddleRuleNamed = leiosHeaderBodyRule

instance HuddleRule "header_version_info" DijkstraEra where
  huddleRuleNamed pname _ =
    pname
      =.= arr
        [ "highest_supported_major_version" ==> VUInt `sized` (4 :: Word64)
        , "self_reported_software_tag" ==> VUInt `sized` (4 :: Word64)
        ]

instance HuddleRule "header" DijkstraEra where
  huddleRuleNamed = dijkstraHeaderRule

instance HuddleRule "eb_references_announcement" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ "eb_hash" ==> huddleRule @"hash32" p
        , "eb_size" ==> VUInt `sized` (4 :: Word64) //- "size of the EB references"
        ]

instance HuddleRule "block" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ a $ huddleRule @"header" p
        , a $ huddleRule @"block_body" p
        ]

instance HuddleRule "peras_certificate" DijkstraEra where
  huddleRuleNamed pname era = pname =.= huddleRule @"definite_bytes" era

instance HuddleRule "leios_certificate" DijkstraEra where
  huddleRuleNamed pname era =
    pname
      =.= arr
        [ "signers" ==> huddleRule @"definite_bytes" era `sized` (0 :: Word64, maxBytes)
            & comment (fromString $ "bitfield with up to " <> show (maxBytes * 8) <> " entries")
        , "signature" ==> huddleRule @"leios_signature" era
        ]
    where
      maxBytes = fromIntegral @Int @Word64 maxLeiosCertSignersBytes

instance HuddleRule "leios_signature" DijkstraEra where
  huddleRuleNamed pname era =
    withCBORGen leiosSignatureGen
      . withOverrideValidator leiosSignatureValidator
      $ pname =.= huddleRule @"definite_bytes" era `sized` leiosSignatureSize
    where
      isInvalidSignature bytes = isNothing $ rawDecodeFixedSized @LeiosSignature bytes
      leiosSignatureGen = do
        sig <- liftGen genLeiosSignature
        -- Unlike uncompressed points, random compressed encodings decode as a
        -- point on the curve about a tenth of the time, so those are filtered
        -- out. The point at infinity is not an option here: unlike keys and
        -- proofs of possession, signature decoding accepts it.
        bytes <-
          pure (leiosSignatureToBytes sig)
            ||! ( genNBytes (fromIntegral @Word @Int leiosSignatureSize)
                    `commitSuchThat` isInvalidSignature
                )
        pure . SingleTerm $ TBytes bytes
      -- CDDL can only check the size, so additionally require that the bytes
      -- decode as a curve point, just like the signature decoder does.
      leiosSignatureValidator :: TermValidator -> TermValidator
      leiosSignatureValidator structural term = do
        structural term
        void . rawDecodeFixedSized @LeiosSignature =<< validateBytesTerm term

instance HuddleRule "block_body" DijkstraEra where
  huddleRuleNamed pname era =
    withCBORGen blockBodyGen $
      pname
        =.= arr
          [ "transactions" ==> arr [0 <+ a (huddleRule @"block_transaction" era) +> fromIntegral maxTxsPerBlock]
          , "leios_certificate" ==> huddleRule1 @"nullable" era (huddleRule @"leios_certificate" era)
          , "peras_certificate" ==> huddleRule1 @"nullable" era (huddleRule @"peras_certificate" era)
          ]

blockBodyGen :: CBORGen RuleTerm
blockBodyGen = do
  numTxs <- liftGen . Gen.sized $ \s -> choose (0 :: Int, s `div` 15)
  txs <-
    mapM
      ( \i ->
          annotate (T.pack $ show i) . scale (`div` max 1 numTxs) $
            generateFromName "block_transaction"
      )
      [0 .. numTxs - 1]
  txsTerm <- annotate "transactions" $ twiddleArray txs
  -- NOTE: This would not be a valid block because txs are not allowed when a
  -- leios cert is also included
  leiosCertTerm <- generateFromName "leios_certificate"
  perasCertTerm <- generateFromName "peras_certificate"
  SingleTerm <$> twiddleArray [txsTerm, leiosCertTerm, perasCertTerm]

instance HuddleRule "auxiliary_scripts" DijkstraEra where
  huddleRuleNamed = auxiliaryScriptsRule

instance HuddleRule "auxiliary_data_array" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ "transaction_metadata" ==> huddleRule @"metadata" p
        , "auxiliary_scripts" ==> huddleRule @"auxiliary_scripts" p
        ]

instance HuddleRule "transaction_body" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= mp
        [ idx 0 ==> huddleRule1 @"set" p (huddleRule @"transaction_input" p)
        , idx 1 ==> arr [0 <+ a (huddleRule @"transaction_output" p)]
        , idx 2 ==> huddleRule @"coin" p //- "fee"
        , opt (idx 3 ==> huddleRule @"slot" p) //- "time to live"
        , opt (idx 4 ==> huddleRule @"certificates" p)
        , opt (idx 5 ==> huddleRule @"withdrawals" p)
        , opt (idx 7 ==> huddleRule @"auxiliary_data_hash" p)
        , opt (idx 8 ==> huddleRule @"slot" p) //- "validity interval start"
        , opt (idx 9 ==> huddleRule @"mint" p)
        , opt (idx 11 ==> huddleRule @"script_data_hash" p)
        , opt (idx 13 ==> huddleRule1 @"nonempty_set" p (huddleRule @"transaction_input" p)) //- "collateral"
        , opt (idx 14 ==> huddleRule @"guards" p) //- "guards (replaces required_signers)"
        , opt (idx 15 ==> huddleRule @"network_id" p)
        , opt (idx 16 ==> huddleRule @"transaction_output" p) //- "collateral return"
        , opt (idx 17 ==> huddleRule @"coin" p) //- "total collateral"
        , opt (idx 18 ==> huddleRule1 @"nonempty_set" p (huddleRule @"transaction_input" p))
            //- "reference inputs"
        , opt (idx 19 ==> huddleRule @"voting_procedures" p)
        , opt (idx 20 ==> huddleRule @"proposal_procedures" p)
        , opt (idx 21 ==> huddleRule @"coin" p) //- "current treasury value"
        , opt (idx 22 ==> huddleRule @"positive_coin" p) //- "donation"
        , opt (idx 23 ==> huddleRule @"sub_transactions" p) //- "sub-transactions (NEW)"
        , opt (idx 24 ==> huddleRule @"required_top_level_guards" p) //- "required top-level guards"
        , opt (idx 25 ==> huddleRule @"direct_deposits" p) //- "direct deposits"
        , opt (idx 26 ==> huddleRule @"account_balance_intervals" p) //- "account balance intervals"
        , opt (idx 27 ==> huddleRule @"starting_account_balance_intervals" p)
            //- "starting account balance intervals"
        ]

instance HuddleRule "transaction_witness_set" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= mp
        [ opt $ idx 0 ==> huddleRule1 @"nonempty_set" p (huddleRule @"vkeywitness" p)
        , opt $ idx 1 ==> huddleRule1 @"nonempty_set" p (huddleRule @"native_script" p)
        , opt $ idx 2 ==> huddleRule1 @"nonempty_set" p (huddleRule @"bootstrap_witness" p)
        , opt $ idx 3 ==> huddleRule1 @"nonempty_set" p (huddleRule @"plutus_v1_script" p)
        , opt $ idx 4 ==> huddleRule1 @"nonempty_set" p (huddleRule @"plutus_data" p)
        , opt $ idx 5 ==> huddleRule @"redeemers" p
        , opt $ idx 6 ==> huddleRule1 @"nonempty_set" p (huddleRule @"plutus_v2_script" p)
        , opt $ idx 7 ==> huddleRule1 @"nonempty_set" p (huddleRule @"plutus_v3_script" p)
        , opt $ idx 8 ==> huddleRule1 @"nonempty_set" p (huddleRule @"plutus_v4_script" p)
        ]

instance HuddleRule "native_script" DijkstraEra where
  huddleRuleNamed = dijkstraNativeScriptRule

instance HuddleRule "script" DijkstraEra where
  huddleRuleNamed = dijkstraScriptRule

instance HuddleRule "redeemer_tag" DijkstraEra where
  huddleRuleNamed pname _ = dijkstraRedeemerTagRule pname

instance Era era => HuddleRule "plutus_v4_script" era where
  huddleRuleNamed pname era =
    comment
      [str| Dijkstra introduces Plutus V4.
          |]
      . withCBORGen plutusScriptGen
      $ pname =.= huddleRule @"definite_bytes" era

instance HuddleRule "auxiliary_data" DijkstraEra where
  huddleRuleNamed pname p =
    comment
      [str| auxiliary_data supports three serialization formats:
          |   1. metadata (raw) - Supported since Shelley
          |   2. auxiliary_data_array - Array format, introduced in Allegra
          |   3. auxiliary_data_map - Tagged map format, introduced in Alonzo
          |      Dijkstra adds plutus_v4_script support at index 5
          |]
      $ conwayAuxiliaryDataRule pname p

instance HuddleRule "auxiliary_data_map" DijkstraEra where
  huddleRuleNamed pname p =
    pname
      =.= tag
        259
        ( mp
            [ opt (idx 0 ==> huddleRule @"metadata" p)
            , opt (idx 1 ==> arr [0 <+ a (huddleRule @"native_script" p)])
            , opt (idx 2 ==> arr [0 <+ a (huddleRule @"plutus_v1_script" p)])
            , opt (idx 3 ==> arr [0 <+ a (huddleRule @"plutus_v2_script" p)])
            , opt (idx 4 ==> arr [0 <+ a (huddleRule @"plutus_v3_script" p)])
            , opt (idx 5 ==> arr [0 <+ a (huddleRule @"plutus_v4_script" p)])
            ]
        )

instance HuddleRule "language" DijkstraEra where
  huddleRuleNamed pname _ =
    comment
      [str| 0: Plutus v1
          | 1: Plutus v2
          | 2: Plutus v3
          | 3: Plutus v4 (NEW)
          |]
      $ pname =.= (0 :: Integer) ... (3 :: Integer)

instance HuddleRule "cost_models" DijkstraEra where
  huddleRuleNamed pname p =
    comment
      [str| The format for cost_models is flexible enough to allow adding
          | Plutus built-ins and language versions in the future.
          |
          | Plutus v1: only 166 integers are used, but more are accepted (and ignored)
          | Plutus v2: only 175 integers are used, but more are accepted (and ignored)
          | Plutus v3: only 223 integers are used, but more are accepted (and ignored)
          | Plutus v4: TBD integers are used (NEW)
          |
          | Any 8-bit unsigned number can be used as a key.
          |]
      $ withCBORGen (conwayCostModelsGenerator @DijkstraEra)
      $ pname
        =.= mp
          [ opt $ idx 0 ==> arr [0 <+ a (huddleRule @"int64" p)]
          , opt $ idx 1 ==> arr [0 <+ a (huddleRule @"int64" p)]
          , opt $ idx 2 ==> arr [0 <+ a (huddleRule @"int64" p)]
          , opt $ idx 3 ==> arr [0 <+ a (huddleRule @"int64" p)]
          , 0 <+ asKey ((4 :: Integer) ... (255 :: Integer)) ==> arr [0 <+ a (huddleRule @"int64" p)]
          ]

instance HuddleRule1 "set" DijkstraEra where
  huddleRule1Named pname _ = maybeTaggedSet pname

instance HuddleRule1 "nonempty_set" DijkstraEra where
  huddleRule1Named pname _ = maybeTaggedNonemptySet pname

instance HuddleRule1 "nonempty_oset" DijkstraEra where
  huddleRule1Named pname _ = maybeTaggedNonemptyOset pname

instance HuddleRule2 "nonempty_omap_sized16" DijkstraEra where
  huddleRule2Named pname _ = nonemptySizedOMap (fromIntegral maxTxsPerBlock) pname

instance HuddleRule1 "multiasset" DijkstraEra where
  huddleRule1Named = dijkstraMultiasset

instance HuddleRule "metadatum" DijkstraEra where
  huddleRuleNamed = allegraMetadatumRule

dijkstraHeaderRule ::
  forall era. HuddleRule "header_body" era => Proxy "header" -> Proxy era -> Rule
dijkstraHeaderRule pname p =
  pname
    =.= arr [a $ huddleRule @"header_body" p, "body_signature" ==> huddleRule @"kes_signature" p]

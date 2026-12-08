{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Alonzo.HuddleSpec (
  module Cardano.Ledger.Mary.HuddleSpec,
  AlonzoEra,
  alonzoCDDL,
  constr,
  alonzoExUnitsRule,
  networkIdRule,
  positiveIntervalRule,
  bigUintRule,
  bigNintRule,
  bigIntRule,
  scriptDataHashRule,
  boundedBytesRule,
  alonzoRedeemer,
  alonzoRedeemerTag,
  exUnitPricesRule,
  requiredSignersRule,
) where

import Cardano.Ledger.Alonzo (AlonzoEra)
import Cardano.Ledger.Huddle.Gen hiding (sized)
import qualified Cardano.Ledger.Huddle.Gen as Gen
import Cardano.Ledger.Mary.HuddleSpec
import Control.Monad (unless, when)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import Data.Maybe (fromJust)
import Data.Proxy (Proxy (..))
import Data.Word (Word64)
import Text.Heredoc
import Prelude hiding ((/))

alonzoCDDL :: Huddle
alonzoCDDL =
  collectFrom
    [ HIRule $ huddleRule @"block" (Proxy @AlonzoEra)
    , HIRule $ huddleRule @"transaction" (Proxy @AlonzoEra)
    , HIRule $ huddleRule @"kes_signature" (Proxy @AlonzoEra)
    , HIRule $ huddleRule @"language" (Proxy @AlonzoEra)
    , HIRule $ huddleRule @"signkey_kes" (Proxy @AlonzoEra)
    ]

alonzoExUnitsRule :: Era era => Proxy "ex_units" -> Proxy era -> Rule
alonzoExUnitsRule pname era =
  withDefiniteOnly $
    pname
      =.= arr
        [ "mem" ==> (0 :: Integer) ... huddleRule @"max_int64" era
        , "steps" ==> (0 :: Integer) ... huddleRule @"max_int64" era
        ]

networkIdRule :: Proxy "network_id" -> Rule
networkIdRule pname = pname =.= int 0 / int 1

positiveIntervalRule ::
  forall era. Era era => Proxy "positive_interval" -> Proxy era -> Rule
positiveIntervalRule pname p =
  pname
    =.= tag 30 (arr [a (huddleRule @"positive_int" p), a (huddleRule @"positive_int" p)])

-- | Generator for a bignum (tag 2 or 3) whose bytes are always encoded with a
-- definite length. Only the length of the bytes is ever zapped.
--
-- TODO implement the custom generator/validator properly once this PR gets
-- merged: https://github.com/IntersectMBO/cuddle/pull/209
--
-- The real decoder (plutus-core) also accepts bignums with indefinite-length
-- (chunked) bytes, but the validator decodes `.cbor` contents with cborg's
-- `decodeTerm`, which rejects them. Any generated chunked bignum would therefore
-- be reported as invalid even though it decodes fine, so we never generate one.
--
-- TODO allow a leading 0x00 byte again once cuddle has a term representation
-- that keeps the raw bignum bytes. The decoder limits the raw byte length to 64,
-- but `decodeTerm` turns a bignum into an integer, so `validateBigInt` can only
-- check its magnitude: a zapped 65-byte bignum starting with 0x00 fits in 64
-- bytes and would be reported as valid.
genBigInt :: Word64 -> Gen.CBORGen RuleTerm
genBigInt t = do
  n <- Gen.sized $ \sz -> antiChoose (0, 64) (0, max 65 sz)
  SingleTerm . TTagged t . TBytes <$> genPayload n
  where
    genPayload n
      | n <= 0 = pure mempty
      | otherwise = BS.cons <$> choose (1, maxBound) <*> genNBytes (n - 1)

-- | Validator for a bignum (tag 2 or 3).
--
-- TODO implement the custom generator/validator properly once this PR gets
-- merged: https://github.com/IntersectMBO/cuddle/pull/209
--
-- cborg's `decodeTerm` turns bignums into `TInteger`, so cuddle validates them
-- as integers. For a `Tag 2`/`Tag 3` rule cuddle only checks the inner rule when
-- it is plain `bytes` (and even then it doesn't look at the bytes), so it can't
-- reach the custom validator on `bounded_bytes`. Instead we check the integer
-- here: it must have the right sign, and its magnitude (`n` for tag 2,
-- `-1 - n` for tag 3) must fit in 64 bytes.
validateBigInt :: (Integer -> Bool) -> (Integer -> Integer) -> Term -> Gen.Validator ()
validateBigInt inRange magnitude term = do
  i <- case term of
    TInteger i -> pure i
    TInt i -> pure (toInteger i)
    _ -> fail "Expected a bignum"
  unless (inRange i) $ fail "Bignum has the wrong sign"
  let nBytes = length . takeWhile (> 0) $ iterate (`shiftR` 8) (magnitude i)
  when (nBytes > 64) $
    fail $
      "Bignum needs " <> show nBytes <> " bytes, at most 64 allowed"

bigUintRule ::
  forall era.
  HuddleRule "bounded_bytes" era => Proxy "big_uint" -> Proxy era -> Rule
bigUintRule pname p =
  withValidator (validateBigInt (>= 0) id) $
    withCBORGen (genBigInt 2) $
      pname =.= tag 2 (huddleRule @"bounded_bytes" p)

bigNintRule ::
  forall era.
  HuddleRule "bounded_bytes" era => Proxy "big_nint" -> Proxy era -> Rule
bigNintRule pname p =
  withValidator (validateBigInt (< 0) (\i -> -1 - i)) $
    withCBORGen (genBigInt 3) $
      pname =.= tag 3 (huddleRule @"bounded_bytes" p)

bigIntRule ::
  forall era.
  ( HuddleRule "big_uint" era
  , HuddleRule "big_nint" era
  ) =>
  Proxy "big_int" ->
  Proxy era ->
  Rule
bigIntRule pname p = pname =.= VInt / huddleRule @"big_uint" p / huddleRule @"big_nint" p

scriptDataHashRule ::
  forall era. Era era => Proxy "script_data_hash" -> Proxy era -> Rule
scriptDataHashRule pname p = pname =.= huddleRule @"hash32" p

boundedBytesRule :: Era era => Proxy "bounded_bytes" -> Proxy era -> Rule
boundedBytesRule pname era =
  comment
    [str| The real bounded_bytes does not have this limit. it instead has
        | a different limit which cannot be expressed in CDDL.
        |
        | The limit is as follows:
        |  - bytes with a definite-length encoding are limited to size 0..64
        |  - for bytes with an indefinite-length CBOR encoding, each chunk is
        |    limited to size 0..64
        |  ( reminder: in CBOR, the indefinite-length encoding of
        |  bytestrings consists of a token #2.31 followed by a sequence
        |  of definite-length encoded bytestrings and a stop code )
        |]
    $ withValidator validator
    $ withCBORGen generator
    $ pname =.= huddleRule @"definite_bytes" era `sized` (0 :: Word64, 64 :: Word64)
  where
    -- TODO implement the custom generator/validator properly once this PR gets
    -- merged: https://github.com/IntersectMBO/cuddle/pull/209
    --
    -- specifically the part about chunks, the `cborg` terms don't give us
    -- control over the chunks.
    validator term = do
      bytes <- validateBytesTerm term
      let len = BS.length bytes
      when (len > 64) $ fail $ "Expected bytes with length at most 64, got " <> show len
    generator = do
      n <- choose (0, 64) |! Gen.sized (\sz -> choose (65, max 65 sz))
      bytes <- genNBytes n
      term <- twiddleBytes bytes
      pure $ SingleTerm term

exUnitPricesRule ::
  forall era.
  HuddleRule "nonnegative_interval" era => Proxy "ex_unit_prices" -> Proxy era -> Rule
exUnitPricesRule pname p =
  pname
    =.= arr
      [ "mem_price" ==> huddleRule @"nonnegative_interval" p
      , "step_price" ==> huddleRule @"nonnegative_interval" p
      ]

requiredSignersRule ::
  forall era.
  (HuddleRule "addr_keyhash" era, HuddleRule1 "set" era) =>
  Proxy "required_signers" -> Proxy era -> Rule
requiredSignersRule pname p = pname =.= huddleRule1 @"set" p (huddleRule @"addr_keyhash" p)

-- | See module @PlutusCore.Data@ on the tags that are allowed for the `Constr` index.
--
-- Also see CBOR standard that specifies the CBOR tags and their semantics:
-- https://www.iana.org/assignments/cbor-tags/cbor-tags.xhtml
constr :: IsType0 a => Proxy "constr" -> a -> GRuleCall
constr pname =
  binding $ \x ->
    withCBORGen (generator x) $
      pname
        =.=
        -- We use 'unType0 . toType0' to convert each 'Tagged ArrayChoice' to 'Choice Type2',
        -- making the list homogeneous so that 'foldl1 (/)' can be used.
        -- Ideally, we should have used `toChoice`, but it's not exported by `cuddle`.
        foldl1
          (/)
          ( fmap
              (unType0 . toType0)
              ( tag 102 (arr [a VUInt, a $ arr [0 <+ a x]])
                  : [tag t (arr [0 <+ a x]) | t <- [121 .. 127] ++ [1280 .. 1400]]
              )
          )
  where
    generator ref = do
      t <-
        liftAntiGen $
          oneof [pure 102, choose (121, 127), choose (1280, 1400)]
            |! oneof [choose (0, 101), choose (103, 120), choose (128, 1279), choose (1401, 0xffffffffffffffff)]
      let
        unwrapElems = traverse $ \case
          SingleTerm e -> pure e
          _ -> error "Expected single term"
      elems <-
        scale (`div` 2) $
          if t == 102
            then do
              index <- TInteger <$> choose (0, toInteger (maxBound :: Word64))
              fields <- twiddleArray =<< unwrapElems =<< listOf (generateFromGRef ref)
              pure [SingleTerm index, SingleTerm fields]
            else listOf $ generateFromGRef ref
      singleElems <- unwrapElems elems
      SingleTerm . TTagged t <$> twiddleArray singleElems

instance HuddleGroup "operational_cert" AlonzoEra where
  huddleGroupNamed = shelleyOperationalCertGroup

instance HuddleRule "transaction_id" AlonzoEra where
  huddleRuleNamed = transactionIdRule

instance HuddleRule "transaction_input" AlonzoEra where
  huddleRuleNamed = transactionInputRule

instance HuddleRule "certificate" AlonzoEra where
  huddleRuleNamed = certificateRule

instance HuddleGroup "account_registration_cert" AlonzoEra where
  huddleGroupNamed = accountRegistrationCertGroup

instance HuddleGroup "account_unregistration_cert" AlonzoEra where
  huddleGroupNamed = accountUnregistrationCertGroup

instance HuddleGroup "delegation_to_stake_pool_cert" AlonzoEra where
  huddleGroupNamed = delegationToStakePoolCertGroup

instance HuddleGroup "pool_registration_cert" AlonzoEra where
  huddleGroupNamed = poolRegistrationCertGroup

instance HuddleGroup "pool_retirement_cert" AlonzoEra where
  huddleGroupNamed = poolRetirementCertGroup

instance HuddleGroup "genesis_delegation_cert" AlonzoEra where
  huddleGroupNamed = genesisDelegationCertGroup

instance HuddleGroup "move_instantaneous_rewards_cert" AlonzoEra where
  huddleGroupNamed = moveInstantaneousRewardsCertGroup

instance HuddleRule "withdrawals" AlonzoEra where
  huddleRuleNamed = shelleyWithdrawalsRule

instance HuddleRule "genesis_hash" AlonzoEra where
  huddleRuleNamed = genesisHashRule

instance HuddleRule "genesis_delegate_hash" AlonzoEra where
  huddleRuleNamed = genesisDelegateHashRule

instance HuddleGroup "pool_params" AlonzoEra where
  huddleGroupNamed = poolParamsGroup

instance HuddleRule "pool_metadata" AlonzoEra where
  huddleRuleNamed = poolMetadataRule

instance HuddleRule "dns_name" AlonzoEra where
  huddleRuleNamed pname _ = dnsNameRule pname

instance HuddleRule "url" AlonzoEra where
  huddleRuleNamed pname _ = urlRule pname

instance HuddleGroup "single_host_addr" AlonzoEra where
  huddleGroupNamed = singleHostAddrGroup

instance HuddleGroup "single_host_name" AlonzoEra where
  huddleGroupNamed = singleHostNameGroup

instance HuddleGroup "multi_host_name" AlonzoEra where
  huddleGroupNamed = multiHostNameGroup

instance HuddleRule "relay" AlonzoEra where
  huddleRuleNamed = relayRule

instance HuddleRule "move_instantaneous_reward" AlonzoEra where
  huddleRuleNamed = moveInstantaneousRewardRule

instance HuddleRule "delta_coin" AlonzoEra where
  huddleRuleNamed pname _ = deltaCoinRule pname

instance HuddleRule "vkeywitness" AlonzoEra where
  huddleRuleNamed = vkeywitnessRule

instance HuddleRule "bootstrap_witness" AlonzoEra where
  huddleRuleNamed = shelleyBootstrapWitnessRule

instance HuddleRule "auxiliary_scripts" AlonzoEra where
  huddleRuleNamed = auxiliaryScriptsRule

instance HuddleRule "auxiliary_data_array" AlonzoEra where
  huddleRuleNamed = allegraAuxiliaryDataArrayRule

instance HuddleGroup "script_pubkey" AlonzoEra where
  huddleGroupNamed = scriptPubkeyGroup

instance HuddleGroup "script_all" AlonzoEra where
  huddleGroupNamed = scriptAllGroup

instance HuddleGroup "script_any" AlonzoEra where
  huddleGroupNamed = scriptAnyGroup

instance HuddleGroup "script_n_of_k" AlonzoEra where
  huddleGroupNamed = scriptNOfKGroup

instance HuddleGroup "script_invalid_before" AlonzoEra where
  huddleGroupNamed = scriptInvalidBeforeGroup

instance HuddleGroup "script_invalid_hereafter" AlonzoEra where
  huddleGroupNamed = scriptInvalidHereafterGroup

instance HuddleRule "policy_id" AlonzoEra where
  huddleRuleNamed pname p = pname =.= huddleRule @"script_hash" p

instance HuddleRule "asset_name" AlonzoEra where
  huddleRuleNamed pname era = pname =.= huddleRule @"definite_bytes" era `sized` (0 :: Word64, 32 :: Word64)

instance HuddleRule "native_script" AlonzoEra where
  huddleRuleNamed = nativeScriptRule

instance HuddleRule "value_pair" AlonzoEra where
  huddleRuleNamed = maryValuePairRule

instance HuddleRule "value" AlonzoEra where
  huddleRuleNamed = maryValueRule

instance HuddleRule "mint" AlonzoEra where
  huddleRuleNamed = maryMintRule

instance HuddleRule "block" AlonzoEra where
  huddleRuleNamed pname p =
    comment
      [str| Valid blocks must also satisfy the following two constraints:
          |   1) the length of transaction_bodies and transaction_witness_sets must be
          |      the same
          |   2) every transaction_index must be strictly smaller than the length of
          |      transaction_bodies
          |]
      $ pname
        =.= arr
          [ a $ huddleRule @"header" p
          , "transaction_bodies" ==> arr [0 <+ a (huddleRule @"transaction_body" p)]
          , "transaction_witness_sets" ==> arr [0 <+ a (huddleRule @"transaction_witness_set" p)]
          , "auxiliary_data_set"
              ==> mp
                [ 0
                    <+ asKey (huddleRule @"transaction_index" p)
                    ==> huddleRule @"auxiliary_data" p
                ]
          , "invalid_transactions" ==> arr [0 <+ a (huddleRule @"transaction_index" p)] //- "new"
          ]

instance HuddleRule "vrf_cert" AlonzoEra where
  huddleRuleNamed pname era =
    pname
      =.= arr
        [ a $ huddleRule @"definite_bytes" era
        , a (huddleRule @"definite_bytes" era `sized` (80 :: Word64))
        ]

instance HuddleRule "header" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ a $ huddleRule @"header_body" p
        , "body_signature" ==> huddleRule @"kes_signature" p
        ]

instance HuddleRule "header_body" AlonzoEra where
  huddleRuleNamed = shelleyHeaderBodyRule

instance HuddleRule "transaction" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ a $ huddleRule @"transaction_body" p
        , a $ huddleRule @"transaction_witness_set" p
        , a VBool
        , a (huddleRule @"auxiliary_data" p / VNil)
        ]

instance HuddleRule "transaction_body" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= mp
        [ idx 0 ==> huddleRule1 @"set" p (huddleRule @"transaction_input" p)
        , idx 1 ==> arr [0 <+ a (huddleRule @"transaction_output" p)]
        , idx 2 ==> huddleRule @"coin" p //- "fee"
        , opt (idx 3 ==> huddleRule @"slot" p) //- "time to live"
        , opt (idx 4 ==> arr [0 <+ a (huddleRule @"certificate" p)])
        , opt (idx 5 ==> huddleRule @"withdrawals" p)
        , opt (idx 6 ==> huddleRule @"update" p)
        , opt (idx 7 ==> huddleRule @"auxiliary_data_hash" p)
        , opt (idx 8 ==> huddleRule @"slot" p) //- "validity interval start"
        , opt (idx 9 ==> huddleRule @"mint" p)
        , opt (idx 11 ==> huddleRule @"script_data_hash" p) //- "new"
        , opt (idx 13 ==> huddleRule1 @"set" p (huddleRule @"transaction_input" p)) //- "collateral"
        , opt (idx 14 ==> huddleRule @"required_signers" p) //- "new"
        , opt (idx 15 ==> huddleRule @"network_id" p) //- "new"
        ]

instance HuddleRule "transaction_output" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ a (huddleRule @"address" p)
        , "amount" ==> huddleRule @"value" p
        , opt ("datum_hash" ==> huddleRule @"hash32" p)
        ]

instance HuddleRule "update" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= arr
        [ a (huddleRule @"proposed_protocol_parameter_updates" p)
        , a (huddleRule @"epoch" p)
        ]

instance HuddleRule "proposed_protocol_parameter_updates" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= mp
        [ 0
            <+ asKey (huddleRule @"genesis_hash" p)
            ==> huddleRule @"protocol_param_update" p
        ]

instance HuddleRule "protocol_param_update" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= mp
        [ opt (idx 0 ==> VUInt) //- "minfee A"
        , opt (idx 1 ==> VUInt) //- "minfee B"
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
        , opt (idx 12 ==> huddleRule @"unit_interval" p) //- "decentralization constant"
        , opt (idx 13 ==> huddleRule @"nonce" p) //- "extra entropy"
        , opt (idx 14 ==> arr [a (huddleGroup @"protocol_version" p)]) //- "protocol version"
        , opt (idx 16 ==> huddleRule @"coin" p) //- "min pool cost"
        , opt (idx 17 ==> huddleRule @"coin" p) //- "ada per utxo byte"
        , opt (idx 18 ==> huddleRule @"cost_models" p) //- "cost models for script languages"
        , opt (idx 19 ==> huddleRule @"ex_unit_prices" p) //- "execution costs"
        , opt (idx 20 ==> huddleRule @"ex_units" p) //- "max tx ex units"
        , opt (idx 21 ==> huddleRule @"ex_units" p) //- "max block ex units"
        , opt (idx 22 ==> VUInt `sized` (4 :: Word64)) //- "max value size"
        , opt (idx 23 ==> VUInt `sized` (2 :: Word64)) //- "collateral percentage"
        , opt (idx 24 ==> VUInt `sized` (2 :: Word64)) //- "max collateral inputs"
        ]

instance HuddleRule "transaction_witness_set" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= mp
        [ opt $ idx 0 ==> arr [0 <+ a (huddleRule @"vkeywitness" p)]
        , opt $ idx 1 ==> arr [0 <+ a (huddleRule @"native_script" p)]
        , opt $ idx 2 ==> arr [0 <+ a (huddleRule @"bootstrap_witness" p)]
        , opt $ idx 3 ==> arr [0 <+ a (huddleRule @"plutus_v1_script" p)] //- "new"
        , opt $ idx 4 ==> arr [0 <+ a (huddleRule @"plutus_data" p)] //- "new"
        , opt $ idx 5 ==> huddleRule @"redeemers" p //- "new"
        ]

instance HuddleRule "auxiliary_data" AlonzoEra where
  huddleRuleNamed pname p =
    comment
      [str| auxiliary_data supports three serialization formats:
          |   1. metadata (raw) - Supported since Shelley
          |   2. auxiliary_data_array - Array format, introduced in Allegra
          |   3. auxiliary_data_map - Tagged map format, introduced in Alonzo
          |]
      $ pname
        =.= huddleRule @"metadata" p
        / huddleRule @"auxiliary_data_array" p
        / huddleRule @"auxiliary_data_map" p

instance HuddleRule "auxiliary_data_map" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= tag
        259
        ( mp
            [ opt (idx 0 ==> huddleRule @"metadata" p)
            , opt (idx 1 ==> arr [0 <+ a (huddleRule @"native_script" p)])
            , opt (idx 2 ==> arr [0 <+ a (huddleRule @"plutus_v1_script" p)])
            ]
        )

instance HuddleRule "script_data_hash" AlonzoEra where
  huddleRuleNamed pname p =
    comment
      [str| This is a hash of data which may affect evaluation of a script.
          |
          | This data consists of:
          |   - The redeemers from the transaction_witness_set (the value of field 5).
          |   - The datums from the transaction_witness_set (the value of field 4).
          |   - The value in the cost_models map corresponding to the script's language
          |     (in field 18 of protocol_param_update.)
          | (In the future it may contain additional protocol parameters.)
          |
          | Since this data does not exist in contiguous form inside a
          | transaction, it needs to be independently constructed by each
          | recipient.
          |
          | The bytestring which is hashed is the concatenation of three things:
          |   redeemers || datums || language views
          |
          | The redeemers are exactly the data present in the transaction
          | witness set. Similarly for the datums, if present. If no datums
          | are provided, the middle field is omitted (i.e. it is the
          | empty/null bytestring).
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
          |   - the value of cost_models map at key 0 is encoded as an indefinite length
          |     list and the result is encoded as a bytestring. (our apologies)
          |   - the language ID tag is also encoded twice. first as a uint then as
          |     a bytestring. (our apologies)
          |
          | Note that each Plutus language represented inside a transaction
          | must have a cost model in the cost_models protocol parameter in
          | order to execute, regardless of what the script integrity data
          | is. In the Alonzo era, this means cost_models must have a key 0
          | for Plutus V1.
          |
          | Finally, note that in the case that a transaction includes
          | datums but does not include any redeemers, the script data
          | format becomes (in hex):
          |   [ 80 | datums | A0 ]
          |
          | corresponding to a CBOR empty list and an empty map (our
          | apologies).
          |]
      $ scriptDataHashRule pname p

instance HuddleRule "required_signers" AlonzoEra where
  huddleRuleNamed = requiredSignersRule

instance HuddleRule "network_id" AlonzoEra where
  huddleRuleNamed pname _ = networkIdRule pname

instance Era era => HuddleRule "plutus_v1_script" era where
  huddleRuleNamed pname era =
    comment
      [str| Alonzo introduces Plutus smart contracts.
          | Plutus V1 scripts are opaque bytestrings.
          |]
      . withCBORGen plutusScriptGen
      $ pname =.= huddleRule @"definite_bytes" era

instance HuddleRule "bounded_bytes" AlonzoEra where
  huddleRuleNamed = boundedBytesRule

instance HuddleRule "big_uint" AlonzoEra where
  huddleRuleNamed = bigUintRule

instance HuddleRule "big_nint" AlonzoEra where
  huddleRuleNamed = bigNintRule

instance HuddleRule "big_int" AlonzoEra where
  huddleRuleNamed = bigIntRule

instance
  (Era era, HuddleRule "big_int" era, HuddleRule "bounded_bytes" era, HuddleRule1 "constr" era) =>
  HuddleRule "plutus_data" era
  where
  huddleRuleNamed pname p =
    withCBORGen (SingleTerm <$> generator) $
      pname
        =.= huddleRule1 @"constr" p (huddleRule @"plutus_data" p)
        / huddleRule1 @"assoc_map" p (huddleRule @"plutus_data" p)
        / sarr [0 <+ a (huddleRule @"plutus_data" p)]
        / huddleRule @"big_int" p
        / huddleRule @"bounded_bytes" p
    where
      badGen = do
        rule <- fromJust <$> lookupCddl "plutus_data"
        unwrapSingleOrError <$> genMismatchingValue rule
      generator = Gen.sized $ \case
        sz
          | sz > 1 -> oneof [leafGen, branchGen] ||! badGen
          | otherwise -> leafGen ||! badGen
      leafGen =
        oneof
          [ bigIntGen
          , generateFromName "bounded_bytes"
          ]
      bigIntGen =
        oneof
          [ TInt <$> arbitrary
          , generateFromName "big_uint"
          , generateFromName "big_nint"
          ]
      genArray = Gen.sized $ \sz -> do
        n <- choose (0, sz)
        es <- replicateMNorm n (scale (`div` 2) generator)
        twiddleArray es
      branchGen =
        oneof
          [ generateFromName "%constr<plutus_data>"
          , generateFromName "%assoc_map<plutus_data>"
          , genArray
          ]

instance Era era => HuddleRule1 "constr" era where
  huddleRule1Named pname _ = constr pname

instance HuddleRule "redeemers" AlonzoEra where
  huddleRuleNamed pname p = pname =.= arr [0 <+ a (huddleRule @"redeemer" p)]

alonzoRedeemer ::
  forall era.
  ( HuddleRule "redeemer_tag" era
  , HuddleRule "plutus_data" era
  , HuddleRule "ex_units" era
  ) =>
  Proxy "redeemer" ->
  Proxy era ->
  Rule
alonzoRedeemer pname p =
  pname
    =.= arr
      [ "tag" ==> huddleRule @"redeemer_tag" p
      , "index" ==> VUInt `sized` (4 :: Word64)
      , "data" ==> huddleRule @"plutus_data" p
      , "ex_units" ==> huddleRule @"ex_units" p
      ]

instance HuddleRule "redeemer" AlonzoEra where
  huddleRuleNamed = alonzoRedeemer

alonzoRedeemerTag :: Proxy "redeemer_tag" -> Rule
alonzoRedeemerTag pname =
  comment
    [str| 0: spend
        | 1: mint
        | 2: cert
        | 3: reward
        |]
    $ pname =.= (0 :: Integer) ... (3 :: Integer)

instance HuddleRule "redeemer_tag" AlonzoEra where
  huddleRuleNamed pname _ = alonzoRedeemerTag pname

instance HuddleRule "ex_units" AlonzoEra where
  huddleRuleNamed = alonzoExUnitsRule

instance HuddleRule "ex_unit_prices" AlonzoEra where
  huddleRuleNamed = exUnitPricesRule

instance HuddleRule "positive_interval" AlonzoEra where
  huddleRuleNamed = positiveIntervalRule

instance HuddleRule "language" AlonzoEra where
  huddleRuleNamed pname _ =
    comment
      [str| NOTE: NEW
          |   This is an enumeration. for now there's only one value. Plutus V1
          |]
      $ pname =.= int 0

instance HuddleRule "cost_models" AlonzoEra where
  huddleRuleNamed pname p =
    pname
      =.= mp [0 <+ asKey (huddleRule @"language" p) ==> huddleRule @"cost_model" p]

instance HuddleRule "cost_model" AlonzoEra where
  huddleRuleNamed pname p =
    comment
      [str| NOTE: NEW
          |   The keys to the cost model map are not present in the serialization.
          |   The values in the serialization are assumed to be ordered
          |   lexicographically by their correpsonding key value.
          |   See Plutus' `ParamName` for parameter ordering
          |]
      $ pname =.= arr [166 <+ a (huddleRule @"int64" p) +> 166]

instance HuddleRule1 "set" AlonzoEra where
  huddleRule1Named pname _ = untaggedSet pname

instance HuddleRule1 "multiasset" AlonzoEra where
  huddleRule1Named = maryMultiasset

instance HuddleRule "metadatum" AlonzoEra where
  huddleRuleNamed = allegraMetadatumRule

# Native-script batch amplification: test transactions

Test transactions for the native-script evaluation issue in Dijkstra: a native
script referenced once in a batch is needed by every sub-transaction that uses
it, and evaluating it once for each of them costs far more CPU than the batch
pays for. The benchmark is `eras/dijkstra/impl/bench`
(`cabal bench cardano-ledger-dijkstra:bench:bench`).

All native scripts and all workloads (W1-W9) are built in memory by the
benchmark (see `Bench.Cardano.Ledger.Dijkstra.NativeScripts.Generate`). There
are no test data files.

## Benchmarks

- `apply/<workload>` and `reapply/<workload>`: the ledger's validation and
  re-validation of the workload. LEDGER evaluates native scripts with
  `Cardano.Ledger.Dijkstra.NativeScripts.EvaluatorV2`.
- `eval/<workload>/v1` and `eval/<workload>/v2`: the two native-script
  evaluators on the workload's levels. `EvaluatorV1` evaluates each script once
  per level that needs it, as the ledger used to; `EvaluatorV2` evaluates it for
  up to 64 levels at once. The rest of LEDGER's work is the same for both, so
  the difference between them is the difference a whole validation sees.
- `eval/multisig/v1` and `eval/multisig/v2`: a 3-of-5 multisig needed once, as
  in an ordinary transaction.
- `control-dijkstra` and `control-conway`: W1's script-locked inputs spent from
  a single top-level transaction, so the script is needed once.

Before timing anything, the benchmark checks that the ledger accepts every
workload.

## Transactions

The transactions are Dijkstra top-level transactions in the mempool format
`[body, witnesses, auxiliary_data / nil]`. W1 and W2 reconstruct the original
report transactions with the same sub-transaction/guard/script shape and fees.
Every transaction is serialized and decoded through the mempool codec before
being checked and timed.

| Workload    | Size     | Sub-txs | Shape                                                                                                                   |
|-------------|----------|---------|-------------------------------------------------------------------------------------------------------------------------|
| W1          | 16,073 B | 336     | Each sub-tx spends one input locked by script 01. The top tx has one reference input (script 01) and a guard on script 01. |
| W2          | 15,977 B | 37      | Each sub-tx spends one input and has guards on scripts 02–12. The top tx has 12 reference inputs (scripts 01–12) and guards on all 12. |
| W3          | 16,381 B | 315     | Like W1, with its own script, and every sub-tx has a different validity interval. |
| W4-sigs     | 16,236 B | 104     | Distinct `RequireSignature` leaves, with a distinct witness key per sub-tx. |
| W5-guards   | 16,264 B | 84      | Distinct `RequireGuard` leaves, with a distinct guard-key credential and witness per sub-tx. |
| W6-mixed    | 16,299 B | 83      | `AllOf` of time, signature, and guard `AnyOf`s, with distinct validity intervals, witness sets, and guard sets, and mixed true/false subtrees. |
| W7-mof      | 15,586 B | 300     | Mid-range `RequireMOf` over 1,500 `TimeExpire` leaves with 300 distinct validity intervals. |
| W8-multi    | 16,264 B | 86      | Four large time-lock scripts needed by the top tx and every sub-tx through script-hash guards. |
| W9-deep     | 16,381 B | 315     | Deeply nested `AllOf` chain of distinct `TimeExpire` thresholds. |

## Scripts

W1 and W2 script `n` is
`RequireMOf 1 [RequireAnyOf [] × (5355 − n), RequireAllOf []]`. Every
`RequireAnyOf []` is 3 bytes and false, so evaluation walks every node.
The scripts are built in memory from this pattern (`legacyScript` in
`Generate.hs`); the ledger encoder writes lists longer than 23 elements as
indefinite-length CBOR arrays, so they match the original report scripts byte
for byte. W2 uses scripts 01–12, one per reference input in ascending `TxIn`
order, and locks its sub-transaction inputs with script 01.

Scripts 02–05 were not supplied with the report transactions. They were
rebuilt from that pattern, and their hashes match the guards in W2.

## W3: generated to defeat caching and simplification

W1's script is false everywhere except its last leaf, whatever the context, and
all its sub-transactions have the same context. So two easy fixes would remove
the problem for W1 without removing it in general: evaluating a script once per
distinct context, and simplifying scripts once (`AnyOf []` is always false, so
W1's script is always true). W3 keeps W1's shape but defeats both:

- Sub-transaction `j` has a validity interval with no start that ends at slot
  `j + 1`, so every context is different, and the script reads it.
- The script is
  `AnyOf [AllOf [TimeExpire (1000 + i), TimeStart i] | i <- [1 .. 1256]] ++ [TimeExpire 1000]`:
  only time locks, nothing constant. In every branch the expiry check passes
  and the start check fails, so evaluation visits every node (3,770). Both
  thresholds increase from one branch to the next, so no branch implies
  another, and none can be dropped.

W1-W9 and all scripts are built in memory by `Generate.hs`; the benchmark
round-trips each transaction through the mempool codec and runs the mempool
acceptance check on every workload before timing.

## W4-W9: general evaluator stress cases

W3 targets caching-by-context and simplification. W4-W9 ensure the evaluator is not
tuned to W3's shape:

- **W4 (`W4-sigs`)** has many distinct `RequireSignature` leaves and gives every
  sub-transaction its own witness key. Each context satisfies the script through a
  different leaf; this exercises signature leaf-mask construction. The contexts differ
  in witness set, so any cache key must include it; caching by script hash alone is
  unsound in general (e.g. failing transactions).
- **W5 (`W5-guards`)** does the same with `RequireGuard` and distinct guard-key
  credentials in each sub-transaction's guard `OSet` (with the corresponding required
  witness). It exercises guard masks. The contexts differ in guard set, so any cache key
  must include it; caching by script hash alone is unsound in general (e.g. failing
  transactions).
- **W6 (`W6-mixed`)** is an `AllOf` of time, signature, and guard `AnyOf`s. Extra false
  leaves are placed before the real leaves, and sub-transactions differ in validity
  interval, witness set, and guard set. Every large subtree has both true and false
  contexts, so neither static simplification nor per-subtree early exit can remove it.
- **W7 (`W7-mof`)** is `RequireMOf 1100` over 1,500 `TimeExpire` leaves with 300
  distinct validity intervals. It tests a general mid-range `MOf` rather than the
  `m == 1` / `m == len` shortcuts.
- **W8 (`W8-multi`)** provides four different large time-lock scripts as reference
  inputs and puts all four script hashes in every level's guards, so every level needs
  all four scripts. It stresses multiple scripts times multiple levels and shared leaf
  mask setup.
- **W9 (`W9-deep`)** is a deeply nested `AllOf` chain of distinct `TimeExpire`
  thresholds. It stresses recursion depth and checks for an iterative/flattened
  evaluator.

## What is not included: the UTxO

The transactions spend and reference outputs that are not included. The
benchmark builds a UTxO under which they are valid:

- The top-level input is locked by the key of the transaction's only key
  witness. Its value is whatever balances the batch.
- Every input spent by a sub-transaction is locked by script 01 (W3: its own
  script) and holds 2 ADA.
- The reference inputs hold scripts 01, 02, … in ascending `TxIn` order.

The protocol parameters are mainnet-like: 44 lovelace per byte plus 155,381,
16,384 B maximum transaction size, and 15 lovelace per reference-script byte
with 25,600 B tiers and a 1.2 multiplier.

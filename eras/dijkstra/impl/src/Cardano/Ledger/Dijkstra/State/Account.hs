{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Cardano.Ledger.Dijkstra.State.Account (
  nonZeroWithdrawalsThatDoNotDrainAccounts,
  withdrawalsThatExceedAccountBalance,
) where

import Cardano.Ledger.Address
import Cardano.Ledger.BaseTypes (Mismatch (..), Network, Relation (..))
import Cardano.Ledger.Coin
import Cardano.Ledger.Compactible
import Cardano.Ledger.Conway.State
import Cardano.Ledger.Dijkstra.Era
import Cardano.Ledger.Val
import qualified Data.Map.Strict as Map
import Lens.Micro

instance EraAccounts DijkstraEra where
  type AccountState DijkstraEra = ConwayAccountState DijkstraEra
  type Accounts DijkstraEra = ConwayAccounts DijkstraEra

  addAccountState cred accountState = accountsMapL %~ Map.insert cred accountState

  accountsMapL = lens caStates $ \cas asMap -> cas {caStates = asMap}

  balanceAccountStateL = balanceConwayAccountStateL
  {-# INLINE balanceAccountStateL #-}

  depositAccountStateL = depositConwayAccountStateL
  {-# INLINE depositAccountStateL #-}

  stakePoolDelegationAccountStateL = stakePoolDelegationConwayAccountStateL
  {-# INLINE stakePoolDelegationAccountStateL #-}

  unregisterAccount = unregisterConwayAccount

instance ConwayEraAccounts DijkstraEra where
  dRepDelegationAccountStateL = dRepDelegationConwayAccountStateL
  {-# INLINE dRepDelegationAccountStateL #-}

-- | This function returns `Nothing` iff all of the accounts that withdrawals are trying to drain
-- are indeed registered and all of the amounts in the withdrawals match the respective balances
-- exactly, unless withdrawal amount is zero. It returns a 2-tuple where the `fst` is withdrawals
-- with missing account addresses or the wrong network, and `snd` is incomplete withdrawals.
nonZeroWithdrawalsThatDoNotDrainAccounts ::
  EraAccounts era =>
  Withdrawals ->
  Network ->
  Accounts era ->
  -- | invalid withdrawal = that which does not have an account address or is in
  -- the wrong network.
  -- non draining withdrawal = that which does not withdraw zero or the exact account
  -- balance.
  Maybe (Withdrawals, Map.Map AccountAddress (Mismatch RelEQ Coin))
nonZeroWithdrawalsThatDoNotDrainAccounts =
  categorizeWithdrawals
    ( \withdrawalAmount account ->
        withdrawalAmount == zero || withdrawalAmount == fromCompact (account ^. balanceAccountStateL)
    )

withdrawalsThatExceedAccountBalance ::
  EraAccounts era =>
  Withdrawals ->
  Network ->
  Accounts era ->
  Maybe (Withdrawals, Map.Map AccountAddress (Mismatch RelLTEQ Coin))
withdrawalsThatExceedAccountBalance =
  categorizeWithdrawals
    ( \withdrawalAmount account ->
        withdrawalAmount <= fromCompact (account ^. balanceAccountStateL)
    )

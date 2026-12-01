-- | 'loadBudgetHistory' (AUDIT-26): the one read-snapshot every
-- rollover-aware page needs. 'Api.Budget', 'Api.Categories' and
-- 'Api.Recurring' each used to load the same five tables and fold
-- 'Domain.Budget.rolloverMonths' over them separately; this is that
-- sequence, extracted once.
module Db.Budget
  ( loadBudgetHistory
  ) where

import Database.SQLite.Simple (Connection)

import Db.Account (listAccounts)
import Db.Assignment (listAllAssignments)
import Db.Category (listCategories, listCategoryGroups)
import Db.Transaction (listAllTransactions)
import Db.Tx (withReadSnapshot)
import Domain.Account (Account)
import Domain.Budget (MonthlyBudget, monthsThrough, rolloverMonths)
import Domain.Category (Category, CategoryGroup)
import Domain.Transaction (Transaction)
import Domain.Types (YearMonth)

-- | Loads every account, category group and category, plus the full
-- rollover-folded 'MonthlyBudget' history through @ym@ (every month
-- with any assignment\/transaction activity, ascending — see
-- 'Domain.Budget.rolloverMonths', DECISIONS.md §8 H-5) and the raw
-- transactions that fed it, all on one 'Db.Tx.withReadSnapshot' so the
-- five reads and the fold they feed see one consistent point-in-time
-- view of the ledger.
loadBudgetHistory
  :: Connection -> YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction])
loadBudgetHistory conn ym = withReadSnapshot conn $ do
  accounts <- listAccounts conn
  groups <- listCategoryGroups conn
  categories <- listCategories conn
  assignments <- listAllAssignments conn
  txs <- listAllTransactions conn
  let categoryIds = map (.id) categories
      months = monthsThrough ym assignments txs
      budgets = rolloverMonths accounts categoryIds months assignments txs
  pure (accounts, groups, categories, budgets, txs)

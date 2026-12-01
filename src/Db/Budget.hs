-- | 'loadBudgetHistory' (AUDIT-26): the one read-snapshot every
-- rollover-aware page needs. 'Api.Budget', 'Api.Categories' and
-- 'Api.Recurring' each used to load the same five tables and fold
-- 'Domain.Budget.rolloverMonths' over them separately; this is that
-- sequence, extracted once. 'archiveCategoryIfClean' (Wave 3 audit
-- follow-up) lives here rather than in 'Db.Category' for the same
-- reason: checking "zero balance from now on" needs this same
-- five-table rollover fold, which 'Db.Category' has no business
-- importing just for one write path.
module Db.Budget
  ( loadBudgetHistory
  , archiveCategoryIfClean
  ) where

import Control.Monad (when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Database.SQLite.Simple (Connection)

import Db.Account (listAccounts)
import Db.Assignment (listAllAssignments)
import Db.Category (archiveCategory, hasActiveRecurringRules, listCategories, listCategoryGroups)
import Db.Transaction (listAllTransactions)
import Db.Tx (withImmediateTransactionE, withReadSnapshot)
import Domain.Account (Account)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available, monthsThrough, rolloverMonths)
import Domain.Category (Category, CategoryGroup)
import Domain.Error (DomainError (..))
import Domain.Transaction (Transaction)
import Domain.Types (CategoryId, YearMonth, zeroCents)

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

-- | Atomic form (Wave 3 audit follow-up) of what
-- 'Api.Categories.archiveCategoryHandler' used to check and write as
-- three separate, unlocked pool checkouts: a balance read, then a
-- second, independently-locked recurring-rule check (AUDIT-34), then
-- the write itself. All three now share
-- one 'withImmediateTransactionE', closing the window where an
-- assignment/transaction landing in @cid@'s future, or a recurring rule
-- being re-targeted at it, could slip in between the old separate
-- checks. @ym@ is the caller's "today" (DECISIONS.md §11, AUDIT-04): a
-- category must have zero 'Domain.Budget.available' balance in @ym@ or
-- any later month already on the books, not just the one currently
-- viewed. Deliberately has no explicit "does @cid@ exist" check: an
-- unknown id is simply absent from every 'CategoryMonth' the rollover
-- fold produces (so the balance check trivially passes), has no
-- recurring rule targeting it, and 'archiveCategory' itself is a no-op
-- on an id that doesn't match any row — exactly how
-- 'Db.Account.archiveAccountIfClean' falls through to a no-op on an
-- unknown 'Domain.Types.AccountId' too, without a separate check.
archiveCategoryIfClean :: Connection -> YearMonth -> CategoryId -> IO (Either DomainError ())
archiveCategoryIfClean conn ym cid = withImmediateTransactionE conn $ do
  accounts <- liftIO (listAccounts conn)
  categories <- liftIO (listCategories conn)
  assignments <- liftIO (listAllAssignments conn)
  txs <- liftIO (listAllTransactions conn)
  let categoryIds = map (.id) categories
      months = monthsThrough ym assignments txs
      budgets = rolloverMonths accounts categoryIds months assignments txs
      fromNowOn = filter ((>= ym) . (.month)) budgets
      balanceIn mb = maybe zeroCents available (find ((== cid) . (.categoryId)) mb.categoryMonths)
  when (any ((/= zeroCents) . balanceIn) fromNowOn) (throwError CategoryHasNonZeroBalance)
  active <- liftIO (hasActiveRecurringRules conn cid)
  when active (throwError CategoryHasActiveRecurringRules)
  liftIO (archiveCategory conn cid)

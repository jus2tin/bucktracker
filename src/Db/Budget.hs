-- | 'loadBudgetHistory' (AUDIT-26): the one read-snapshot every
-- rollover-aware page needs. 'Api.Budget', 'Api.Categories' and
-- 'Api.Recurring' each used to load the same five tables and fold
-- 'Domain.Budget.rolloverMonths' over them separately; this is that
-- sequence, extracted once. 'archiveCategoryIfClean' (Wave 3 audit
-- follow-up) lives here rather than in 'Db.Category' for the same
-- reason: checking "zero balance from now on" needs this same
-- five-table rollover fold, which 'Db.Category' has no business
-- importing just for one write path. 'loadReportsSnapshot'
-- (DECOUPLE-01) is the @\/reports@ page's own, differently-shaped
-- snapshot (every account\/category\/transaction, no rollover fold) —
-- it lives here too rather than in 'Db.Account' since it already needs
-- every one of this module's own imports.
module Db.Budget
  ( loadBudgetHistory
  , loadBudgetHistoryTx
  , archiveCategoryIfClean
  , loadReportsSnapshot
  ) where

import Control.Monad (when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)

import Db.Account (listAccounts)
import Db.Assignment (listAllAssignments)
import Db.Category (archiveCategory, hasActiveRecurringRules, listCategories, listCategoryGroups)
import Db.Handle (DbConn, unwrapDbConn, wrapDbConn)
import Db.Settings (getUserSettings)
import Db.Transaction (listAllTransactionsTx)
import Db.Tx (ReadTx, readTxConn, withReadTx, withWriteTxE, writeTxAsReadTx, writeTxConn)
import Domain.Account (Account)
import Domain.Budget
  ( CategoryMonth (..)
  , MonthlyBudget (..)
  , available
  , defaultCategoryRolloverPolicy
  , effectivePolicy
  , monthsThrough
  , rolloverMonthsWith
  )
import Domain.Category (Category, CategoryGroup)
import Domain.Error (DomainError (..))
import Domain.Transaction (Transaction)
import Domain.Types (CategoryId, YearMonth, zeroCents)
import Infra.Trace (withSpanIO)

-- | Loads every account, category group and category, plus the full
-- rollover-folded 'MonthlyBudget' history through @ym@ (every month
-- with any assignment\/transaction activity, ascending — see
-- 'Domain.Budget.rolloverMonths', DECISIONS.md §8 H-5) and the raw
-- transactions that fed it, all on one 'Db.Tx.withReadSnapshot' so the
-- five reads and the fold they feed see one consistent point-in-time
-- view of the ledger.
loadBudgetHistory
  :: DbConn -> YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction])
loadBudgetHistory conn ym =
  withSpanIO "snapshot:budget-history" (withReadTx (unwrapDbConn conn) (`loadBudgetHistoryTx` ym))

-- | 'loadBudgetHistory''s body, without its own 'withReadTx' (MOD-2):
-- for a caller ('Db.Recurring.loadRecurringSnapshot') that needs this
-- same five-table read sharing *its own* already-open snapshot instead
-- of nesting a second one — SQLite refuses a @BEGIN@ inside an already
-- open transaction, so 'loadBudgetHistory' itself (which opens its
-- own) is unusable there.
loadBudgetHistoryTx
  :: ReadTx -> YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction])
loadBudgetHistoryTx tx ym = do
  let conn = wrapDbConn (readTxConn tx)
  accounts <- listAccounts conn
  groups <- listCategoryGroups conn
  categories <- listCategories conn
  assignments <- listAllAssignments conn
  txs <- listAllTransactionsTx tx
  settings <- getUserSettings conn
  let categoryIds = map (.id) categories
      months = monthsThrough ym assignments txs
      policyFor qcid = maybe defaultCategoryRolloverPolicy (effectivePolicy settings) (find ((== qcid) . (.id)) categories)
      budgets = rolloverMonthsWith policyFor accounts categoryIds months assignments txs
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
archiveCategoryIfClean :: DbConn -> YearMonth -> CategoryId -> IO (Either DomainError ())
archiveCategoryIfClean dbConn ym cid = withWriteTxE (unwrapDbConn dbConn) $ \tx -> do
  let conn = wrapDbConn (writeTxConn tx)
  accounts <- liftIO (listAccounts conn)
  categories <- liftIO (listCategories conn)
  assignments <- liftIO (listAllAssignments conn)
  txs <- liftIO (listAllTransactionsTx (writeTxAsReadTx tx))
  settings <- liftIO (getUserSettings conn)
  let categoryIds = map (.id) categories
      months = monthsThrough ym assignments txs
      policyFor qcid = maybe defaultCategoryRolloverPolicy (effectivePolicy settings) (find ((== qcid) . (.id)) categories)
      budgets = rolloverMonthsWith policyFor accounts categoryIds months assignments txs
      fromNowOn = filter ((>= ym) . (.month)) budgets
      balanceIn mb = maybe zeroCents available (find ((== cid) . (.categoryId)) mb.categoryMonths)
  when (any ((/= zeroCents) . balanceIn) fromNowOn) (throwError CategoryHasNonZeroBalance)
  active <- liftIO (hasActiveRecurringRules conn cid)
  when active (throwError CategoryHasActiveRecurringRules)
  liftIO (archiveCategory conn cid)

-- | 'Api.Reports''s one read-snapshot (DECOUPLE-01): every account,
-- category group, category and transaction ever recorded, all on one
-- 'Db.Tx.withReadSnapshot' — 'Domain.Report''s builders then fold these
-- four lists however each chart needs, entirely in pure code.
loadReportsSnapshot :: DbConn -> IO ([Account], [CategoryGroup], [Category], [Transaction])
loadReportsSnapshot dbConn = withReadTx (unwrapDbConn dbConn) $ \tx -> do
  let conn = wrapDbConn (readTxConn tx)
  accounts <- listAccounts conn
  groups <- listCategoryGroups conn
  categories <- listCategories conn
  txs <- listAllTransactionsTx tx
  pure (accounts, groups, categories, txs)

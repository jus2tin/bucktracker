-- | 'loadBudgetHistorySnapshot' (AUDIT-26, extended AUDIT-39): the one
-- read-snapshot every rollover-aware page needs. 'Api.Budget',
-- 'Api.Categories' and 'Api.Recurring' each used to load the same five
-- tables and fold 'Domain.Budget.rolloverMonthsWith' over them separately;
-- this is that sequence, extracted once, now carrying 'Domain.Settings.UserSettings'
-- too (the old 5-tuple quietly discarded it, forcing callers that
-- needed both into a second, separately-locked 'Db.Settings.getUserSettings'
-- read). 'BudgetPageSnapshot' is the further fold @\/budget@ and
-- @\/recurring@ both need — history plus goals plus recurring rules —
-- nested around 'BudgetHistorySnapshot' rather than flattened into it,
-- so the two record types never need to share field names.
-- 'Db.Budget.archiveCategoryIfClean' (Wave 3 audit follow-up) lives here rather
-- than in 'Db.Category' for the same reason: checking "zero balance
-- from now on" needs this same five-table rollover fold, which
-- 'Db.Category' has no business importing just for one write path.
-- 'loadReportsSnapshot' (DECOUPLE-01) is the @\/reports@ page's own,
-- differently-shaped snapshot (every account\/category\/transaction, no
-- rollover fold) — it lives here too rather than in 'Db.Account' since
-- it already needs every one of this module's own imports.
--
-- 'applyCopyPreviousMonth'\/'applyCoverOverspent'\/'applyFundUnderfunded'
-- (AUDIT-39) replace what used to be three read-then-write cycles in
-- "Api.Budget": each read its own plan inputs via one unlocked pool
-- checkout, computed a pure plan, then wrote it via a *second*,
-- separately-opened transaction — leaving a window where a concurrent
-- edit (another assignment, a category archived) could invalidate the
-- very snapshot the plan was computed from before the write lands. All
-- three now read, plan and write inside one 'Db.Tx.WriteTx' instead.
module Db.Budget
  ( BudgetHistorySnapshot (..)
  , loadBudgetHistorySnapshot
  , loadBudgetHistorySnapshotTx
  , BudgetPageSnapshot (..)
  , loadBudgetPageSnapshot
  , loadBudgetPageSnapshotTx
  , archiveCategoryIfClean
  , loadReportsSnapshot
  , loadReportsSnapshotTx
  , loadReportsPageSnapshot
  , loadReportsPageSnapshotTx
  , loadQuickAddSnapshot
  , loadQuickAddSnapshotTx
  , applyCopyPreviousMonth
  , applyCoverOverspent
  , applyFundUnderfunded
  ) where

import Control.Monad (when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Db.Account (listAccountsTx)
import Db.Assignment (listAllAssignmentsTx, setAssignmentsBatchIfActiveTx)
import Db.Category
  ( hasActiveRecurringRulesTx
  , listCategoriesTx
  , listCategoryGroupsTx
  )
import Db.Goal (loadCategoryGoalsTx)
import Db.Handle (DbConn)
import Db.Recurring (listRecurringRulesTx)
import Db.Sql (archiveByIdWrite)
import Db.Settings (getUserSettingsTx)
import Db.Transaction (listAllTransactionsTx)
import Db.Tx (ReadTx, withReadTx, withWriteTxE, writeAsRead)
import Domain.Account (Account)
import Domain.Budget
  ( Assignment
  , CategoryMonth (..)
  , CopyAssignmentMode
  , CoverOverspentPlan (..)
  , MonthlyBudget (..)
  , available
  , budgetFor
  , budgetHistory
  , copyAssignmentsFromPreviousMonth
  , coverOverspentPlan
  )
import Domain.Category (Category, CategoryGroup)
import Domain.Error (DomainError (..))
import Domain.Goal (CategoryGoal, fundUnderfundedGoals)
import Domain.Recurring (RecurringRule)
import Domain.Settings (UserSettings)
import Domain.Transaction (Transaction)
import Domain.Types (CategoryId, YearMonth, zeroCents)
import Infra.Trace (withSpanIO)

-- | Every account, category group and category, plus the full
-- rollover-folded 'MonthlyBudget' history through @ym@ (every month
-- with any assignment\/transaction activity, ascending — see
-- 'Domain.Budget.rolloverMonthsWith', DECISIONS.md §8 H-5), the raw
-- assignments and transactions that fed it (so a caller needing either
-- doesn't read a whole table a second time, AUDIT-43), and the user's
-- rollover-policy defaults —
-- all read off one consistent point-in-time view of the ledger.
data BudgetHistorySnapshot = BudgetHistorySnapshot
  { settings     :: UserSettings
  , accounts     :: [Account]
  , groups       :: [CategoryGroup]
  , categories   :: [Category]
  , budgets      :: [MonthlyBudget]
  , assignments  :: [Assignment]
  , transactions :: [Transaction]
  }
  deriving stock (Eq, Show)

loadBudgetHistorySnapshot :: DbConn -> YearMonth -> IO BudgetHistorySnapshot
loadBudgetHistorySnapshot conn ym =
  withSpanIO "snapshot:budget-history" (withReadTx conn (`loadBudgetHistorySnapshotTx` ym))

-- | 'loadBudgetHistorySnapshot'’s body, without its own 'withReadTx'
-- (MOD-2): for a caller ('loadBudgetPageSnapshotTx', 'Db.Budget.archiveCategoryIfClean',
-- 'applyCoverOverspent', 'applyFundUnderfunded') that needs this same
-- read sharing *its own* already-open snapshot instead of nesting a
-- second one — SQLite refuses a @BEGIN@ inside an already-open
-- transaction, so 'loadBudgetHistorySnapshot' itself (which opens its
-- own) is unusable there.
loadBudgetHistorySnapshotTx :: ReadTx -> YearMonth -> IO BudgetHistorySnapshot
loadBudgetHistorySnapshotTx tx ym = do
  accounts <- listAccountsTx tx
  groups <- listCategoryGroupsTx tx
  categories <- listCategoriesTx tx
  assignments <- listAllAssignmentsTx tx
  txs <- listAllTransactionsTx tx
  settings <- getUserSettingsTx tx
  pure
    BudgetHistorySnapshot
      { settings = settings
      , accounts = accounts
      , groups = groups
      , categories = categories
      , budgets = budgetHistory settings accounts categories ym assignments txs
      , assignments = assignments
      , transactions = txs
      }

-- | @\/budget@'s and @\/recurring@'s own further fold on top of
-- 'BudgetHistorySnapshot': every category goal and every recurring
-- rule, read off the exact same snapshot the rollover history came
-- from, so a goal's progress or a rule's funding requirement is never
-- evaluated against a different point in time than the budget history
-- it's paired with (AUDIT-39 — this used to be two or three separate,
-- unlocked pool checkouts per page).
data BudgetPageSnapshot = BudgetPageSnapshot
  { history        :: BudgetHistorySnapshot
  , goals          :: Map CategoryId CategoryGoal
  , recurringRules :: [RecurringRule]
  }
  deriving stock (Eq, Show)

loadBudgetPageSnapshot :: DbConn -> YearMonth -> IO BudgetPageSnapshot
loadBudgetPageSnapshot conn ym =
  withSpanIO "snapshot:budget-page" (withReadTx conn (`loadBudgetPageSnapshotTx` ym))

loadBudgetPageSnapshotTx :: ReadTx -> YearMonth -> IO BudgetPageSnapshot
loadBudgetPageSnapshotTx tx ym = do
  history <- loadBudgetHistorySnapshotTx tx ym
  goals <- loadCategoryGoalsTx tx
  recurringRules <- listRecurringRulesTx tx
  pure BudgetPageSnapshot {history = history, goals = goals, recurringRules = recurringRules}

-- | Atomic form (Wave 3 audit follow-up) of what
-- 'Api.Categories.archiveCategoryHandler' used to check and write as
-- three separate, unlocked pool checkouts: a balance read, then a
-- second, independently-locked recurring-rule check (AUDIT-34), then
-- the write itself. All three now share one 'Db.Tx.withWriteTxE', closing the
-- window where an assignment/transaction landing in @cid@'s future, or
-- a recurring rule being re-targeted at it, could slip in between the
-- old separate checks. @ym@ is the caller's "today" (DECISIONS.md §11,
-- AUDIT-04): a category must have zero 'Domain.Budget.available'
-- balance in @ym@ or any later month already on the books, not just
-- the one currently viewed. Deliberately has no explicit "does @cid@
-- exist" check: an unknown id is simply absent from every
-- 'CategoryMonth' the rollover fold produces (so the balance check
-- trivially passes), has no recurring rule targeting it, and
-- 'Db.Category.Internal.archiveCategory' itself is a no-op on an id that doesn't match any
-- row — exactly how 'Db.Account.archiveAccountIfClean' falls through to
-- a no-op on an unknown 'Domain.Types.AccountId' too, without a
-- separate check.
archiveCategoryIfClean :: DbConn -> YearMonth -> CategoryId -> IO (Either DomainError ())
archiveCategoryIfClean dbConn ym cid = withWriteTxE dbConn $ \tx -> do
  history <- liftIO (loadBudgetHistorySnapshotTx (writeAsRead tx) ym)
  let fromNowOn = filter ((>= ym) . (.month)) history.budgets
      balanceIn mb = maybe zeroCents available (find ((== cid) . (.categoryId)) mb.categoryMonths)
  when (any ((/= zeroCents) . balanceIn) fromNowOn) (throwError CategoryHasNonZeroBalance)
  active <- liftIO (hasActiveRecurringRulesTx (writeAsRead tx) cid)
  when active (throwError CategoryHasActiveRecurringRules)
  liftIO (archiveByIdWrite tx "UPDATE categories SET archived_at = ? WHERE id = ? AND archived_at IS NULL" cid)

-- | 'Api.Reports'’s one read-snapshot (DECOUPLE-01): every account,
-- category group, category and transaction ever recorded, all on one
-- 'Db.Tx.withReadTx' — 'Domain.Report'’s builders then fold these four
-- lists however each chart needs, entirely in pure code.
loadReportsSnapshot :: DbConn -> IO ([Account], [CategoryGroup], [Category], [Transaction])
loadReportsSnapshot dbConn = withReadTx dbConn loadReportsSnapshotTx

-- | Like 'loadReportsSnapshot', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47) — for a handler ("Api.Reports") that must fold this
-- together with its own further reads (e.g. 'Db.Settings.getUserSettingsTx')
-- into one consistent snapshot instead of each opening its own.
loadReportsSnapshotTx :: ReadTx -> IO ([Account], [CategoryGroup], [Category], [Transaction])
loadReportsSnapshotTx tx = do
  accounts <- listAccountsTx tx
  groups <- listCategoryGroupsTx tx
  categories <- listCategoriesTx tx
  txs <- listAllTransactionsTx tx
  pure (accounts, groups, categories, txs)

-- | @GET \/reports@'s own combined snapshot (AUDIT-47): the active
-- locale ('Db.Settings.getUserSettingsTx') alongside 'loadReportsSnapshot',
-- read inside one 'Db.Tx.ReadTx' instead of two separate, unsynchronized
-- ones — "Api.*" itself must never import "Db.Tx" directly (Storage
-- Decoupling Level 1), so this lives here rather than in "Api.Reports".
loadReportsPageSnapshot :: DbConn -> IO (UserSettings, [Account], [CategoryGroup], [Category], [Transaction])
loadReportsPageSnapshot conn = withReadTx conn loadReportsPageSnapshotTx

-- | Like 'loadReportsPageSnapshot', scoped to an open 'Db.Tx.ReadTx'.
loadReportsPageSnapshotTx :: ReadTx -> IO (UserSettings, [Account], [CategoryGroup], [Category], [Transaction])
loadReportsPageSnapshotTx tx = do
  settings <- getUserSettingsTx tx
  (accounts, groups, categories, txs) <- loadReportsSnapshotTx tx
  pure (settings, accounts, groups, categories, txs)

-- | @POST \/transactions\/quick-add@'s own combined snapshot (AUDIT-47):
-- the account\/category choices and the active locale, read inside one
-- 'Db.Tx.ReadTx' instead of three separate, unsynchronized ones — same
-- "Api.*" never imports "Db.Tx" reasoning as 'loadReportsPageSnapshot'.
loadQuickAddSnapshot :: DbConn -> IO ([Account], [Category], UserSettings)
loadQuickAddSnapshot conn = withReadTx conn loadQuickAddSnapshotTx

-- | Like 'loadQuickAddSnapshot', scoped to an open 'Db.Tx.ReadTx'.
loadQuickAddSnapshotTx :: ReadTx -> IO ([Account], [Category], UserSettings)
loadQuickAddSnapshotTx tx = (,,) <$> listAccountsTx tx <*> listCategoriesTx tx <*> getUserSettingsTx tx

-- | "Copy Last Month" (Track UX Step UX-3), made atomic (AUDIT-39):
-- 'Api.Budget.copyPreviousHandler' used to read categories and
-- assignments via one unlocked pool checkout, fold
-- 'Domain.Budget.copyAssignmentsFromPreviousMonth' over them, then
-- write the result via 'Db.Assignment.setAssignmentsBatchIfActive'’s
-- own, separately-opened transaction. Both reads, the pure fold, and
-- the write now share one 'Db.Tx.withWriteTxE'. Returns the number of
-- categories copied into.
applyCopyPreviousMonth :: DbConn -> YearMonth -> CopyAssignmentMode -> IO (Either DomainError Int)
applyCopyPreviousMonth dbConn ym mode = withWriteTxE dbConn $ \tx -> do
  categories <- liftIO (listCategoriesTx (writeAsRead tx))
  assignments <- liftIO (listAllAssignmentsTx (writeAsRead tx))
  let toCopy = Map.toList (copyAssignmentsFromPreviousMonth mode ym categories assignments)
  setAssignmentsBatchIfActiveTx tx ym toCopy

-- | "Cover Overspent from Ready to Assign" (Track G Step G-3), made
-- atomic (AUDIT-39): the same read-plan-write race as
-- 'applyCopyPreviousMonth' used to exist here too — a concurrent
-- assignment landing between the read 'Domain.Budget.coverOverspentPlan'
-- was based on and the write that applied it could have driven Ready to
-- Assign negative. Returns the plan actually applied, so
-- 'Api.Budget.coverOverspentHandler' can still report
-- 'CoverOverspentPlan.uncovered' in its PRG flash message.
applyCoverOverspent :: DbConn -> YearMonth -> IO (Either DomainError CoverOverspentPlan)
applyCoverOverspent dbConn ym = withWriteTxE dbConn $ \tx -> do
  history <- liftIO (loadBudgetHistorySnapshotTx (writeAsRead tx) ym)
  let plan = coverOverspentPlan history.categories (budgetFor ym history.budgets)
  _ <- setAssignmentsBatchIfActiveTx tx ym (Map.toList plan.assignments)
  pure plan

-- | "Fund Underfunded Goals", made atomic (AUDIT-39) the same way as
-- 'applyCopyPreviousMonth'\/'applyCoverOverspent': goals, recurring
-- rules and the rollover history they're evaluated against are all
-- read off the same 'Db.Tx.WriteTx' the resulting batch is then written
-- on. Returns the number of categories funded.
applyFundUnderfunded :: DbConn -> YearMonth -> IO (Either DomainError Int)
applyFundUnderfunded dbConn ym = withWriteTxE dbConn $ \tx -> do
  history <- liftIO (loadBudgetHistorySnapshotTx (writeAsRead tx) ym)
  goals <- liftIO (loadCategoryGoalsTx (writeAsRead tx))
  rules <- liftIO (listRecurringRulesTx (writeAsRead tx))
  let viewedBudget = budgetFor ym history.budgets
      plan = fundUnderfundedGoals ym history.categories goals viewedBudget.categoryMonths rules
  setAssignmentsBatchIfActiveTx tx ym (Map.toList plan)

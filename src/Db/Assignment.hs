module Db.Assignment
  ( setAssignment
  , setAssignmentTx
  , setAssignmentIfActive
  , setAssignmentIfActiveTx
  , setAssignmentsBatchIfActive
  , setAssignmentsBatchIfActiveTx
  , requireActiveCategoryTx
  , moveAssignment
  , listAssignmentsForMonth
  , listAssignmentsForMonthTx
  , listAllAssignments
  , listAllAssignmentsTx
  ) where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Database.SQLite.Simple (FromRow (..), Only (Only), field)
import Db.Field (yearMonthField)
import Db.Handle (DbConn)
import Db.Sql (executeWrite, executeWriteMany, queryRead, queryRead_, sqlExecute, sqlQuery, sqlQuery_)
import Db.Tx (ReadTx, WriteTx, withWriteTxE, writeAsRead)
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget (..), MoveSource (..), planMoveMoney)
import Domain.Error (DomainError (ArchivedCategory, UnknownCategoryId))
import Domain.Types (CategoryId, Cents, PositiveCents, YearMonth, zeroCents)

-- | Plain row shape of the @assignments@ table (AUDIT-45: replaces an
-- orphan @FromRow Assignment@ instance with a private, non-orphan one
-- on this intermediate shape instead, matching every other @Db.*@
-- table module — 'Domain.Budget.Assignment' itself has no invariant a
-- row type would need to protect, so 'toAssignment' below is a plain
-- relabeling, not a re-validation).
data RawAssignmentRow = RawAssignmentRow CategoryId YearMonth Cents

instance FromRow RawAssignmentRow where
  fromRow = RawAssignmentRow <$> field <*> yearMonthField <*> field

toAssignment :: RawAssignmentRow -> Assignment
toAssignment (RawAssignmentRow cid ym amt) = Assignment cid ym amt

-- | "Upsert": sets (or overwrites) how much has been assigned to this
-- category this month — one row per (category, month), see the
-- UNIQUE constraint in the migration.
setAssignment :: DbConn -> CategoryId -> YearMonth -> Cents -> IO ()
setAssignment conn cid ym amount =
  sqlExecute
    conn
    "INSERT INTO assignments (year, month, category_id, amount) VALUES (?, ?, ?, ?) \
      \ON CONFLICT (year, month, category_id) DO UPDATE SET amount = excluded.amount"
    (ym.year, ym.month, cid, amount)

-- | Like 'setAssignment', inside a caller's own already-open
-- 'Db.Tx.WriteTx' (AUDIT-39) — for 'Db.Budget'’s atomic @\/budget@
-- batch writes.
setAssignmentTx :: WriteTx -> CategoryId -> YearMonth -> Cents -> IO ()
setAssignmentTx tx cid ym amount =
  executeWrite
    tx
    "INSERT INTO assignments (year, month, category_id, amount) VALUES (?, ?, ?, ?) \
      \ON CONFLICT (year, month, category_id) DO UPDATE SET amount = excluded.amount"
    (ym.year, ym.month, cid, amount)

-- | Rejects a target category that doesn't exist at all
-- ('Domain.Error.UnknownCategoryId', AUDIT-39 — distinct from
-- "exists but archived") or that's already archived
-- ('Domain.Error.ArchivedCategory') — shared by 'setAssignmentIfActive',
-- 'Db.Assignment.setAssignmentsBatchIfActive' and 'moveAssignment'. Always runs
-- inside the caller's own 'Db.Tx.withImmediateTransactionE' (AUDIT-22) so a
-- concurrent archive can never land in the gap between this check and
-- whatever write follows it.
-- | Rejects a target category that doesn't exist at all
-- ('Domain.Error.UnknownCategoryId', AUDIT-39 — distinct from "exists
-- but archived") or that's already archived ('Domain.Error.ArchivedCategory')
-- — the 'Db.Tx.WriteTx'-scoped core shared by 'setAssignmentIfActiveTx',
-- 'setAssignmentsBatchIfActiveTx' and (via 'Db.Sql.requireActiveCategory')
-- 'moveAssignment'. One @SELECT archived_at IS NULL@ (AUDIT-45:
-- this used to be two separate queries — an existence check, then
-- 'Db.Sql.isActiveCategory' — for exactly this one row).
requireActiveCategoryTx :: WriteTx -> CategoryId -> ExceptT DomainError IO ()
requireActiveCategoryTx tx cid = do
  rows <- liftIO (queryRead (writeAsRead tx) "SELECT archived_at IS NULL FROM categories WHERE id = ?" (Only cid))
  case rows :: [Only Bool] of
    [] -> throwError (UnknownCategoryId cid)
    [Only True] -> pure ()
    _ -> throwError ArchivedCategory

-- | Like 'setAssignment', but atomically (AUDIT-22) rejects assigning
-- to a category that doesn't exist, or that's already archived —
-- 'Api.Budget.assignHandler' used to check this against its own
-- already-fetched category list, then write via plain 'setAssignment',
-- as two separate, unlocked pool checkouts — leaving a window for a
-- concurrent archive of that category to land in between them.
setAssignmentIfActive :: DbConn -> CategoryId -> YearMonth -> Cents -> IO (Either DomainError ())
setAssignmentIfActive dbConn cid ym amount =
  withWriteTxE dbConn (\tx -> setAssignmentIfActiveTx tx cid ym amount)

-- | 'setAssignmentIfActive'’s body, inside a caller's own already-open
-- 'Db.Tx.WriteTx' (AUDIT-39) — for 'Db.Budget'’s atomic batch writes.
setAssignmentIfActiveTx :: WriteTx -> CategoryId -> YearMonth -> Cents -> ExceptT DomainError IO ()
setAssignmentIfActiveTx tx cid ym amount = do
  requireActiveCategoryTx tx cid
  liftIO (setAssignmentTx tx cid ym amount)

-- | The batch form of 'setAssignmentIfActive' (Track UX Step UX-3's
-- payday allocation loop — "Copy Last Month"\/"Fund Recurring" both
-- write several @(category, amount)@ pairs in one click): every target
-- 'CategoryId' is checked to exist and be unarchived *before* any row
-- is written, all inside one transaction, so a batch that includes
-- even one bad id writes nothing at all rather than silently applying
-- a partial subset. Returns the number of rows upserted on success.
setAssignmentsBatchIfActive :: DbConn -> YearMonth -> [(CategoryId, Cents)] -> IO (Either DomainError Int)
setAssignmentsBatchIfActive dbConn ym assignmentsBatch =
  withWriteTxE dbConn (\tx -> setAssignmentsBatchIfActiveTx tx ym assignmentsBatch)

-- | 'Db.Assignment.setAssignmentsBatchIfActive'’s body, inside a caller's own
-- already-open 'Db.Tx.WriteTx' (AUDIT-39) — for 'Db.Budget'’s atomic
-- @applyCopyPreviousMonth@\/@applyCoverOverspent@\/@applyFundUnderfunded@,
-- which must run their own read-plan-write cycle, including this
-- write, as a single lock instead of a separate read followed by this
-- write's own, separately-opened transaction.
setAssignmentsBatchIfActiveTx :: WriteTx -> YearMonth -> [(CategoryId, Cents)] -> ExceptT DomainError IO Int
setAssignmentsBatchIfActiveTx tx ym assignmentsBatch = do
  mapM_ (requireActiveCategoryTx tx . fst) assignmentsBatch
  liftIO $
    unless
      (null assignmentsBatch)
      ( executeWriteMany
          tx
          "INSERT INTO assignments (year, month, category_id, amount) VALUES (?, ?, ?, ?) \
            \ON CONFLICT (year, month, category_id) DO UPDATE SET amount = excluded.amount"
          [(ym.year, ym.month, cid, amount) | (cid, amount) <- assignmentsBatch]
      )
  pure (length assignmentsBatch)

-- | "Cover from another category" \/ "Move to category" (Track UX
-- Step UX-4): checks @targetCid@ (and, for 'MoveFromCategory', the
-- source category too) exist and are unarchived, then writes
-- 'Domain.Budget.planMoveMoney'’s plan — both in one
-- 'Db.Tx.withImmediateTransactionE', so a concurrent archive of either
-- category can never land in the gap between checking and writing.
-- Builds its own minimal 'MonthlyBudget' (just the two categories' own
-- current @ym@ assignment rows, read directly — no accounts\/
-- transactions\/rollover fold needed, since 'planMoveMoney' only ever
-- reads a 'CategoryMonth'’s @assigned@ field) purely so the atomic
-- write can reuse that same pure plan instead of duplicating its
-- arithmetic here.
moveAssignment :: DbConn -> YearMonth -> MoveSource -> CategoryId -> PositiveCents -> IO (Either DomainError ())
moveAssignment dbConn ym source targetCid amt = withWriteTxE dbConn $ \tx -> do
  requireActiveCategoryTx tx targetCid
  case source of
    MoveFromCategory srcCid -> requireActiveCategoryTx tx srcCid
    MoveFromReadyToAssign -> pure ()
  assignments <- liftIO (listAssignmentsForMonthTx (writeAsRead tx) ym)
  let relevantCids = targetCid : [srcCid | MoveFromCategory srcCid <- [source]]
      assignedIn cid = mconcat [a.amount | a <- assignments, a.categoryId == cid]
      -- Record syntax now that this module enables @DuplicateRecordFields@
      -- (UX4-06): 'CategoryMonth' and 'MonthlyBudget' both have a
      -- @month@ field, which used to force positional construction here.
      miniBudget =
        MonthlyBudget
          { month = ym
          , categoryMonths =
              [CategoryMonth {categoryId = cid, month = ym, carriedIn = zeroCents, assigned = assignedIn cid, activity = zeroCents} | cid <- relevantCids]
          , readyToAssign = zeroCents
          }
  case planMoveMoney source targetCid amt miniBudget of
    Left err -> throwError err
    Right plan -> liftIO (mapM_ (\(cid, newAmt) -> setAssignmentTx tx cid ym newAmt) plan)

listAssignmentsForMonth :: DbConn -> YearMonth -> IO [Assignment]
listAssignmentsForMonth dbConn ym =
  map toAssignment
    <$> sqlQuery
      dbConn
      "SELECT category_id, year, month, amount FROM assignments WHERE year = ? AND month = ?"
      (ym.year, ym.month)

-- | Like 'listAssignmentsForMonth', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1) — for 'moveAssignment'’s own check, which already
-- holds one (via 'Db.Tx.writeAsRead').
listAssignmentsForMonthTx :: ReadTx -> YearMonth -> IO [Assignment]
listAssignmentsForMonthTx tx ym =
  map toAssignment
    <$> queryRead
      tx
      "SELECT category_id, year, month, amount FROM assignments WHERE year = ? AND month = ?"
      (ym.year, ym.month)

-- | Every assignment ever made, across all months — unlike
-- 'listAssignmentsForMonth', deliberately not restricted to one month.
-- Needed to fold the multi-month rollover
-- ('Domain.Budget.rolloverMonthsWith', DECISIONS.md §8 H-5).
listAllAssignments :: DbConn -> IO [Assignment]
listAllAssignments conn = map toAssignment <$> sqlQuery_ conn "SELECT category_id, year, month, amount FROM assignments"

-- | Like 'listAllAssignments', but for a caller
-- ('Db.Forecast.loadForecastSnapshot', TF1-02) that already holds an
-- open 'Db.Tx.ReadTx' and needs this read on that *exact* snapshot, not a
-- fresh unsnapshotted one — the same reasoning as
-- 'Db.Recurring.listRecurringRulesTx'.
listAllAssignmentsTx :: ReadTx -> IO [Assignment]
listAllAssignmentsTx tx = map toAssignment <$> queryRead_ tx "SELECT category_id, year, month, amount FROM assignments"

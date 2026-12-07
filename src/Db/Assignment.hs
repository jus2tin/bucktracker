-- | 'FromRow' here is an unavoidable orphan — see 'Db.Account''s
-- pragma note; 'Domain.Budget.Assignment' is a plain, already-public
-- record with no invariant a row type would need to protect.
{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Assignment
  ( setAssignment
  , setAssignmentIfActive
  , setAssignmentsBatchIfActive
  , moveAssignment
  , listAssignmentsForMonth
  , listAllAssignments
  , listAllAssignmentsTx
  ) where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Database.SQLite.Simple (Connection, FromRow (..), execute, executeMany, field, query, query_)
import Db.Field (yearMonthField)
import Db.Handle (DbConn, unwrapDbConn)
import qualified Db.Sql as Sql
import Db.Tx (ReadTx, readTxConn, withImmediateTransactionE)
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget (..), MoveSource (..), planMoveMoney)
import Domain.Error (DomainError)
import Domain.Types (CategoryId, Cents, PositiveCents, YearMonth, zeroCents)

instance FromRow Assignment where
  fromRow = Assignment <$> field <*> yearMonthField <*> field

-- | "Upsert": sets (or overwrites) how much has been assigned to this
-- category this month — one row per (category, month), see the
-- UNIQUE constraint in the migration.
setAssignment :: DbConn -> CategoryId -> YearMonth -> Cents -> IO ()
setAssignment dbConn cid ym amount =
  execute
    (unwrapDbConn dbConn)
    "INSERT INTO assignments (category_id, year, month, amount) VALUES (?, ?, ?, ?) \
      \ON CONFLICT (category_id, year, month) DO UPDATE SET amount = excluded.amount"
    (cid, ym.year, ym.month, amount)

-- | Rejects a target category that doesn't exist, or that's already
-- archived (both as 'Domain.Error.ArchivedCategory') — shared by
-- 'setAssignmentIfActive', 'setAssignmentsBatchIfActive' and
-- 'moveAssignment'. A thin 'DbConn' wrapper (MOD-2) around the one
-- @Db.*@-wide copy of this check, 'Db.Sql.requireActiveCategory'
-- (previously three independent copies of the same @SELECT@, across
-- this module, "Db.Transaction.Write" and "Db.Recurring"). Always runs
-- inside the caller's own 'withImmediateTransactionE' (AUDIT-22) so a
-- concurrent archive can never land in the gap between this check and
-- whatever write follows it.
requireActiveCategory :: DbConn -> CategoryId -> ExceptT DomainError IO ()
requireActiveCategory dbConn = Sql.requireActiveCategory (unwrapDbConn dbConn)

-- | Like 'setAssignment', but atomically (AUDIT-22) rejects assigning
-- to a category that doesn't exist, or that's already archived —
-- 'Api.Budget.assignHandler' used to check this against its own
-- already-fetched category list, then write via plain 'setAssignment',
-- as two separate, unlocked pool checkouts — leaving a window for a
-- concurrent archive of that category to land in between them.
setAssignmentIfActive :: DbConn -> CategoryId -> YearMonth -> Cents -> IO (Either DomainError ())
setAssignmentIfActive dbConn cid ym amount = withImmediateTransactionE (unwrapDbConn dbConn) $ do
  requireActiveCategory dbConn cid
  liftIO (setAssignment dbConn cid ym amount)

-- | The batch form of 'setAssignmentIfActive' (Track UX Step UX-3's
-- payday allocation loop — "Copy Last Month"\/"Fund Recurring" both
-- write several @(category, amount)@ pairs in one click): every target
-- 'CategoryId' is checked to exist and be unarchived *before* any row
-- is written, all inside one 'withImmediateTransactionE', so a batch
-- that includes even one bad id writes nothing at all rather than
-- silently applying a partial subset. Returns the number of rows
-- upserted on success.
setAssignmentsBatchIfActive :: DbConn -> YearMonth -> [(CategoryId, Cents)] -> IO (Either DomainError Int)
setAssignmentsBatchIfActive dbConn ym assignmentsBatch = withImmediateTransactionE conn $ do
  mapM_ (requireActiveCategory dbConn . fst) assignmentsBatch
  liftIO $
    unless
      (null assignmentsBatch)
      ( executeMany
          conn
          "INSERT INTO assignments (category_id, year, month, amount) VALUES (?, ?, ?, ?) \
            \ON CONFLICT (category_id, year, month) DO UPDATE SET amount = excluded.amount"
          [(cid, ym.year, ym.month, amount) | (cid, amount) <- assignmentsBatch]
      )
  pure (length assignmentsBatch)
  where
    conn = unwrapDbConn dbConn

-- | "Cover from another category" \/ "Move to category" (Track UX
-- Step UX-4): checks @targetCid@ (and, for 'MoveFromCategory', the
-- source category too) exist and are unarchived, then writes
-- 'Domain.Budget.planMoveMoney''s plan — both in one
-- 'withImmediateTransactionE', so a concurrent archive of either
-- category can never land in the gap between checking and writing.
-- Builds its own minimal 'MonthlyBudget' (just the two categories' own
-- current @ym@ assignment rows, read directly — no accounts\/
-- transactions\/rollover fold needed, since 'planMoveMoney' only ever
-- reads a 'CategoryMonth''s @assigned@ field) purely so the atomic
-- write can reuse that same pure plan instead of duplicating its
-- arithmetic here.
moveAssignment :: DbConn -> YearMonth -> MoveSource -> CategoryId -> PositiveCents -> IO (Either DomainError ())
moveAssignment dbConn ym source targetCid amt = withImmediateTransactionE (unwrapDbConn dbConn) $ do
  requireActiveCategory dbConn targetCid
  case source of
    MoveFromCategory srcCid -> requireActiveCategory dbConn srcCid
    MoveFromReadyToAssign -> pure ()
  assignments <- liftIO (listAssignmentsForMonth dbConn ym)
  let relevantCids = targetCid : [srcCid | MoveFromCategory srcCid <- [source]]
      assignedIn cid = mconcat [a.amount | a <- assignments, a.categoryId == cid]
      -- Record syntax now that this module enables 'DuplicateRecordFields'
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
    Right plan -> liftIO (mapM_ (\(cid, newAmt) -> setAssignment dbConn cid ym newAmt) plan)

listAssignmentsForMonth :: DbConn -> YearMonth -> IO [Assignment]
listAssignmentsForMonth dbConn ym =
  query
    (unwrapDbConn dbConn)
    "SELECT category_id, year, month, amount FROM assignments WHERE year = ? AND month = ?"
    (ym.year, ym.month)

-- | Every assignment ever made, across all months — unlike
-- 'listAssignmentsForMonth', deliberately not restricted to one month.
-- Needed to fold the multi-month rollover
-- ('Domain.Budget.rolloverMonths', DECISIONS.md §8 H-5).
listAllAssignments :: DbConn -> IO [Assignment]
listAllAssignments dbConn = listAllAssignmentsConn (unwrapDbConn dbConn)

-- | Like 'listAllAssignments', but for a caller
-- ('Db.Forecast.loadForecastSnapshot', TF1-02) that already holds an
-- open 'ReadTx' and needs this read on that *exact* snapshot, not a
-- fresh unsnapshotted one — the same reasoning as
-- 'Db.Recurring.listRecurringRulesTx'.
listAllAssignmentsTx :: ReadTx -> IO [Assignment]
listAllAssignmentsTx tx = listAllAssignmentsConn (readTxConn tx)

listAllAssignmentsConn :: Connection -> IO [Assignment]
listAllAssignmentsConn conn = query_ conn "SELECT category_id, year, month, amount FROM assignments"

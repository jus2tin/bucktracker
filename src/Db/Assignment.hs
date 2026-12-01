-- | 'FromRow' here is an unavoidable orphan — see 'Db.Account''s
-- pragma note; 'Domain.Budget.Assignment' is a plain, already-public
-- record with no invariant a row type would need to protect.
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Assignment
  ( setAssignment
  , setAssignmentIfActive
  , listAssignmentsForMonth
  , listAllAssignments
  ) where

import Control.Monad (when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (isJust)
import Data.Text (Text)
import Database.SQLite.Simple (Connection, FromRow (..), Only (Only), execute, field, query, query_)
import Db.Field (yearMonthField)
import Db.Tx (withImmediateTransactionE)
import Domain.Budget (Assignment (Assignment))
import Domain.Error (DomainError (ArchivedCategory))
import Domain.Types (CategoryId, Cents, YearMonth)

instance FromRow Assignment where
  fromRow = Assignment <$> field <*> yearMonthField <*> field

-- | "Upsert": sets (or overwrites) how much has been assigned to this
-- category this month — one row per (category, month), see the
-- UNIQUE constraint in the migration.
setAssignment :: Connection -> CategoryId -> YearMonth -> Cents -> IO ()
setAssignment conn cid ym amount =
  execute
    conn
    ( "INSERT INTO assignments (category_id, year, month, amount) VALUES (?, ?, ?, ?) \
      \ON CONFLICT (category_id, year, month) DO UPDATE SET amount = excluded.amount"
    )
    (cid, ym.year, ym.month, amount)

-- | Like 'setAssignment', but atomically (AUDIT-22) rejects assigning
-- to a category that doesn't exist, or that's already archived (both
-- as 'Domain.Error.ArchivedCategory' — mirrors 'Domain.Error.ArchivedCategoryGroup'
-- \/'Domain.Error.ArchivedTargetCategory' conflating "missing" and
-- "archived" the same way): 'Api.Budget.assignHandler' used to check
-- this against its own already-fetched category list, then write via
-- plain 'setAssignment', as two separate, unlocked pool checkouts —
-- leaving a window for a concurrent archive of that category to land
-- in between them. Checks @categories.archived_at@ directly (the same
-- lightweight @SELECT ... WHERE id = ?@ idiom as
-- 'Db.Recurring.isActiveCategory', AUDIT-31) rather than importing
-- "Db.Category": that would need "Db.Category" to re-export
-- 'Db.Category.listCategoriesInGroup'-style helpers for no benefit
-- over one scoped column lookup.
setAssignmentIfActive :: Connection -> CategoryId -> YearMonth -> Cents -> IO (Either DomainError ())
setAssignmentIfActive conn cid ym amount = withImmediateTransactionE conn $ do
  rows <- liftIO (query conn "SELECT archived_at FROM categories WHERE id = ?" (Only cid) :: IO [Only (Maybe Text)])
  case rows of
    [] -> throwError ArchivedCategory
    (Only archivedAt : _) -> do
      when (isJust archivedAt) (throwError ArchivedCategory)
      liftIO (setAssignment conn cid ym amount)

listAssignmentsForMonth :: Connection -> YearMonth -> IO [Assignment]
listAssignmentsForMonth conn ym =
  query
    conn
    "SELECT category_id, year, month, amount FROM assignments WHERE year = ? AND month = ?"
    (ym.year, ym.month)

-- | Every assignment ever made, across all months — unlike
-- 'listAssignmentsForMonth', deliberately not restricted to one month.
-- Needed to fold the multi-month rollover
-- ('Domain.Budget.rolloverMonths', DECISIONS.md §8 H-5).
listAllAssignments :: Connection -> IO [Assignment]
listAllAssignments conn =
  query_ conn "SELECT category_id, year, month, amount FROM assignments"

-- | 'FromRow' here is an unavoidable orphan — see 'Db.Account''s
-- pragma note; 'Domain.Budget.Assignment' is a plain, already-public
-- record with no invariant a row type would need to protect.
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Assignment
  ( setAssignment
  , listAssignmentsForMonth
  , listAllAssignments
  ) where

import Database.SQLite.Simple (Connection, FromRow (..), execute, field, query, query_)
import Db.Field (yearMonthField)
import Domain.Budget (Assignment (Assignment))
import Domain.Types (CategoryId, Cents, YearMonth, ymMonth, ymYear)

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
    (cid, ymYear ym, ymMonth ym, amount)

listAssignmentsForMonth :: Connection -> YearMonth -> IO [Assignment]
listAssignmentsForMonth conn ym =
  query
    conn
    "SELECT category_id, year, month, amount FROM assignments WHERE year = ? AND month = ?"
    (ymYear ym, ymMonth ym)

-- | Every assignment ever made, across all months — unlike
-- 'listAssignmentsForMonth', deliberately not restricted to one month.
-- Needed to fold the multi-month rollover
-- ('Domain.Budget.rolloverMonths', DECISIONS.md §8 H-5).
listAllAssignments :: Connection -> IO [Assignment]
listAllAssignments conn =
  query_ conn "SELECT category_id, year, month, amount FROM assignments"

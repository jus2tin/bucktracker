-- | Opaque handles that stand in for @sqlite-simple@'s @Connection@\/
-- 'Pool' @Connection@ at an application's own API boundary: the
-- application threads a 'DbPool'\/'DbConn' it got from here through to
-- its own storage layer, never importing @Database.SQLite.Simple@
-- directly at that boundary.
--
-- A 'DbConn' carries the SQL trace threshold throughout, down to the
-- transaction tokens of "Database.SQLite.TxCap.Tx": passing a bare
-- @Connection@ around instead is exactly how a statement loses it.
-- 'unwrapDbConn' is therefore left to "Database.SQLite.TxCap.Exec"
-- (which runs the statements) and to the two places that need SQLite's
-- own C-level handle ("Database.SQLite.TxCap.Backup",
-- "Database.SQLite.TxCap.Migrations"). 'tracedDbConn' is for
-- "Database.SQLite.TxCap.Pool", which opens the raw connections;
-- 'wrapDbConn' is its threshold-less form.
module Database.SQLite.TxCap.Handle
  ( DbPool
  , DbConn
  , wrapDbPool
  , wrapDbConn
  , tracedDbConn
  , unwrapDbConn
  , withDbConn
  , dbConnSqlTraceMs
  ) where

import Data.Pool (Pool, withResource)
import Database.SQLite.Simple (Connection)

-- | Opaque: a 'DbPool' carries no @Connection@-shaped API of its own —
-- the only way to use one is 'withDbConn'. The 'Maybe' 'Int' is the
-- configured SQL trace threshold, set once at 'wrapDbPool' and handed
-- down to every 'DbConn' this pool borrows out via 'withDbConn' — see
-- 'dbConnSqlTraceMs'.
data DbPool = DbPool (Maybe Int) (Pool Connection)

-- | Opaque: see the module header. Never pattern-matched outside this
-- module; 'unwrapDbConn' is the sole escape hatch.
data DbConn = DbConn (Maybe Int) Connection

wrapDbPool :: Maybe Int -> Pool Connection -> DbPool
wrapDbPool = DbPool

-- | A connection whose statements are never traced: test fixtures, and
-- the staging copy a backup opens only to verify it.
wrapDbConn :: Connection -> DbConn
wrapDbConn = tracedDbConn Nothing

-- | A freshly opened connection plus the SQL trace threshold everything
-- run on it must honour. Takes the threshold explicitly so that a
-- caller that does know it can't forget to pass it.
tracedDbConn :: Maybe Int -> Connection -> DbConn
tracedDbConn = DbConn

unwrapDbConn :: DbConn -> Connection
unwrapDbConn (DbConn _ conn) = conn

-- | The SQL trace threshold this 'DbConn' was borrowed with, read by
-- "Database.SQLite.TxCap.Exec" for every statement it runs.
dbConnSqlTraceMs :: DbConn -> Maybe Int
dbConnSqlTraceMs (DbConn traceMs _) = traceMs

-- | Borrows a pooled connection for the duration of @action@, handing it
-- back wrapped — the 'DbPool' equivalent of
-- 'Database.SQLite.TxCap.Pool.withConnection'.
withDbConn :: DbPool -> (DbConn -> IO a) -> IO a
withDbConn (DbPool traceMs pool) action = withResource pool (action . DbConn traceMs)

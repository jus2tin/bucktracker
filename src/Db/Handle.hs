-- | Opaque handles that stand in for @sqlite-simple@'s 'Connection'\/
-- 'Pool' 'Connection' at the @Api.*@ boundary (Storage Decoupling Level
-- 1): @Api.*@ never imports @Database.SQLite.Simple@ at all, only ever
-- threading a 'DbPool'\/'DbConn' it got from here through to @Db.*@.
--
-- @Db.*@ itself works with a 'DbConn' throughout too (AUDIT-43), down to
-- the transaction tokens of "Db.Tx": a 'DbConn' carries the SQL trace
-- threshold, and passing a bare 'Connection' around is exactly how most
-- statements used to lose it. 'unwrapDbConn' is therefore left to
-- "Db.Exec" (which runs the statements) and to the two places that need
-- SQLite's own C-level handle ("Db.Backup", "Db.Migrations") — never
-- imported by @Api.*@ (that import boundary is what keeps this
-- decoupling real instead of cosmetic; Level 2's @LedgerStore@ is what
-- finally lets a backend swap in something that isn't SQLite at all).
-- 'tracedDbConn' is for "Db.Pool", which opens the raw connections;
-- 'wrapDbConn' is its threshold-less form.
module Db.Handle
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

-- | Opaque: a 'DbPool' carries no 'Connection'-shaped API of its own —
-- the only way to use one is 'withDbConn'. The 'Maybe' 'Int' is the
-- configured @BUCKTRACKER_SQL_TRACE_MS@ threshold (profiling-and-
-- benchmarks spec §2.3), set once at 'wrapDbPool' and handed down to
-- every 'DbConn' this pool borrows out via 'withDbConn' — see
-- 'dbConnSqlTraceMs'.
data DbPool = DbPool (Maybe Int) (Pool Connection)

-- | Opaque: see the module header. Never pattern-matched outside this
-- module; 'unwrapDbConn' is the sole, @Db.*@-internal escape hatch.
data DbConn = DbConn (Maybe Int) Connection

wrapDbPool :: Maybe Int -> Pool Connection -> DbPool
wrapDbPool = DbPool

-- | A connection whose statements are never traced: test fixtures, and
-- the staging copy a backup opens only to verify it.
wrapDbConn :: Connection -> DbConn
wrapDbConn = tracedDbConn Nothing

-- | A freshly opened connection plus the @BUCKTRACKER_SQL_TRACE_MS@
-- threshold everything run on it must honour. Takes the threshold
-- explicitly so that a caller that does know it can't forget to pass it.
tracedDbConn :: Maybe Int -> Connection -> DbConn
tracedDbConn = DbConn

unwrapDbConn :: DbConn -> Connection
unwrapDbConn (DbConn _ conn) = conn

-- | The @BUCKTRACKER_SQL_TRACE_MS@ threshold this 'DbConn' was borrowed
-- with, read by "Db.Exec" for every statement it runs.
dbConnSqlTraceMs :: DbConn -> Maybe Int
dbConnSqlTraceMs (DbConn traceMs _) = traceMs

-- | Borrows a pooled connection for the duration of @action@, handing it
-- back wrapped — the 'DbPool' equivalent of 'Db.Pool.withConnection'.
withDbConn :: DbPool -> (DbConn -> IO a) -> IO a
withDbConn (DbPool traceMs pool) action = withResource pool (action . DbConn traceMs)

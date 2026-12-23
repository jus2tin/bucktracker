-- | Connection pool around SQLite (see DECISIONS.md §7).
--
-- Every other @Db.*@ module works with a single 'DbConn', never with
-- the 'Pool' itself — that keeps repository functions and tests
-- pool-independent (a test just opens its own @:memory:@ connection
-- and calls 'Db.Migrations.runMigrations' + the repository functions
-- directly, no pool needed). The pool is purely infrastructure for the
-- (later) Api layer: each request borrows one @Connection@, uses it, and
-- returns it.
--
-- A thin, Bucktracker-specific facade: the real, domain-agnostic pool
-- (parameterized over a 'Database.SQLite.TxCap.Pool.PoolConfig') lives
-- in @libs/sqlite-tx-cap@'s "Database.SQLite.TxCap.Pool"; this module
-- only supplies Bucktracker's own migrations directory and
-- @logPrefix = "bucktracker"@ (preserving the exact
-- @"bucktracker: SQL trace enabled (statements >= Nms)"@ stderr line).
module Db.Pool
  ( Pool
  , createPool
  , withConnection
  , closePool
  , MaintenanceOpenError (..)
  , MaintenanceMode (..)
  , openExistingForMaintenance
  , PreMigrationBackupFailed (..)

    -- * Pool-level read\/write capability tokens (AUDIT-47)
  , withReadTx
  , withWriteTx
  , withWriteTxE
  , writeAsRead
  ) where

import Data.Pool (Pool)
import Database.SQLite.Simple (Connection)
import Database.SQLite.TxCap.Pool
  ( MaintenanceMode (..)
  , MaintenanceOpenError (..)
  , PoolConfig (..)
  , PreMigrationBackupFailed (..)
  , closePool
  , createPoolWith
  , defaultPoolConfigFor
  , openExistingForMaintenance
  , withConnection
  , withReadTx
  , withWriteTx
  , withWriteTxE
  , writeAsRead
  )
import Paths_bucktracker (getDataDir)
import System.FilePath ((</>))

-- | Builds the pool for the given SQLite file and runs the migrations
-- once before handing the pool back (Track B §1.2). Max 4 connections,
-- 60 second idle timeout — see
-- 'Database.SQLite.TxCap.Pool.createPoolWith' for the rest of this
-- behaviour (pre-migration auto-backup, pragma setup, directory
-- creation).
--
-- @sqlTraceMs@ is the opt-in @BUCKTRACKER_SQL_TRACE_MS@ threshold
-- (profiling-and-benchmarks spec §2.3) — this is the one place that
-- decides it's enabled at all, and it applies to this function's own
-- setup and migration statements as well; the caller is responsible for
-- also threading it into 'Db.Handle.wrapDbPool' so borrowed connections
-- honour it too.
createPool :: FilePath -> Maybe Int -> IO (Pool Connection)
createPool dbPath sqlTraceMs = do
  migrationsDir <- (</> "migrations") <$> getDataDir
  createPoolWith (defaultPoolConfigFor dbPath migrationsDir) {sqlTraceMs = sqlTraceMs, logPrefix = "bucktracker"}

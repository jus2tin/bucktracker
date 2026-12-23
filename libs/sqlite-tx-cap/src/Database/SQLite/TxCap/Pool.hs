-- | Connection pool around SQLite.
--
-- A repository module works with a single 'DbConn', never with the
-- 'Pool' itself — that keeps it pool-independent (a test just opens
-- its own @:memory:@ connection and calls
-- 'Database.SQLite.TxCap.Migrations.runMigrationsFrom' + its own
-- repository functions directly, no pool needed). The pool is purely
-- infrastructure for an application's own request-handling layer: each
-- request borrows one @Connection@, uses it, and returns it.
module Database.SQLite.TxCap.Pool
  ( Pool
  , PoolConfig (..)
  , defaultPoolConfigFor
  , createPoolWith
  , withConnection
  , closePool
  , PreMigrationBackupFailed (..)
  , MaintenanceOpenError (..)
  , MaintenanceMode (..)
  , openExistingForMaintenance

    -- * Pool-level read\/write capability tokens
  , withReadTx
  , withWriteTx
  , withWriteTxE
  , writeAsRead
  ) where

import Control.Exception (Exception, bracket, bracketOnError, onException, throwIO)
import Control.Exception.Safe (tryAny)
import Control.Monad (when)
import Control.Monad.Except (ExceptT)
import Data.Pool (Pool, defaultPoolConfig, destroyAllResources, newPool, setNumStripes, withResource)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Connection, Only, close, open)
import Database.SQLite.TxCap.Backup (BackupError, createTimestampedBackup, onlineStepPages, onlineYieldMicros)
import Database.SQLite.TxCap.Exec (sqlExecute_, sqlQuery_)
import Database.SQLite.TxCap.Handle (DbConn, DbPool, tracedDbConn, withDbConn, wrapDbConn)
import Database.SQLite.TxCap.Migrations (hasPendingUpgradeIn, runMigrationsFrom)
import qualified Database.SQLite.TxCap.Tx as Tx
import Database.SQLite.TxCap.Tx (ReadTx, WriteTx)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn, stderr)

-- | Everything 'createPoolWith' needs to open and prepare a pool —
-- deliberately a plain record (no invariant to guard): @dbPath@ is the
-- SQLite file (or @:memory:@); @migrationsDir@ is where
-- 'Database.SQLite.TxCap.Migrations.runMigrationsFrom' looks for
-- numbered @.sql@ files; @sqlTraceMs@ is the opt-in slow-query
-- threshold; @logPrefix@ names the application in the one stderr line
-- 'createPoolWith' prints when tracing is on; @maxConnections@ bounds
-- the pool (SQLite is single-writer regardless of pool size, so a
-- larger pool only buys more concurrent *readers* in WAL mode);
-- @preMigrationBackupKeep@ is how many pre-migration snapshots to keep.
data PoolConfig = PoolConfig
  { dbPath :: FilePath
  , migrationsDir :: FilePath
  , sqlTraceMs :: Maybe Int
  , logPrefix :: Text
  , maxConnections :: Int
  , preMigrationBackupKeep :: Int
  }

-- | A sane default for @dbPath@\/@migrationsDir@: no SQL tracing, a
-- generic @"sqlite-tx-cap"@ log prefix, 4 pooled connections, and 10
-- kept pre-migration backups. Override whichever fields an application
-- needs via record update.
defaultPoolConfigFor :: FilePath -> FilePath -> PoolConfig
defaultPoolConfigFor configDbPath configMigrationsDir =
  PoolConfig
    { dbPath = configDbPath
    , migrationsDir = configMigrationsDir
    , sqlTraceMs = Nothing
    , logPrefix = "sqlite-tx-cap"
    , maxConnections = 4
    , preMigrationBackupKeep = 10
    }

-- | Builds the pool and runs the migrations once before handing the
-- pool back. 60 second idle timeout.
--
-- First creates the parent directory of @cfg.dbPath@ if it doesn't
-- exist yet — otherwise SQLite's @open@ fails with @ErrorCan'tOpen@
-- before a file can even exist. @createDirectoryIfMissing True@ is
-- idempotent and also works for @:memory:@ (@takeDirectory ":memory:"
-- == "."@, which always exists).
--
-- @journal_mode = WAL@ is set exactly once here, on a single borrowed
-- connection, rather than on every connection @openConfigured@ opens:
-- it's persisted in the database file's own header, not per-connection
-- state, so repeating it on each new pooled connection only risked a
-- @PRAGMA journal_mode = WAL@ racing a concurrent writer before
-- @busy_timeout@ was even set on that connection. If anything after
-- the pool exists throws, 'closePool' still runs, so a connection
-- opened here is never leaked.
--
-- Pinned to a single stripe ('setNumStripes' (Just 1)): @resource-pool@
-- otherwise stripes by @getNumCapabilities@, and refuses to create a
-- pool with fewer resources than stripes — on any machine with more
-- cores than @cfg.maxConnections@ that would make pool creation itself
-- fail outright. SQLite is single-writer regardless, so there's no
-- concurrency benefit to striping here to lose.
createPoolWith :: PoolConfig -> IO (Pool Connection)
createPoolWith cfg = do
  maybe (pure ()) (announceSqlTrace cfg.logPrefix) cfg.sqlTraceMs
  createDirectoryIfMissing True (takeDirectory cfg.dbPath)
  pool <- newPool (setNumStripes (Just 1) (defaultPoolConfig (openConfigured cfg.sqlTraceMs cfg.dbPath) close 60 cfg.maxConnections))
  withResource pool (setUpOnce . tracedDbConn cfg.sqlTraceMs) `onException` closePool pool
  pure pool
  where
    announceSqlTrace prefix ms = hPutStrLn stderr (Text.unpack prefix <> ": SQL trace enabled (statements >= " <> show ms <> "ms)")
    setUpOnce conn = do
      _ <- sqlQuery_ conn "PRAGMA journal_mode = WAL" :: IO [Only Text]
      sqlExecute_ conn "PRAGMA wal_autocheckpoint = 1000"
      when (cfg.dbPath /= ":memory:") $ do
        pending <- hasPendingUpgradeIn cfg.migrationsDir conn
        when pending $ do
          backupResult <- createTimestampedBackup conn onlineStepPages onlineYieldMicros cfg.dbPath "pre-migration" cfg.preMigrationBackupKeep
          either (throwIO . PreMigrationBackupFailed) (const (pure ())) backupResult
      runMigrationsFrom cfg.migrationsDir conn

-- | Thrown from 'createPoolWith' when the pre-migration auto-backup
-- itself fails: a failing backup must abort the schema upgrade
-- outright, before 'Database.SQLite.TxCap.Migrations.runMigrationsFrom'
-- touches user data, rather than silently upgrading with no safety
-- net.
newtype PreMigrationBackupFailed = PreMigrationBackupFailed BackupError
  deriving stock (Show)

instance Exception PreMigrationBackupFailed

-- | Every pooled connection gets the same pragma sequence, in this
-- exact order: @busy_timeout@ MUST be set first — it's what makes
-- SQLite *wait* (instead of failing immediately with @SQLITE_BUSY@) if
-- this connection's very first statement finds the writer connection
-- mid-transaction. Wrapped in 'bracketOnError' so a failure partway
-- through this setup (an unlikely but not impossible @PRAGMA@ failure)
-- still closes the half-configured connection instead of leaking it.
openConfigured :: Maybe Int -> FilePath -> IO Connection
openConfigured sqlTraceMs dbPathArg = bracketOnError (open dbPathArg) close $ \rawConn -> do
  let conn = tracedDbConn sqlTraceMs rawConn
  sqlExecute_ conn "PRAGMA busy_timeout = 5000"
  sqlExecute_ conn "PRAGMA foreign_keys = ON"
  sqlExecute_ conn "PRAGMA synchronous = NORMAL"
  sqlExecute_ conn "PRAGMA temp_store = MEMORY"
  -- 16 MiB page cache per connection: a covering index only pays off
  -- if its pages tend to stay resident between requests, rather than
  -- getting evicted under SQLite's small ~2 MiB default.
  sqlExecute_ conn "PRAGMA cache_size = -16000"
  pure rawConn

withConnection :: Pool Connection -> (Connection -> IO a) -> IO a
withConnection = withResource

-- | Closes every connection in the pool — but first, best-effort,
-- folds the WAL file cleanly back into the main database file
-- (@PRAGMA wal_checkpoint(TRUNCATE)@): otherwise a @.db-wal@ left
-- behind at shutdown only gets reconciled the next time something
-- opens the database, instead of on a clean exit. A failure here (e.g.
-- the file already gone) is swallowed, since closing the pool must
-- still proceed either way. Also needed in tests: a file-backed db
-- (needed as soon as multiple pool connections must see the same data,
-- since @:memory:@ is its own empty db per connection) needs every
-- connection closed before its temp file gets removed — otherwise that
-- blocks on Windows on a still-open handle. The two statements here
-- are the only ones the slow-query trace doesn't cover: a 'Pool'
-- doesn't know its threshold, and shutdown housekeeping is not what
-- anyone traces a request for.
closePool :: Pool Connection -> IO ()
closePool pool = do
  -- 'PRAGMA optimize' first: refreshes 'sqlite_stat1' index selectivity
  -- histograms from whatever the session actually queried, so the next
  -- process to open this database starts with an accurate query
  -- planner instead of none at all (SQLite never runs `ANALYZE` on its
  -- own). Best-effort, same as the checkpoint below — a failure here
  -- must never block shutdown.
  _ <- tryAny (withResource pool (\conn -> sqlExecute_ (wrapDbConn conn) "PRAGMA optimize"))
  _ <- tryAny (withResource pool (\conn -> sqlExecute_ (wrapDbConn conn) "PRAGMA wal_checkpoint(TRUNCATE)"))
  destroyAllResources pool

-- | Why 'openExistingForMaintenance' refused to open @dbPath@.
newtype MaintenanceOpenError = MissingDatabaseFile FilePath
  deriving stock (Eq, Show)

-- | Whether a maintenance connection may write ('MaintenanceReadWrite')
-- or must not ('MaintenanceReadOnly', enforced via @PRAGMA query_only@)
-- — replaces a bare 'Bool' so every call site reads its intent instead
-- of a naked @True@\/@False@.
data MaintenanceMode = MaintenanceReadOnly | MaintenanceReadWrite
  deriving stock (Eq, Show)

-- | Opens @dbPath@ for a one-shot CLI maintenance command (an
-- integrity check, a backup, an import, an erase) — deliberately *not*
-- 'createPoolWith': never creates an empty database on a typo'd path
-- (checks 'doesFileExist' first and returns 'Left' instead), never
-- switches @journal_mode@ to @WAL@, never runs
-- 'Database.SQLite.TxCap.Migrations.runMigrationsFrom', and never
-- checkpoints the WAL — a read-only inspection or a backup of
-- whatever's already on disk must never itself be the thing that
-- mutates the schema or the journal mode out from under a database the
-- regular server might open again right after. Unconditionally enables
-- @foreign_keys@: an import or erase that writes rows through this
-- connection without it could silently leave dangling references that
-- regular pooled connections, which always run with
-- @foreign_keys = ON@ (@openConfigured@), would have rejected. Sets
-- @query_only = ON@ for 'MaintenanceReadOnly', so even a programming
-- mistake elsewhere in the maintenance path can't accidentally write
-- through this connection. A single, unpooled connection — these
-- commands run once and exit. @sqlTraceMs@ is the same threshold
-- 'createPoolWith' takes: a slow restore or erase is worth tracing just
-- as much as a slow request.
openExistingForMaintenance :: Maybe Int -> MaintenanceMode -> FilePath -> (DbConn -> IO a) -> IO (Either MaintenanceOpenError a)
openExistingForMaintenance sqlTraceMs mode dbPathArg action = do
  exists <- doesFileExist dbPathArg
  if not exists
    then pure (Left (MissingDatabaseFile dbPathArg))
    else Right <$> bracket (openMaintenanceConnection sqlTraceMs mode dbPathArg) close (action . tracedDbConn sqlTraceMs)

openMaintenanceConnection :: Maybe Int -> MaintenanceMode -> FilePath -> IO Connection
openMaintenanceConnection sqlTraceMs mode dbPathArg = bracketOnError (open dbPathArg) close $ \rawConn -> do
  let conn = tracedDbConn sqlTraceMs rawConn
  sqlExecute_ conn "PRAGMA busy_timeout = 5000"
  sqlExecute_ conn "PRAGMA foreign_keys = ON"
  sqlExecute_ conn "PRAGMA temp_store = MEMORY"
  when (mode == MaintenanceReadOnly) (sqlExecute_ conn "PRAGMA query_only = ON")
  pure rawConn

-- | Borrows a pooled connection and opens a
-- 'Database.SQLite.TxCap.Tx.ReadTx' on it in one call — for a caller
-- that only ever holds a 'Database.SQLite.TxCap.Handle.DbPool', never a
-- checked-out 'Database.SQLite.TxCap.Handle.DbConn' of its own. Never
-- exposes the borrowed connection itself — only ever a capability
-- token, same rule as "Database.SQLite.TxCap.Tx".
withReadTx :: DbPool -> (ReadTx -> IO a) -> IO a
withReadTx pool action = withDbConn pool (`Tx.withReadTx` action)

-- | Like 'withReadTx', for a 'Database.SQLite.TxCap.Tx.WriteTx'.
withWriteTx :: DbPool -> (WriteTx -> IO a) -> IO a
withWriteTx pool action = withDbConn pool (`Tx.withWriteTx` action)

-- | Like 'withReadTx', for a fallible 'Database.SQLite.TxCap.Tx.WriteTx'
-- action.
withWriteTxE :: DbPool -> (WriteTx -> ExceptT e IO a) -> IO (Either e a)
withWriteTxE pool action = withDbConn pool (`Tx.withWriteTxE` action)

-- | Re-exported from "Database.SQLite.TxCap.Tx" under its pool-level
-- siblings, so a caller that only ever imports this module for its
-- capability tokens doesn't also need "Database.SQLite.TxCap.Tx" just
-- for this one downgrade.
writeAsRead :: WriteTx -> ReadTx
writeAsRead = Tx.writeAsRead

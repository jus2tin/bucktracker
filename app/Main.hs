module Main (main) where

import Api (application)
import Api.Assets (loadAssetManifest)
import Api.Middleware (generateCsrfToken)
import Api.Monad (AppEnv (AppEnv))
import Cli (BackupDest (..), Cmd (..), CmdAction (..), ImportMode (..), cliParserInfo)
import Config (Config (..), loadConfig)
import Control.Exception (SomeException, bracket)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Vault.Lazy as Vault
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (getCurrentTime)
import qualified Db.Archive as Archive
import Db.Backup
  ( BackupError
  , checkIntegrity
  , createTimestampedBackup
  , backupTo
  , mkSerializedBackupAction
  , offlineStepPages
  , offlineYieldMicros
  )
import Db.Handle (wrapDbPool)
import qualified Db.Maintenance as Maintenance
import Db.Pool (MaintenanceMode (MaintenanceReadOnly, MaintenanceReadWrite), MaintenanceOpenError (MissingDatabaseFile), closePool, createPool, openExistingForMaintenance)
import Network.HTTP.Types (hContentType, status500)
import Network.Wai (Response, responseLBS)
import Network.Wai.Handler.Warp
  ( defaultSettings
  , runSettings
  , setGracefulShutdownTimeout
  , setHost
  , setOnExceptionResponse
  , setPort
  )
import Control.Monad (when)
import Options.Applicative (execParser)
import Paths_bucktracker (getDataDir)
import System.Directory (doesFileExist, removeFile)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, hSetEncoding, stderr, stdout, utf8)

main :: IO ()
main = do
  -- Without this, the app crashes on Windows as soon as a non-ASCII
  -- character (em-dash, "é" in a category name, ...) goes to the
  -- console: the active codepage there is rarely UTF-8, and the default
  -- encoding of stdout/stderr follows that codepage.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  -- Parsed *before* 'loadConfig' (MOD-2): @--help@\/@--version@ must
  -- exit 0 cleanly via optparse-applicative's own 'helper'\/'infoOption'
  -- handling, regardless of whatever BUCKTRACKER_PORT/BUCKTRACKER_DB_PATH
  -- happen to already be set to in the environment this runs in.
  cmd <- execParser cliParserInfo
  config <- applyCliOverrides cmd <$> loadConfig
  case cmd.cmdAction of
    Serve -> runServer config
    IntegrityCheck -> runIntegrityCheck config
    InitDb -> runInitDb config
    Backup DefaultBackupDest -> runManualBackup config
    Backup (BackupDestAt dest) -> runBackupTo config dest
    ExportArchive outputPath -> runExportArchive config outputPath
    ImportArchive inputPath mode -> runImportArchive config inputPath mode
    EraseLedger -> runEraseLedger config
    ResetDb -> runResetDb config

-- | @--port@\/@--db-path@ take precedence over whatever
-- 'Config.loadConfig' already read from the environment.
applyCliOverrides :: Cmd -> Config -> Config
applyCliOverrides cmd config =
  config
    { configPort = fromMaybe config.configPort cmd.cmdPortOverride
    , configDbPath = fromMaybe config.configDbPath cmd.cmdDbPathOverride
    }

runServer :: Config -> IO ()
runServer config = do
  staticDir <- (</> "static") <$> getDataDir
  -- Generated once per process (Track B §2.2): every previously-issued
  -- @bt_csrf@ cookie is invalidated the moment the server restarts.
  csrfToken <- generateCsrfToken
  -- Also generated once per process (AUDIT-24) — see
  -- 'Api.Monad.appMultipartVaultKey'.
  multipartVaultKey <- Vault.newKey
  -- MOD-4a: hashed once at boot, not per-request — see
  -- 'Api.Monad.appAssetManifest'.
  assetManifest <- loadAssetManifest staticDir
  -- 'bracket' (not a bare 'createPool'/let-it-leak): on a graceful
  -- shutdown (Ctrl-C/SIGTERM) or a Warp startup failure (e.g. the port
  -- is already in use), 'closePool' still runs and checkpoints the WAL
  -- back into the main database file (Track B §1.2) instead of leaving
  -- a @.db-wal@ for the next start to deal with.
  bracket (createPool (configDbPath config) (configSqlTraceMs config)) closePool $ \pool -> do
    let dbPool = wrapDbPool (configSqlTraceMs config) pool
    -- Storage Decoupling Level 1 (DECOUPLE-02): the one, already-
    -- serialized backup action — see 'Api.Monad.appCreateBackup'.
    createBackup <- mkSerializedBackupAction dbPool (configDbPath config)
    let env = AppEnv dbPool staticDir (configDbPath config) (configPort config) csrfToken multipartVaultKey (Just createBackup) assetManifest
    putStrLn ("bucktracker: database ready at " <> configDbPath config <> " (migrations applied).")
    putStrLn ("bucktracker: listening on http://localhost:" <> show (configPort config))
    -- Warp's plain 'run' binds to every network interface (defaultSettings'
    -- host is "*4" = 0.0.0.0), not just loopback. That silently contradicts
    -- the no-auth assumption in CLAUDE.md/DECISIONS.md ("runs on localhost
    -- only") — anyone on the same LAN/Wi-Fi could otherwise reach this.
    -- Bind explicitly to loopback instead. Not exposed as an env var on
    -- purpose: an app with no auth should not make it easy to accidentally
    -- widen this.
    --
    -- 'setOnExceptionResponse' (AUDIT-24): an explicit, generic 500
    -- body with zero exception details — never leaking a stack trace
    -- or exception message to the client, regardless of whatever
    -- Warp's own default happens to render.
    --
    -- 'setGracefulShutdownTimeout' (Just 5) (MOD-2): on Ctrl-C/SIGTERM,
    -- Warp stops accepting new connections but gives in-flight requests
    -- up to 5s to finish normally before it force-closes them, instead
    -- of cutting every open HTMX request off mid-response the instant
    -- the signal arrives.
    runSettings
      ( setGracefulShutdownTimeout
          (Just 5)
          (setOnExceptionResponse genericErrorResponse (setHost "127.0.0.1" (setPort (configPort config) defaultSettings)))
      )
      (application env)

genericErrorResponse :: SomeException -> Response
genericErrorResponse _ =
  responseLBS status500 [(hContentType, "text/plain; charset=utf-8")] "Internal Server Error"

-- | @--integrity-check@: opens the configured database read-only
-- (AUDIT-25 — never 'createPool': that would create an empty database
-- on a typo'd path, switch @journal_mode@ to @WAL@, and run pending
-- migrations before this ever gets to inspect anything), runs
-- @PRAGMA integrity_check@, and exits non-zero with the reasons on
-- stderr if it's anything other than @"ok"@ — or if the database file
-- doesn't exist at all. Also what Track B §1.2's waiting CI smoke test
-- calls.
runIntegrityCheck :: Config -> IO ()
runIntegrityCheck config = do
  outcome <- openExistingForMaintenance MaintenanceReadOnly (configDbPath config) checkIntegrity
  case outcome of
    Left err -> reportMaintenanceOpenError err
    Right (Right ()) -> putStrLn "bucktracker: integrity_check OK" >> exitSuccess
    Right (Left reasons) -> hPutStrLn stderr (integrityFailureMessage reasons) >> exitFailure

integrityFailureMessage :: [Text] -> String
integrityFailureMessage reasons = "bucktracker: integrity_check FAILED: " <> Text.unpack (Text.intercalate "; " reasons)

-- | @--backup@ (no destination): a timestamped, retention-pruned
-- snapshot alongside the database (@\<dbDir\>\/backups\/manual-*.db@,
-- keeping the newest 20). Opens the source via
-- 'openExistingForMaintenance' @False@ (AUDIT-25): not read-only, since
-- the online backup API needs ordinary query access to the source
-- connection, but still never creates the database, switches its
-- journal mode, or runs migrations the way 'createPool' would. Steps
-- through at 'offlineStepPages'\/'offlineYieldMicros' (MOD-2): this CLI
-- command runs with the server not even started, so there's no
-- concurrent writer left to yield to.
runManualBackup :: Config -> IO ()
runManualBackup config = do
  outcome <-
    openExistingForMaintenance
      MaintenanceReadWrite
      (configDbPath config)
      (\conn -> createTimestampedBackup conn offlineStepPages offlineYieldMicros (configDbPath config) "manual" 20)
  either reportMaintenanceOpenError reportBackupResult outcome

-- | @--backup DEST@: a verified backup at an exact, caller-chosen path.
-- Same 'openExistingForMaintenance' treatment as 'runManualBackup'.
runBackupTo :: Config -> FilePath -> IO ()
runBackupTo config dest = do
  outcome <-
    openExistingForMaintenance
      MaintenanceReadWrite
      (configDbPath config)
      (\conn -> backupTo conn offlineStepPages offlineYieldMicros (configDbPath config) dest)
  either reportMaintenanceOpenError (reportBackupResult . fmap (const dest)) outcome

-- | @--export-archive PATH@ (Track 7 Step T7-1): opens the configured
-- database read-only (same 'openExistingForMaintenance' @True@
-- treatment as @--integrity-check@ — this can never write, regardless
-- of what "Db.Archive.exportLedgerArchive" itself does), then writes
-- the complete, hash-stamped portable ledger archive to @outputPath@
-- as plain JSON.
runExportArchive :: Config -> FilePath -> IO ()
runExportArchive config outputPath = do
  outcome <- openExistingForMaintenance MaintenanceReadOnly (configDbPath config) $ \conn -> do
    now <- getCurrentTime
    Archive.exportLedgerArchive conn now
  case outcome of
    Left err -> reportMaintenanceOpenError err
    Right envelope -> do
      LBS.writeFile outputPath (Aeson.encode envelope)
      putStrLn ("bucktracker: exported ledger archive to " <> outputPath) >> exitSuccess

-- | @--import-archive PATH (--into-empty | --replace-with-backup)@
-- (Track 7 Step T7-1): opens the configured database read-write (the
-- same 'openExistingForMaintenance' @False@ treatment @--backup@
-- itself gets — never 'Db.Pool.createPool', which would also run
-- pending migrations against a database this is about to overwrite
-- wholesale), parses @inputPath@ as an 'Archive.ArchiveEnvelope', then
-- delegates every actual safety check (the payload hash, every
-- cross-entity invariant, and the chosen 'Cli.ImportMode''s own
-- empty-target\/backup-and-erase precondition) to
-- "Db.Archive".'Archive.restoreLedgerArchive'.
runImportArchive :: Config -> FilePath -> ImportMode -> IO ()
runImportArchive config inputPath mode = do
  raw <- LBS.readFile inputPath
  case Aeson.eitherDecode raw of
    Left err -> hPutStrLn stderr ("bucktracker: could not parse archive: " <> err) >> exitFailure
    Right envelope -> do
      outcome <-
        openExistingForMaintenance MaintenanceReadWrite (configDbPath config) $ \conn ->
          Archive.restoreLedgerArchive conn (configDbPath config) (toRestoreMode mode) envelope
      case outcome of
        Left err -> reportMaintenanceOpenError err
        Right (Left restoreErr) -> hPutStrLn stderr ("bucktracker: import failed: " <> show restoreErr) >> exitFailure
        Right (Right ()) -> putStrLn "bucktracker: ledger archive imported." >> exitSuccess

toRestoreMode :: ImportMode -> Archive.RestoreMode
toRestoreMode IntoEmpty = Archive.IntoEmpty
toRestoreMode ReplaceWithBackup = Archive.ReplaceWithBackup

-- | @--erase-ledger --confirm-erase@ (Track 7 Step T7-1, GDPR right to
-- erasure): opens the configured database read-write, then delegates
-- the actual forensic-clean wipe to "Db.Maintenance".'Maintenance.eraseAllLedgerData'.
-- 'Cli.actionParser' already requires @--confirm-erase@ alongside
-- @--erase-ledger@ (never just one or the other), so there is nothing
-- left to confirm by the time this runs.
runEraseLedger :: Config -> IO ()
runEraseLedger config = do
  outcome <- openExistingForMaintenance MaintenanceReadWrite (configDbPath config) Maintenance.eraseAllLedgerData
  case outcome of
    Left err -> reportMaintenanceOpenError err
    Right () -> putStrLn "bucktracker: ledger data erased." >> exitSuccess

-- | @--init-db@ (AUDIT-25): the one CLI command that *does* go through
-- 'Db.Pool.createPool' rather than 'openExistingForMaintenance' —
-- unlike every other maintenance command here, its whole point is to
-- create the database file if it's missing, switch it into WAL mode,
-- and apply every pending migration, so a CI smoke check or a fresh
-- operator install has a guaranteed-ready database to run
-- @--integrity-check@\/@--backup@ against next, without ever having to
-- boot Warp.
runInitDb :: Config -> IO ()
runInitDb config = do
  bracket (createPool (configDbPath config) (configSqlTraceMs config)) closePool (\_ -> pure ())
  putStrLn ("bucktracker: database initialized at " <> configDbPath config <> " (migrations applied).")
  exitSuccess

-- | @--reset-db --yes-i-am-sure@ (Track 8): the scratch-dev-database
-- escape hatch for 'Db.Migrations.LegacyPreSquashDatabase' and for
-- starting over after corrupting a throwaway local database -- never
-- intended as the recovery path for a database anyone actually cares
-- about (that path is @--export-archive@\/@--import-archive@, which
-- round-trips the ledger itself rather than discarding it). Takes a
-- verified @backups\/pre-reset-*.db@ snapshot first if @configDbPath@
-- already exists (so even a reset run by mistake is recoverable), then
-- deletes the @.db@\/@.db-wal@\/@.db-shm@ triple and runs the same
-- create-then-close 'createPool' flow 'runInitDb' does to leave behind
-- a fresh, fully-migrated database.
runResetDb :: Config -> IO ()
runResetDb config = do
  let dbPath = configDbPath config
  existed <- doesFileExist dbPath
  when existed $ do
    backupResult <-
      openExistingForMaintenance MaintenanceReadWrite dbPath $ \conn ->
        createTimestampedBackup conn offlineStepPages offlineYieldMicros dbPath "pre-reset" 20
    case backupResult of
      Left err -> reportMaintenanceOpenError err
      Right (Left err) -> hPutStrLn stderr ("bucktracker: pre-reset backup failed: " <> show err) >> exitFailure
      Right (Right backupPath) -> putStrLn ("bucktracker: backed up existing database to " <> backupPath)
  removeIfExists dbPath
  removeIfExists (dbPath <> "-wal")
  removeIfExists (dbPath <> "-shm")
  bracket (createPool dbPath (configSqlTraceMs config)) closePool (\_ -> pure ())
  putStrLn ("bucktracker: database reset at " <> dbPath <> " (migrations applied).")
  exitSuccess

removeIfExists :: FilePath -> IO ()
removeIfExists path = do
  exists <- doesFileExist path
  when exists (removeFile path)

reportMaintenanceOpenError :: MaintenanceOpenError -> IO ()
reportMaintenanceOpenError (MissingDatabaseFile path) =
  hPutStrLn stderr ("bucktracker: no database file at " <> path) >> exitFailure

reportBackupResult :: Either BackupError FilePath -> IO ()
reportBackupResult (Right path) = putStrLn path >> exitSuccess
reportBackupResult (Left err) = hPutStrLn stderr ("bucktracker: backup failed: " <> show err) >> exitFailure

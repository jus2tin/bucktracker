module Main (main) where

import Api (application)
import Api.Middleware (generateCsrfToken)
import Api.Monad (AppEnv (AppEnv))
import Config (Config (configDbPath, configPort), loadConfig)
import Control.Exception (SomeException, bracket)
import qualified Data.Vault.Lazy as Vault
import Data.Text (Text)
import qualified Data.Text as Text
import Db.Backup (BackupError, checkIntegrity, createTimestampedBackup, backupTo, mkSerializedBackupAction)
import Db.Handle (wrapDbPool)
import Db.Pool (MaintenanceOpenError (MissingDatabaseFile), closePool, createPool, openExistingForMaintenance)
import Network.HTTP.Types (hContentType, status500)
import Network.Wai (Response, responseLBS)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setOnExceptionResponse, setPort)
import Paths_bucktracker (getDataDir)
import System.Environment (getArgs)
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
  args <- getArgs
  config <- loadConfig
  case args of
    [] -> runServer config
    ["--integrity-check"] -> runIntegrityCheck config
    ["--backup"] -> runManualBackup config
    ["--backup", dest] -> runBackupTo config dest
    ["--init-db"] -> runInitDb config
    _ -> do
      hPutStrLn stderr usage
      exitFailure

usage :: String
usage =
  "usage: bucktracker-exe [--integrity-check | --backup [DEST] | --init-db]\n\
  \  (no arguments)        start the Warp server\n\
  \  --integrity-check     run PRAGMA integrity_check on the database and exit\n\
  \  --backup              create a verified, timestamped backup and exit\n\
  \  --backup DEST         create a verified backup at DEST and exit\n\
  \  --init-db             create the database file (if missing) and apply every migration, then exit"

runServer :: Config -> IO ()
runServer config = do
  staticDir <- (</> "static") <$> getDataDir
  -- Generated once per process (Track B §2.2): every previously-issued
  -- @bt_csrf@ cookie is invalidated the moment the server restarts.
  csrfToken <- generateCsrfToken
  -- Also generated once per process (AUDIT-24) — see
  -- 'Api.Monad.appMultipartVaultKey'.
  multipartVaultKey <- Vault.newKey
  -- 'bracket' (not a bare 'createPool'/let-it-leak): on a graceful
  -- shutdown (Ctrl-C/SIGTERM) or a Warp startup failure (e.g. the port
  -- is already in use), 'closePool' still runs and checkpoints the WAL
  -- back into the main database file (Track B §1.2) instead of leaving
  -- a @.db-wal@ for the next start to deal with.
  bracket (createPool (configDbPath config)) closePool $ \pool -> do
    let dbPool = wrapDbPool pool
    -- Storage Decoupling Level 1 (DECOUPLE-02): the one, already-
    -- serialized backup action — see 'Api.Monad.appCreateBackup'.
    createBackup <- mkSerializedBackupAction dbPool (configDbPath config)
    let env = AppEnv dbPool staticDir (configPort config) csrfToken multipartVaultKey (Just createBackup)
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
    runSettings
      (setOnExceptionResponse genericErrorResponse (setHost "127.0.0.1" (setPort (configPort config) defaultSettings)))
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
  outcome <- openExistingForMaintenance True (configDbPath config) checkIntegrity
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
-- journal mode, or runs migrations the way 'createPool' would.
runManualBackup :: Config -> IO ()
runManualBackup config = do
  outcome <- openExistingForMaintenance False (configDbPath config) (\conn -> createTimestampedBackup conn (configDbPath config) "manual" 20)
  either reportMaintenanceOpenError reportBackupResult outcome

-- | @--backup DEST@: a verified backup at an exact, caller-chosen path.
-- Same 'openExistingForMaintenance' treatment as 'runManualBackup'.
runBackupTo :: Config -> FilePath -> IO ()
runBackupTo config dest = do
  outcome <- openExistingForMaintenance False (configDbPath config) (\conn -> backupTo conn (configDbPath config) dest)
  either reportMaintenanceOpenError (reportBackupResult . fmap (const dest)) outcome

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
  bracket (createPool (configDbPath config)) closePool (\_ -> pure ())
  putStrLn ("bucktracker: database initialized at " <> configDbPath config <> " (migrations applied).")
  exitSuccess

reportMaintenanceOpenError :: MaintenanceOpenError -> IO ()
reportMaintenanceOpenError (MissingDatabaseFile path) =
  hPutStrLn stderr ("bucktracker: no database file at " <> path) >> exitFailure

reportBackupResult :: Either BackupError FilePath -> IO ()
reportBackupResult (Right path) = putStrLn path >> exitSuccess
reportBackupResult (Left err) = hPutStrLn stderr ("bucktracker: backup failed: " <> show err) >> exitFailure

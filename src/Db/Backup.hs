-- | Backup via SQLite's online backup API (see DECISIONS.md §7): copies
-- the database to another file while the app is still using it, without
-- locking the source against writers (unlike a plain file copy of the
-- .db file). Track B §3.2 hardens this into something safe to run
-- automatically (before a schema migration) and from user-triggered
-- actions (the CLI, the web UI): atomic (a @.tmp@ staging file, renamed
-- into place only once verified), chunked and yielding (never holds the
-- writer lock for the whole copy at once), retried under contention, and
-- always paired with @PRAGMA integrity_check@ before it's trusted.
--
-- sqlite-simple itself doesn't have the online backup API; we go via
-- 'connectionHandle' to the underlying direct-sqlite 'Database' —
-- explicitly sanctioned by sqlite-simple for exactly this kind of
-- functionality.
module Db.Backup
  ( BackupError (..)
  , backupTo
  , backupToConn
  , onlineStepPages
  , onlineYieldMicros
  , offlineStepPages
  , offlineYieldMicros
  , createTimestampedBackup
  , pruneBackups
  , checkIntegrity
  , mkSerializedBackupAction
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (bracket, try)
import Control.Exception.Safe (bracketOnError, tryAny)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import Data.Ord (Down (Down))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import Database.SQLite.Simple (Connection, Only (Only), close, connectionHandle, open, query_)
import qualified Database.SQLite3 as Raw
import Db.Handle (DbConn, DbPool, unwrapDbConn, withDbConn)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , removeFile
  , renameFile
  )
import System.FilePath (equalFilePath, takeDirectory, takeFileName, (<.>), (</>))

-- | Everything that can go wrong making or verifying a backup —
-- distinct from a bare exception so callers (the CLI, the pre-migration
-- auto-backup, the web UI handler) can show/act on each case instead of
-- a bare string.
data BackupError
  = -- | @sourceDbPath@ and @destPath@ resolve to the same file.
    BackupDestinationMatchesSource
  | -- | 'checkIntegrity' on the finished copy didn't return @[Only
    -- "ok"]@ — the rows it did return.
    BackupIntegrityFailed [Text]
  | -- | The online backup API itself failed, e.g. it stayed locked past
    -- the retry budget.
    BackupFailed Text
  deriving stock (Eq, Show)

-- | Makes a verified, consistent copy of the database @conn@ is
-- connected to (at @sourceDbPath@) at @destPath@. Steps the backup
-- @stepPages@ pages at a time with a @yieldMicros@ pause in between —
-- 'onlineStepPages'\/'onlineYieldMicros' (100 pages, 10ms) so a
-- concurrent HTMX writer on @conn@ is never starved for long while the
-- server is up, 'offlineStepPages'\/'offlineYieldMicros' (1000 pages,
-- no pause) for the CLI's @--backup@, which runs with the server not
-- even started and nothing else to yield to. Retries on
-- @SQLITE_BUSY@\/@SQLITE_LOCKED@ for up to ~5s regardless. Built on
-- 'ExceptT' (MOD-2, replacing nested 'case' matches on the same
-- "clean up @tmpPath@, then report this error" shape): 'bracketOnError'
-- guards @tmpPath@ against being leaked by an *exception* out of
-- 'runRawBackup' itself, while 'cleanupAndThrow' is the matching
-- cleanup for an ordinary 'Left' already-caught failure. The copy is
-- staged at a fresh, UUID-suffixed path (AUDIT-25 — not the fixed
-- @destPath <.> "tmp"@ this used to be: two concurrent backups whose
-- own @destPath@s happen to collide, e.g. from
-- 'uniqueBackupPath''s own existence-check racing across two
-- processes, would otherwise also collide on the exact same @.tmp@
-- staging file) and only 'renameFile'd into place once
-- @PRAGMA integrity_check@ confirms it — @destPath@ itself is therefore
-- either absent/unchanged or a fully-verified backup, never a
-- half-written one. Refuses outright to "back up" a database onto
-- itself.
backupTo :: Connection -> Int -> Int -> FilePath -> FilePath -> IO (Either BackupError ())
backupTo conn stepPages yieldMicros sourceDbPath destPath = runExceptT $ do
  selfOverwrite <- liftIO (isSelfOverwrite sourceDbPath destPath)
  when selfOverwrite (throwError BackupDestinationMatchesSource)
  liftIO (createDirectoryIfMissing True (takeDirectory destPath))
  tmpPath <- liftIO (uniqueTmpPath destPath)
  bracketOnError
    (pure ())
    (\() -> liftIO (ignoringExceptions (removeFile tmpPath)))
    (\() -> stepThenVerify tmpPath)
  where
    stepThenVerify tmpPath = do
      stepResult <- liftIO (runRawBackup conn stepPages yieldMicros tmpPath)
      case stepResult of
        Left err -> cleanupAndThrow tmpPath err
        Right () -> do
          verified <- liftIO (bracket (open tmpPath) close checkIntegrity)
          case verified of
            Left reasons -> cleanupAndThrow tmpPath (BackupIntegrityFailed reasons)
            Right () -> liftIO (renameFile tmpPath destPath)
    cleanupAndThrow tmpPath err = do
      liftIO (ignoringExceptions (removeFile tmpPath))
      throwError err

-- | 'backupTo', through the opaque 'DbConn' boundary instead of a raw
-- 'Database.SQLite.Simple.Connection' — "Api.Export"'s own
-- @GET \/export\/snapshot.db@ calls this one, never 'backupTo' itself.
backupToConn :: DbConn -> Int -> Int -> FilePath -> FilePath -> IO (Either BackupError ())
backupToConn dbConn = backupTo (unwrapDbConn dbConn)

-- | 'backupTo''s @stepPages@\/@yieldMicros@ while the Warp server (and
-- its concurrent HTMX writers) is up: 'mkSerializedBackupAction''s own
-- backup button, and 'Db.Pool.createPool''s pre-migration auto-backup.
onlineStepPages, onlineYieldMicros :: Int
onlineStepPages = 100
onlineYieldMicros = 10000

-- | 'backupTo''s @stepPages@\/@yieldMicros@ for the CLI's @--backup@
-- (MOD-2): nothing else has the database open while this runs, so
-- there's no concurrent writer left to yield to, and no reason not to
-- step through it as fast as @SQLITE_BUSY@\/@SQLITE_LOCKED@ retries
-- allow.
offlineStepPages, offlineYieldMicros :: Int
offlineStepPages = 1000
offlineYieldMicros = 0

-- | A fresh, guaranteed-unique staging path alongside @destPath@
-- (AUDIT-25) — a random v4 UUID, not a counter or a timestamp, so two
-- concurrent 'backupTo' calls can never pick the same one even when
-- they land in the very same second.
uniqueTmpPath :: FilePath -> IO FilePath
uniqueTmpPath destPath = do
  uuid <- nextRandom
  pure (destPath <> "." <> UUID.toString uuid <.> "tmp")

-- | A plain file copy would never collide with itself, but the online
-- backup API opens @destPath@ as a second, independent connection to
-- what could be the exact same file as @sourceDbPath@ — corrupting
-- both. @:memory:@ can never collide with a real file path, and
-- 'canonicalizePath' would fail outright on that literal string anyway.
-- Compared via 'equalFilePath', not plain @==@: Windows paths are
-- case-insensitive, and 'canonicalizePath' does not itself normalize
-- case, so two differently-cased spellings of the same real path (e.g.
-- from a @BUCKTRACKER_DB_PATH@ typed in a different case than the OS
-- returns) must still be caught here. Canonicalizes a side's directory
-- only if it already exists (AUDIT-25) — unlike 'canonicalizePath'
-- itself, this never *creates* @sourceDbPath@'s or @destPath@'s parent
-- directory just to answer what should be a read-only question; a
-- rejected self-overwrite must leave the filesystem exactly as it
-- found it.
isSelfOverwrite :: FilePath -> FilePath -> IO Bool
isSelfOverwrite sourceDbPath destPath
  | sourceDbPath == ":memory:" = pure False
  | otherwise = do
      sourceDir <- canonicalizeIfExists (takeDirectory sourceDbPath)
      destDir <- canonicalizeIfExists (takeDirectory destPath)
      pure
        ( equalFilePath sourceDir destDir
            && equalFilePath (takeFileName sourceDbPath) (takeFileName destPath)
        )
  where
    canonicalizeIfExists dir = do
      exists <- doesDirectoryExist dir
      if exists then canonicalizePath dir else pure dir

-- | Opens the destination @.tmp@ file as a raw direct-sqlite
-- 'Raw.Database' (the online backup API needs that, not a sqlite-simple
-- 'Connection') and steps the backup to completion, @stepPages@ pages
-- at a time with a @yieldMicros@ pause after each successful step.
runRawBackup :: Connection -> Int -> Int -> FilePath -> IO (Either BackupError ())
runRawBackup conn stepPages yieldMicros tmpPath =
  bracket (Raw.open (Text.pack tmpPath)) Raw.close $ \dest ->
    bracket (Raw.backupInit dest "main" (connectionHandle conn) "main") Raw.backupFinish $ \backup ->
      stepLoop backup stepPages yieldMicros 0

stepLoop :: Raw.Backup -> Int -> Int -> Int -> IO (Either BackupError ())
stepLoop backup stepPages yieldMicros retries = do
  attempt <- try @Raw.SQLError (Raw.backupStep backup stepPages)
  case attempt of
    Left sqlErr
      | isBusyOrLocked sqlErr && retries < maxRetries -> do
          threadDelay retryDelayMicros
          stepLoop backup stepPages yieldMicros (retries + 1)
      | otherwise -> pure (Left (BackupFailed (Text.pack (show sqlErr))))
    Right Raw.BackupDone -> pure (Right ())
    Right Raw.BackupOK -> do
      unless (yieldMicros <= 0) (threadDelay yieldMicros)
      stepLoop backup stepPages yieldMicros retries

isBusyOrLocked :: Raw.SQLError -> Bool
isBusyOrLocked err = Raw.sqlError err `elem` [Raw.ErrorBusy, Raw.ErrorLocked]

-- | 50ms between retries on @SQLITE_BUSY@\/@SQLITE_LOCKED@, up to
-- 'maxRetries' (~5s total) before giving up.
retryDelayMicros :: Int
retryDelayMicros = 50000

maxRetries :: Int
maxRetries = 100

-- | 'Right' iff @PRAGMA integrity_check@ reports exactly @"ok"@;
-- otherwise every problem line it reported.
checkIntegrity :: Connection -> IO (Either [Text] ())
checkIntegrity conn = do
  rows <- query_ conn "PRAGMA integrity_check(10)" :: IO [Only Text]
  case rows of
    [Only "ok"] -> pure (Right ())
    _ -> pure (Left [r | Only r <- rows])

-- | A verified backup of @sourceDbPath@, named @\<prefix\>-\<timestamp\>.db@
-- inside @\<dir of sourceDbPath\>\/backups\/@ (collision-safe: suffixed
-- with @-1@, @-2@, ... if that exact name is already taken, so two
-- backups started within the same second never overwrite each other),
-- pruning every older @\<prefix\>-*.db@ snapshot beyond the newest
-- @keepCount@ once the new one is verified.
createTimestampedBackup :: Connection -> Int -> Int -> FilePath -> Text -> Int -> IO (Either BackupError FilePath)
createTimestampedBackup conn stepPages yieldMicros sourceDbPath prefix keepCount = do
  now <- getCurrentTime
  let backupsDir = takeDirectory sourceDbPath </> "backups"
      baseName = Text.unpack prefix <> "-" <> formatTime defaultTimeLocale "%Y%m%d-%H%M%S" now
  createDirectoryIfMissing True backupsDir
  destPath <- uniqueBackupPath backupsDir baseName
  result <- backupTo conn stepPages yieldMicros sourceDbPath destPath
  case result of
    Left err -> pure (Left err)
    Right () -> do
      pruneBackups backupsDir prefix keepCount
      pure (Right destPath)

-- | @\<baseName\>-00.db@, or the first of @-01.db@, @-02.db@, ... that
-- doesn't already exist — always zero-padded and present (never a bare
-- @\<baseName\>.db@), so two backups started within the same second
-- never collide, and so every name this ever produces keeps sorting
-- lexicographically in the same order it was created in (see
-- 'pruneBackups': a bare, suffix-less name would otherwise sort *after*
-- any @-NN@-suffixed one, since @.@ > @-@).
uniqueBackupPath :: FilePath -> String -> IO FilePath
uniqueBackupPath backupsDir baseName = go (0 :: Int)
  where
    go n = do
      let candidate = backupsDir </> (baseName <> "-" <> pad2 n) <.> "db"
      exists <- doesFileExist candidate
      if exists then go (n + 1) else pure candidate
    pad2 n = let s = show n in replicate (max 0 (2 - length s)) '0' ++ s

-- | Deletes every @\<prefix\>-*.db@ file in @backupsDir@ beyond the
-- newest @keepCount@ — the timestamp-plus-zero-padded-counter naming
-- 'uniqueBackupPath' always produces sorts lexicographically in the
-- same order as chronologically, so a plain descending text sort is
-- enough to find the newest ones. A no-op if @backupsDir@ doesn't exist
-- (nothing to prune).
pruneBackups :: FilePath -> Text -> Int -> IO ()
pruneBackups backupsDir prefix keepCount = do
  exists <- doesDirectoryExist backupsDir
  when exists $ do
    files <- listDirectory backupsDir
    let matching = filter (\f -> (Text.unpack prefix <> "-") `isPrefixOf` f && ".db" `isSuffixOf` f) files
        newestFirst = sortOn Down matching
        stale = drop (max 0 keepCount) newestFirst
    forM_ stale (removeIfExists . (backupsDir </>))

removeIfExists :: FilePath -> IO ()
removeIfExists path = do
  exists <- doesFileExist path
  when exists (removeFile path)

ignoringExceptions :: IO () -> IO ()
ignoringExceptions io = void (tryAny io)

-- | Builds the one backup action @app\/Main.hs@ wires onto
-- 'Api.Monad.appCreateBackup' (Storage Decoupling Level 1, DECOUPLE-02):
-- a fresh 'Control.Concurrent.MVar.MVar' lock, closed over so every
-- call this action's caller makes shares the same lock (AUDIT-25 —
-- without it, two concurrent @POST \/accounts\/backup@ clicks could
-- both pass 'uniqueBackupPath''s own existence check for the same
-- timestamped name before either has created it). Borrows a connection
-- from @pool@ per call via 'Db.Handle.withDbConn' rather than once up
-- front, since a backup taken on a long-since-closed connection would
-- be pointless. Renders any 'BackupError' as a plain, user-safe
-- message — never the raw constructor/exception text — matching
-- 'Api.Monad.appCreateBackup''s own 'Data.Text.Text'-errored contract.
mkSerializedBackupAction :: DbPool -> FilePath -> IO (IO (Either Text FilePath))
mkSerializedBackupAction pool dbPath = do
  lock <- newMVar ()
  pure $
    withMVar lock $ \() ->
      withDbConn pool $ \dbConn ->
        either (Left . backupErrorText) Right
          <$> createTimestampedBackup (unwrapDbConn dbConn) onlineStepPages onlineYieldMicros dbPath "bucktracker" 20

-- | A plain, user-safe rendering of a 'BackupError' — never the raw
-- exception text a failed 'Raw.backupStep' might carry.
backupErrorText :: BackupError -> Text
backupErrorText BackupDestinationMatchesSource = "Backup destination matches the source database."
backupErrorText (BackupIntegrityFailed _) = "The backup copy failed its integrity check."
backupErrorText (BackupFailed _) = "Could not create the backup."

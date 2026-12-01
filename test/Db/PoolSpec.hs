module Db.PoolSpec (spec) where

import Control.Exception (bracket, try)
import Control.Monad (when)
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Only (Only), SQLError, close, execute_, open, query_)
import Db.Account (insertAccount, listAccounts)
import Db.Backup (checkIntegrity, createTimestampedBackup)
import Db.Migrations (applyMigration)
import Db.Pool (MaintenanceOpenError (MissingDatabaseFile), closePool, createPool, openExistingForMaintenance, withConnection)
import Db.Setup (expectRight)
import Domain.Types (AccountType (Checking))
import Paths_bucktracker (getDataDir)
import System.Directory
  ( doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
  describe "createPool" $ do
    it "creates the parent directory of the db path if it doesn't exist yet" $ do
      tmpDir <- getTemporaryDirectory
      let nestedDir = tmpDir </> "bucktracker-pool-test-dir"
          dbPath = nestedDir </> "nested" </> "test.db"
      removeIfExists nestedDir

      bracket (createPool dbPath) closePool $ \pool -> do
        accounts <- withConnection pool listAccounts
        accounts `shouldBe` []

      removeIfExists nestedDir

    -- | Track B §1.2: every pooled connection gets the same four
    -- pragmas, and the database file itself is switched into WAL mode
    -- once at pool creation.
    it "configures busy_timeout, foreign_keys, synchronous, temp_store and WAL on every pooled connection" $ do
      tmpDir <- getTemporaryDirectory
      let dbPath = tmpDir </> "bucktracker-pool-pragma-test.db"
      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")

      bracket (createPool dbPath) closePool $ \pool ->
        withConnection pool $ \conn -> do
          [Only busyTimeout] <- query_ conn "PRAGMA busy_timeout" :: IO [Only Int]
          [Only foreignKeys] <- query_ conn "PRAGMA foreign_keys" :: IO [Only Int]
          [Only synchronous] <- query_ conn "PRAGMA synchronous" :: IO [Only Int]
          [Only tempStore] <- query_ conn "PRAGMA temp_store" :: IO [Only Int]
          [Only journalMode] <- query_ conn "PRAGMA journal_mode" :: IO [Only Text]
          busyTimeout `shouldBe` 5000
          foreignKeys `shouldBe` 1
          synchronous `shouldBe` 1 -- NORMAL
          tempStore `shouldBe` 2 -- MEMORY
          Text.toLower journalMode `shouldBe` "wal"

      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")

    -- | Track B §3.2: a brand-new database (no @schema_migrations@ rows
    -- at all yet) must never trigger the pre-migration auto-backup —
    -- 'Db.Migrations.hasPendingUpgrade' is what tells this apart from a
    -- genuine upgrade, deliberately not the db file's size (the "fresh-DB
    -- trap": @PRAGMA journal_mode = WAL@ already wrote a header to it by
    -- the time this check runs).
    it "creates zero pre-migration-*.db backups when opening a brand-new database" $ do
      tmpDir <- getTemporaryDirectory
      let dbPath = tmpDir </> "bucktracker-pool-fresh-test.db"
          backupsDir = tmpDir </> "backups"
      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")
      removeIfExists backupsDir

      bracket (createPool dbPath) closePool $ \_ -> pure ()

      backupsDirExists <- doesDirectoryExist backupsDir
      when backupsDirExists $ do
        files <- listDirectory backupsDir
        filter ("pre-migration-" `isPrefixOf`) files `shouldBe` []

      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")
      removeIfExists backupsDir

    -- | Track B §3.2: opening 'createPool' on a database that only has
    -- @0001_initial.sql@ applied (simulating an existing v0.1
    -- installation being upgraded) must snapshot it with a verified
    -- @backups\/pre-migration-*.db@ *before* 'Db.Migrations.runMigrations'
    -- applies @0002_import_index_and_constraints.sql@.
    it "backs up a database with a pending migration before applying it" $ do
      tmpDir <- getTemporaryDirectory
      let dbPath = tmpDir </> "bucktracker-pool-upgrade-test.db"
          backupsDir = tmpDir </> "backups"
      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")
      removeIfExists backupsDir

      migrationsDir <- (</> "migrations") <$> getDataDir
      bracket (open dbPath) close $ \conn -> do
        execute_
          conn
          "CREATE TABLE IF NOT EXISTS schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
        applyMigration conn migrationsDir "0001_initial.sql"

      totalMigrationFiles <- length <$> listDirectory migrationsDir
      bracket (createPool dbPath) closePool $ \pool -> do
        rows <- withConnection pool (`query_` "SELECT filename FROM schema_migrations") :: IO [Only String]
        -- 0001 (already applied above) + every other migration file
        -- that createPool's runMigrations just applied -- a literal
        -- count here goes stale every time a migration file is added
        -- (AUDIT-32 bumped the real count from 4 to 5).
        length rows `shouldBe` totalMigrationFiles

      backupFiles <- listDirectory backupsDir
      filter ("pre-migration-" `isPrefixOf`) backupFiles `shouldSatisfy` (not . null)

      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")
      removeIfExists backupsDir

    -- | @--init-db@ (AUDIT-25, app/Main.hs's 'runInitDb') is exactly
    -- 'createPool' followed by 'closePool' on a path that may not even
    -- exist yet — this verifies that flow actually leaves behind a
    -- database that 'openExistingForMaintenance' can then open clean,
    -- both for an integrity check and for a backup, without ever
    -- having to boot Warp.
    it "--init-db (createPool/closePool on a missing path) leaves a database that passes checkIntegrity and a backup" $ do
      tmpDir <- getTemporaryDirectory
      let dbPath = tmpDir </> "bucktracker-init-db-test.db"
          backupsDir = tmpDir </> "backups"
      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")
      removeIfExists backupsDir

      bracket (createPool dbPath) closePool (\_ -> pure ())

      integrityResult <- openExistingForMaintenance True dbPath checkIntegrity
      case integrityResult of
        Right (Right ()) -> pure ()
        other -> expectationFailure ("expected a clean integrity_check, got " <> show other)

      backupResult <- openExistingForMaintenance False dbPath (\conn -> createTimestampedBackup conn dbPath "manual" 20)
      case backupResult of
        Right (Right backupPath) -> doesFileExist backupPath `shouldReturn` True
        other -> expectationFailure ("expected a successful backup, got " <> show other)

      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")
      removeIfExists backupsDir

    describe "openExistingForMaintenance (AUDIT-25)" $ do
      it "returns Left (MissingDatabaseFile _) for a non-existent path, creating zero files" $ do
        tmpDir <- getTemporaryDirectory
        let dbPath = tmpDir </> "bucktracker-maintenance-missing-test.db"
        removeFileIfExists dbPath

        result <- openExistingForMaintenance True dbPath (\_ -> pure ())
        result `shouldBe` Left (MissingDatabaseFile dbPath)
        exists <- doesFileExist dbPath
        exists `shouldBe` False

      it "never switches journal_mode to WAL or runs migrations, unlike createPool" $ do
        tmpDir <- getTemporaryDirectory
        let dbPath = tmpDir </> "bucktracker-maintenance-no-migrate-test.db"
        removeFileIfExists dbPath
        removeFileIfExists (dbPath <> "-wal")
        removeFileIfExists (dbPath <> "-shm")
        -- A raw, schema-less database file (never through createPool) —
        -- the only way to tell "openExistingForMaintenance ran
        -- migrations" apart from "there was nothing to migrate" is to
        -- start from a file with no schema_migrations table at all.
        bracket (open dbPath) close (`execute_` "CREATE TABLE marker (id INTEGER PRIMARY KEY)")

        result <-
          openExistingForMaintenance False dbPath $ \conn -> do
            [Only journalMode] <- query_ conn "PRAGMA journal_mode" :: IO [Only Text]
            tables <- query_ conn "SELECT name FROM sqlite_master WHERE type = 'table'" :: IO [Only Text]
            pure (journalMode, tables)
        case result of
          Right (journalMode, tables) -> do
            Text.toLower journalMode `shouldNotBe` "wal"
            map (\(Only t) -> t) tables `shouldBe` ["marker"] -- no schema_migrations table ever appeared
          Left err -> expectationFailure ("expected Right, got " <> show err)

        removeFileIfExists dbPath
        removeFileIfExists (dbPath <> "-wal")
        removeFileIfExists (dbPath <> "-shm")

      it "read-only (query_only = ON) rejects a write through the connection" $ do
        tmpDir <- getTemporaryDirectory
        let dbPath = tmpDir </> "bucktracker-maintenance-readonly-test.db"
        removeFileIfExists dbPath
        bracket (createPool dbPath) closePool $ \pool -> do
          _ <- withConnection pool (\conn -> insertAccount conn "Checking" Checking "") >>= expectRight
          pure ()

        result <-
          openExistingForMaintenance True dbPath $ \conn ->
            try (execute_ conn "INSERT INTO accounts (name, type, archived_at) VALUES ('Hack', 'checking', NULL)") :: IO (Either SQLError ())
        case result of
          Right (Left _) -> pure () -- the write was rejected, as expected
          Right (Right ()) -> expectationFailure "expected the write to be rejected under query_only = ON"
          Left err -> expectationFailure ("expected Right, got " <> show err)

        removeFileIfExists dbPath
        removeFileIfExists (dbPath <> "-wal")
        removeFileIfExists (dbPath <> "-shm")

      it "does not apply a pending migration to the source DB (readOnly = False, matching --backup)" $ do
        tmpDir <- getTemporaryDirectory
        let dbPath = tmpDir </> "bucktracker-maintenance-pending-migration-test.db"
        removeFileIfExists dbPath
        migrationsDir <- (</> "migrations") <$> getDataDir
        bracket (open dbPath) close $ \conn -> do
          execute_
            conn
            "CREATE TABLE IF NOT EXISTS schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
          applyMigration conn migrationsDir "0001_initial.sql"

        result <- openExistingForMaintenance False dbPath (\conn -> query_ conn "SELECT filename FROM schema_migrations" :: IO [Only String])
        case result of
          Right rows -> length rows `shouldBe` 1 -- still only 0001 — 0002/0003/0004 were never applied
          Left err -> expectationFailure ("expected Right, got " <> show err)

        removeFileIfExists dbPath
        removeFileIfExists (dbPath <> "-wal")
        removeFileIfExists (dbPath <> "-shm")

removeIfExists :: FilePath -> IO ()
removeIfExists dir = do
  exists <- doesDirectoryExist dir
  when exists $ removeDirectoryRecursive dir

removeFileIfExists :: FilePath -> IO ()
removeFileIfExists path = do
  exists <- doesFileExist path
  when exists $ removeFile path

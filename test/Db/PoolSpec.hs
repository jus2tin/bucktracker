module Db.PoolSpec (spec) where

import Control.Exception (bracket)
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Only (Only), close, execute_, open, query_)
import Db.Account (listAccounts)
import Db.Migrations (applyMigration)
import Db.Pool (closePool, createPool, withConnection)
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
      if backupsDirExists
        then do
          files <- listDirectory backupsDir
          filter ("pre-migration-" `isPrefixOf`) files `shouldBe` []
        else pure () -- no backups/ directory at all is equally fine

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

      bracket (createPool dbPath) closePool $ \pool -> do
        rows <- withConnection pool (\conn -> query_ conn "SELECT filename FROM schema_migrations") :: IO [Only String]
        length rows `shouldBe` 4 -- 0001 (already applied) + 0002, 0003, and 0004 (just applied)

      backupFiles <- listDirectory backupsDir
      filter ("pre-migration-" `isPrefixOf`) backupFiles `shouldSatisfy` (not . null)

      removeFileIfExists dbPath
      removeFileIfExists (dbPath <> "-wal")
      removeFileIfExists (dbPath <> "-shm")
      removeIfExists backupsDir

removeIfExists :: FilePath -> IO ()
removeIfExists dir = do
  exists <- doesDirectoryExist dir
  if exists then removeDirectoryRecursive dir else pure ()

removeFileIfExists :: FilePath -> IO ()
removeFileIfExists path = do
  exists <- doesFileExist path
  if exists then removeFile path else pure ()

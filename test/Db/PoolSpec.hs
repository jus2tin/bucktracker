module Db.PoolSpec (spec) where

import Control.Exception (bracket, try)
import Control.Monad (when)
import Control.Monad.Except (ExceptT (..))
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Only (Only), SQLError, close, execute_, open, query_)
import Db.Account (insertAccount, listAccounts)
import Db.Backup (checkIntegrity, createTimestampedBackup, offlineStepPages, offlineYieldMicros)
import Db.Handle (wrapDbConn, wrapDbPool)
import Db.Pool (MaintenanceMode (MaintenanceReadOnly, MaintenanceReadWrite), MaintenanceOpenError (MissingDatabaseFile), closePool, createPool, openExistingForMaintenance, withConnection, withReadTx, withWriteTx, withWriteTxE, writeAsRead)
import Db.Setup (expectRight)
import Db.Sql (executeWrite, queryRead_, sqlExecute_, sqlQuery_)
import Domain.Types (AccountType (Checking))
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec =
  describe "createPool" $ do
    it "creates the parent directory of the db path if it doesn't exist yet" $
      withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
        let dbPath = tmpDir </> "nested" </> "test.db"

        bracket (createPool dbPath Nothing) closePool $ \pool -> do
          accounts <- withConnection pool (listAccounts . wrapDbConn)
          accounts `shouldBe` []

    -- | Track B §1.2 \/ Track 8: every pooled connection gets the same
    -- five pragmas, and the database file itself is switched into WAL
    -- mode once at pool creation.
    it "configures busy_timeout, foreign_keys, synchronous, temp_store, cache_size and WAL on every pooled connection" $
      withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
        let dbPath = tmpDir </> "bucktracker-pool-pragma-test.db"

        bracket (createPool dbPath Nothing) closePool $ \pool ->
          withConnection pool $ \conn -> do
            [Only busyTimeout] <- query_ conn "PRAGMA busy_timeout" :: IO [Only Int]
            [Only foreignKeys] <- query_ conn "PRAGMA foreign_keys" :: IO [Only Int]
            [Only synchronous] <- query_ conn "PRAGMA synchronous" :: IO [Only Int]
            [Only tempStore] <- query_ conn "PRAGMA temp_store" :: IO [Only Int]
            [Only cacheSize] <- query_ conn "PRAGMA cache_size" :: IO [Only Int]
            [Only journalMode] <- query_ conn "PRAGMA journal_mode" :: IO [Only Text]
            busyTimeout `shouldBe` 5000
            foreignKeys `shouldBe` 1
            synchronous `shouldBe` 1 -- NORMAL
            tempStore `shouldBe` 2 -- MEMORY
            cacheSize `shouldBe` (-16000) -- 16 MiB
            Text.toLower journalMode `shouldBe` "wal"

    -- | Track B §3.2: a brand-new database (no @schema_migrations@ rows
    -- at all yet) must never trigger the pre-migration auto-backup —
    -- 'Db.Migrations.hasPendingUpgrade' is what tells this apart from a
    -- genuine upgrade, deliberately not the db file's size (the "fresh-DB
    -- trap": @PRAGMA journal_mode = WAL@ already wrote a header to it by
    -- the time this check runs).
    it "creates zero pre-migration-*.db backups when opening a brand-new database" $
      withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
        let dbPath = tmpDir </> "bucktracker-pool-fresh-test.db"
            backupsDir = tmpDir </> "backups"

        bracket (createPool dbPath Nothing) closePool $ \_ -> pure ()

        backupsDirExists <- doesDirectoryExist backupsDir
        when backupsDirExists $ do
          files <- listDirectory backupsDir
          filter ("pre-migration-" `isPrefixOf`) files `shouldBe` []

    -- | Track B §3.2 (adapted for Track 8's single-file squash, then
    -- Track 9's own @0002_api_tokens_and_webhooks.sql@): opening
    -- 'createPool' on a database that has some *other*, already-applied
    -- migration on record but neither @0001_initial.sql@ nor
    -- @0002_api_tokens_and_webhooks.sql@ yet (simulating a genuine
    -- upgrade) must snapshot it with a verified
    -- @backups\/pre-migration-*.db@ *before* 'Db.Migrations.runMigrations'
    -- applies both still-pending files.
    it "backs up a database with a pending migration before applying it" $
      withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
        let dbPath = tmpDir </> "bucktracker-pool-upgrade-test.db"
            backupsDir = tmpDir </> "backups"

        bracket (open dbPath) close $ \conn -> do
          execute_
            conn
            "CREATE TABLE IF NOT EXISTS schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
          execute_
            conn
            "INSERT INTO schema_migrations (filename, applied_at) VALUES ('0000_placeholder.sql', datetime('now'))"

        bracket (createPool dbPath Nothing) closePool $ \pool -> do
          rows <- withConnection pool (`query_` "SELECT filename FROM schema_migrations") :: IO [Only String]
          -- The placeholder (already there) plus the three real
          -- migration files (0001_initial.sql, Track 9's own
          -- 0002_api_tokens_and_webhooks.sql, and AUDIT-46's
          -- 0003_category_group_role.sql) createPool's runMigrations
          -- just applied.
          length rows `shouldBe` 4

        backupFiles <- listDirectory backupsDir
        filter ("pre-migration-" `isPrefixOf`) backupFiles `shouldSatisfy` (not . null)

    -- | @--init-db@ (AUDIT-25, app/Main.hs's 'runInitDb') is exactly
    -- 'createPool' followed by 'closePool' on a path that may not even
    -- exist yet — this verifies that flow actually leaves behind a
    -- database that 'openExistingForMaintenance' can then open clean,
    -- both for an integrity check and for a backup, without ever
    -- having to boot Warp.
    it "--init-db (createPool/closePool on a missing path) leaves a database that passes checkIntegrity and a backup" $
      withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
        let dbPath = tmpDir </> "bucktracker-init-db-test.db"

        bracket (createPool dbPath Nothing) closePool (\_ -> pure ())

        integrityResult <- openExistingForMaintenance Nothing MaintenanceReadOnly dbPath checkIntegrity
        case integrityResult of
          Right (Right ()) -> pure ()
          other -> expectationFailure ("expected a clean integrity_check, got " <> show other)

        backupResult <-
          openExistingForMaintenance
            Nothing
            MaintenanceReadWrite
            dbPath
            (\conn -> createTimestampedBackup conn offlineStepPages offlineYieldMicros dbPath "manual" 20)
        case backupResult of
          Right (Right backupPath) -> doesFileExist backupPath `shouldReturn` True
          other -> expectationFailure ("expected a successful backup, got " <> show other)

    describe "openExistingForMaintenance (AUDIT-25)" $ do
      it "returns Left (MissingDatabaseFile _) for a non-existent path, creating zero files" $
        withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "bucktracker-maintenance-missing-test.db"

          result <- openExistingForMaintenance Nothing MaintenanceReadOnly dbPath (\_ -> pure ())
          result `shouldBe` Left (MissingDatabaseFile dbPath)
          exists <- doesFileExist dbPath
          exists `shouldBe` False

      it "never switches journal_mode to WAL or runs migrations, unlike createPool" $
        withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "bucktracker-maintenance-no-migrate-test.db"
          -- A raw, schema-less database file (never through createPool) —
          -- the only way to tell "openExistingForMaintenance ran
          -- migrations" apart from "there was nothing to migrate" is to
          -- start from a file with no schema_migrations table at all.
          bracket (open dbPath) close (`execute_` "CREATE TABLE marker (id INTEGER PRIMARY KEY)")

          result <-
            openExistingForMaintenance Nothing MaintenanceReadWrite dbPath $ \conn -> do
              [Only journalMode] <- sqlQuery_ conn "PRAGMA journal_mode" :: IO [Only Text]
              tables <- sqlQuery_ conn "SELECT name FROM sqlite_master WHERE type = 'table'" :: IO [Only Text]
              pure (journalMode, tables)
          case result of
            Right (journalMode, tables) -> do
              Text.toLower journalMode `shouldNotBe` "wal"
              map (\(Only t) -> t) tables `shouldBe` ["marker"] -- no schema_migrations table ever appeared
            Left err -> expectationFailure ("expected Right, got " <> show err)

      it "read-only (query_only = ON) rejects a write through the connection" $
        withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "bucktracker-maintenance-readonly-test.db"
          bracket (createPool dbPath Nothing) closePool $ \pool -> do
            _ <- withConnection pool (\conn -> insertAccount (wrapDbConn conn) "Checking" Checking "") >>= expectRight
            pure ()

          result <-
            openExistingForMaintenance Nothing MaintenanceReadOnly dbPath $ \conn ->
              try (sqlExecute_ conn "INSERT INTO accounts (name, type, archived_at) VALUES ('Hack', 'checking', NULL)") :: IO (Either SQLError ())
          case result of
            Right (Left _) -> pure () -- the write was rejected, as expected
            Right (Right ()) -> expectationFailure "expected the write to be rejected under query_only = ON"
            Left err -> expectationFailure ("expected Right, got " <> show err)

      it "read-write enforces foreign_keys = ON and rejects a child row with a nonexistent account_id" $
        withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "bucktracker-maintenance-fk-test.db"
          bracket (createPool dbPath Nothing) closePool $ \_ -> pure ()

          result <-
            openExistingForMaintenance Nothing MaintenanceReadWrite dbPath $ \conn -> do
              [Only foreignKeys] <- sqlQuery_ conn "PRAGMA foreign_keys" :: IO [Only Int]
              insertResult <-
                try
                  ( sqlExecute_
                      conn
                      "INSERT INTO transactions (account_id, date, payee, status, kind, amount) VALUES (999999, '2026-01-01', 'Ghost', 'uncleared', 'inflow', 100)"
                  ) ::
                  IO (Either SQLError ())
              pure (foreignKeys, insertResult)
          case result of
            Right (foreignKeys, insertResult) -> do
              foreignKeys `shouldBe` 1
              case insertResult of
                Left _ -> pure () -- the dangling-FK insert was rejected, as expected
                Right () -> expectationFailure "expected the dangling foreign-key insert to be rejected"
            Left err -> expectationFailure ("expected Right, got " <> show err)

      it "does not apply a pending migration to the source DB (MaintenanceReadWrite, matching --backup)" $
        withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "bucktracker-maintenance-pending-migration-test.db"
          -- A placeholder "already applied" row, deliberately leaving
          -- the one real migration file (post-squash, just
          -- "0001_initial.sql") unrecorded -- i.e. genuinely pending,
          -- the same convention 'Db.MigrationsSpec''s own
          -- "hasPendingUpgrade" tests use.
          bracket (open dbPath) close $ \conn -> do
            execute_
              conn
              "CREATE TABLE IF NOT EXISTS schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
            execute_
              conn
              "INSERT INTO schema_migrations (filename, applied_at) VALUES ('0000_placeholder.sql', datetime('now'))"

          result <- openExistingForMaintenance Nothing MaintenanceReadWrite dbPath (\conn -> sqlQuery_ conn "SELECT filename FROM schema_migrations" :: IO [Only String])
          case result of
            Right rows -> length rows `shouldBe` 1 -- still only the placeholder — the real migration was never applied
            Left err -> expectationFailure ("expected Right, got " <> show err)

    -- | AUDIT-47-F2: the pool-level read\/write capability tokens
    -- ("Db.Pool"'s own thin wrappers around "Db.Tx"'s, for a caller like
    -- "Api.Mcp"\/"Infra.Webhook" that only ever holds a
    -- 'Db.Handle.DbPool', never an already-checked-out
    -- 'Db.Handle.DbConn') — commit, 'writeAsRead', and a 'Left' rollback,
    -- each verified against a real file-backed pool so a later
    -- 'withReadTx' genuinely observes a separate borrowed connection.
    describe "withReadTx / withWriteTx / withWriteTxE / writeAsRead (AUDIT-47-F2)" $ do
      it "withWriteTx commits a write that a later withReadTx can read back" $
        withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "bucktracker-pool-writetx-commit-test.db"

          bracket (createPool dbPath Nothing) closePool $ \rawPool -> do
            let pool = wrapDbPool Nothing rawPool
            withWriteTx pool $ \tx ->
              executeWrite tx "INSERT INTO accounts (name, type, archived_at) VALUES (?, 'checking', NULL)" (Only ("Checking" :: Text))
            names <- withReadTx pool $ \tx -> queryRead_ tx "SELECT name FROM accounts ORDER BY id" :: IO [Only Text]
            map (\(Only n) -> n) names `shouldBe` ["Checking"]

      it "writeAsRead lets a WriteTx's own uncommitted write be read back inside that same transaction" $
        withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "bucktracker-pool-writeasread-test.db"

          bracket (createPool dbPath Nothing) closePool $ \rawPool -> do
            let pool = wrapDbPool Nothing rawPool
            seenInsideTx <-
              withWriteTx pool $ \tx -> do
                executeWrite tx "INSERT INTO accounts (name, type, archived_at) VALUES (?, 'checking', NULL)" (Only ("Savings" :: Text))
                queryRead_ (writeAsRead tx) "SELECT name FROM accounts ORDER BY id" :: IO [Only Text]
            map (\(Only n) -> n) seenInsideTx `shouldBe` ["Savings"]

      it "withWriteTxE rolls back every write so far when the action returns Left, without throwing" $
        withSystemTempDirectory "bucktracker-pool-test" $ \tmpDir -> do
          let dbPath = tmpDir </> "bucktracker-pool-writetxe-rollback-test.db"

          bracket (createPool dbPath Nothing) closePool $ \rawPool -> do
            let pool = wrapDbPool Nothing rawPool
            result <-
              withWriteTxE pool $ \tx ->
                ExceptT $ do
                  executeWrite tx "INSERT INTO accounts (name, type, archived_at) VALUES (?, 'checking', NULL)" (Only ("Rolled Back" :: Text))
                  pure (Left "nope" :: Either Text ())
            result `shouldBe` Left "nope"
            names <- withReadTx pool $ \tx -> queryRead_ tx "SELECT name FROM accounts ORDER BY id" :: IO [Only Text]
            names `shouldBe` []

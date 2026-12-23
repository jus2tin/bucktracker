module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as Text
import Database.SQLite.Simple (Only (Only), close, execute, execute_, open, query_)
import Database.SQLite.TxCap.Backup (backupTo, checkIntegrity, onlineStepPages, onlineYieldMicros)
import Database.SQLite.TxCap.Error (CorruptDatabaseRow (..), requireJust, requireRight)
import Database.SQLite.TxCap.Handle (wrapDbConn, wrapDbPool)
import Database.SQLite.TxCap.Migrations (applyMigration, runMigrationsFrom)
import Database.SQLite.TxCap.Pool (closePool, createPoolWith, defaultPoolConfigFor, withReadTx, withWriteTx)
import Database.SQLite.TxCap.Sql (executeWrite_, queryRead_)
import Database.SQLite.TxCap.Tx (withImmediateTransaction, withWriteTxE, writeAsRead)
import Database.SQLite.TxCap.Exec (sqlExecute, sqlExecute_, sqlQuery_)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "Database.SQLite.TxCap.Pool / Tx / Sql: a file-backed pool" $
    it "withWriteTx commits, writeAsRead reads the write back intra-transaction, and a later withReadTx observes it" $
      withSystemTempDirectory "sqlite-tx-cap-pool" $ \dir -> do
        let dbPath = dir </> "test.db"
            migrationsDir = dir </> "migrations"
        createDirectoryIfMissing True migrationsDir
        writeFile (migrationsDir </> "0001_init.sql") "CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT NOT NULL) STRICT;"
        pool <- createPoolWith (defaultPoolConfigFor dbPath migrationsDir)
        let dbPool = wrapDbPool Nothing pool
        withWriteTx dbPool $ \wtx -> do
          executeWrite_ wtx "INSERT INTO items (name) VALUES ('alpha')"
          midRows <- queryRead_ (writeAsRead wtx) "SELECT name FROM items" :: IO [Only Text.Text]
          midRows `shouldBe` [Only "alpha"]
        afterRows <- withReadTx dbPool $ \rtx -> queryRead_ rtx "SELECT name FROM items" :: IO [Only Text.Text]
        afterRows `shouldBe` [Only "alpha"]
        closePool pool

  describe "Database.SQLite.TxCap.Tx: rollback" $ do
    it "withWriteTxE rolls back and returns Left when the action itself returns Left, never committing the write" $ do
      conn <- wrapDbConn <$> open ":memory:"
      sqlExecute_ conn "CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT NOT NULL) STRICT"
      result <-
        withWriteTxE
          conn
          ( \wtx -> do
              liftIO (executeWrite_ wtx "INSERT INTO items (name) VALUES ('rolled-back')")
              throwError ("boom" :: String)
          ) ::
          IO (Either String ())
      result `shouldBe` Left "boom"
      rows <- sqlQuery_ conn "SELECT name FROM items" :: IO [Only Text.Text]
      rows `shouldBe` []

    it "withImmediateTransaction rolls back on a COMMIT-time deferred foreign-key violation" $ do
      conn <- wrapDbConn <$> open ":memory:"
      sqlExecute_ conn "PRAGMA foreign_keys = ON"
      sqlExecute_ conn "CREATE TABLE parent (id INTEGER PRIMARY KEY) STRICT"
      sqlExecute_ conn "CREATE TABLE child (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent(id)) STRICT"
      let brokenInsert =
            withImmediateTransaction conn $ do
              sqlExecute_ conn "PRAGMA defer_foreign_keys = ON"
              sqlExecute conn "INSERT INTO child (parent_id) VALUES (?)" (Only (999 :: Int))
      attempt <- try brokenInsert :: IO (Either SomeException ())
      case attempt of
        Left _ -> pure ()
        Right () -> expectationFailure "expected the deferred foreign-key violation to fail the COMMIT"
      rows <- sqlQuery_ conn "SELECT id FROM child" :: IO [Only Int]
      rows `shouldBe` []
      -- the connection must still be usable (no transaction left open):
      sqlExecute conn "INSERT INTO parent (id) VALUES (?)" (Only (1 :: Int))
      sqlExecute conn "INSERT INTO child (id, parent_id) VALUES (?, ?)" (2 :: Int, 1 :: Int)
      finalRows <- sqlQuery_ conn "SELECT id FROM child" :: IO [Only Int]
      finalRows `shouldBe` [Only 2]

  describe "Database.SQLite.TxCap.Error" $ do
    it "requireRight throws CorruptDatabaseRow carrying the exact table/rowId/detail on Left" $ do
      result <- try (requireRight "accounts" (Just 5) "name" (Left () :: Either () Int)) :: IO (Either CorruptDatabaseRow Int)
      case result of
        Left err -> (err.table, err.rowId, err.detail) `shouldBe` ("accounts", Just 5, "name")
        Right _  -> expectationFailure "expected requireRight to throw"

    it "requireJust throws CorruptDatabaseRow carrying the exact table/rowId/detail on Nothing" $ do
      result <- try (requireJust "categories" Nothing "archived_at" (Nothing :: Maybe Int)) :: IO (Either CorruptDatabaseRow Int)
      case result of
        Left err -> (err.table, err.rowId, err.detail) `shouldBe` ("categories", Nothing, "archived_at")
        Right _  -> expectationFailure "expected requireJust to throw"

  describe "Database.SQLite.TxCap.Migrations" $ do
    it "runMigrationsFrom applies every numbered .sql file, in filename order" $
      withSystemTempDirectory "sqlite-tx-cap-migrations" $ \dir -> do
        let migrationsDir = dir </> "migrations"
        createDirectoryIfMissing True migrationsDir
        writeFile (migrationsDir </> "0001_init.sql") "CREATE TABLE a (id INTEGER PRIMARY KEY) STRICT;"
        writeFile (migrationsDir </> "0002_second.sql") "CREATE TABLE b (id INTEGER PRIMARY KEY) STRICT;"
        conn <- wrapDbConn <$> open ":memory:"
        runMigrationsFrom migrationsDir conn
        appliedCount <- sqlQuery_ conn "SELECT filename FROM schema_migrations" :: IO [Only Text.Text]
        length appliedCount `shouldBe` 2
        -- both tables genuinely exist, not just recorded as applied:
        _ <- sqlQuery_ conn "SELECT id FROM a" :: IO [Only Int]
        _ <- sqlQuery_ conn "SELECT id FROM b" :: IO [Only Int]
        pure ()

    it "re-enables PRAGMA foreign_keys via `finally`, even when a REQUIRES-FOREIGN-KEYS-OFF migration itself throws" $ do
      conn <- open ":memory:"
      execute_ conn "PRAGMA foreign_keys = ON"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      withSystemTempDirectory "sqlite-tx-cap-fk-rebuild" $ \dir -> do
        let fileName = "0001_broken_rebuild.sql"
        writeFile (dir </> fileName) "-- REQUIRES-FOREIGN-KEYS-OFF\nSELECT * FROM this_table_does_not_exist;"
        -- The broken statement itself fails as a plain SQLError (direct-sqlite's
        -- Raw.exec), not as a typed 'MigrationError' — same as the bucktracker
        -- regression this mirrors.
        result <- try (applyMigration (wrapDbConn conn) dir fileName) :: IO (Either SomeException ())
        case result of
          Left _  -> pure ()
          Right () -> expectationFailure "expected the deliberately-broken migration to throw"
      foreignKeysPragma <- query_ conn "PRAGMA foreign_keys" :: IO [Only Int]
      foreignKeysPragma `shouldBe` [Only 1]
      close conn

  describe "Database.SQLite.TxCap.Backup" $
    it "backupTo produces a copy that checkIntegrity verifies, with the source data intact" $
      withSystemTempDirectory "sqlite-tx-cap-backup" $ \dir -> do
        let sourcePath = dir </> "source.db"
            destPath = dir </> "backup.db"
        sourceConn <- open sourcePath
        execute_ sourceConn "CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT NOT NULL) STRICT"
        execute sourceConn "INSERT INTO items (name) VALUES (?)" (Only ("alpha" :: Text.Text))
        result <- backupTo (wrapDbConn sourceConn) onlineStepPages onlineYieldMicros sourcePath destPath
        result `shouldBe` Right ()
        close sourceConn
        destConn <- open destPath
        verified <- checkIntegrity (wrapDbConn destConn)
        verified `shouldBe` Right ()
        rows <- query_ destConn "SELECT name FROM items" :: IO [Only Text.Text]
        rows `shouldBe` [Only "alpha"]
        close destConn

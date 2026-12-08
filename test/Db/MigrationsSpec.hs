module Db.MigrationsSpec (spec) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple (Connection, Only (Only), execute, execute_, open, query_)
import Db.Migrations (InvalidMigrationEncoding, applyMigration, hasPendingUpgrade, runMigrations)
import Db.Setup (withTestDb)
import Paths_bucktracker (getDataDir)
import System.Directory (getTemporaryDirectory, listDirectory)
import System.FilePath (takeExtension, takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile)
import Test.Hspec

-- | The number of @.sql@ files under @migrations/@, counted the same
-- way 'Db.Migrations.runMigrations' itself discovers them -- so this
-- spec never again hardcodes a count that silently goes stale the next
-- time a migration is added (it did, at a fixed @4@, until AUDIT-32).
expectedMigrationCount :: IO Int
expectedMigrationCount = do
  migrationsDir <- (</> "migrations") <$> getDataDir
  length . filter (\f -> takeExtension f == ".sql") <$> listDirectory migrationsDir

spec :: Spec
spec = do
  around withTestDb $
    describe "runMigrations" $ do
      it "leaves every migration file applied behind" $ \conn -> do
        expected <- expectedMigrationCount
        rows <- query_ conn "SELECT filename FROM schema_migrations" :: IO [Only String]
        length rows `shouldBe` expected

      it "is idempotent: running it a second time changes nothing and doesn't fail" $ \conn -> do
        runMigrations conn -- withTestDb already ran it once; this is the second time
        expected <- expectedMigrationCount
        rows <- query_ conn "SELECT filename FROM schema_migrations" :: IO [Only String]
        length rows `shouldBe` expected

  describe "applyMigration (H-4 regression: explicit UTF-8, not the system locale)" $ do
    it "applies a file containing multi-byte UTF-8 content (e.g. an accented character) without failing" $ do
      conn <- openWithMigrationsTable
      (dir, fileName) <- tempMigrationFile (encodeUtf8 (Text.pack "-- caf\233, \167\n"))
      applyMigration conn dir fileName `shouldReturn` ()

    it "rejects a file that isn't valid UTF-8 with InvalidMigrationEncoding, instead of silently mis-decoding it" $ do
      conn <- openWithMigrationsTable
      (dir, fileName) <- tempMigrationFile (BS.pack [0xFF, 0xFE, 0x00])
      result <- try (applyMigration conn dir fileName) :: IO (Either InvalidMigrationEncoding ())
      result `shouldSatisfy` isLeftEncodingError

  describe "hasPendingUpgrade (Track B §3.2: the pre-migration auto-backup trigger)" $ do
    it "is False on a brand-new database with no schema_migrations rows at all (the fresh-DB trap)" $ do
      conn <- open ":memory:"
      hasPendingUpgrade conn `shouldReturn` False

    it "is False once every migration file is already applied" $
      withTestDb (\conn -> hasPendingUpgrade conn `shouldReturn` False)

    it "is True once some migrations are applied but a newer migration file isn't yet" $ do
      conn <- openWithMigrationsTable
      now <- getCurrentTime
      execute conn "INSERT INTO schema_migrations (filename, applied_at) VALUES (?, ?)" ("0001_initial.sql" :: Text.Text, now)
      hasPendingUpgrade conn `shouldReturn` True

  around withTestDb $
    describe "0005_schema_check_constraints.sql triggers (AUDIT-32)" $ do
      describe "non-empty trimmed name" $ do
        it "rejects inserting an account with a whitespace-only name" $ \conn ->
          shouldThrowSqlError (insertAccount conn "   ")

        it "rejects inserting an account with a tab-only name (SQLite's trim() only strips spaces by default)" $ \conn ->
          shouldThrowSqlError (insertAccount conn "\t\t")

        it "rejects updating an account's name to whitespace-only" $ \conn -> do
          insertAccount conn "Checking"
          shouldThrowSqlError (updateAccountName conn 1 "   ")

        it "rejects inserting a category_group with an empty name" $ \conn ->
          shouldThrowSqlError (insertCategoryGroup conn "")

        it "rejects updating a category_group's name to empty" $ \conn -> do
          insertCategoryGroup conn "Bills"
          shouldThrowSqlError (updateCategoryGroupName conn 1 "")

        it "rejects inserting a category with a whitespace-only name" $ \conn -> do
          insertCategoryGroup conn "Bills"
          shouldThrowSqlError (insertCategory conn 1 "   ")

        it "rejects updating a category's name to whitespace-only" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError (updateCategoryName conn 1 " ")

        it "still allows a legitimate non-empty name" $ \conn ->
          insertAccount conn "Checking" `shouldReturn` ()

      describe "assignments.year BETWEEN 1900 AND 2200" $ do
        it "rejects inserting an assignment with year 1800" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError (insertAssignment conn 1 1800 1)

        it "rejects inserting an assignment with year 2300" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError (insertAssignment conn 1 2300 1)

        it "rejects updating an assignment's year out of range" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          insertAssignment conn 1 2024 1
          shouldThrowSqlError (updateAssignmentYear conn 1 1800)

        it "still allows a legitimate in-range year" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          insertAssignment conn 1 2024 1 `shouldReturn` ()

      describe "transactions: no self-transfer" $ do
        it "rejects inserting a transfer leg whose counterpart is its own account" $ \conn -> do
          insertAccount conn "Checking"
          insertTransfer conn 1
          shouldThrowSqlError (insertTransferLeg conn 1 1 1)

        it "rejects updating a transfer leg's counterpart to its own account" $ \conn -> do
          insertAccount conn "Checking"
          insertAccount conn "Savings"
          insertTransfer conn 1
          insertTransferLeg conn 1 1 2
          shouldThrowSqlError (updateTransactionCounterpart conn 1 1)

        it "still allows a legitimate transfer between two different accounts" $ \conn -> do
          insertAccount conn "Checking"
          insertAccount conn "Savings"
          insertTransfer conn 1
          insertTransferLeg conn 1 1 2 `shouldReturn` ()

  describe "0006_ux_ordering_and_reconciled_at.sql (Track UX Step UX-1)" $ do
    it "backfills sort_order = id for pre-existing category_groups/categories rows, and defaults accounts.last_reconciled_at to NULL" $ do
      conn <- open ":memory:"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      migrationsDir <- (</> "migrations") <$> getDataDir
      earlierFiles <- priorMigrationFiles migrationsDir
      forM_ earlierFiles (applyMigration conn migrationsDir)
      -- Rows inserted *before* 0006 ever runs, so this exercises the
      -- migration's own backfill UPDATE, not just the new column's
      -- DEFAULT (which a freshly-inserted row after 0006 would hit
      -- instead).
      insertAccount conn "Checking"
      insertCategoryGroup conn "Bills"
      insertCategory conn 1 "Rent"
      applyMigration conn migrationsDir "0006_ux_ordering_and_reconciled_at.sql"
      groupRows <- query_ conn "SELECT id, sort_order FROM category_groups" :: IO [(Int, Int)]
      groupRows `shouldBe` [(1, 1)]
      catRows <- query_ conn "SELECT id, sort_order FROM categories" :: IO [(Int, Int)]
      catRows `shouldBe` [(1, 1)]
      reconciledAt <- query_ conn "SELECT last_reconciled_at FROM accounts WHERE id = 1" :: IO [Only (Maybe Text.Text)]
      reconciledAt `shouldBe` [Only Nothing]

  describe "0012_credit_card_accounts.sql (Step SET-4: the accounts table rebuild)" $ do
    it "preserves every pre-existing account row and its foreign-key references across the rebuild" $ do
      conn <- open ":memory:"
      execute_ conn "PRAGMA foreign_keys = ON"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      migrationsDir <- (</> "migrations") <$> getDataDir
      earlierFiles <- migrationsBefore migrationsDir "0012_credit_card_accounts.sql"
      forM_ earlierFiles (applyMigration conn migrationsDir)
      -- A real row with real children referencing it *before* the
      -- rebuild -- the exact FK (transactions.account_id) that could
      -- never survive DROP TABLE accounts without the
      -- PRAGMA foreign_keys = OFF dance (Db.Migrations.applyMigration).
      execute_ conn "INSERT INTO accounts (id, name, type, iban, last_reconciled_at) VALUES (1, 'Checking', 'checking', 'NL91ABNA0417164300', '2026-01-01')"
      execute_ conn
        "INSERT INTO transactions (account_id, date, payee, status, kind, amount) \
        \VALUES (1, '2026-01-01', 'Opening', 'cleared', 'inflow', 10000)"

      applyMigration conn migrationsDir "0012_credit_card_accounts.sql" `shouldReturn` ()

      accountRows <-
        query_ conn "SELECT id, name, type, iban, last_reconciled_at, payment_category_id FROM accounts"
          :: IO [(Int, Text.Text, Text.Text, Maybe Text.Text, Maybe Text.Text, Maybe Int)]
      accountRows `shouldBe` [(1, "Checking", "checking", Just "NL91ABNA0417164300", Just "2026-01-01", Nothing)]
      txRows <- query_ conn "SELECT account_id FROM transactions" :: IO [Only Int]
      txRows `shouldBe` [Only 1]
      violations <- query_ conn "PRAGMA foreign_key_check" :: IO [(Text.Text, Int, Text.Text, Int)]
      violations `shouldBe` []

    it "rejects a credit_card row with no payment_category_id, and a non-credit_card row with one" $ do
      conn <- open ":memory:"
      execute_ conn "PRAGMA foreign_keys = ON"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      migrationsDir <- (</> "migrations") <$> getDataDir
      earlierFiles <- migrationsBefore migrationsDir "0012_credit_card_accounts.sql"
      forM_ earlierFiles (applyMigration conn migrationsDir)
      applyMigration conn migrationsDir "0012_credit_card_accounts.sql"

      shouldThrowSqlError (execute_ conn "INSERT INTO accounts (name, type) VALUES ('ICS Visa', 'credit_card')")

      execute_ conn "INSERT INTO category_groups (name) VALUES ('Credit Card Payments')"
      execute_ conn "INSERT INTO categories (group_id, name) VALUES (1, 'ICS Visa Payment')"
      shouldThrowSqlError (execute_ conn "INSERT INTO accounts (name, type, payment_category_id) VALUES ('Checking', 'checking', 1)")

      execute_ conn "INSERT INTO accounts (name, type, payment_category_id) VALUES ('ICS Visa', 'credit_card', 1)" `shouldReturn` ()

    it "still enforces the non-empty name trigger on the rebuilt table" $ do
      conn <- open ":memory:"
      execute_ conn "PRAGMA foreign_keys = ON"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      migrationsDir <- (</> "migrations") <$> getDataDir
      earlierFiles <- migrationsBefore migrationsDir "0012_credit_card_accounts.sql"
      forM_ earlierFiles (applyMigration conn migrationsDir)
      applyMigration conn migrationsDir "0012_credit_card_accounts.sql"
      shouldThrowSqlError (execute_ conn "INSERT INTO accounts (name, type) VALUES ('   ', 'checking')")

  describe "applyMigration (AUDIT SET4-02: PRAGMA foreign_keys is always restored, even when a rebuild migration fails)" $
    it "re-enables PRAGMA foreign_keys via `finally`, even when a REQUIRES-FOREIGN-KEYS-OFF migration itself throws a SQL error" $ do
      conn <- open ":memory:"
      execute_ conn "PRAGMA foreign_keys = ON"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      (dir, fileName) <-
        tempMigrationFile (encodeUtf8 (Text.pack "-- REQUIRES-FOREIGN-KEYS-OFF\nSELECT * FROM this_table_does_not_exist;"))
      result <- try (applyMigration conn dir fileName) :: IO (Either SomeException ())
      case result of
        Left _  -> pure ()
        Right _ -> expectationFailure "expected the deliberately-broken migration to throw"
      foreignKeysPragma <- query_ conn "PRAGMA foreign_keys" :: IO [Only Int]
      foreignKeysPragma `shouldBe` [Only 1]

-- | A bare connection with just the @schema_migrations@ table that
-- 'applyMigration' writes to — everything 'runMigrations' itself would
-- normally create first, without going through the real migrations
-- (these tests are only about the file-reading step, not the schema).
openWithMigrationsTable :: IO Connection
openWithMigrationsTable = do
  conn <- open ":memory:"
  execute_
    conn
    "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
  pure conn

isLeftEncodingError :: Either InvalidMigrationEncoding () -> Bool
isLeftEncodingError (Left _) = True
isLeftEncodingError (Right _) = False

-- | Asserts that the given action throws (any exception) -- the
-- triggers in 0005_schema_check_constraints.sql reject via SQLite's
-- own @RAISE(ABORT, ...)@, which direct-sqlite surfaces as a plain
-- 'Database.SQLite3.SQLError', not a typed domain exception (these are
-- the last line of schema-level defence, below the already-typed
-- 'Domain.Error' validation the API/domain layers go through first).
shouldThrowSqlError :: IO () -> IO ()
shouldThrowSqlError action = do
  result <- try action :: IO (Either SomeException ())
  result `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft (Right _) = False

insertAccount :: Connection -> Text.Text -> IO ()
insertAccount conn name =
  execute conn "INSERT INTO accounts (name, type) VALUES (?, 'checking')" (Only name)

updateAccountName :: Connection -> Int -> Text.Text -> IO ()
updateAccountName conn accId name =
  execute conn "UPDATE accounts SET name = ? WHERE id = ?" (name, accId)

insertCategoryGroup :: Connection -> Text.Text -> IO ()
insertCategoryGroup conn name =
  execute conn "INSERT INTO category_groups (name) VALUES (?)" (Only name)

updateCategoryGroupName :: Connection -> Int -> Text.Text -> IO ()
updateCategoryGroupName conn groupId name =
  execute conn "UPDATE category_groups SET name = ? WHERE id = ?" (name, groupId)

insertCategory :: Connection -> Int -> Text.Text -> IO ()
insertCategory conn groupId name =
  execute conn "INSERT INTO categories (group_id, name) VALUES (?, ?)" (groupId, name)

updateCategoryName :: Connection -> Int -> Text.Text -> IO ()
updateCategoryName conn catId name =
  execute conn "UPDATE categories SET name = ? WHERE id = ?" (name, catId)

insertAssignment :: Connection -> Int -> Int -> Int -> IO ()
insertAssignment conn catId year month =
  execute
    conn
    "INSERT INTO assignments (category_id, year, month, amount) VALUES (?, ?, ?, 0)"
    (catId, year, month)

updateAssignmentYear :: Connection -> Int -> Int -> IO ()
updateAssignmentYear conn assignmentId year =
  execute conn "UPDATE assignments SET year = ? WHERE id = ?" (year, assignmentId)

insertTransfer :: Connection -> Int -> IO ()
insertTransfer conn transferId =
  execute conn "INSERT INTO transfers (id, created_at) VALUES (?, datetime('now'))" (Only transferId)

-- | One leg of a transfer -- deliberately lets the caller pass
-- @accountId == counterpartAccountId@ so the self-transfer tests above
-- can exercise the trigger directly at the SQL layer.
insertTransferLeg :: Connection -> Int -> Int -> Int -> IO ()
insertTransferLeg conn transferId accountId counterpartAccountId =
  execute
    conn
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id) \
    \VALUES (?, '2024-01-01', 'Transfer', 'cleared', 'transfer', 100, ?, ?)"
    (accountId, transferId, counterpartAccountId)

updateTransactionCounterpart :: Connection -> Int -> Int -> IO ()
updateTransactionCounterpart conn transactionId counterpartAccountId =
  execute
    conn
    "UPDATE transactions SET counterpart_account_id = ? WHERE id = ?"
    (counterpartAccountId, transactionId)

-- | Every @.sql@ file under @migrations/@ that sorts before 0006, in
-- filename order — discovered the same way 'Db.Migrations.runMigrations'
-- does (never a hardcoded list that would silently go stale the next
-- time an earlier migration is added, same convention as
-- 'expectedMigrationCount').
priorMigrationFiles :: FilePath -> IO [FilePath]
priorMigrationFiles migrationsDir = migrationsBefore migrationsDir "0006_ux_ordering_and_reconciled_at.sql"

-- | Like 'priorMigrationFiles', generalized to any cutoff filename (Step
-- SET-4's own 0012 rebuild tests): every @.sql@ file under
-- @migrations/@ that sorts strictly before @cutoff@, in filename order.
migrationsBefore :: FilePath -> FilePath -> IO [FilePath]
migrationsBefore migrationsDir cutoff =
  sort . filter (\f -> takeExtension f == ".sql" && f < cutoff) <$> listDirectory migrationsDir

tempMigrationFile :: BS.ByteString -> IO (FilePath, FilePath)
tempMigrationFile contents = do
  tmpDir <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile tmpDir "bucktracker-migration-test.sql"
  BS.hPut handle contents
  hClose handle
  pure (tmpDir, takeFileName path)

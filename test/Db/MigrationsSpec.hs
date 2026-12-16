module Db.MigrationsSpec (spec) where

import Control.Exception (SomeException, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.Either (isRight)
import Data.List (sort)
import Data.String (fromString)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple (Connection, Only (Only), execute, execute_, open, query_)
import Db.Handle (wrapDbConn)
import Db.Migrations (InvalidMigrationEncoding, LegacyPreSquashDatabase, applyMigration, hasPendingUpgrade, runMigrations)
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
        runMigrations (wrapDbConn conn) -- withTestDb already ran it once; this is the second time
        expected <- expectedMigrationCount
        rows <- query_ conn "SELECT filename FROM schema_migrations" :: IO [Only String]
        length rows `shouldBe` expected

  describe "applyMigration (H-4 regression: explicit UTF-8, not the system locale)" $ do
    it "applies a file containing multi-byte UTF-8 content (e.g. an accented character) without failing" $ do
      conn <- openWithMigrationsTable
      (dir, fileName) <- tempMigrationFile (encodeUtf8 (Text.pack "-- caf\233, \167\n"))
      applyMigration (wrapDbConn conn) dir fileName `shouldReturn` ()

    it "rejects a file that isn't valid UTF-8 with InvalidMigrationEncoding, instead of silently mis-decoding it" $ do
      conn <- openWithMigrationsTable
      (dir, fileName) <- tempMigrationFile (BS.pack [0xFF, 0xFE, 0x00])
      result <- try (applyMigration (wrapDbConn conn) dir fileName) :: IO (Either InvalidMigrationEncoding ())
      result `shouldSatisfy` isLeftEncodingError

  describe "hasPendingUpgrade (Track B §3.2: the pre-migration auto-backup trigger)" $ do
    it "is False on a brand-new database with no schema_migrations rows at all (the fresh-DB trap)" $ do
      conn <- open ":memory:"
      hasPendingUpgrade (wrapDbConn conn) `shouldReturn` False

    it "is False once every migration file is already applied" $
      withTestDb (\conn -> hasPendingUpgrade (wrapDbConn conn) `shouldReturn` False)

    it "is True once some migration has run but the real migration file isn't recorded as applied yet" $ do
      conn <- openWithMigrationsTable
      now <- getCurrentTime
      -- A filename that will never match any real file under
      -- migrations/ (post-squash, that's just "0001_initial.sql") --
      -- enough to make 'appliedMigrations' non-empty (so this isn't
      -- mistaken for the fresh-DB case above) while still leaving the
      -- one real migration file unrecorded, i.e. genuinely pending.
      execute conn "INSERT INTO schema_migrations (filename, applied_at) VALUES (?, ?)" ("0000_placeholder.sql" :: Text.Text, now)
      hasPendingUpgrade (wrapDbConn conn) `shouldReturn` True

  describe "runMigrations rejects a legacy pre-squash database (Track 8)" $ do
    it "throws LegacyPreSquashDatabase when schema_migrations already names a pre-squash 0002..0012 filename" $ do
      conn <- open ":memory:"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      now <- getCurrentTime
      execute conn "INSERT INTO schema_migrations (filename, applied_at) VALUES (?, ?)" ("0005_schema_check_constraints.sql" :: Text.Text, now)
      result <- try (runMigrations (wrapDbConn conn)) :: IO (Either LegacyPreSquashDatabase ())
      result `shouldSatisfy` isLeftLegacy

    it "AUDIT T8-01: does not reject a later track's own 0002_*.sql as legacy just because its numeric prefix overlaps" $ do
      conn <- open ":memory:"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      now <- getCurrentTime
      execute conn "INSERT INTO schema_migrations (filename, applied_at) VALUES (?, ?)" ("0001_initial.sql" :: Text.Text, now)
      execute
        conn
        "INSERT INTO schema_migrations (filename, applied_at) VALUES (?, ?)"
        ("0002_api_tokens_and_webhooks.sql" :: Text.Text, now)
      result <- try (runMigrations (wrapDbConn conn)) :: IO (Either LegacyPreSquashDatabase ())
      result `shouldSatisfy` isRight

  describe "applyMigration (AUDIT SET4-02: PRAGMA foreign_keys is always restored, even when a rebuild migration fails)" $
    it "re-enables PRAGMA foreign_keys via `finally`, even when a REQUIRES-FOREIGN-KEYS-OFF migration itself throws a SQL error" $ do
      conn <- open ":memory:"
      execute_ conn "PRAGMA foreign_keys = ON"
      execute_ conn "CREATE TABLE schema_migrations (filename TEXT PRIMARY KEY, applied_at TEXT NOT NULL)"
      (dir, fileName) <-
        tempMigrationFile (encodeUtf8 (Text.pack "-- REQUIRES-FOREIGN-KEYS-OFF\nSELECT * FROM this_table_does_not_exist;"))
      result <- try (applyMigration (wrapDbConn conn) dir fileName) :: IO (Either SomeException ())
      case result of
        Left _  -> pure ()
        Right _ -> expectationFailure "expected the deliberately-broken migration to throw"
      foreignKeysPragma <- query_ conn "PRAGMA foreign_keys" :: IO [Only Int]
      foreignKeysPragma `shouldBe` [Only 1]

  around withTestDb $
    describe "sqlite_master structural assertions (Track 8: STRICT / WITHOUT ROWID / foreign_keys)" $ do
      it "PRAGMA foreign_keys is enabled" $ \conn -> do
        [Only fk] <- query_ conn "PRAGMA foreign_keys" :: IO [Only Int]
        fk `shouldBe` 1

      it "every user table carries STRICT" $ \conn -> do
        -- Leading space deliberately: a bare "STRICT" needle is also a
        -- substring of "RESTRICT" (every "ON DELETE RESTRICT" FK), which
        -- would make this pass even for a table missing the real,
        -- space-preceded "STRICT" keyword after its closing paren.
        notStrict <- tablesMissing conn " STRICT"
        notStrict `shouldBe` []

      it "every composite lookup table carries WITHOUT ROWID" $ \conn -> do
        rows <- query_ conn "SELECT name, sql FROM sqlite_master WHERE type = 'table'" :: IO [(Text.Text, Text.Text)]
        let withoutRowid = [name' | (name', sql') <- rows, "WITHOUT ROWID" `Text.isInfixOf` sql']
        -- The exact set of composite/lookup tables the v1 squash moved
        -- onto a clustered WITHOUT ROWID primary key (schema-squash-v1
        -- spec §2): everything else stays an ordinary rowid table.
        sort withoutRowid `shouldBe` sort ["category_goals", "assignments", "forecast_rule_overrides", "forecast_account_rates", "schema_migrations"]

  around withTestDb $
    describe "PRAGMA foreign_key_list (Track 8: every child table has an explicit ON DELETE action)" $ do
      it "categories.group_id -> category_groups ON DELETE RESTRICT" $ \conn ->
        foreignKeyList conn "categories" `shouldReturn` [("group_id", "category_groups", "RESTRICT")]

      it "category_goals.category_id -> categories ON DELETE CASCADE" $ \conn ->
        foreignKeyList conn "category_goals" `shouldReturn` [("category_id", "categories", "CASCADE")]

      it "accounts.payment_category_id -> categories ON DELETE RESTRICT" $ \conn ->
        foreignKeyList conn "accounts" `shouldReturn` [("payment_category_id", "categories", "RESTRICT")]

      it "transactions: account_id/counterpart_account_id -> accounts RESTRICT, transfer_id -> transfers CASCADE" $ \conn -> do
        fks <- foreignKeyList conn "transactions"
        sort fks
          `shouldBe` sort
            [ ("account_id", "accounts", "RESTRICT")
            , ("counterpart_account_id", "accounts", "RESTRICT")
            , ("transfer_id", "transfers", "CASCADE")
            ]

      it "transaction_lines: transaction_id -> transactions CASCADE, category_id -> categories RESTRICT" $ \conn -> do
        fks <- foreignKeyList conn "transaction_lines"
        sort fks
          `shouldBe` sort
            [ ("transaction_id", "transactions", "CASCADE")
            , ("category_id", "categories", "RESTRICT")
            ]

      it "assignments.category_id -> categories ON DELETE RESTRICT" $ \conn ->
        foreignKeyList conn "assignments" `shouldReturn` [("category_id", "categories", "RESTRICT")]

      it "recurring_rules.target_category_id -> categories ON DELETE RESTRICT" $ \conn ->
        foreignKeyList conn "recurring_rules" `shouldReturn` [("target_category_id", "categories", "RESTRICT")]

      it "forecast_events: scenario_id CASCADE, account_id/counterpart_account_id RESTRICT, category_id RESTRICT" $ \conn -> do
        fks <- foreignKeyList conn "forecast_events"
        sort fks
          `shouldBe` sort
            [ ("scenario_id", "forecast_scenarios", "CASCADE")
            , ("account_id", "accounts", "RESTRICT")
            , ("counterpart_account_id", "accounts", "RESTRICT")
            , ("category_id", "categories", "RESTRICT")
            ]

      it "forecast_rule_overrides: scenario_id/recurring_rule_id both ON DELETE CASCADE" $ \conn -> do
        fks <- foreignKeyList conn "forecast_rule_overrides"
        sort fks
          `shouldBe` sort
            [ ("scenario_id", "forecast_scenarios", "CASCADE")
            , ("recurring_rule_id", "recurring_rules", "CASCADE")
            ]

      it "forecast_account_rates: scenario_id/account_id both ON DELETE CASCADE" $ \conn -> do
        fks <- foreignKeyList conn "forecast_account_rates"
        sort fks
          `shouldBe` sort
            [ ("scenario_id", "forecast_scenarios", "CASCADE")
            , ("account_id", "accounts", "CASCADE")
            ]

      it "payee_rules: target_category_id/target_account_id both ON DELETE RESTRICT" $ \conn -> do
        fks <- foreignKeyList conn "payee_rules"
        sort fks
          `shouldBe` sort
            [ ("target_category_id", "categories", "RESTRICT")
            , ("target_account_id", "accounts", "RESTRICT")
            ]

  around withTestDb $
    describe "negative INSERT/UPDATE constraint probes (Track 8: native CHECK/STRICT, no triggers)" $ do
      describe "accounts" $ do
        it "rejects an invalid type" $ \conn ->
          shouldThrowSqlError (execute_ conn "INSERT INTO accounts (name, type) VALUES ('Checking', 'bogus')")

        it "rejects a whitespace-only name" $ \conn ->
          shouldThrowSqlError (insertAccount conn "\t\n ")

        it "rejects updating a name to whitespace-only" $ \conn -> do
          insertAccount conn "Checking"
          shouldThrowSqlError (execute conn "UPDATE accounts SET name = ? WHERE id = 1" (Only ("   " :: Text.Text)))

        it "rejects a duplicate non-null iban" $ \conn -> do
          execute_ conn "INSERT INTO accounts (name, type, iban) VALUES ('Checking', 'checking', 'NL91ABNA0417164300')"
          shouldThrowSqlError (execute_ conn "INSERT INTO accounts (name, type, iban) VALUES ('Savings', 'savings', 'NL91ABNA0417164300')")

        it "rejects a lowercase iban (must already be upper(iban))" $ \conn ->
          shouldThrowSqlError (execute_ conn "INSERT INTO accounts (name, type, iban) VALUES ('Checking', 'checking', 'nl91abna0417164300')")

        it "rejects a credit_card row with no payment_category_id" $ \conn ->
          shouldThrowSqlError (execute_ conn "INSERT INTO accounts (name, type) VALUES ('ICS Visa', 'credit_card')")

        it "rejects a non-credit_card row that does carry a payment_category_id" $ \conn -> do
          execute_ conn "INSERT INTO category_groups (name) VALUES ('Credit Card Payments')"
          execute_ conn "INSERT INTO categories (group_id, name) VALUES (1, 'ICS Visa Payment')"
          shouldThrowSqlError (execute_ conn "INSERT INTO accounts (name, type, payment_category_id) VALUES ('Checking', 'checking', 1)")

        it "accepts a credit_card row with its own payment_category_id" $ \conn -> do
          execute_ conn "INSERT INTO category_groups (name) VALUES ('Credit Card Payments')"
          execute_ conn "INSERT INTO categories (group_id, name) VALUES (1, 'ICS Visa Payment')"
          execute_ conn "INSERT INTO accounts (name, type, payment_category_id) VALUES ('ICS Visa', 'credit_card', 1)" `shouldReturn` ()

      describe "transactions" $ do
        it "rejects an invalid status" $ \conn -> do
          insertAccount conn "Checking"
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO transactions (account_id, date, payee, status, kind, amount) VALUES (1, '2026-01-01', 'X', 'bogus', 'inflow', 100)"
            )

        it "rejects an invalid kind" $ \conn -> do
          insertAccount conn "Checking"
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO transactions (account_id, date, payee, status, kind, amount) VALUES (1, '2026-01-01', 'X', 'cleared', 'bogus', 100)"
            )

        it "rejects a categorized row with a non-null amount" $ \conn -> do
          insertAccount conn "Checking"
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO transactions (account_id, date, payee, status, kind, amount) VALUES (1, '2026-01-01', 'X', 'cleared', 'categorized', 100)"
            )

        it "rejects an inflow row with a null amount" $ \conn -> do
          insertAccount conn "Checking"
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO transactions (account_id, date, payee, status, kind, amount) VALUES (1, '2026-01-01', 'X', 'cleared', 'inflow', NULL)"
            )

        it "rejects a transfer leg with amount = 0" $ \conn -> do
          insertAccount conn "Checking"
          insertAccount conn "Savings"
          insertTransfer conn 1
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id) \
                \VALUES (1, '2026-01-01', 'X', 'cleared', 'transfer', 0, 1, 2)"
            )

        it "rejects a transfer leg whose counterpart is its own account" $ \conn -> do
          insertAccount conn "Checking"
          insertTransfer conn 1
          shouldThrowSqlError (insertTransferLeg conn 1 1 1)

        it "rejects updating a transfer leg's counterpart to its own account" $ \conn -> do
          insertAccount conn "Checking"
          insertAccount conn "Savings"
          insertTransfer conn 1
          insertTransferLeg conn 1 1 2
          shouldThrowSqlError (execute conn "UPDATE transactions SET counterpart_account_id = 1 WHERE id = 1" ())

        it "rejects a transfer leg with a null transfer_id" $ \conn -> do
          insertAccount conn "Checking"
          insertAccount conn "Savings"
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id) \
                \VALUES (1, '2026-01-01', 'X', 'cleared', 'transfer', 100, NULL, 2)"
            )

        it "rejects a nonexistent account_id" $ \conn ->
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO transactions (account_id, date, payee, status, kind, amount) VALUES (999, '2026-01-01', 'X', 'cleared', 'inflow', 100)"
            )

        it "still allows a legitimate transfer between two different accounts" $ \conn -> do
          insertAccount conn "Checking"
          insertAccount conn "Savings"
          insertTransfer conn 1
          insertTransferLeg conn 1 1 2 `shouldReturn` ()

      describe "transaction_lines" $ do
        it "rejects a nonexistent transaction_id" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError (execute_ conn "INSERT INTO transaction_lines (transaction_id, category_id, amount) VALUES (999, 1, -100)")

        it "rejects a nonexistent category_id" $ \conn -> do
          insertAccount conn "Checking"
          execute_ conn "INSERT INTO transactions (account_id, date, payee, status, kind) VALUES (1, '2026-01-01', 'X', 'cleared', 'categorized')"
          shouldThrowSqlError (execute_ conn "INSERT INTO transaction_lines (transaction_id, category_id, amount) VALUES (1, 999, -100)")

        it "ON DELETE CASCADE removes child transaction_lines when the parent transaction is deleted" $ \conn -> do
          insertAccount conn "Checking"
          execute_ conn "INSERT INTO category_groups (name) VALUES ('Bills')"
          execute_ conn "INSERT INTO categories (group_id, name) VALUES (1, 'Rent')"
          execute_ conn "INSERT INTO transactions (account_id, date, payee, status, kind) VALUES (1, '2026-01-01', 'X', 'cleared', 'categorized')"
          execute_ conn "INSERT INTO transaction_lines (transaction_id, category_id, amount) VALUES (1, 1, -100)"
          execute_ conn "DELETE FROM transactions WHERE id = 1"
          rows <- query_ conn "SELECT id FROM transaction_lines" :: IO [Only Int]
          rows `shouldBe` []

      describe "assignments" $ do
        it "rejects month = 0" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError (execute_ conn "INSERT INTO assignments (year, month, category_id, amount) VALUES (2024, 0, 1, 0)")

        it "rejects month = 13" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError (execute_ conn "INSERT INTO assignments (year, month, category_id, amount) VALUES (2024, 13, 1, 0)")

        it "rejects year = 1899" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError (execute_ conn "INSERT INTO assignments (year, month, category_id, amount) VALUES (1899, 1, 1, 0)")

        it "rejects year = 2201" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError (execute_ conn "INSERT INTO assignments (year, month, category_id, amount) VALUES (2201, 1, 1, 0)")

        it "rejects a nonexistent category_id" $ \conn ->
          shouldThrowSqlError (execute_ conn "INSERT INTO assignments (year, month, category_id, amount) VALUES (2024, 1, 999, 0)")

        it "still allows a legitimate in-range row" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          execute_ conn "INSERT INTO assignments (year, month, category_id, amount) VALUES (2024, 1, 1, 0)" `shouldReturn` ()

      describe "recurring_rules" $ do
        it "rejects an invalid cadence" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO recurring_rules (name, payee_match, target_category_id, amount, cadence, expected_day, is_fixed_obligation) \
                \VALUES ('Rent', 'Rent', 1, 100000, 'bogus', 1, 1)"
            )

        it "rejects a monthly cadence carrying a non-null anchor_month" $ \conn -> do
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO recurring_rules (name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation) \
                \VALUES ('Rent', 'Rent', 1, 100000, 'monthly', 1, 3, 1)"
            )

      describe "forecast_scenarios / forecast_events / forecast_rule_overrides / forecast_account_rates" $ do
        it "rejects a duplicate forecast_scenarios.name" $ \conn -> do
          now <- getCurrentTime
          execute conn "INSERT INTO forecast_scenarios (name, created_at) VALUES (?, ?)" ("Baseline" :: Text.Text, now)
          shouldThrowSqlError (execute conn "INSERT INTO forecast_scenarios (name, created_at) VALUES (?, ?)" ("Baseline" :: Text.Text, now))

        it "rejects a forecast_events transfer whose counterpart is its own account" $ \conn -> do
          insertAccount conn "Checking"
          now <- getCurrentTime
          execute conn "INSERT INTO forecast_scenarios (name, created_at) VALUES (?, ?)" ("Baseline" :: Text.Text, now)
          shouldThrowSqlError
            ( execute_
                conn
                "INSERT INTO forecast_events (scenario_id, name, account_id, kind, counterpart_account_id, amount, cadence, start_date, expected_day) \
                \VALUES (1, 'Move', 1, 'transfer', 1, 100, 'once', '2026-01-01', 1)"
            )

        it "rejects a forecast_rule_overrides row with is_paused = 0 and a null override_amount (now native, no app-level check needed)" $ \conn -> do
          now <- getCurrentTime
          insertCategoryGroup conn "Bills"
          insertCategory conn 1 "Rent"
          execute conn "INSERT INTO forecast_scenarios (name, created_at) VALUES (?, ?)" ("Baseline" :: Text.Text, now)
          execute_
            conn
            "INSERT INTO recurring_rules (name, payee_match, target_category_id, amount, cadence, expected_day, is_fixed_obligation) \
            \VALUES ('Rent', 'Rent', 1, 100000, 'monthly', 1, 1)"
          shouldThrowSqlError
            (execute_ conn "INSERT INTO forecast_rule_overrides (scenario_id, recurring_rule_id, is_paused, override_amount) VALUES (1, 1, 0, NULL)")

        it "rejects a forecast_account_rates annual_rate_bp outside -5000..5000" $ \conn -> do
          now <- getCurrentTime
          insertAccount conn "Checking"
          execute conn "INSERT INTO forecast_scenarios (name, created_at) VALUES (?, ?)" ("Baseline" :: Text.Text, now)
          shouldThrowSqlError (execute_ conn "INSERT INTO forecast_account_rates (scenario_id, account_id, annual_rate_bp) VALUES (1, 1, 5001)")

      describe "payee_rules" $
        it "rejects an action_kind = category row with no target_category_id" $ \conn ->
          shouldThrowSqlError (execute_ conn "INSERT INTO payee_rules (pattern, match_mode, action_kind) VALUES ('Netflix', 'contains', 'category')")

      -- | Track 9 Step API-2: migration 0002_api_tokens_and_webhooks.sql.
      describe "api_tokens" $ do
        it "rejects a blank name" $ \conn ->
          shouldThrowSqlError
            (execute_ conn "INSERT INTO api_tokens (name, token_sha256, scopes, created_at) VALUES ('  ', 'a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0', 'read:ledger', '2026-01-01T00:00:00Z')")

        it "rejects a token_sha256 that isn't exactly 64 characters" $ \conn ->
          shouldThrowSqlError
            (execute_ conn "INSERT INTO api_tokens (name, token_sha256, scopes, created_at) VALUES ('Plugin', 'tooshort', 'read:ledger', '2026-01-01T00:00:00Z')")

        it "rejects a blank scopes value" $ \conn ->
          shouldThrowSqlError
            (execute_ conn "INSERT INTO api_tokens (name, token_sha256, scopes, created_at) VALUES ('Plugin', 'a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0', '  ', '2026-01-01T00:00:00Z')")

        it "rejects a duplicate token_sha256" $ \conn -> do
          execute_ conn "INSERT INTO api_tokens (name, token_sha256, scopes, created_at) VALUES ('Plugin', 'a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0', 'read:ledger', '2026-01-01T00:00:00Z')"
          shouldThrowSqlError
            (execute_ conn "INSERT INTO api_tokens (name, token_sha256, scopes, created_at) VALUES ('Second', 'a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0', 'read:ledger', '2026-01-01T00:00:00Z')")

        it "accepts a well-formed row" $ \conn ->
          execute_
            conn
            "INSERT INTO api_tokens (name, token_sha256, scopes, created_at) VALUES ('Plugin', 'a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0', 'read:ledger', '2026-01-01T00:00:00Z')"
            `shouldReturn` ()

      describe "webhooks" $ do
        it "rejects a blank target_url" $ \conn ->
          shouldThrowSqlError
            (execute_ conn "INSERT INTO webhooks (name, target_url, secret_hex, event_types, created_at) VALUES ('Hook', '  ', 'a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0', 'transaction.created', '2026-01-01T00:00:00Z')")

        it "rejects a secret_hex that isn't exactly 64 characters" $ \conn ->
          shouldThrowSqlError
            (execute_ conn "INSERT INTO webhooks (name, target_url, secret_hex, event_types, created_at) VALUES ('Hook', 'https://example.com/hook', 'tooshort', 'transaction.created', '2026-01-01T00:00:00Z')")

        it "rejects an is_enabled value outside 0/1" $ \conn ->
          shouldThrowSqlError
            (execute_ conn "INSERT INTO webhooks (name, target_url, secret_hex, event_types, is_enabled, created_at) VALUES ('Hook', 'https://example.com/hook', 'a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0', 'transaction.created', 2, '2026-01-01T00:00:00Z')")

        it "accepts a well-formed row, defaulting is_enabled to 1" $ \conn -> do
          execute_
            conn
            "INSERT INTO webhooks (name, target_url, secret_hex, event_types, created_at) VALUES ('Hook', 'https://example.com/hook', 'a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0', 'transaction.created', '2026-01-01T00:00:00Z')"
          [Only isEnabled] <- query_ conn "SELECT is_enabled FROM webhooks WHERE id = 1" :: IO [Only Int]
          isEnabled `shouldBe` 1

      describe "user_settings" $ do
        it "rejects an invalid theme_mode" $ \conn ->
          shouldThrowSqlError (execute_ conn "INSERT INTO user_settings (id, theme_mode) VALUES (1, 'bogus')")

        it "rejects a cap_carry_at default_surplus_policy with a null default_surplus_cap_cents" $ \conn ->
          shouldThrowSqlError (execute_ conn "INSERT INTO user_settings (id, default_surplus_policy) VALUES (1, 'cap_carry_at')")

      describe "STRICT typing" $
        it "rejects storing a float where accounts.id (INTEGER) expects one" $ \conn ->
          shouldThrowSqlError (execute_ conn "INSERT INTO accounts (id, name, type) VALUES (1.5, 'Checking', 'checking')")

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

isLeftLegacy :: Either LegacyPreSquashDatabase () -> Bool
isLeftLegacy (Left _) = True
isLeftLegacy (Right _) = False

-- | Asserts that the given action throws (any exception) -- SQLite's
-- own native @CHECK@\/@STRICT@\/foreign-key enforcement rejects via a
-- plain 'Database.SQLite3.SQLError', not a typed domain exception
-- (these are the last line of schema-level defence, below the
-- already-typed 'Domain.Error' validation the API/domain layers go
-- through first).
shouldThrowSqlError :: IO a -> IO ()
shouldThrowSqlError action = do
  result <- try (void action) :: IO (Either SomeException ())
  result `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft (Right _) = False

insertAccount :: Connection -> Text.Text -> IO ()
insertAccount conn name =
  execute conn "INSERT INTO accounts (name, type) VALUES (?, 'checking')" (Only name)

insertCategoryGroup :: Connection -> Text.Text -> IO ()
insertCategoryGroup conn name =
  execute conn "INSERT INTO category_groups (name) VALUES (?)" (Only name)

insertCategory :: Connection -> Int -> Text.Text -> IO ()
insertCategory conn groupId name =
  execute conn "INSERT INTO categories (group_id, name) VALUES (?, ?)" (groupId, name)

insertTransfer :: Connection -> Int -> IO ()
insertTransfer conn transferId =
  execute conn "INSERT INTO transfers (id, created_at) VALUES (?, datetime('now'))" (Only transferId)

-- | One leg of a transfer -- deliberately lets the caller pass
-- @accountId == counterpartAccountId@ so the self-transfer tests above
-- can exercise the check constraint directly at the SQL layer.
insertTransferLeg :: Connection -> Int -> Int -> Int -> IO ()
insertTransferLeg conn transferId accountId counterpartAccountId =
  execute
    conn
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id) \
    \VALUES (?, '2024-01-01', 'Transfer', 'cleared', 'transfer', 100, ?, ?)"
    (accountId, transferId, counterpartAccountId)

tempMigrationFile :: BS.ByteString -> IO (FilePath, FilePath)
tempMigrationFile contents = do
  tmpDir <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile tmpDir "bucktracker-migration-test.sql"
  BS.hPut handle contents
  hClose handle
  pure (tmpDir, takeFileName path)

-- | Every table name under @sqlite_master@ whose own @CREATE TABLE@
-- text does *not* contain @needle@ (e.g. @"STRICT"@) -- empty means
-- every single table carries it.
tablesMissing :: Connection -> Text.Text -> IO [Text.Text]
tablesMissing conn needle = do
  rows <- query_ conn "SELECT name, sql FROM sqlite_master WHERE type = 'table'" :: IO [(Text.Text, Text.Text)]
  pure [name' | (name', sql') <- rows, not (needle `Text.isInfixOf` sql')]

-- | @PRAGMA foreign_key_list(table)@, reduced to just the
-- @(from, parentTable, onDelete)@ triples every 'describe' block above
-- actually asserts on -- the table name is always a fixed literal from
-- the list above, never user input, so splicing it into the pragma
-- text directly (bound parameters aren't accepted there) is safe.
foreignKeyList :: Connection -> Text.Text -> IO [(Text.Text, Text.Text, Text.Text)]
foreignKeyList conn table = do
  rows <-
    query_ conn (fromString (Text.unpack ("PRAGMA foreign_key_list(" <> table <> ")"))) ::
      IO [(Int, Int, Text.Text, Text.Text, Text.Text, Text.Text, Text.Text, Text.Text)]
  pure [(fromCol, parentTable, onDelete) | (_, _, parentTable, fromCol, _, _, onDelete, _) <- rows]

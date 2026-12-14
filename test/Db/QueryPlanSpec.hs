module Db.QueryPlanSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Connection, Only (Only), Query, ToRow, query)
import Db.Setup (withTestDb)
import Test.Hspec

-- | A query-plan regression gate (profiling-and-benchmarks spec §3):
-- every core, hot-path read must resolve through an index, never a
-- full table 'SCAN', at whatever scale the ledger grows to. SQLite's
-- planner picks 'SEARCH'\/'SCAN' from the schema and the query's own
-- shape, not from live row counts (there's no @ANALYZE@ here at all),
-- so this is deterministic against an empty @:memory:@ schema --
-- exactly the DB 'Db.Setup.withTestDb' already hands every other
-- @Db.*Spec@.
spec :: Spec
spec = around withTestDb $
  describe "Db query plans (profiling-and-benchmarks spec §3)" $ do
    it "Db.Transaction.Query.listTransactionsForAccount uses the composite idx_transactions_account_date, not a table scan or a temp B-tree sort" $ \conn -> do
      details <-
        explainPlan
          conn
          "SELECT id FROM transactions WHERE account_id = ? ORDER BY date, id"
          (Only (1 :: Int))
      details `shouldSatisfy` any (Text.isInfixOf "USING COVERING INDEX idx_transactions_account_date")
      details `shouldNotSatisfy` any (Text.isInfixOf "SCAN transactions")
      details `shouldNotSatisfy` any (Text.isInfixOf "USE TEMP B-TREE")

    it "Db.Transaction.Query.listTransactionsInMonth uses idx_transactions_date, not a table scan" $ \conn -> do
      details <-
        explainPlan
          conn
          "SELECT id FROM transactions WHERE date >= ? AND date < ? ORDER BY date, id"
          ("2020-01-01" :: Text, "2020-02-01" :: Text)
      details `shouldSatisfy` any (Text.isInfixOf "USING COVERING INDEX idx_transactions_date")
      details `shouldNotSatisfy` any (Text.isInfixOf "SCAN transactions")
      details `shouldNotSatisfy` any (Text.isInfixOf "USE TEMP B-TREE")

    it "Db.Transaction.Row.fetchLinesGrouped (account-scoped) uses idx_transaction_lines_tx_covering and idx_transactions_account_date, not a table scan" $ \conn -> do
      details <-
        explainPlan
          conn
          ( "SELECT transaction_id, category_id, amount FROM transaction_lines"
              <> " WHERE transaction_id IN (SELECT id FROM transactions WHERE account_id = ?)"
              <> " ORDER BY transaction_id, id"
          )
          (Only (1 :: Int))
      details `shouldSatisfy` any (Text.isInfixOf "USING COVERING INDEX idx_transaction_lines_tx_covering")
      details `shouldSatisfy` any (Text.isInfixOf "USING COVERING INDEX idx_transactions_account_date")
      details `shouldNotSatisfy` any (Text.isInfixOf "SCAN transaction_lines")
      details `shouldNotSatisfy` any (Text.isInfixOf "SCAN transactions")

    it "Db.Import.fetchExistingHashes uses the partial idx_transactions_account_import_hash index, not a table scan" $ \conn -> do
      details <-
        explainPlan
          conn
          "SELECT import_hash FROM transactions WHERE account_id = ? AND import_hash IS NOT NULL"
          (Only (1 :: Int))
      details `shouldSatisfy` any (Text.isInfixOf "USING COVERING INDEX idx_transactions_account_import_hash")
      details `shouldNotSatisfy` any (Text.isInfixOf "SCAN transactions")

    it "Db.Category.hasActiveRecurringRules uses idx_recurring_rules_cat_active, not a table scan" $ \conn -> do
      details <-
        explainPlan
          conn
          "SELECT 1 FROM recurring_rules WHERE target_category_id = ? AND archived_at IS NULL LIMIT 1"
          (Only (1 :: Int))
      details `shouldSatisfy` any (Text.isInfixOf "USING COVERING INDEX idx_recurring_rules_cat_active")
      details `shouldNotSatisfy` any (Text.isInfixOf "SCAN recurring_rules")

    it "Db.Assignment.listAssignmentsForMonth resolves straight from the clustered WITHOUT ROWID primary key, not a table scan" $ \conn -> do
      details <-
        explainPlan
          conn
          "SELECT category_id, year, month, amount FROM assignments WHERE year = ? AND month = ?"
          (2020 :: Int, 1 :: Int)
      details `shouldSatisfy` any (Text.isInfixOf "USING PRIMARY KEY")
      details `shouldNotSatisfy` any (Text.isInfixOf "SCAN assignments")

    it "Db.Forecast.listForecastEventsForScenarioTx uses idx_forecast_events_scenario_id, not a table scan" $ \conn -> do
      details <-
        explainPlan
          conn
          "SELECT id FROM forecast_events WHERE scenario_id = ? ORDER BY id"
          (Only (1 :: Int))
      details `shouldSatisfy` any (Text.isInfixOf "USING COVERING INDEX idx_forecast_events_scenario_id")
      details `shouldNotSatisfy` any (Text.isInfixOf "SCAN forecast_events")

    -- The mandatory negative self-check: an unindexed column (no
    -- migration ever creates an index on transactions.payee) proves
    -- 'explainPlan' and the @shouldNotSatisfy ... SCAN@ assertions
    -- above are actually discriminating, not vacuously true against
    -- every plan SQLite could produce.
    it "(negative self-check) an unindexed transactions.payee lookup really does SCAN" $ \conn -> do
      details <- explainPlan conn "SELECT id FROM transactions WHERE payee = ?" (Only ("x" :: Text))
      details `shouldSatisfy` any (Text.isInfixOf "SCAN transactions")

-- | Every detail column ('EXPLAIN QUERY PLAN''s 4th, free-text one)
-- for one query, as plain 'Text'.
explainPlan :: ToRow q => Connection -> Query -> q -> IO [Text]
explainPlan conn sql params = do
  rows <- query conn ("EXPLAIN QUERY PLAN " <> sql) params :: IO [(Int, Int, Int, Text)]
  pure [detail | (_, _, _, detail) <- rows]

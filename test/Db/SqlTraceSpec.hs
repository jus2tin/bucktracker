-- | @BUCKTRACKER_SQL_TRACE_MS@ end to end (AUDIT-43): a diagnostic that
-- silently skips most statements is worse than none, because an empty
-- trace then reads as "nothing is slow". With a threshold of 0 ms every
-- statement counts as slow, so each one a code path runs must show up.
module Db.SqlTraceSpec (spec) where

import Api.Setup (postFormAs, withTracedTestApp)
import Control.Exception (bracket, finally)
import Control.Monad (forM_, void)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Time (fromGregorian)
import Db.Account (insertAccount)
import Db.Backup (checkIntegrity)
import Db.Budget (loadBudgetPageSnapshot)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Forecast (loadForecastSnapshot)
import Db.Handle (DbConn, withDbConn, wrapDbPool)
import Db.Pool (MaintenanceMode (MaintenanceReadOnly), closePool, createPool, openExistingForMaintenance)
import Db.Setup (expectRight)
import Db.Transaction (insertSpending)
import Domain.Transaction (TransactionLine (..))
import Domain.Types (AccountType (Checking), TransactionStatus (Cleared, Uncleared), cents, dayToYearMonth)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Network.HTTP.Types (hHost, methodGet, status200)
import Network.Wai (Application, Request, defaultRequest, requestHeaderHost, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleStatus), runSession, setPath, srequest)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, stderr, withFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "SQL tracing at a 0 ms threshold" $ do
  it "reports every kind of statement a write runs, transaction control included, but no bound value" $ do
    trace <- tracing $ \conn -> do
      (accountId, categoryId) <- seed conn
      pure . void $
        insertSpending conn accountId day "Very Private Payee" Cleared (TransactionLine categoryId (cents (-1234)) :| []) Nothing >>= expectRight
    mapM_ (shouldMention trace) ["BEGIN IMMEDIATE", "INSERT INTO transactions", "INSERT INTO transaction_lines", "COMMIT"]
    Text.isInfixOf "Very Private Payee" trace `shouldBe` False
    Text.isInfixOf "1234" trace `shouldBe` False

  it "reports every table a page snapshot reads" $ do
    trace <- tracing $ \conn -> do
      (accountId, categoryId) <- seed conn
      _ <- insertSpending conn accountId day "Shop" Cleared (TransactionLine categoryId (cents (-100)) :| []) Nothing >>= expectRight
      pure (void (loadBudgetPageSnapshot conn (dayToYearMonth day)))
    mapM_
      (shouldMention trace)
      ["BEGIN DEFERRED", "FROM accounts", "FROM categories", "FROM assignments", "FROM transactions", "FROM transaction_lines", "FROM category_goals", "FROM recurring_rules", "FROM user_settings"]

  it "shows that a forecast snapshot reads every assignment once, not twice" $ do
    trace <- tracing (\conn -> pure (void (loadForecastSnapshot conn (dayToYearMonth day))))
    Text.count "FROM assignments" trace `shouldBe` 1

  it "covers migrations and the maintenance commands' own connection too" $
    withSystemTempDirectory "bucktracker-sql-trace" $ \dir -> do
      let dbPath = dir </> "test.db"
      quietly (dir </> "create.log") (bracket (createPool dbPath (Just 0)) closePool (const (pure ())))
      created <- Text.readFile (dir </> "create.log")
      mapM_ (shouldMention created) ["PRAGMA busy_timeout", "-- migration 0001_initial.sql", "INSERT INTO schema_migrations"]
      _ <- quietly (dir </> "check.log") (openExistingForMaintenance (Just 0) MaintenanceReadOnly dbPath checkIntegrity)
      checked <- Text.readFile (dir </> "check.log")
      mapM_ (shouldMention checked) ["PRAGMA query_only", "PRAGMA integrity_check"]

  -- Every read of @assignments@ is one whole-ledger snapshot, so this
  -- counts snapshots without depending on how a handler gets at them.
  describe "one mutating request loads the ledger at most once (AUDIT-44)" $ do
    let spending = [("accountId", "1"), ("date", "2026-03-04"), ("payee", "Shop"), ("lineCategoryId", "1"), ("lineAmount", "1.00")]
        inflow = [("accountId", "1"), ("date", "2026-03-04"), ("payee", "Salary"), ("amount", "5.00")]
        quickAdd = ("quickAddSource", "quick-add")
        importRow =
          [("targetAccountId", "1"), ("rowCount", "1"), ("row0_selected", "on"), ("row0_date", "2026-03-04")]
            ++ [("row0_amount", "-1.00"), ("row0_payee", "Shop"), ("row0_hash", "h"), ("row0_action", "category:1")]
    forM_
      [ ("/transactions/spending", spending)
      , ("/transactions/spending", quickAdd : spending)
      , ("/transactions/inflow", inflow)
      , ("/transactions/inflow", quickAdd : inflow)
      , ("/transactions/1/edit-spending", spending)
      , ("/transactions/1/delete", [])
      , ("/import/commit", importRow)
      ]
      $ \(path, fields) ->
        it (show path <> (if quickAdd `elem` fields then " from the quick-add dialog" else "")) $
          withTracedTestApp $ \(csrf, app, pool) ->
            withSystemTempDirectory "bucktracker-sql-trace" $ \dir -> do
              _ <- quietly (dir </> "prepare.log") $ withDbConn pool $ \conn -> do
                (accountId, categoryId) <- seed conn
                insertSpending conn accountId day "Shop" Uncleared (TransactionLine categoryId (cents (-100)) :| []) Nothing >>= expectRight
              resp <- quietly (dir </> "trace.log") (postFormAs csrf app path fields)
              simpleStatus resp `shouldBe` status200
              trace <- Text.readFile (dir </> "trace.log")
              Text.count "FROM assignments" trace `shouldBe` 1

  -- | AUDIT-47-F2: a read-only @GET@ page handler that doesn't fold its
  -- own reads onto one 'Db.Tx.ReadTx' would instead open several
  -- separate pool checkouts, each its own @BEGIN DEFERRED@ (the same
  -- "load the ledger at most once" regression this file's AUDIT-44
  -- block already guards for mutations, here for the plain page reads
  -- themselves).
  describe "a read-only GET page opens exactly one BEGIN DEFERRED transaction (AUDIT-47-F2)" $
    forM_ ["/categories", "/reports", "/settings", "/transactions/quick-add"] $ \path ->
      it (show path) $
        withTracedTestApp $ \(_csrf, app, pool) ->
          withSystemTempDirectory "bucktracker-sql-trace" $ \dir -> do
            _ <- quietly (dir </> "prepare.log") $ withDbConn pool (void . seed)
            resp <- quietly (dir </> "trace.log") (getAs app path)
            simpleStatus resp `shouldBe` status200
            trace <- Text.readFile (dir </> "trace.log")
            Text.count "BEGIN DEFERRED" trace `shouldBe` 1

  it "reports nothing at all when the threshold is unset" $ do
    trace <- tracingWith Nothing (\conn -> pure (void (loadBudgetPageSnapshot conn (dayToYearMonth day))))
    trace `shouldBe` ""
  where
    day = fromGregorian 2026 3 4
    seed conn = do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      grp <- insertCategoryGroup conn "Everyday" >>= expectRight
      cat <- insertCategory conn grp.id "Groceries" >>= expectRight
      pure (acc.id, cat.id)

shouldMention :: Text -> Text -> Expectation
shouldMention trace fragment
  | fragment `Text.isInfixOf` trace = pure ()
  | otherwise = expectationFailure ("no traced statement mentions " <> show fragment)

-- | A plain, unauthenticated @GET@ — unlike 'Api.Setup.postFormAs', this
-- needs no CSRF cookie\/token at all, since CSRF only ever guards a
-- mutation (AUDIT-47-F2).
getAs :: Application -> ByteString -> IO SResponse
getAs app path = runSession (srequest (SRequest req "")) app
  where
    req =
      (setPath defaultRequest path)
        { requestMethod = methodGet
        , requestHeaders = [(hHost, "localhost:8080")]
        , requestHeaderHost = Just "localhost:8080"
        } ::
        Request

-- | What the action returned by @prepare@ writes to stderr — not what
-- @prepare@ itself does, so fixtures can't satisfy an assertion about
-- the code under test.
tracing :: (DbConn -> IO (IO ())) -> IO Text
tracing = tracingWith (Just 0)

tracingWith :: Maybe Int -> (DbConn -> IO (IO ())) -> IO Text
tracingWith threshold prepare =
  withSystemTempDirectory "bucktracker-sql-trace" $ \dir ->
    bracket (createPool (dir </> "test.db") Nothing) closePool $ \pool ->
      withDbConn (wrapDbPool threshold pool) $ \conn -> do
        action <- quietly (dir </> "prepare.log") (prepare conn)
        quietly (dir </> "trace.log") action
        Text.readFile (dir </> "trace.log")

-- | Runs @action@ with the process's stderr going to @path@ instead.
quietly :: FilePath -> IO a -> IO a
quietly path action = withFile path WriteMode $ \h ->
  bracket (hFlush stderr >> hDuplicate stderr) hClose $ \original -> do
    hDuplicateTo h stderr
    action `finally` (hFlush stderr >> hDuplicateTo original stderr)

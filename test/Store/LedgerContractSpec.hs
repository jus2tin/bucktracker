-- | Track 10 Step T10-1 (DECOUPLE-05): a backend-agnostic contract
-- for "Store.Ledger"'s 'LedgerStore' — every assertion goes through
-- 'LedgerStore' alone, never a @Db.*@ query directly, so the exact
-- same 'ledgerContractSpec' could run unchanged against a future
-- Postgres\/@hasql@ adapter. Run here against 'mkSqliteLedgerStore'
-- on a freshly migrated, file-backed SQLite pool per test (a pool,
-- not a single connection, because WAL mode — which
-- 'Db.Pool.createPool' always turns on — needs a real on-disk file,
-- and because 'mkSqliteLedgerStore' is itself the per-call,
-- pool-borrowing constructor the spec calls for, not
-- 'Db.Sqlite.Store.mkSqliteLedgerStoreConn').
module Store.LedgerContractSpec (spec, ledgerContractSpec) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Time (fromGregorian, getCurrentTime)
import Db.Handle (wrapDbPool)
import Db.Pool (createPool)
import Db.Setup (expectJust, expectRight)
import Db.Sqlite.Store (mkSqliteLedgerStore)
import Domain.ApiToken (TokenScope (..), hashToken)
import Domain.Budget (CoverOverspentPlan (..), MoveSource (..))
import Domain.Error (DomainError (..))
import Domain.Goal (GoalKind (..), mkCategoryGoal)
import Domain.Settings (ThemeMode (..), UserSettings (..), defaultUserSettings)
import Domain.Transaction (Categorization (Categorized), TransactionLine (..))
import Domain.Types (AccountType (..), TransactionStatus (..), cents, mkPositiveCents, mkYearMonth)
import Domain.Webhook (WebhookEventType (..))
import Store.Ledger
  ( AccountStore (..)
  , ApiTokenStore (..)
  , ArchiveStore (..)
  , BudgetStore (..)
  , CategoryStore (..)
  , GoalStore (..)
  , LedgerStore (..)
  , RestoreMode (..)
  , SettingsStore (..)
  , TransactionStore (..)
  , WebhookStore (..)
  )
import System.Directory (getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)
import Test.Hspec

spec :: Spec
spec = ledgerContractSpec newSqliteStore

-- | A fresh, independently migrated SQLite-backed 'LedgerStore', in
-- its own temp directory — each test gets its own ledger, never
-- sharing state with another 'it'. The temp directory is deliberately
-- never cleaned up (there is no teardown hook in the plain @IO
-- LedgerStore@ shape a backend-agnostic contract spec can ask for):
-- harmless here, since it's a handful of small SQLite files in the OS
-- temp directory, not state that could leak between test runs.
newSqliteStore :: IO LedgerStore
newSqliteStore = do
  sysTmp <- getTemporaryDirectory
  dir <- createTempDirectory sysTmp "bucktracker-ledger-contract"
  pool <- createPool (dir </> "test.db") Nothing
  pure (mkSqliteLedgerStore (wrapDbPool Nothing pool))

-- | Exercises every sub-store "Db.Sqlite.Store" wires up, entirely
-- through 'LedgerStore' — the one thing a future Postgres\/@hasql@
-- adapter would also have to satisfy to be a drop-in replacement.
ledgerContractSpec :: IO LedgerStore -> Spec
ledgerContractSpec newStore = do
  describe "AccountStore" $ do
    it "creates an account, rejects a duplicate IBAN, reconciles, and archives a clean account" $ do
      store <- newStore
      checking <- store.accounts.create "Checking" Checking "NL91ABNA0417164300" >>= expectRight
      dup <- store.accounts.create "Savings" Savings "NL91ABNA0417164300"
      dup `shouldSatisfy` \case
        Left (DuplicateIban _) -> True
        _ -> False
      reconciled <- store.accounts.reconcileIfMatches checking.id (cents 0)
      reconciled `shouldBe` Right ()
      archived <- store.accounts.archiveIfClean checking.id
      archived `shouldBe` Right ()
      stillThere <- store.accounts.get checking.id
      fmap (.archivedAt) stillThere `shouldSatisfy` \case
        Just (Just _) -> True
        _ -> False

  describe "CategoryStore" $ do
    it "creates a category group and category, and archives a clean category" $ do
      store <- newStore
      group <- store.categories.insertGroup "Everyday" >>= expectRight
      category <- store.categories.insert group.id "Groceries" >>= expectRight
      ym <- expectRight (mkYearMonth 2026 1)
      result <- store.categories.archiveIfClean ym category.id
      result `shouldBe` Right ()

  describe "TransactionStore" $ do
    it "records an inflow, split spending, a transfer, an atomic updateSpending, and a delete" $ do
      store <- newStore
      checking <- store.accounts.create "Checking" Checking "" >>= expectRight
      savings <- store.accounts.create "Savings" Savings "" >>= expectRight
      group <- store.categories.insertGroup "Everyday" >>= expectRight
      groceries <- store.categories.insert group.id "Groceries" >>= expectRight
      fuel <- store.categories.insert group.id "Fuel" >>= expectRight
      let day1 = fromGregorian 2026 1 5

      _inflow <- store.transactions.insertInflow checking.id day1 "Salary" Cleared (cents 10_000_00) Nothing >>= expectRight

      spending <-
        store.transactions.insertSpending
          checking.id
          day1
          "Supermarket"
          Cleared
          (TransactionLine {categoryId = groceries.id, amount = cents (-30_00)} :| [TransactionLine {categoryId = fuel.id, amount = cents (-20_00)}])
          Nothing
          >>= expectRight

      _transfer <-
        store.transactions.insertTransferWithHashes (checking.id, savings.id) day1 Cleared (cents 50_00) (Nothing, Nothing) >>= expectRight

      let editedLines = TransactionLine {categoryId = groceries.id, amount = cents (-35_00)} :| []
      updated <-
        store.transactions.updateSpending
          spending.id
          checking.id
          day1
          "Supermarket (corrected)"
          editedLines
          >>= expectRight
      (old, new) <- expectJust updated
      old.id `shouldBe` spending.id
      old.categorization `shouldBe` spending.categorization
      new.categorization `shouldBe` Categorized editedLines

      deleted <- store.transactions.delete new.id
      deleted `shouldBe` Right ()

  describe "BudgetStore / GoalStore" $ do
    it "moves an assignment, covers an overspent category, and upserts/deletes a goal" $ do
      store <- newStore
      checking <- store.accounts.create "Checking" Checking "" >>= expectRight
      group <- store.categories.insertGroup "Everyday" >>= expectRight
      groceries <- store.categories.insert group.id "Groceries" >>= expectRight
      ym <- expectRight (mkYearMonth 2026 1)
      let day1 = fromGregorian 2026 1 5

      _inflow <- store.transactions.insertInflow checking.id day1 "Salary" Cleared (cents 10_000_00) Nothing >>= expectRight
      assignAmount <- expectJust (mkPositiveCents (cents 30_00))
      moved <- store.budget.moveAssignment ym MoveFromReadyToAssign groceries.id assignAmount
      moved `shouldBe` Right ()

      _overspend <-
        store.transactions.insertSpending
          checking.id
          day1
          "Supermarket"
          Cleared
          (TransactionLine {categoryId = groceries.id, amount = cents (-50_00)} :| [])
          Nothing
          >>= expectRight

      plan <- store.budget.applyCoverOverspent ym >>= expectRight
      plan.uncovered `shouldBe` cents 0
      Map.member groceries.id plan.assignments `shouldBe` True

      goal <- expectRight (mkCategoryGoal MonthlyFunding (cents 50_00) Nothing Nothing)
      upserted <- store.goals.upsert groceries.id goal
      upserted `shouldBe` Right ()
      loadedGoal <- store.goals.get groceries.id
      loadedGoal `shouldBe` Just goal
      store.goals.delete groceries.id
      afterDelete <- store.goals.get groceries.id
      afterDelete `shouldBe` Nothing

  describe "SettingsStore / ApiTokenStore / WebhookStore" $ do
    it "updates settings, authenticates and revokes an API token, and manages a webhook" $ do
      store <- newStore

      initial <- store.settings.get
      initial `shouldBe` defaultUserSettings
      updated <- store.settings.update (defaultUserSettings {themeMode = ThemeDark})
      updated `shouldBe` Right ()
      afterUpdate <- store.settings.get
      afterUpdate.themeMode `shouldBe` ThemeDark

      let rawToken = "bt_pat_contract_test_token_0001"
      createdToken <-
        store.apiTokens.create "Contract Test Token" (Set.fromList [ScopeReadLedger]) (hashToken rawToken) >>= expectRight
      authed <- store.apiTokens.authenticate rawToken
      fmap (.id) authed `shouldBe` Just createdToken.id
      store.apiTokens.revoke createdToken.id
      afterRevoke <- store.apiTokens.authenticate rawToken
      afterRevoke `shouldBe` Nothing

      webhook <-
        store.webhooks.create "Overspend alerts" "https://example.com/hook" (Set.fromList [EventCategoryOverspent]) (Text.replicate 64 "a")
          >>= expectRight
      enabled <- store.webhooks.listEnabledForEvent EventCategoryOverspent
      map (.id) enabled `shouldBe` [webhook.id]
      store.webhooks.toggleEnabled webhook.id
      stillEnabled <- store.webhooks.listEnabledForEvent EventCategoryOverspent
      stillEnabled `shouldBe` []
      store.webhooks.delete webhook.id
      remaining <- store.webhooks.list
      remaining `shouldBe` []

  describe "ArchiveStore" $ do
    it "round-trips exportArchive >>= restoreArchive IntoEmpty losslessly into a fresh, empty ledger" $ do
      source <- newStore
      _checking <- source.accounts.create "Checking" Checking "NL91ABNA0417164300" >>= expectRight
      group <- source.categories.insertGroup "Everyday" >>= expectRight
      _groceries <- source.categories.insert group.id "Groceries" >>= expectRight
      now <- getCurrentTime
      envelope <- source.archive.exportArchive now

      target <- newStore
      restored <- target.archive.restoreArchive "" IntoEmpty envelope
      restored `shouldBe` Right ()

      sourceAccounts <- source.accounts.list
      targetAccounts <- target.accounts.list
      map (.name) targetAccounts `shouldBe` map (.name) sourceAccounts

      sourceCategories <- source.categories.list
      targetCategories <- target.categories.list
      map (.name) targetCategories `shouldBe` map (.name) sourceCategories

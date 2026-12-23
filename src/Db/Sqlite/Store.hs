-- | Track 10 Step T10-1 (DECOUPLE-05): the SQLite adapter over
-- "Store.Ledger" — every field just delegates to the matching @Db.*@
-- function already battle-tested by the rest of the test suite, so
-- this module adds no new behavior of its own, only wiring.
--
-- 'mkSqliteLedgerStoreConn' is for a caller that already holds one
-- checked-out 'DbConn' for the whole request\/test (@Api.Monad@'s
-- @withConnEnv@, @test\/Api\/Setup.hs@): every method shares that one
-- connection, preserving the existing single-checkout-per-request
-- semantics exactly. 'mkSqliteLedgerStore' is for a caller that only
-- holds a 'DbPool' (@--mcp@, "Infra.Webhook"'s delivery worker):
-- it borrows a fresh connection /per call/ via 'withDbConn', using the
-- small 'PerConn' helper below so every field — whatever its arity —
-- gets that treatment uniformly instead of each being hand-wrapped.
module Db.Sqlite.Store
  ( mkSqliteLedgerStoreConn
  , mkSqliteLedgerStore
  , mkSqliteMaintenance
  ) where

import qualified Data.Text as Text

import qualified Db.Account as Account
import qualified Db.ApiToken as ApiToken
import qualified Db.Archive as Archive
import qualified Db.Assignment as Assignment
import qualified Db.Backup as Backup
import qualified Db.Budget as Budget
import qualified Db.Category as Category
import Db.Handle (DbConn, DbPool, withDbConn)
import qualified Db.Export as Export
import qualified Db.Forecast as Forecast
import qualified Db.Goal as Goal
import qualified Db.Import as Import
import qualified Db.Maintenance as Maintenance
import qualified Db.PayeeRule as PayeeRule
import qualified Db.Recurring as Recurring
import qualified Db.Settings as Settings
import qualified Db.Transaction as Transaction
import qualified Db.Webhook as Webhook
import Store.Ledger
  ( AccountStore (..)
  , ApiTokenStore (..)
  , ArchiveStore (..)
  , BudgetStore (..)
  , CategoryStore (..)
  , ExportStore (..)
  , ForecastStore (..)
  , GoalStore (..)
  , ImportStore (..)
  , LedgerStore (..)
  , MaintenanceOps (..)
  , RecurringStore (..)
  , SettingsStore (..)
  , TransactionStore (..)
  , WebhookStore (..)
  )

-- | Lifts a @Db.*@ function's first argument from an explicit 'DbConn'
-- to a 'DbPool' it borrows one from /per call/, regardless of how many
-- more arguments that function still takes after its 'DbConn' —
-- @f@ ranges over @IO a@, @x -> IO a@, @x -> y -> IO a@, and so on, so
-- every 'Store.Ledger' field (0 to 4 further arguments, in this
-- module) gets this treatment with exactly one call site each, instead
-- of a hand-written wrapper lambda per field.
class PerConn f where
  viaPool :: DbPool -> (DbConn -> f) -> f

instance PerConn (IO a) where
  viaPool = withDbConn

instance PerConn b => PerConn (a -> b) where
  viaPool pool f x = viaPool pool (`f` x)

-- | Delegates every method to the matching @Db.*@ function on the one
-- already-checked-out @conn@ — preserves single-checkout-per-request
-- semantics exactly, since nothing here opens a connection of its own.
mkSqliteLedgerStoreConn :: DbConn -> LedgerStore
mkSqliteLedgerStoreConn conn =
  LedgerStore
    { accounts = accountStoreConn conn
    , categories = categoryStoreConn conn
    , transactions = transactionStoreConn conn
    , budget = budgetStoreConn conn
    , goals = goalStoreConn conn
    , imports = importStoreConn conn
    , recurring = recurringStoreConn conn
    , forecast = forecastStoreConn conn
    , settings = settingsStoreConn conn
    , apiTokens = apiTokenStoreConn conn
    , webhooks = webhookStoreConn conn
    , archive = archiveStoreConn conn
    , export = exportStoreConn conn
    }

-- | Borrows a fresh 'DbConn' from @pool@ for every single call — for a
-- caller (@--mcp@, "Infra.Webhook") that only ever holds a 'DbPool'
-- and has no request-scoped checkout of its own to share.
mkSqliteLedgerStore :: DbPool -> LedgerStore
mkSqliteLedgerStore pool =
  LedgerStore
    { accounts = accountStorePool pool
    , categories = categoryStorePool pool
    , transactions = transactionStorePool pool
    , budget = budgetStorePool pool
    , goals = goalStorePool pool
    , imports = importStorePool pool
    , recurring = recurringStorePool pool
    , forecast = forecastStorePool pool
    , settings = settingsStorePool pool
    , apiTokens = apiTokenStorePool pool
    , webhooks = webhookStorePool pool
    , archive = archiveStorePool pool
    , export = exportStorePool pool
    }

-- * Accounts

accountStoreConn :: DbConn -> AccountStore
accountStoreConn conn =
  AccountStore
    { create = Account.insertAccount conn
    , get = Account.getAccount conn
    , list = Account.listAccounts conn
    , archiveIfClean = Account.archiveAccountIfClean conn
    , unarchive = Account.unarchiveAccount conn
    , setIban = Account.setAccountIban conn
    , reconcileIfMatches = Transaction.reconcileAccountIfMatches conn
    , loadAccountsSnapshot = Transaction.loadAccountsSnapshot conn
    }

accountStorePool :: DbPool -> AccountStore
accountStorePool pool =
  AccountStore
    { create = viaPool pool Account.insertAccount
    , get = viaPool pool Account.getAccount
    , list = viaPool pool Account.listAccounts
    , archiveIfClean = viaPool pool Account.archiveAccountIfClean
    , unarchive = viaPool pool Account.unarchiveAccount
    , setIban = viaPool pool Account.setAccountIban
    , reconcileIfMatches = viaPool pool Transaction.reconcileAccountIfMatches
    , loadAccountsSnapshot = viaPool pool Transaction.loadAccountsSnapshot
    }

-- * Categories

categoryStoreConn :: DbConn -> CategoryStore
categoryStoreConn conn =
  CategoryStore
    { insertGroup = Category.insertCategoryGroup conn
    , renameGroup = Category.renameCategoryGroup conn
    , reorderGroup = Category.reorderCategoryGroup conn
    , archiveGroupIfEmpty = Category.archiveCategoryGroupIfEmpty conn
    , unarchiveGroup = Category.unarchiveCategoryGroup conn
    , insert = Category.insertCategory conn
    , rename = Category.renameCategory conn
    , reorder = Category.reorderCategory conn
    , archiveIfClean = Budget.archiveCategoryIfClean conn
    , unarchive = Category.unarchiveCategory conn
    , setRolloverPolicy = Category.setCategoryRolloverPolicy conn
    , list = Category.listCategories conn
    , pageSnapshot = Transaction.loadCategoriesPageSnapshot conn
    }

categoryStorePool :: DbPool -> CategoryStore
categoryStorePool pool =
  CategoryStore
    { insertGroup = viaPool pool Category.insertCategoryGroup
    , renameGroup = viaPool pool Category.renameCategoryGroup
    , reorderGroup = viaPool pool Category.reorderCategoryGroup
    , archiveGroupIfEmpty = viaPool pool Category.archiveCategoryGroupIfEmpty
    , unarchiveGroup = viaPool pool Category.unarchiveCategoryGroup
    , insert = viaPool pool Category.insertCategory
    , rename = viaPool pool Category.renameCategory
    , reorder = viaPool pool Category.reorderCategory
    , archiveIfClean = viaPool pool Budget.archiveCategoryIfClean
    , unarchive = viaPool pool Category.unarchiveCategory
    , setRolloverPolicy = viaPool pool Category.setCategoryRolloverPolicy
    , list = viaPool pool Category.listCategories
    , pageSnapshot = viaPool pool Transaction.loadCategoriesPageSnapshot
    }

-- * Transactions

transactionStoreConn :: DbConn -> TransactionStore
transactionStoreConn conn =
  TransactionStore
    { insertInflow = Transaction.insertInflow conn
    , insertSpending = Transaction.insertSpending conn
    , insertTransferWithHashes = Transaction.insertTransferWithHashes conn
    , updateInflow = Transaction.updateInflow conn
    , updateSpending = Transaction.updateSpending conn
    , updateTransfer = Transaction.updateTransfer conn
    , delete = Transaction.deleteTransaction conn
    , setCleared = Transaction.setTransactionCleared conn
    , getByImportHash = Transaction.getTransactionByImportHash conn
    , listAll = Transaction.listAllTransactions conn
    }

transactionStorePool :: DbPool -> TransactionStore
transactionStorePool pool =
  TransactionStore
    { insertInflow = viaPool pool Transaction.insertInflow
    , insertSpending = viaPool pool Transaction.insertSpending
    , insertTransferWithHashes = viaPool pool Transaction.insertTransferWithHashes
    , updateInflow = viaPool pool Transaction.updateInflow
    , updateSpending = viaPool pool Transaction.updateSpending
    , updateTransfer = viaPool pool Transaction.updateTransfer
    , delete = viaPool pool Transaction.deleteTransaction
    , setCleared = viaPool pool Transaction.setTransactionCleared
    , getByImportHash = viaPool pool Transaction.getTransactionByImportHash
    , listAll = viaPool pool Transaction.listAllTransactions
    }

-- * Budget

budgetStoreConn :: DbConn -> BudgetStore
budgetStoreConn conn =
  BudgetStore
    { moveAssignment = Assignment.moveAssignment conn
    , setAssignmentIfActive = Assignment.setAssignmentIfActive conn
    , loadHistorySnapshot = Budget.loadBudgetHistorySnapshot conn
    , loadPageSnapshot = Budget.loadBudgetPageSnapshot conn
    , loadReportsSnapshot = Budget.loadReportsSnapshot conn
    , loadReportsPageSnapshot = Budget.loadReportsPageSnapshot conn
    , loadQuickAddSnapshot = Budget.loadQuickAddSnapshot conn
    , applyCopyPreviousMonth = Budget.applyCopyPreviousMonth conn
    , applyCoverOverspent = Budget.applyCoverOverspent conn
    , applyFundUnderfunded = Budget.applyFundUnderfunded conn
    }

budgetStorePool :: DbPool -> BudgetStore
budgetStorePool pool =
  BudgetStore
    { moveAssignment = viaPool pool Assignment.moveAssignment
    , setAssignmentIfActive = viaPool pool Assignment.setAssignmentIfActive
    , loadHistorySnapshot = viaPool pool Budget.loadBudgetHistorySnapshot
    , loadPageSnapshot = viaPool pool Budget.loadBudgetPageSnapshot
    , loadReportsSnapshot = viaPool pool Budget.loadReportsSnapshot
    , loadReportsPageSnapshot = viaPool pool Budget.loadReportsPageSnapshot
    , loadQuickAddSnapshot = viaPool pool Budget.loadQuickAddSnapshot
    , applyCopyPreviousMonth = viaPool pool Budget.applyCopyPreviousMonth
    , applyCoverOverspent = viaPool pool Budget.applyCoverOverspent
    , applyFundUnderfunded = viaPool pool Budget.applyFundUnderfunded
    }

-- * Goals

goalStoreConn :: DbConn -> GoalStore
goalStoreConn conn =
  GoalStore
    { loadAll = Goal.loadCategoryGoals conn
    , get = Goal.getCategoryGoal conn
    , upsert = Goal.setCategoryGoal conn
    , delete = Goal.deleteCategoryGoal conn
    }

goalStorePool :: DbPool -> GoalStore
goalStorePool pool =
  GoalStore
    { loadAll = viaPool pool Goal.loadCategoryGoals
    , get = viaPool pool Goal.getCategoryGoal
    , upsert = viaPool pool Goal.setCategoryGoal
    , delete = viaPool pool Goal.deleteCategoryGoal
    }

-- * Imports

importStoreConn :: DbConn -> ImportStore
importStoreConn conn =
  ImportStore
    { loadImportPageSnapshot = Import.loadImportPageSnapshot conn
    , loadPreviewPageSnapshot = Import.loadPreviewPageSnapshot conn
    , loadCommitPageSnapshot = Import.loadCommitPageSnapshot conn
    , preparePreview = Import.preparePreview conn
    , commitBatchWithStatus = Import.commitImportBatchWithStatus conn
    , insertPayeeRule = PayeeRule.insertPayeeRule conn
    , listPayeeRules = PayeeRule.listPayeeRules conn
    , archivePayeeRule = PayeeRule.archivePayeeRule conn
    , unarchivePayeeRule = PayeeRule.unarchivePayeeRule conn
    , deletePayeeRule = PayeeRule.deletePayeeRule conn
    }

importStorePool :: DbPool -> ImportStore
importStorePool pool =
  ImportStore
    { loadImportPageSnapshot = viaPool pool Import.loadImportPageSnapshot
    , loadPreviewPageSnapshot = viaPool pool Import.loadPreviewPageSnapshot
    , loadCommitPageSnapshot = viaPool pool Import.loadCommitPageSnapshot
    , preparePreview = viaPool pool Import.preparePreview
    , commitBatchWithStatus = viaPool pool Import.commitImportBatchWithStatus
    , insertPayeeRule = viaPool pool PayeeRule.insertPayeeRule
    , listPayeeRules = viaPool pool PayeeRule.listPayeeRules
    , archivePayeeRule = viaPool pool PayeeRule.archivePayeeRule
    , unarchivePayeeRule = viaPool pool PayeeRule.unarchivePayeeRule
    , deletePayeeRule = viaPool pool PayeeRule.deletePayeeRule
    }

-- * Recurring

recurringStoreConn :: DbConn -> RecurringStore
recurringStoreConn conn =
  RecurringStore
    { list = Recurring.listRecurringRules conn
    , get = Recurring.getRecurringRule conn
    , insert = Recurring.insertRecurringRule conn
    , update = Recurring.updateRecurringRule conn
    , archive = Recurring.archiveRecurringRule conn
    , unarchive = Recurring.unarchiveRecurringRule conn
    , applyFundingPlan = Recurring.applyFundingPlan conn
    }

recurringStorePool :: DbPool -> RecurringStore
recurringStorePool pool =
  RecurringStore
    { list = viaPool pool Recurring.listRecurringRules
    , get = viaPool pool Recurring.getRecurringRule
    , insert = viaPool pool Recurring.insertRecurringRule
    , update = viaPool pool Recurring.updateRecurringRule
    , archive = viaPool pool Recurring.archiveRecurringRule
    , unarchive = viaPool pool Recurring.unarchiveRecurringRule
    , applyFundingPlan = viaPool pool Recurring.applyFundingPlan
    }

-- * Forecast

forecastStoreConn :: DbConn -> ForecastStore
forecastStoreConn conn =
  ForecastStore
    { ensureBaselineScenario = Forecast.ensureBaselineScenario conn
    , insertScenario = Forecast.insertScenario conn
    , cloneScenario = Forecast.cloneScenario conn
    , deleteScenario = Forecast.deleteScenario conn
    , toggleExcludeDiscretionary = Forecast.toggleExcludeDiscretionary conn
    , insertEvent = Forecast.insertForecastEvent conn
    , deleteEvent = Forecast.deleteForecastEvent conn
    , upsertAccountRate = Forecast.upsertAccountRate conn
    , deleteAccountRate = Forecast.deleteAccountRate conn
    , upsertRuleOverride = Forecast.upsertRuleOverride conn
    , deleteRuleOverride = Forecast.deleteRuleOverride conn
    , loadSnapshot = Forecast.loadForecastSnapshot conn
    }

forecastStorePool :: DbPool -> ForecastStore
forecastStorePool pool =
  ForecastStore
    { ensureBaselineScenario = viaPool pool Forecast.ensureBaselineScenario
    , insertScenario = viaPool pool Forecast.insertScenario
    , cloneScenario = viaPool pool Forecast.cloneScenario
    , deleteScenario = viaPool pool Forecast.deleteScenario
    , toggleExcludeDiscretionary = viaPool pool Forecast.toggleExcludeDiscretionary
    , insertEvent = viaPool pool Forecast.insertForecastEvent
    , deleteEvent = viaPool pool Forecast.deleteForecastEvent
    , upsertAccountRate = viaPool pool Forecast.upsertAccountRate
    , deleteAccountRate = viaPool pool Forecast.deleteAccountRate
    , upsertRuleOverride = viaPool pool Forecast.upsertRuleOverride
    , deleteRuleOverride = viaPool pool Forecast.deleteRuleOverride
    , loadSnapshot = viaPool pool Forecast.loadForecastSnapshot
    }

-- * Settings

settingsStoreConn :: DbConn -> SettingsStore
settingsStoreConn conn =
  SettingsStore
    { get = Settings.getUserSettings conn
    , update = Settings.updateUserSettings conn
    , pageSnapshot = Webhook.loadSettingsPageSnapshot conn
    }

settingsStorePool :: DbPool -> SettingsStore
settingsStorePool pool =
  SettingsStore
    { get = viaPool pool Settings.getUserSettings
    , update = viaPool pool Settings.updateUserSettings
    , pageSnapshot = viaPool pool Webhook.loadSettingsPageSnapshot
    }

-- * API tokens

apiTokenStoreConn :: DbConn -> ApiTokenStore
apiTokenStoreConn conn =
  ApiTokenStore
    { create = ApiToken.insertApiToken conn
    , list = ApiToken.listApiTokens conn
    , revoke = ApiToken.revokeApiToken conn
    , authenticate = ApiToken.authenticateToken conn
    }

apiTokenStorePool :: DbPool -> ApiTokenStore
apiTokenStorePool pool =
  ApiTokenStore
    { create = viaPool pool ApiToken.insertApiToken
    , list = viaPool pool ApiToken.listApiTokens
    , revoke = viaPool pool ApiToken.revokeApiToken
    , authenticate = viaPool pool ApiToken.authenticateToken
    }

-- * Webhooks

webhookStoreConn :: DbConn -> WebhookStore
webhookStoreConn conn =
  WebhookStore
    { list = Webhook.listWebhooks conn
    , create = Webhook.insertWebhook conn
    , toggleEnabled = Webhook.toggleWebhookEnabled conn
    , delete = Webhook.deleteWebhook conn
    , listEnabledForEvent = Webhook.listEnabledWebhooksForEvent conn
    }

webhookStorePool :: DbPool -> WebhookStore
webhookStorePool pool =
  WebhookStore
    { list = viaPool pool Webhook.listWebhooks
    , create = viaPool pool Webhook.insertWebhook
    , toggleEnabled = viaPool pool Webhook.toggleWebhookEnabled
    , delete = viaPool pool Webhook.deleteWebhook
    , listEnabledForEvent = viaPool pool Webhook.listEnabledWebhooksForEvent
    }

-- * Archive

archiveStoreConn :: DbConn -> ArchiveStore
archiveStoreConn conn =
  ArchiveStore
    { exportArchive = Archive.exportLedgerArchive conn
    , restoreArchive = Archive.restoreLedgerArchive conn
    }

archiveStorePool :: DbPool -> ArchiveStore
archiveStorePool pool =
  ArchiveStore
    { exportArchive = viaPool pool Archive.exportLedgerArchive
    , restoreArchive = viaPool pool Archive.restoreLedgerArchive
    }

-- * Export

exportStoreConn :: DbConn -> ExportStore
exportStoreConn conn = ExportStore {loadExportSnapshot = Export.loadExportSnapshot conn}

exportStorePool :: DbPool -> ExportStore
exportStorePool pool = ExportStore {loadExportSnapshot = viaPool pool Export.loadExportSnapshot}

-- * Maintenance

-- | Constructed once per backend boot (unlike every 'LedgerStore'
-- sub-store above, which is cheap to rebuild per call) because
-- 'Db.Backup.mkSerializedBackupAction' itself does real setup work —
-- it is the one, already-serialized backup action every caller shares,
-- so two concurrent "Create Backup" clicks queue behind one online
-- backup instead of racing the SQLite backup API against itself.
mkSqliteMaintenance :: DbPool -> FilePath -> IO MaintenanceOps
mkSqliteMaintenance pool dbPath = do
  backupAction <- Backup.mkSerializedBackupAction pool dbPath
  pure
    MaintenanceOps
      { createBackup = backupAction
      , checkIntegrity = viaPool pool Backup.checkIntegrity
      , eraseAllLedgerData = viaPool pool Maintenance.eraseAllLedgerData
      , snapshotToFile = \destPath ->
          viaPool pool $ \conn -> do
            result <- Backup.backupTo conn Backup.onlineStepPages Backup.onlineYieldMicros dbPath destPath
            pure (either (Left . Text.pack . show) (const (Right destPath)) result)
      }

-- | Track 10 Step T10-1 (DECOUPLE-04/05): the storage-agnostic ledger
-- interface every backend (today's SQLite, a future Postgres\/@hasql@)
-- implements, and every caller ("App.LedgerService", "Api.*",
-- "Infra.Webhook") will eventually call through instead of "Db.*"
-- directly (that migration is PR 2, Track 10 Step T10-2 — this module
-- adds the interface and its SQLite adapter with zero churn to any
-- existing caller).
--
-- A plain record-of-functions (@docs\/phases\/storage-decoupling-level2-spec.md@
-- §1): no @mtl@ repository typeclass tower, no @UndecidableInstances@.
-- 'LedgerStore' is one ledger scope — in single-user SQLite mode, one
-- checked-out connection or pool; in a future multi-user Postgres mode,
-- one @(pgPool, userId, ledgerId)@ closure — so every @WHERE ledger_id
-- = ?@ stays inside that backend's own adapter, never visible here.
--
-- __Strict import rule__ (enforced by review, not by @.hlint.yaml@
-- until the Track 10 Step T10-2 merge-gate lockdown): this module may
-- import only "Domain.*" and @base@\/@containers@\/@text@\/@time@ —
-- never @Db.*@ or @Database.SQLite.*@. A multi-step atomic operation
-- (an archive-if-clean guard, a cover-overspent sweep, an atomic
-- @(old, new)@-returning edit) is always a single method here, never a
-- pair of @beginTx@\/@commitTx@ calls — see the module header on
-- "Database.SQLite.TxCap.Tx" for why @ReadTx@\/@WriteTx@ themselves can
-- never leak past a backend's own adapter.
module Store.Ledger
  ( LedgerStore (..)
  , AccountStore (..)
  , CategoryStore (..)
  , TransactionStore (..)
  , BudgetStore (..)
  , GoalStore (..)
  , ImportStore (..)
  , RecurringStore (..)
  , ForecastStore (..)
  , SettingsStore (..)
  , ApiTokenStore (..)
  , WebhookStore (..)
  , ArchiveStore (..)
  , ExportStore (..)
  , MaintenanceOps (..)

    -- * Snapshot DTOs moved out of "Db.*" (zero churn: re-exported from
    -- their original "Db.*" home so every existing caller keeps working)
  , BudgetHistorySnapshot (..)
  , BudgetPageSnapshot (..)
  , ForecastSnapshot (..)
  , ExportSnapshot (..)
  , RestoreMode (..)
  , RestoreError (..)
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (Day, UTCTime)

import Domain.Account (Account, AccountStripItem)
import Domain.ApiToken (ApiToken, TokenScope)
import Domain.Archive (ArchiveEnvelope, ArchiveError)
import Domain.Budget
  ( Assignment
  , CopyAssignmentMode
  , CoverOverspentPlan
  , MonthlyBudget
  , MoveSource
  )
import Domain.Category (Category, CategoryGroup, ReorderDirection)
import Domain.Error (DomainError)
import Domain.Goal (CategoryGoal)
import Domain.Import (CommitRowInput, DuplicateStatus, ImportedRow)
import Domain.Import.Rules (PayeeRule, PayeeRuleDraft)
import Domain.Percentage (BasisPoints)
import Domain.Projection (ForecastEvent, ForecastEventDraft, ForecastRuleOverride, ForecastScenario)
import Domain.Recurring (FundMode, RecurringRule, RecurringRuleDraft)
import Domain.Settings (OverspendPolicy, SurplusPolicy, UserSettings)
import Domain.Transaction (Transaction, TransactionLine)
import Domain.Types
  ( AccountId
  , AccountType
  , ApiTokenId
  , CategoryGroupId
  , CategoryId
  , Cents
  , ForecastEventId
  , Iban
  , ImportHash
  , PayeeRuleId
  , PositiveCents
  , RecurringRuleId
  , ScenarioId
  , TransactionId
  , TransactionStatus
  , WebhookId
  , YearMonth
  )
import Domain.Webhook (Webhook, WebhookEventType)

-- | What every command/query in "App.LedgerService" and "Api.*"
-- ultimately runs against, in place of a raw @Db.Handle.DbConn@\/
-- @Db.Handle.DbPool@. One field per cohesive table group — never one
-- giant flat record — so a future backend only has to fill in the
-- sub-stores it actually differs on.
data LedgerStore = LedgerStore
  { accounts     :: AccountStore
  , categories   :: CategoryStore
  , transactions :: TransactionStore
  , budget       :: BudgetStore
  , goals        :: GoalStore
  , imports      :: ImportStore
  , recurring    :: RecurringStore
  , forecast     :: ForecastStore
  , settings     :: SettingsStore
  , apiTokens    :: ApiTokenStore
  , webhooks     :: WebhookStore
  , archive      :: ArchiveStore
  , export       :: ExportStore
  }

-- | Mirrors "Db.Account" \/ the account-shaped half of "Db.Transaction"
-- (@reconcileIfMatches@ lives here, not on 'TransactionStore', since
-- it reconciles an /account/, matching 'Db.Transaction.reconcileAccountIfMatches'’s
-- own account-balance precondition).
data AccountStore = AccountStore
  { create             :: Text -> AccountType -> Text -> IO (Either DomainError Account)
  , get                :: AccountId -> IO (Maybe Account)
  , list               :: IO [Account]
  , archiveIfClean     :: AccountId -> IO (Either DomainError ())
  , unarchive          :: AccountId -> IO ()
  , setIban            :: AccountId -> Maybe Iban -> IO (Either DomainError ())
  , reconcileIfMatches :: AccountId -> Cents -> IO (Either DomainError ())
  , loadAccountsSnapshot :: IO (UserSettings, [Account], [Transaction])
    -- ^ 'Db.Transaction.loadAccountsSnapshot': the one read-snapshot
    -- every account-centric page needs.
  }

-- | Category groups and categories (mirrors "Db.Category", plus
-- 'archiveIfClean' and 'pageSnapshot' which live in "Db.Budget" today
-- — see that module's own Haddock for why).
data CategoryStore = CategoryStore
  { insertGroup         :: Text -> IO (Either DomainError CategoryGroup)
  , renameGroup         :: CategoryGroupId -> Text -> IO (Either DomainError ())
  , reorderGroup        :: CategoryGroupId -> ReorderDirection -> IO ()
  , archiveGroupIfEmpty :: CategoryGroupId -> IO (Either DomainError ())
  , unarchiveGroup      :: CategoryGroupId -> IO ()
  , insert              :: CategoryGroupId -> Text -> IO (Either DomainError Category)
  , rename              :: CategoryId -> Text -> IO (Either DomainError ())
  , reorder             :: CategoryId -> ReorderDirection -> IO ()
  , archiveIfClean      :: YearMonth -> CategoryId -> IO (Either DomainError ())
  , unarchive           :: CategoryId -> IO ()
  , setRolloverPolicy   :: CategoryId -> Maybe OverspendPolicy -> Maybe SurplusPolicy -> IO ()
  , list                :: IO [Category]
  , pageSnapshot        :: IO (UserSettings, [Account], [Transaction], [CategoryGroup], [Category])
  }

-- | Record, edit and delete every 'Domain.Transaction.Categorization'
-- kind — mirrors "Db.Transaction" (minus the account-shaped
-- operations, see 'AccountStore').
data TransactionStore = TransactionStore
  { insertInflow :: AccountId -> Day -> Text -> TransactionStatus -> Cents -> Maybe ImportHash -> IO (Either DomainError Transaction)
  , insertSpending
      :: AccountId -> Day -> Text -> TransactionStatus -> NonEmpty TransactionLine -> Maybe ImportHash -> IO (Either DomainError Transaction)
  , insertTransferWithHashes
      :: (AccountId, AccountId) -> Day -> TransactionStatus -> Cents -> (Maybe ImportHash, Maybe ImportHash) -> IO (Either DomainError (Transaction, Transaction))
  , updateInflow :: TransactionId -> AccountId -> Day -> Text -> Cents -> IO (Either DomainError (Maybe (Transaction, Transaction)))
  , updateSpending
      :: TransactionId -> AccountId -> Day -> Text -> NonEmpty TransactionLine -> IO (Either DomainError (Maybe (Transaction, Transaction)))
  , updateTransfer :: TransactionId -> (AccountId, AccountId) -> Day -> Cents -> IO (Either DomainError (Maybe (Transaction, Transaction)))
  , delete         :: TransactionId -> IO (Either DomainError ())
  , setCleared     :: TransactionId -> IO ()
  , getByImportHash :: AccountId -> ImportHash -> IO (Maybe Transaction)
  , listAll        :: IO [Transaction]
  }

-- | Assignments, rollover-aware snapshots, and the atomic budgeting
-- plans (mirrors "Db.Assignment" + "Db.Budget").
data BudgetStore = BudgetStore
  { moveAssignment         :: YearMonth -> MoveSource -> CategoryId -> PositiveCents -> IO (Either DomainError ())
  , setAssignmentIfActive  :: CategoryId -> YearMonth -> Cents -> IO (Either DomainError ())
  , loadHistorySnapshot    :: YearMonth -> IO BudgetHistorySnapshot
  , loadPageSnapshot       :: YearMonth -> IO BudgetPageSnapshot
  , loadReportsSnapshot    :: IO ([Account], [CategoryGroup], [Category], [Transaction])
  , loadReportsPageSnapshot :: IO (UserSettings, [Account], [CategoryGroup], [Category], [Transaction])
  , loadQuickAddSnapshot   :: IO ([Account], [Category], UserSettings)
  , applyCopyPreviousMonth :: YearMonth -> CopyAssignmentMode -> IO (Either DomainError Int)
  , applyCoverOverspent    :: YearMonth -> IO (Either DomainError CoverOverspentPlan)
  , applyFundUnderfunded   :: YearMonth -> IO (Either DomainError Int)
  }

-- | Per-category savings goals (mirrors "Db.Goal").
data GoalStore = GoalStore
  { loadAll :: IO (Map CategoryId CategoryGoal)
  , get     :: CategoryId -> IO (Maybe CategoryGoal)
  , upsert  :: CategoryId -> CategoryGoal -> IO (Either DomainError ())
  , delete  :: CategoryId -> IO ()
  }

-- | Bank-statement import preview\/commit, plus payee-rule CRUD
-- (mirrors "Db.Import" + "Db.PayeeRule").
data ImportStore = ImportStore
  { loadImportPageSnapshot  :: IO (UserSettings, [Account], [Transaction], [Category], [PayeeRule])
  , loadPreviewPageSnapshot :: IO ([Account], [AccountStripItem], UserSettings)
  , loadCommitPageSnapshot  :: IO ([Account], [Category], [AccountStripItem], UserSettings)
  , preparePreview          :: AccountId -> [ImportedRow] -> IO ([Category], [PayeeRule], [(ImportedRow, DuplicateStatus)])
  , commitBatchWithStatus   :: TransactionStatus -> AccountId -> [CommitRowInput] -> IO (Either DomainError [CommitRowInput])
  , insertPayeeRule         :: PayeeRuleDraft -> IO (Either DomainError PayeeRule)
  , listPayeeRules          :: IO [PayeeRule]
  , archivePayeeRule        :: PayeeRuleId -> IO ()
  , unarchivePayeeRule      :: PayeeRuleId -> IO (Either DomainError ())
  , deletePayeeRule         :: PayeeRuleId -> IO ()
  }

-- | Recurring-rule CRUD and the atomic one-click funding plan (mirrors
-- "Db.Recurring").
data RecurringStore = RecurringStore
  { list             :: IO [RecurringRule]
  , get              :: RecurringRuleId -> IO (Maybe RecurringRule)
  , insert           :: RecurringRuleDraft -> IO (Either DomainError RecurringRule)
  , update           :: RecurringRuleId -> RecurringRuleDraft -> IO (Either DomainError (Maybe RecurringRule))
  , archive          :: RecurringRuleId -> IO ()
  , unarchive        :: RecurringRuleId -> IO (Either DomainError ())
  , applyFundingPlan :: YearMonth -> FundMode -> IO Int
  }

-- | Track F scenario CRUD, event\/rule-override\/account-rate CRUD, and
-- the one read-snapshot a projection needs (mirrors "Db.Forecast").
data ForecastStore = ForecastStore
  { ensureBaselineScenario     :: IO ScenarioId
  , insertScenario             :: Text -> IO (Either DomainError ScenarioId)
  , cloneScenario              :: ScenarioId -> Text -> IO (Either DomainError (Maybe ScenarioId))
  , deleteScenario             :: ScenarioId -> IO (Either DomainError ())
  , toggleExcludeDiscretionary :: ScenarioId -> IO ()
  , insertEvent                :: ScenarioId -> AccountId -> ForecastEventDraft -> IO (Either DomainError ForecastEvent)
  , deleteEvent                :: ScenarioId -> ForecastEventId -> IO ()
  , upsertAccountRate          :: ScenarioId -> AccountId -> BasisPoints -> IO (Either DomainError ())
  , deleteAccountRate          :: ScenarioId -> AccountId -> IO ()
  , upsertRuleOverride         :: ScenarioId -> RecurringRuleId -> ForecastRuleOverride -> IO (Either DomainError ())
  , deleteRuleOverride         :: ScenarioId -> RecurringRuleId -> IO ()
  , loadSnapshot               :: YearMonth -> IO ForecastSnapshot
  }

-- | The @user_settings@ singleton, plus the @\/settings@ page's own
-- combined snapshot (mirrors "Db.Settings" + "Db.Webhook"’s
-- 'Db.Webhook.loadSettingsPageSnapshot').
data SettingsStore = SettingsStore
  { get          :: IO UserSettings
  , update       :: UserSettings -> IO (Either DomainError ())
  , pageSnapshot :: IO ((UserSettings, [Account], [Transaction]), [ApiToken], [Webhook])
  }

-- | Personal-access-token CRUD and authentication (mirrors
-- "Db.ApiToken").
data ApiTokenStore = ApiTokenStore
  { create       :: Text -> Set TokenScope -> Text -> IO (Either DomainError ApiToken)
  , list         :: IO [ApiToken]
  , revoke       :: ApiTokenId -> IO ()
  , authenticate :: Text -> IO (Maybe ApiToken)
  }

-- | Outbound-webhook registration CRUD, plus the one lookup
-- "Infra.Webhook"'s delivery worker needs (mirrors "Db.Webhook").
data WebhookStore = WebhookStore
  { list                :: IO [Webhook]
  , create              :: Text -> Text -> Set WebhookEventType -> Text -> IO (Either DomainError Webhook)
  , toggleEnabled        :: WebhookId -> IO ()
  , delete               :: WebhookId -> IO ()
  , listEnabledForEvent  :: WebhookEventType -> IO [Webhook]
  }

-- | The portable GDPR ledger archive: export the whole ledger, or
-- restore one back (mirrors "Db.Archive"). @restoreArchive@ takes the
-- on-disk database path explicitly (rather than baking it into
-- 'LedgerStore' itself) purely for its own pre-restore backup, exactly
-- as 'Db.Archive.restoreLedgerArchive' does today.
data ArchiveStore = ArchiveStore
  { exportArchive  :: UTCTime -> IO ArchiveEnvelope
  , restoreArchive :: FilePath -> RestoreMode -> ArchiveEnvelope -> IO (Either RestoreError ())
  }

-- | The lossy @\/export\/ledger.csv@\/@.json@ read-snapshot (mirrors
-- "Db.Export").
newtype ExportStore = ExportStore
  { loadExportSnapshot :: IO ExportSnapshot
  }

-- | Backup, integrity-check and right-to-erasure maintenance ops that
-- don't belong to any one ledger table — constructed once per backend
-- (@Db.Sqlite.Store.mkSqliteMaintenance@ closes over a pool and the
-- on-disk db path), not per 'LedgerStore' call.
data MaintenanceOps = MaintenanceOps
  { createBackup       :: IO (Either Text FilePath)
    -- ^ The one, already-serialized backup action (Storage Decoupling
    -- Level 1, DECOUPLE-02) — concurrent callers share one in-flight
    -- backup instead of racing the online backup API against itself.
  , checkIntegrity     :: IO (Either [Text] ())
  , eraseAllLedgerData :: IO ()
    -- ^ GDPR right-to-erasure (@docs\/phases\/gdpr-portable-bundle-spec.md@
    -- §3) — may throw a backend-specific exception (e.g.
    -- @Db.Maintenance.WalCheckpointBusy@) on a wipe that could not
    -- fully clear the write-ahead log; deliberately kept out of this
    -- type so 'Store.Ledger' never has to name a backend's own
    -- exception type.
  , snapshotToFile     :: FilePath -> IO (Either Text FilePath)
    -- ^ A verified, integrity-checked copy of the whole database at an
    -- explicit destination path (@GET \/export\/snapshot.db@) — unlike
    -- 'createBackup', the caller picks where the copy lands.
  }

-- * Snapshot DTOs moved out of "Db.*" (DECOUPLE-04)

-- | 'Db.Budget.loadBudgetHistorySnapshot'’s own read-snapshot: every
-- rollover-aware page's five tables, plus the user's settings, on one
-- consistent point-in-time view of the ledger.
data BudgetHistorySnapshot = BudgetHistorySnapshot
  { settings     :: UserSettings
  , accounts     :: [Account]
  , groups       :: [CategoryGroup]
  , categories   :: [Category]
  , budgets      :: [MonthlyBudget]
  , assignments  :: [Assignment]
  , transactions :: [Transaction]
  }
  deriving stock (Eq, Show)

-- | The further fold @\/budget@ and @\/recurring@ both need — history
-- plus goals plus recurring rules.
data BudgetPageSnapshot = BudgetPageSnapshot
  { history        :: BudgetHistorySnapshot
  , goals          :: Map CategoryId CategoryGoal
  , recurringRules :: [RecurringRule]
  }
  deriving stock (Eq, Show)

-- | 'Db.Forecast.loadForecastSnapshot'’s own read-snapshot: a budget
-- history, extended with recurring rules and every forecast scenario.
data ForecastSnapshot = ForecastSnapshot
  { settings       :: UserSettings
  , accounts       :: [Account]
  , categoryGroups :: [CategoryGroup]
  , categories     :: [Category]
  , budgets        :: [MonthlyBudget]
  , transactions   :: [Transaction]
  , rules          :: [RecurringRule]
  , assignments    :: [Assignment]
  , scenarios      :: [ForecastScenario]
  }
  deriving stock (Eq, Show)

-- | 'Db.Export.loadExportSnapshot'’s own read-snapshot for the lossy
-- @\/export\/ledger.csv@\/@.json@ Export Center.
data ExportSnapshot = ExportSnapshot
  { settings       :: UserSettings
  , accounts       :: [Account]
  , categoryGroups :: [CategoryGroup]
  , categories     :: [Category]
  , assignments    :: [Assignment]
  , transactions   :: [Transaction]
  , recurringRules :: [RecurringRule]
  , payeeRules     :: [PayeeRule]
  , scenarios      :: [ForecastScenario]
  }
  deriving stock (Eq, Show)

-- | Whether 'ArchiveStore.restoreArchive' may assume the target is
-- already empty ('IntoEmpty', the CLI's own @--into-empty@ flag) or
-- must take a verified backup first and wipe it itself
-- ('ReplaceWithBackup', every web-UI restore).
data RestoreMode = IntoEmpty | ReplaceWithBackup
  deriving stock (Eq, Show)

-- | Everything 'ArchiveStore.restoreArchive' can refuse before it ever
-- writes a row — distinct from 'Domain.Archive.ArchiveError' (a
-- problem with the archive itself). 'RestoreBackupFailed' carries its
-- backend's own backup failure already rendered to 'Text' (rather than
-- a backend-specific error type, e.g.
-- @Database.SQLite.TxCap.Backup.BackupError@), so this type never has
-- to import anything past "Domain.*".
data RestoreError
  = RestoreHashMismatch
  | RestoreValidationFailed (NonEmpty ArchiveError)
  | RestoreTargetNotEmpty
  | RestoreBackupFailed Text
  deriving stock (Eq, Show)

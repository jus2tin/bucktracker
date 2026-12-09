-- | Track 7 Step T7-1: the Db-layer half of the portable ledger archive
-- (@docs\/phases\/gdpr-portable-bundle-spec.md@ §2) — 'exportLedgerArchive'
-- reads the complete current schema off one consistent 'Db.Tx.withReadTx'
-- snapshot (mirrors "Db.Export"'s own composition, extended with
-- category goals and user settings, neither of which the existing
-- lossy export needs); 'restoreLedgerArchive' re-validates the archive
-- via 'Domain.Archive.validateAndVerifyArchive' and, only once that
-- passes, inserts every row back with its original id preserved
-- exactly, inside one atomic transaction.
module Db.Archive
  ( exportLedgerArchive
  , exportLedgerArchiveConn
  , RestoreMode (..)
  , RestoreError (..)
  , restoreLedgerArchive
  , restoreLedgerArchiveConn
  ) where

import Control.Monad (forM_, unless)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.List.NonEmpty as NE
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, Only (Only), execute, executeMany, query_, (:.) (..))

import qualified Db.Account as Account
import qualified Db.Assignment as Assignment
import qualified Db.Backup as Backup
import qualified Db.Category as Category
import Db.Field ()
import qualified Db.Forecast as Forecast
import qualified Db.Goal as Goal
import Db.Handle (DbConn, unwrapDbConn, wrapDbConn)
import qualified Db.Maintenance as Maintenance
import qualified Db.PayeeRule as PayeeRule
import qualified Db.Recurring as Recurring
import qualified Db.Settings as Settings
import qualified Db.Transaction as Transaction
import Db.Tx (ReadTx, readTxConn, withImmediateTransactionE, withReadTx)

import Domain.Account (Account)
import Domain.Archive
  ( ArchiveEnvelope (..)
  , ArchiveError
  , LedgerArchiveV1 (..)
  , buildArchiveEnvelope
  , validateAndVerifyArchive
  , verifiedLedger
  , verifyPayloadSha256
  )
import Domain.Budget (Assignment (..))
import Domain.Category (Category, CategoryGroup)
import Domain.Goal (CategoryGoal, goalKind, goalTarget, goalTargetMonth)
import Domain.Import.Rules (PayeeRule, payeeRuleActionParts)
import Domain.Percentage (basisPointsValue)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastEvent
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  )
import Domain.Recurring (RecurringRule, scheduleAnchorMonth, scheduleCadence)
import Domain.Settings (UserSettings (..), overspendPolicyToText, surplusPolicyCap, surplusPolicyTag)
import Domain.Transaction (Categorization (..), Transaction, TransactionLine (..))
import Domain.Types
  ( AccountId
  , CategoryId
  , Cents
  , ScenarioId
  , TransferId
  , centsValue
  , dayOfMonthToInt
  , monthOfYearToInt
  , positiveCentsToCents
  )
import Domain.Validation (nonEmptyNameToText)

-- | Every table 'Domain.Archive.LedgerArchiveV1' models, read off one
-- 'Db.Tx.withReadTx' snapshot — same reasoning as "Db.Export"'s own
-- 'Db.Export.loadExportSnapshot' (a concurrent write mid-export must
-- never leave the archive describing two different moments in time),
-- extended with 'Db.Goal.loadCategoryGoals' and 'Db.Settings.getUserSettings',
-- and with every forecast scenario (not just the unarchived ones
-- "Db.Export" itself only ever needs to show the live UI) so GDPR
-- portability never silently drops an archived scenario.
exportLedgerArchive :: Connection -> UTCTime -> IO ArchiveEnvelope
exportLedgerArchive conn exportedAt = do
  ledger' <- withReadTx conn $ \tx -> do
    let txConn = wrapDbConn (readTxConn tx)
    accounts' <- Account.listAccounts txConn
    groups' <- Category.listCategoryGroups txConn
    cats' <- Category.listCategories txConn
    goalsMap <- Goal.loadCategoryGoals txConn
    assigns <- Assignment.listAllAssignmentsTx tx
    txs <- Transaction.listAllTransactionsTx tx
    rules <- Recurring.listRecurringRulesTx tx
    payeeRulesList <- PayeeRule.listPayeeRulesTx tx
    settings' <- Settings.getUserSettings txConn
    scenarioRows <- allScenarioRowsTx tx
    scenarios <- traverse (Forecast.assembleScenario tx) scenarioRows
    pure
      LedgerArchiveV1
        { settings = Just settings'
        , accounts = accounts'
        , categoryGroups = groups'
        , categories = cats'
        , categoryGoals = Map.toList goalsMap
        , assignments = assigns
        , transactions = txs
        , recurringRules = rules
        , payeeRules = payeeRulesList
        , forecastScenarios = scenarios
        }
  pure (buildArchiveEnvelope exportedAt ledger')

-- | 'exportLedgerArchive', through the opaque 'DbConn' boundary
-- (Storage Decoupling Level 1) instead of a raw 'Database.SQLite.Simple.Connection'
-- — "Api.Export" calls this one, never 'exportLedgerArchive' itself,
-- so it never has to import @Database.SQLite.Simple@ or
-- 'Db.Handle.unwrapDbConn' at all.
exportLedgerArchiveConn :: DbConn -> UTCTime -> IO ArchiveEnvelope
exportLedgerArchiveConn dbConn = exportLedgerArchive (unwrapDbConn dbConn)

-- | Every @forecast_scenarios@ row, archived or not — 'Db.Forecast.listScenarioRowsTx'
-- itself only ever lists the unarchived ones (right for the live \/forecast
-- UI, wrong for a lossless export: an archived scenario must still come
-- back out on restore).
allScenarioRowsTx :: ReadTx -> IO [(ScenarioId, Text, Bool, Bool)]
allScenarioRowsTx tx =
  query_ (readTxConn tx) "SELECT id, name, is_baseline, exclude_discretionary FROM forecast_scenarios ORDER BY id"

-- * Restore

-- | How 'restoreLedgerArchive' is allowed to touch the target database:
-- either it must already be empty of ledger data, or the caller accepts
-- a verified pre-restore backup (via "Db.Backup") followed by a full
-- 'Db.Maintenance.eraseAllLedgerData' wipe before the archive's rows go
-- back in. Never a silent merge with existing data — both modes end
-- with a genuinely empty target, so inserting every id exactly as the
-- archive recorded it can never collide with a row already there.
data RestoreMode = IntoEmpty | ReplaceWithBackup
  deriving stock (Eq, Show)

-- | Everything 'restoreLedgerArchive' can refuse before it ever writes
-- a row — distinct from 'Domain.Archive.ArchiveError' (a problem with
-- the archive itself) since a hash mismatch, a non-empty target, and a
-- failed pre-restore backup are all Db-layer\/IO concerns the pure
-- 'Domain.Archive' module has no way to see.
data RestoreError
  = RestoreHashMismatch
  | RestoreValidationFailed (NonEmpty ArchiveError)
  | RestoreTargetNotEmpty
  | RestoreBackupFailed Backup.BackupError
  deriving stock (Eq, Show)

-- | Restores @envelope@ into the database @conn@ is connected to
-- (whose on-disk path is @dbPath@, needed only for 'Db.Backup.createTimestampedBackup').
-- Checks, strictly in this order, before a single row is written:
-- (1) 'Domain.Archive.verifyPayloadSha256' — a tampered\/corrupted file
-- is rejected outright; (2) 'Domain.Archive.validateAndVerifyArchive' —
-- every cross-entity invariant ("Domain.Archive"'s own ticket) must
-- hold; (3) for 'ReplaceWithBackup', a verified backup is made and the
-- target wiped via 'Db.Maintenance.eraseAllLedgerData'. Only then does
-- it insert every table, in dependency order, preserving every
-- original id exactly — and for 'IntoEmpty', the "is the target
-- actually empty" check itself runs *inside* that very same
-- 'Db.Tx.withImmediateTransactionE', alongside the inserts, rather than
-- as a separate check beforehand: two concurrent restores could
-- otherwise both pass a standalone emptiness check before either had
-- written a row (AUDIT T71-03).
restoreLedgerArchive :: Connection -> FilePath -> RestoreMode -> ArchiveEnvelope -> IO (Either RestoreError ())
restoreLedgerArchive conn dbPath mode envelope
  | not (verifyPayloadSha256 envelope) = pure (Left RestoreHashMismatch)
  | otherwise = case validateAndVerifyArchive envelope.ledger of
      Left errs -> pure (Left (RestoreValidationFailed errs))
      Right verified -> do
        prep <- prepareTarget
        case prep of
          Left err -> pure (Left err)
          Right () -> withImmediateTransactionE conn (insertIntoEmptiedTarget (verifiedLedger verified))
  where
    prepareTarget = case mode of
      IntoEmpty -> pure (Right ())
      ReplaceWithBackup -> do
        backupResult <-
          Backup.createTimestampedBackup conn Backup.offlineStepPages Backup.offlineYieldMicros dbPath "pre-restore" 20
        case backupResult of
          Left err -> pure (Left (RestoreBackupFailed err))
          Right _backupPath -> do
            Maintenance.eraseAllLedgerData conn
            pure (Right ())

    insertIntoEmptiedTarget :: LedgerArchiveV1 -> ExceptT RestoreError IO ()
    insertIntoEmptiedTarget ledger' = do
      case mode of
        IntoEmpty -> do
          isEmpty <- liftIO (isLedgerEmpty conn)
          unless isEmpty (throwError RestoreTargetNotEmpty)
        ReplaceWithBackup -> pure ()
      liftIO (insertVerifiedLedger conn envelope.exportedAt ledger')

-- | 'restoreLedgerArchive', through the opaque 'DbConn' boundary
-- instead of a raw 'Database.SQLite.Simple.Connection' — "Api.Export"'s
-- own @POST \/export\/restore-json@ calls this one.
restoreLedgerArchiveConn :: DbConn -> FilePath -> RestoreMode -> ArchiveEnvelope -> IO (Either RestoreError ())
restoreLedgerArchiveConn dbConn = restoreLedgerArchive (unwrapDbConn dbConn)

-- | 'True' iff every ledger table 'exportLedgerArchive' reads is empty
-- — a single scalar aggregate query, so there is nothing to parse
-- besides the one row @COUNT(*)@ (with no grouping) always returns.
isLedgerEmpty :: Connection -> IO Bool
isLedgerEmpty conn = do
  rows <-
    query_
      conn
      "SELECT (SELECT COUNT(*) FROM accounts) + (SELECT COUNT(*) FROM category_groups) + \
        \(SELECT COUNT(*) FROM categories) + (SELECT COUNT(*) FROM transactions) + \
        \(SELECT COUNT(*) FROM recurring_rules) + (SELECT COUNT(*) FROM payee_rules) + \
        \(SELECT COUNT(*) FROM forecast_scenarios) + (SELECT COUNT(*) FROM user_settings)"
  case rows of
    [Only n] -> pure (n == (0 :: Int))
    _ -> pure False -- unreachable: a scalar aggregate with no GROUP BY always returns exactly one row

-- | Inserts every table in 'Domain.Archive.LedgerArchiveV1', in
-- dependency order (category groups, then categories, then accounts —
-- a credit card's own @payment_category_id@ must already exist — then
-- transfers\/transactions\/lines, then everything else), preserving
-- every original id exactly. @asOf@ stands in for the one column no
-- domain type here carries (@transfers.created_at@, @forecast_scenarios.created_at@):
-- the archive's own 'Domain.Archive.exportedAt' timestamp, since the
-- original value was never part of what "Domain.Archive" models and so
-- was never preserved losslessly in the first place. Runs no
-- transaction of its own — the caller ('restoreLedgerArchive') always
-- runs this inside its own 'Db.Tx.withImmediateTransactionE', alongside
-- the 'IntoEmpty' emptiness check.
insertVerifiedLedger :: Connection -> UTCTime -> LedgerArchiveV1 -> IO ()
insertVerifiedLedger conn asOf ledger' = do
  forM_ ledger'.categoryGroups insertCategoryGroup
  forM_ ledger'.categories insertCategory
  forM_ ledger'.accounts insertAccount
  forM_ (transferIdsOf ledger'.transactions) insertTransfer
  forM_ ledger'.transactions insertTransaction
  forM_ ledger'.assignments insertAssignment
  forM_ ledger'.categoryGoals insertCategoryGoal
  forM_ ledger'.recurringRules insertRecurringRule
  forM_ ledger'.payeeRules insertPayeeRule
  forM_ ledger'.forecastScenarios insertForecastScenario
  forM_ ledger'.settings insertUserSettings
  where
    insertCategoryGroup :: CategoryGroup -> IO ()
    insertCategoryGroup cg =
      execute
        conn
        "INSERT INTO category_groups (id, name, archived_at, sort_order) VALUES (?, ?, ?, ?)"
        (cg.id, cg.name, cg.archivedAt, cg.sortOrder)

    insertCategory :: Category -> IO ()
    insertCategory cat =
      execute
        conn
        "INSERT INTO categories \
          \(id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents) \
          \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
        ( (cat.id, cat.groupId, cat.name, cat.archivedAt, cat.sortOrder)
            :. ( fmap overspendPolicyToText cat.overspendOverride
               , fmap surplusPolicyTag cat.surplusOverride
               , cat.surplusOverride >>= surplusPolicyCap
               )
        )

    insertAccount :: Account -> IO ()
    insertAccount acc =
      execute
        conn
        "INSERT INTO accounts (id, name, type, archived_at, iban, last_reconciled_at, payment_category_id) \
          \VALUES (?, ?, ?, ?, ?, ?, ?)"
        (acc.id, acc.name, acc.accountType, acc.archivedAt, acc.iban, acc.lastReconciledAt, acc.paymentCategoryId)

    insertTransfer :: TransferId -> IO ()
    insertTransfer tid =
      execute conn "INSERT INTO transfers (id, created_at) VALUES (?, ?)" (tid, asOf)

    insertTransaction :: Transaction -> IO ()
    insertTransaction tx = do
      let (kindText, amt, transferId, counterpartId) = categorizationColumns tx.categorization
      execute
        conn
        "INSERT INTO transactions \
          \(id, account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
          \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ( (tx.id, tx.accountId, tx.date, tx.payee, tx.status, kindText :: Text, amt)
            :. (transferId, counterpartId, tx.importHash)
        )
      case tx.categorization of
        Categorized ls ->
          executeMany
            conn
            "INSERT INTO transaction_lines (transaction_id, category_id, amount) VALUES (?, ?, ?)"
            [(tx.id, l.categoryId, l.amount) | l <- NE.toList ls]
        _ -> pure ()

    insertAssignment :: Assignment -> IO ()
    insertAssignment a =
      execute
        conn
        "INSERT INTO assignments (category_id, year, month, amount) VALUES (?, ?, ?, ?)"
        (a.categoryId, a.month.year, a.month.month, a.amount)

    insertCategoryGoal :: (CategoryId, CategoryGoal) -> IO ()
    insertCategoryGoal (cid, goal) =
      execute
        conn
        "INSERT INTO category_goals (category_id, goal_kind, target_cents, target_year, target_month) VALUES (?, ?, ?, ?, ?)"
        ( (cid, goalKind goal, centsValue (positiveCentsToCents (goalTarget goal)))
            :. (fmap (.year) (goalTargetMonth goal), fmap (.month) (goalTargetMonth goal))
        )

    insertRecurringRule :: RecurringRule -> IO ()
    insertRecurringRule r =
      execute
        conn
        "INSERT INTO recurring_rules \
          \(id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at) \
          \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ( (r.id, r.name, r.payeeMatch, r.categoryId, positiveCentsToCents r.amount, scheduleCadence r.schedule, dayOfMonthToInt r.expectedDay)
            :. (fmap monthOfYearToInt (scheduleAnchorMonth r.schedule), r.isFixedObligation, r.archivedAt)
        )

    insertPayeeRule :: PayeeRule -> IO ()
    insertPayeeRule rule =
      execute
        conn
        "INSERT INTO payee_rules \
          \(id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
        ((rule.id, rule.rulePattern, rule.matchMode, kindText :: Text, targetCid) :. (targetAid, rule.priority, rule.archivedAt))
      where
        (kindText, targetCid, targetAid) = payeeRuleActionParts rule.action

    insertForecastScenario :: ForecastScenario -> IO ()
    insertForecastScenario scenario = do
      execute
        conn
        "INSERT INTO forecast_scenarios (id, name, is_baseline, exclude_discretionary, created_at, archived_at) \
          \VALUES (?, ?, ?, ?, ?, ?)"
        (scenario.id, scenario.name, scenario.isBaseline, scenario.excludeDiscretionary, asOf, scenario.archivedAt)
      forM_ scenario.events insertForecastEvent
      forM_ (Map.toList scenario.ruleOverrides) (insertRuleOverride scenario.id)
      forM_ (Map.toList scenario.accountRates) (insertAccountRate scenario.id)

    insertForecastEvent :: ForecastEvent -> IO ()
    insertForecastEvent ev =
      execute
        conn
        "INSERT INTO forecast_events \
          \(id, scenario_id, name, account_id, kind, category_id, counterpart_account_id, amount, cadence, start_date, end_date, expected_day) \
          \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ( (ev.id, ev.scenarioId, nonEmptyNameToText ev.name, ev.accountId, actKind :: Text, actCid)
            :. (actAid, positiveCentsToCents ev.amount, ev.cadence, ev.startDate, ev.endDate, dayOfMonthToInt ev.expectedDay)
        )
      where
        (actKind, actCid, actAid) = forecastActionParts ev.action

    insertRuleOverride scenarioId (rid, ov) =
      execute
        conn
        "INSERT INTO forecast_rule_overrides (scenario_id, recurring_rule_id, is_paused, override_amount) VALUES (?, ?, ?, ?)"
        (scenarioId, rid, isPaused, overrideAmt)
      where
        (isPaused, overrideAmt) = ruleOverrideColumns ov

    insertAccountRate scenarioId (aid, bp) =
      execute
        conn
        "INSERT INTO forecast_account_rates (scenario_id, account_id, annual_rate_bp) VALUES (?, ?, ?)"
        (scenarioId, aid, basisPointsValue bp)

    insertUserSettings :: UserSettings -> IO ()
    insertUserSettings s =
      execute
        conn
        "INSERT INTO user_settings \
          \(id, theme_mode, accent_palette, ui_density, number_locale, default_landing, \
            \default_overspend_policy, default_surplus_policy, default_surplus_cap_cents) \
          \VALUES (1, ?, ?, ?, ?, ?, ?, ?, ?)"
        ( (s.themeMode, s.accentPalette, s.uiDensity, s.numberLocale, s.defaultLanding, s.defaultOverspendPolicy)
            :. (surplusPolicyTag s.defaultSurplusPolicy, surplusPolicyCap s.defaultSurplusPolicy)
        )

-- | A distinct, globally-unique 'TransferId' per transfer pair — each
-- id appears twice in @transactions@ (once per leg), so this
-- deduplicates via 'Data.Map.Strict' rather than a naive, quadratic
-- 'Data.List.nub'.
transferIdsOf :: [Transaction] -> [TransferId]
transferIdsOf txs = Map.keys (Map.fromList [(tid, ()) | tx <- txs, TransferLeg tid _ _ <- [tx.categorization]])

-- | The @(kind, amount, transfer_id, counterpart_account_id)@ column
-- values @transactions@' own kind-coupling @CHECK@ requires — mirrors
-- 'Db.Transaction.Write''s insert conventions exactly.
categorizationColumns :: Categorization -> (Text, Maybe Cents, Maybe TransferId, Maybe AccountId)
categorizationColumns (Categorized _) = ("categorized", Nothing, Nothing, Nothing)
categorizationColumns (Inflow amt) = ("inflow", Just amt, Nothing, Nothing)
categorizationColumns (TransferLeg tid otherAcc amt) = ("transfer", Just amt, Just tid, Just otherAcc)

-- | The @(kind, category_id, counterpart_account_id)@ column values
-- @forecast_events@' own kind-coupling @CHECK@ requires — mirrors
-- 'Db.Forecast.actionKind'\/'Db.Forecast.actionCategoryId'\/'Db.Forecast.actionCounterpartId'
-- (not exported, so restated here rather than imported).
forecastActionParts :: ForecastAction -> (Text, Maybe CategoryId, Maybe AccountId)
forecastActionParts PlannedInflow = ("inflow", Nothing, Nothing)
forecastActionParts (PlannedExpense cid) = ("expense", Just cid, Nothing)
forecastActionParts (PlannedTransfer aid) = ("transfer", Nothing, Just aid)

-- | The @(is_paused, override_amount)@ column pair — mirrors
-- 'Db.Forecast.upsertRuleOverride''s own @case@ exactly.
ruleOverrideColumns :: ForecastRuleOverride -> (Bool, Maybe Cents)
ruleOverrideColumns PauseRule = (True, Nothing)
ruleOverrideColumns (OverrideAmount amt) = (False, Just (positiveCentsToCents amt))

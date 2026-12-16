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

import Control.Exception.Safe (try)
import Control.Monad (forM_, unless)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Time (UTCTime)
import Database.SQLite.Simple (Connection, Only (Only), execute, query_, (:.) (..))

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
import qualified Db.Transaction.Write as TransactionWrite
import Db.Tx (WriteTx, readTxConn, withReadTx, withWriteTxE, writeTxConn)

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
import Domain.Goal (CategoryGoal, goalKind, goalTarget, goalTargetMonth)
import Domain.Projection (ForecastScenario (..))
import Domain.Settings (UserSettings (..), surplusPolicyCap, surplusPolicyTag)
import Domain.Transaction (Categorization (TransferLeg), Transaction)
import Domain.Types (CategoryId, TransferId, centsValue, positiveCentsToCents)

-- | Every table 'Domain.Archive.LedgerArchiveV1' models, read off one
-- 'Db.Tx.withReadTx' snapshot — same reasoning as "Db.Export"'s own
-- 'Db.Export.loadExportSnapshot' (a concurrent write mid-export must
-- never leave the archive describing two different moments in time),
-- extended with 'Db.Goal.loadCategoryGoals' and 'Db.Settings.getUserSettings',
-- and with every forecast scenario (not just the unarchived ones
-- "Db.Export" itself only ever needs to show the live UI) so GDPR
-- portability never silently drops an archived scenario. @transactions@
-- is re-sorted by id (AUDIT-41): 'Db.Transaction.listAllTransactionsTx'
-- orders @(date, id)@, the right order for a human-facing transaction
-- list but not a stable one across an export\/restore\/re-export cycle
-- — a restored transaction keeps its exact original id
-- ('Db.Transaction.Write.insertTransactionWithId') but that id's
-- position among rows with the same or an out-of-order @date@ can
-- still shift, which previously broke ARCH-1's own "re-exports a
-- byte-identical archive" guarantee for any ledger whose ids and dates
-- aren't already in the same relative order. @forecastScenarios@ is
-- re-sorted by id for the exact same reason:
-- 'Db.Forecast.listForecastScenariosTx' orders @(is_baseline DESC,
-- id)@ — right for @\/forecast@'s own scenario picker, which always
-- wants the baseline scenario first, but not stable across a restore
-- unless the baseline scenario already happened to be first in the
-- archive's own list.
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
    scenarios <- Forecast.listForecastScenariosTx Forecast.AllScenarios tx
    pure
      LedgerArchiveV1
        { settings = Just settings'
        , accounts = accounts'
        , categoryGroups = groups'
        , categories = cats'
        , categoryGoals = Map.toList goalsMap
        , assignments = assigns
        , transactions = sortOn (.id) txs
        , recurringRules = rules
        , payeeRules = payeeRulesList
        , forecastScenarios = sortOn (.id) scenarios
        }
  pure (buildArchiveEnvelope exportedAt ledger')

-- | 'exportLedgerArchive', through the opaque 'DbConn' boundary
-- (Storage Decoupling Level 1) instead of a raw 'Database.SQLite.Simple.Connection'
-- — "Api.Export" calls this one, never 'exportLedgerArchive' itself,
-- so it never has to import @Database.SQLite.Simple@ or
-- 'Db.Handle.unwrapDbConn' at all.
exportLedgerArchiveConn :: DbConn -> UTCTime -> IO ArchiveEnvelope
exportLedgerArchiveConn dbConn = exportLedgerArchive (unwrapDbConn dbConn)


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
          Right () -> withWriteTxE conn (insertIntoEmptiedTarget (verifiedLedger verified))
  where
    prepareTarget = case mode of
      IntoEmpty -> pure (Right ())
      ReplaceWithBackup -> do
        backupResult <-
          Backup.createTimestampedBackup conn Backup.offlineStepPages Backup.offlineYieldMicros dbPath "pre-restore" 20
        case backupResult of
          Left err -> pure (Left (RestoreBackupFailed err))
          Right _backupPath -> do
            -- AUDIT-42: a busy WAL checkpoint only means the *old*
            -- ledger's bytes may linger in the -wal file, which is moot
            -- here (the backup just taken holds them all anyway).
            -- Letting it abort would strand the target erased but not
            -- yet restored.
            _ <- try (Maintenance.eraseAllLedgerData conn) :: IO (Either Maintenance.WalCheckpointBusy ())
            pure (Right ())

    insertIntoEmptiedTarget :: LedgerArchiveV1 -> WriteTx -> ExceptT RestoreError IO ()
    insertIntoEmptiedTarget ledger' tx = do
      case mode of
        IntoEmpty -> do
          isEmpty <- liftIO (isLedgerEmpty (writeTxConn tx))
          unless isEmpty (throwError RestoreTargetNotEmpty)
        ReplaceWithBackup -> pure ()
      liftIO (insertVerifiedLedger tx envelope.exportedAt ledger')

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
-- every original id exactly, by delegating to each owning @Db.*@
-- module's own explicit-id @*WithId@ 'WriteTx' helper (AUDIT-40) —
-- so there is exactly one place each table's own @INSERT@ column list
-- is spelled out (Track 8 @schema-squash-v1@), this module included.
-- @asOf@ stands in for the one column no domain type here carries
-- (@transfers.created_at@, @forecast_scenarios.created_at@): the
-- archive's own 'Domain.Archive.exportedAt' timestamp, since the
-- original value was never part of what "Domain.Archive" models and so
-- was never preserved losslessly in the first place. Runs no
-- transaction of its own — the caller ('restoreLedgerArchive') always
-- runs this inside its own already-open 'Db.Tx.WriteTx', alongside the
-- 'IntoEmpty' emptiness check.
insertVerifiedLedger :: WriteTx -> UTCTime -> LedgerArchiveV1 -> IO ()
insertVerifiedLedger tx asOf ledger' = do
  forM_ ledger'.categoryGroups (Category.insertCategoryGroupWithId tx)
  forM_ ledger'.categories (Category.insertCategoryWithId tx)
  forM_ ledger'.accounts (Account.insertAccountWithId tx)
  forM_ (transferIdsOf ledger'.transactions) (\tid -> TransactionWrite.insertTransferRowWithId tx tid asOf)
  forM_ ledger'.transactions (TransactionWrite.insertTransactionWithId tx)
  forM_ ledger'.assignments insertAssignment
  forM_ ledger'.categoryGoals insertCategoryGoal
  forM_ ledger'.recurringRules (Recurring.insertRecurringRuleWithId tx)
  forM_ ledger'.payeeRules (PayeeRule.insertPayeeRuleWithId tx)
  forM_ ledger'.forecastScenarios insertForecastScenario
  forM_ ledger'.settings insertUserSettings
  where
    conn = writeTxConn tx

    -- Not delegated to a shared @Db.Assignment@\/@Db.Goal@\/@Db.Settings@
    -- helper (unlike every table above): none of those three tables has
    -- its own surrogate @id@ column for this restore to preserve, so
    -- there is no "explicit-id insert" distinct from each module's
    -- existing upsert-oriented write path to delegate to.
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

    insertForecastScenario :: ForecastScenario -> IO ()
    insertForecastScenario scenario = do
      Forecast.insertForecastScenarioRowWithId tx asOf scenario
      forM_ scenario.events (Forecast.insertForecastEventWithId tx)
      forM_ (Map.toList scenario.ruleOverrides) (Forecast.insertRuleOverrideRowWithId tx scenario.id)
      forM_ (Map.toList scenario.accountRates) (Forecast.insertAccountRateRowWithId tx scenario.id)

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

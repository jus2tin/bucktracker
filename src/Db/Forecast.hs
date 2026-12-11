{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Track F scenario repository: the baseline seed, scenario
-- create\/clone\/delete, event\/rule-override\/account-rate CRUD, and
-- the one read-snapshot 'loadForecastSnapshot' needs.
module Db.Forecast
  ( ensureBaselineScenario
  , insertScenario
  , cloneScenario
  , deleteScenario
  , toggleExcludeDiscretionary
  , insertForecastEvent
  , deleteForecastEvent
  , upsertAccountRate
  , deleteAccountRate
  , upsertRuleOverride
  , deleteRuleOverride
  , ForecastSnapshot (..)
  , loadForecastSnapshot
  , ScenarioFilter (..)
  , listForecastScenariosTx
  , CorruptForecastRow (..)
  , insertForecastScenarioRowWithId
  , insertForecastEventWithId
  , insertRuleOverrideRowWithId
  , insertAccountRateRowWithId
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (Day, UTCTime, getCurrentTime)
import Database.SQLite.Simple
  ( Connection
  , FromRow (..)
  , Only (Only)
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  , (:.) (..)
  )
import Db.Account (getAccount)
import Db.Assignment (listAllAssignmentsTx)
import Db.Budget (BudgetHistorySnapshot (..), loadBudgetHistorySnapshotTx)
import Db.Field ()
import Db.Handle (DbConn, unwrapDbConn)
import Db.Recurring (listRecurringRulesTx)
import Db.Sql (queryExists, requireActiveCategory)
import Db.Tx (ReadTx, WriteTx, readTxConn, withImmediateTransaction, withImmediateTransactionE, withReadTx, writeTxConn)
import Domain.Account (Account, isArchived)
import Domain.Budget (Assignment, MonthlyBudget)
import Domain.Category (Category, CategoryGroup)
import Domain.Error (DomainError (..))
import Domain.Percentage (BasisPoints, basisPointsValue, mkRawBasisPoints)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastCadence
  , ForecastEvent
  , ForecastEventDraft (..)
  , ForecastEventFields (..)
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , mkAccountGrowthRate
  , mkForecastEvent
  , unsafeReconstructForecastEvent
  )
import Domain.Recurring (RecurringRule)
import Domain.Settings (UserSettings)
import Domain.Transaction (Transaction)
import Domain.Types
  ( AccountId
  , CategoryId
  , Cents
  , ForecastEventId (ForecastEventId)
  , RecurringRuleId
  , ScenarioId (ScenarioId)
  , YearMonth
  , dayOfMonthToInt
  , mkDayOfMonth
  , mkPositiveCents
  , positiveCentsToCents
  )
import Domain.Validation (mkNonEmptyName, nonEmptyName, nonEmptyNameToText)

-- | Idempotent: the very first @\/forecast@ load on a fresh database
-- seeds exactly one @is_baseline = 1@ row named @"Baseline"@; every
-- later call just returns its existing id (Track F §4).
ensureBaselineScenario :: DbConn -> IO ScenarioId
ensureBaselineScenario dbConn = withImmediateTransaction conn $ do
  existing <- query_ conn "SELECT id FROM forecast_scenarios WHERE is_baseline = 1 LIMIT 1"
  case existing of
    (Only sid : _) -> pure sid
    [] -> do
      now <- getCurrentTime
      execute
        conn
        "INSERT INTO forecast_scenarios (name, is_baseline, exclude_discretionary, created_at) VALUES ('Baseline', 1, 0, ?)"
        (Only now)
      ScenarioId <$> lastInsertRowId conn
  where
    conn = unwrapDbConn dbConn

-- | A fresh, blank (no events\/overrides\/rates) scenario. Rejects a
-- blank\/control-char name, or one already in use (@forecast_scenarios.name@
-- is @UNIQUE@) — checked explicitly first so the failure comes back as
-- a catchable 'DuplicateScenarioName', not a raw SQLite constraint
-- exception.
insertScenario :: DbConn -> Text -> IO (Either DomainError ScenarioId)
insertScenario dbConn rawName = withImmediateTransactionE conn $ do
  validName <- either throwError pure (nonEmptyName "scenario" rawName)
  requireUniqueName conn validName
  liftIO $ do
    now <- getCurrentTime
    execute
      conn
      "INSERT INTO forecast_scenarios (name, is_baseline, exclude_discretionary, created_at) VALUES (?, 0, 0, ?)"
      (validName, now)
    ScenarioId <$> lastInsertRowId conn
  where
    conn = unwrapDbConn dbConn

requireUniqueName :: Connection -> Text -> ExceptT DomainError IO ()
requireUniqueName conn validName = do
  taken <- liftIO (queryExists conn "SELECT 1 FROM forecast_scenarios WHERE name = ?" (Only validName))
  when taken (throwError DuplicateScenarioName)

-- | Copies @srcId@'s events, rule overrides, and account growth rates
-- into a new, never-baseline scenario named @rawName@, all inside one
-- 'withImmediateTransactionE' (Track F §4) — either every table copies
-- or none does. 'Right Nothing' iff @srcId@ doesn't exist (mirrors
-- 'Db.Recurring.updateRecurringRule''s "no such id" convention, rather
-- than inventing a dedicated 'DomainError' for it).
cloneScenario :: DbConn -> ScenarioId -> Text -> IO (Either DomainError (Maybe ScenarioId))
cloneScenario dbConn srcId rawName = withImmediateTransactionE conn $ do
  validName <- either throwError pure (nonEmptyName "scenario" rawName)
  requireUniqueName conn validName
  srcRows <- liftIO (query conn "SELECT exclude_discretionary FROM forecast_scenarios WHERE id = ?" (Only srcId))
  case srcRows of
    [] -> pure Nothing
    (Only excl : _) -> liftIO $ do
      now <- getCurrentTime
      execute
        conn
        "INSERT INTO forecast_scenarios (name, is_baseline, exclude_discretionary, created_at) VALUES (?, 0, ?, ?)"
        (validName, excl :: Bool, now)
      newId <- ScenarioId <$> lastInsertRowId conn
      execute
        conn
        "INSERT INTO forecast_events \
          \(scenario_id, name, account_id, kind, category_id, counterpart_account_id, amount, cadence, start_date, end_date, expected_day) \
          \SELECT ?, name, account_id, kind, category_id, counterpart_account_id, amount, cadence, start_date, end_date, expected_day \
          \FROM forecast_events WHERE scenario_id = ?"
        (newId, srcId)
      execute
        conn
        "INSERT INTO forecast_rule_overrides (scenario_id, recurring_rule_id, is_paused, override_amount) \
          \SELECT ?, recurring_rule_id, is_paused, override_amount FROM forecast_rule_overrides WHERE scenario_id = ?"
        (newId, srcId)
      execute
        conn
        "INSERT INTO forecast_account_rates (scenario_id, account_id, annual_rate_bp) \
          \SELECT ?, account_id, annual_rate_bp FROM forecast_account_rates WHERE scenario_id = ?"
        (newId, srcId)
      pure (Just newId)
  where
    conn = unwrapDbConn dbConn

-- | Rejects deleting the baseline scenario (Track F §4) — every fresh
-- database always has exactly one, and @\/forecast@ always needs it to
-- resolve a missing\/invalid @?scenario=@ to something that renders. A
-- no-op on an unknown id, matching 'Db.Recurring.archiveRecurringRule''s
-- convention. @ON DELETE CASCADE@ on every child table takes the
-- scenario's events\/overrides\/rates with it.
deleteScenario :: DbConn -> ScenarioId -> IO (Either DomainError ())
deleteScenario dbConn sid = withImmediateTransactionE conn $ do
  rows <- liftIO (query conn "SELECT is_baseline FROM forecast_scenarios WHERE id = ?" (Only sid))
  case rows of
    [] -> pure ()
    (Only isBase : _)
      | isBase -> throwError CannotDeleteBaselineScenario
      | otherwise -> liftIO (execute conn "DELETE FROM forecast_scenarios WHERE id = ?" (Only sid))
  where
    conn = unwrapDbConn dbConn

-- | Flips a scenario's "exclude discretionary subscriptions" toggle —
-- a no-op on an unknown id.
toggleExcludeDiscretionary :: DbConn -> ScenarioId -> IO ()
toggleExcludeDiscretionary dbConn sid =
  execute (unwrapDbConn dbConn) "UPDATE forecast_scenarios SET exclude_discretionary = 1 - exclude_discretionary WHERE id = ?" (Only sid)

-- | Where a 'ForecastAction' maps to the stored @kind@\/@category_id@\/
-- @counterpart_account_id@ triple — the direct analogue of
-- 'Domain.Recurring.scheduleCadence'\/'scheduleAnchorMonth' for
-- 'Domain.Projection.ForecastAction', since the action itself (unlike
-- 'Domain.Projection.ForecastCadence') has no single-column text
-- representation of its own.
actionKind :: ForecastAction -> Text
actionKind PlannedInflow      = "inflow"
actionKind (PlannedExpense _) = "expense"
actionKind (PlannedTransfer _) = "transfer"

actionCategoryId :: ForecastAction -> Maybe CategoryId
actionCategoryId (PlannedExpense cid) = Just cid
actionCategoryId _ = Nothing

actionCounterpartId :: ForecastAction -> Maybe AccountId
actionCounterpartId (PlannedTransfer aid) = Just aid
actionCounterpartId _ = Nothing

-- | The inverse of 'actionKind'\/'actionCategoryId'\/'actionCounterpartId'
-- — 'Nothing' for any combination migration 0007's own @CHECK@
-- constraint already rules out (so only ever hit on a corrupt row).
assembleAction :: Text -> Maybe CategoryId -> Maybe AccountId -> Maybe ForecastAction
assembleAction "inflow" Nothing Nothing = Just PlannedInflow
assembleAction "expense" (Just cid) Nothing = Just (PlannedExpense cid)
assembleAction "transfer" Nothing (Just aid) = Just (PlannedTransfer aid)
assembleAction _ _ _ = Nothing

-- | Inserts @scenario@'s own @forecast_scenarios@ row with its own
-- already-known id and @asOf@ as its @created_at@ (AUDIT-40, no domain
-- type carries that column) — the scenario row only; its
-- events\/rule overrides\/account rates are each the caller's own
-- separate 'insertForecastEventWithId'\/'insertRuleOverrideRowWithId'\/
-- 'insertAccountRateRowWithId' call, mirroring 'ForecastScenario''s own
-- shape. Shared by 'Db.Archive.insertVerifiedLedger' (Track 8
-- @schema-squash-v1@).
insertForecastScenarioRowWithId :: WriteTx -> UTCTime -> ForecastScenario -> IO ()
insertForecastScenarioRowWithId tx asOf scenario =
  execute
    (writeTxConn tx)
    "INSERT INTO forecast_scenarios (id, name, is_baseline, exclude_discretionary, created_at, archived_at) \
      \VALUES (?, ?, ?, ?, ?, ?)"
    (scenario.id, scenario.name, scenario.isBaseline, scenario.excludeDiscretionary, asOf, scenario.archivedAt)

-- | Like 'insertForecastScenarioRowWithId', for one @forecast_events@
-- row (AUDIT-40).
insertForecastEventWithId :: WriteTx -> ForecastEvent -> IO ()
insertForecastEventWithId tx ev =
  execute
    (writeTxConn tx)
    "INSERT INTO forecast_events \
      \(id, scenario_id, name, account_id, kind, category_id, counterpart_account_id, amount, cadence, start_date, end_date, expected_day) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    ( (ev.id, ev.scenarioId, nonEmptyNameToText ev.name, ev.accountId, actionKind ev.action, actionCategoryId ev.action)
        :. (actionCounterpartId ev.action, positiveCentsToCents ev.amount, ev.cadence, ev.startDate, ev.endDate, dayOfMonthToInt ev.expectedDay)
    )

-- | Like 'insertForecastScenarioRowWithId', for one
-- @forecast_rule_overrides@ row (AUDIT-40) — a plain insert, unlike
-- 'upsertRuleOverride''s @ON CONFLICT@ upsert, since a freshly-emptied
-- restore target never already has one for this @(scenarioId, rid)@
-- pair.
insertRuleOverrideRowWithId :: WriteTx -> ScenarioId -> (RecurringRuleId, ForecastRuleOverride) -> IO ()
insertRuleOverrideRowWithId tx scenarioId (rid, ov) =
  execute
    (writeTxConn tx)
    "INSERT INTO forecast_rule_overrides (scenario_id, recurring_rule_id, is_paused, override_amount) VALUES (?, ?, ?, ?)"
    (scenarioId, rid, isPaused, overrideAmt)
  where
    (isPaused, overrideAmt) = case ov of
      PauseRule -> (True, Nothing :: Maybe Cents)
      OverrideAmount amt -> (False, Just (positiveCentsToCents amt))

-- | Like 'insertForecastScenarioRowWithId', for one
-- @forecast_account_rates@ row (AUDIT-40) — see
-- 'insertRuleOverrideRowWithId' for why this is a plain insert, not
-- 'upsertAccountRate''s upsert.
insertAccountRateRowWithId :: WriteTx -> ScenarioId -> (AccountId, BasisPoints) -> IO ()
insertAccountRateRowWithId tx scenarioId (aid, bp) =
  execute
    (writeTxConn tx)
    "INSERT INTO forecast_account_rates (scenario_id, account_id, annual_rate_bp) VALUES (?, ?, ?)"
    (scenarioId, aid, basisPointsValue bp)

-- | Validates @aid@ exists and isn't archived, inside the caller's own
-- open write transaction — shared by 'insertForecastEvent' for both the
-- event's own account and (for a 'PlannedTransfer') its counterpart.
requireActiveAccount :: DbConn -> AccountId -> ExceptT DomainError IO Account
requireActiveAccount dbConn aid = do
  macc <- liftIO (getAccount dbConn aid)
  case macc of
    Nothing -> throwError (UnknownAccountId aid)
    Just acc
      | isArchived acc -> throwError ArchivedAccount
      | otherwise -> pure acc

-- | Validates @sid@ exists and isn't archived, inside the caller's own
-- open write transaction (TF1-03) — shared by 'insertForecastEvent',
-- 'upsertAccountRate' and 'upsertRuleOverride', all of which write a
-- child row carrying @scenario_id@ as a foreign key. Without this, an
-- unknown\/stale @ScenarioId@ (e.g. a scenario deleted in another tab)
-- would otherwise surface as an uncaught SQLite @FOREIGN KEY constraint
-- failed@ exception — an unhandled @500@ in Step F-2 — instead of an
-- ordinary, catchable 'DomainError'.
requireActiveScenario :: Connection -> ScenarioId -> ExceptT DomainError IO ()
requireActiveScenario conn sid = do
  exists <- liftIO (queryExists conn "SELECT 1 FROM forecast_scenarios WHERE id = ? AND archived_at IS NULL" (Only sid))
  unless exists (throwError (UnknownScenarioId sid))

-- | Validates @rid@ exists at all, inside the caller's own open write
-- transaction (TF1-03) — shared by 'upsertRuleOverride'. Existence-only
-- (unlike 'requireActiveScenario'\/'requireActiveAccount'): overriding
-- an already-archived rule is harmless — 'Domain.Projection.scenarioActiveRules'
-- already excludes every archived rule regardless of any override —
-- and rejecting it outright would just make un-pausing a rule you
-- already archived needlessly awkward.
requireExistingRecurringRule :: Connection -> RecurringRuleId -> ExceptT DomainError IO ()
requireExistingRecurringRule conn rid = do
  exists <- liftIO (queryExists conn "SELECT 1 FROM recurring_rules WHERE id = ?" (Only rid))
  unless exists (throwError (UnknownRecurringRuleId rid))

-- | Validates @draft@ against the resolved account(s) via
-- 'Domain.Projection.mkForecastEvent' (which also validates
-- name\/amount\/date-range\/action structurally), then additionally
-- rejects a 'PlannedExpense' onto an archived category — the one check
-- 'mkForecastEvent' itself can't make, since it never touches storage.
-- The placeholder id 'mkForecastEvent' is called with here is replaced
-- by the real, now-known one once the row is actually inserted (mirrors
-- 'Db.Recurring.insertRecurringRule', which likewise never calls
-- 'Domain.Recurring.mkRecurringRule' pre-insert for the same reason).
insertForecastEvent :: DbConn -> ScenarioId -> AccountId -> ForecastEventDraft -> IO (Either DomainError ForecastEvent)
insertForecastEvent dbConn sid aid draft = withImmediateTransactionE conn $ do
  requireActiveScenario conn sid
  acc <- requireActiveAccount dbConn aid
  mCounterpart <- case draft.action of
    PlannedTransfer cpId -> Just <$> requireActiveAccount dbConn cpId
    _ -> pure Nothing
  case draft.action of
    PlannedExpense cid -> requireActiveCategory conn cid
    _ -> pure ()
  validated <- either throwError pure (mkForecastEvent (ForecastEventId 0) sid acc mCounterpart draft)
  liftIO $ do
    execute
      conn
      "INSERT INTO forecast_events \
        \(scenario_id, name, account_id, kind, category_id, counterpart_account_id, amount, cadence, start_date, end_date, expected_day) \
        \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
      ( (sid, nonEmptyNameToText validated.name, acc.id, actionKind validated.action, actionCategoryId validated.action, actionCounterpartId validated.action, positiveCentsToCents validated.amount)
          :. (validated.cadence, validated.startDate, validated.endDate, dayOfMonthToInt validated.expectedDay)
      )
    rowId <- lastInsertRowId conn
    pure $ unsafeReconstructForecastEvent ForecastEventFields
      { id = ForecastEventId rowId
      , scenarioId = sid
      , name = validated.name
      , accountId = acc.id
      , action = validated.action
      , amount = validated.amount
      , cadence = validated.cadence
      , startDate = validated.startDate
      , endDate = validated.endDate
      , expectedDay = validated.expectedDay
      }
  where
    conn = unwrapDbConn dbConn

-- | Scoped by @(scenario_id, id)@ (TF1-03), not just @id@ — otherwise a
-- @POST \/forecast\/scenarios\/:sid\/events\/:eventId\/delete@ route
-- could delete an event belonging to a *different* scenario (including
-- Baseline) just by guessing\/reusing an 'ForecastEventId' from another
-- scenario's own page. A no-op if @eid@ doesn't belong to @sid@.
deleteForecastEvent :: DbConn -> ScenarioId -> ForecastEventId -> IO ()
deleteForecastEvent dbConn sid eid =
  execute (unwrapDbConn dbConn) "DELETE FROM forecast_events WHERE id = ? AND scenario_id = ?" (eid, sid)

-- | Upserts @aid@'s growth\/interest rate for scenario @sid@, rejecting
-- a rate outside @[-5000, 5000]@ basis points via
-- 'Domain.Projection.mkAccountGrowthRate' before it ever reaches
-- storage (migration 0007's own @CHECK@ is the same bound, enforced a
-- second time at the schema level).
upsertAccountRate :: DbConn -> ScenarioId -> AccountId -> BasisPoints -> IO (Either DomainError ())
upsertAccountRate dbConn sid aid bp = withImmediateTransactionE conn $ do
  requireActiveScenario conn sid
  _ <- requireActiveAccount dbConn aid
  _ <- either throwError pure (mkAccountGrowthRate aid bp)
  liftIO $
    execute
      conn
      "INSERT INTO forecast_account_rates (scenario_id, account_id, annual_rate_bp) VALUES (?, ?, ?) \
        \ON CONFLICT (scenario_id, account_id) DO UPDATE SET annual_rate_bp = excluded.annual_rate_bp"
      (sid, aid, basisPointsValue bp)
  where
    conn = unwrapDbConn dbConn

deleteAccountRate :: DbConn -> ScenarioId -> AccountId -> IO ()
deleteAccountRate dbConn sid aid =
  execute (unwrapDbConn dbConn) "DELETE FROM forecast_account_rates WHERE scenario_id = ? AND account_id = ?" (sid, aid)

-- | Upserts a scenario-local tweak ('PauseRule' or an 'OverrideAmount')
-- for @rid@ inside scenario @sid@.
upsertRuleOverride :: DbConn -> ScenarioId -> RecurringRuleId -> ForecastRuleOverride -> IO (Either DomainError ())
upsertRuleOverride dbConn sid rid override = withImmediateTransactionE conn $ do
  requireActiveScenario conn sid
  requireExistingRecurringRule conn rid
  liftIO $
    execute
      conn
      "INSERT INTO forecast_rule_overrides (scenario_id, recurring_rule_id, is_paused, override_amount) VALUES (?, ?, ?, ?) \
        \ON CONFLICT (scenario_id, recurring_rule_id) DO UPDATE SET is_paused = excluded.is_paused, override_amount = excluded.override_amount"
      (sid, rid, isPaused, overrideAmt)
  where
    conn = unwrapDbConn dbConn
    (isPaused, overrideAmt) = case override of
      PauseRule -> (True, Nothing :: Maybe Cents)
      OverrideAmount amt -> (False, Just (positiveCentsToCents amt))

deleteRuleOverride :: DbConn -> ScenarioId -> RecurringRuleId -> IO ()
deleteRuleOverride dbConn sid rid =
  execute (unwrapDbConn dbConn) "DELETE FROM forecast_rule_overrides WHERE scenario_id = ? AND recurring_rule_id = ?" (sid, rid)

-- | Plain row shape of the @forecast_events@ table, before
-- 'assembleForecastEvent' seals @name@\/@amount@\/@expected_day@\/
-- @kind@+@category_id@+@counterpart_account_id@ into
-- 'Domain.Projection.ForecastEvent''s sealed fields — mirrors
-- 'Db.Recurring.RawRecurringRuleRow'.
data RawForecastEventRow = RawForecastEventRow
  { rawId :: ForecastEventId
  , rawScenarioId :: ScenarioId
  , rawName :: Text
  , rawAccountId :: AccountId
  , rawKind :: Text
  , rawCategoryId :: Maybe CategoryId
  , rawCounterpartAccountId :: Maybe AccountId
  , rawAmount :: Cents
  , rawCadence :: ForecastCadence
  , rawStartDate :: Day
  , rawEndDate :: Maybe Day
  , rawExpectedDay :: Int
  }

instance FromRow RawForecastEventRow where
  fromRow =
    RawForecastEventRow
      <$> field <*> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field <*> field
      <*> field <*> field

-- | Only ever thrown if a row has a shape that, given migration 0007's
-- own @CHECK@ constraints, should be impossible — see
-- 'Db.Recurring.CorruptRecurringRuleRow' for the same reasoning applied
-- there.
newtype CorruptForecastEventRow = CorruptForecastEventRow Text deriving stock (Show)
instance Exception CorruptForecastEventRow

assembleForecastEvent :: RawForecastEventRow -> IO ForecastEvent
assembleForecastEvent raw = do
  amt <- requireRight "amount" (mkPositiveCents raw.rawAmount)
  dom <- requireRight "expected_day" (mkDayOfMonth raw.rawExpectedDay)
  nm <- requireRight "name" (mkNonEmptyName "forecast event" raw.rawName)
  action <- requireJust "kind/category_id/counterpart_account_id" (assembleAction raw.rawKind raw.rawCategoryId raw.rawCounterpartAccountId)
  pure $ unsafeReconstructForecastEvent ForecastEventFields
    { id = raw.rawId
    , scenarioId = raw.rawScenarioId
    , name = nm
    , accountId = raw.rawAccountId
    , action = action
    , amount = amt
    , cadence = raw.rawCadence
    , startDate = raw.rawStartDate
    , endDate = raw.rawEndDate
    , expectedDay = dom
    }
  where
    requireRight label = either (\_ -> throwIO (CorruptForecastEventRow label)) pure
    requireJust label = maybe (throwIO (CorruptForecastEventRow label)) pure

-- | Only ever thrown if a 'forecast_rule_overrides'\/'forecast_account_rates'
-- row has a shape that should be unreachable through the real, already-
-- validated write paths ('upsertRuleOverride'\/'upsertAccountRate',
-- AUDIT-36) — e.g. a non-paused override with no (or a non-positive)
-- @override_amount@, or an @annual_rate_bp@ 'mkAccountGrowthRate' would
-- reject — rather than silently dropping the row or skipping the
-- bounds check entirely. See 'CorruptForecastEventRow' for the same
-- reasoning applied to @forecast_events@.
newtype CorruptForecastRow = CorruptForecastRow Text deriving stock (Show)
instance Exception CorruptForecastRow

-- | Which scenarios 'listForecastScenariosTx' returns: every
-- @\/forecast@ page only ever shows the unarchived ones, but a full
-- ledger export ("Db.Archive") must still round-trip an archived
-- scenario losslessly (T71-03).
data ScenarioFilter = ActiveScenariosOnly | AllScenarios deriving stock (Eq, Show)

-- | Replaces the old "list scenario rows, then re-query each one's
-- events\/overrides\/rates separately" @4N + 1@ loop (AUDIT-39) with
-- exactly 4 bulk @SELECT@s total — every scenario (with @archived_at@,
-- so an 'AllScenarios' caller gets it without a 5th re-query), every
-- event, every rule override and every account rate across *all*
-- scenarios at once — followed by a purely-in-Haskell grouping by
-- 'ScenarioId'. 'Db.Export.loadExportSnapshot' and
-- 'Db.Archive.exportLedgerArchive' both fold this in too (Track G Step
-- G-4), rather than each re-deriving their own scenario listing.
listForecastScenariosTx :: ScenarioFilter -> ReadTx -> IO [ForecastScenario]
listForecastScenariosTx filt tx = do
  scenarioRows <-
    query_ (readTxConn tx) (scenarioListQuery filt) ::
      IO [(ScenarioId, Text, Bool, Bool, Maybe UTCTime)]
  eventRows <-
    query_
      (readTxConn tx)
      "SELECT id, scenario_id, name, account_id, kind, category_id, counterpart_account_id, amount, cadence, start_date, end_date, expected_day \
        \FROM forecast_events ORDER BY id"
  events <- traverse assembleForecastEvent eventRows
  let eventsBySid = Map.fromListWith (flip (++)) [(e.scenarioId, [e]) | e <- events]
  overrideRows <-
    query_ (readTxConn tx) "SELECT scenario_id, recurring_rule_id, is_paused, override_amount FROM forecast_rule_overrides" ::
      IO [(ScenarioId, RecurringRuleId, Bool, Maybe Cents)]
  overridesBySid <- foldOverridesBySid overrideRows
  rateRows <-
    query_ (readTxConn tx) "SELECT scenario_id, account_id, annual_rate_bp FROM forecast_account_rates" ::
      IO [(ScenarioId, AccountId, Int64)]
  ratesBySid <- foldRatesBySid rateRows
  pure
    [ ForecastScenario
        { id = sid
        , name = nm
        , isBaseline = isBase
        , excludeDiscretionary = excl
        , events = Map.findWithDefault [] sid eventsBySid
        , ruleOverrides = Map.findWithDefault Map.empty sid overridesBySid
        , accountRates = Map.findWithDefault Map.empty sid ratesBySid
        , archivedAt = archivedAt'
        }
    | (sid, nm, isBase, excl, archivedAt') <- scenarioRows
    ]
  where
    scenarioListQuery ActiveScenariosOnly =
      "SELECT id, name, is_baseline, exclude_discretionary, archived_at \
        \FROM forecast_scenarios WHERE archived_at IS NULL ORDER BY is_baseline DESC, id"
    scenarioListQuery AllScenarios =
      "SELECT id, name, is_baseline, exclude_discretionary, archived_at \
        \FROM forecast_scenarios ORDER BY is_baseline DESC, id"

foldOverridesBySid :: [(ScenarioId, RecurringRuleId, Bool, Maybe Cents)] -> IO (Map.Map ScenarioId (Map.Map RecurringRuleId ForecastRuleOverride))
foldOverridesBySid rows = Map.fromListWith Map.union <$> traverse toEntry rows
  where
    toEntry (sid, rid, isPaused, mAmt)
      | isPaused = pure (sid, Map.singleton rid PauseRule)
      | otherwise = case mAmt >>= (either (const Nothing) Just . mkPositiveCents) of
          Just amt -> pure (sid, Map.singleton rid (OverrideAmount amt))
          Nothing -> throwIO (CorruptForecastRow "forecast_rule_overrides.override_amount")

foldRatesBySid :: [(ScenarioId, AccountId, Int64)] -> IO (Map.Map ScenarioId (Map.Map AccountId BasisPoints))
foldRatesBySid rows = Map.fromListWith Map.union <$> traverse toEntry rows
  where
    toEntry (sid, aid, bp) = case mkAccountGrowthRate aid (mkRawBasisPoints bp) of
      Right _  -> pure (sid, Map.singleton aid (mkRawBasisPoints bp))
      Left _   -> throwIO (CorruptForecastRow "forecast_account_rates.annual_rate_bp")

-- | 'Api.Forecast''s one read-snapshot (TF1-02): a plain view record
-- (no cross-field invariant of its own — each piece inside it is
-- already individually sealed), so its fields are plain and
-- unprefixed under 'DuplicateRecordFields'\/'NoFieldSelectors', the
-- same convention as 'Domain.Projection.ForecastScenario'.
-- 'Domain.Projection.projectScenario' needs every field here —
-- including @assignments@, previously missing (TF1-02): without it, a
-- Step F-2 handler would need a *second*, unsnapshotted DB checkout
-- just to fetch assignments, breaking the single-snapshot-per-request
-- invariant (Track B §1.4). @settings@ (AUDIT-39) was previously
-- fetched by 'Api.Forecast' via its own separate, unlocked
-- 'Db.Settings.getUserSettings' call.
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
  } deriving stock (Eq, Show)

-- | 'Db.Budget.loadBudgetHistorySnapshotTx''s usual rollover fold plus
-- settings, Track E's rules, every assignment ever made, and every
-- (unarchived) 'Domain.Projection.ForecastScenario' — each fully
-- assembled via 'listForecastScenariosTx' (AUDIT-39, no more per-
-- scenario N+1) — all on the very same 'Db.Tx.withReadTx' snapshot.
loadForecastSnapshot :: DbConn -> YearMonth -> IO ForecastSnapshot
loadForecastSnapshot dbConn ym = withReadTx (unwrapDbConn dbConn) $ \tx -> do
  history <- loadBudgetHistorySnapshotTx tx ym
  rules <- listRecurringRulesTx tx
  assigns <- listAllAssignmentsTx tx
  scenarios <- listForecastScenariosTx ActiveScenariosOnly tx
  pure
    ForecastSnapshot
      { settings = history.settings
      , accounts = history.accounts
      , categoryGroups = history.groups
      , categories = history.categories
      , budgets = history.budgets
      , transactions = history.transactions
      , rules = rules
      , assignments = assigns
      , scenarios = scenarios
      }

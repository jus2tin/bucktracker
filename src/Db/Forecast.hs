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
  , loadForecastSnapshot
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (when)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (Day, getCurrentTime)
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
import Db.Budget (loadBudgetHistoryTx)
import Db.Field ()
import Db.Handle (DbConn, unwrapDbConn)
import Db.Recurring (listRecurringRulesTx)
import Db.Sql (queryExists, requireActiveCategory)
import Db.Tx (ReadTx, readTxConn, withImmediateTransaction, withImmediateTransactionE, withReadTx)
import Domain.Account (Account, isArchived)
import Domain.Budget (MonthlyBudget)
import Domain.Category (Category, CategoryGroup)
import Domain.Error (DomainError (..))
import Domain.Percentage (BasisPoints, basisPointsValue, mkRawBasisPoints)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastCadence
  , ForecastEvent
  , ForecastEventDraft (..)
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , mkAccountGrowthRate
  , mkForecastEvent
  , unsafeReconstructForecastEvent
  )
import Domain.Recurring (RecurringRule)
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
    pure
      ( unsafeReconstructForecastEvent
          (ForecastEventId rowId) sid validated.name acc.id validated.action validated.amount
          validated.cadence validated.startDate validated.endDate validated.expectedDay
      )
  where
    conn = unwrapDbConn dbConn

deleteForecastEvent :: DbConn -> ForecastEventId -> IO ()
deleteForecastEvent dbConn eid = execute (unwrapDbConn dbConn) "DELETE FROM forecast_events WHERE id = ?" (Only eid)

-- | Upserts @aid@'s growth\/interest rate for scenario @sid@, rejecting
-- a rate outside @[-5000, 5000]@ basis points via
-- 'Domain.Projection.mkAccountGrowthRate' before it ever reaches
-- storage (migration 0007's own @CHECK@ is the same bound, enforced a
-- second time at the schema level).
upsertAccountRate :: DbConn -> ScenarioId -> AccountId -> BasisPoints -> IO (Either DomainError ())
upsertAccountRate dbConn sid aid bp = case mkAccountGrowthRate aid bp of
  Left err -> pure (Left err)
  Right _ -> do
    execute
      (unwrapDbConn dbConn)
      "INSERT INTO forecast_account_rates (scenario_id, account_id, annual_rate_bp) VALUES (?, ?, ?) \
        \ON CONFLICT (scenario_id, account_id) DO UPDATE SET annual_rate_bp = excluded.annual_rate_bp"
      (sid, aid, basisPointsValue bp)
    pure (Right ())

deleteAccountRate :: DbConn -> ScenarioId -> AccountId -> IO ()
deleteAccountRate dbConn sid aid =
  execute (unwrapDbConn dbConn) "DELETE FROM forecast_account_rates WHERE scenario_id = ? AND account_id = ?" (sid, aid)

-- | Upserts a scenario-local tweak ('PauseRule' or an 'OverrideAmount')
-- for @rid@ inside scenario @sid@.
upsertRuleOverride :: DbConn -> ScenarioId -> RecurringRuleId -> ForecastRuleOverride -> IO ()
upsertRuleOverride dbConn sid rid override =
  execute
    (unwrapDbConn dbConn)
    "INSERT INTO forecast_rule_overrides (scenario_id, recurring_rule_id, is_paused, override_amount) VALUES (?, ?, ?, ?) \
      \ON CONFLICT (scenario_id, recurring_rule_id) DO UPDATE SET is_paused = excluded.is_paused, override_amount = excluded.override_amount"
    (sid, rid, isPaused, overrideAmt)
  where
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
  pure
    ( unsafeReconstructForecastEvent
        raw.rawId raw.rawScenarioId nm raw.rawAccountId action amt raw.rawCadence raw.rawStartDate raw.rawEndDate dom
    )
  where
    requireRight label = either (\_ -> throwIO (CorruptForecastEventRow label)) pure
    requireJust label = maybe (throwIO (CorruptForecastEventRow label)) pure

listScenarioRowsTx :: ReadTx -> IO [(ScenarioId, Text, Bool, Bool)]
listScenarioRowsTx tx =
  query_ (readTxConn tx) "SELECT id, name, is_baseline, exclude_discretionary FROM forecast_scenarios WHERE archived_at IS NULL ORDER BY is_baseline DESC, id"

listForecastEventsForScenarioTx :: ReadTx -> ScenarioId -> IO [ForecastEvent]
listForecastEventsForScenarioTx tx sid = do
  rows <-
    query
      (readTxConn tx)
      "SELECT id, scenario_id, name, account_id, kind, category_id, counterpart_account_id, amount, cadence, start_date, end_date, expected_day \
        \FROM forecast_events WHERE scenario_id = ? ORDER BY id"
      (Only sid)
  traverse assembleForecastEvent rows

listRuleOverridesForScenarioTx :: ReadTx -> ScenarioId -> IO (Map.Map RecurringRuleId ForecastRuleOverride)
listRuleOverridesForScenarioTx tx sid = do
  rows <-
    query
      (readTxConn tx)
      "SELECT recurring_rule_id, is_paused, override_amount FROM forecast_rule_overrides WHERE scenario_id = ?"
      (Only sid)
  pure (Map.fromList (concatMap toOverride rows))
  where
    toOverride (rid, isPaused, mAmt)
      | isPaused = [(rid, PauseRule)]
      | otherwise = case mAmt >>= (either (const Nothing) Just . mkPositiveCents) of
          Just amt -> [(rid, OverrideAmount amt)]
          Nothing -> []

listAccountRatesForScenarioTx :: ReadTx -> ScenarioId -> IO (Map.Map AccountId BasisPoints)
listAccountRatesForScenarioTx tx sid = do
  rows <-
    query (readTxConn tx) "SELECT account_id, annual_rate_bp FROM forecast_account_rates WHERE scenario_id = ?" (Only sid)
  pure (Map.fromList [(aid, mkRawBasisPoints bp) | (aid, bp) <- rows])

assembleScenario :: ReadTx -> (ScenarioId, Text, Bool, Bool) -> IO ForecastScenario
assembleScenario tx (sid, nm, isBase, excl) = do
  events <- listForecastEventsForScenarioTx tx sid
  overrides <- listRuleOverridesForScenarioTx tx sid
  rates <- listAccountRatesForScenarioTx tx sid
  pure
    ForecastScenario
      { id = sid
      , name = nm
      , isBaseline = isBase
      , excludeDiscretionary = excl
      , events = events
      , ruleOverrides = overrides
      , accountRates = rates
      }

-- | 'Api.Forecast''s one read-snapshot: 'Db.Budget.loadBudgetHistoryTx''s
-- usual five-table rollover fold, Track E's rules, and every (unarchived)
-- 'Domain.Projection.ForecastScenario' — each fully assembled with its
-- own events\/overrides\/rates — all on the very same 'Db.Tx.withReadTx'
-- snapshot (mirrors 'Db.Recurring.loadRecurringSnapshot').
loadForecastSnapshot
  :: DbConn
  -> YearMonth
  -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction], [RecurringRule], [ForecastScenario])
loadForecastSnapshot dbConn ym = withReadTx (unwrapDbConn dbConn) $ \tx -> do
  (accounts, groups, categories, budgets, txs) <- loadBudgetHistoryTx tx ym
  rules <- listRecurringRulesTx tx
  scenarioRows <- listScenarioRowsTx tx
  scenarios <- traverse (assembleScenario tx) scenarioRows
  pure (accounts, groups, categories, budgets, txs, rules, scenarios)

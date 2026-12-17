module Db.ForecastSpec (spec) where

import Control.Exception (try)
import Data.Either (fromRight)
import Data.Maybe (fromMaybe)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Database.SQLite.Simple (Connection, Only (Only), execute, execute_, query, query_)
import Db.Account (insertAccount)
import Db.Account.Internal (archiveAccount)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Category.Internal (archiveCategory)
import Db.Error (CorruptDatabaseRow (..))
import Db.Forecast
import Db.Handle (wrapDbConn)
import Db.Recurring (insertRecurringRule)
import Db.Setup (expectRight, withTestDb)
import Domain.Error (DomainError (..))
import Domain.Percentage (mkRawBasisPoints)
import Domain.Projection (ForecastAction (..), ForecastCadence (..), ForecastEventDraft (..), ForecastRuleOverride (PauseRule), ForecastScenario (..))
import Domain.Recurring (RecurringRuleDraft (..), mkRecurringSchedule)
import Domain.Types
import Test.Hspec

decemberYm :: YearMonth
decemberYm = case mkYearMonth 2026 12 of
  Right ym -> ym
  Left _   -> decemberYm -- unreachable: 2026/12 is always a valid YearMonth

someDay :: Day
someDay = fromGregorian 2026 1 1

someDom :: DayOfMonth
someDom = case mkDayOfMonth 15 of
  Right d -> d
  Left _  -> someDom -- unreachable: 15 is always a valid DayOfMonth

-- | A minimal, already-valid 'RecurringRuleDraft' targeting @cid@ —
-- same "recurse on the unreachable Left" fallback convention as
-- 'someDom', just for the one shape 'corruptForecastRowSpec' needs.
simpleRuleDraft :: CategoryId -> RecurringRuleDraft
simpleRuleDraft cid =
  RecurringRuleDraft "Netflix" "Netflix" cid (toPositiveCents (cents 1500)) toSchedule someDom False
  where
    toPositiveCents c = fromMaybe (toPositiveCents (cents 1)) (mkPositiveCents c)
    toSchedule = fromRight toSchedule (mkRecurringSchedule CadenceMonthly Nothing)

spec :: Spec
spec = around withTestDb $ do
  ensureBaselineSpec
  cloneScenarioSpec
  deleteScenarioSpec
  duplicateNameSpec
  forecastEventGuardSpec
  scenarioGuardSpec
  corruptForecastRowSpec

corruptForecastRowSpec :: SpecWith Connection
corruptForecastRowSpec =
  describe "AUDIT-36: loud corrupt-row detection (Db.Forecast)" $
    it "throws CorruptDatabaseRow { table = \"forecast_rule_overrides\" } on a non-paused row with a NULL override_amount, instead of silently dropping it (AUDIT-45-F3)" $ \conn -> do
      let dbConn = wrapDbConn conn
      baseId <- ensureBaselineScenario dbConn
      group <- insertCategoryGroup dbConn "Bills" >>= expectRight
      cat <- insertCategory dbConn group.id "Rent" >>= expectRight
      rule <- insertRecurringRule dbConn (simpleRuleDraft cat.id) >>= expectRight
      -- Track 8: the squashed schema's own CHECK on
      -- forecast_rule_overrides now rejects this exact combination
      -- natively (is_paused = 0 requires a non-null override_amount),
      -- so reaching Db.Forecast's own defensive 'CorruptForecastRow'
      -- guard needs an ad-hoc throwaway replacement table with the same
      -- name but no CHECK -- the same "corrupt it at a layer below the
      -- schema" trick 'Db.TransactionSpec.corruptRowSpec' already uses.
      execute_ conn "DROP TABLE forecast_rule_overrides"
      execute_
        conn
        "CREATE TABLE forecast_rule_overrides \
        \(scenario_id INTEGER NOT NULL, recurring_rule_id INTEGER NOT NULL, \
        \is_paused INTEGER NOT NULL, override_amount INTEGER, PRIMARY KEY (scenario_id, recurring_rule_id))"
      execute
        conn
        "INSERT INTO forecast_rule_overrides (scenario_id, recurring_rule_id, is_paused, override_amount) VALUES (?, ?, 0, NULL)"
        (baseId, rule.id)
      result <- try (loadForecastSnapshot dbConn decemberYm) :: IO (Either CorruptDatabaseRow ForecastSnapshot)
      result `shouldSatisfy` isLeftCorruptOn "forecast_rule_overrides"
  where
    isLeftCorruptOn expectedTable (Left err) = err.table == expectedTable
    isLeftCorruptOn _ (Right _)              = False

ensureBaselineSpec :: SpecWith Connection
ensureBaselineSpec =
  describe "ensureBaselineScenario" $
    it "is idempotent: calling twice leaves exactly one is_baseline=1 Baseline row" $ \conn -> do
      let dbConn = wrapDbConn conn
      _ <- ensureBaselineScenario dbConn
      _ <- ensureBaselineScenario dbConn
      rows <- query_ conn "SELECT name FROM forecast_scenarios WHERE is_baseline = 1" :: IO [Only Text]
      rows `shouldBe` [Only "Baseline"]

cloneScenarioSpec :: SpecWith Connection
cloneScenarioSpec =
  describe "cloneScenario" $
    it "copies events and account growth rates inside one transaction, and preserves independent edits afterward" $ \conn -> do
      let dbConn = wrapDbConn conn
      baseId <- ensureBaselineScenario dbConn
      acc1 <- insertAccount dbConn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount dbConn "Savings" Savings "" >>= expectRight
      group <- insertCategoryGroup dbConn "Bills" >>= expectRight
      cat <- insertCategory dbConn group.id "Rent" >>= expectRight
      _ <-
        insertForecastEvent
          dbConn baseId acc1.id
          (ForecastEventDraft "Rent" (PlannedExpense cat.id) (cents 100000) ForecastMonthly someDay Nothing someDom)
          >>= expectRight
      _ <- upsertAccountRate dbConn baseId acc2.id (mkRawBasisPoints 300) >>= expectRight

      mNewId <- cloneScenario dbConn baseId "Clone" >>= expectRight
      newId <- maybe (expectationFailure "expected a cloned scenario id" >> error "unreachable") pure mNewId

      snapshot1 <- loadForecastSnapshot dbConn decemberYm
      clonedScenario1 <- findScenario newId snapshot1.scenarios
      length clonedScenario1.events `shouldBe` 1
      Map.toList clonedScenario1.accountRates `shouldBe` [(acc2.id, mkRawBasisPoints 300)]

      -- Independent edit: deleting the clone's own event must not affect the original.
      case clonedScenario1.events of
        [ev] -> deleteForecastEvent dbConn newId ev.id
        _    -> expectationFailure "expected exactly one cloned event"

      snapshot2 <- loadForecastSnapshot dbConn decemberYm
      origScenario2 <- findScenario baseId snapshot2.scenarios
      clonedScenario2 <- findScenario newId snapshot2.scenarios
      length origScenario2.events `shouldBe` 1
      length clonedScenario2.events `shouldBe` 0
  where
    findScenario sid scenarios =
      maybe (expectationFailure "expected to find the scenario" >> error "unreachable") pure
        (find (\s -> s.id == sid) scenarios)

deleteScenarioSpec :: SpecWith Connection
deleteScenarioSpec =
  describe "deleteScenario" $
    it "rejects deleting the baseline scenario" $ \conn -> do
      let dbConn = wrapDbConn conn
      baseId <- ensureBaselineScenario dbConn
      result <- deleteScenario dbConn baseId
      result `shouldBe` Left CannotDeleteBaselineScenario

duplicateNameSpec :: SpecWith Connection
duplicateNameSpec =
  describe "insertScenario" $
    it "rejects a duplicate scenario name" $ \conn -> do
      let dbConn = wrapDbConn conn
      _ <- insertScenario dbConn "Buy a Car" >>= expectRight
      result <- insertScenario dbConn "Buy a Car"
      result `shouldBe` Left DuplicateScenarioName

forecastEventGuardSpec :: SpecWith Connection
forecastEventGuardSpec =
  describe "insertForecastEvent" $ do
    it "rejects a PlannedExpense onto an archived category, and rolls back cleanly" $ \conn -> do
      let dbConn = wrapDbConn conn
      baseId <- ensureBaselineScenario dbConn
      acc <- insertAccount dbConn "Checking" Checking "" >>= expectRight
      group <- insertCategoryGroup dbConn "Bills" >>= expectRight
      cat <- insertCategory dbConn group.id "Rent" >>= expectRight
      archiveCategory dbConn cat.id
      result <-
        insertForecastEvent
          dbConn baseId acc.id
          (ForecastEventDraft "Rent" (PlannedExpense cat.id) (cents 100000) ForecastMonthly someDay Nothing someDom)
      result `shouldBe` Left ArchivedCategory
      rows <- query_ conn "SELECT COUNT(*) FROM forecast_events" :: IO [Only Int]
      rows `shouldBe` [Only 0]

    it "rejects a PlannedExpense whose own account is archived, and rolls back cleanly" $ \conn -> do
      let dbConn = wrapDbConn conn
      baseId <- ensureBaselineScenario dbConn
      acc <- insertAccount dbConn "Checking" Checking "" >>= expectRight
      archiveAccount dbConn acc.id
      group <- insertCategoryGroup dbConn "Bills" >>= expectRight
      cat <- insertCategory dbConn group.id "Rent" >>= expectRight
      result <-
        insertForecastEvent
          dbConn baseId acc.id
          (ForecastEventDraft "Rent" (PlannedExpense cat.id) (cents 100000) ForecastMonthly someDay Nothing someDom)
      result `shouldBe` Left ArchivedAccount
      rows <- query_ conn "SELECT COUNT(*) FROM forecast_events" :: IO [Only Int]
      rows `shouldBe` [Only 0]

scenarioGuardSpec :: SpecWith Connection
scenarioGuardSpec =
  describe "scenario/account/rule-id guards (TF1-03)" $ do
    it "insertForecastEvent rejects an unknown ScenarioId, as a DomainError rather than an uncaught SQLError" $ \conn -> do
      let dbConn = wrapDbConn conn
      acc <- insertAccount dbConn "Checking" Checking "" >>= expectRight
      group <- insertCategoryGroup dbConn "Bills" >>= expectRight
      cat <- insertCategory dbConn group.id "Rent" >>= expectRight
      result <-
        insertForecastEvent
          dbConn (ScenarioId 999) acc.id
          (ForecastEventDraft "Rent" (PlannedExpense cat.id) (cents 100000) ForecastMonthly someDay Nothing someDom)
      result `shouldBe` Left (UnknownScenarioId (ScenarioId 999))
      rows <- query_ conn "SELECT COUNT(*) FROM forecast_events" :: IO [Only Int]
      rows `shouldBe` [Only 0]

    it "upsertAccountRate rejects an unknown ScenarioId, as a DomainError rather than an uncaught SQLError" $ \conn -> do
      let dbConn = wrapDbConn conn
      acc <- insertAccount dbConn "Checking" Checking "" >>= expectRight
      result <- upsertAccountRate dbConn (ScenarioId 999) acc.id (mkRawBasisPoints 300)
      result `shouldBe` Left (UnknownScenarioId (ScenarioId 999))
      rows <- query_ conn "SELECT COUNT(*) FROM forecast_account_rates" :: IO [Only Int]
      rows `shouldBe` [Only 0]

    it "upsertAccountRate rejects an unknown AccountId, as a DomainError rather than an uncaught SQLError" $ \conn -> do
      let dbConn = wrapDbConn conn
      baseId <- ensureBaselineScenario dbConn
      result <- upsertAccountRate dbConn baseId (AccountId 999) (mkRawBasisPoints 300)
      result `shouldBe` Left (UnknownAccountId (AccountId 999))
      rows <- query_ conn "SELECT COUNT(*) FROM forecast_account_rates" :: IO [Only Int]
      rows `shouldBe` [Only 0]

    it "upsertRuleOverride rejects an unknown ScenarioId, as a DomainError rather than an uncaught SQLError" $ \conn -> do
      let dbConn = wrapDbConn conn
      result <- upsertRuleOverride dbConn (ScenarioId 999) (RecurringRuleId 1) PauseRule
      result `shouldBe` Left (UnknownScenarioId (ScenarioId 999))
      rows <- query_ conn "SELECT COUNT(*) FROM forecast_rule_overrides" :: IO [Only Int]
      rows `shouldBe` [Only 0]

    it "upsertRuleOverride rejects an unknown RecurringRuleId, as a DomainError rather than an uncaught SQLError" $ \conn -> do
      let dbConn = wrapDbConn conn
      baseId <- ensureBaselineScenario dbConn
      result <- upsertRuleOverride dbConn baseId (RecurringRuleId 999) PauseRule
      result `shouldBe` Left (UnknownRecurringRuleId (RecurringRuleId 999))
      rows <- query_ conn "SELECT COUNT(*) FROM forecast_rule_overrides" :: IO [Only Int]
      rows `shouldBe` [Only 0]

    it "deleteForecastEvent is scoped to its own scenario: a mismatched ScenarioId leaves the event intact" $ \conn -> do
      let dbConn = wrapDbConn conn
      baseId <- ensureBaselineScenario dbConn
      otherId <- insertScenario dbConn "Other" >>= expectRight
      acc <- insertAccount dbConn "Checking" Checking "" >>= expectRight
      group <- insertCategoryGroup dbConn "Bills" >>= expectRight
      cat <- insertCategory dbConn group.id "Rent" >>= expectRight
      ev <-
        insertForecastEvent
          dbConn baseId acc.id
          (ForecastEventDraft "Rent" (PlannedExpense cat.id) (cents 100000) ForecastMonthly someDay Nothing someDom)
          >>= expectRight
      deleteForecastEvent dbConn otherId ev.id
      rowsAfterWrongScenario <- query conn "SELECT COUNT(*) FROM forecast_events WHERE id = ?" (Only ev.id) :: IO [Only Int]
      rowsAfterWrongScenario `shouldBe` [Only 1]
      deleteForecastEvent dbConn baseId ev.id
      rowsAfterOwnScenario <- query conn "SELECT COUNT(*) FROM forecast_events WHERE id = ?" (Only ev.id) :: IO [Only Int]
      rowsAfterOwnScenario `shouldBe` [Only 0]

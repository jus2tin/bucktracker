module Db.ForecastSpec (spec) where

import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Database.SQLite.Simple (Connection, Only (Only), query_)
import Db.Account (archiveAccount, insertAccount)
import Db.Category (archiveCategory, insertCategory, insertCategoryGroup)
import Db.Forecast
import Db.Handle (wrapDbConn)
import Db.Setup (expectRight, withTestDb)
import Domain.Error (DomainError (..))
import Domain.Percentage (mkRawBasisPoints)
import Domain.Projection (ForecastAction (..), ForecastCadence (..), ForecastEventDraft (..), ForecastScenario (..))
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

spec :: Spec
spec = around withTestDb $ do
  ensureBaselineSpec
  cloneScenarioSpec
  deleteScenarioSpec
  duplicateNameSpec
  forecastEventGuardSpec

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

      (_, _, _, _, _, _, scenarios1) <- loadForecastSnapshot dbConn decemberYm
      clonedScenario1 <- findScenario newId scenarios1
      length clonedScenario1.events `shouldBe` 1
      Map.toList clonedScenario1.accountRates `shouldBe` [(acc2.id, mkRawBasisPoints 300)]

      -- Independent edit: deleting the clone's own event must not affect the original.
      case clonedScenario1.events of
        [ev] -> deleteForecastEvent dbConn ev.id
        _    -> expectationFailure "expected exactly one cloned event"

      (_, _, _, _, _, _, scenarios2) <- loadForecastSnapshot dbConn decemberYm
      origScenario2 <- findScenario baseId scenarios2
      clonedScenario2 <- findScenario newId scenarios2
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

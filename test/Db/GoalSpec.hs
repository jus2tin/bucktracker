module Db.GoalSpec (spec) where

import Control.Exception (SomeException, try)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Database.SQLite.Simple (Only (Only), execute, execute_, open)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Category.Internal (archiveCategory)
import Db.Error (CorruptDatabaseRow (..))
import Db.Goal
import Db.Handle (DbConn, wrapDbConn)
import Db.Setup (expectRight, withTestDb, withTestDbConn)
import Domain.Error (DomainError (ArchivedCategory, UnknownCategoryId))
import Domain.Gen (testId)
import Domain.Goal (CategoryGoal (..))
import Domain.Types
import Test.Hspec

-- | Any SQLite exception (a CHECK constraint violation) — same
-- deliberately-broad shape as 'Db.RecurringSpec.expectSqlRejection'.
expectSqlRejection :: IO () -> IO ()
expectSqlRejection action = do
  result <- try action :: IO (Either SomeException ())
  case result of
    Left _  -> pure ()
    Right _ -> expectationFailure "expected migration 0011's CHECK constraint to reject this row, but the insert succeeded"

-- | A valid category to hang raw CHECK-constraint rows (and real
-- 'Db.Goal' calls) off of.
withCategory :: DbConn -> IO CategoryId
withCategory conn = do
  group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
  cat <- insertCategory conn group.id "Rent" >>= expectRight
  pure cat.id

five :: PositiveCents
five = fromMaybe five (mkPositiveCents (cents 500))

spec :: Spec
spec = do
  checkConstraintSpec
  corruptCategoryGoalSpec
  categoryGoalSpec

-- | AUDIT-46 item 4 (AUDIT-45-F3's own leftover, tightened from a
-- blanket 'SomeException'): the real @category_goals@ table's own
-- coupling @CHECK@ (@target_year@\/@target_month@ set iff
-- @goal_kind = 'target_by_month'@) makes this pairing unreachable
-- through the real schema, same reasoning as "Db.CategorySpec"'s own
-- @corruptCategorySurplusSpec@ — so this builds its own ad-hoc,
-- @CHECK@-free table to simulate a future migration relaxing it, or a
-- maintenance script writing a bad row directly, same trick
-- "Db.TransactionSpec"'s own @corruptRowSpec@ uses, and asserts the
-- exact 'CorruptDatabaseRow' 'Db.Goal.assembleCategoryGoal' throws
-- rather than any 'SomeException'.
corruptCategoryGoalSpec :: Spec
corruptCategoryGoalSpec =
  describe "assembleCategoryGoal (unreachable-through-the-real-schema kind/target_year/target_month pairing)" $
    it "throws CorruptDatabaseRow { table = \"category_goals\" } on (goal_kind = 'monthly_funding', target_year = 2026, target_month = 6)" $ do
      conn <- open ":memory:"
      execute_
        conn
        "CREATE TABLE category_goals \
        \(category_id INTEGER PRIMARY KEY, goal_kind TEXT NOT NULL, target_cents INTEGER NOT NULL, \
        \target_year INTEGER, target_month INTEGER)"
      execute_
        conn
        "INSERT INTO category_goals (category_id, goal_kind, target_cents, target_year, target_month) \
        \VALUES (1, 'monthly_funding', 500, 2026, 6)"
      result <- try (loadCategoryGoals (wrapDbConn conn)) :: IO (Either CorruptDatabaseRow (Map.Map CategoryId CategoryGoal))
      result `shouldSatisfy` isLeftCorruptOn "category_goals"
  where
    isLeftCorruptOn expectedTable (Left err) = err.table == expectedTable
    isLeftCorruptOn _ (Right _)              = False

-- | A raw, 'Connection'-level @conn@ (unlike 'categoryGoalSpec' below):
-- these rows are crafted to violate migration 0011's own @CHECK@
-- constraints, which 'Db.Goal.setCategoryGoal' (via
-- 'Domain.Goal.mkCategoryGoal') would simply refuse to let through —
-- 'execute' bypasses that layer entirely to prove the constraint
-- itself still rejects them at the schema level.
checkConstraintSpec :: Spec
checkConstraintSpec = around withTestDb $
  describe "Db.Goal" $
    describe "migration 0011 CHECK constraints" $ do
      it "rejects target_cents <= 0" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO category_goals (category_id, goal_kind, target_cents, target_year, target_month) \
            \VALUES (?, 'monthly_funding', 0, NULL, NULL)"
            (Only cid)

      it "rejects an unknown goal_kind" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO category_goals (category_id, goal_kind, target_cents, target_year, target_month) \
            \VALUES (?, 'weekly_funding', 1000, NULL, NULL)"
            (Only cid)

      it "rejects target_by_month with a missing target_year/target_month" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO category_goals (category_id, goal_kind, target_cents, target_year, target_month) \
            \VALUES (?, 'target_by_month', 1000, NULL, NULL)"
            (Only cid)

      it "rejects a non-target_by_month kind that still carries a target_year/target_month" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO category_goals (category_id, goal_kind, target_cents, target_year, target_month) \
            \VALUES (?, 'monthly_funding', 1000, 2026, 6)"
            (Only cid)

      it "rejects a target_month outside [1,12]" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO category_goals (category_id, goal_kind, target_cents, target_year, target_month) \
            \VALUES (?, 'target_by_month', 1000, 2026, 13)"
            (Only cid)

categoryGoalSpec :: Spec
categoryGoalSpec = around withTestDbConn $
  describe "Db.Goal" $ do
    describe "setCategoryGoal / getCategoryGoal / loadCategoryGoals" $ do
      it "round-trips a fresh goal" $ \conn -> do
        cid <- withCategory conn
        _ <- setCategoryGoal conn cid (MonthlyFundingGoal five) >>= expectRight
        fetched <- getCategoryGoal conn cid
        fetched `shouldBe` Just (MonthlyFundingGoal five)

      it "getCategoryGoal returns Nothing for a category with no goal" $ \conn -> do
        cid <- withCategory conn
        fetched <- getCategoryGoal conn cid
        fetched `shouldBe` Nothing

      it "is an upsert: setting a second goal on the same category overwrites the first" $ \conn -> do
        cid <- withCategory conn
        _ <- setCategoryGoal conn cid (MonthlyFundingGoal five) >>= expectRight
        _ <- setCategoryGoal conn cid (TargetBalanceGoal five) >>= expectRight
        fetched <- getCategoryGoal conn cid
        fetched `shouldBe` Just (TargetBalanceGoal five)

      it "round-trips a target_by_month goal, including its target year/month" $ \conn -> do
        cid <- withCategory conn
        targetYm <- expectRight (mkYearMonth 2026 6)
        _ <- setCategoryGoal conn cid (TargetByMonthGoal five targetYm) >>= expectRight
        fetched <- getCategoryGoal conn cid
        fetched `shouldBe` Just (TargetByMonthGoal five targetYm)

      it "loadCategoryGoals returns every category's goal, keyed by category id" $ \conn -> do
        cid1 <- withCategory conn
        group2 <- insertCategoryGroup conn "Discretionary" >>= expectRight
        cat2 <- insertCategory conn group2.id "Fun money" >>= expectRight
        _ <- setCategoryGoal conn cid1 (MonthlyFundingGoal five) >>= expectRight
        _ <- setCategoryGoal conn cat2.id (TargetBalanceGoal five) >>= expectRight
        goals <- loadCategoryGoals conn
        goals `shouldBe` Map.fromList [(cid1, MonthlyFundingGoal five), (cat2.id, TargetBalanceGoal five)]

      it "rejects a target category that doesn't exist (AUDIT-45: no longer conflated with archived)" $ \conn -> do
        result <- setCategoryGoal conn (testId 999) (MonthlyFundingGoal five)
        result `shouldBe` Left (UnknownCategoryId (testId 999))

      it "rejects a target category that's already archived" $ \conn -> do
        cid <- withCategory conn
        archiveCategory conn cid
        result <- setCategoryGoal conn cid (MonthlyFundingGoal five)
        result `shouldBe` Left ArchivedCategory

    describe "deleteCategoryGoal" $ do
      it "clears a category's goal" $ \conn -> do
        cid <- withCategory conn
        _ <- setCategoryGoal conn cid (MonthlyFundingGoal five) >>= expectRight
        deleteCategoryGoal conn cid
        fetched <- getCategoryGoal conn cid
        fetched `shouldBe` Nothing

      it "is idempotent: deleting a goal that doesn't exist is a no-op, not an error" $ \conn -> do
        cid <- withCategory conn
        deleteCategoryGoal conn cid
        fetched <- getCategoryGoal conn cid
        fetched `shouldBe` Nothing

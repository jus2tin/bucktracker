module Db.RecurringSpec (spec) where

import Control.Exception (SomeException, try)
import Data.Either (fromRight)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Database.SQLite.Simple (Only (Only), execute)
import Db.Assignment (listAllAssignments, setAssignment)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Category.Internal (archiveCategory)
import Db.Handle (DbConn, wrapDbConn)
import Db.Recurring
import Db.Setup (expectRight, withTestDb, withTestDbConn)
import Domain.Budget (Assignment (..))
import Domain.Error (DomainError (ArchivedTargetCategory))
import Domain.Recurring
import Domain.Types
import Test.Hspec

-- | Builds a 'RecurringRuleDraft' from the same plain literal shape
-- (name, payee, category, cents amount, cadence, day, anchor month,
-- fixed flag) the pre-AUDIT-29 'insertRecurringRule'\/'updateRecurringRule'
-- took positionally, sealing @amount@\/@schedule@\/@expectedDay@ via
-- their own smart constructors. Every call site in this module only
-- ever passes already-valid literals, so the 'Left' branches are
-- unreachable in practice.
draft :: Text -> Text -> CategoryId -> Cents -> RecurringCadence -> Int -> Maybe Int -> Bool -> RecurringRuleDraft
draft name payeeMatch cid amt cadence day mAnchor =
  RecurringRuleDraft name payeeMatch cid (toPositiveCents amt) (toSchedule cadence mAnchor) (toDayOfMonth day)
  where
    toPositiveCents c = fromMaybe (toPositiveCents (cents 1)) (mkPositiveCents c)
    toDayOfMonth d = fromRight (toDayOfMonth 1) (mkDayOfMonth d)
    toSchedule cad anchor = fromRight (toSchedule CadenceMonthly Nothing) (mkRecurringSchedule cad anchor)

-- | Any SQLite exception (a CHECK/FOREIGN KEY constraint violation) —
-- deliberately broad: these tests only care that the row was rejected
-- at the schema level, not the exact exception shape.
expectSqlRejection :: IO () -> IO ()
expectSqlRejection action = do
  result <- try action :: IO (Either SomeException ())
  case result of
    Left _  -> pure ()
    Right _ -> expectationFailure "expected the migration's CHECK constraint to reject this row, but the insert succeeded"

-- | A valid category to hang raw CHECK-constraint rows off of.
withCategory :: DbConn -> IO CategoryId
withCategory conn = do
  group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
  cat <- insertCategory conn group.id "Rent" >>= expectRight
  pure cat.id

-- | @2026-11@ — the fixed month every 'applyFundingPlan' test uses.
november :: YearMonth
november = case mkYearMonth 2026 11 of
  Right ym -> ym
  Left _   -> november -- unreachable: 2026/11 is always a valid YearMonth

spec :: Spec
spec = do
  checkConstraintSpec
  recurringRuleSpec

-- | A raw, 'Connection'-level @conn@ (unlike every other @describe@
-- block below): these rows are crafted to violate migration 0004's own
-- @CHECK@ constraints, which 'Db.Recurring''s own smart constructors
-- would simply refuse to let through — 'execute' bypasses that layer
-- entirely to prove the constraint itself still rejects them at the
-- schema level.
checkConstraintSpec :: Spec
checkConstraintSpec = around withTestDb $
  describe "Db.Recurring" $
    describe "migration 0004 CHECK constraints" $ do
      it "rejects amount <= 0" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO recurring_rules (name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation) \
            \VALUES ('Test', 'Test', ?, 0, 'monthly', 1, NULL, 0)"
            (Only cid)

      it "rejects an expected_day outside [1,31]" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO recurring_rules (name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation) \
            \VALUES ('Test', 'Test', ?, 1000, 'monthly', 32, NULL, 0)"
            (Only cid)

      it "rejects an invalid cadence" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO recurring_rules (name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation) \
            \VALUES ('Test', 'Test', ?, 1000, 'weekly', 1, NULL, 0)"
            (Only cid)

      it "rejects a monthly rule with a non-null anchor_month" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO recurring_rules (name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation) \
            \VALUES ('Test', 'Test', ?, 1000, 'monthly', 1, 3, 0)"
            (Only cid)

      it "rejects a quarterly rule with anchor_month outside [1,12]" $ \conn -> do
        cid <- withCategory (wrapDbConn conn)
        expectSqlRejection $
          execute
            conn
            "INSERT INTO recurring_rules (name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation) \
            \VALUES ('Test', 'Test', ?, 1000, 'quarterly', 1, 13, 0)"
            (Only cid)

recurringRuleSpec :: Spec
recurringRuleSpec = around withTestDbConn $
  describe "Db.Recurring" $ do
    describe "insertRecurringRule / updateRecurringRule" $ do
      it "round-trips a valid rule" $ \conn -> do
        cid <- withCategory conn
        rule <- insertRecurringRule conn (draft "Netflix" "Netflix" cid (cents 1500) CadenceMonthly 15 Nothing False) >>= expectRight
        rule.name `shouldBe` "Netflix"
        positiveCentsToCents rule.amount `shouldBe` cents 1500
        isArchivedRecurringRule rule `shouldBe` False
        fetched <- getRecurringRule conn rule.id
        fetched `shouldBe` Just rule

      it "rejects a target category that doesn't exist" $ \conn -> do
        result <- insertRecurringRule conn (draft "Netflix" "Netflix" (CategoryId 999) (cents 1500) CadenceMonthly 15 Nothing False)
        result `shouldBe` Left ArchivedTargetCategory

      it "rejects a target category that's already archived" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        cat <- insertCategory conn group.id "Old Category" >>= expectRight
        archiveCategory conn cat.id
        result <- insertRecurringRule conn (draft "Netflix" "Netflix" cat.id (cents 1500) CadenceMonthly 15 Nothing False)
        result `shouldBe` Left ArchivedTargetCategory

      it "updateRecurringRule changes every mutable field" $ \conn -> do
        cid1 <- withCategory conn
        rule <- insertRecurringRule conn (draft "Netflix" "Netflix" cid1 (cents 1500) CadenceMonthly 15 Nothing False) >>= expectRight
        group2 <- insertCategoryGroup conn "Discretionary" >>= expectRight
        cat2 <- insertCategory conn group2.id "Entertainment" >>= expectRight
        let cid2 = cat2.id
        result <- updateRecurringRule conn rule.id (draft "Netflix Premium" "Netflix" cid2 (cents 1999) CadenceQuarterly 1 (Just 1) True)
        case result of
          Right (Just updated) -> do
            updated.name `shouldBe` "Netflix Premium"
            positiveCentsToCents updated.amount `shouldBe` cents 1999
            updated.categoryId `shouldBe` cid2
            scheduleCadence updated.schedule `shouldBe` CadenceQuarterly
            updated.isFixedObligation `shouldBe` True
          _ -> expectationFailure ("updateRecurringRule should have succeeded, got " ++ show result)

      it "updateRecurringRule on an unknown id returns Right Nothing (404), not an error" $ \conn -> do
        cid <- withCategory conn
        result <- updateRecurringRule conn (RecurringRuleId 999) (draft "X" "X" cid (cents 100) CadenceMonthly 1 Nothing False)
        result `shouldBe` Right Nothing

      it "updateRecurringRule rejects retargeting to an archived category" $ \conn -> do
        cid1 <- withCategory conn
        rule <- insertRecurringRule conn (draft "Netflix" "Netflix" cid1 (cents 1500) CadenceMonthly 15 Nothing False) >>= expectRight
        group2 <- insertCategoryGroup conn "Discretionary" >>= expectRight
        cat2 <- insertCategory conn group2.id "Old" >>= expectRight
        let cid2 = cat2.id
        archiveCategory conn cid2
        result <- updateRecurringRule conn rule.id (draft "Netflix" "Netflix" cid2 (cents 1500) CadenceMonthly 15 Nothing False)
        result `shouldBe` Left ArchivedTargetCategory

    describe "archiveRecurringRule / unarchiveRecurringRule" $ do
      it "archiveRecurringRule sets archived_at, which persists on re-fetch" $ \conn -> do
        cid <- withCategory conn
        rule <- insertRecurringRule conn (draft "Netflix" "Netflix" cid (cents 1500) CadenceMonthly 15 Nothing False) >>= expectRight
        archiveRecurringRule conn rule.id
        maybeArchived <- getRecurringRule conn rule.id
        case maybeArchived of
          Just archived -> isArchivedRecurringRule archived `shouldBe` True
          Nothing       -> expectationFailure "rule disappeared after archiveRecurringRule"

      it "archiveRecurringRule is idempotent: archiving twice doesn't move the timestamp" $ \conn -> do
        cid <- withCategory conn
        rule <- insertRecurringRule conn (draft "Netflix" "Netflix" cid (cents 1500) CadenceMonthly 15 Nothing False) >>= expectRight
        archiveRecurringRule conn rule.id
        firstArchive <- getRecurringRule conn rule.id
        archiveRecurringRule conn rule.id
        secondArchive <- getRecurringRule conn rule.id
        fmap (.archivedAt) secondArchive `shouldBe` fmap (.archivedAt) firstArchive

      it "unarchiveRecurringRule clears archived_at" $ \conn -> do
        cid <- withCategory conn
        rule <- insertRecurringRule conn (draft "Netflix" "Netflix" cid (cents 1500) CadenceMonthly 15 Nothing False) >>= expectRight
        archiveRecurringRule conn rule.id
        _ <- unarchiveRecurringRule conn rule.id
        maybeActive <- getRecurringRule conn rule.id
        case maybeActive of
          Just active -> isArchivedRecurringRule active `shouldBe` False
          Nothing     -> expectationFailure "rule disappeared after unarchiveRecurringRule"

      it "archiveRecurringRule / unarchiveRecurringRule are no-ops on an unknown id" $ \conn -> do
        archiveRecurringRule conn (RecurringRuleId 999)
        result <- unarchiveRecurringRule conn (RecurringRuleId 999)
        result `shouldBe` Right ()
        rules <- listRecurringRules conn
        rules `shouldBe` []

      -- AUDIT-34: guards the undo against a target category that's
      -- itself archived or missing — see the module-wide note on
      -- 'unarchiveRecurringRule' for why this must hold.
      it "unarchiveRecurringRule rejects unarchiving onto an archived target category" $ \conn -> do
        cid <- withCategory conn
        rule <- insertRecurringRule conn (draft "Netflix" "Netflix" cid (cents 1500) CadenceMonthly 15 Nothing False) >>= expectRight
        archiveRecurringRule conn rule.id
        archiveCategory conn cid
        result <- unarchiveRecurringRule conn rule.id
        result `shouldBe` Left ArchivedTargetCategory
        maybeStillArchived <- getRecurringRule conn rule.id
        case maybeStillArchived of
          Just rule' -> isArchivedRecurringRule rule' `shouldBe` True
          Nothing    -> expectationFailure "rule disappeared after a rejected unarchiveRecurringRule"

    describe "applyFundingPlan" $ do
      it "writes the required accrual into every underfunded category's assignment this month" $ \conn -> do
        cid <- withCategory conn
        _ <- insertRecurringRule conn (draft "Rent" "Rent" cid (cents 100000) CadenceMonthly 1 Nothing True) >>= expectRight
        n <- applyFundingPlan conn november FundAll
        n `shouldBe` 1
        assigns <- listAllAssignments conn
        map (.amount) assigns `shouldBe` [cents 100000]

      it "is atomic and idempotent: a second call right after the first returns 0" $ \conn -> do
        cid <- withCategory conn
        _ <- insertRecurringRule conn (draft "Rent" "Rent" cid (cents 100000) CadenceMonthly 1 Nothing True) >>= expectRight
        _ <- applyFundingPlan conn november FundAll
        n2 <- applyFundingPlan conn november FundAll
        n2 `shouldBe` 0

      it "FundFixedOnly ignores a discretionary rule" $ \conn -> do
        cid <- withCategory conn
        _ <- insertRecurringRule conn (draft "Netflix" "Netflix" cid (cents 1500) CadenceMonthly 1 Nothing False) >>= expectRight
        n <- applyFundingPlan conn november FundFixedOnly
        n `shouldBe` 0
        assigns <- listAllAssignments conn
        assigns `shouldBe` []

      it "sums two rules targeting the same category into one assignment" $ \conn -> do
        cid <- withCategory conn
        _ <- insertRecurringRule conn (draft "Rent" "Rent" cid (cents 100000) CadenceMonthly 1 Nothing True) >>= expectRight
        _ <- insertRecurringRule conn (draft "Vattenfall" "Vattenfall" cid (cents 8000) CadenceMonthly 1 Nothing True) >>= expectRight
        n <- applyFundingPlan conn november FundAll
        n `shouldBe` 1
        assigns <- listAllAssignments conn
        map (.amount) assigns `shouldBe` [cents 108000]

      it "never lowers an existing assignment that already exceeds the required accrual" $ \conn -> do
        cid <- withCategory conn
        _ <- insertRecurringRule conn (draft "Netflix" "Netflix" cid (cents 1500) CadenceMonthly 1 Nothing False) >>= expectRight
        setAssignment conn cid november (cents 5000)
        n <- applyFundingPlan conn november FundAll
        n `shouldBe` 0
        assigns <- listAllAssignments conn
        map (.amount) assigns `shouldBe` [cents 5000]

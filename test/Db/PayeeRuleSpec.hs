module Db.PayeeRuleSpec (spec) where

import Control.Exception (SomeException, try)
import qualified Data.Text as Text
import Database.SQLite.Simple (Only (Only), execute)
import Db.Account (archiveAccount, insertAccount)
import Db.Category (archiveCategory, insertCategory, insertCategoryGroup)
import Db.Handle (DbConn, unwrapDbConn, wrapDbConn)
import Db.PayeeRule
import Db.Setup (expectRight, withTestDb, withTestDbConn)
import Domain.Error (DomainError (ArchivedTargetAccount, ArchivedTargetCategory))
import Domain.Import.Rules
import Domain.Types (AccountId (AccountId), AccountType (Checking), CategoryId (CategoryId), PayeeRuleId (PayeeRuleId))
import Test.Hspec

spec :: Spec
spec = do
  checkConstraintSpec
  payeeRuleSpec

-- | Any SQLite exception (a CHECK constraint violation) - see
-- 'Db.RecurringSpec.expectSqlRejection' for the same reasoning.
expectSqlRejection :: IO () -> IO ()
expectSqlRejection action = do
  result <- try action :: IO (Either SomeException ())
  case result of
    Left _ -> pure ()
    Right _ -> expectationFailure "expected the migration's CHECK constraint to reject this row, but the insert succeeded"

-- | A valid category to hang raw CHECK-constraint rows off of.
withCategory :: DbConn -> IO CategoryId
withCategory conn = do
  group <- insertCategoryGroup conn "Groceries" >>= expectRight
  cat <- insertCategory conn group.id "Supermarket" >>= expectRight
  pure cat.id

-- | A raw, 'Database.SQLite.Simple.Connection'-level @conn@: these rows
-- are crafted to violate migration @0008_payee_rules.sql@'s own
-- @CHECK@ constraints, which 'Db.PayeeRule''s own smart constructors
-- would simply refuse to let through (mirrors
-- 'Db.RecurringSpec.checkConstraintSpec').
checkConstraintSpec :: Spec
checkConstraintSpec = around withTestDb $
  describe "migration 0008 CHECK constraints" $ do
    it "rejects a blank pattern" $ \conn ->
      expectSqlRejection $
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES ('   ', 'exact', 'inflow', NULL, NULL, 100, NULL)"
          ()

    it "rejects a pattern over 120 characters" $ \conn ->
      expectSqlRejection $
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES (?, 'exact', 'inflow', NULL, NULL, 100, NULL)"
          (Only (Text.replicate 121 "x"))

    it "rejects an invalid match_mode" $ \conn ->
      expectSqlRejection $
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES ('Ahold', 'fuzzy', 'inflow', NULL, NULL, 100, NULL)"
          ()

    it "rejects an invalid action_kind" $ \conn ->
      expectSqlRejection $
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES ('Ahold', 'exact', 'refund', NULL, NULL, 100, NULL)"
          ()

    it "rejects a category action carrying a stray target_account_id" $ \conn -> do
      cid <- withCategory (wrapDbConn conn)
      expectSqlRejection $
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES ('Ahold', 'exact', 'category', ?, 1, 100, NULL)"
          (Only cid)

    it "rejects an inflow action carrying a stray target_category_id" $ \conn -> do
      cid <- withCategory (wrapDbConn conn)
      expectSqlRejection $
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES ('Ahold', 'exact', 'inflow', ?, NULL, 100, NULL)"
          (Only cid)

    it "rejects a transfer action with neither target" $ \conn ->
      expectSqlRejection $
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES ('Ahold', 'exact', 'transfer', NULL, NULL, 100, NULL)"
          ()

    it "accepts a well-formed category action" $ \conn -> do
      cid <- withCategory (wrapDbConn conn)
      execute
        conn
        "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
        \VALUES ('Ahold', 'exact', 'category', ?, NULL, 100, NULL)"
        (Only cid)

categoryDraft :: Text.Text -> CategoryId -> PayeeRuleDraft
categoryDraft pat cid = PayeeRuleDraft pat MatchExact (ActionCategory cid) 100

transferDraft :: Text.Text -> AccountId -> PayeeRuleDraft
transferDraft pat aid = PayeeRuleDraft pat MatchExact (ActionTransfer aid) 100

inflowDraft :: PayeeRuleDraft
inflowDraft = PayeeRuleDraft "Salary" MatchContains ActionInflow 100

payeeRuleSpec :: Spec
payeeRuleSpec = around withTestDbConn $
  describe "Db.PayeeRule" $ do
    describe "insertPayeeRule / getPayeeRule / listPayeeRules" $ do
      it "round-trips a valid category-action rule" $ \conn -> do
        cid <- withCategory conn
        rule <- insertPayeeRule conn (categoryDraft "Ahold" cid) >>= expectRight
        rule.rulePattern `shouldBe` "Ahold"
        rule.action `shouldBe` ActionCategory cid
        isArchivedPayeeRule rule `shouldBe` False
        fetched <- getPayeeRule conn rule.id
        fetched `shouldBe` Just rule
        all' <- listPayeeRules conn
        all' `shouldBe` [rule]

      it "rejects a blank pattern before ever touching the database" $ \conn -> do
        cid <- withCategory conn
        result <- insertPayeeRule conn (categoryDraft "   " cid)
        case result of
          Left _ -> pure ()
          Right _ -> expectationFailure "expected a blank pattern to be rejected"

      it "rejects a category target that doesn't exist" $ \conn -> do
        result <- insertPayeeRule conn (categoryDraft "Ahold" (CategoryId 999))
        result `shouldBe` Left ArchivedTargetCategory

      it "rejects a category target that's already archived" $ \conn -> do
        cid <- withCategory conn
        archiveCategory conn cid
        result <- insertPayeeRule conn (categoryDraft "Ahold" cid)
        result `shouldBe` Left ArchivedTargetCategory

      it "rejects a transfer target that doesn't exist" $ \conn -> do
        result <- insertPayeeRule conn (transferDraft "Internal" (AccountId 999))
        result `shouldBe` Left ArchivedTargetAccount

      it "rejects a transfer target that's already archived" $ \conn -> do
        acc <- insertAccount conn "Savings" Checking "" >>= expectRight
        archiveAccount conn acc.id
        result <- insertPayeeRule conn (transferDraft "Internal" acc.id)
        result `shouldBe` Left ArchivedTargetAccount

      it "accepts an inflow-action rule with no target at all" $ \conn -> do
        rule <- insertPayeeRule conn inflowDraft >>= expectRight
        rule.action `shouldBe` ActionInflow

    describe "archivePayeeRule / unarchivePayeeRule" $ do
      it "archive then unarchive round-trips back to active" $ \conn -> do
        cid <- withCategory conn
        rule <- insertPayeeRule conn (categoryDraft "Ahold" cid) >>= expectRight
        archivePayeeRule conn rule.id
        archived <- getPayeeRule conn rule.id
        fmap isArchivedPayeeRule archived `shouldBe` Just True
        _ <- unarchivePayeeRule conn rule.id >>= expectRight
        active <- getPayeeRule conn rule.id
        fmap isArchivedPayeeRule active `shouldBe` Just False

      it "archive is idempotent (archiving twice is a no-op, not an error)" $ \conn -> do
        cid <- withCategory conn
        rule <- insertPayeeRule conn (categoryDraft "Ahold" cid) >>= expectRight
        archivePayeeRule conn rule.id
        archivePayeeRule conn rule.id
        archived <- getPayeeRule conn rule.id
        fmap isArchivedPayeeRule archived `shouldBe` Just True

      it "AUDIT-34-style: refuses to unarchive onto a target category archived in the meantime" $ \conn -> do
        cid <- withCategory conn
        rule <- insertPayeeRule conn (categoryDraft "Ahold" cid) >>= expectRight
        archivePayeeRule conn rule.id
        archiveCategory conn cid
        result <- unarchivePayeeRule conn rule.id
        result `shouldBe` Left ArchivedTargetCategory
        -- still archived: the rejected unarchive must not have landed halfway
        stillArchived <- getPayeeRule conn rule.id
        fmap isArchivedPayeeRule stillArchived `shouldBe` Just True

      it "unarchiving an unknown rule id is a harmless no-op" $ \conn -> do
        result <- unarchivePayeeRule conn (PayeeRuleId 999)
        result `shouldBe` Right ()

    describe "deletePayeeRule" $
      it "removes the rule entirely" $ \conn -> do
        cid <- withCategory conn
        rule <- insertPayeeRule conn (categoryDraft "Ahold" cid) >>= expectRight
        deletePayeeRule conn rule.id
        getPayeeRule conn rule.id `shouldReturn` Nothing

    describe "upsertPayeeRuleForPayeeTx" $ do
      it "inserts a fresh MatchExact rule when none existed for that payee" $ \conn -> do
        cid <- withCategory conn
        upsertPayeeRuleForPayeeTx (unwrapDbConn conn) "Jumbo" (ActionCategory cid)
        rules <- listPayeeRules conn
        map (.rulePattern) rules `shouldBe` ["Jumbo"]
        map (.matchMode) rules `shouldBe` [MatchExact]
        map (.action) rules `shouldBe` [ActionCategory cid]

      it "updates the existing exact rule for that payee, case-insensitively, instead of duplicating it" $ \conn -> do
        cid1 <- withCategory conn
        group2 <- insertCategoryGroup conn "Transport" >>= expectRight
        cat2 <- insertCategory conn group2.id "Fuel" >>= expectRight
        upsertPayeeRuleForPayeeTx (unwrapDbConn conn) "Shell" (ActionCategory cid1)
        upsertPayeeRuleForPayeeTx (unwrapDbConn conn) "SHELL" (ActionCategory cat2.id)
        rules <- listPayeeRules conn
        map (.action) rules `shouldBe` [ActionCategory cat2.id]

      it "un-archives the matched rule it updates" $ \conn -> do
        cid <- withCategory conn
        upsertPayeeRuleForPayeeTx (unwrapDbConn conn) "Jumbo" (ActionCategory cid)
        rules1 <- listPayeeRules conn
        case rules1 of
          [rule] -> archivePayeeRule conn rule.id
          _ -> expectationFailure "expected exactly one rule"
        upsertPayeeRuleForPayeeTx (unwrapDbConn conn) "Jumbo" (ActionCategory cid)
        rules2 <- listPayeeRules conn
        map isArchivedPayeeRule rules2 `shouldBe` [False]

      it "silently no-ops on a pattern that's over 120 characters, rather than failing the surrounding commit" $ \conn -> do
        upsertPayeeRuleForPayeeTx (unwrapDbConn conn) (Text.replicate 121 "x") ActionInflow
        rules <- listPayeeRules conn
        rules `shouldBe` []

module Db.ImportSpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Db.Account (insertAccount)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Category.Internal (archiveCategory)
import Db.Import (CommitAction (..), CommitRowInput (..), classifyDuplicates, commitImportBatch)
import Db.PayeeRule (listPayeeRules)
import Db.Setup (expectRight, withTestDbConn)
import qualified Db.Transaction as Db
import Domain.Error (DomainError (ArchivedCategory, CategorizedTransactionRequiresOnBudgetAccount))
import Domain.Import (DuplicateStatus (..), ImportedRow (..))
import Domain.Gen (testId)
import Domain.Types
  ( AccountType (Checking, Tracking)
  , Cents
  , TransactionStatus (Cleared)
  , cents
  , mkImportHash
  )
import Test.Hspec

spec :: Spec
spec = around withTestDbConn $ do
  describe "classifyDuplicates" $ do
    it "classifies a row with no matching transaction as NewEntry" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-a"
      [(_, status)] <- classifyDuplicates conn acc.id [row]
      status `shouldBe` NewEntry

    it "classifies a row as ExactDuplicate once an existing transaction already carries its import hash" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-b"
      _ <-
        Db.insertInflow conn acc.id (fromGregorian 2026 11 15) "Coffee" Cleared (cents (-340)) (Just row.importHash) >>= expectRight
      [(_, status)] <- classifyDuplicates conn acc.id [row]
      status `shouldBe` ExactDuplicate

    it "classifies a row as PossibleDuplicate when an existing transaction matches on amount within +/-2 days but not hash" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      existingTx <- Db.insertInflow conn acc.id (fromGregorian 2026 11 14) "Coffee" Cleared (cents (-340)) Nothing >>= expectRight
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-c"
      [(_, status)] <- classifyDuplicates conn acc.id [row]
      case status of
        PossibleDuplicate tid day payee -> do
          tid `shouldBe` existingTx.id
          day `shouldBe` fromGregorian 2026 11 14
          payee `shouldBe` "Coffee"
        other -> expectationFailure ("expected PossibleDuplicate, got " <> show other)

    it "does not soft-match an existing transaction more than 2 days away" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      _ <- Db.insertInflow conn acc.id (fromGregorian 2026 11 10) "Coffee" Cleared (cents (-340)) Nothing >>= expectRight
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-d"
      [(_, status)] <- classifyDuplicates conn acc.id [row]
      status `shouldBe` NewEntry

    it "an ExactDuplicate on one account never matches a transaction on a different account" $ \conn -> do
      acc1 <- insertAccount conn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount conn "Savings" Checking "" >>= expectRight
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-e"
      _ <- Db.insertInflow conn acc1.id (fromGregorian 2026 11 15) "Coffee" Cleared (cents (-340)) (Just row.importHash) >>= expectRight
      [(_, status)] <- classifyDuplicates conn acc2.id [row]
      status `shouldBe` NewEntry

  describe "commitImportBatch" $ do
    it "AUDIT-09: an incoming (+) transfer hashes the TARGET account's own leg, never the other side's" $ \conn -> do
      checking <- insertAccount conn "Checking" Checking "" >>= expectRight
      savings <- insertAccount conn "Savings" Checking "" >>= expectRight
      let hash = mkImportHash "incoming-transfer-hash"
          row = CommitRowInput (fromGregorian 2026 11 20) (cents 50000) "Transfer" hash (CommitTransfer checking.id Nothing) False
      (imported, skipped) <- commitImportBatch conn savings.id [row] >>= expectRight
      (imported, skipped) `shouldBe` (1, 0)
      savingsTxs <- Db.listTransactionsForAccount conn savings.id
      checkingTxs <- Db.listTransactionsForAccount conn checking.id
      map (.importHash) savingsTxs `shouldBe` [Just hash]
      map (.importHash) checkingTxs `shouldBe` [Nothing]

    it "re-previewing the same statement on Savings afterward classifies that incoming transfer as ExactDuplicate" $ \conn -> do
      checking <- insertAccount conn "Checking" Checking "" >>= expectRight
      savings <- insertAccount conn "Savings" Checking "" >>= expectRight
      let hash = "incoming-transfer-hash-2"
          row = CommitRowInput (fromGregorian 2026 11 20) (cents 50000) "Transfer" (mkImportHash hash) (CommitTransfer checking.id Nothing) False
      _ <- commitImportBatch conn savings.id [row] >>= expectRight
      [(_, status)] <- classifyDuplicates conn savings.id [mkRow (fromGregorian 2026 11 20) (cents 50000) hash]
      status `shouldBe` ExactDuplicate

    it "AUDIT-10: double-submitting the same batch is idempotent (skipped, not a crash or a duplicate row)" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let row = CommitRowInput (fromGregorian 2026 11 15) (cents (-340)) "Coffee" (mkImportHash "double-submit-hash") CommitInflow False
      result1 <- commitImportBatch conn acc.id [row] >>= expectRight
      result2 <- commitImportBatch conn acc.id [row] >>= expectRight
      result1 `shouldBe` (1, 0)
      result2 `shouldBe` (0, 1)
      txs <- Db.listTransactionsForAccount conn acc.id
      length txs `shouldBe` 1

    it "a mixed batch of one new row and one already-imported row imports exactly one and skips the other" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let already = CommitRowInput (fromGregorian 2026 11 15) (cents (-340)) "Coffee" (mkImportHash "mix-a") CommitInflow False
          fresh = CommitRowInput (fromGregorian 2026 11 16) (cents (-500)) "Lunch" (mkImportHash "mix-b") CommitInflow False
      _ <- commitImportBatch conn acc.id [already] >>= expectRight
      result <- commitImportBatch conn acc.id [already, fresh] >>= expectRight
      result `shouldBe` (1, 1)

    it "MOD-2: two rows in the SAME batch sharing a hash import exactly once (the running hash set, not a fresh query, catches it)" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let hash = mkImportHash "same-batch-hash"
          row1 = CommitRowInput (fromGregorian 2026 11 15) (cents (-340)) "Coffee" hash CommitInflow False
          row2 = CommitRowInput (fromGregorian 2026 11 16) (cents (-500)) "Lunch" hash CommitInflow False
      result <- commitImportBatch conn acc.id [row1, row2] >>= expectRight
      result `shouldBe` (1, 1)
      txs <- Db.listTransactionsForAccount conn acc.id
      length txs `shouldBe` 1

    it "MOD-2: a batch of several rows across inflow/category/transfer actions all import correctly, with the active category set fetched once" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      other <- insertAccount conn "Savings" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let rows =
            [ CommitRowInput (fromGregorian 2026 11 1) (cents 100000) "Salary" (mkImportHash "batch-inflow") CommitInflow False
            , CommitRowInput (fromGregorian 2026 11 2) (cents (-250)) "Supermarket" (mkImportHash "batch-cat") (CommitCategory cat.id) False
            , CommitRowInput (fromGregorian 2026 11 3) (cents (-9900)) "Transfer" (mkImportHash "batch-transfer") (CommitTransfer other.id Nothing) False
            ]
      result <- commitImportBatch conn acc.id rows >>= expectRight
      result `shouldBe` (3, 0)
      txs <- Db.listTransactionsForAccount conn acc.id
      length txs `shouldBe` 3

    it "MOD2-01: a CommitCategory row targeting a Tracking account rejects the whole batch (Invariant 1)" $ \conn -> do
      tracking <- insertAccount conn "Investments" Tracking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let fresh = CommitRowInput (fromGregorian 2026 11 16) (cents (-500)) "Lunch" (mkImportHash "track-a") CommitInflow False
          categorized = CommitRowInput (fromGregorian 2026 11 17) (cents (-100)) "Snack" (mkImportHash "track-b") (CommitCategory cat.id) False
      result <- commitImportBatch conn tracking.id [fresh, categorized]
      result `shouldBe` Left CategorizedTransactionRequiresOnBudgetAccount
      -- the whole batch rolled back, including the row that would
      -- otherwise have succeeded on its own
      txs <- Db.listTransactionsForAccount conn tracking.id
      txs `shouldBe` []

    it "AUDIT-23: a category archived after preview but before commit rolls back the whole batch, not just that row" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      archiveCategory conn cat.id
      let fresh = CommitRowInput (fromGregorian 2026 11 16) (cents (-500)) "Lunch" (mkImportHash "rollback-a") CommitInflow False
          categorized = CommitRowInput (fromGregorian 2026 11 17) (cents (-100)) "Snack" (mkImportHash "rollback-b") (CommitCategory cat.id) False
      result <- commitImportBatch conn acc.id [fresh, categorized]
      result `shouldBe` Left ArchivedCategory
      -- the whole batch rolled back, including the row that would
      -- otherwise have succeeded on its own
      txs <- Db.listTransactionsForAccount conn acc.id
      txs `shouldBe` []

    it "TG2-01: a criSaveRule=True row naming a nonexistent CategoryId returns Left ArchivedCategory, never an unhandled SQLError" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let row =
            CommitRowInput
              (fromGregorian 2026 11 18)
              (cents (-500))
              "Ghost Shop"
              (mkImportHash "tg201-nonexistent-category")
              (CommitCategory (testId 999))
              True
      result <- commitImportBatch conn acc.id [row]
      result `shouldBe` Left ArchivedCategory
      -- the save-rule upsert must never have run either: no row at all
      -- in payee_rules naming a category that doesn't exist.
      rules <- listPayeeRules conn
      rules `shouldBe` []

    it "TG2-01: a duplicate-hash row with criSaveRule=True and an archived CategoryId is skipped cleanly, with no rule pointing to the archived category" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let hash = mkImportHash "tg201-duplicate-archived"
          firstRow = CommitRowInput (fromGregorian 2026 11 19) (cents (-500)) "Supermarket" hash (CommitCategory cat.id) False
      _ <- commitImportBatch conn acc.id [firstRow] >>= expectRight
      archiveCategory conn cat.id
      let duplicateRow = CommitRowInput (fromGregorian 2026 11 19) (cents (-500)) "Supermarket" hash (CommitCategory cat.id) True
      result <- commitImportBatch conn acc.id [duplicateRow] >>= expectRight
      -- the duplicate is skipped (0 newly imported, 1 skipped), same as
      -- any other re-submitted row (AUDIT-10) ...
      result `shouldBe` (0, 1)
      -- ... and, because it was never actually written, the "Save rule"
      -- checkbox must never have created\/updated a payee_rules row
      -- pointing at the now-archived category either.
      rules <- listPayeeRules conn
      rules `shouldBe` []

  describe "Db.Transaction.attachImportHash (AUDIT-11)" $ do
    it "succeeds when scoped correctly: same account, still a transfer, not yet hashed" $ \conn -> do
      acc1 <- insertAccount conn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount conn "Savings" Checking "" >>= expectRight
      (_, toLeg) <- Db.insertTransfer conn (acc1.id, acc2.id) (fromGregorian 2026 11 1) Cleared (cents 10000) >>= expectRight
      changed <- Db.attachImportHash conn acc2.id toLeg.id (mkImportHash "legit")
      changed `shouldBe` True
      reloaded <- Db.getTransaction conn toLeg.id >>= expectJust
      reloaded.importHash `shouldBe` Just (mkImportHash "legit")

    it "refuses a crafted cross-account id: the row's real account differs from the one being imported" $ \conn -> do
      acc1 <- insertAccount conn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount conn "Savings" Checking "" >>= expectRight
      (_, toLeg) <- Db.insertTransfer conn (acc1.id, acc2.id) (fromGregorian 2026 11 1) Cleared (cents 10000) >>= expectRight
      changed <- Db.attachImportHash conn acc1.id toLeg.id (mkImportHash "forged")
      changed `shouldBe` False
      reloaded <- Db.getTransaction conn toLeg.id >>= expectJust
      reloaded.importHash `shouldBe` Nothing

    it "refuses to overwrite a leg that already carries an import hash" $ \conn -> do
      acc1 <- insertAccount conn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount conn "Savings" Checking "" >>= expectRight
      (fromLeg, _) <-
        Db.insertTransferWithHashes conn (acc1.id, acc2.id) (fromGregorian 2026 11 1) Cleared (cents 10000) (Just (mkImportHash "already"), Nothing)
          >>= expectRight
      changed <- Db.attachImportHash conn acc1.id fromLeg.id (mkImportHash "overwrite-attempt")
      changed `shouldBe` False

    it "refuses to attach to a non-transfer transaction" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      tx <- Db.insertInflow conn acc.id (fromGregorian 2026 11 1) "Salary" Cleared (cents 100000) Nothing >>= expectRight
      changed <- Db.attachImportHash conn acc.id tx.id (mkImportHash "not-a-transfer")
      changed `shouldBe` False

-- | Like 'Db.Setup.expectRight', for a 'Maybe': fails the test with a
-- decent message on 'Nothing' instead of a cryptic pattern-match
-- exception. The 'fail' afterward is deliberately unreachable —
-- 'expectationFailure' always throws — kept total (never
-- 'Prelude.error'/'Data.Maybe.fromJust') only to satisfy the type
-- checker.
expectJust :: Maybe a -> IO a
expectJust = maybe (expectationFailure "expected Just, got Nothing" >> fail "unreachable") pure

mkRow :: Day -> Cents -> Text -> ImportedRow
mkRow day amt hash =
  ImportedRow
    { bookingDate = day
    , valueDate = day
    , amount = amt
    , suggestedPayee = "Test Payee"
    , counterpartyIban = Nothing
    , remittance = "Test remittance"
    , bankTxCode = Nothing
    , importHash = mkImportHash hash
    }

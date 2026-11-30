module Db.ImportSpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Db.Account (insertAccount)
import Db.Import (CommitAction (..), CommitRowInput (..), classifyDuplicates, commitImportBatch)
import Db.Setup (expectRight, withTestDb)
import qualified Db.Transaction as Db
import Domain.Account (accId)
import Domain.Import (DuplicateStatus (..), ImportedRow (..))
import Domain.Transaction (txId, txImportHash)
import Domain.Types (AccountType (Checking), Cents, ImportHash (ImportHash), TransactionStatus (Cleared), cents)
import Test.Hspec

spec :: Spec
spec = around withTestDb $ do
  describe "classifyDuplicates" $ do
    it "classifies a row with no matching transaction as NewEntry" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-a"
      [(_, status)] <- classifyDuplicates conn (accId acc) [row]
      status `shouldBe` NewEntry

    it "classifies a row as ExactDuplicate once an existing transaction already carries its import hash" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-b"
      _ <-
        Db.insertInflow conn (accId acc) (fromGregorian 2026 11 15) "Coffee" Cleared (cents (-340)) (Just (irImportHash row))
      [(_, status)] <- classifyDuplicates conn (accId acc) [row]
      status `shouldBe` ExactDuplicate

    it "classifies a row as PossibleDuplicate when an existing transaction matches on amount within +/-2 days but not hash" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      existingTx <- Db.insertInflow conn (accId acc) (fromGregorian 2026 11 14) "Coffee" Cleared (cents (-340)) Nothing
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-c"
      [(_, status)] <- classifyDuplicates conn (accId acc) [row]
      case status of
        PossibleDuplicate tid day payee -> do
          tid `shouldBe` txId existingTx
          day `shouldBe` fromGregorian 2026 11 14
          payee `shouldBe` "Coffee"
        other -> expectationFailure ("expected PossibleDuplicate, got " <> show other)

    it "does not soft-match an existing transaction more than 2 days away" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      _ <- Db.insertInflow conn (accId acc) (fromGregorian 2026 11 10) "Coffee" Cleared (cents (-340)) Nothing
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-d"
      [(_, status)] <- classifyDuplicates conn (accId acc) [row]
      status `shouldBe` NewEntry

    it "an ExactDuplicate on one account never matches a transaction on a different account" $ \conn -> do
      acc1 <- insertAccount conn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount conn "Savings" Checking "" >>= expectRight
      let row = mkRow (fromGregorian 2026 11 15) (cents (-340)) "hash-e"
      _ <- Db.insertInflow conn (accId acc1) (fromGregorian 2026 11 15) "Coffee" Cleared (cents (-340)) (Just (irImportHash row))
      [(_, status)] <- classifyDuplicates conn (accId acc2) [row]
      status `shouldBe` NewEntry

  describe "commitImportBatch" $ do
    it "AUDIT-09: an incoming (+) transfer hashes the TARGET account's own leg, never the other side's" $ \conn -> do
      checking <- insertAccount conn "Checking" Checking "" >>= expectRight
      savings <- insertAccount conn "Savings" Checking "" >>= expectRight
      let hash = ImportHash "incoming-transfer-hash"
          row = CommitRowInput (fromGregorian 2026 11 20) (cents 50000) "Transfer" hash (CommitTransfer (accId checking) Nothing)
      (imported, skipped) <- commitImportBatch conn (accId savings) [row]
      (imported, skipped) `shouldBe` (1, 0)
      savingsTxs <- Db.listTransactionsForAccount conn (accId savings)
      checkingTxs <- Db.listTransactionsForAccount conn (accId checking)
      map txImportHash savingsTxs `shouldBe` [Just hash]
      map txImportHash checkingTxs `shouldBe` [Nothing]

    it "re-previewing the same statement on Savings afterward classifies that incoming transfer as ExactDuplicate" $ \conn -> do
      checking <- insertAccount conn "Checking" Checking "" >>= expectRight
      savings <- insertAccount conn "Savings" Checking "" >>= expectRight
      let hash = "incoming-transfer-hash-2"
          row = CommitRowInput (fromGregorian 2026 11 20) (cents 50000) "Transfer" (ImportHash hash) (CommitTransfer (accId checking) Nothing)
      _ <- commitImportBatch conn (accId savings) [row]
      [(_, status)] <- classifyDuplicates conn (accId savings) [mkRow (fromGregorian 2026 11 20) (cents 50000) hash]
      status `shouldBe` ExactDuplicate

    it "AUDIT-10: double-submitting the same batch is idempotent (skipped, not a crash or a duplicate row)" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let row = CommitRowInput (fromGregorian 2026 11 15) (cents (-340)) "Coffee" (ImportHash "double-submit-hash") CommitInflow
      result1 <- commitImportBatch conn (accId acc) [row]
      result2 <- commitImportBatch conn (accId acc) [row]
      result1 `shouldBe` (1, 0)
      result2 `shouldBe` (0, 1)
      txs <- Db.listTransactionsForAccount conn (accId acc)
      length txs `shouldBe` 1

    it "a mixed batch of one new row and one already-imported row imports exactly one and skips the other" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      let already = CommitRowInput (fromGregorian 2026 11 15) (cents (-340)) "Coffee" (ImportHash "mix-a") CommitInflow
          fresh = CommitRowInput (fromGregorian 2026 11 16) (cents (-500)) "Lunch" (ImportHash "mix-b") CommitInflow
      _ <- commitImportBatch conn (accId acc) [already]
      result <- commitImportBatch conn (accId acc) [already, fresh]
      result `shouldBe` (1, 1)

  describe "Db.Transaction.attachImportHash (AUDIT-11)" $ do
    it "succeeds when scoped correctly: same account, still a transfer, not yet hashed" $ \conn -> do
      acc1 <- insertAccount conn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount conn "Savings" Checking "" >>= expectRight
      (_, toLeg) <- Db.insertTransfer conn (accId acc1, accId acc2) (fromGregorian 2026 11 1) Cleared (cents 10000) >>= expectRight
      changed <- Db.attachImportHash conn (accId acc2) (txId toLeg) (ImportHash "legit")
      changed `shouldBe` True
      reloaded <- Db.getTransaction conn (txId toLeg) >>= expectJust
      txImportHash reloaded `shouldBe` Just (ImportHash "legit")

    it "refuses a crafted cross-account id: the row's real account differs from the one being imported" $ \conn -> do
      acc1 <- insertAccount conn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount conn "Savings" Checking "" >>= expectRight
      (_, toLeg) <- Db.insertTransfer conn (accId acc1, accId acc2) (fromGregorian 2026 11 1) Cleared (cents 10000) >>= expectRight
      changed <- Db.attachImportHash conn (accId acc1) (txId toLeg) (ImportHash "forged")
      changed `shouldBe` False
      reloaded <- Db.getTransaction conn (txId toLeg) >>= expectJust
      txImportHash reloaded `shouldBe` Nothing

    it "refuses to overwrite a leg that already carries an import hash" $ \conn -> do
      acc1 <- insertAccount conn "Checking" Checking "" >>= expectRight
      acc2 <- insertAccount conn "Savings" Checking "" >>= expectRight
      (fromLeg, _) <-
        Db.insertTransferWithHashes conn (accId acc1, accId acc2) (fromGregorian 2026 11 1) Cleared (cents 10000) (Just (ImportHash "already"), Nothing)
          >>= expectRight
      changed <- Db.attachImportHash conn (accId acc1) (txId fromLeg) (ImportHash "overwrite-attempt")
      changed `shouldBe` False

    it "refuses to attach to a non-transfer transaction" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      tx <- Db.insertInflow conn (accId acc) (fromGregorian 2026 11 1) "Salary" Cleared (cents 100000) Nothing
      changed <- Db.attachImportHash conn (accId acc) (txId tx) (ImportHash "not-a-transfer")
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
    { irBookingDate = day
    , irValueDate = day
    , irAmount = amt
    , irSuggestedPayee = "Test Payee"
    , irCounterpartyIban = Nothing
    , irRemittance = "Test remittance"
    , irBankTxCode = Nothing
    , irImportHash = ImportHash hash
    }

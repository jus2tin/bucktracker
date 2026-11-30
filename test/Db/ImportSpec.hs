module Db.ImportSpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Db.Account (insertAccount)
import Db.Import (classifyDuplicates)
import Db.Setup (expectRight, withTestDb)
import qualified Db.Transaction as Db
import Domain.Account (accId)
import Domain.Import (DuplicateStatus (..), ImportedRow (..))
import Domain.Transaction (txId)
import Domain.Types (AccountType (Checking), Cents, ImportHash (ImportHash), TransactionStatus (Cleared), cents)
import Test.Hspec

spec :: Spec
spec = around withTestDb $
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

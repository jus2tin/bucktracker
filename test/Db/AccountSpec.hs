module Db.AccountSpec (spec) where

import Control.Exception (try)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Time (fromGregorian)
import Data.List (find)
import Data.Text (Text)
import Database.SQLite.Simple (execute_, open)
import Db.Account (archiveAccountIfClean, getAccount, insertAccount, listAccounts, setAccountIban, unarchiveAccount)
import Db.Account.Internal (archiveAccount)
import Db.Category (insertCategory, insertCategoryGroup, listCategoryGroups)
import Db.Error (CorruptDatabaseRow (..))
import Db.Handle (wrapDbConn)
import Db.Setup (expectRight, withTestDbConn)
import Db.Transaction (insertInflow, insertSpending, setTransactionCleared)
import Db.Transaction.Edit (reconcileAccount)
import Domain.Account (Account, isArchived)
import Domain.Error (DomainError (AccountHasNonZeroBalance, AccountHasUnreconciledTransactions, DuplicateIban, EmptyName, InvalidIban))
import Domain.Transaction (TransactionLine (TransactionLine))
import Domain.Gen (testId)
import Domain.Types (AccountType (Cash, Checking, CreditCard, Tracking), Iban, TransactionStatus (Uncleared), cents, mkIban)
import Test.Hspec

spec :: Spec
spec = do
  corruptAccountSpec
  accountCrudSpec

-- | AUDIT-46 item 4 (AUDIT-45-F3's own leftover): @migrations\/0012_credit_card_accounts.sql@'s
-- own coupled @CHECK@ (a @credit_card@ row must carry a
-- @payment_category_id@, and no other kind may) makes this pairing
-- unreachable through the real schema, same reasoning as
-- "Db.CategorySpec"'s own @corruptCategorySurplusSpec@ — so this builds
-- its own ad-hoc, @CHECK@-free table to simulate a future migration
-- relaxing it, or a maintenance script writing a bad row directly, same
-- trick "Db.TransactionSpec"'s own @corruptRowSpec@ uses.
corruptAccountSpec :: Spec
corruptAccountSpec =
  describe "assembleAccount (unreachable-through-the-real-schema type/payment_category_id pairing)" $
    it "throws CorruptDatabaseRow { table = \"accounts\" } on (type = 'credit_card', payment_category_id = NULL)" $ do
      conn <- open ":memory:"
      execute_
        conn
        "CREATE TABLE accounts \
        \(id INTEGER PRIMARY KEY, name TEXT NOT NULL, type TEXT NOT NULL, archived_at TEXT, iban TEXT, \
        \last_reconciled_at TEXT, payment_category_id INTEGER)"
      execute_
        conn
        "INSERT INTO accounts (id, name, type, archived_at, iban, last_reconciled_at, payment_category_id) \
        \VALUES (1, 'Credit Card', 'credit_card', NULL, NULL, NULL, NULL)"
      result <- try (getAccount (wrapDbConn conn) (testId 1)) :: IO (Either CorruptDatabaseRow (Maybe Account))
      result `shouldSatisfy` isLeftCorruptOn "accounts"
  where
    isLeftCorruptOn expectedTable (Left err) = err.table == expectedTable
    isLeftCorruptOn _ (Right _)              = False

accountCrudSpec :: Spec
accountCrudSpec = around withTestDbConn $
  describe "Db.Account" $ do
    it "rejects an empty name without adding a row" $ \conn -> do
      result <- insertAccount conn "   " Checking ""
      result `shouldBe` Left (EmptyName "account")
      accounts <- listAccounts conn
      accounts `shouldBe` []

    it "round-trips a valid account" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      acc.name `shouldBe` "Checking Account"
      acc.accountType `shouldBe` Checking
      isArchived acc `shouldBe` False
      found <- getAccount conn acc.id
      found `shouldBe` Just acc

    it "listAccounts returns all accounts, sorted by id" $ \conn -> do
      a1 <- insertAccount conn "A" Checking "" >>= expectRight
      a2 <- insertAccount conn "B" Tracking "" >>= expectRight
      accounts <- listAccounts conn
      accounts `shouldBe` [a1, a2]

    it "archiveAccount sets archived_at, which persists on re-fetch" $ \conn -> do
      acc <- insertAccount conn "Old Account" Cash "" >>= expectRight
      archiveAccount conn acc.id
      maybeArchived <- getAccount conn acc.id
      case maybeArchived of
        Just archived -> isArchived archived `shouldBe` True
        Nothing -> expectationFailure "account disappeared after archiveAccount"

    it "archiveAccount is idempotent: archiving twice doesn't move the timestamp" $ \conn -> do
      acc <- insertAccount conn "Old Account" Cash "" >>= expectRight
      archiveAccount conn acc.id
      firstArchive <- getAccount conn acc.id
      archiveAccount conn acc.id
      secondArchive <- getAccount conn acc.id
      fmap (.archivedAt) secondArchive `shouldBe` fmap (.archivedAt) firstArchive

    it "unarchiveAccount clears archived_at" $ \conn -> do
      acc <- insertAccount conn "Old Account" Cash "" >>= expectRight
      archiveAccount conn acc.id
      unarchiveAccount conn acc.id
      maybeActive <- getAccount conn acc.id
      case maybeActive of
        Just active -> isArchived active `shouldBe` False
        Nothing -> expectationFailure "account disappeared after unarchiveAccount"

    describe "insertAccount (Step SET-4 §5.1: CreditCard payment-category atomicity)" $ do
      it "creates a CreditCard account with its own dedicated payment category, linked via paymentCategoryId" $ \conn -> do
        acc <- insertAccount conn "ICS Visa" CreditCard "" >>= expectRight
        acc.accountType `shouldBe` CreditCard
        case acc.paymentCategoryId of
          Nothing -> expectationFailure "a CreditCard account should get a paymentCategoryId"
          Just _ -> pure ()
        groups <- listCategoryGroups conn
        case find ((== "Credit Card Payments") . (.name)) groups of
          Nothing -> expectationFailure "insertAccount should have created the \"Credit Card Payments\" group"
          Just _ -> pure ()
        found <- getAccount conn acc.id
        found `shouldBe` Just acc

      it "reuses the same \"Credit Card Payments\" group for a second card, each with its own category" $ \conn -> do
        acc1 <- insertAccount conn "ICS Visa" CreditCard "" >>= expectRight
        acc2 <- insertAccount conn "Amex Flying Blue" CreditCard "" >>= expectRight
        acc1.paymentCategoryId `shouldNotBe` acc2.paymentCategoryId
        groups <- listCategoryGroups conn
        length (filter ((== "Credit Card Payments") . (.name)) groups) `shouldBe` 1

      it "never sets a paymentCategoryId for a non-CreditCard account" $ \conn -> do
        acc <- insertAccount conn "Checking" Checking "" >>= expectRight
        acc.paymentCategoryId `shouldBe` Nothing

    describe "IBAN validity and uniqueness (AUDIT-42)" $ do
      it "insertAccount rejects a 35-character IBAN without adding a row" $ \conn -> do
        result <- insertAccount conn "Checking" Checking "NL000000000000000000000000000000000"
        result `shouldBe` Left InvalidIban
        listAccounts conn `shouldReturn` []

      it "insertAccount rejects an IBAN another account owns, leaving no orphaned payment category behind" $ \conn -> do
        iban <- testIban "NL91ABNA0417164300"
        acc <- insertAccount conn "Checking" Checking "NL91ABNA0417164300" >>= expectRight
        result <- insertAccount conn "Visa" CreditCard "nl91 abna 0417 1643 00"
        result `shouldBe` Left (DuplicateIban iban)
        listAccounts conn `shouldReturn` [acc]
        (length <$> listCategoryGroups conn) `shouldReturn` 0

      it "insertAccount rejects an IBAN owned by an archived account (the unique index covers those too)" $ \conn -> do
        iban <- testIban "NL91ABNA0417164300"
        acc <- insertAccount conn "Old" Checking "NL91ABNA0417164300" >>= expectRight
        archiveAccount conn acc.id
        result <- insertAccount conn "New" Checking "NL91ABNA0417164300"
        result `shouldBe` Left (DuplicateIban iban)

      it "setAccountIban rejects an IBAN another account owns, leaving the target unchanged" $ \conn -> do
        iban <- testIban "NL91ABNA0417164300"
        _ <- insertAccount conn "Checking" Checking "NL91ABNA0417164300" >>= expectRight
        other <- insertAccount conn "Savings" Checking "" >>= expectRight
        result <- setAccountIban conn other.id (Just iban)
        result `shouldBe` Left (DuplicateIban iban)
        (fmap (.iban) <$> getAccount conn other.id) `shouldReturn` Just Nothing

      it "setAccountIban accepts an account's own current IBAN, and clears it" $ \conn -> do
        iban <- testIban "NL91ABNA0417164300"
        acc <- insertAccount conn "Checking" Checking "NL91ABNA0417164300" >>= expectRight
        setAccountIban conn acc.id (Just iban) `shouldReturn` Right ()
        (fmap (.iban) <$> getAccount conn acc.id) `shouldReturn` Just (Just iban)
        setAccountIban conn acc.id Nothing `shouldReturn` Right ()
        (fmap (.iban) <$> getAccount conn acc.id) `shouldReturn` Just Nothing

    describe "archiveAccountIfClean (AUDIT-22)" $ do
      it "archives an account with no transactions at all" $ \conn -> do
        acc <- insertAccount conn "Empty Account" Checking "" >>= expectRight
        result <- archiveAccountIfClean conn acc.id
        result `shouldBe` Right ()
        maybeArchived <- getAccount conn acc.id
        fmap isArchived maybeArchived `shouldBe` Just True

      it "rejects an account with a non-zero balance, leaving it unarchived" $ \conn -> do
        acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
        _ <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 10000) Nothing >>= expectRight
        result <- archiveAccountIfClean conn acc.id
        result `shouldBe` Left AccountHasNonZeroBalance
        maybeStill <- getAccount conn acc.id
        fmap isArchived maybeStill `shouldBe` Just False

      it "counts a Categorized transaction's split lines toward the balance, not just inflow/transfer rows" $ \conn -> do
        acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
        group <- insertCategoryGroup conn "Groceries" >>= expectRight
        cat <- insertCategory conn group.id "Supermarket" >>= expectRight
        _ <-
          insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared (TransactionLine cat.id (cents (-3000)) :| []) Nothing
            >>= expectRight
        result <- archiveAccountIfClean conn acc.id
        result `shouldBe` Left AccountHasNonZeroBalance

      it "rejects an account with an unreconciled transaction even at a zero balance" $ \conn -> do
        acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
        tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Opening" Uncleared (cents 10000) Nothing >>= expectRight
        _ <- insertInflow conn acc.id (fromGregorian 2026 1 2) "Correction" Uncleared (cents (-10000)) Nothing >>= expectRight
        setTransactionCleared conn tx.id
        reconcileAccount conn acc.id -- reconciles only the first (Cleared) leg
        result <- archiveAccountIfClean conn acc.id
        result `shouldBe` Left AccountHasUnreconciledTransactions
        maybeStill <- getAccount conn acc.id
        fmap isArchived maybeStill `shouldBe` Just False

      it "archives a zero-balance account once every transaction is Reconciled" $ \conn -> do
        acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
        tx1 <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Opening" Uncleared (cents 10000) Nothing >>= expectRight
        tx2 <- insertInflow conn acc.id (fromGregorian 2026 1 2) "Correction" Uncleared (cents (-10000)) Nothing >>= expectRight
        setTransactionCleared conn tx1.id
        setTransactionCleared conn tx2.id
        reconcileAccount conn acc.id
        result <- archiveAccountIfClean conn acc.id
        result `shouldBe` Right ()

testIban :: Text -> IO Iban
testIban = maybe (fail "expected a valid test IBAN") pure . mkIban

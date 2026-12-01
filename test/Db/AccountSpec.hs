module Db.AccountSpec (spec) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Time (fromGregorian)
import Db.Account (archiveAccount, archiveAccountIfClean, getAccount, insertAccount, listAccounts, unarchiveAccount)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Setup (expectRight, withTestDbConn)
import Db.Transaction (insertInflow, insertSpending, reconcileAccount, setTransactionCleared)
import Domain.Account (isArchived)
import Domain.Error (DomainError (AccountHasNonZeroBalance, AccountHasUnreconciledTransactions, EmptyName))
import Domain.Transaction (TransactionLine (TransactionLine))
import Domain.Types (AccountType (Cash, Checking, Tracking), TransactionStatus (Uncleared), cents)
import Test.Hspec

spec :: Spec
spec = around withTestDbConn $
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

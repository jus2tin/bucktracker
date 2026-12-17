module Db.TransactionSpec (spec) where

import Control.Concurrent.Async (concurrently_)
import Control.Exception (bracket, try)
import Control.Monad (forM_, replicateM_, void)
import Data.Either (fromRight)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Text as Text
import Data.Maybe (isJust)
import Data.Time (fromGregorian)
import Database.SQLite.Simple (execute_, open)
import Db.Account (getAccount, insertAccount)
import Db.Account.Internal (archiveAccount)
import Db.Assignment (setAssignment)
import Db.Backup (checkIntegrity, createTimestampedBackup, offlineStepPages, offlineYieldMicros)
import Db.Budget (BudgetHistorySnapshot (..), applyCoverOverspent, loadBudgetHistorySnapshot)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Category.Internal (archiveCategory)
import Db.Error (CorruptDatabaseRow (..))
import Db.Handle (wrapDbConn)
import Db.Import (CommitAction (CommitCategory), CommitRowInput (..), classifyDuplicates, commitImportBatch)
import Db.Pool (closePool, createPool, withConnection)
import Db.Setup (expectRight, withTestDbConn)
import Db.Transaction
  ( AccountStripItem (..)
  , deleteTransaction
  , getTransaction
  , insertInflow
  , insertSpending
  , insertTransfer
  , listTransactionsForAccount
  , listTransactionsInMonth
  , loadAccountsStripSnapshot
  , reconcileAccountIfMatches
  , setTransactionCleared
  , updateInflow
  , updateSpending
  , updateTransfer
  )
import Db.Transaction.Edit (reconcileAccount)
import Db.Transaction.Write (insertTransferWithHashesInTx)
import Domain.Error
  ( DomainError
      ( ArchivedAccount
      , ArchivedCategory
      , CannotModifyReconciledTransaction
      , CategorizedTransactionRequiresOnBudgetAccount
      , MovesOntoArchivedAccount
      , MovesOntoArchivedCategory
      , ReconcileBalanceMismatch
      , TransactionKindMismatch
      , TransferAmountMustBePositive
      , TransferRequiresDistinctAccounts
      , TransferRequiresMatchingBudgetStatus
      , UnknownAccountId
      )
  )
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available, budgetFor)
import Domain.Import (ImportedRow (..))
import Domain.Transaction
  ( Categorization (Categorized, Inflow)
  , Transaction
  , TransactionFields (..)
  , TransactionLine (TransactionLine)
  , transactionAmount
  , unsafeReconstructTransaction
  )
import Domain.Types
  ( AccountId (AccountId)
  , AccountType (Checking, Tracking)
  , ImportHash (ImportHash)
  , TransactionId (TransactionId)
  , TransactionStatus (Cleared, Reconciled, Uncleared)
  , Cents
  , cents
  , mkYearMonth
  , zeroCents
  )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = do
  transactionCrudSpec
  corruptRowSpec
  walConcurrencySpec
  coverOverspentConcurrencySpec

transactionCrudSpec :: Spec
transactionCrudSpec = around withTestDbConn $
  describe "Db.Transaction" $ do
    it "insertInflow round-trips fully (Inflow, no category)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 250000) Nothing >>= expectRight
      tx.categorization `shouldBe` Inflow (cents 250000)
      found <- getTransaction conn tx.id
      found `shouldBe` Just tx

    it "insertSpending with a split round-trips fully, including line order" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat1 <- insertCategory conn group.id "Supermarket" >>= expectRight
      cat2 <- insertCategory conn group.id "Drugstore" >>= expectRight
      let lines' = TransactionLine cat1.id (cents (-3000)) :| [TransactionLine cat2.id (cents (-500))]
      tx <- insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared lines' Nothing >>= expectRight
      tx.categorization `shouldBe` Categorized lines'
      found <- getTransaction conn tx.id
      found `shouldBe` Just tx

    it "insertSpending on a tracking account is rejected, without adding rows" $ \conn -> do
      tracking <- insertAccount conn "Investments" Tracking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let lines' = TransactionLine cat.id (cents (-3000)) :| []
      result <- insertSpending conn tracking.id (fromGregorian 2026 1 5) "Supermarket" Uncleared lines' Nothing
      result `shouldBe` Left CategorizedTransactionRequiresOnBudgetAccount
      existing <- listTransactionsForAccount conn tracking.id
      existing `shouldBe` []

    it "insertTransfer between two on-budget accounts round-trips fully and sums to 0" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      to <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      (legFrom, legTo) <-
        insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared (cents 10000)
          >>= expectRight
      transactionAmount legFrom <> transactionAmount legTo `shouldBe` zeroCents
      foundFrom <- getTransaction conn legFrom.id
      foundTo <- getTransaction conn legTo.id
      foundFrom `shouldBe` Just legFrom
      foundTo `shouldBe` Just legTo

    it "insertTransfer to the same account is rejected, without adding rows" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      result <- insertTransfer conn (acc.id, acc.id) (fromGregorian 2026 1 10) Uncleared (cents 1000)
      result `shouldBe` Left TransferRequiresDistinctAccounts
      existing <- listTransactionsForAccount conn acc.id
      existing `shouldBe` []

    it "insertTransfer between on-budget and tracking is rejected (v0.1 limitation, DECISIONS.md §3/§7)" $ \conn -> do
      onBudget <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tracking <- insertAccount conn "Investments" Tracking "" >>= expectRight
      result <-
        insertTransfer conn (onBudget.id, tracking.id) (fromGregorian 2026 1 10) Uncleared (cents 1000)
      result `shouldBe` Left TransferRequiresMatchingBudgetStatus
      existingOnBudget <- listTransactionsForAccount conn onBudget.id
      existingTracking <- listTransactionsForAccount conn tracking.id
      existingOnBudget `shouldBe` []
      existingTracking `shouldBe` []

    it "listTransactionsInMonth filters correctly at month boundaries" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      _ <- insertInflow conn acc.id (fromGregorian 2026 1 31) "Before" Uncleared (cents 100) Nothing >>= expectRight
      inMonth1 <- insertInflow conn acc.id (fromGregorian 2026 2 1) "Start" Uncleared (cents 200) Nothing >>= expectRight
      inMonth2 <- insertInflow conn acc.id (fromGregorian 2026 2 28) "End" Uncleared (cents 300) Nothing >>= expectRight
      _ <- insertInflow conn acc.id (fromGregorian 2026 3 1) "After" Uncleared (cents 400) Nothing >>= expectRight
      february <- expectRight (mkYearMonth 2026 2)
      results <- listTransactionsInMonth conn february
      map (.id) results `shouldBe` [inMonth1.id, inMonth2.id]

    it "setTransactionCleared toggles Uncleared <-> Cleared, and is a no-op once Reconciled" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing >>= expectRight
      setTransactionCleared conn tx.id
      afterFirstToggle <- getTransaction conn tx.id
      fmap (.status) afterFirstToggle `shouldBe` Just Cleared

      setTransactionCleared conn tx.id
      afterSecondToggle <- getTransaction conn tx.id
      fmap (.status) afterSecondToggle `shouldBe` Just Uncleared

      setTransactionCleared conn tx.id -- back to Cleared ...
      reconcileAccount conn acc.id -- ... and reconciled
      afterReconcile <- getTransaction conn tx.id
      fmap (.status) afterReconcile `shouldBe` Just Reconciled

      setTransactionCleared conn tx.id -- a Reconciled transaction can't be toggled
      afterToggleAttempt <- getTransaction conn tx.id
      fmap (.status) afterToggleAttempt `shouldBe` Just Reconciled

    it "reconcileAccount only touches Cleared transactions on that account" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      otherAcc <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      cleared <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Cleared" Uncleared (cents 100) Nothing >>= expectRight
      stillUncleared <- insertInflow conn acc.id (fromGregorian 2026 1 2) "Still uncleared" Uncleared (cents 200) Nothing >>= expectRight
      otherAccCleared <- insertInflow conn otherAcc.id (fromGregorian 2026 1 3) "Elsewhere" Uncleared (cents 300) Nothing >>= expectRight
      setTransactionCleared conn cleared.id
      setTransactionCleared conn otherAccCleared.id

      reconcileAccount conn acc.id

      reconciledResult <- getTransaction conn cleared.id
      stillUnclearedResult <- getTransaction conn stillUncleared.id
      otherAccResult <- getTransaction conn otherAccCleared.id
      fmap (.status) reconciledResult `shouldBe` Just Reconciled
      fmap (.status) stillUnclearedResult `shouldBe` Just Uncleared
      fmap (.status) otherAccResult `shouldBe` Just Cleared -- untouched: different account

    it "deleteTransaction removes a plain inflow, and is a no-op on an unknown id" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing >>= expectRight
      result <- deleteTransaction conn tx.id
      result `shouldBe` Right ()
      getTransaction conn tx.id >>= (`shouldBe` Nothing)

      noopResult <- deleteTransaction conn tx.id
      noopResult `shouldBe` Right ()

    it "deleteTransaction removes both legs of a transfer" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      to <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      (legFrom, legTo) <-
        insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared (cents 10000)
          >>= expectRight
      result <- deleteTransaction conn legFrom.id
      result `shouldBe` Right ()
      getTransaction conn legFrom.id >>= (`shouldBe` Nothing)
      getTransaction conn legTo.id >>= (`shouldBe` Nothing)

    it "deleteTransaction is blocked on an already-Reconciled transaction" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing >>= expectRight
      setTransactionCleared conn tx.id
      reconcileAccount conn acc.id
      result <- deleteTransaction conn tx.id
      result `shouldBe` Left CannotModifyReconciledTransaction
      afterAttempt <- getTransaction conn tx.id
      fmap (.status) afterAttempt `shouldBe` Just Reconciled

    it "updateInflow replaces the fields in place, preserving status, and leaves nothing stale behind" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      otherAcc <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing >>= expectRight
      setTransactionCleared conn tx.id
      result <-
        updateInflow conn tx.id otherAcc.id (fromGregorian 2026 1 5) "Corrected Salary" (cents 200)
      case result of
        Right (Just (old, edited)) -> do
          old.payee `shouldBe` "Salary"
          edited.accountId `shouldBe` otherAcc.id
          edited.payee `shouldBe` "Corrected Salary"
          edited.categorization `shouldBe` Inflow (cents 200)
          edited.status `shouldBe` Cleared
        _ -> expectationFailure ("expected Right (Just _), got " <> show result)
      -- the old account keeps no trace of it (not even under a reused id —
      -- SQLite's rowid allocator can reuse a deleted row's id, so "the old
      -- id resolves to Nothing" isn't a safe assertion here)
      listTransactionsForAccount conn acc.id >>= (`shouldBe` [])

    it "updateInflow is blocked on an already-Reconciled transaction, without changing it" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing >>= expectRight
      setTransactionCleared conn tx.id
      reconcileAccount conn acc.id
      result <- updateInflow conn tx.id acc.id (fromGregorian 2026 1 1) "Changed" (cents 999)
      result `shouldBe` Left CannotModifyReconciledTransaction
      afterAttempt <- getTransaction conn tx.id
      fmap (.payee) afterAttempt `shouldBe` Just "Salary"

    it "updateSpending replaces the split lines in place" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat1 <- insertCategory conn group.id "Supermarket" >>= expectRight
      cat2 <- insertCategory conn group.id "Drugstore" >>= expectRight
      let original = TransactionLine cat1.id (cents (-3000)) :| []
      tx <- insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared original Nothing >>= expectRight
      let edited' = TransactionLine cat1.id (cents (-1000)) :| [TransactionLine cat2.id (cents (-500))]
      result <- updateSpending conn tx.id acc.id (fromGregorian 2026 1 6) "Corrected" edited'
      case result of
        Right (Just (old, edited)) -> do
          old.categorization `shouldBe` Categorized original
          edited.categorization `shouldBe` Categorized edited'
        _ -> expectationFailure ("expected Right (Just _), got " <> show result)
      -- exactly one transaction on the account now, with the edited lines
      -- (not the original lines still sitting there alongside it)
      remaining <- listTransactionsForAccount conn acc.id
      map (.categorization) remaining `shouldBe` [Categorized edited']

    it "updateSpending onto a tracking account is rejected, without changing the original" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tracking <- insertAccount conn "Investments" Tracking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let lines' = TransactionLine cat.id (cents (-3000)) :| []
      tx <- insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared lines' Nothing >>= expectRight
      result <- updateSpending conn tx.id tracking.id (fromGregorian 2026 1 5) "Supermarket" lines'
      result `shouldBe` Left CategorizedTransactionRequiresOnBudgetAccount
      afterAttempt <- getTransaction conn tx.id
      fmap (.categorization) afterAttempt `shouldBe` Just (Categorized lines')

    it "updateTransfer replaces both legs, accounts, and amount together" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      to <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      other <- insertAccount conn "Cash" Checking "" >>= expectRight
      (legFrom, _legTo) <-
        insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared (cents 10000)
          >>= expectRight
      result <- updateTransfer conn legFrom.id (from.id, other.id) (fromGregorian 2026 1 11) (cents 5000)
      case result of
        Right (Just (editedFrom, editedTo)) -> do
          editedFrom.accountId `shouldBe` from.id
          editedTo.accountId `shouldBe` other.id
          transactionAmount editedFrom <> transactionAmount editedTo `shouldBe` zeroCents
          transactionAmount editedFrom `shouldBe` cents (-5000)
        _ -> expectationFailure ("expected Right (Just _), got " <> show result)
      -- the original "to" account (Savings) keeps no trace of the old leg
      listTransactionsForAccount conn to.id >>= (`shouldBe` [])

    it "deleteTransaction/updateTransfer are blocked when the *other* leg is Reconciled, even though this leg isn't (AUDIT-02)" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      to <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      (legFrom, legTo) <-
        insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared (cents 10000)
          >>= expectRight
      -- only the "from" leg's account gets reconciled
      setTransactionCleared conn legFrom.id
      reconcileAccount conn from.id

      deleteResult <- deleteTransaction conn legTo.id
      deleteResult `shouldBe` Left CannotModifyReconciledTransaction
      getTransaction conn legFrom.id >>= (`shouldBe` Just (withStatus Reconciled legFrom))
      getTransaction conn legTo.id >>= (`shouldBe` Just legTo)

      updateResult <- updateTransfer conn legTo.id (from.id, to.id) (fromGregorian 2026 1 11) (cents 5000)
      updateResult `shouldBe` Left CannotModifyReconciledTransaction
      getTransaction conn legFrom.id >>= (`shouldBe` Just (withStatus Reconciled legFrom))
      getTransaction conn legTo.id >>= (`shouldBe` Just legTo)

    it "updateTransfer preserves each leg's own independent status instead of clobbering one with the other's (AUDIT-02)" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      to <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      (legFrom, _legTo) <-
        insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared (cents 10000)
          >>= expectRight
      setTransactionCleared conn legFrom.id -- "from" leg becomes Cleared; "to" leg stays Uncleared

      result <- updateTransfer conn legFrom.id (from.id, to.id) (fromGregorian 2026 1 15) (cents 7500)
      case result of
        Right (Just (editedFrom, editedTo)) -> do
          editedFrom.status `shouldBe` Cleared
          editedTo.status `shouldBe` Uncleared
        _ -> expectationFailure ("expected Right (Just _), got " <> show result)

    it "updateInflow preserves the import hash on a same-account edit, and drops it on a different-account one (AUDIT-03.1)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      otherAcc <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) (Just (ImportHash "bank-row-1")) >>= expectRight

      sameAccountResult <- updateInflow conn tx.id acc.id (fromGregorian 2026 1 2) "Corrected" (cents 150)
      case sameAccountResult of
        Right (Just (_old, edited)) -> edited.importHash `shouldBe` Just (ImportHash "bank-row-1")
        _ -> expectationFailure ("expected Right (Just _), got " <> show sameAccountResult)

      tx2 <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) (Just (ImportHash "bank-row-2")) >>= expectRight
      movedAccountResult <- updateInflow conn tx2.id otherAcc.id (fromGregorian 2026 1 1) "Salary" (cents 100)
      case movedAccountResult of
        Right (Just (_old, edited)) -> edited.importHash `shouldBe` Nothing
        _ -> expectationFailure ("expected Right (Just _), got " <> show movedAccountResult)

    it "updateSpending preserves the import hash on a same-account edit (AUDIT-03.1)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let lines' = TransactionLine cat.id (cents (-3000)) :| []
      tx <-
        insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared lines' (Just (ImportHash "bank-row-3"))
          >>= expectRight
      result <- updateSpending conn tx.id acc.id (fromGregorian 2026 1 6) "Corrected" lines'
      case result of
        Right (Just (_old, edited)) -> edited.importHash `shouldBe` Just (ImportHash "bank-row-3")
        _ -> expectationFailure ("expected Right (Just _), got " <> show result)

    it "updateInflow rejects a target id that's actually a different kind of transaction, without changing it (AUDIT-03.2)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let lines' = TransactionLine cat.id (cents (-3000)) :| []
      tx <- insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared lines' Nothing >>= expectRight
      result <- updateInflow conn tx.id acc.id (fromGregorian 2026 1 5) "Hijacked" (cents 100)
      result `shouldBe` Left TransactionKindMismatch
      afterAttempt <- getTransaction conn tx.id
      fmap (.categorization) afterAttempt `shouldBe` Just (Categorized lines')

    it "updateSpending rejects a target id that's actually an inflow, without changing it (AUDIT-03.2)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing >>= expectRight
      let lines' = TransactionLine cat.id (cents (-3000)) :| []
      result <- updateSpending conn tx.id acc.id (fromGregorian 2026 1 5) "Hijacked" lines'
      result `shouldBe` Left TransactionKindMismatch
      afterAttempt <- getTransaction conn tx.id
      fmap (.categorization) afterAttempt `shouldBe` Just (Inflow (cents 100))

    it "updateTransfer rejects a target id that's actually a plain inflow, without changing it (AUDIT-03.2)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      otherAcc <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing >>= expectRight
      result <- updateTransfer conn tx.id (acc.id, otherAcc.id) (fromGregorian 2026 1 1) (cents 100)
      result `shouldBe` Left TransactionKindMismatch
      afterAttempt <- getTransaction conn tx.id
      fmap (.categorization) afterAttempt `shouldBe` Just (Inflow (cents 100))

    it "insertTransfer rejects a zero or negative amount, without adding rows (AUDIT-08)" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      to <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      zeroResult <- insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared zeroCents
      zeroResult `shouldBe` Left TransferAmountMustBePositive
      negativeResult <- insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared (cents (-500))
      negativeResult `shouldBe` Left TransferAmountMustBePositive
      listTransactionsForAccount conn from.id >>= (`shouldBe` [])

    it "updateTransfer rejects a zero or negative amount, without changing the original (AUDIT-08)" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      to <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      (legFrom, _legTo) <-
        insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared (cents 10000)
          >>= expectRight
      result <- updateTransfer conn legFrom.id (from.id, to.id) (fromGregorian 2026 1 11) zeroCents
      result `shouldBe` Left TransferAmountMustBePositive
      getTransaction conn legFrom.id >>= (`shouldBe` Just legFrom)

    it "insertSpending on an unknown account id returns Left (UnknownAccountId _) instead of throwing a 500 (AUDIT-22)" $ \conn -> do
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let lines' = TransactionLine cat.id (cents (-3000)) :| []
          ghostAccount = AccountId 999999
      result <- insertSpending conn ghostAccount (fromGregorian 2026 1 5) "Supermarket" Uncleared lines' Nothing
      result `shouldBe` Left (UnknownAccountId (AccountId 999999))
      existing <- listTransactionsForAccount conn ghostAccount
      existing `shouldBe` []

    it "insertTransfer onto an unknown account id returns Left (UnknownAccountId _), without adding rows (AUDIT-22)" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      let ghostAccount = AccountId 999999
      result <- insertTransfer conn (from.id, ghostAccount) (fromGregorian 2026 1 10) Uncleared (cents 1000)
      result `shouldBe` Left (UnknownAccountId (AccountId 999999))
      existing <- listTransactionsForAccount conn from.id
      existing `shouldBe` []

    it "insertTransfer onto an already-archived account is rejected, without adding rows (AUDIT-22)" $ \conn -> do
      from <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      to <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      archiveAccount conn to.id
      result <- insertTransfer conn (from.id, to.id) (fromGregorian 2026 1 10) Uncleared (cents 1000)
      result `shouldBe` Left ArchivedAccount
      existing <- listTransactionsForAccount conn from.id
      existing `shouldBe` []

    it "insertInflow on an unknown account id returns Left (UnknownAccountId _) instead of throwing, without adding rows (AUDIT-22)" $ \conn -> do
      let ghostAccount = AccountId 999999
      result <- insertInflow conn ghostAccount (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing
      result `shouldBe` Left (UnknownAccountId (AccountId 999999))
      existing <- listTransactionsForAccount conn ghostAccount
      existing `shouldBe` []

    it "insertInflow onto an already-archived account is rejected, without adding rows (AUDIT-22)" $ \conn -> do
      acc <- insertAccount conn "Old Account" Checking "" >>= expectRight
      archiveAccount conn acc.id
      result <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing
      result `shouldBe` Left ArchivedAccount
      existing <- listTransactionsForAccount conn acc.id
      existing `shouldBe` []

    it "updateInflow rejects moving onto a different, newly-archived account, leaving the original row intact (AUDIT-22)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      archived <- insertAccount conn "Old Account" Checking "" >>= expectRight
      archiveAccount conn archived.id
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100) Nothing >>= expectRight
      result <- updateInflow conn tx.id archived.id (fromGregorian 2026 1 2) "Moved" (cents 100)
      result `shouldBe` Left MovesOntoArchivedAccount
      afterAttempt <- getTransaction conn tx.id
      afterAttempt `shouldBe` Just tx
      onArchived <- listTransactionsForAccount conn archived.id
      onArchived `shouldBe` []

    it "insertSpending rejects a line naming an already-archived category, without adding rows (AUDIT-22)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      archiveCategory conn cat.id
      let lines' = TransactionLine cat.id (cents (-3000)) :| []
      result <- insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared lines' Nothing
      result `shouldBe` Left ArchivedCategory
      existing <- listTransactionsForAccount conn acc.id
      existing `shouldBe` []

    it "updateSpending rejects moving a line onto a different, newly-archived category, but may keep an existing archived one (AUDIT-22/AUDIT-03.3)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      kept <- insertCategory conn group.id "Supermarket" >>= expectRight
      freshlyArchived <- insertCategory conn group.id "Drugstore" >>= expectRight
      let originalLines = TransactionLine kept.id (cents (-3000)) :| []
      tx <- insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared originalLines Nothing >>= expectRight
      archiveCategory conn kept.id
      archiveCategory conn freshlyArchived.id
      -- keeping the already-archived "kept" category in place still
      -- succeeds (AUDIT-03.3) ...
      keptResult <- updateSpending conn tx.id acc.id (fromGregorian 2026 1 6) "Still here" originalLines
      newTx <- case keptResult of
        Right (Just (_old, tx')) -> pure tx'
        other -> expectationFailure ("expected a successful edit keeping the archived category, got " <> show other) >> error "unreachable"
      getTransaction conn newTx.id >>= (`shouldBe` Just newTx)
      -- ... but moving onto "freshlyArchived" instead, a *different*
      -- archived category never on this transaction before, is rejected.
      let movedLines = TransactionLine freshlyArchived.id (cents (-3000)) :| []
      movedResult <- updateSpending conn newTx.id acc.id (fromGregorian 2026 1 7) "Moved" movedLines
      movedResult `shouldBe` Left MovesOntoArchivedCategory

    it "insertTransferWithHashesInTx (bypassing the public wrapper's own guards) still rejects a same-account or non-positive-amount transfer (AUDIT-22)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      other <- insertAccount conn "Savings Account" Checking "" >>= expectRight
      sameAccountResult <- insertTransferWithHashesInTx conn (acc.id, acc.id) (fromGregorian 2026 1 10) Uncleared (cents 1000) (Nothing, Nothing)
      sameAccountResult `shouldBe` Left TransferRequiresDistinctAccounts
      nonPositiveResult <- insertTransferWithHashesInTx conn (acc.id, other.id) (fromGregorian 2026 1 10) Uncleared zeroCents (Nothing, Nothing)
      nonPositiveResult `shouldBe` Left TransferAmountMustBePositive
      existing <- listTransactionsForAccount conn acc.id
      existing `shouldBe` []

    it "updateSpending rejects moving onto a different, newly-archived account, leaving the original row intact (AUDIT-22: a Left from the precheck rolls back withReplaceable's delete)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      archived <- insertAccount conn "Old Account" Checking "" >>= expectRight
      archiveAccount conn archived.id
      group <- insertCategoryGroup conn "Groceries" >>= expectRight
      cat <- insertCategory conn group.id "Supermarket" >>= expectRight
      let lines' = TransactionLine cat.id (cents (-3000)) :| []
      tx <- insertSpending conn acc.id (fromGregorian 2026 1 5) "Supermarket" Uncleared lines' Nothing >>= expectRight
      result <- updateSpending conn tx.id archived.id (fromGregorian 2026 1 6) "Moved" lines'
      result `shouldBe` Left MovesOntoArchivedAccount
      -- the original row is still exactly there, not deleted out from
      -- under a rolled-back replacement (the bug AUDIT-22 fixes:
      -- withReplaceable used to commit deleteRowsFor even when
      -- replaceWith/precheck returned a Left).
      afterAttempt <- getTransaction conn tx.id
      afterAttempt `shouldBe` Just tx
      onArchived <- listTransactionsForAccount conn archived.id
      onArchived `shouldBe` []

    it "reconcileAccountIfMatches reconciles atomically when the cleared balance matches (AUDIT-05)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 10000) Nothing >>= expectRight
      setTransactionCleared conn tx.id
      result <- reconcileAccountIfMatches conn acc.id (cents 10000)
      result `shouldBe` Right ()
      afterAttempt <- getTransaction conn tx.id
      fmap (.status) afterAttempt `shouldBe` Just Reconciled

    it "reconcileAccountIfMatches changes nothing and reports the actual balance on a mismatch (AUDIT-05)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 10000) Nothing >>= expectRight
      setTransactionCleared conn tx.id
      result <- reconcileAccountIfMatches conn acc.id (cents 9999)
      result `shouldBe` Left (ReconcileBalanceMismatch (cents 10000) (cents 9999))
      afterAttempt <- getTransaction conn tx.id
      fmap (.status) afterAttempt `shouldBe` Just Cleared

    it "reconcileAccountIfMatches stamps accounts.last_reconciled_at on a match (Track UX Step UX-1)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 10000) Nothing >>= expectRight
      setTransactionCleared conn tx.id
      beforeReconcile <- getAccount conn acc.id
      fmap (.lastReconciledAt) beforeReconcile `shouldBe` Just Nothing
      result <- reconcileAccountIfMatches conn acc.id (cents 10000)
      result `shouldBe` Right ()
      afterReconcile <- getAccount conn acc.id
      fmap (isJust . (.lastReconciledAt)) afterReconcile `shouldBe` Just True

    it "reconcileAccountIfMatches leaves accounts.last_reconciled_at untouched on a mismatch (Track UX Step UX-1)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      tx <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 10000) Nothing >>= expectRight
      setTransactionCleared conn tx.id
      result <- reconcileAccountIfMatches conn acc.id (cents 9999)
      result `shouldBe` Left (ReconcileBalanceMismatch (cents 10000) (cents 9999))
      afterAttempt <- getAccount conn acc.id
      fmap (.lastReconciledAt) afterAttempt `shouldBe` Just Nothing

    it "reconcileAccountIfMatches reports UnknownAccountId for an id with no account row at all (AUDIT-39)" $ \conn -> do
      result <- reconcileAccountIfMatches conn (AccountId 999999) (cents 10000)
      result `shouldBe` Left (UnknownAccountId (AccountId 999999))

    it "reconcileAccountIfMatches rejects an archived account (AUDIT-45)" $ \conn -> do
      acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
      archiveAccount conn acc.id
      result <- reconcileAccountIfMatches conn acc.id (cents 10000)
      result `shouldBe` Left ArchivedAccount

    describe "loadAccountsStripSnapshot (Track UX Step UX-1)" $ do
      it "reports balance, clearedBalance and unclearedCount for one account" $ \conn -> do
        acc <- insertAccount conn "Checking Account" Checking "" >>= expectRight
        _ <- insertInflow conn acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 10000) Nothing >>= expectRight
        tx2 <- insertInflow conn acc.id (fromGregorian 2026 1 2) "Bonus" Uncleared (cents 5000) Nothing >>= expectRight
        setTransactionCleared conn tx2.id
        items <- loadAccountsStripSnapshot conn
        case items of
          [item] -> do
            item.balance `shouldBe` cents 15000
            item.clearedBalance `shouldBe` cents 5000
            item.unclearedCount `shouldBe` 1
          _ -> expectationFailure "expected exactly one account in the strip"

      it "orders active on-budget before active tracking before non-zero archived, excluding zero-balance archived" $ \conn -> do
        checkingAcc <- insertAccount conn "Checking" Checking "" >>= expectRight
        trackingAcc <- insertAccount conn "Brokerage" Tracking "" >>= expectRight
        archivedEmpty <- insertAccount conn "Old Empty" Checking "" >>= expectRight
        archivedNonZero <- insertAccount conn "Old With Balance" Checking "" >>= expectRight
        _ <- insertInflow conn archivedNonZero.id (fromGregorian 2026 1 1) "Leftover" Uncleared (cents 500) Nothing >>= expectRight
        archiveAccount conn archivedEmpty.id
        archiveAccount conn archivedNonZero.id
        items <- loadAccountsStripSnapshot conn
        map ((.id) . (.account)) items `shouldBe` [checkingAcc.id, trackingAcc.id, archivedNonZero.id]

-- | Db.Error.CorruptDatabaseRow (Track B §4.1.3, AUDIT-45): the
-- migrations' own CHECK constraint on transactions.kind makes an
-- unknown kind value unreachable through the real schema, so this
-- builds its own ad-hoc, constraint-free "transactions" table to
-- simulate exactly that — e.g. a future migration relaxing the CHECK,
-- or a maintenance script writing a bad row directly.
corruptRowSpec :: Spec
corruptRowSpec =
  describe "rowToTransaction (unknown transactions.kind)" $
    it "throws CorruptDatabaseRow { table = \"transactions\" } instead of silently treating it as categorized (AUDIT-45-F3)" $ do
      conn <- open ":memory:"
      execute_
        conn
        "CREATE TABLE transactions \
        \(id INTEGER PRIMARY KEY, account_id INTEGER NOT NULL, date TEXT NOT NULL, payee TEXT NOT NULL, \
        \status TEXT NOT NULL, kind TEXT NOT NULL, amount INTEGER, transfer_id INTEGER, \
        \counterpart_account_id INTEGER, import_hash TEXT)"
      execute_
        conn
        "INSERT INTO transactions (id, account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
        \VALUES (1, 1, '2026-01-01', 'Bogus', 'uncleared', 'bogus-kind', NULL, NULL, NULL, NULL)"
      result <- try (getTransaction (wrapDbConn conn) (TransactionId 1)) :: IO (Either CorruptDatabaseRow (Maybe Transaction))
      result `shouldSatisfy` isLeftCorruptRowOn "transactions"

isLeftCorruptRowOn :: Text.Text -> Either CorruptDatabaseRow (Maybe Transaction) -> Bool
isLeftCorruptRowOn expectedTable (Left err) = err.table == expectedTable
isLeftCorruptRowOn _ (Right _) = False

-- | Replaces a 'Transaction''s status, keeping every other field — used
-- to build the expected value of an already-reconciled leg for
-- equality assertions (the raw constructor and its fields are hidden,
-- so this goes through 'unsafeReconstructTransaction' rather than
-- record-update syntax).
withStatus :: TransactionStatus -> Transaction -> Transaction
withStatus status tx =
  unsafeReconstructTransaction
    TransactionFields
      { id = tx.id
      , accountId = tx.accountId
      , date = tx.date
      , payee = tx.payee
      , status = status
      , categorization = tx.categorization
      , importHash = tx.importHash
      }

-- | AUDIT-33: a real, file-backed, WAL-mode pooled database (unlike
-- every other test above, which uses a fresh @:memory:@ connection via
-- 'withTestDb') with four independent writers running genuinely
-- concurrently via 'concurrently_' — 'updateSpending' editing one
-- transaction repeatedly, 'reconcileAccountIfMatches' probing a
-- different account, 'commitImportBatch' writing a fresh batch into a
-- third account, and 'createTimestampedBackup' snapshotting the whole
-- database — none of which share a row with each other, so this
-- exercises SQLite's single-writer serialization under
-- @busy_timeout@/WAL contention (no deadlock, no corruption), not a
-- logical conflict between two writers of the same data. A clean
-- @PRAGMA integrity_check@ afterward is the actual assertion: a torn
-- write or a missed @busy_timeout@ retry would show up there even if
-- every individual call above happened to return successfully.
walConcurrencySpec :: Spec
walConcurrencySpec =
  describe "WAL concurrency (AUDIT-33)" $
    it "runs concurrent updateSpending/reconcileAccountIfMatches/commitImportBatch/createTimestampedBackup without corrupting or deadlocking" $
      withSystemTempDirectory "bucktracker-wal-concurrency-test" $ \dir ->
        bracket (createPool (dir </> "test.db") Nothing) closePool $ \pool -> do
          (editAcc, reconcileAcc, importAcc, cat) <- withConnection pool $ \conn -> do
            let dc = wrapDbConn conn
            acc1 <- insertAccount dc "Edit Target" Checking "" >>= expectRight
            acc2 <- insertAccount dc "Reconcile Target" Checking "" >>= expectRight
            acc3 <- insertAccount dc "Import Target" Checking "" >>= expectRight
            grp <- insertCategoryGroup dc "Everyday" >>= expectRight
            category <- insertCategory dc grp.id "Groceries" >>= expectRight
            pure (acc1, acc2, acc3, category)

          seedTx <-
            withConnection pool (\conn ->
              insertSpending (wrapDbConn conn) editAcc.id (fromGregorian 2026 1 1) "Seed"
                Uncleared (TransactionLine cat.id (cents (-1000)) :| []) Nothing)
              >>= expectRight

          let editLoop tx 0 = pure tx
              editLoop tx n = do
                updated <-
                  withConnection pool (\conn ->
                    updateSpending (wrapDbConn conn) tx.id editAcc.id (fromGregorian 2026 1 2) "Edited"
                      (TransactionLine cat.id (cents (negate (1000 + fromIntegral n * 10))) :| []))
                    >>= expectRight
                case updated of
                  Just (_old, tx') -> editLoop tx' (n - 1 :: Int)
                  Nothing  -> pure tx

              reconcileLoop :: Int -> IO ()
              reconcileLoop n = replicateM_ n $
                withConnection pool $ \conn ->
                  void (reconcileAccountIfMatches (wrapDbConn conn) reconcileAcc.id (cents (fromIntegral n * 777)))

              backupLoop :: Int -> IO ()
              backupLoop n = replicateM_ n $
                withConnection pool $ \conn ->
                  void (createTimestampedBackup (wrapDbConn conn) offlineStepPages offlineYieldMicros (dir </> "test.db") "concurrency-test" 5)

          let commitOneRow :: Int -> CommitRowInput
              commitOneRow n =
                CommitRowInput
                  { criDay = fromGregorian 2026 1 (1 + (n `mod` 27))
                  , criAmount = cents (negate (500 + fromIntegral n * 5))
                  , criPayee = "Imported " <> Text.pack (show n)
                  , criHash = ImportHash ("concurrency-" <> Text.pack (show n))
                  , criAction = CommitCategory cat.id
                  , criSaveRule = False
                  }
              commitLoop :: Int -> IO ()
              commitLoop n = forM_ [1 .. n] $ \i ->
                withConnection pool (\conn -> commitImportBatch (wrapDbConn conn) importAcc.id [commitOneRow i]) >>= expectRight

              -- 'Db.Import.classifyDuplicates' probing @importAcc@
              -- itself while 'commitLoop' concurrently writes new rows
              -- into that very account (MOD-2): this is exactly the
              -- 'Db.Transaction.listTransactionsForAccountTx' race its
              -- own shared 'Db.Tx.ReadTx' snapshot exists to close — a
              -- transaction (and its lines) read mid-write by a
              -- *different* connection must never surface as a
              -- 'Db.Error.CorruptDatabaseRow'. Running clean to
              -- completion (no exception out of 'concurrently_') is
              -- itself the assertion; the final 'checkIntegrity' below
              -- additionally covers a torn read\/write underneath it.
              classifyLoop :: Int -> IO ()
              classifyLoop n = replicateM_ n $
                withConnection pool $ \conn ->
                  void
                    ( classifyDuplicates
                        (wrapDbConn conn)
                        importAcc.id
                        [ ImportedRow
                            { bookingDate = fromGregorian 2026 1 15
                            , valueDate = fromGregorian 2026 1 15
                            , amount = cents (-340)
                            , suggestedPayee = "Probe"
                            , counterpartyIban = Nothing
                            , remittance = "Probe remittance"
                            , bankTxCode = Nothing
                            , importHash = ImportHash "wal-contention-probe"
                            }
                        ]
                    )

          concurrently_
            (concurrently_ (void (editLoop seedTx 10)) (reconcileLoop 10))
            (concurrently_ (concurrently_ (commitLoop 10) (classifyLoop 10)) (backupLoop 5))

          integrityResult <- withConnection pool (checkIntegrity . wrapDbConn)
          integrityResult `shouldBe` Right ()

          finalRows <- withConnection pool (\conn -> listTransactionsForAccount (wrapDbConn conn) importAcc.id)
          length finalRows `shouldBe` 10

-- | AUDIT-39: 'Db.Budget.applyCoverOverspent' runs its own read
-- ("which categories are overspent, how much Ready to Assign is
-- there") and write (the raised assignments) inside one
-- 'Db.Tx.withWriteTxE', closing the TOCTOU race the old @\/budget@
-- handler had across two separate pool checkouts. Ten concurrent
-- callers covering the *same* overspent category in the *same* month,
-- racing against an unrelated 'setAssignment' write to a different
-- category (real WAL contention, not a logical conflict), must never
-- corrupt the database or double-cover: once any one call tops
-- "Groceries" up to a zero balance, every later call finds nothing
-- left to cover and is a no-op, so the final balance is exactly zero,
-- never negative (undercovered) or positive (overcovered by a stale,
-- concurrently-read snapshot).
coverOverspentConcurrencySpec :: Spec
coverOverspentConcurrencySpec =
  describe "WAL concurrency (AUDIT-39)" $
    it "runs concurrent applyCoverOverspent calls on the same overspent category without corrupting or double-covering" $
      withSystemTempDirectory "bucktracker-cover-overspent-concurrency-test" $ \dir ->
        bracket (createPool (dir </> "test.db") Nothing) closePool $ \pool -> do
          let ym = fromRight (error "mkYearMonth 2026 1 is always valid") (mkYearMonth 2026 1)

          (acc, overspentCat, otherCat) <- withConnection pool $ \conn -> do
            let dc = wrapDbConn conn
            account <- insertAccount dc "Checking" Checking "" >>= expectRight
            grp <- insertCategoryGroup dc "Everyday" >>= expectRight
            groceries <- insertCategory dc grp.id "Groceries" >>= expectRight
            funMoney <- insertCategory dc grp.id "Fun Money" >>= expectRight
            pure (account, groceries, funMoney)

          -- Ready to Assign gets a large uncategorized inflow; "Groceries"
          -- ends up overspent by 4000 (assigned 1000, spent 5000).
          withConnection pool $ \conn -> do
            let dc = wrapDbConn conn
            _ <- insertInflow dc acc.id (fromGregorian 2026 1 1) "Salary" Uncleared (cents 100000) Nothing >>= expectRight
            setAssignment dc overspentCat.id ym (cents 1000)
            _ <-
              insertSpending
                dc
                acc.id
                (fromGregorian 2026 1 2)
                "Supermarket"
                Uncleared
                (TransactionLine overspentCat.id (cents (-5000)) :| [])
                Nothing
                >>= expectRight
            pure ()

          let coverLoop :: Int -> IO ()
              coverLoop n = replicateM_ n $
                withConnection pool $ \conn -> void (applyCoverOverspent (wrapDbConn conn) ym)

              otherAssignLoop :: Int -> IO ()
              otherAssignLoop n = forM_ [1 .. n] $ \i ->
                withConnection pool $ \conn -> setAssignment (wrapDbConn conn) otherCat.id ym (cents (fromIntegral i * 100))

          concurrently_ (coverLoop 10) (otherAssignLoop 10)

          integrityResult <- withConnection pool (checkIntegrity . wrapDbConn)
          integrityResult `shouldBe` Right ()

          finalAvailable <- withConnection pool $ \conn -> do
            snapshot <- loadBudgetHistorySnapshot (wrapDbConn conn) ym :: IO BudgetHistorySnapshot
            let mb = budgetFor ym snapshot.budgets :: MonthlyBudget
            pure (maybe zeroCents available (find ((== overspentCat.id) . (.categoryId)) mb.categoryMonths) :: Cents)
          finalAvailable `shouldBe` zeroCents

          finalOtherAssigned <- withConnection pool $ \conn -> do
            snapshot <- loadBudgetHistorySnapshot (wrapDbConn conn) ym :: IO BudgetHistorySnapshot
            let mb = budgetFor ym snapshot.budgets :: MonthlyBudget
                cm = find ((== otherCat.id) . (.categoryId)) mb.categoryMonths :: Maybe CategoryMonth
            pure (fmap (.assigned) cm)
          finalOtherAssigned `shouldBe` Just (cents 1000)

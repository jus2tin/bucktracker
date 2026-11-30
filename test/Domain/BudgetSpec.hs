module Domain.BudgetSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time (fromGregorian)
import Domain.Account (mkAccount)
import Domain.Budget
import Domain.Category (mkCategory)
import Domain.Gen
import Domain.Transaction (Transaction, TransactionLine (..), mkSpendingTransaction, transactionAmount, unsafeReconstructTransaction)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "rolloverCategoryMonth (invariant 4: conservation of money at the month rollover)" $ do
    it "never loses or creates money: carry <> rtaAdjustment == available" $
      property $ \cm ->
        let r = rolloverCategoryMonth cm
        in rolloverCarry r <> rolloverRtaAdjustment r == available cm

    it "carry is never negative" $
      property $ \cm -> rolloverCarry (rolloverCategoryMonth cm) >= zeroCents

    it "the Ready to Assign adjustment is never positive" $
      property $ \cm -> rolloverRtaAdjustment (rolloverCategoryMonth cm) <= zeroCents

    it "a non-negative balance carries forward unchanged, with no RTA impact" $
      property $ \cm ->
        available cm >= zeroCents ==>
          rolloverCategoryMonth cm === Rollover (available cm) zeroCents

    it "a negative balance resets to 0 and the whole shortfall goes to Ready to Assign" $
      property $ \cm ->
        available cm < zeroCents ==>
          rolloverCategoryMonth cm === Rollover zeroCents (available cm)

  describe "accountBalance" $
    it "a transaction only ever affects the balance of its own account" $
      property $ \tx otherAcc ->
        otherAcc /= tx.accountId ==>
          accountBalance tx.accountId [tx] == transactionAmount tx
            && accountBalance otherAcc [tx] == zeroCents

  describe "clearedBalance (reconciliation: only cleared/reconciled activity counts)" $ do
    it "equals accountBalance restricted to non-Uncleared transactions" $
      property $ \aid txs ->
        clearedBalance aid txs == accountBalance aid (filter ((/= Uncleared) . (.status)) txs)

    it "ignores an Uncleared transaction entirely" $
      property $ \aid (tx :: Transaction) ->
        let tx' = unsafeReconstructTransaction tx.id aid tx.date tx.payee Uncleared tx.categorization tx.importHash
        in clearedBalance aid [tx'] == zeroCents

  describe "budgetBalancesAccounts (invariant 1: the ledger balances)" $
    it "on-budget account balances == category balances + Ready to Assign" $
      forAll genWorld $ \w ->
        let categoryMonths =
              [ buildCategoryMonth (wAccounts w) c.id (wMonth w) zeroCents (wAssignments w) (wTransactions w)
              | c <- wCategories w
              ]
            rta = readyToAssign zeroCents (wAccounts w) (wMonth w) (wAssignments w) (wTransactions w)
        in budgetBalancesAccounts (wAccounts w) categoryMonths rta (wTransactions w)

  describe "categoryActivity (explicit cross-month boundary and sign-mixing cases)" $ do
    it "counts a transaction on the last day of a month in that month, and one on the 1st in the next, never both" $
      case (mkAccount (AccountId 1) "Checking" Checking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries") of
        (Right acc, Right cat) ->
          case (mkYearMonth 2026 11, mkYearMonth 2026 12) of
            (Right november, Right december) ->
              let line amt = TransactionLine cat.id amt :| []
                  txNov = mkSpendingTransaction (TransactionId 1) acc.id
                            (fromGregorian 2026 11 30) "Albert Heijn" Cleared (line (cents (-1000))) Nothing
                  txDec = mkSpendingTransaction (TransactionId 2) acc.id
                            (fromGregorian 2026 12 1) "Albert Heijn" Cleared (line (cents (-500))) Nothing
                  txs = [txNov, txDec]
              in do
                   categoryActivity [acc] cat.id november txs `shouldBe` cents (-1000)
                   categoryActivity [acc] cat.id december txs `shouldBe` cents (-500)
            _ -> expectationFailure "mkYearMonth should succeed for a valid year/month"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "nets a negative expense line against a positive refund line in the same category and month" $
      case (mkAccount (AccountId 1) "Checking" Checking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              let linesNE = TransactionLine cat.id (cents (-2000)) :| [TransactionLine cat.id (cents 500)]
                  tx = mkSpendingTransaction (TransactionId 1) acc.id
                         (fromGregorian 2026 11 15) "Store" Cleared linesNE Nothing
              in categoryActivity [acc] cat.id november [tx] `shouldBe` cents (-1500)
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

  describe "nextCarriedIn / rolloverCategoryMonth across a calendar-year boundary (December -> January)" $ do
    it "carries a positive December balance forward into January of the next year" $
      case (mkYearMonth 2026 12, mkYearMonth 2027 1) of
        (Right december, Right january) ->
          let decCm = CategoryMonth (CategoryId 1) december (cents 5000) (cents (-2000)) zeroCents
              janCarriedIn = nextCarriedIn decCm
              janCm = CategoryMonth (CategoryId 1) january (cents 2000) zeroCents janCarriedIn
          in do
               janCarriedIn `shouldBe` cents 3000
               available janCm `shouldBe` cents 5000
        _ -> expectationFailure "mkYearMonth should succeed for a valid year/month"

    it "resets an overspent December balance to zero going into January, deducting the shortfall from Ready to Assign instead" $
      case mkYearMonth 2026 12 of
        Right december ->
          let decCm = CategoryMonth (CategoryId 1) december (cents 1000) (cents (-1500)) zeroCents
              r = rolloverCategoryMonth decCm
          in do
               nextCarriedIn decCm `shouldBe` zeroCents
               rolloverRtaAdjustment r `shouldBe` cents (-500)
        Left _ -> expectationFailure "mkYearMonth 2026 12 should succeed"

  describe "rolloverMonths (multi-month regression for invariant 1, DECISIONS.md §8 H-5)" $
    it "balances at every month in the sequence, not just the first" $
      forAll genMultiMonthWorld $ \w ->
        let categoryIds = map (.id) (mmwCategories w)
            monthlyBudgets =
              rolloverMonths (mmwAccounts w) categoryIds (mmwMonths w) (mmwAssignments w) (mmwTransactions w)
            balancesAt mb =
              let txsUpTo = filter ((<= mbMonth mb) . dayToYearMonth . (.date)) (mmwTransactions w)
              in onBudgetBalanceTotal (mmwAccounts w) txsUpTo
                   == mconcat (map available (mbCategoryMonths mb)) <> mbReadyToAssign mb
        in conjoin (map balancesAt monthlyBudgets)

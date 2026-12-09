-- Deliberately asserts `mempty <> a == a` and `a <> mempty == a`
-- literally, as the Monoid identity laws they are (CLAUDE.md "QuickCheck
-- Lawfulness") — not something to "simplify" away. GHC itself doesn't
-- know the HLint-only pragma below (confirmed still live under
-- -Werror on GHC 9.10.3/GHC2024, AUDIT-36), hence suppressing just
-- that one warning rather than the hint HLint would otherwise
-- (wrongly) raise.
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Monoid law, left identity" #-}
{-# HLINT ignore "Monoid law, right identity" #-}
module Domain.ReportSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time (fromGregorian)
import Domain.Account (Account, isOnBudget, mkAccount)
import Domain.Category (CategoryGroup, mkCategory, unsafeReconstructCategoryGroup)
import Domain.Gen
import Domain.Report
import Domain.Transaction
  ( Transaction
  , TransactionLine (..)
  , mkInflowTransaction
  , mkSpendingTransaction
  , mkTransferPair
  , transactionAmount
  )
import Domain.Types
import Test.Hspec
import Test.QuickCheck

-- | The one category group every 'World'/'MultiMonthWorld' category
-- lives in ('Domain.Gen' hard-codes 'CategoryGroupId' 1).
testGroup :: CategoryGroup
testGroup = unsafeReconstructCategoryGroup (CategoryGroupId 1) "Group" Nothing 0

genSignSplit :: Gen SignSplit
genSignSplit = SignSplit <$> genCents <*> genCents

-- | Both legs of a valid same-status transfer between the two given
-- (already distinct, same-budget-status) accounts, somewhere in @w@'s
-- month. Retries instead of crashing on 'Left': unreachable, since the
-- caller only ever hands this two *different* accounts and
-- 'Test.QuickCheck.choose' never produces a non-positive amount here —
-- mirrors 'Domain.Gen.genTransferTxs'.
genTransferCase :: World -> (Account, Account) -> Gen (Transaction, Transaction)
genTransferCase w (a, b) = do
  day <- genDayIn (wMonth w)
  status <- arbitrary
  amt <- cents <$> choose (1, 100000000)
  case mkTransferPair (TransferId 999999) (TransactionId 999998, a.id) (TransactionId 999999, b.id) day status amt of
    Right legs -> pure legs
    Left _     -> genTransferCase w (a, b)

spec :: Spec
spec = do
  describe "allocateBasisPoints (R-4: exact basis-point conservation)" $ do
    it "shares sum to exactly 10000 bp whenever the positive rows' total is positive" $
      property $ \rows ->
        let positiveRows = filter ((> zeroCents) . snd) (rows :: [(Int, Cents)])
            totalAmt = mconcat (map snd positiveRows)
        in totalAmt > zeroCents ==>
             sum (map (basisPointsValue . snd) (allocateBasisPoints totalAmt positiveRows)) === 10000

    it "every row gets zeroBp when the total is zero" $
      allocateBasisPoints zeroCents [(1 :: Int, cents 100), (2, cents 200)]
        `shouldBe` [(1, zeroBp), (2, zeroBp)]

    it "a single row gets the full 10000 bp" $
      map (basisPointsValue . snd) (allocateBasisPoints (cents 100) [(1 :: Int, cents 100)]) `shouldBe` [10000]

    it "splits 100 into three equal thirds as 3334/3333/3333 (deterministic tie-break: earlier rows win the leftover bp)" $
      map (basisPointsValue . snd) (allocateBasisPoints (cents 300) [(1 :: Int, cents 100), (2, cents 100), (3, cents 100)])
        `shouldBe` [3334, 3333, 3333]

  describe "buildNetWorthSeries" $ do
    it "R-1: net worth at every month equals the sum of every account's balance through that month" $
      forAll genMultiMonthWorld $ \w ->
        let points = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
            balanceThrough aid month =
              mconcat [ transactionAmount tx | tx <- mmwTransactions w, tx.accountId == aid, dayToYearMonth tx.date <= month ]
        in conjoin
             [ pt.netWorth === mconcat [ balanceThrough a.id pt.month | a <- mmwAccounts w ]
             | pt <- points
             ]

    it "R-1: on-budget cash + tracking assets + tracking liabilities equals net worth" $
      forAll genMultiMonthWorld $ \w ->
        let points = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
        in conjoin [ pt.onBudgetCash <> pt.trackingAssets <> pt.trackingLiabilities === pt.netWorth | pt <- points ]

    it "R-2: total assets are never negative, total debts never positive, and they sum to net worth" $
      forAll genMultiMonthWorld $ \w ->
        let points = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
        in conjoin
             [ (pt.totalAssets >= zeroCents)
                 .&&. (pt.totalDebts <= zeroCents)
                 .&&. (pt.totalAssets <> pt.totalDebts === pt.netWorth)
             | pt <- points
             ]

    it "the first point in the window has no monthly change; a later point has netWorth - prev" $
      forAll genMultiMonthWorld $ \w ->
        let points = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
        in case points of
             []         -> counterexample "mmwMonths is never empty (genMultiMonthWorld generates >= 2)" False
             (p0 : rest) ->
               (p0.monthlyChange === Nothing)
                 .&&. conjoin (zipWith (\prev pt -> pt.monthlyChange === Just (pt.netWorth <> negateCents prev.netWorth)) points rest)

    it "never filters out an archived account: its historical balance still counts toward every earlier month's net worth" $
      case mkAccount (AccountId 1) "Old Bank" Checking "" of
        Right acc ->
          let archived = acc -- 'isArchived' isn't even consulted by buildNetWorthSeries; nothing to flip
              inflow = mkInflowTransaction (TransactionId 1) archived.id (fromGregorian 2026 1 10) "Salary" Cleared (cents 100000) Nothing
          in case (mkYearMonth 2026 1, mkYearMonth 2026 6) of
               (Right jan, Right june) ->
                 let points = buildNetWorthSeries [archived] [jan, june] [inflow]
                 in map (.netWorth) points `shouldBe` [cents 100000, cents 100000]
               _ -> expectationFailure "mkYearMonth should succeed for valid input"
        Left _ -> expectationFailure "mkAccount should succeed for valid input"

    it "a transaction dated in a month skipped by a gappy window still counts toward every later sampled month (R-1)" $
      case mkAccount (AccountId 1) "Checking" Checking "" of
        Right acc ->
          -- `months` samples only January and June; the transaction falls
          -- in March, which never appears in `months` at all. It must
          -- still land in June's cumulative balance instead of vanishing.
          let inflow = mkInflowTransaction (TransactionId 1) acc.id (fromGregorian 2026 3 10) "Salary" Cleared (cents 100000) Nothing
          in case (mkYearMonth 2026 1, mkYearMonth 2026 6) of
               (Right jan, Right june) ->
                 let points = buildNetWorthSeries [acc] [jan, june] [inflow]
                 in map (.netWorth) points `shouldBe` [zeroCents, cents 100000]
               _ -> expectationFailure "mkYearMonth should succeed for valid input"
        Left _ -> expectationFailure "mkAccount should succeed for valid input"

  describe "buildSpendingBreakdown" $ do
    it "nets a category refund against the same month's outflow, flooring at zero rather than going negative" $
      case (mkAccount (AccountId 1) "Checking" Checking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Clothing") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              let linesNE = TransactionLine cat.id (cents (-10000)) :| [TransactionLine cat.id (cents 4000)]
                  tx = mkSpendingTransaction (TransactionId 1) acc.id (fromGregorian 2026 11 15) "Store" Cleared linesNE Nothing
                  breakdown = buildSpendingBreakdown [acc] [cat] [testGroup] november [tx]
                  allCats = concatMap (.categories) breakdown
              in map (.netSpent) allCats `shouldBe` [cents 6000]
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "a category whose refunds exceed its spending nets to zero (a net credit), not a negative net spend" $
      case (mkAccount (AccountId 1) "Checking" Checking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Clothing") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              let line amt = TransactionLine cat.id amt :| []
                  tx = mkSpendingTransaction (TransactionId 1) acc.id (fromGregorian 2026 11 15) "Refund" Cleared (line (cents 8000)) Nothing
                  breakdown = buildSpendingBreakdown [acc] [cat] [testGroup] november [tx]
                  allCats = concatMap (.categories) breakdown
              in case allCats of
                   [cs] -> do
                     cs.netSpent `shouldBe` zeroCents
                     cs.shareBp `shouldBe` zeroBp
                   _ -> expectationFailure "expected exactly one active category row"
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "ignores a tracking account's categorized activity entirely" $
      case (mkAccount (AccountId 1) "Brokerage" Tracking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Fees") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              let line amt = TransactionLine cat.id amt :| []
                  tx = mkSpendingTransaction (TransactionId 1) acc.id (fromGregorian 2026 11 15) "Fee" Cleared (line (cents (-500))) Nothing
                  breakdown = buildSpendingBreakdown [acc] [cat] [testGroup] november [tx]
              in concatMap (.categories) breakdown `shouldBe` []
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "omits a category with no activity at all this month from a group's categories" $
      case (mkAccount (AccountId 1) "Checking" Checking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Unused") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              concatMap (.categories) (buildSpendingBreakdown [acc] [cat] [testGroup] november []) `shouldBe` []
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "R-4 (integration): category shares sum to exactly 10000 bp whenever total net spending is positive" $
      forAll genWorld $ \w ->
        let breakdown = buildSpendingBreakdown (wAccounts w) (wCategories w) [testGroup] (wMonth w) (wTransactions w)
            allCats = concatMap (.categories) breakdown
            totalNet = mconcat [cs.netSpent | cs <- allCats, cs.netSpent > zeroCents]
        in totalNet > zeroCents ==> sum (map (basisPointsValue . (.shareBp)) allCats) === 10000

    it "R-4 (integration): group shares sum to exactly 10000 bp whenever total net spending is positive" $
      forAll genWorld $ \w ->
        let breakdown = buildSpendingBreakdown (wAccounts w) (wCategories w) [testGroup] (wMonth w) (wTransactions w)
            totalNet = mconcat [g.netSpent | g <- breakdown, g.netSpent > zeroCents]
        in totalNet > zeroCents ==> sum (map (basisPointsValue . (.shareBp)) breakdown) === 10000

  describe "Semigroup/Monoid SignSplit" $ do
    it "<> is associative" $
      property $ forAll genSignSplit $ \a -> forAll genSignSplit $ \b -> forAll genSignSplit $ \c ->
        (a <> b) <> c == a <> (b <> c)

    it "mempty is the left identity" $
      property $ forAll genSignSplit $ \a -> mempty <> a == a

    it "mempty is the right identity" $
      property $ forAll genSignSplit $ \a -> a <> mempty == a

  describe "buildCashFlowSeries" $ do
    it "excludeOpening=True drops an Inflow whose payee is exactly \"Opening Balance\"" $
      case mkAccount (AccountId 1) "Checking" Checking "" of
        Right acc ->
          case mkYearMonth 2026 11 of
            Right november ->
              let tx = mkInflowTransaction (TransactionId 1) acc.id (fromGregorian 2026 11 1) "Opening Balance" Cleared (cents 50000) Nothing
                  withOpening = buildCashFlowSeries IncludeOpeningBalances [acc] [november] [tx]
                  withoutOpening = buildCashFlowSeries ExcludeOpeningBalances [acc] [november] [tx]
              in do
                   map (.inflows) withOpening `shouldBe` [cents 50000]
                   map (.inflows) withoutOpening `shouldBe` [zeroCents]
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        Left _ -> expectationFailure "mkAccount should succeed for valid input"

    it "leaves an ordinary inflow (any other payee) untouched by excludeOpening" $
      case mkAccount (AccountId 1) "Checking" Checking "" of
        Right acc ->
          case mkYearMonth 2026 11 of
            Right november ->
              let tx = mkInflowTransaction (TransactionId 1) acc.id (fromGregorian 2026 11 1) "Salary" Cleared (cents 50000) Nothing
              in map (.inflows) (buildCashFlowSeries ExcludeOpeningBalances [acc] [november] [tx]) `shouldBe` [cents 50000]
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        Left _ -> expectationFailure "mkAccount should succeed for valid input"

    it "has no savings rate when inflows are zero, rather than dividing by zero" $
      case mkYearMonth 2026 11 of
        Right november -> map (.savingsRateBp) (buildCashFlowSeries IncludeOpeningBalances [] [november] []) `shouldBe` [Nothing]
        Left _          -> expectationFailure "mkYearMonth 2026 11 should succeed"

    it "R-5: month-over-month change in on-budget cash equals that month's net cash flow" $
      forAll genMultiMonthWorld $ \w ->
        let nwPoints = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
            cfPoints = buildCashFlowSeries IncludeOpeningBalances (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
            cashSeries = map (.onBudgetCash) nwPoints
            deltas = zipWith (\prev cur -> cur <> negateCents prev) cashSeries (drop 1 cashSeries)
            cashFlows = map (.netCashFlow) (drop 1 cfPoints)
        in conjoin (zipWith (===) deltas cashFlows)

  describe "R-3: transfer neutrality" $
    it "adding a valid same-status transfer leaves net worth, cash flow, and category spending unchanged" $
      forAll genWorld $ \w ->
        let sameStatusPairs =
              [ (a, b) | a <- wAccounts w, b <- wAccounts w, a.id /= b.id, isOnBudget a == isOnBudget b ]
        in not (null sameStatusPairs) ==>
             forAll (elements sameStatusPairs) $ \pair ->
               forAll (genTransferCase w pair) $ \(legA, legB) ->
                 let txsBefore = wTransactions w
                     txsAfter = legA : legB : txsBefore
                     months = [wMonth w]
                     netWorthEq =
                       map (.netWorth) (buildNetWorthSeries (wAccounts w) months txsBefore)
                         === map (.netWorth) (buildNetWorthSeries (wAccounts w) months txsAfter)
                     cfBefore = buildCashFlowSeries IncludeOpeningBalances (wAccounts w) months txsBefore
                     cfAfter = buildCashFlowSeries IncludeOpeningBalances (wAccounts w) months txsAfter
                     cashFlowEq =
                       (map (.inflows) cfBefore === map (.inflows) cfAfter)
                         .&&. (map (.netCategorized) cfBefore === map (.netCategorized) cfAfter)
                     spendingEq =
                       buildSpendingBreakdown (wAccounts w) (wCategories w) [testGroup] (wMonth w) txsBefore
                         === buildSpendingBreakdown (wAccounts w) (wCategories w) [testGroup] (wMonth w) txsAfter
                 in netWorthEq .&&. cashFlowEq .&&. spendingEq

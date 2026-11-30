module Domain.ReportSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time (fromGregorian)
import Domain.Account (Account, accId, isOnBudget, mkAccount)
import Domain.Category (CategoryGroup, catId, mkCategory, unsafeReconstructCategoryGroup)
import Domain.Gen
import Domain.Report
import Domain.Transaction
  ( Transaction (..)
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
testGroup = unsafeReconstructCategoryGroup (CategoryGroupId 1) "Group" Nothing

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
  case mkTransferPair (TransferId 999999) (TransactionId 999998, accId a) (TransactionId 999999, accId b) day status amt of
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
              mconcat [ transactionAmount tx | tx <- mmwTransactions w, txAccount tx == aid, dayToYearMonth (txDate tx) <= month ]
        in conjoin
             [ nwpNetWorth pt === mconcat [ balanceThrough (accId a) (nwpMonth pt) | a <- mmwAccounts w ]
             | pt <- points
             ]

    it "R-1: on-budget cash + tracking assets + tracking liabilities equals net worth" $
      forAll genMultiMonthWorld $ \w ->
        let points = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
        in conjoin [ nwpOnBudgetCash pt <> nwpTrackingAssets pt <> nwpTrackingLiabilities pt === nwpNetWorth pt | pt <- points ]

    it "R-2: total assets are never negative, total debts never positive, and they sum to net worth" $
      forAll genMultiMonthWorld $ \w ->
        let points = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
        in conjoin
             [ (nwpTotalAssets pt >= zeroCents)
                 .&&. (nwpTotalDebts pt <= zeroCents)
                 .&&. (nwpTotalAssets pt <> nwpTotalDebts pt === nwpNetWorth pt)
             | pt <- points
             ]

    it "the first point in the window has no monthly change; a later point has nwpNetWorth - prev" $
      forAll genMultiMonthWorld $ \w ->
        let points = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
        in case points of
             []         -> counterexample "mmwMonths is never empty (genMultiMonthWorld generates >= 2)" False
             (p0 : rest) ->
               (nwpMonthlyChange p0 === Nothing)
                 .&&. conjoin (zipWith (\prev pt -> nwpMonthlyChange pt === Just (nwpNetWorth pt <> negateCents (nwpNetWorth prev))) points rest)

    it "never filters out an archived account: its historical balance still counts toward every earlier month's net worth" $
      case mkAccount (AccountId 1) "Old Bank" Checking "" of
        Right acc ->
          let archived = acc -- 'isArchived' isn't even consulted by buildNetWorthSeries; nothing to flip
              inflow = mkInflowTransaction (TransactionId 1) (accId archived) (fromGregorian 2026 1 10) "Salary" Cleared (cents 100000) Nothing
          in case (mkYearMonth 2026 1, mkYearMonth 2026 6) of
               (Right jan, Right june) ->
                 let points = buildNetWorthSeries [archived] [jan, june] [inflow]
                 in map nwpNetWorth points `shouldBe` [cents 100000, cents 100000]
               _ -> expectationFailure "mkYearMonth should succeed for valid input"
        Left _ -> expectationFailure "mkAccount should succeed for valid input"

  describe "buildSpendingBreakdown" $ do
    it "nets a category refund against the same month's outflow, flooring at zero rather than going negative" $
      case (mkAccount (AccountId 1) "Checking" Checking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Clothing") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              let linesNE = TransactionLine (catId cat) (cents (-10000)) :| [TransactionLine (catId cat) (cents 4000)]
                  tx = mkSpendingTransaction (TransactionId 1) (accId acc) (fromGregorian 2026 11 15) "Store" Cleared linesNE Nothing
                  breakdown = buildSpendingBreakdown [acc] [cat] [testGroup] november [tx]
                  allCats = concatMap gsCategories breakdown
              in map csNetSpent allCats `shouldBe` [cents 6000]
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "a category whose refunds exceed its spending nets to zero (a net credit), not a negative net spend" $
      case (mkAccount (AccountId 1) "Checking" Checking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Clothing") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              let line amt = TransactionLine (catId cat) amt :| []
                  tx = mkSpendingTransaction (TransactionId 1) (accId acc) (fromGregorian 2026 11 15) "Refund" Cleared (line (cents 8000)) Nothing
                  breakdown = buildSpendingBreakdown [acc] [cat] [testGroup] november [tx]
                  allCats = concatMap gsCategories breakdown
              in case allCats of
                   [cs] -> do
                     csNetSpent cs `shouldBe` zeroCents
                     csShareBp cs `shouldBe` zeroBp
                   _ -> expectationFailure "expected exactly one active category row"
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "ignores a tracking account's categorized activity entirely" $
      case (mkAccount (AccountId 1) "Brokerage" Tracking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Fees") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              let line amt = TransactionLine (catId cat) amt :| []
                  tx = mkSpendingTransaction (TransactionId 1) (accId acc) (fromGregorian 2026 11 15) "Fee" Cleared (line (cents (-500))) Nothing
                  breakdown = buildSpendingBreakdown [acc] [cat] [testGroup] november [tx]
              in concatMap gsCategories breakdown `shouldBe` []
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "omits a category with no activity at all this month from gsCategories" $
      case (mkAccount (AccountId 1) "Checking" Checking "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Unused") of
        (Right acc, Right cat) ->
          case mkYearMonth 2026 11 of
            Right november ->
              concatMap gsCategories (buildSpendingBreakdown [acc] [cat] [testGroup] november []) `shouldBe` []
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "R-4 (integration): category shares sum to exactly 10000 bp whenever total net spending is positive" $
      forAll genWorld $ \w ->
        let breakdown = buildSpendingBreakdown (wAccounts w) (wCategories w) [testGroup] (wMonth w) (wTransactions w)
            allCats = concatMap gsCategories breakdown
            totalNet = mconcat [csNetSpent cs | cs <- allCats, csNetSpent cs > zeroCents]
        in totalNet > zeroCents ==> sum (map (basisPointsValue . csShareBp) allCats) === 10000

    it "R-4 (integration): group shares sum to exactly 10000 bp whenever total net spending is positive" $
      forAll genWorld $ \w ->
        let breakdown = buildSpendingBreakdown (wAccounts w) (wCategories w) [testGroup] (wMonth w) (wTransactions w)
            totalNet = mconcat [gsNetSpent g | g <- breakdown, gsNetSpent g > zeroCents]
        in totalNet > zeroCents ==> sum (map (basisPointsValue . gsShareBp) breakdown) === 10000

  describe "buildCashFlowSeries" $ do
    it "excludeOpening=True drops an Inflow whose payee is exactly \"Opening Balance\"" $
      case mkAccount (AccountId 1) "Checking" Checking "" of
        Right acc ->
          case mkYearMonth 2026 11 of
            Right november ->
              let tx = mkInflowTransaction (TransactionId 1) (accId acc) (fromGregorian 2026 11 1) "Opening Balance" Cleared (cents 50000) Nothing
                  withOpening = buildCashFlowSeries False [acc] [november] [tx]
                  withoutOpening = buildCashFlowSeries True [acc] [november] [tx]
              in do
                   map cfmInflows withOpening `shouldBe` [cents 50000]
                   map cfmInflows withoutOpening `shouldBe` [zeroCents]
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        Left _ -> expectationFailure "mkAccount should succeed for valid input"

    it "leaves an ordinary inflow (any other payee) untouched by excludeOpening" $
      case mkAccount (AccountId 1) "Checking" Checking "" of
        Right acc ->
          case mkYearMonth 2026 11 of
            Right november ->
              let tx = mkInflowTransaction (TransactionId 1) (accId acc) (fromGregorian 2026 11 1) "Salary" Cleared (cents 50000) Nothing
              in map cfmInflows (buildCashFlowSeries True [acc] [november] [tx]) `shouldBe` [cents 50000]
            Left _ -> expectationFailure "mkYearMonth 2026 11 should succeed"
        Left _ -> expectationFailure "mkAccount should succeed for valid input"

    it "has no savings rate when inflows are zero, rather than dividing by zero" $
      case mkYearMonth 2026 11 of
        Right november -> map cfmSavingsRateBp (buildCashFlowSeries False [] [november] []) `shouldBe` [Nothing]
        Left _          -> expectationFailure "mkYearMonth 2026 11 should succeed"

    it "R-5: month-over-month change in on-budget cash equals that month's net cash flow" $
      forAll genMultiMonthWorld $ \w ->
        let nwPoints = buildNetWorthSeries (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
            cfPoints = buildCashFlowSeries False (mmwAccounts w) (mmwMonths w) (mmwTransactions w)
            cashSeries = map nwpOnBudgetCash nwPoints
            deltas = zipWith (\prev cur -> cur <> negateCents prev) cashSeries (drop 1 cashSeries)
            cashFlows = map cfmNetCashFlow (drop 1 cfPoints)
        in conjoin (zipWith (===) deltas cashFlows)

  describe "R-3: transfer neutrality" $
    it "adding a valid same-status transfer leaves net worth, cash flow, and category spending unchanged" $
      forAll genWorld $ \w ->
        let sameStatusPairs =
              [ (a, b) | a <- wAccounts w, b <- wAccounts w, accId a /= accId b, isOnBudget a == isOnBudget b ]
        in not (null sameStatusPairs) ==>
             forAll (elements sameStatusPairs) $ \pair ->
               forAll (genTransferCase w pair) $ \(legA, legB) ->
                 let txsBefore = wTransactions w
                     txsAfter = legA : legB : txsBefore
                     months = [wMonth w]
                     netWorthEq =
                       map nwpNetWorth (buildNetWorthSeries (wAccounts w) months txsBefore)
                         === map nwpNetWorth (buildNetWorthSeries (wAccounts w) months txsAfter)
                     cfBefore = buildCashFlowSeries False (wAccounts w) months txsBefore
                     cfAfter = buildCashFlowSeries False (wAccounts w) months txsAfter
                     cashFlowEq =
                       (map cfmInflows cfBefore === map cfmInflows cfAfter)
                         .&&. (map cfmNetCategorized cfBefore === map cfmNetCategorized cfAfter)
                     spendingEq =
                       buildSpendingBreakdown (wAccounts w) (wCategories w) [testGroup] (wMonth w) txsBefore
                         === buildSpendingBreakdown (wAccounts w) (wCategories w) [testGroup] (wMonth w) txsAfter
                 in netWorthEq .&&. cashFlowEq .&&. spendingEq

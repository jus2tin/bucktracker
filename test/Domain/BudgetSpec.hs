module Domain.BudgetSpec (spec) where

import Data.Either (fromRight)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Time (UTCTime (UTCTime), fromGregorian)
import Domain.Account (mkAccount)
import Domain.Budget
import Domain.Category (mkCategory, unsafeReconstructCategory)
import Domain.Error (DomainError (MoveRequiresDistinctCategories))
import Domain.Gen
import Domain.Settings (CategoryRolloverPolicy (..), OverspendPolicy (..), SurplusPolicy (..))
import Domain.Transaction (Transaction, TransactionLine (..), mkSpendingTransaction, transactionAmount, unsafeReconstructTransaction)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

-- | A fixed, already-valid month for the Step SET-2 concrete rollover
-- tests below — same "recurse on the unreachable Left" fallback
-- convention as 'Db.CategorySpec.testMonth' (CLAUDE.md "Total functions
-- only" — no 'Prelude.error', even in a test fixture).
january2026 :: YearMonth
january2026 = fromRight january2026 (mkYearMonth 2026 1)

spec :: Spec
spec = do
  describe "rolloverCategoryMonth (invariant 4: conservation of money at the month rollover)" $ do
    it "never loses or creates money: carry <> rtaAdjustment == available" $
      property $ \cm ->
        let r = rolloverCategoryMonth cm
        in r.carry <> r.rtaAdjustment == available cm

    it "carry is never negative" $
      property $ \cm -> (rolloverCategoryMonth cm).carry >= zeroCents

    it "the Ready to Assign adjustment is never positive" $
      property $ \cm -> (rolloverCategoryMonth cm).rtaAdjustment <= zeroCents

    it "a non-negative balance carries forward unchanged, with no RTA impact" $
      property $ \cm ->
        available cm >= zeroCents ==>
          rolloverCategoryMonth cm === Rollover (available cm) zeroCents

    it "a negative balance resets to 0 and the whole shortfall goes to Ready to Assign" $
      property $ \cm ->
        available cm < zeroCents ==>
          rolloverCategoryMonth cm === Rollover zeroCents (available cm)

  describe "rolloverCategoryMonthWith (Step SET-2: parametric rollover algebra, ALG-1)" $ do
    it "ALG-1: never loses or creates money, under every (OverspendPolicy, SurplusPolicy) combination" $
      property $ \policy cm ->
        let r = rolloverCategoryMonthWith policy cm
        in r.carry <> r.rtaAdjustment == available cm

    -- Neither "carry is never negative" nor "the Ready to Assign
    -- adjustment is never positive" holds *universally* any more
    -- (unlike pre-SET-2's single, fixed policy): 'CarryCategoryDebt'
    -- deliberately carries a negative balance forward as debt, and
    -- 'SweepToRta' deliberately pushes a positive surplus back to Ready
    -- to Assign. Each only holds once the *other* axis is pinned down:
    it "carry is never negative, as long as overspend is StrictRtaReset (whatever the surplus policy)" $
      property $ \surplus cm -> (rolloverCategoryMonthWith (CategoryRolloverPolicy StrictRtaReset surplus) cm).carry >= zeroCents

    it "the Ready to Assign adjustment is never positive, as long as surplus is KeepInCategory (whatever the overspend policy)" $
      property $ \overspend cm ->
        (rolloverCategoryMonthWith (CategoryRolloverPolicy overspend KeepInCategory) cm).rtaAdjustment <= zeroCents

    it "defaults to the pre-SET-2 behaviour (StrictRtaReset/KeepInCategory) exactly" $
      property $ \cm ->
        rolloverCategoryMonthWith (CategoryRolloverPolicy StrictRtaReset KeepInCategory) cm === rolloverCategoryMonth cm

    it "CarryCategoryDebt (\"Red Arrow Right\") carries a negative balance forward as category debt, untouched" $
      let cm = CategoryMonth (CategoryId 1) january2026 zeroCents (cents (-12000)) zeroCents -- available = -12000
          policy = CategoryRolloverPolicy CarryCategoryDebt KeepInCategory
          r = rolloverCategoryMonthWith policy cm
      in do
           r.carry `shouldBe` cents (-12000)
           r.rtaAdjustment `shouldBe` zeroCents

    it "StrictRtaReset resets a negative balance to zero, deducting the whole shortfall from Ready to Assign" $
      let cm = CategoryMonth (CategoryId 1) january2026 zeroCents (cents (-12000)) zeroCents -- available = -12000
          policy = CategoryRolloverPolicy StrictRtaReset KeepInCategory
          r = rolloverCategoryMonthWith policy cm
      in do
           r.carry `shouldBe` zeroCents
           r.rtaAdjustment `shouldBe` cents (-12000)

    it "SweepToRta sweeps a positive leftover entirely back to Ready to Assign, carrying nothing" $
      let cm = CategoryMonth (CategoryId 1) january2026 zeroCents (cents 5000) zeroCents -- available = 5000
          policy = CategoryRolloverPolicy StrictRtaReset SweepToRta
          r = rolloverCategoryMonthWith policy cm
      in do
           r.carry `shouldBe` zeroCents
           r.rtaAdjustment `shouldBe` cents 5000

    it "CapCarryAt carries up to the cap and sweeps the excess back to Ready to Assign" $
      let cm = CategoryMonth (CategoryId 1) january2026 zeroCents (cents 12000) zeroCents -- available = 12000
          policy = CategoryRolloverPolicy StrictRtaReset (CapCarryAt (cents 5000))
          r = rolloverCategoryMonthWith policy cm
      in do
           r.carry `shouldBe` cents 5000
           r.rtaAdjustment `shouldBe` cents 7000

    it "CapCarryAt never carries more than the balance itself, when the balance is below the cap" $
      let cm = CategoryMonth (CategoryId 1) january2026 zeroCents (cents 2000) zeroCents -- available = 2000, cap = 5000
          policy = CategoryRolloverPolicy StrictRtaReset (CapCarryAt (cents 5000))
          r = rolloverCategoryMonthWith policy cm
      in do
           r.carry `shouldBe` cents 2000
           r.rtaAdjustment `shouldBe` zeroCents

  describe "carriedDebtTotal (Step SET-2's cash-backing safety guard)" $ do
    it "is zero when no category is carrying debt" $
      let mb = MonthlyBudget january2026 [CategoryMonth (CategoryId 1) january2026 (cents 3000) zeroCents zeroCents] (cents 100)
      in carriedDebtTotal mb `shouldBe` zeroCents

    it "sums every category's negative carriedIn, ignoring positive ones" $
      let ym = january2026
          cmDebt = CategoryMonth (CategoryId 1) ym zeroCents zeroCents (cents (-12000))
          cmPositive = CategoryMonth (CategoryId 2) ym zeroCents zeroCents (cents 3000)
          mb = MonthlyBudget ym [cmDebt, cmPositive] (cents 100)
      in carriedDebtTotal mb `shouldBe` cents (-12000)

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
               r.rtaAdjustment `shouldBe` cents (-500)
        Left _ -> expectationFailure "mkYearMonth 2026 12 should succeed"

  describe "rolloverMonths (multi-month regression for invariant 1, DECISIONS.md §8 H-5)" $
    it "balances at every month in the sequence, not just the first" $
      forAll genMultiMonthWorld $ \w ->
        let categoryIds = map (.id) (mmwCategories w)
            monthlyBudgets =
              rolloverMonths (mmwAccounts w) categoryIds (mmwMonths w) (mmwAssignments w) (mmwTransactions w)
            balancesAt mb =
              let txsUpTo = filter ((<= mb.month) . dayToYearMonth . (.date)) (mmwTransactions w)
              in onBudgetBalanceTotal (mmwAccounts w) txsUpTo
                   == mconcat (map available mb.categoryMonths) <> mb.readyToAssign
        in conjoin (map balancesAt monthlyBudgets)

  describe "rolloverMonthsWith (Step SET-2 ALG-1: multi-month regression under mixed per-category overrides)" $
    it "keeps invariant 1 at every month, even with every category on its own arbitrary (OverspendPolicy, SurplusPolicy)" $
      forAll genMultiMonthWorld $ \w ->
        let categoryIds = map (.id) (mmwCategories w)
        in forAll (vectorOf (length categoryIds) arbitrary) $ \policies ->
             let policyMap = Map.fromList (zip categoryIds policies)
                 policyFor cid = Map.findWithDefault defaultCategoryRolloverPolicy cid policyMap
                 monthlyBudgets =
                   rolloverMonthsWith policyFor (mmwAccounts w) categoryIds (mmwMonths w) (mmwAssignments w) (mmwTransactions w)
                 balancesAt mb =
                   let txsUpTo = filter ((<= mb.month) . dayToYearMonth . (.date)) (mmwTransactions w)
                   in onBudgetBalanceTotal (mmwAccounts w) txsUpTo
                        == mconcat (map available mb.categoryMonths) <> mb.readyToAssign
             in conjoin (map balancesAt monthlyBudgets)

  describe "copyAssignmentsFromPreviousMonth FillEmptyOnly (Track UX Step UX-3: payday allocation loop)" $ do
    it "is idempotent: merging its own suggestion in as this month's assignments leaves nothing left to copy on a second pass" $
      forAll genWorld $ \w ->
        let firstPass = copyAssignmentsFromPreviousMonth FillEmptyOnly w.wMonth w.wCategories w.wAssignments
            merged = w.wAssignments ++ [Assignment cid w.wMonth amt | (cid, amt) <- Map.toList firstPass]
            secondPass = copyAssignmentsFromPreviousMonth FillEmptyOnly w.wMonth w.wCategories merged
        in Map.null secondPass

    it "never suggests a non-positive amount (a negative previous assignment is skipped, never re-subtracted)" $
      forAll genWorld $ \w ->
        all (> zeroCents) (Map.elems (copyAssignmentsFromPreviousMonth FillEmptyOnly w.wMonth w.wCategories w.wAssignments))

    it "keeps invariant 1 (budgetBalancesAccounts) once the suggested copy is merged into this month's assignments" $
      forAll genWorld $ \w ->
        let copied = copyAssignmentsFromPreviousMonth FillEmptyOnly w.wMonth w.wCategories w.wAssignments
            merged = w.wAssignments ++ [Assignment cid w.wMonth amt | (cid, amt) <- Map.toList copied]
            categoryMonths =
              [buildCategoryMonth (wAccounts w) c.id (wMonth w) zeroCents merged (wTransactions w) | c <- wCategories w]
            rta = readyToAssign zeroCents (wAccounts w) (wMonth w) merged (wTransactions w)
        in budgetBalancesAccounts (wAccounts w) categoryMonths rta (wTransactions w)

    it "never suggests an archived category, even with a strictly positive previous-month assignment" $
      case mkYearMonth 2026 2 of
        Right february ->
          let archivedAt = UTCTime (fromGregorian 2026 1 1) 0
              archivedCat = unsafeReconstructCategory (CategoryId 1) (CategoryGroupId 1) "Old Category" (Just archivedAt) 0 Nothing Nothing
              prevAssignment = Assignment (CategoryId 1) (prevYearMonth february) (cents 5000)
          in copyAssignmentsFromPreviousMonth FillEmptyOnly february [archivedCat] [prevAssignment] `shouldBe` Map.empty
        Left _ -> expectationFailure "mkYearMonth 2026 2 should succeed"

    it "skips a category whose assignment this month is already non-zero, even when last month's was strictly positive" $
      case (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries", mkYearMonth 2026 2) of
        (Right cat, Right february) ->
          let alreadyAssigned = Assignment cat.id february (cents 1)
              prevAssignment = Assignment cat.id (prevYearMonth february) (cents 5000)
          in copyAssignmentsFromPreviousMonth FillEmptyOnly february [cat] [alreadyAssigned, prevAssignment] `shouldBe` Map.empty
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

  describe "copyAssignmentsFromPreviousMonth OverwriteAllActive (Track G Step G-3)" $ do
    it "overwrites an already non-zero current-month assignment with last month's amount" $
      case (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries", mkYearMonth 2026 2) of
        (Right cat, Right february) ->
          let alreadyAssigned = Assignment cat.id february (cents 1)
              prevAssignment = Assignment cat.id (prevYearMonth february) (cents 5000)
          in copyAssignmentsFromPreviousMonth OverwriteAllActive february [cat] [alreadyAssigned, prevAssignment]
               `shouldBe` Map.singleton cat.id (cents 5000)
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

    it "never suggests an archived category, even with a strictly positive previous-month assignment" $
      case mkYearMonth 2026 2 of
        Right february ->
          let archivedAt = UTCTime (fromGregorian 2026 1 1) 0
              archivedCat = unsafeReconstructCategory (CategoryId 1) (CategoryGroupId 1) "Old Category" (Just archivedAt) 0 Nothing Nothing
              prevAssignment = Assignment (CategoryId 1) (prevYearMonth february) (cents 5000)
          in copyAssignmentsFromPreviousMonth OverwriteAllActive february [archivedCat] [prevAssignment] `shouldBe` Map.empty
        Left _ -> expectationFailure "mkYearMonth 2026 2 should succeed"

    it "is idempotent: a second pass over the merged result suggests exactly the same plan again (f . f == f)" $
      forAll genWorld $ \w ->
        let firstPass = copyAssignmentsFromPreviousMonth OverwriteAllActive w.wMonth w.wCategories w.wAssignments
            w' = applyPlan w (Map.toList firstPass)
            secondPass = copyAssignmentsFromPreviousMonth OverwriteAllActive w'.wMonth w'.wCategories w'.wAssignments
        in secondPass === firstPass

    it "keeps invariant 1 (budgetBalancesAccounts) once the suggested overwrite is merged into this month's assignments" $
      forAll genWorld $ \w ->
        let copied = copyAssignmentsFromPreviousMonth OverwriteAllActive w.wMonth w.wCategories w.wAssignments
            w' = applyPlan w (Map.toList copied)
        in worldBalances w'

  describe "coverOverspentPlan (Track G Step G-3: Cover Overspent from Ready to Assign)" $ do
    it "fully covers a single active overspent category when Ready to Assign comfortably covers the shortfall" $
      case (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries", mkYearMonth 2026 3) of
        (Right cat, Right march) ->
          let cm = CategoryMonth (CategoryId 1) march (cents 0) (cents (-3000)) (cents 0) -- available = -3000
              mb = MonthlyBudget march [cm] (cents 10000)
              plan = coverOverspentPlan [cat] mb
          in do
               plan.assignments `shouldBe` Map.singleton (CategoryId 1) (cents 3000)
               plan.uncovered `shouldBe` zeroCents
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

    it "never touches an archived category, even with a negative available balance and ample Ready to Assign" $
      case mkYearMonth 2026 3 of
        Right march ->
          let archivedAt = UTCTime (fromGregorian 2026 1 1) 0
              archivedCat = unsafeReconstructCategory (CategoryId 1) (CategoryGroupId 1) "Old Category" (Just archivedAt) 0 Nothing Nothing
              cm = CategoryMonth (CategoryId 1) march (cents 0) (cents (-3000)) (cents 0)
              mb = MonthlyBudget march [cm] (cents 10000)
              plan = coverOverspentPlan [archivedCat] mb
          in do
               plan.assignments `shouldBe` Map.empty
               plan.uncovered `shouldBe` zeroCents
        Left _ -> expectationFailure "mkYearMonth 2026 3 should succeed"

    it "bounds total coverage by Ready to Assign, leaving the remainder as an explicit uncovered shortfall" $
      case (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries", mkCategory (CategoryId 2) (CategoryGroupId 1) "Transport", mkYearMonth 2026 3) of
        (Right cat1, Right cat2, Right march) ->
          let cm1 = CategoryMonth (CategoryId 1) march (cents 0) (cents (-3000)) (cents 0) -- shortfall 3000
              cm2 = CategoryMonth (CategoryId 2) march (cents 0) (cents (-5000)) (cents 0) -- shortfall 5000
              mb = MonthlyBudget march [cm1, cm2] (cents 4000) -- only 4000 RTA, total shortfall 8000
              plan = coverOverspentPlan [cat1, cat2] mb
          in do
               plan.assignments `shouldBe` Map.fromList [(CategoryId 1, cents 3000), (CategoryId 2, cents 1000)]
               plan.uncovered `shouldBe` cents 4000
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

    it "never allocates more cents than Ready to Assign has available" $
      forAll genWorld $ \w ->
        let mb = worldBudget w
            plan = coverOverspentPlan w.wCategories mb
            oldAssignedFor cid = maybe zeroCents (.assigned) (find ((== cid) . (.categoryId)) mb.categoryMonths)
            totalCovered = mconcat
              [newAmt <> negateCents (oldAssignedFor cid) | (cid, newAmt) <- Map.toList plan.assignments]
        in totalCovered <= max zeroCents mb.readyToAssign

    it "keeps invariant 1 (budgetBalancesAccounts) once the plan is merged into this month's assignments" $
      forAll genWorld $ \w ->
        let mb = worldBudget w
            plan = coverOverspentPlan w.wCategories mb
            w' = applyPlan w (Map.toList plan.assignments)
        in worldBalances w'

    it "fully eliminates negative available for every originally overspent category once nothing is left uncovered" $
      forAll genWorld $ \w ->
        let mb = worldBudget w
            plan = coverOverspentPlan w.wCategories mb
        in plan.uncovered == zeroCents ==>
             let w' = applyPlan w (Map.toList plan.assignments)
                 mb' = worldBudget w'
                 wasOverspentIds = [cm.categoryId | cm <- mb.categoryMonths, available cm < zeroCents]
             in conjoin
                  [ available cm' >= zeroCents
                  | cid <- wasOverspentIds
                  , Just cm' <- [find ((== cid) . (.categoryId)) mb'.categoryMonths]
                  ]

  describe "planMoveMoney (Track UX Step UX-4's move-money loop)" $ do
    it "rejects moving a category to itself" $
      forAll genWorld $ \w ->
        forAll (elements w.wCategories) $ \cat ->
          forAll genPositiveCents $ \amt ->
            planMoveMoney (MoveFromCategory cat.id) cat.id amt (worldBudget w) === Left MoveRequiresDistinctCategories

    it "MoveFromReadyToAssign only ever raises the target category's own assigned amount by amt" $
      forAll genWorld $ \w ->
        forAll (elements w.wCategories) $ \targetCat ->
          forAll genPositiveCents $ \amt ->
            planMoveMoney MoveFromReadyToAssign targetCat.id amt (worldBudget w)
              === Right [(targetCat.id, assignedIn w targetCat.id <> positiveCentsToCents amt)]

    it "MoveFromCategory moves amt directly between the two categories (total assigned, and so Ready to Assign, unchanged)" $
      forAll genWorld $ \w ->
        length w.wCategories >= 2 ==>
          forAll (elements w.wCategories) $ \srcCat ->
            forAll (elements (filter ((/= srcCat.id) . (.id)) w.wCategories)) $ \targetCat ->
              forAll genPositiveCents $ \amt ->
                planMoveMoney (MoveFromCategory srcCat.id) targetCat.id amt (worldBudget w)
                  === Right
                        [ (srcCat.id, assignedIn w srcCat.id <> negateCents (positiveCentsToCents amt))
                        , (targetCat.id, assignedIn w targetCat.id <> positiveCentsToCents amt)
                        ]

    it "keeps invariant 1 (budgetBalancesAccounts) once a successful MoveFromReadyToAssign is applied" $
      forAll genWorld $ \w ->
        forAll (elements w.wCategories) $ \targetCat ->
          forAll genPositiveCents $ \amt ->
            case planMoveMoney MoveFromReadyToAssign targetCat.id amt (worldBudget w) of
              Left _ -> property False -- unreachable: MoveFromReadyToAssign never fails
              Right plan -> property (worldBalances (applyPlan w plan))

    it "keeps invariant 1 (budgetBalancesAccounts) once a successful MoveFromCategory is applied" $
      forAll genWorld $ \w ->
        length w.wCategories >= 2 ==>
          forAll (elements w.wCategories) $ \srcCat ->
            forAll (elements (filter ((/= srcCat.id) . (.id)) w.wCategories)) $ \targetCat ->
              forAll genPositiveCents $ \amt ->
                case planMoveMoney (MoveFromCategory srcCat.id) targetCat.id amt (worldBudget w) of
                  Left _ -> property False -- unreachable: srcCat and targetCat are distinct
                  Right plan -> property (worldBalances (applyPlan w plan))

-- | The 'MonthlyBudget' a 'World' already represents, re-derived the
-- same way 'budgetBalancesAccounts'' own test above does — the exact
-- shape 'planMoveMoney' expects as its "current state" argument.
worldBudget :: World -> MonthlyBudget
worldBudget w =
  MonthlyBudget
    w.wMonth
    [buildCategoryMonth w.wAccounts c.id w.wMonth zeroCents w.wAssignments w.wTransactions | c <- w.wCategories]
    (readyToAssign zeroCents w.wAccounts w.wMonth w.wAssignments w.wTransactions)

-- | A category's current-month assigned amount within @w@ — 'zeroCents'
-- for one with no assignment row at all.
assignedIn :: World -> CategoryId -> Cents
assignedIn w cid = case find ((== cid) . (.categoryId)) (worldBudget w).categoryMonths of
  Just cm -> cm.assigned
  Nothing -> zeroCents

-- | Replaces (never appends to) @w@'s own this-month assignment row for
-- every category 'planMoveMoney''s @plan@ names, then re-checks
-- invariant 1 over the result — see 'worldBalances'.
applyPlan :: World -> [(CategoryId, Cents)] -> World
applyPlan w plan =
  w {wAssignments = [a | a <- w.wAssignments, a.month /= w.wMonth || notElem a.categoryId planCids] ++ newRows}
  where
    planCids = map fst plan
    newRows = [Assignment cid w.wMonth amt | (cid, amt) <- plan]

-- | Invariant 1 (the ledger balances), re-derived straight from
-- whichever 'World' is passed in — the same check the top-level
-- @budgetBalancesAccounts@ @describe@ block runs, factored out so
-- 'planMoveMoney''s own properties can run it again after applying a
-- plan.
worldBalances :: World -> Bool
worldBalances w =
  budgetBalancesAccounts w.wAccounts (worldBudget w).categoryMonths (worldBudget w).readyToAssign w.wTransactions

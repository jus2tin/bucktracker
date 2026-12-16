module Domain.BudgetSpec (spec) where

import Data.Either (fromRight)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Time (UTCTime (UTCTime), fromGregorian)
import Domain.Account (Account, AccountFields (..), AccountKind (CheckingAccount, CreditCardAccount, SavingsAccount), mkAccount, unsafeReconstructAccount)
import Domain.Budget
import Domain.Category (Category, CategoryFields (..), isArchivedCategory, mkCategory, unsafeReconstructCategory)
import Domain.Error (DomainError (MoveRequiresDistinctCategories))
import Domain.Gen
import Domain.Settings (CategoryRolloverPolicy (..), OverspendPolicy (..), SurplusPolicy (..), UserSettings (..), defaultUserSettings, mkSurplusPolicy)
import Domain.Transaction (Transaction, TransactionFields (..), TransactionLine (..), mkInflowTransaction, mkSpendingTransaction, mkTransferPair, transactionAmount, unsafeReconstructTransaction)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

-- | A fixed, already-valid month for the Step SET-2 concrete rollover
-- tests below — same "recurse on the unreachable Left" fallback
-- convention as 'Db.CategorySpec.testMonth' (CLAUDE.md "Total functions
-- only" — no 'Prelude.error', even in a test fixture).
january2026 :: YearMonth
january2026 = fromRight january2026 (mkYearMonth 2026 1)

-- | A capped 'SurplusPolicy' for a non-negative @cap@ (AUDIT-36 sealed
-- 'Domain.Settings.CapCarryAt' to a read-only pattern, so only
-- 'mkSurplusPolicy' can build one) — same "recurse on the unreachable
-- Left" fallback convention as 'january2026'.
unsafeCapCarryAt :: Cents -> SurplusPolicy
unsafeCapCarryAt c = fromRight (unsafeCapCarryAt zeroCents) (mkSurplusPolicy "cap_carry_at" (Just c))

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
          policy = CategoryRolloverPolicy StrictRtaReset (unsafeCapCarryAt (cents 5000))
          r = rolloverCategoryMonthWith policy cm
      in do
           r.carry `shouldBe` cents 5000
           r.rtaAdjustment `shouldBe` cents 7000

    it "CapCarryAt never carries more than the balance itself, when the balance is below the cap" $
      let cm = CategoryMonth (CategoryId 1) january2026 zeroCents (cents 2000) zeroCents -- available = 2000, cap = 5000
          policy = CategoryRolloverPolicy StrictRtaReset (unsafeCapCarryAt (cents 5000))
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
        let tx' = unsafeReconstructTransaction TransactionFields {id = tx.id, accountId = aid, date = tx.date, payee = tx.payee, status = Uncleared, categorization = tx.categorization, importHash = tx.importHash}
        in clearedBalance aid [tx'] == zeroCents

  describe "budgetBalancesAccounts (invariant 1: the ledger balances)" $
    it "on-budget account balances == category balances + Ready to Assign" $
      forAllShrink genWorld shrink $ \w ->
        let categoryMonths =
              [ buildCategoryMonth w.wAccounts c.id w.wMonth zeroCents w.wAssignments w.wTransactions
              | c <- w.wCategories
              ]
            rta = readyToAssign zeroCents w.wAccounts w.wMonth w.wAssignments w.wTransactions
        in budgetBalancesAccounts w.wAccounts categoryMonths rta w.wTransactions

  describe "categoryActivity (explicit cross-month boundary and sign-mixing cases)" $ do
    it "counts a transaction on the last day of a month in that month, and one on the 1st in the next, never both" $
      case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries") of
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
      case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries") of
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

  describe "rolloverMonths (multi-month regression for generalized invariant 1, DECISIONS.md §8 H-5)" $
    it "balances at every month in the sequence, not just the first" $
      forAllShrink genMultiMonthWorld shrink (balancesEveryMonth (const defaultCategoryRolloverPolicy))

  describe "rolloverMonthsWith (Step SET-2 ALG-1: multi-month regression under mixed per-category overrides)" $
    it "keeps generalized invariant 1 at every month, with each category on its own overrides over arbitrary defaults" $
      forAllShrink genMultiMonthWorld shrink $ \w ->
        forAllShrink arbitrary shrink $ \defaults ->
          let settings = defaultUserSettings {defaultOverspendPolicy = defaults.overspend, defaultSurplusPolicy = defaults.surplus}
              policies = Map.fromList [(c.id, effectivePolicy settings c) | c <- w.mmwCategories]
          in balancesEveryMonth (\cid -> Map.findWithDefault defaults cid policies) w

  describe "copyAssignmentsFromPreviousMonth FillEmptyOnly (Track UX Step UX-3: payday allocation loop)" $ do
    it "is idempotent: merging its own suggestion in as this month's assignments leaves nothing left to copy on a second pass" $
      forAllShrink genWorld shrink $ \w ->
        let firstPass = copyAssignmentsFromPreviousMonth FillEmptyOnly w.wMonth w.wCategories w.wAssignments
            merged = w.wAssignments ++ [Assignment cid w.wMonth amt | (cid, amt) <- Map.toList firstPass]
            secondPass = copyAssignmentsFromPreviousMonth FillEmptyOnly w.wMonth w.wCategories merged
        in Map.null secondPass

    it "never suggests a non-positive amount (a negative previous assignment is skipped, never re-subtracted)" $
      forAllShrink genWorld shrink $ \w ->
        all (> zeroCents) (Map.elems (copyAssignmentsFromPreviousMonth FillEmptyOnly w.wMonth w.wCategories w.wAssignments))

    it "keeps invariant 1 (budgetBalancesAccounts) once the suggested copy is merged into this month's assignments" $
      forAllShrink genWorld shrink $ \w ->
        let copied = copyAssignmentsFromPreviousMonth FillEmptyOnly w.wMonth w.wCategories w.wAssignments
            merged = w.wAssignments ++ [Assignment cid w.wMonth amt | (cid, amt) <- Map.toList copied]
            categoryMonths =
              [buildCategoryMonth w.wAccounts c.id w.wMonth zeroCents merged w.wTransactions | c <- w.wCategories]
            rta = readyToAssign zeroCents w.wAccounts w.wMonth merged w.wTransactions
        in budgetBalancesAccounts w.wAccounts categoryMonths rta w.wTransactions

    it "never suggests an archived category, even with a strictly positive previous-month assignment" $
      case mkYearMonth 2026 2 of
        Right february ->
          let archivedAt = UTCTime (fromGregorian 2026 1 1) 0
              archivedCat = unsafeReconstructCategory CategoryFields {id = CategoryId 1, groupId = CategoryGroupId 1, name = "Old Category", archivedAt = Just archivedAt, sortOrder = 0, overspendOverride = Nothing, surplusOverride = Nothing}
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
              archivedCat = unsafeReconstructCategory CategoryFields {id = CategoryId 1, groupId = CategoryGroupId 1, name = "Old Category", archivedAt = Just archivedAt, sortOrder = 0, overspendOverride = Nothing, surplusOverride = Nothing}
              prevAssignment = Assignment (CategoryId 1) (prevYearMonth february) (cents 5000)
          in copyAssignmentsFromPreviousMonth OverwriteAllActive february [archivedCat] [prevAssignment] `shouldBe` Map.empty
        Left _ -> expectationFailure "mkYearMonth 2026 2 should succeed"

    it "is idempotent: a second pass over the merged result suggests exactly the same plan again (f . f == f)" $
      forAllShrink genWorld shrink $ \w ->
        let firstPass = copyAssignmentsFromPreviousMonth OverwriteAllActive w.wMonth w.wCategories w.wAssignments
            w' = applyPlan w (Map.toList firstPass)
            secondPass = copyAssignmentsFromPreviousMonth OverwriteAllActive w'.wMonth w'.wCategories w'.wAssignments
        in secondPass === firstPass

    it "keeps invariant 1 (budgetBalancesAccounts) once the suggested overwrite is merged into this month's assignments" $
      forAllShrink genWorld shrink $ \w ->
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
              archivedCat = unsafeReconstructCategory CategoryFields {id = CategoryId 1, groupId = CategoryGroupId 1, name = "Old Category", archivedAt = Just archivedAt, sortOrder = 0, overspendOverride = Nothing, surplusOverride = Nothing}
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
      forAllShrink genWorld shrink $ \w ->
        let mb = worldBudget w
            plan = coverOverspentPlan w.wCategories mb
            oldAssignedFor cid = maybe zeroCents (.assigned) (find ((== cid) . (.categoryId)) mb.categoryMonths)
            totalCovered = mconcat
              [newAmt <> negateCents (oldAssignedFor cid) | (cid, newAmt) <- Map.toList plan.assignments]
        in totalCovered <= max zeroCents mb.readyToAssign

    it "keeps invariant 1 (budgetBalancesAccounts) once the plan is merged into this month's assignments" $
      forAllShrink genWorld shrink $ \w ->
        let mb = worldBudget w
            plan = coverOverspentPlan w.wCategories mb
            w' = applyPlan w (Map.toList plan.assignments)
        in worldBalances w'

    it "fully eliminates negative available for every originally overspent category once nothing is left uncovered" $
      forAllShrink genWorld shrink $ \w ->
        let mb = worldBudget w
            plan = coverOverspentPlan w.wCategories mb
        in plan.uncovered == zeroCents ==>
             let w' = applyPlan w (Map.toList plan.assignments)
                 mb' = worldBudget w'
                 -- 'coverOverspentPlan' only ever assigns to active categories
                 activeIds = [c.id | c <- w.wCategories, not (isArchivedCategory c)]
                 wasOverspentIds = [cm.categoryId | cm <- mb.categoryMonths, cm.categoryId `elem` activeIds, available cm < zeroCents]
             in conjoin
                  [ available cm' >= zeroCents
                  | cid <- wasOverspentIds
                  , Just cm' <- [find ((== cid) . (.categoryId)) mb'.categoryMonths]
                  ]

  describe "planMoveMoney (Track UX Step UX-4's move-money loop)" $ do
    it "rejects moving a category to itself" $
      forAllShrink genWorld shrink $ \w ->
        forAll (elements w.wCategories) $ \cat ->
          forAll genPositiveCents $ \amt ->
            planMoveMoney (MoveFromCategory cat.id) cat.id amt (worldBudget w) === Left MoveRequiresDistinctCategories

    it "MoveFromReadyToAssign only ever raises the target category's own assigned amount by amt" $
      forAllShrink genWorld shrink $ \w ->
        forAll (elements w.wCategories) $ \targetCat ->
          forAll genPositiveCents $ \amt ->
            planMoveMoney MoveFromReadyToAssign targetCat.id amt (worldBudget w)
              === Right [(targetCat.id, assignedIn w targetCat.id <> positiveCentsToCents amt)]

    it "MoveFromCategory moves amt directly between the two categories (total assigned, and so Ready to Assign, unchanged)" $
      forAllShrink genWorld shrink $ \w ->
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
      forAllShrink genWorld shrink $ \w ->
        forAll (elements w.wCategories) $ \targetCat ->
          forAll genPositiveCents $ \amt ->
            case planMoveMoney MoveFromReadyToAssign targetCat.id amt (worldBudget w) of
              Left _ -> property False -- unreachable: MoveFromReadyToAssign never fails
              Right plan -> property (worldBalances (applyPlan w plan))

    it "keeps invariant 1 (budgetBalancesAccounts) once a successful MoveFromCategory is applied" $
      forAllShrink genWorld shrink $ \w ->
        length w.wCategories >= 2 ==>
          forAll (elements w.wCategories) $ \srcCat ->
            forAll (elements (filter ((/= srcCat.id) . (.id)) w.wCategories)) $ \targetCat ->
              forAll genPositiveCents $ \amt ->
                case planMoveMoney (MoveFromCategory srcCat.id) targetCat.id amt (worldBudget w) of
                  Left _ -> property False -- unreachable: srcCat and targetCat are distinct
                  Right plan -> property (worldBalances (applyPlan w plan))

  describe "CreditCard envelope physics (Step SET-4 §5.1, integrated into rolloverMonthsWith — AUDIT SET4-01 fix)" $ do
    it "fully reserves a cash-backed purchase, debiting the spending category only once: r = s" $
      case creditCardFixture (cents 10000) (cents 3000) of
        Just (ccs, mb) -> do
          available <$> findCm ccs.spendingCat.id mb.categoryMonths `shouldBe` Just (cents 7000) -- 100.00 - 30.00, debited ONCE
          available <$> findCm ccs.paymentCat.id mb.categoryMonths `shouldBe` Just (cents 3000)
        Nothing -> expectationFailure "creditCardFixture should succeed for valid fixture input"

    it "only reserves the cash-backed portion of an overspent purchase, still debited once: r < s" $
      case creditCardFixture (cents 2000) (cents 5000) of
        Just (ccs, mb) -> do
          available <$> findCm ccs.spendingCat.id mb.categoryMonths `shouldBe` Just (cents (-3000)) -- 20.00 - 50.00, debited ONCE
          available <$> findCm ccs.paymentCat.id mb.categoryMonths `shouldBe` Just (cents 2000)
        Nothing -> expectationFailure "creditCardFixture should succeed for valid fixture input"

    it "reserves nothing at all when nothing was available before the purchase: r = 0" $
      case creditCardFixture zeroCents (cents 1000) of
        Just (ccs, mb) -> do
          available <$> findCm ccs.spendingCat.id mb.categoryMonths `shouldBe` Just (cents (-1000)) -- unmodified: just the purchase itself
          available <$> findCm ccs.paymentCat.id mb.categoryMonths `shouldBe` Just zeroCents
        Nothing -> expectationFailure "creditCardFixture should succeed for valid fixture input"

    it "carries the reservation forward across a month rollover, and settles it to zero once the card is paid off" $
      case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries", mkCategory (CategoryId 2) (CategoryGroupId 1) "Card Payment") of
        (Right checking, Right groceries, Right payment) ->
          let card = unsafeReconstructAccount AccountFields {id = AccountId 2, name = "ICS Visa", kind = CreditCardAccount payment.id, archivedAt = Nothing, iban = Nothing, lastReconciledAt = Nothing}
              accounts' = [checking, card]
              month1 = fromRight month1 (mkYearMonth 2026 6)
              month2 = nextYearMonth month1
              purchaseLine = TransactionLine groceries.id (negateCents (cents 3000)) :| []
              purchaseTx = mkSpendingTransaction (TransactionId 1) card.id (fromGregorian 2026 6 15) "Bol.com" Cleared purchaseLine Nothing
              assignments = [Assignment groceries.id month1 (cents 10000)]
          in case mkTransferPair (TransferId 1) (TransactionId 2, checking.id) (TransactionId 3, card.id) (fromGregorian 2026 7 5) Cleared (cents 3000) of
               Right (checkingLeg, cardLeg) ->
                 let txs = [purchaseTx, checkingLeg, cardLeg]
                     budgets = rolloverMonths accounts' [groceries.id, payment.id] [month1, month2] assignments txs
                     mb1 = budgetFor month1 budgets
                     mb2 = budgetFor month2 budgets
                 in do
                   available <$> findCm payment.id mb1.categoryMonths `shouldBe` Just (cents 3000)
                   (.carriedIn) <$> findCm payment.id mb2.categoryMonths `shouldBe` Just (cents 3000)
                   available <$> findCm payment.id mb2.categoryMonths `shouldBe` Just zeroCents
                   accountBalance card.id txs `shouldBe` zeroCents
               Left _ -> expectationFailure "mkTransferPair should succeed for two distinct accounts and a positive amount"
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "caps combined reservations across two CreditCard accounts sharing one spending category" $
      case ( mkAccount (AccountId 1) "Checking" CheckingAccount ""
           , mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries"
           , mkCategory (CategoryId 2) (CategoryGroupId 1) "Card A Payment"
           , mkCategory (CategoryId 3) (CategoryGroupId 1) "Card B Payment"
           ) of
        (Right checking, Right groceries, Right paymentA, Right paymentB) ->
          let cardA = unsafeReconstructAccount AccountFields {id = AccountId 2, name = "Card A", kind = CreditCardAccount paymentA.id, archivedAt = Nothing, iban = Nothing, lastReconciledAt = Nothing}
              cardB = unsafeReconstructAccount AccountFields {id = AccountId 3, name = "Card B", kind = CreditCardAccount paymentB.id, archivedAt = Nothing, iban = Nothing, lastReconciledAt = Nothing}
              accounts' = [checking, cardA, cardB]
              month' = fromRight month' (mkYearMonth 2026 6)
              lineA = TransactionLine groceries.id (negateCents (cents 7000)) :| []
              lineB = TransactionLine groceries.id (negateCents (cents 6000)) :| []
              txA = mkSpendingTransaction (TransactionId 1) cardA.id (fromGregorian 2026 6 10) "Supermarket" Cleared lineA Nothing
              txB = mkSpendingTransaction (TransactionId 2) cardB.id (fromGregorian 2026 6 20) "Supermarket" Cleared lineB Nothing
              assignments = [Assignment groceries.id month' (cents 10000)]
              mb = budgetFor month' (rolloverMonths accounts' [groceries.id, paymentA.id, paymentB.id] [month'] assignments [txA, txB])
          in do
            available <$> findCm paymentA.id mb.categoryMonths `shouldBe` Just (cents 7000)
            available <$> findCm paymentB.id mb.categoryMonths `shouldBe` Just (cents 3000) -- only 3000 of baseline left once A took its 7000
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "reserves nothing for a same-month purchase fully offset by a refund on the same card and category" $
      case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries", mkCategory (CategoryId 2) (CategoryGroupId 1) "Card Payment") of
        (Right checking, Right groceries, Right payment) ->
          let card = unsafeReconstructAccount AccountFields {id = AccountId 2, name = "ICS Visa", kind = CreditCardAccount payment.id, archivedAt = Nothing, iban = Nothing, lastReconciledAt = Nothing}
              accounts' = [checking, card]
              month' = fromRight month' (mkYearMonth 2026 6)
              purchaseLine = TransactionLine groceries.id (negateCents (cents 3000)) :| []
              refundLine = TransactionLine groceries.id (cents 3000) :| []
              purchaseTx = mkSpendingTransaction (TransactionId 1) card.id (fromGregorian 2026 6 10) "Bol.com" Cleared purchaseLine Nothing
              refundTx = mkSpendingTransaction (TransactionId 2) card.id (fromGregorian 2026 6 20) "Bol.com Refund" Cleared refundLine Nothing
              assignments = [Assignment groceries.id month' (cents 10000)]
              mb = budgetFor month' (rolloverMonths accounts' [groceries.id, payment.id] [month'] assignments [purchaseTx, refundTx])
          in available <$> findCm payment.id mb.categoryMonths `shouldBe` Just zeroCents
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "never reserves more than the purchase's own magnitude" $
      forAll genCreditCardScenario $ \ccs ->
        let mb = budgetFor ccs.month (rolloverMonths ccs.accounts [ccs.spendingCat.id, ccs.paymentCat.id] [ccs.month] [Assignment ccs.spendingCat.id ccs.month ccs.assignedAmt] [ccs.purchaseTx])
        in property (maybe False ((<= ccs.purchaseAmt) . available) (findCm ccs.paymentCat.id mb.categoryMonths))

  describe "generalized Invariant 1 with CreditCard accounts (Step SET-4 §5.1, AUDIT SET4-01 / T71-02)" $
    it "sum(available) + RTA == onBudgetBalanceTotal + cumulative envelope deltas, every month, across a purchase and a later payoff" $
      forAll genMultiMonthCardScenario $ \s ->
        let budgetsWithDeltas =
              rolloverMonthsWithDeltas
                (const defaultCategoryRolloverPolicy)
                s.mmAccounts
                [s.mmSpendingCat.id, s.mmPaymentCat.id]
                [s.mmMonth1, s.mmMonth2]
                s.mmAssignments
                s.mmTxs
            cumulativeDeltas = cumulativeDeltaTotals budgetsWithDeltas
            txsThrough m = filter ((<= m) . dayToYearMonth . (.date)) s.mmTxs
            holdsFor (mb, _) cum =
              onBudgetBalanceTotal s.mmAccounts (txsThrough mb.month) <> cum
                == foldMap available mb.categoryMonths <> mb.readyToAssign
        in property (all (uncurry holdsFor) (zip budgetsWithDeltas cumulativeDeltas))

  describe "savingsGroupParity (Step SET-4 §5.2: Dutch Spaarpotjes parity)" $ do
    it "reports an exact match when savings account balances equal the savings category group's available total" $
      case (mkAccount (AccountId 1) "Spaarrekening" SavingsAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Vakantie") of
        (Right acc, Right cat) ->
          let txs = [mkInflowTransaction (TransactionId 1) acc.id (fromGregorian 2026 1 1) "Opening" Cleared (cents 50000) Nothing]
              cm = CategoryMonth cat.id january2026 (cents 50000) zeroCents zeroCents -- available = 50000
              mb = MonthlyBudget january2026 [cm] zeroCents
          in savingsGroupParity [acc] txs (CategoryGroupId 1) [cat] mb `shouldBe` (cents 50000, cents 50000, zeroCents)
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "reports the exact mismatch when the accounts and the envelopes disagree" $
      case (mkAccount (AccountId 1) "Spaarrekening" SavingsAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Vakantie") of
        (Right acc, Right cat) ->
          let txs = [mkInflowTransaction (TransactionId 1) acc.id (fromGregorian 2026 1 1) "Opening" Cleared (cents 80000) Nothing]
              cm = CategoryMonth cat.id january2026 (cents 50000) zeroCents zeroCents -- available = 50000, but the account holds 80000
              mb = MonthlyBudget january2026 [cm] zeroCents
          in savingsGroupParity [acc] txs (CategoryGroupId 1) [cat] mb `shouldBe` (cents 80000, cents 50000, cents 30000)
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "ignores a non-Savings account and a category outside the given group" $
      case ( mkAccount (AccountId 1) "Checking" CheckingAccount ""
           , mkAccount (AccountId 2) "Spaarrekening" SavingsAccount ""
           , mkCategory (CategoryId 1) (CategoryGroupId 1) "Vakantie"
           , mkCategory (CategoryId 2) (CategoryGroupId 2) "Groceries"
           ) of
        (Right checking, Right savings, Right vakantie, Right groceries) ->
          let txs =
                [ mkInflowTransaction (TransactionId 1) checking.id (fromGregorian 2026 1 1) "Salary" Cleared (cents 999900) Nothing
                , mkInflowTransaction (TransactionId 2) savings.id (fromGregorian 2026 1 1) "Opening" Cleared (cents 5000) Nothing
                ]
              cmVakantie = CategoryMonth vakantie.id january2026 (cents 5000) zeroCents zeroCents
              cmGroceries = CategoryMonth groceries.id january2026 (cents 999900) zeroCents zeroCents
              mb = MonthlyBudget january2026 [cmVakantie, cmGroceries] zeroCents
          in savingsGroupParity [checking, savings] txs (CategoryGroupId 1) [vakantie, groceries] mb `shouldBe` (cents 5000, cents 5000, zeroCents)
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

    it "ignores an archived category within the group, and an archived Savings account (AUDIT SET4-03)" $
      case (mkAccount (AccountId 1) "Spaarrekening" SavingsAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Vakantie", mkCategory (CategoryId 2) (CategoryGroupId 1) "Oude Auto") of
        (Right acc, Right vakantie, Right oldCat) ->
          let archivedAcc = unsafeReconstructAccount AccountFields {id = acc.id, name = acc.name, kind = SavingsAccount, archivedAt = Just (UTCTime (fromGregorian 2026 1 1) 0), iban = Nothing, lastReconciledAt = Nothing}
              archivedCat = unsafeReconstructCategory CategoryFields {id = oldCat.id, groupId = oldCat.groupId, name = oldCat.name, archivedAt = Just (UTCTime (fromGregorian 2026 1 1) 0), sortOrder = 0, overspendOverride = Nothing, surplusOverride = Nothing}
              txs = [mkInflowTransaction (TransactionId 1) acc.id (fromGregorian 2026 1 1) "Opening" Cleared (cents 50000) Nothing]
              cmVakantie = CategoryMonth vakantie.id january2026 (cents 50000) zeroCents zeroCents
              cmOld = CategoryMonth oldCat.id january2026 (cents 999900) zeroCents zeroCents
              mb = MonthlyBudget january2026 [cmVakantie, cmOld] zeroCents
          in savingsGroupParity [archivedAcc] txs (CategoryGroupId 1) [vakantie, archivedCat] mb `shouldBe` (zeroCents, cents 50000, negateCents (cents 50000))
        _ -> expectationFailure "mkAccount/mkCategory should succeed for valid input"

-- | A minimal, concrete Step SET-4 §5.1 scenario: one 'Checking'
-- account, one 'CreditCard' account linked to its own dedicated
-- payment category, and a single purchase against an ordinary spending
-- category — used by both the concrete @r = s@\/@r \< s@\/@r = 0@
-- assertions above (via 'creditCardFixture') and 'genCreditCardScenario'
-- below.
data CreditCardScenario = CreditCardScenario
  { accounts    :: [Account]
  , spendingCat :: Category
  , paymentCat  :: Category
  , month       :: YearMonth
  , assignedAmt :: Cents
  , purchaseAmt :: Cents -- ^ always > 0; the purchase itself is -purchaseAmt
  , purchaseTx  :: Transaction
  } deriving stock (Show)

-- | Builds a 'CreditCardScenario' with @assignedAmt@ assigned to the
-- spending category (hence also its @available@ before the purchase,
-- since it starts with no other activity) and a @purchaseAmt@-sized
-- card purchase against it, then returns both it and the single-month
-- 'MonthlyBudget' 'rolloverMonths' produces for it (the credit-card
-- envelope law, AUDIT SET4-01, now lives inside that fold itself,
-- rather than as a separate post-hoc pass over a bare 'CategoryMonth'
-- list) — 'Nothing' only on the unreachable 'mkAccount'\/'mkCategory'
-- failure branch (every name here is a fixed, valid literal).
creditCardFixture :: Cents -> Cents -> Maybe (CreditCardScenario, MonthlyBudget)
creditCardFixture assignedAmt purchaseAmt =
  case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries", mkCategory (CategoryId 2) (CategoryGroupId 1) "Card Payment") of
    (Right checking, Right groceries, Right payment) ->
      let card = unsafeReconstructAccount AccountFields {id = AccountId 2, name = "ICS Visa", kind = CreditCardAccount payment.id, archivedAt = Nothing, iban = Nothing, lastReconciledAt = Nothing}
          accounts' = [checking, card]
          line = TransactionLine groceries.id (negateCents purchaseAmt) :| []
          tx = mkSpendingTransaction (TransactionId 1) card.id (fromGregorian 2026 6 15) "Bol.com" Cleared line Nothing
          assignments = [Assignment groceries.id month' assignedAmt]
          month' = fromRight month' (mkYearMonth 2026 6)
          mb = budgetFor month' (rolloverMonths accounts' [groceries.id, payment.id] [month'] assignments [tx])
          ccs = CreditCardScenario accounts' groceries payment month' assignedAmt purchaseAmt tx
      in Just (ccs, mb)
    _ -> Nothing

-- | Finds a category's 'CategoryMonth' by id in an already-built list
-- — a plain lookup, not a law under test, so it's kept total the same
-- "recurse on the unreachable branch" way as this file's other fixtures
-- rather than worth its own property.
findCm :: CategoryId -> [CategoryMonth] -> Maybe CategoryMonth
findCm cid = find ((== cid) . (.categoryId))

-- | Like 'creditCardFixture', but with QuickCheck-generated amounts —
-- the @r = s@\/@r \< s@\/@r = 0@ cases above are all reachable from a
-- wide enough range on both axes.
genCreditCardScenario :: Gen CreditCardScenario
genCreditCardScenario = do
  assignedAmt <- cents <$> choose (0, 100000)
  purchaseAmt <- cents <$> choose (1, 100000)
  case creditCardFixture assignedAmt purchaseAmt of
    Just (ccs, _) -> pure ccs
    Nothing       -> genCreditCardScenario -- unreachable: every name in creditCardFixture is a fixed, valid literal

-- | A two-month Step SET-4 §5.1 scenario (the same 'Checking'\/'CreditCard'\/
-- category shape as 'CreditCardScenario'): a card purchase in @month1@,
-- optionally followed by a @Checking -> CreditCard@ payoff transfer in
-- @month2@ — used by the generalized-Invariant-1 QuickCheck property
-- above, which folds both months through 'rolloverMonths' at once.
data MultiMonthCardScenario = MultiMonthCardScenario
  { mmAccounts    :: [Account]
  , mmSpendingCat :: Category
  , mmPaymentCat  :: Category
  , mmMonth1      :: YearMonth
  , mmMonth2      :: YearMonth
  , mmAssignments :: [Assignment]
  , mmTxs         :: [Transaction]
  } deriving stock (Show)

-- | Builds a 'MultiMonthCardScenario'. @payoffAmt@ is capped by the
-- caller ('genMultiMonthCardScenario') at what @month1@'s purchase
-- actually reserves, so the payment category's own 'available' never
-- needs to go negative (which would otherwise trip its default
-- 'StrictRtaReset' policy and reset it to 'zeroCents', breaking the
-- simple "available(paymentCat) == outstanding reservation" reading the
-- property above relies on) — 'Nothing' only on the unreachable
-- 'mkAccount'\/'mkCategory'\/'mkTransferPair' failure branches (every
-- name here is either a fixed, valid literal, or a strictly positive
-- @payoffAmt@ into two already-distinct accounts).
multiMonthCardFixture :: Cents -> Cents -> Cents -> Maybe MultiMonthCardScenario
multiMonthCardFixture assignedAmt purchaseAmt payoffAmt =
  case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries", mkCategory (CategoryId 2) (CategoryGroupId 1) "Card Payment") of
    (Right checking, Right groceries, Right payment) ->
      let card = unsafeReconstructAccount AccountFields {id = AccountId 2, name = "ICS Visa", kind = CreditCardAccount payment.id, archivedAt = Nothing, iban = Nothing, lastReconciledAt = Nothing}
          accounts' = [checking, card]
          month1' = fromRight month1' (mkYearMonth 2026 6)
          month2' = nextYearMonth month1'
          purchaseLine = TransactionLine groceries.id (negateCents purchaseAmt) :| []
          purchaseTx = mkSpendingTransaction (TransactionId 1) card.id (fromGregorian 2026 6 15) "Bol.com" Cleared purchaseLine Nothing
          assignments' = [Assignment groceries.id month1' assignedAmt]
      in if payoffAmt == zeroCents
           then Just (MultiMonthCardScenario accounts' groceries payment month1' month2' assignments' [purchaseTx])
           else case mkTransferPair (TransferId 1) (TransactionId 2, checking.id) (TransactionId 3, card.id) (fromGregorian 2026 7 5) Cleared payoffAmt of
                  Right (checkingLeg, cardLeg) -> Just (MultiMonthCardScenario accounts' groceries payment month1' month2' assignments' [purchaseTx, checkingLeg, cardLeg])
                  Left _ -> Nothing -- unreachable: checking.id /= card.id and payoffAmt > zeroCents here
    _ -> Nothing

genMultiMonthCardScenario :: Gen MultiMonthCardScenario
genMultiMonthCardScenario = do
  assignedAmt <- cents <$> choose (0, 100000)
  purchaseAmt <- cents <$> choose (1, 100000)
  let reserved = min purchaseAmt (max zeroCents assignedAmt)
  payoffAmt <- cents <$> choose (0, centsValue reserved)
  maybe genMultiMonthCardScenario pure (multiMonthCardFixture assignedAmt purchaseAmt payoffAmt) -- Nothing is unreachable: see multiMonthCardFixture's own Haddock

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

-- | Every month's envelope deltas, summed over all months so far.
cumulativeDeltaTotals :: [(MonthlyBudget, Map.Map CategoryId Cents)] -> [Cents]
cumulativeDeltaTotals = drop 1 . scanl (\acc (_, d) -> acc <> mconcat (Map.elems d)) zeroCents

-- | Generalized invariant 1: at the end of every month, the money in
-- the on-budget accounts plus every credit-card reservation made so far
-- equals what's in the envelopes plus Ready to Assign. Without cards
-- the deltas are all zero and this is plain invariant 1.
balancesEveryMonth :: (CategoryId -> CategoryRolloverPolicy) -> MultiMonthWorld -> Property
balancesEveryMonth policyFor w =
  conjoin (zipWith balancesAt budgets (cumulativeDeltaTotals budgets))
  where
    budgets =
      rolloverMonthsWithDeltas policyFor w.mmwAccounts (map (.id) w.mmwCategories) w.mmwMonths w.mmwAssignments w.mmwTransactions
    balancesAt (mb, _) cumulative =
      let txsUpTo = filter ((<= mb.month) . dayToYearMonth . (.date)) w.mmwTransactions
      in onBudgetBalanceTotal w.mmwAccounts txsUpTo <> cumulative
           === foldMap available mb.categoryMonths <> mb.readyToAssign

-- | Invariant 1 (the ledger balances), re-derived straight from
-- whichever 'World' is passed in — the same check the top-level
-- @budgetBalancesAccounts@ @describe@ block runs, factored out so
-- 'planMoveMoney''s own properties can run it again after applying a
-- plan.
worldBalances :: World -> Bool
worldBalances w =
  budgetBalancesAccounts w.wAccounts (worldBudget w).categoryMonths (worldBudget w).readyToAssign w.wTransactions

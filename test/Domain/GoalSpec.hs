module Domain.GoalSpec (spec) where

import Data.Either (fromRight)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime (UTCTime), fromGregorian)
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget (..), budgetBalancesAccounts, buildCategoryMonth, readyToAssign)
import Domain.Category (Category, CategoryFields (..), isArchivedCategory, unsafeReconstructCategory)
import Domain.Error (DomainError (GoalTargetMustBePositive, InvalidGoalTargetMonth))
import Domain.Gen (World (..), genPositiveCents, genWorld)
import Domain.Goal
import Domain.Recurring (RecurringRule, RecurringRuleFields (..), mkRecurringSchedule, unsafeReconstructRecurringRule)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

jan2026 :: YearMonth
jan2026 = fromRight jan2026 (mkYearMonth 2026 1)

-- | Same "recurse on the unreachable Left" convention as
-- 'Domain.Gen.genPositiveCents' — every literal passed here is already
-- strictly positive, so the 'Left' branch never actually fires.
unsafePositive :: Cents -> PositiveCents
unsafePositive c = fromMaybe (unsafePositive (cents 1)) (mkPositiveCents c)

spec :: Spec
spec = do
  describe "goalUnderfunded (MonthlyFundingGoal: assign at least T every month)" $ do
    it "asks for the shortfall against this month's own assigned amount" $
      let cm = CategoryMonth (CategoryId 1) jan2026 (cents 1000) zeroCents zeroCents
          goal = MonthlyFundingGoal (unsafePositive (cents 4000))
      in goalUnderfunded jan2026 cm goal `shouldBe` cents 3000

    it "asks for nothing once assigned already meets the target" $
      let cm = CategoryMonth (CategoryId 1) jan2026 (cents 5000) zeroCents zeroCents
          goal = MonthlyFundingGoal (unsafePositive (cents 4000))
      in goalUnderfunded jan2026 cm goal `shouldBe` zeroCents

  describe "goalUnderfunded (TargetBalanceGoal: top up until available >= T)" $ do
    it "asks for the shortfall against available, not bare assigned" $
      let cm = CategoryMonth (CategoryId 1) jan2026 (cents 1000) (cents (-200)) (cents 500) -- available = 500 + 1000 - 200 = 1300
          goal = TargetBalanceGoal (unsafePositive (cents 2000))
      in goalUnderfunded jan2026 cm goal `shouldBe` cents 700

    it "asks for nothing once available already meets or exceeds the target" $
      let cm = CategoryMonth (CategoryId 1) jan2026 (cents 3000) zeroCents zeroCents
          goal = TargetBalanceGoal (unsafePositive (cents 2000))
      in goalUnderfunded jan2026 cm goal `shouldBe` zeroCents

  describe "goalUnderfunded (TargetByMonthGoal: sinking fund to T by targetYm)" $ do
    it "k=1, due this very month: asks for the whole remaining shortfall at once" $
      let cm = CategoryMonth (CategoryId 1) jan2026 zeroCents zeroCents zeroCents
          goal = TargetByMonthGoal (unsafePositive (cents 12000)) jan2026
      in goalUnderfunded jan2026 cm goal `shouldBe` cents 12000

    it "k=3, three months out inclusive: ceiling-divides the remaining shortfall evenly" $
      let targetYm = nextYearMonth (nextYearMonth jan2026) -- Jan -> Feb -> Mar: k = diffMonths(Mar,Jan) + 1 = 3
          cm = CategoryMonth (CategoryId 1) jan2026 zeroCents zeroCents zeroCents
          goal = TargetByMonthGoal (unsafePositive (cents 10000)) targetYm
      in goalUnderfunded jan2026 cm goal `shouldBe` cents 3334 -- ceil(10000 / 3)

    it "rounds the per-month installment up, never down, so the final month is never short by a cent" $
      let targetYm = nextYearMonth jan2026 -- k = 2
          cm = CategoryMonth (CategoryId 1) jan2026 zeroCents zeroCents zeroCents
          goal = TargetByMonthGoal (unsafePositive (cents 101)) targetYm
      in goalUnderfunded jan2026 cm goal `shouldBe` cents 51 -- ceil(101 / 2) = 51, not 50

    it "already-assigned this month's own installment reduces what's still asked for" $
      let targetYm = jan2026 -- k = 1
          cm = CategoryMonth (CategoryId 1) jan2026 (cents 12000) zeroCents zeroCents
          goal = TargetByMonthGoal (unsafePositive (cents 12000)) targetYm
      in goalUnderfunded jan2026 cm goal `shouldBe` zeroCents

    it "a carried-in balance and this month's activity both count toward the target before the installment is computed" $
      let targetYm = jan2026 -- k = 1
          cm = CategoryMonth (CategoryId 1) jan2026 zeroCents (cents (-1000)) (cents 3000) -- base = 3000 - 1000 = 2000
          goal = TargetByMonthGoal (unsafePositive (cents 5000)) targetYm
      in goalUnderfunded jan2026 cm goal `shouldBe` cents 3000 -- 5000 - 2000 base, k=1

    it "past-due (targetYm already behind the viewed month) still clamps k to 1, never dividing by zero or a negative count" $
      let cm = CategoryMonth (CategoryId 1) jan2026 zeroCents zeroCents zeroCents
          goal = TargetByMonthGoal (unsafePositive (cents 5000)) (prevYearMonth jan2026)
      in goalUnderfunded jan2026 cm goal `shouldBe` cents 5000

    it "AUDIT-36: k=12 near maxBound never wraps Int64 in the ceiling division (ceilDivInt64 ~= (a+b-1) `div` b overflows here)" $
      let targetYm = foldr ($) jan2026 (replicate 11 nextYearMonth) -- k = diffMonths + 1 = 12
          cm = CategoryMonth (CategoryId 1) jan2026 zeroCents zeroCents zeroCents
          target = cents (maxBound - 2)
          goal = TargetByMonthGoal (unsafePositive target) targetYm
      in goalUnderfunded jan2026 cm goal `shouldSatisfy` (> zeroCents)

  describe "mkCategoryGoal (the storage/form row -> CategoryGoal seal)" $ do
    it "accepts a well-formed target_by_month row" $
      mkCategoryGoal TargetByMonth (cents 5000) (Just 2026) (Just 6)
        `shouldBe` TargetByMonthGoal (unsafePositive (cents 5000)) <$> mkYearMonth 2026 6

    it "rejects a non-positive target" $
      mkCategoryGoal MonthlyFunding zeroCents Nothing Nothing `shouldBe` Left GoalTargetMustBePositive

    it "rejects target_by_month with a missing target month" $
      mkCategoryGoal TargetByMonth (cents 5000) Nothing Nothing `shouldBe` Left InvalidGoalTargetMonth

    it "rejects a non-target_by_month kind that still carries a target month" $
      mkCategoryGoal MonthlyFunding (cents 5000) (Just 2026) (Just 6) `shouldBe` Left InvalidGoalTargetMonth

  describe "fundUnderfundedGoals (composition with an active recurring rule sharing the category)" $ do
    it "funds to the recurring rule's need when it's the larger of the two, never their sum" $
      let cid = CategoryId 1
          cat = testCategory cid
          cm = CategoryMonth cid jan2026 zeroCents zeroCents zeroCents
          goal = MonthlyFundingGoal (unsafePositive (cents 3000)) -- goal asks for 3000
          rule = testRule cid (cents 5000) -- recurring rule asks for 5000/month
          goals = Map.singleton cid goal
          plan = fundUnderfundedGoals jan2026 [cat] goals [cm] [rule]
      in plan `shouldBe` Map.singleton cid (cents 5000) -- not 3000 + 5000

    it "funds to the goal's own need when it's the larger of the two, never their sum" $
      let cid = CategoryId 1
          cat = testCategory cid
          cm = CategoryMonth cid jan2026 zeroCents zeroCents zeroCents
          goal = MonthlyFundingGoal (unsafePositive (cents 8000)) -- goal asks for 8000
          rule = testRule cid (cents 1500) -- recurring rule asks for only 1500/month
          goals = Map.singleton cid goal
          plan = fundUnderfundedGoals jan2026 [cat] goals [cm] [rule]
      in plan `shouldBe` Map.singleton cid (cents 8000) -- not 8000 + 1500

    it "never writes an entry for a category whose need is already fully met" $
      let cid = CategoryId 1
          cat = testCategory cid
          cm = CategoryMonth cid jan2026 (cents 3000) zeroCents zeroCents
          goal = MonthlyFundingGoal (unsafePositive (cents 3000))
          goals = Map.singleton cid goal
          plan = fundUnderfundedGoals jan2026 [cat] goals [cm] []
      in plan `shouldBe` Map.empty

    it "skips an archived category entirely, even if it still carries a goal row" $
      let cid = CategoryId 1
          cat = archivedCopy (testCategory cid)
          cm = CategoryMonth cid jan2026 zeroCents zeroCents zeroCents
          goal = MonthlyFundingGoal (unsafePositive (cents 3000))
          goals = Map.singleton cid goal
          plan = fundUnderfundedGoals jan2026 [cat] goals [cm] []
      in plan `shouldBe` Map.empty

  describe "fundUnderfundedGoals (GOAL-1: idempotent, zeroes underfunded, skips archived, preserves invariant 1)" $ do
    it "every category a goal names is fully funded (goalUnderfunded <= 0) once the plan is applied" $
      forAllShrink genWorld shrink $ \w ->
        forAll (goalsFor w.wCategories w.wMonth) $ \goals ->
          let mb = worldBudget w
              plan = fundUnderfundedGoals w.wMonth w.wCategories goals mb.categoryMonths []
              w' = applyPlan w (Map.toList plan)
              mb' = worldBudget w'
          in conjoin
               [ property (goalUnderfunded w.wMonth cm' goal <= zeroCents)
               | (cid, goal) <- Map.toList goals
               , Just cm' <- [find ((== cid) . (.categoryId)) mb'.categoryMonths]
               ]

    it "is idempotent: applying the plan and asking again always returns Map.empty" $
      forAllShrink genWorld shrink $ \w ->
        forAll (goalsFor w.wCategories w.wMonth) $ \goals ->
          let mb = worldBudget w
              plan = fundUnderfundedGoals w.wMonth w.wCategories goals mb.categoryMonths []
              w' = applyPlan w (Map.toList plan)
              mb' = worldBudget w'
          in fundUnderfundedGoals w.wMonth w.wCategories goals mb'.categoryMonths [] === Map.empty

    it "never touches an archived category even if it still carries a goal" $
      forAllShrink genWorld shrink $ \w ->
        not (null w.wCategories) ==>
          forAll (elements w.wCategories) $ \cat ->
            forAll genPositiveCents $ \t ->
              let categories' = archivedCopy cat : filter ((/= cat.id) . (.id)) w.wCategories
                  goals = Map.singleton cat.id (MonthlyFundingGoal t)
                  mb = worldBudget w
                  plan = fundUnderfundedGoals w.wMonth categories' goals mb.categoryMonths []
              in property (Map.notMember cat.id plan)

    it "keeps invariant 1 (budgetBalancesAccounts) once the plan is merged into this month's assignments" $
      forAllShrink genWorld shrink $ \w ->
        forAll (goalsFor w.wCategories w.wMonth) $ \goals ->
          let mb = worldBudget w
              plan = fundUnderfundedGoals w.wMonth w.wCategories goals mb.categoryMonths []
              w' = applyPlan w (Map.toList plan)
          in worldBalances w'

-- | A goal, in every one of the three shapes, for the given month — a
-- 'TargetByMonthGoal''s own target month is always @0..6@ months out,
-- exercising both "due this very month" and comfortably-ahead cases.
genGoalFor :: YearMonth -> Gen CategoryGoal
genGoalFor ym = do
  t <- genPositiveCents
  oneof
    [ pure (MonthlyFundingGoal t)
    , pure (TargetBalanceGoal t)
    , do
        delta <- choose (0, 6)
        pure (TargetByMonthGoal t (advanceMonths delta ym))
    ]
  where
    advanceMonths :: Int -> YearMonth -> YearMonth
    advanceMonths n = foldr (.) id (replicate n nextYearMonth)

-- | Every active one of @categories@ carries its own, independently
-- generated goal — the GOAL-1 properties above all want a goal on every
-- category a plan may fund, not just a sparse subset (archived ones are
-- never funded, which has its own property above).
goalsFor :: [Category] -> YearMonth -> Gen (Map CategoryId CategoryGoal)
goalsFor categories ym = Map.fromList <$> traverse (\c -> (,) c.id <$> genGoalFor ym) (filter (not . isArchivedCategory) categories)

testCategory :: CategoryId -> Category
testCategory cid =
  unsafeReconstructCategory
    CategoryFields {id = cid, groupId = CategoryGroupId 1, name = "Test Category", archivedAt = Nothing, sortOrder = 1, overspendOverride = Nothing, surplusOverride = Nothing}

-- | An active (never archived), monthly recurring rule on @cid@ for
-- @amt@ a month — same "recurse on the unreachable Left" convention as
-- 'Domain.RecurringSpec.testRule', trimmed to the one cadence/fixed
-- combination these composition tests need.
testRule :: CategoryId -> Cents -> RecurringRule
testRule cid amt =
  unsafeReconstructRecurringRule
    RecurringRuleFields
      { id = RecurringRuleId 1
      , name = "Rule"
      , payeeMatch = "Payee"
      , categoryId = cid
      , amount = unsafePositive amt
      , schedule = schedule
      , expectedDay = day
      , isFixedObligation = False
      , archivedAt = Nothing
      }
  where
    schedule = fromRight schedule (mkRecurringSchedule CadenceMonthly Nothing)
    day = fromRight day (mkDayOfMonth 1)

-- | An archived copy of @cat@ — the raw constructor stays hidden, same
-- reasoning as 'Domain.RecurringSpec.archivedCopy'.
archivedCopy :: Category -> Category
archivedCopy cat =
  unsafeReconstructCategory
    CategoryFields
      { id = cat.id
      , groupId = cat.groupId
      , name = cat.name
      , archivedAt = Just someUtcTime
      , sortOrder = cat.sortOrder
      , overspendOverride = cat.overspendOverride
      , surplusOverride = cat.surplusOverride
      }

someUtcTime :: UTCTime
someUtcTime = UTCTime (fromGregorian 2026 1 1) 0

-- | The 'MonthlyBudget' a 'World' already represents — same derivation
-- as 'Domain.BudgetSpec.worldBudget'.
worldBudget :: World -> MonthlyBudget
worldBudget w =
  MonthlyBudget
    w.wMonth
    [buildCategoryMonth w.wAccounts c.id w.wMonth zeroCents w.wAssignments w.wTransactions | c <- w.wCategories]
    (readyToAssign zeroCents w.wAccounts w.wMonth w.wAssignments w.wTransactions)

-- | Replaces (never appends to) @w@'s own this-month assignment row for
-- every category @plan@ names, then re-checks invariant 1 over the
-- result — same as 'Domain.BudgetSpec.applyPlan'.
applyPlan :: World -> [(CategoryId, Cents)] -> World
applyPlan w plan =
  w {wAssignments = [a | a <- w.wAssignments, a.month /= w.wMonth || notElem a.categoryId planCids] ++ newRows}
  where
    planCids = map fst plan
    newRows = [Assignment cid w.wMonth amt | (cid, amt) <- plan]

-- | Invariant 1 (the ledger balances), re-derived straight from
-- whichever 'World' is passed in — same as 'Domain.BudgetSpec.worldBalances'.
worldBalances :: World -> Bool
worldBalances w =
  budgetBalancesAccounts w.wAccounts (worldBudget w).categoryMonths (worldBudget w).readyToAssign w.wTransactions

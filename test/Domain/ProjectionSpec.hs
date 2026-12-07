module Domain.ProjectionSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Time (Day, fromGregorian, gregorianMonthLength, toGregorian)
import Domain.Account (Account, isOnBudget, mkAccount)
import Domain.Budget (budgetFor, monthsThrough, rolloverMonths)
import Domain.Category (Category)
import Domain.Error (DomainError (..))
import Domain.Gen (World (..), genAccount, genDayIn, genWorld, genYearMonth)
import Domain.Percentage (BasisPoints, mkRawBasisPoints, zeroBp)
import Domain.Projection
import Domain.Recurring (clampDayInMonth)
import Domain.Transaction (Transaction, mkInflowTransaction)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

day1 :: Day
day1 = fromGregorian 2026 1 1

genDayOfMonth :: Gen DayOfMonth
genDayOfMonth = do
  d <- choose (1, 31)
  case mkDayOfMonth d of
    Right dom -> pure dom
    Left _    -> genDayOfMonth -- unreachable: d is already in [1,31]

-- | A valid 'ForecastEvent' on one of @accounts@, restricted to
-- 'PlannedInflow'\/'PlannedExpense' (every 'PlannedTransfer' case is
-- exercised separately, by 'genF3Case') — retries on the unreachable
-- 'Left' branch rather than crashing (see "Domain.Gen"'s header).
genSimpleForecastEvent :: ScenarioId -> [Account] -> [Category] -> Gen ForecastEvent
genSimpleForecastEvent sid accounts categories = do
  acc <- elements accounts
  let onBudgetCats = if isOnBudget acc then categories else []
  action <-
    if null onBudgetCats
      then pure PlannedInflow
      else oneof [pure PlannedInflow, PlannedExpense . (.id) <$> elements onBudgetCats]
  amt <- choose (1, 1000000)
  cadence <- elements [minBound .. maxBound]
  start <- genDayIn =<< genYearMonth
  dom <- genDayOfMonth
  let draft = ForecastEventDraft "Event" action (cents amt) cadence start Nothing dom
  case mkForecastEvent (ForecastEventId 0) sid acc Nothing draft of
    Right ev -> pure ev
    Left _   -> genSimpleForecastEvent sid accounts categories -- unreachable: this draft/account/action is always valid

blankScenario :: [ForecastEvent] -> ForecastScenario
blankScenario events =
  ForecastScenario
    { id = ScenarioId 1
    , name = "Base"
    , isBaseline = True
    , excludeDiscretionary = False
    , events = events
    , ruleOverrides = Map.empty
    , accountRates = Map.empty
    }

spec :: Spec
spec = do
  pureMathSpec
  smartConstructorSpec
  inFlightCutoffSpec
  invariantSpec

-- * Pure math (§6.1.1 concrete examples)

pureMathSpec :: Spec
pureMathSpec = describe "applyMonthlyGrowth / emergencyRunwayTenths (§6.1.1 concrete examples)" $ do
  it "EUR 10,000.00 at +12.00%/yr yields +EUR 100.00/month, and the mirror negative balance yields -EUR 100.00" $ do
    applyMonthlyGrowth (cents 1000000) (mkRawBasisPoints 1200) `shouldBe` cents 10000
    applyMonthlyGrowth (cents (-1000000)) (mkRawBasisPoints 1200) `shouldBe` cents (-10000)

  it "a 0bp rate always yields zeroCents, for any balance" $
    property $ \bal -> applyMonthlyGrowth bal zeroBp == zeroCents

  it "F-6: emergencyRunwayTenths is Nothing whenever the fixed baseline is <= zeroCents" $ do
    emergencyRunwayTenths (cents 100000) zeroCents `shouldBe` Nothing
    emergencyRunwayTenths (cents 100000) (cents (-1)) `shouldBe` Nothing

  it "emergencyRunwayTenths computes tenths-of-a-month exactly: EUR 1,000.00 liquid / EUR 250.00 fixed = 4.0 months" $
    emergencyRunwayTenths (cents 100000) (cents 25000) `shouldBe` Just 40

-- * Smart constructors (§6.1.1 concrete rejections)

smartConstructorSpec :: Spec
smartConstructorSpec = describe "mkForecastEvent / mkAccountGrowthRate (§6.1.1 concrete rejections)" $ do
  it "rejects every structurally-invalid draft/action combination, and accepts the valid ones" $
    case ( mkAccount (AccountId 1) "Checking" Checking ""
         , mkAccount (AccountId 2) "Savings" Savings ""
         , mkAccount (AccountId 3) "Investments" Tracking ""
         , mkDayOfMonth 15
         ) of
      (Right checkingAcc, Right savingsAcc, Right trackingAcc, Right dom) -> do
        let validDraft action = ForecastEventDraft "Event" action (cents 1000) ForecastMonthly day1 Nothing dom

        mkForecastEvent (ForecastEventId 1) (ScenarioId 1) checkingAcc Nothing
          (ForecastEventDraft "Event" PlannedInflow (cents 0) ForecastMonthly day1 Nothing dom)
          `shouldBe` Left RecurringAmountMustBePositive

        mkForecastEvent (ForecastEventId 1) (ScenarioId 1) checkingAcc Nothing
          (ForecastEventDraft "   " PlannedInflow (cents 1000) ForecastMonthly day1 Nothing dom)
          `shouldBe` Left (EmptyName "forecast event")

        mkForecastEvent (ForecastEventId 1) (ScenarioId 1) checkingAcc Nothing
          (ForecastEventDraft "Re\tnt" PlannedInflow (cents 1000) ForecastMonthly day1 Nothing dom)
          `shouldBe` Left (InvalidCharacters "forecast event")

        mkForecastEvent (ForecastEventId 1) (ScenarioId 1) checkingAcc Nothing
          (ForecastEventDraft "Event" PlannedInflow (cents 1000) ForecastMonthly day1 (Just (fromGregorian 2025 12 31)) dom)
          `shouldBe` Left ForecastEventEndBeforeStart

        mkForecastEvent (ForecastEventId 1) (ScenarioId 1) trackingAcc Nothing
          (validDraft (PlannedExpense (CategoryId 1)))
          `shouldBe` Left CategorizedTransactionRequiresOnBudgetAccount

        mkForecastEvent (ForecastEventId 1) (ScenarioId 1) checkingAcc (Just checkingAcc)
          (validDraft (PlannedTransfer checkingAcc.id))
          `shouldBe` Left TransferRequiresDistinctAccounts

        mkForecastEvent (ForecastEventId 1) (ScenarioId 1) checkingAcc (Just trackingAcc)
          (validDraft (PlannedTransfer trackingAcc.id))
          `shouldBe` Left TransferRequiresMatchingBudgetStatus

        mkForecastEvent (ForecastEventId 1) (ScenarioId 1) checkingAcc Nothing
          (validDraft (PlannedTransfer savingsAcc.id))
          `shouldBe` Left (UnknownAccountId savingsAcc.id)

        case mkForecastEvent (ForecastEventId 1) (ScenarioId 1) checkingAcc (Just savingsAcc) (validDraft (PlannedTransfer savingsAcc.id)) of
          Right _ -> pure ()
          Left e  -> expectationFailure ("expected a valid transfer to succeed, got " ++ show e)
      _ -> expectationFailure "mkAccount/mkDayOfMonth should succeed for valid fixture input"

  it "mkAccountGrowthRate rejects a rate outside [-5000, 5000]bp and accepts the boundary" $ do
    mkAccountGrowthRate (AccountId 1) (mkRawBasisPoints (-5001)) `shouldBe` Left (InvalidGrowthRateBp (-5001))
    mkAccountGrowthRate (AccountId 1) (mkRawBasisPoints 5001) `shouldBe` Left (InvalidGrowthRateBp 5001)
    case mkAccountGrowthRate (AccountId 1) (mkRawBasisPoints (-5000)) of
      Right _ -> pure ()
      Left e  -> expectationFailure ("expected -5000bp to be accepted, got " ++ show e)
    case mkAccountGrowthRate (AccountId 1) (mkRawBasisPoints 5000) of
      Right _ -> pure ()
      Left e  -> expectationFailure ("expected 5000bp to be accepted, got " ++ show e)

-- * In-flight month cut-off (§3.3.4, §6.1.1 concrete example)

inFlightCutoffSpec :: Spec
inFlightCutoffSpec = describe "in-flight month cut-off (§3.3.4, §6.1.1 concrete example)" $
  it "with today = 2026-12-10, a December inflow due on day 5 is excluded but one due on day 15 fires" $
    case (mkAccount (AccountId 1) "Checking" Checking "", mkDayOfMonth 5, mkDayOfMonth 15) of
      (Right acc, Right domEarly, Right domLate) -> do
        let today = fromGregorian 2026 12 10
            eventOn dom =
              case mkForecastEvent (ForecastEventId 1) (ScenarioId 1) acc Nothing
                     (ForecastEventDraft "Payday" PlannedInflow (cents 100000) ForecastMonthly (fromGregorian 2026 1 1) Nothing dom) of
                Right ev -> [ev]
                Left _   -> []
            worldEarly = projectScenario today (MonthlyRunway 1) [acc] [] [] [] [] (blankScenario (eventOn domEarly))
            worldLate  = projectScenario today (MonthlyRunway 1) [acc] [] [] [] [] (blankScenario (eventOn domLate))
            balanceIn w = case w.months of
              (pm : _) -> Map.findWithDefault zeroCents acc.id pm.accountBalances
              []       -> zeroCents
        balanceIn worldEarly `shouldBe` zeroCents
        balanceIn worldLate `shouldBe` cents 100000
      _ -> expectationFailure "mkAccount/mkDayOfMonth should succeed for valid fixture input"

-- * QuickCheck invariants (track-f-projections-spec.md §6, F-1..F-6)

invariantSpec :: Spec
invariantSpec = describe "QuickCheck invariants (track-f-projections-spec.md §6, F-1..F-6)" $ do
  it "F-1: at 0bp (no account rates) netWorth == sum(accountBalances) and interestEarned == zeroCents, for every projected month" $
    property f1Prop

  it "F-2: with zero RecurringRules and zero ForecastEvents, the projected budget is byte-identical to rolloverMonths over the same range" $
    property f2Prop

  it "F-3: adding any valid PlannedTransfer event preserves netWorth in every projected month" $
    property f3Prop

  it "F-4: clampDayInMonth always lands inside its target month, for any day in [1,31] across 240 consecutive months" $
    property f4Prop

  it "F-5: over a 240-month horizon, with a non-negative starting balance and a non-negative rate, netWorth is monotonically non-decreasing" $
    property f5Prop

  it "F-6: emergencyRunwayTenths is Nothing whenever the fixed baseline is non-positive" $
    property $ \liquid fixed -> fixed <= zeroCents ==> isNothing (emergencyRunwayTenths liquid fixed)

f1Prop :: Property
f1Prop =
  forAll genWorld $ \w ->
    forAll (choose (1, 6)) $ \h ->
      forAll (listOf (genSimpleForecastEvent (ScenarioId 1) w.wAccounts w.wCategories)) $ \events ->
        let today = fromGregorian (fromIntegral w.wMonth.year) w.wMonth.month 1
            scenario = blankScenario events
            world = projectScenario today (MonthlyRunway h) w.wAccounts w.wCategories w.wAssignments w.wTransactions [] scenario
        in all (\pm -> pm.netWorth == mconcat (Map.elems pm.accountBalances) && pm.interestEarned == zeroCents) world.months

f2Prop :: Property
f2Prop =
  forAll genWorld $ \w ->
    forAll (choose (1, 6)) $ \h ->
      let today = fromGregorian (fromIntegral w.wMonth.year) w.wMonth.month 1
          scenario = blankScenario []
          world = projectScenario today (MonthlyRunway h) w.wAccounts w.wCategories w.wAssignments w.wTransactions [] scenario
          categoryIds = map (.id) w.wCategories
          projMonths = map (.month) world.months
          lastProjMonth = fromMaybe (dayToYearMonth today) (listToMaybe (reverse projMonths))
          budgetRange = monthsThrough lastProjMonth w.wAssignments w.wTransactions
          expectedBudgets = rolloverMonths w.wAccounts categoryIds budgetRange w.wAssignments w.wTransactions
      in all (\pm -> pm.budget == budgetFor pm.month expectedBudgets) world.months

genF3Case :: Gen (Day, ForecastHorizon, [Account], ForecastScenario, ForecastEvent)
genF3Case = do
  acc1 <- genAccount 1 Checking
  acc2 <- genAccount 2 Savings
  today <- arbitrary
  h <- choose (1, 6)
  amt <- choose (1, 1000000)
  cadence <- elements [minBound .. maxBound]
  start <- genDayIn =<< genYearMonth
  dom <- genDayOfMonth
  let scenario = blankScenario []
      draft = ForecastEventDraft "Transfer" (PlannedTransfer acc2.id) (cents amt) cadence start Nothing dom
  case mkForecastEvent (ForecastEventId 1) (ScenarioId 1) acc1 (Just acc2) draft of
    Right ev -> pure (today, MonthlyRunway h, [acc1, acc2], scenario, ev)
    Left _   -> genF3Case -- unreachable: acc1/=acc2, both on-budget, amt > 0

f3Prop :: Property
f3Prop =
  forAll genF3Case $ \(today, horizon, accounts, scenario, event) ->
    let world0 = projectScenario today horizon accounts [] [] [] [] scenario
        scenario' = scenario { events = event : scenario.events }
        world1 = projectScenario today horizon accounts [] [] [] [] scenario'
    in map (.netWorth) world0.months == map (.netWorth) world1.months

f4Prop :: Property
f4Prop =
  forAll ((,) <$> genYearMonth <*> choose (1, 31)) $ \(startMonth, day) ->
    let months = take 240 (iterate nextYearMonth startMonth)
        checkMonth m =
          let d = clampDayInMonth m day
              (y, mo, dd) = toGregorian d
          in fromIntegral y == m.year && mo == m.month && dd >= 1 && dd <= gregorianMonthLength (fromIntegral m.year) m.month
    in all checkMonth months

genF5Case :: Gen (Day, Account, Transaction, BasisPoints)
genF5Case = do
  acc <- genAccount 1 Checking
  today <- arbitrary
  startBal <- choose (0, 100000000)
  rateVal <- choose (0, 5000)
  let tx = mkInflowTransaction (TransactionId 1) acc.id today "Opening" Cleared (cents startBal) Nothing
  pure (today, acc, tx, mkRawBasisPoints rateVal)

f5Prop :: Property
f5Prop =
  forAll genF5Case $ \(today, acc, tx, rate) ->
    let scenario = (blankScenario []) { accountRates = Map.fromList [(acc.id, rate)] }
        world = projectScenario today (MultiYearNetWorth 20) [acc] [] [] [tx] [] scenario
        netWorths = map (.netWorth) world.months
    in and (zipWith (<=) netWorths (drop 1 netWorths))

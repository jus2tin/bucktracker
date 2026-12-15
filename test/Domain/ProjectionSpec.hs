module Domain.ProjectionSpec (spec) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Time (Day, fromGregorian, gregorianMonthLength, toGregorian)
import Domain.Account (Account, AccountKind (CheckingAccount, SavingsAccount, TrackingAccount), isOnBudget, mkAccount)
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget (..), budgetFor, defaultCategoryRolloverPolicy, effectivePolicy, monthsThrough, rolloverMonthsWith)
import Domain.Category (Category, CategoryFields (..), mkCategory, unsafeReconstructCategory)
import Domain.Error (DomainError (..))
import Domain.Gen (World (..), genAccount, genDayIn, genWorld, genYearMonth)
import Domain.Percentage (BasisPoints, mkRawBasisPoints, zeroBp)
import Domain.Projection
import Domain.Recurring (RecurringRuleDraft (..), RecurringSchedule (ScheduleMonthly), clampDayInMonth, mkRecurringRule)
import Domain.Settings (OverspendPolicy (..), SurplusPolicy (KeepInCategory, SweepToRta), UserSettings (..), defaultUserSettings, mkSurplusPolicy)
import Domain.Transaction (Transaction, TransactionLine (..), mkInflowTransaction, mkSpendingTransaction)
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
    , archivedAt = Nothing
    }

balanceAtMonth :: AccountId -> YearMonth -> ProjectedWorld -> Cents
balanceAtMonth aid ym w = case [pm.accountBalances | pm <- w.months, pm.month == ym] of
  (bals : _) -> Map.findWithDefault zeroCents aid bals
  []         -> zeroCents

budgetAtMonth :: YearMonth -> ProjectedWorld -> MonthlyBudget
budgetAtMonth ym w = case [pm.budget | pm <- w.months, pm.month == ym] of
  (mb : _) -> mb
  []       -> MonthlyBudget ym [] zeroCents

activityFor :: CategoryId -> MonthlyBudget -> Cents
activityFor cid mb = case [cm.activity | cm <- mb.categoryMonths, cm.categoryId == cid] of
  (a : _) -> a
  []      -> zeroCents

carriedInFor :: CategoryId -> MonthlyBudget -> Cents
carriedInFor cid mb = case [cm.carriedIn | cm <- mb.categoryMonths, cm.categoryId == cid] of
  (c : _) -> c
  []      -> zeroCents

spec :: Spec
spec = do
  pureMathSpec
  smartConstructorSpec
  inFlightCutoffSpec
  earlyPaidRuleSpec
  dayLevelBoundarySpec
  rolloverPolicyDriftSpec
  invariantSpec

-- * AUDIT-41: /forecast rollover-policy drift (§1.1, §4.2)

-- | Before the fix, 'projectScenario' always folded its budget through
-- 'Domain.Budget.rolloverMonths' (hardcoded
-- 'Domain.Budget.defaultCategoryRolloverPolicy' for every category),
-- silently ignoring any per-category override — exactly like
-- @\/budget@'s own history view and 'Domain.Export.buildBudgetCsvRows'
-- never do (both already resolve through 'Domain.Budget.effectivePolicy').
rolloverPolicyDriftSpec :: Spec
rolloverPolicyDriftSpec = describe "AUDIT-41: projectScenario resolves each category's own rollover-policy override, not always the default" $
  it "a CarryCategoryDebt-overridden category's January overspend carries into February as debt, and a SweepToRta-overridden category's January surplus sweeps to RTA instead of staying in the category" $
    case ( mkAccount (AccountId 1) "Checking" CheckingAccount ""
         , mkCategory (CategoryId 1) (CategoryGroupId 1) "Rent"
         , mkCategory (CategoryId 2) (CategoryGroupId 1) "Dining"
         ) of
      (Right acc, Right debtCatBase, Right sweepCatBase) -> do
        let debtCat =
              unsafeReconstructCategory
                CategoryFields
                  { id = debtCatBase.id
                  , groupId = debtCatBase.groupId
                  , name = debtCatBase.name
                  , archivedAt = Nothing
                  , sortOrder = 0
                  , overspendOverride = Just CarryCategoryDebt
                  , surplusOverride = Nothing
                  }
            sweepCat =
              unsafeReconstructCategory
                CategoryFields
                  { id = sweepCatBase.id
                  , groupId = sweepCatBase.groupId
                  , name = sweepCatBase.name
                  , archivedAt = Nothing
                  , sortOrder = 1
                  , overspendOverride = Nothing
                  , surplusOverride = Just SweepToRta
                  }
            today = fromGregorian 2026 1 1
            overspendTx =
              mkSpendingTransaction (TransactionId 1) acc.id today "Landlord" Cleared
                (TransactionLine debtCat.id (cents (-5000)) :| []) Nothing
            assignments = [Assignment sweepCat.id (dayToYearMonth today) (cents 8000)]
            categoriesById = Map.fromList [(c.id, c) | c <- [debtCat, sweepCat]]
            policyFor cid = maybe defaultCategoryRolloverPolicy (effectivePolicy defaultUserSettings) (Map.lookup cid categoriesById)
            world = projectScenario policyFor today (MonthlyRunway 2) [acc] [debtCat, sweepCat] assignments [overspendTx] [] (blankScenario [])
            febBudget = budgetAtMonth (dayToYearMonth (fromGregorian 2026 2 1)) world
        carriedInFor debtCat.id febBudget `shouldBe` cents (-5000)
        carriedInFor sweepCat.id febBudget `shouldBe` zeroCents
      _ -> expectationFailure "mkAccount/mkCategory should succeed for valid fixture input"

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
    case ( mkAccount (AccountId 1) "Checking" CheckingAccount ""
         , mkAccount (AccountId 2) "Savings" SavingsAccount ""
         , mkAccount (AccountId 3) "Investments" TrackingAccount ""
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
    case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkDayOfMonth 5, mkDayOfMonth 15) of
      (Right acc, Right domEarly, Right domLate) -> do
        let today = fromGregorian 2026 12 10
            eventOn dom =
              case mkForecastEvent (ForecastEventId 1) (ScenarioId 1) acc Nothing
                     (ForecastEventDraft "Payday" PlannedInflow (cents 100000) ForecastMonthly (fromGregorian 2026 1 1) Nothing dom) of
                Right ev -> [ev]
                Left _   -> []
            worldEarly = projectScenario (const defaultCategoryRolloverPolicy) today (MonthlyRunway 1) [acc] [] [] [] [] (blankScenario (eventOn domEarly))
            worldLate  = projectScenario (const defaultCategoryRolloverPolicy) today (MonthlyRunway 1) [acc] [] [] [] [] (blankScenario (eventOn domLate))
            balanceIn w = case w.months of
              (pm : _) -> Map.findWithDefault zeroCents acc.id pm.accountBalances
              []       -> zeroCents
        balanceIn worldEarly `shouldBe` zeroCents
        balanceIn worldLate `shouldBe` cents 100000
      _ -> expectationFailure "mkAccount/mkDayOfMonth should succeed for valid fixture input"

-- * TF1-01: current-month cut-off conflated with isPaidInMonth

earlyPaidRuleSpec :: Spec
earlyPaidRuleSpec = describe "TF1-01: an early-paid current-month rule is not double-counted" $
  it "with today = 2026-12-10, a rule due day 25 already paid on day 8 contributes no synthetic activity in December, but still fires normally in January" $
    case ( mkAccount (AccountId 1) "Checking" CheckingAccount ""
         , mkCategory (CategoryId 1) (CategoryGroupId 1) "Rent"
         , mkDayOfMonth 25
         , mkPositiveCents (cents 100000)
         ) of
      (Right acc, Right cat, Right expDay, Right amt) ->
        case mkRecurringRule
               (RecurringRuleId 1)
               RecurringRuleDraft
                 { name = "Landlord"
                 , payeeMatch = "Landlord"
                 , categoryId = cat.id
                 , amount = amt
                 , schedule = ScheduleMonthly
                 , expectedDay = expDay
                 , isFixedObligation = True
                 } of
          Right rule -> do
            let today = fromGregorian 2026 12 10
                paidTx =
                  mkSpendingTransaction (TransactionId 1) acc.id (fromGregorian 2026 12 8) "Landlord Payment" Cleared
                    (TransactionLine cat.id (cents (-100000)) :| []) Nothing
                world = projectScenario (const defaultCategoryRolloverPolicy) today (MonthlyRunway 2) [acc] [cat] [] [paidTx] [rule] (blankScenario [])
                decBudget = budgetAtMonth (dayToYearMonth today) world
                janBudget = budgetAtMonth (dayToYearMonth (fromGregorian 2027 1 1)) world
            activityFor cat.id decBudget `shouldBe` cents (-100000)
            activityFor cat.id janBudget `shouldBe` cents (-100000)
          Left e -> expectationFailure ("expected a valid rule, got " ++ show e)
      _ -> expectationFailure "mkAccount/mkCategory/mkDayOfMonth/mkPositiveCents should succeed for valid fixture input"

-- * TF1-04: day-level [startDate, endDate] precision

dayLevelBoundarySpec :: Spec
dayLevelBoundarySpec = describe "TF1-04: eventOccursInMonth enforces day-level [startDate, endDate] bounds" $ do
  it "a monthly event due before its own startDate's day-of-month doesn't fire in its start month, but fires normally the month after" $
    case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkDayOfMonth 5) of
      (Right acc, Right domEarly) -> do
        let today = fromGregorian 2025 12 1
            draft = ForecastEventDraft "Payday" PlannedInflow (cents 1000) ForecastMonthly (fromGregorian 2026 1 20) Nothing domEarly
        case mkForecastEvent (ForecastEventId 1) (ScenarioId 1) acc Nothing draft of
          Right ev -> do
            let world = projectScenario (const defaultCategoryRolloverPolicy) today (MonthlyRunway 3) [acc] [] [] [] [] (blankScenario [ev])
            balanceAtMonth acc.id (dayToYearMonth (fromGregorian 2026 1 1)) world `shouldBe` zeroCents
            balanceAtMonth acc.id (dayToYearMonth (fromGregorian 2026 2 1)) world `shouldBe` cents 1000
          Left e -> expectationFailure ("expected a valid event, got " ++ show e)
      _ -> expectationFailure "mkAccount/mkDayOfMonth should succeed for valid fixture input"

  it "a monthly event due after its own endDate's day-of-month doesn't fire in its end month, even though the month itself is in range" $
    case (mkAccount (AccountId 1) "Checking" CheckingAccount "", mkDayOfMonth 15) of
      (Right acc, Right domMid) -> do
        let today = fromGregorian 2025 12 1
            draft = ForecastEventDraft "Payday" PlannedInflow (cents 1000) ForecastMonthly (fromGregorian 2026 1 1) (Just (fromGregorian 2026 6 10)) domMid
        case mkForecastEvent (ForecastEventId 1) (ScenarioId 1) acc Nothing draft of
          Right ev -> do
            let world = projectScenario (const defaultCategoryRolloverPolicy) today (MonthlyRunway 8) [acc] [] [] [] [] (blankScenario [ev])
            -- Jan, Feb, Mar, Apr, May each fire once (1000 apiece); June's own
            -- occurrence (day 15) falls after endDate (day 10) and must not.
            balanceAtMonth acc.id (dayToYearMonth (fromGregorian 2026 5 1)) world `shouldBe` cents 5000
            balanceAtMonth acc.id (dayToYearMonth (fromGregorian 2026 6 1)) world `shouldBe` cents 5000
          Left e -> expectationFailure ("expected a valid event, got " ++ show e)
      _ -> expectationFailure "mkAccount/mkDayOfMonth should succeed for valid fixture input"

-- * QuickCheck invariants (track-f-projections-spec.md §6, F-1..F-6)

invariantSpec :: Spec
invariantSpec = describe "QuickCheck invariants (track-f-projections-spec.md §6, F-1..F-6)" $ do
  it "F-1: at 0bp (no account rates) netWorth == sum(accountBalances) and interestEarned == zeroCents, for every projected month" $
    property f1Prop

  it "F-2: with zero RecurringRules and zero ForecastEvents, the projected budget is byte-identical to rolloverMonthsWith over the same range, for arbitrary UserSettings and per-category overrides" $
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
            world = projectScenario (const defaultCategoryRolloverPolicy) today (MonthlyRunway h) w.wAccounts w.wCategories w.wAssignments w.wTransactions [] scenario
        in all (\pm -> pm.netWorth == mconcat (Map.elems pm.accountBalances) && pm.interestEarned == zeroCents) world.months

-- | An arbitrary per-category rollover-policy override: 'Nothing' means
-- "fall back to 'UserSettings'", mirroring how a real 'Domain.Category.Category'
-- usually has no override at all.
genOverspendOverride :: Gen (Maybe OverspendPolicy)
genOverspendOverride = oneof [pure Nothing, Just <$> elements [minBound .. maxBound]]

genSurplusOverride :: Gen (Maybe SurplusPolicy)
genSurplusOverride = oneof [pure Nothing, Just <$> genSurplusPolicy]

genSurplusPolicy :: Gen SurplusPolicy
genSurplusPolicy = do
  cap <- choose (0, 10000000)
  oneof
    [ pure KeepInCategory
    , pure SweepToRta
    , case mkSurplusPolicy "cap_carry_at" (Just (cents cap)) of
        Right p -> pure p
        Left _  -> pure KeepInCategory -- unreachable: cap is always >= 0
    ]

genUserSettings :: Gen UserSettings
genUserSettings = do
  overspend <- elements [minBound .. maxBound]
  surplus <- genSurplusPolicy
  pure defaultUserSettings { defaultOverspendPolicy = overspend, defaultSurplusPolicy = surplus }

-- | Re-applies an arbitrary override pair onto @cat@ via
-- 'unsafeReconstructCategory' — 'Domain.Gen.genCategory' never sets
-- one (every generated category starts override-free), so this is the
-- only way an F-2 case exercises a category whose own policy actually
-- differs from its 'UserSettings' default.
withOverrides :: (Maybe OverspendPolicy, Maybe SurplusPolicy) -> Category -> Category
withOverrides (overspendOverride, surplusOverride) cat =
  unsafeReconstructCategory
    CategoryFields
      { id = cat.id
      , groupId = cat.groupId
      , name = cat.name
      , archivedAt = cat.archivedAt
      , sortOrder = cat.sortOrder
      , overspendOverride = overspendOverride
      , surplusOverride = surplusOverride
      }

-- | F-2 (post-AUDIT-41): resolving 'projectScenario''s @policyFor@ the
-- exact same way a real caller must (@\\cid -> maybe
-- defaultCategoryRolloverPolicy (effectivePolicy settings) ...@, see
-- 'Api.Forecast.renderPage'\/'Api.Mcp.toolSimulateForecast') must stay
-- byte-identical to feeding that very same @policyFor@ straight into
-- 'Domain.Budget.rolloverMonthsWith' — for arbitrary 'UserSettings' and
-- arbitrary per-category overrides, not just the all-default case the
-- pre-fix property only ever exercised.
f2Prop :: Property
f2Prop =
  forAll genWorld $ \w ->
    forAll (choose (1, 6)) $ \h ->
    forAll genUserSettings $ \settings ->
    forAll (vectorOf (length w.wCategories) ((,) <$> genOverspendOverride <*> genSurplusOverride)) $ \overridePairs ->
      let categories' = zipWith withOverrides overridePairs w.wCategories
          categoriesById = Map.fromList [(c.id, c) | c <- categories']
          policyFor cid = maybe defaultCategoryRolloverPolicy (effectivePolicy settings) (Map.lookup cid categoriesById)
          today = fromGregorian (fromIntegral w.wMonth.year) w.wMonth.month 1
          scenario = blankScenario []
          world = projectScenario policyFor today (MonthlyRunway h) w.wAccounts categories' w.wAssignments w.wTransactions [] scenario
          categoryIds = map (.id) categories'
          projMonths = map (.month) world.months
          lastProjMonth = fromMaybe (dayToYearMonth today) (listToMaybe (reverse projMonths))
          budgetRange = monthsThrough lastProjMonth w.wAssignments w.wTransactions
          expectedBudgets = rolloverMonthsWith policyFor w.wAccounts categoryIds budgetRange w.wAssignments w.wTransactions
      in all (\pm -> pm.budget == budgetFor pm.month expectedBudgets) world.months

genF3Case :: Gen (Day, ForecastHorizon, [Account], ForecastScenario, ForecastEvent)
genF3Case = do
  acc1 <- genAccount 1 CheckingAccount
  acc2 <- genAccount 2 SavingsAccount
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
    let world0 = projectScenario (const defaultCategoryRolloverPolicy) today horizon accounts [] [] [] [] scenario
        scenario' = scenario { events = event : scenario.events }
        world1 = projectScenario (const defaultCategoryRolloverPolicy) today horizon accounts [] [] [] [] scenario'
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
  acc <- genAccount 1 CheckingAccount
  today <- arbitrary
  startBal <- choose (0, 100000000)
  rateVal <- choose (0, 5000)
  let tx = mkInflowTransaction (TransactionId 1) acc.id today "Opening" Cleared (cents startBal) Nothing
  pure (today, acc, tx, mkRawBasisPoints rateVal)

f5Prop :: Property
f5Prop =
  forAll genF5Case $ \(today, acc, tx, rate) ->
    let scenario = (blankScenario []) { accountRates = Map.fromList [(acc.id, rate)] }
        world = projectScenario (const defaultCategoryRolloverPolicy) today (MultiYearNetWorth 20) [acc] [] [] [tx] [] scenario
        netWorths = map (.netWorth) world.months
    in and (zipWith (<=) netWorths (drop 1 netWorths))

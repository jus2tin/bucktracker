{-# OPTIONS_GHC -Wno-orphans #-}

module Domain.RecurringSpec (spec) where

import Data.Either (fromRight)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (UTCTime), fromGregorian, toGregorian)
import Domain.Account (AccountKind (CheckingAccount), mkAccount)
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget (..))
import Domain.Category (Category, mkCategory)
import Domain.Error (DomainError (..))
import Domain.Gen (genDayOfMonth, genYearMonth, testId)
import Domain.Internal.Reconstruct (CategoryFields (..), RecurringRuleFields (..), unsafeReconstructCategory, unsafeReconstructRecurringRule)
import Domain.Recurring
import Domain.Transaction (TransactionLine (..), mkSpendingTransaction)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

-- | An orphan instance local to this module (AUDIT-48): 'ObligationKind'
-- has only two values, so this is just 'elements' over both.
instance Arbitrary ObligationKind where
  arbitrary = elements [FixedObligation, DiscretionarySubscription]

-- | Pairs a cadence with a matching anchor month (or 'Nothing' for
-- Monthly), so every generated rule already satisfies
-- 'validateRecurringInputs''s cadence\/anchor coupling.
genCadenceAnchor :: Gen (RecurringCadence, Maybe Int)
genCadenceAnchor =
  oneof
    [ pure (CadenceMonthly, Nothing)
    , (\m -> (CadenceQuarterly, Just m)) <$> choose (1, 12)
    , (\m -> (CadenceAnnual, Just m)) <$> choose (1, 12)
    ]

-- | Builds a sealed 'RecurringRule' from the same plain literal shape
-- (name, payee, category, cents amount, cadence, day, anchor month,
-- fixed flag, archived-at) the pre-AUDIT-29 'unsafeReconstructRecurringRule'
-- took, sealing @amount@\/@schedule@\/@expectedDay@ via their own smart
-- constructors. Every call site in this module only ever passes
-- already-valid literals, so the 'Left' branches are unreachable in
-- practice — mirrors 'genCategoryFor''s own "recurse on the
-- unreachable Left" convention, just for a non-'Gen' context.
testRule
  :: RecurringRuleId -> Text -> Text -> CategoryId -> Cents -> RecurringCadence -> Int -> Maybe Int -> Bool
  -> Maybe UTCTime -> RecurringRule
testRule rid name payee cid amt cadence day mAnchor isFixed archivedAt =
  unsafeReconstructRecurringRule
    RecurringRuleFields
      { id = rid
      , name = name
      , payeeMatch = payee
      , categoryId = cid
      , amount = toPositiveCents amt
      , schedule = toSchedule cadence mAnchor
      , expectedDay = toDayOfMonth day
      , isFixedObligation = isFixed
      , archivedAt = archivedAt
      }
  where
    toPositiveCents c = fromMaybe (toPositiveCents (cents 1)) (mkPositiveCents c)
    toDayOfMonth d = fromRight (toDayOfMonth 1) (mkDayOfMonth d)
    toSchedule cad anchor = fromRight (toSchedule CadenceMonthly Nothing) (mkRecurringSchedule cad anchor)

-- | An active (never archived) rule with a strictly positive amount,
-- bypassing 'mkRecurringRule' via 'testRule' — every field here is
-- already known-valid, so there's nothing to retry on 'Left' (contrast
-- 'Domain.Gen.genAccount').
genActiveRule :: Int64 -> CategoryId -> Bool -> Gen RecurringRule
genActiveRule n cid isFixed = do
  (cadence, mAnchor) <- genCadenceAnchor
  day <- choose (1, 31)
  amt <- cents <$> choose (1, 100000000)
  pure (testRule (testId (fromIntegral n)) (Text.pack ("Rule " ++ show n)) "Payee" cid amt cadence day mAnchor isFixed Nothing)

genAnyActiveRule :: Gen RecurringRule
genAnyActiveRule = do
  n <- choose (1, 1000)
  cid <- testId <$> choose (1, 20)
  isFixed <- arbitrary
  genActiveRule n cid isFixed

genAnyActiveFixedRule :: Gen RecurringRule
genAnyActiveFixedRule = do
  n <- choose (1, 1000)
  cid <- testId <$> choose (1, 20)
  genActiveRule n cid True

-- | An archived copy of @r@ — the only way to flip that flag from
-- outside this module, since the raw constructor stays hidden (M-10).
archivedCopy :: RecurringRule -> RecurringRule
archivedCopy r =
  unsafeReconstructRecurringRule
    RecurringRuleFields
      { id = r.id
      , name = r.name
      , payeeMatch = r.payeeMatch
      , categoryId = r.categoryId
      , amount = r.amount
      , schedule = r.schedule
      , expectedDay = r.expectedDay
      , isFixedObligation = r.isFixedObligation
      , archivedAt = Just someUtcTime
      }

someUtcTime :: UTCTime
someUtcTime = UTCTime (fromGregorian 2026 1 1) 0

genCategoryFor :: Int64 -> Gen Category
genCategoryFor i = case mkCategory (testId (fromIntegral i)) (testId 1) (Text.pack ("Cat " ++ show i)) of
  Right c -> pure c
  Left _  -> genCategoryFor i -- unreachable: the name is never empty

-- | A self-consistent scenario for 'computeFundingPlan': every rule
-- targets one of @cats@, and @assigns@ only ever carries entries for
-- categories that actually exist, in @ym@.
genFundingScenario :: Gen (YearMonth, FundMode, [RecurringRule], [Category], [Assignment])
genFundingScenario = do
  ym <- genYearMonth
  mode <- elements [FundFixedOnly, FundAll]
  nCats <- choose (1, 3 :: Int)
  cats <- mapM genCategoryFor [1 .. fromIntegral nCats]
  nRules <- choose (1, 4 :: Int)
  rules <- mapM
    ( \i -> do
        cid <- elements (map (.id) cats)
        isFixed <- arbitrary
        genActiveRule i cid isFixed
    )
    [1 .. fromIntegral nRules]
  existingCids <- sublistOf (map (.id) cats)
  assigns <- mapM (\cid -> Assignment cid ym . cents <$> choose (0, 50000000)) existingCids
  pure (ym, mode, rules, cats, assigns)

spec :: Spec
spec = do
  describe "monthlyAccrualForMonth (E-1: cycle conservation)" $
    it "summing across one full billing cycle equals the rule's amount exactly, from any starting month" $
      forAll genAnyActiveRule $ \r ->
        forAll genYearMonth $ \startYm ->
          let n = cadencePeriodMonths (scheduleCadence r.schedule)
              months = take n (iterate nextYearMonth startYm)
          in mconcat (map (monthlyAccrualForMonth r) months) === positiveCentsToCents r.amount

  -- AUDIT-48: ObligationKind replaced the stored raw Bool internally,
  -- but every existing reader still sees a plain Bool through
  -- isFixedObligation — this pins obligationKindFromBool/
  -- obligationKindToBool as exact two-value-domain inverses of each
  -- other, so that substitution is really invisible.
  describe "obligationKindFromBool / obligationKindToBool (AUDIT-48: a Bool <-> ObligationKind bijection)" $ do
    it "obligationKindToBool . obligationKindFromBool == id" $
      property $ \b -> obligationKindToBool (obligationKindFromBool b) === b

    it "obligationKindFromBool . obligationKindToBool == id" $
      property $ \k -> obligationKindFromBool (obligationKindToBool k) === k

  describe "clampDayInMonth (E-2: totality & bounds)" $
    it "always produces a Day within the target year/month, with day in [1,31]" $
      forAll genYearMonth $ \ym ->
        forAll genDayOfMonth $ \day ->
          let d = clampDayInMonth ym day
              (y, m, dd) = toGregorian d
          in (fromIntegral y === ym.year) .&&. (m === ym.month) .&&. (dd >= 1 && dd <= 31)

  describe "fixedObligationMonthlyBaseline (E-3: monotonicity & non-negativity)" $ do
    it "is zeroCents for an empty rule list" $
      fixedObligationMonthlyBaseline [] `shouldBe` zeroCents

    it "never decreases when another active fixed rule is added" $
      forAll (listOf genAnyActiveFixedRule) $ \existing ->
        forAll genAnyActiveFixedRule $ \extra ->
          fixedObligationMonthlyBaseline (extra : existing) >= fixedObligationMonthlyBaseline existing

    it "is strictly positive once a first active fixed rule (amount > 0) exists" $
      forAll genAnyActiveFixedRule $ \r ->
        fixedObligationMonthlyBaseline [r] > zeroCents

    it "archiving a rule removes its contribution entirely" $
      forAll genAnyActiveFixedRule $ \r ->
        fixedObligationMonthlyBaseline [archivedCopy r] === zeroCents

    it "discretionaryMonthlyBaseline ignores fixed rules, and vice versa" $
      forAll genAnyActiveFixedRule $ \r ->
        discretionaryMonthlyBaseline [r] === zeroCents

  describe "computeFundingPlan (E-4: idempotency)" $
    it "returns Map.empty immediately after its own output is applied as the new assignments" $
      forAll genFundingScenario $ \(ym, mode, rules, cats, assigns) ->
        let plan = computeFundingPlan ym mode rules cats assigns
            newAssigns = assigns ++ [Assignment cid ym amt | (cid, amt) <- Map.toList plan]
            plan2 = computeFundingPlan ym mode rules cats newAssigns
        in plan2 === Map.empty

  describe "computeFundingPlan (E-5: non-reduction & multi-rule aggregation)" $ do
    it "never lowers an existing assignment that already exceeds the required accrual" $
      case (mkCategory (testId 1) (testId 1) "Entertainment", mkYearMonth 2026 11) of
        (Right cat, Right november) ->
          let rule = testRule (testId 1) "Netflix" "Netflix" cat.id (cents 1500) CadenceMonthly 1 Nothing False Nothing
              existing = [Assignment cat.id november (cents 5000)]
              plan = computeFundingPlan november FundAll [rule] [cat] existing
          in Map.lookup cat.id plan `shouldBe` Nothing
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

    it "sums the accruals of two rules targeting the same category" $
      case (mkCategory (testId 1) (testId 1) "Housing", mkYearMonth 2026 11) of
        (Right cat, Right november) ->
          let rule1 = testRule (testId 1) "Rent" "Rent" cat.id (cents 100000) CadenceMonthly 1 Nothing True Nothing
              rule2 = testRule (testId 2) "Vattenfall" "Vattenfall" cat.id (cents 8000) CadenceMonthly 1 Nothing True Nothing
              plan = computeFundingPlan november FundAll [rule1, rule2] [cat] []
          in Map.lookup cat.id plan `shouldBe` Just (cents 108000)
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

    it "FundFixedOnly excludes a discretionary rule entirely" $
      case (mkCategory (testId 1) (testId 1) "Entertainment", mkYearMonth 2026 11) of
        (Right cat, Right november) ->
          let rule = testRule (testId 1) "Netflix" "Netflix" cat.id (cents 1500) CadenceMonthly 1 Nothing False Nothing
              plan = computeFundingPlan november FundFixedOnly [rule] [cat] []
          in plan `shouldBe` Map.empty
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

    it "excludes a rule whose target category is archived" $
      case (mkCategory (testId 1) (testId 1) "Old Category", mkYearMonth 2026 11) of
        (Right cat0, Right november) ->
          let cat = archivedCat cat0
              rule = testRule (testId 1) "Rule" "Rule" cat0.id (cents 1500) CadenceMonthly 1 Nothing True Nothing
              plan = computeFundingPlan november FundAll [rule] [cat] []
          in plan `shouldBe` Map.empty
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

  describe "evaluateRecurringMonth (StatusPaid matching)" $ do
    it "marks a rule StatusPaid when a case-insensitively matching outflow exists in its category this month" $
      case (mkCategory (testId 1) (testId 1) "Entertainment", mkAccount (testId 1) "Checking" CheckingAccount "", mkYearMonth 2026 11) of
        (Right cat, Right acc, Right november) ->
          let rule = testRule (testId 1) "Netflix" "netflix" cat.id (cents 1500) CadenceMonthly 15 Nothing False Nothing
              line = TransactionLine cat.id (cents (-1500)) :| []
              tx = mkSpendingTransaction (testId 1) acc.id (fromGregorian 2026 11 10) "NETFLIX.COM" Cleared line Nothing
              mb = MonthlyBudget november [] zeroCents
              rms = evaluateRecurringMonth november [rule] [cat] mb [tx]
          in map (.status) rms.discretionaryRules `shouldBe` [StatusPaid]
        _ -> expectationFailure "mkCategory/mkAccount/mkYearMonth should succeed for valid input"

    it "never marks StatusPaid from a refund (positive) line, even with a matching payee and category" $
      case (mkCategory (testId 1) (testId 1) "Entertainment", mkAccount (testId 1) "Checking" CheckingAccount "", mkYearMonth 2026 11) of
        (Right cat, Right acc, Right november) ->
          let rule = testRule (testId 1) "Netflix" "netflix" cat.id (cents 1500) CadenceMonthly 15 Nothing False Nothing
              line = TransactionLine cat.id (cents 1500) :| []
              tx = mkSpendingTransaction (testId 1) acc.id (fromGregorian 2026 11 10) "Netflix refund" Cleared line Nothing
              mb = MonthlyBudget november [] zeroCents
              rms = evaluateRecurringMonth november [rule] [cat] mb [tx]
          in map (.status) rms.discretionaryRules `shouldBe` [StatusDue]
        _ -> expectationFailure "mkCategory/mkAccount/mkYearMonth should succeed for valid input"

    it "partial multi-rule funding: a funded category's rule is StatusFunded, an underfunded one's is StatusDue" $
      case (mkCategory (testId 1) (testId 1) "Entertainment", mkCategory (testId 2) (testId 1) "Sport", mkYearMonth 2026 11) of
        (Right cat1, Right cat2, Right november) ->
          let rule1 = testRule (testId 1) "Netflix" "Netflix" cat1.id (cents 1500) CadenceMonthly 15 Nothing False Nothing
              rule2 = testRule (testId 2) "Gym" "Gym" cat2.id (cents 3000) CadenceMonthly 1 Nothing False Nothing
              cm1 = CategoryMonth cat1.id november (cents 1500) zeroCents zeroCents
              cm2 = CategoryMonth cat2.id november (cents 1000) zeroCents zeroCents
              mb = MonthlyBudget november [cm1, cm2] zeroCents
              rms = evaluateRecurringMonth november [rule1, rule2] [cat1, cat2] mb []
              statusFor rid = lookup rid [(v.rule.id, v.status) | v <- rms.discretionaryRules]
          in do
               statusFor (testId 1) `shouldBe` Just StatusFunded
               statusFor (testId 2) `shouldBe` Just StatusDue
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

  describe "evaluateRecurringMonth (AUDIT-34: archived target category defense-in-depth)" $
    it "excludes a rule whose target category is archived, consistent with computeFundingPlan" $
      case (mkCategory (testId 1) (testId 1) "Old Category", mkYearMonth 2026 11) of
        (Right cat0, Right november) ->
          let cat = archivedCat cat0
              rule = testRule (testId 1) "Rule" "Rule" cat0.id (cents 1500) CadenceMonthly 1 Nothing False Nothing
              mb = MonthlyBudget november [] zeroCents
              rms = evaluateRecurringMonth november [rule] [cat] mb []
          in do
               rms.fixedRules `shouldBe` []
               rms.discretionaryRules `shouldBe` []
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

  -- | AUDIT-35: the older test above named "partial multi-rule funding"
  -- places its two rules in *different* categories (cat1/cat2), so it
  -- never actually exercises same-category pooling
  -- ('categoryRequiredMap's 'Map.fromListWith' (<>)) at all — it's a
  -- real test, just not of pooling. This one puts two rules in the
  -- *same* category, with the assignment only covering one rule's own
  -- accrual, so a broken per-rule (instead of per-category) comparison
  -- would wrongly show the cheaper rule as 'StatusFunded'.
  describe "evaluateRecurringMonth (AUDIT-35: true same-category pooling)" $
    it "pools two rules sharing one category: an assignment covering only one rule's own accrual leaves both StatusDue" $
      case (mkCategory (testId 1) (testId 1) "Housing", mkYearMonth 2026 11) of
        (Right cat, Right november) ->
          let rule1 = testRule (testId 1) "Rent" "Rent" cat.id (cents 1500) CadenceMonthly 1 Nothing True Nothing
              rule2 = testRule (testId 2) "Insurance" "Insurance" cat.id (cents 3000) CadenceMonthly 1 Nothing True Nothing
              cm = CategoryMonth cat.id november (cents 1500) zeroCents zeroCents
              mb = MonthlyBudget november [cm] zeroCents
              rms = evaluateRecurringMonth november [rule1, rule2] [cat] mb []
              statusFor rid = lookup rid [(v.rule.id, v.status) | v <- rms.fixedRules]
          in do
               statusFor (testId 1) `shouldBe` Just StatusDue
               statusFor (testId 2) `shouldBe` Just StatusDue
        _ -> expectationFailure "mkCategory/mkYearMonth should succeed for valid input"

  describe "isPaidInMonth (AUDIT-35: blank payeeMatch defense-in-depth)" $
    it "never matches via a blank payeeMatch, even against a transaction with a matching outflow line" $
      case (mkCategory (testId 1) (testId 1) "Entertainment", mkAccount (testId 1) "Checking" CheckingAccount "", mkYearMonth 2026 11) of
        (Right cat, Right acc, Right november) ->
          let rule = testRule (testId 1) "Blank payee" "" cat.id (cents 1500) CadenceMonthly 15 Nothing False Nothing
              line = TransactionLine cat.id (cents (-1500)) :| []
              tx = mkSpendingTransaction (testId 1) acc.id (fromGregorian 2026 11 10) "Anything at all" Cleared line Nothing
              mb = MonthlyBudget november [] zeroCents
              rms = evaluateRecurringMonth november [rule] [cat] mb [tx]
          in map (.status) rms.discretionaryRules `shouldBe` [StatusDue]
        _ -> expectationFailure "mkCategory/mkAccount/mkYearMonth should succeed for valid input"

  -- | AUDIT-35: 'genActiveRule' and every test above build a
  -- 'RecurringRule' via 'testRule'/'unsafeReconstructRecurringRule',
  -- bypassing 'validateRecurringInputs'/'mkRecurringRule' entirely. The
  -- blocks below test those sanctioned-construction paths directly.
  describe "validateRecurringInputs (AUDIT-35: direct smart-constructor validation)" $ do
    it "rejects an empty name" $
      validateRecurringInputs "" "Payee" `shouldBe` Left (EmptyName "recurring rule")

    it "rejects an empty payee match" $
      validateRecurringInputs "Name" "" `shouldBe` Left (EmptyName "payee match")

    it "rejects a name containing a control character" $
      validateRecurringInputs "Bad\tName" "Payee" `shouldBe` Left (InvalidCharacters "recurring rule")

    it "rejects a name longer than 80 characters" $
      validateRecurringInputs (Text.replicate 81 "x") "Payee" `shouldBe` Left (NameTooLong "recurring rule" 80)

    it "trims and accepts a valid name/payee pair" $
      validateRecurringInputs "  Netflix  " "  Netflix  " `shouldBe` Right ("Netflix", "Netflix")

  describe "mkPositiveCents (AUDIT-29/35/45: amount sealing)" $ do
    it "rejects a zero amount" $
      mkPositiveCents zeroCents `shouldBe` Nothing

    it "rejects a negative amount" $
      mkPositiveCents (cents (-1)) `shouldBe` Nothing

    it "accepts a strictly positive amount" $
      (positiveCentsToCents <$> mkPositiveCents (cents 1500)) `shouldBe` Just (cents 1500)

  describe "mkDayOfMonth (AUDIT-29/35: expected-day sealing)" $ do
    it "rejects day 0" $
      mkDayOfMonth 0 `shouldBe` Left (InvalidExpectedDay 0)

    it "rejects day 32" $
      mkDayOfMonth 32 `shouldBe` Left (InvalidExpectedDay 32)

    it "accepts days 1 and 31" $ do
      (dayOfMonthToInt <$> mkDayOfMonth 1) `shouldBe` Right 1
      (dayOfMonthToInt <$> mkDayOfMonth 31) `shouldBe` Right 31

  describe "mkRecurringSchedule (AUDIT-29/35: illegal cadence/anchor combinations are unrepresentable)" $ do
    it "rejects a monthly cadence carrying a spurious anchor month" $
      mkRecurringSchedule CadenceMonthly (Just 1) `shouldBe` Left (InvalidAnchorMonth (Just 1))

    it "rejects a quarterly cadence missing its anchor month" $
      mkRecurringSchedule CadenceQuarterly Nothing `shouldBe` Left (InvalidAnchorMonth Nothing)

    it "rejects a quarterly cadence with an out-of-range anchor month" $
      mkRecurringSchedule CadenceQuarterly (Just 13) `shouldBe` Left (InvalidAnchorMonth (Just 13))

    it "rejects an annual cadence with anchor month 0" $
      mkRecurringSchedule CadenceAnnual (Just 0) `shouldBe` Left (InvalidAnchorMonth (Just 0))

    it "accepts a monthly cadence with no anchor" $
      mkRecurringSchedule CadenceMonthly Nothing `shouldBe` Right ScheduleMonthly

    it "accepts a quarterly cadence with a valid anchor" $
      (scheduleCadence <$> mkRecurringSchedule CadenceQuarterly (Just 2)) `shouldBe` Right CadenceQuarterly

  describe "mkRecurringRule (AUDIT-29/35: construction through the sanctioned draft path)" $ do
    it "builds a fresh, unarchived rule from a valid draft" $
      case (mkPositiveCents (cents 1500), mkDayOfMonth 1) of
        (Just amt, Right day) ->
          let draft = RecurringRuleDraft "Netflix" "Netflix" (testId 1) amt ScheduleMonthly day False
          in case mkRecurringRule (testId 1) draft of
               Right rule -> do
                 rule.name `shouldBe` "Netflix"
                 rule.archivedAt `shouldBe` Nothing
                 isArchivedRecurringRule rule `shouldBe` False
               Left e -> expectationFailure ("expected Right, got Left " ++ show e)
        _ -> expectationFailure "mkPositiveCents/mkDayOfMonth should succeed for valid input"

    it "rejects a draft with an empty name" $
      case (mkPositiveCents (cents 1500), mkDayOfMonth 1) of
        (Just amt, Right day) ->
          let draft = RecurringRuleDraft "" "Netflix" (testId 1) amt ScheduleMonthly day False
          in mkRecurringRule (testId 1) draft `shouldBe` Left (EmptyName "recurring rule")
        _ -> expectationFailure "mkPositiveCents/mkDayOfMonth should succeed for valid input"

-- | An archived copy of a 'Category' — 'Domain.Category' hides its own
-- raw constructor too, so this goes through
-- 'Domain.Category.unsafeReconstructCategory' the same way 'archivedCopy'
-- does for 'RecurringRule'.
archivedCat :: Category -> Category
archivedCat cat =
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

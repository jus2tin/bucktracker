module Domain.CalendarSpec (spec) where

import Data.Either (fromRight)
import Data.Group (invert, (~~))
import Data.Proxy (Proxy (Proxy))
import Domain.Calendar
import Domain.Error (DomainError (InvalidYear))
import Domain.Gen (genYearMonth)
import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Classes.Base (monoidLaws, semigroupLaws)
import Test.Laws (testLaws)

-- | 'Domain.Gen' carries the shared, bounded orphan 'Arbitrary'
-- 'Months' instance both the hand-written Group\/Abelian properties
-- below and 'quickcheck-classes-base''s 'semigroupLaws'\/'monoidLaws'
-- need (it's bounded to +/- 10 years, so shifting a 'genYearMonth'
-- sample — always within @[2000, 2100]@ — by it never escapes
-- @[1900, 2200]@, letting the "in-range" properties further down
-- assert exact equalities instead of merely "didn't escape the
-- bound"); this alias just keeps the existing @forAll genMonths@ call
-- sites unchanged.
genMonths :: Gen Months
genMonths = arbitrary

ymTuple :: YearMonth -> (Int, Int)
ymTuple (YearMonthV y m) = (y, m)

-- | The two ends of the supported calendar, built the same
-- self-referencing-fallback way 'Domain.GoalSpec.jan2026' is (the
-- 'Left' branch is unreachable for a literal already known to be in
-- range).
ym1900, ym2200 :: YearMonth
ym1900 = fromRight ym1900 (mkYearMonth 1900 1)
ym2200 = fromRight ym2200 (mkYearMonth 2200 12)

inCalendarBounds :: YearMonth -> Bool
inCalendarBounds (YearMonthV y m) = 1900 <= y && y <= 2200 && 1 <= m && m <= 12

-- | Explicit boundary deltas the spec calls out by name (AUDIT-37):
-- @minBound + 1@\/@maxBound@ (the most extreme a 'Months' can ever
-- hold, since 'Months' wraps a plain 'Int'), plus a couple of large but
-- very ordinary-looking offsets.
boundaryDeltas :: [Months]
boundaryDeltas = map Months [minBound + 1, -1000000, 0, 1000000, maxBound]

-- | The target year a shift by @n@ months would land on, computed
-- directly from @ym@'s own @(year, month)@ instead of going through
-- 'addMonthsClamped'\/'addMonthsChecked' — an independent check, so the
-- property below isn't just comparing the implementation to itself.
targetYear :: Months -> YearMonth -> Integer
targetYear (Months n) (YearMonthV y m) = (toInteger y * 12 + toInteger (m - 1) + toInteger n) `div` 12

-- | 'addMonthsChecked' returns 'Left' ('InvalidYear' _) exactly when
-- 'targetYear' falls outside @[1900, 2200]@, and otherwise 'Right' a
-- 'YearMonth' whose year is exactly 'targetYear' (AUDIT-37 acceptance
-- criterion).
addMonthsCheckedAgreesWithTargetYear :: Months -> YearMonth -> Property
addMonthsCheckedAgreesWithTargetYear delta ym =
  let y = targetYear delta ym
      outOfRange = y < 1900 || y > 2200
  in case addMonthsChecked delta ym of
       Left (InvalidYear _) -> property outOfRange
       Left other -> counterexample ("unexpected Left " <> show other) False
       Right res -> property (not outOfRange) .&&. (toInteger res.year === y)

spec :: Spec
spec = do
  describe "YearMonth packing" $ do
    it "round-trips through mkYearMonth applied to its own year/month" $
      property $ forAll genYearMonth $ \ym ->
        let (y, m) = ymTuple ym in mkYearMonth y m === Right ym

    it "orders the same way (year, month) tuples do" $
      property $ forAll genYearMonth $ \a -> forAll genYearMonth $ \b ->
        compare a b === compare (ymTuple a) (ymTuple b)

  describe "Group Months" $ do
    it "invert is its own inverse" $
      property $ forAll genMonths $ \m -> invert (invert m) == m

    it "m <> invert m == mempty" $
      property $ forAll genMonths $ \m -> (m <> invert m) == mempty

    it "m ~~ m == mempty" $
      property $ forAll genMonths $ \m -> (m ~~ m) == mempty

  describe "Abelian Months" $
    it "<> commutes" $
      property $ forAll genMonths $ \a -> forAll genMonths $ \b -> (a <> b) == (b <> a)

  testLaws (semigroupLaws (Proxy @Months))
  testLaws (monoidLaws (Proxy @Months))

  describe "addMonthsChecked/diffMonths (bounded calendar algebra, in-range, AUDIT-37)" $ do
    it "addMonthsChecked mempty leaves the month unchanged" $
      property $ forAll genYearMonth $ \ym -> addMonthsChecked mempty ym === Right ym

    it "diffMonths ym ym == mempty" $
      property $ forAll genYearMonth $ \ym -> diffMonths ym ym === mempty

    it "addMonthsChecked (diffMonths b a) a == Right b" $
      property $ forAll genYearMonth $ \a -> forAll genYearMonth $ \b ->
        addMonthsChecked (diffMonths b a) a === Right b

    it "shifting by two deltas in sequence equals shifting by their sum" $
      property $ forAll genYearMonth $ \ym -> forAll genMonths $ \m1 -> forAll genMonths $ \m2 ->
        (addMonthsChecked m1 ym >>= addMonthsChecked m2) === addMonthsChecked (m1 <> m2) ym

  describe "bounded YearMonth shift algebra (AUDIT-37)" $ do
    it "addMonthsClamped never escapes [1900-01, 2200-12], for explicit boundary deltas on both calendar edges" $
      and [ inCalendarBounds (addMonthsClamped delta edge) | delta <- boundaryDeltas, edge <- [ym1900, ym2200] ]
        `shouldBe` True

    it "a huge positive delta clamps to exactly 2200-12 (an 'Int'-overflowing add must never wrap down to 1900-01 instead)" $
      [addMonthsClamped (Months maxBound) ym1900, addMonthsClamped (Months maxBound) ym2200]
        `shouldBe` [ym2200, ym2200]

    it "a huge negative delta clamps to exactly 1900-01 (an 'Int'-overflowing add must never wrap up to 2200-12 instead)" $
      [addMonthsClamped (Months (minBound + 1)) ym1900, addMonthsClamped (Months (minBound + 1)) ym2200]
        `shouldBe` [ym1900, ym1900]

    it "addMonthsClamped never escapes [1900-01, 2200-12], for arbitrary n and arbitrary ym" $
      property $ \n -> forAll genYearMonth $ \ym -> inCalendarBounds (addMonthsClamped (Months n) ym)

    it "nextYearMonth never escapes [1900-01, 2200-12] (stays put at 2200-12)" $
      inCalendarBounds (nextYearMonth ym2200) `shouldBe` True

    it "nextYearMonth never escapes [1900-01, 2200-12], for arbitrary ym" $
      property $ forAll genYearMonth $ \ym -> inCalendarBounds (nextYearMonth ym)

    it "prevYearMonth never escapes [1900-01, 2200-12] (stays put at 1900-01)" $
      inCalendarBounds (prevYearMonth ym1900) `shouldBe` True

    it "prevYearMonth never escapes [1900-01, 2200-12], for arbitrary ym" $
      property $ forAll genYearMonth $ \ym -> inCalendarBounds (prevYearMonth ym)

    it "addMonthsChecked returns Left (InvalidYear _) iff the unclamped target year falls outside [1900, 2200], for explicit boundary deltas on both calendar edges" $
      conjoin [ addMonthsCheckedAgreesWithTargetYear delta edge | delta <- boundaryDeltas, edge <- [ym1900, ym2200] ]

    it "addMonthsChecked returns Left (InvalidYear _) iff the unclamped target year falls outside [1900, 2200], for arbitrary n and arbitrary ym" $
      property $ \n -> forAll genYearMonth $ \ym -> addMonthsCheckedAgreesWithTargetYear (Months n) ym

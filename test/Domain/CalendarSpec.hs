module Domain.CalendarSpec (spec) where

import Data.Group (invert, (~~))
import Domain.Calendar
import Domain.Gen (genYearMonth)
import Torsor (add, difference)
import Test.Hspec
import Test.QuickCheck

genMonths :: Gen Months
genMonths = Months <$> choose (-120, 120)

ymTuple :: YearMonth -> (Int, Int)
ymTuple (YearMonthV y m) = (y, m)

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

  describe "Torsor YearMonth Months" $ do
    it "add mempty leaves the month unchanged" $
      property $ forAll genYearMonth $ \ym -> add (mempty :: Months) ym == ym

    it "difference ym ym == mempty" $
      property $ forAll genYearMonth $ \ym -> difference ym ym == (mempty :: Months)

    it "add (difference b a) a == b" $
      property $ forAll genYearMonth $ \a -> forAll genYearMonth $ \b ->
        add (difference b a) a == b

    it "shifting by two deltas in sequence equals shifting by their sum" $
      property $ forAll genYearMonth $ \ym -> forAll genMonths $ \m1 -> forAll genMonths $ \m2 ->
        add m2 (add m1 ym) == add (m1 <> m2) ym

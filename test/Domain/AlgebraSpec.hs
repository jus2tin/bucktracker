module Domain.AlgebraSpec (spec) where

import Data.Group (invert, (~~))
import Data.List.NonEmpty (toList)
import Domain.Algebra
import Domain.Gen (genCents)
import Torsor (add, difference)
import Test.Hspec
import Test.QuickCheck

genBalance :: Gen Balance
genBalance = Balance <$> genCents

spec :: Spec
spec = do
  describe "Group Cents" $ do
    it "invert is its own inverse" $
      property $ forAll genCents $ \c -> invert (invert c) == c

    it "c <> invert c == mempty" $
      property $ forAll genCents $ \c -> (c <> invert c) == mempty

    it "c ~~ c == mempty" $
      property $ forAll genCents $ \c -> (c ~~ c) == mempty

    it "a ~~ b == a <> invert b" $
      property $ forAll genCents $ \a -> forAll genCents $ \b -> (a ~~ b) == (a <> invert b)

  describe "Abelian Cents" $
    it "<> commutes" $
      property $ forAll genCents $ \a -> forAll genCents $ \b -> (a <> b) == (b <> a)

  describe "jordanSplit" $ do
    it "the positive half is never negative" $
      property $ forAll genCents $ \c -> fst (jordanSplit c) >= zeroCents

    it "the negative half is never positive" $
      property $ forAll genCents $ \c -> snd (jordanSplit c) <= zeroCents

    it "the two halves sum back to the original" $
      property $ forAll genCents $ \c -> let (pos, neg) = jordanSplit c in (pos <> neg) == c

  describe "monus" $ do
    it "never goes negative" $
      property $ forAll genCents $ \a -> forAll genCents $ \b -> monus a b >= zeroCents

    it "equals ordinary (Group) subtraction whenever that's already non-negative" $
      property $ forAll genCents $ \a -> forAll genCents $ \b ->
        (a ~~ b) >= zeroCents ==> monus a b == (a ~~ b)

  describe "splitEvenlyAt (parity with splitEvenly)" $
    it "matches the clamped index into splitEvenly's own list" $
      property $ forAll genCents $ \amt n idx ->
        let count = min 10000 (max 1 n)
            parts = toList (splitEvenly amt n)
            clampedIdx = max 0 (min (count - 1) idx)
        in splitEvenlyAt amt n idx == parts !! clampedIdx

  describe "Torsor Balance Cents" $ do
    it "shifting by zeroCents leaves the balance unchanged" $
      property $ forAll genBalance $ \bal -> add zeroCents bal == bal

    it "difference bal bal == zeroCents" $
      property $ forAll genBalance $ \bal -> difference bal bal == zeroCents

    it "add (difference b a) a == b" $
      property $ forAll genBalance $ \a -> forAll genBalance $ \b -> add (difference b a) a == b

    it "shifting by two deltas in sequence equals shifting by their sum" $
      property $ forAll genBalance $ \bal -> forAll genCents $ \d1 -> forAll genCents $ \d2 ->
        add d2 (add d1 bal) == add (d1 <> d2) bal

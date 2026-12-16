module Domain.AlgebraSpec (spec) where

import Data.Group (invert, (~~))
import Data.List.NonEmpty (toList)
import Data.Maybe (listToMaybe)
import Data.Proxy (Proxy (Proxy))
import Domain.Algebra
import Domain.Gen (genCents)
import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Classes.Base (eqLaws, monoidLaws, ordLaws, semigroupLaws)
import Test.Laws (testLaws)

spec :: Spec
spec = do
  testLaws (eqLaws (Proxy @Cents))
  testLaws (ordLaws (Proxy @Cents))
  testLaws (semigroupLaws (Proxy @Cents))
  testLaws (monoidLaws (Proxy @Cents))
  testLaws (eqLaws (Proxy @PositiveCents))
  testLaws (ordLaws (Proxy @PositiveCents))
  testLaws (semigroupLaws (Proxy @PositiveCents))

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
        in Just (splitEvenlyAt amt n idx) === listToMaybe (drop clampedIdx parts)

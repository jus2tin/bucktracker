module Domain.PercentageSpec (spec) where

import Data.Group (invert, (~~))
import Data.Proxy (Proxy (Proxy))
import Domain.Algebra (positiveCentsToCents)
import Domain.Gen (genCents, genPositiveCents)
import Domain.Percentage
import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Classes.Base (monoidLaws, semigroupLaws)
import Test.Laws (testLaws)

-- | Every 'BasisPoints' value in production always comes from
-- 'ratioBasisPoints' or 'allocateBasisPoints' (its own Haddock) — this
-- generator stays faithful to that instead of needing the
-- (deliberately unexported) raw constructor.
genBp :: Gen BasisPoints
genBp = ratioBasisPoints <$> genCents <*> (positiveCentsToCents <$> genPositiveCents)

spec :: Spec
spec = do
  testLaws (semigroupLaws (Proxy @BasisPoints))
  testLaws (monoidLaws (Proxy @BasisPoints))

  describe "Group BasisPoints" $ do
    it "invert is its own inverse" $
      property $ forAll genBp $ \bp -> invert (invert bp) == bp

    it "bp <> invert bp == mempty" $
      property $ forAll genBp $ \bp -> (bp <> invert bp) == mempty

    it "bp ~~ bp == mempty" $
      property $ forAll genBp $ \bp -> (bp ~~ bp) == mempty

  describe "Abelian BasisPoints" $
    it "<> commutes" $
      property $ forAll genBp $ \a -> forAll genBp $ \b -> (a <> b) == (b <> a)

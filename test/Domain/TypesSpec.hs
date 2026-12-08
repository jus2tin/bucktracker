module Domain.TypesSpec (spec) where

import Data.List.NonEmpty (toList)
import Domain.Error (DomainError (..))
import Domain.Gen (genDayIn, genYearMonth)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "Cents" $ do
    it "zeroCents is the identity for <>" $
      property $ \c -> (c <> zeroCents) == c && (zeroCents <> c) == c

    it "negateCents is its own inverse" $
      property $ \c -> negateCents (negateCents c) == c

    it "c <> negateCents c == zeroCents" $
      property $ \c -> (c <> negateCents c) == zeroCents

  describe "splitEvenly (invariant 3, generic form)" $ do
    it "always sums back to the original" $
      property $ \amount n -> mconcat (toList (splitEvenly amount n)) == amount

    it "has exactly 'min 10000 (max 1 n)' lines" $
      property $ \amount n -> length (toList (splitEvenly amount n)) == min 10000 (max 1 n)

    it "caps at 10,000 lines for an arbitrarily huge n, while still summing exactly (Track B §3.1, Step 9)" $
      property $ \amount (Positive extra) ->
        let hugeN = 10000 + extra
            parts = toList (splitEvenly amount hugeN)
        in length parts == 10000 && mconcat parts == amount

    it "caps at 10,000 lines even at maxBound, without allocating a multi-gigabyte list" $ do
      let parts = toList (splitEvenly (cents 100) maxBound)
      length parts `shouldBe` 10000
      mconcat parts `shouldBe` cents 100

  describe "splitEvenly (explicit boundary cases)" $ do
    it "splits a zero-cent total into all-zero lines" $
      toList (splitEvenly zeroCents 4) `shouldBe` [zeroCents, zeroCents, zeroCents, zeroCents]

    it "distributes a non-divisible positive remainder onto the first lines" $
      toList (splitEvenly (cents 1000) 3) `shouldBe` [cents 334, cents 333, cents 333]

    it "distributes a non-divisible negative remainder as negative cents, not positive (AUDIT: a refund-style split must not flip sign)" $
      toList (splitEvenly (cents (-1000)) 3) `shouldBe` [cents (-334), cents (-333), cents (-333)]

    it "puts a single odd cent on the first line and leaves the rest at zero" $
      toList (splitEvenly (cents 1) 5) `shouldBe` [cents 1, zeroCents, zeroCents, zeroCents, zeroCents]

  describe "scaleCents" $ do
    it "multiplies the whole-cents value directly" $
      scaleCents 3 (cents 334) `shouldBe` cents 1002

    it "scaling by zero always yields zeroCents" $
      property $ \amt -> scaleCents 0 amt == zeroCents

    it "is equivalent to repeated addition for a small non-negative factor (e.g. \"save N months ahead\")" $
      property $ \amt ->
        forAll (choose (0, 50)) $ \n ->
          scaleCents (fromIntegral n) amt == mconcat (replicate n amt)

  describe "mkYearMonth" $ do
    it "rejects months outside [1,12] with InvalidMonth, regardless of the year" $
      property $ \y m ->
        (m < 1 || m > 12) ==>
          mkYearMonth y m == Left (InvalidMonth m)

    it "accepts every month within [1,12] and year within [1900,2200]" $
      property $ \y m ->
        let m' = 1 + (m `mod` 12) -- always in [1,12], even for negative/extreme m
            y' = 1900 + (abs y `mod` 301) -- always in [1900,2200]
        in case mkYearMonth y' m' of
             Right ym -> ym.month == m' && ym.year == y'
             Left _   -> False

    it "rejects years outside [1900,2200] with InvalidYear, given a valid month (AUDIT-01)" $
      property $ \y m ->
        let m' = 1 + (m `mod` 12)
        in (y < 1900 || y > 2200) ==>
             mkYearMonth y m' == Left (InvalidYear y)

    it "rejects maxBound/minBound years without looping or crashing (AUDIT-01)" $ do
      mkYearMonth maxBound 1 `shouldBe` Left (InvalidYear maxBound)
      mkYearMonth minBound 1 `shouldBe` Left (InvalidYear minBound)

  describe "nextYearMonth / prevYearMonth" $ do
    it "are each other's inverse" $
      property $ \ym -> prevYearMonth (nextYearMonth ym) == ym

    it "December rolls forward into January of the following year" $
      case (mkYearMonth 2026 12, mkYearMonth 2027 1) of
        (Right december, Right january) -> nextYearMonth december `shouldBe` january
        _ -> expectationFailure "mkYearMonth should succeed for a valid year/month"

    it "January rolls backward into December of the previous year" $
      case (mkYearMonth 2027 1, mkYearMonth 2026 12) of
        (Right january, Right december) -> prevYearMonth january `shouldBe` december
        _ -> expectationFailure "mkYearMonth should succeed for a valid year/month"

  describe "dayToYearMonth" $
    it "matches the month a day was generated for" $
      property $
        forAll genYearMonth $ \ym ->
          forAll (genDayIn ym) $ \day ->
            dayToYearMonth day === ym

  describe "yearMonthToText / parseYearMonth" $ do
    it "round-trips through every YearMonth Domain.Gen produces" $
      property $ \ym -> parseYearMonth (yearMonthToText ym) == Just ym

    it "formats as YYYY-MM" $
      case mkYearMonth 2026 3 of
        Right ym -> yearMonthToText ym `shouldBe` "2026-03"
        Left _   -> expectationFailure "mkYearMonth 2026 3 should succeed"

    it "rejects garbage" $
      parseYearMonth "not-a-month" `shouldBe` Nothing

    it "rejects a month outside [1,12]" $
      parseYearMonth "2026-13" `shouldBe` Nothing

    it "rejects a year outside [1900,2200], including maxBound (AUDIT-01: no 1.2-billion-month OOM / infinite loop)" $ do
      parseYearMonth "99999999-01" `shouldBe` Nothing
      parseYearMonth "9223372036854775807-12" `shouldBe` Nothing
      parseYearMonth "1899-12" `shouldBe` Nothing
      parseYearMonth "2201-01" `shouldBe` Nothing

    it "rejects a 20-digit year that would wrap Int64, instead of silently accepting a wrapped month (AUDIT-20)" $
      parseYearMonth "18446744073709553642-05" `shouldBe` Nothing

  describe "AccountType (Step SET-4: CreditCard)" $ do
    it "accountTypeFromText . accountTypeToText round-trips every AccountType" $
      property $ \ty -> accountTypeFromText (accountTypeToText ty) == Just ty

    it "CreditCard round-trips through its canonical \"credit_card\" text" $ do
      accountTypeToText CreditCard `shouldBe` "credit_card"
      accountTypeFromText "credit_card" `shouldBe` Just CreditCard

    it "CreditCard is on-budget" $
      isOnBudgetType CreditCard `shouldBe` True

  describe "toggleCleared" $ do
    it "is its own inverse" $
      property $ \s -> toggleCleared (toggleCleared s) == s

    it "never changes a Reconciled status (reconciling is an account-wide action, not a per-row toggle)" $
      toggleCleared Reconciled `shouldBe` Reconciled

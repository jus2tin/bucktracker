module Api.MoneySpec (spec) where

import Domain.Money
  ( basisPointsToPercentText
  , centsToEuroText
  , parseNonZeroSignedEuros
  , parsePercentToBasisPoints
  , parsePositiveEuros
  , parseSignedEuros
  )
import qualified Data.Text as Text
import Domain.Gen ()
import Domain.Percentage (mkRawBasisPoints)
import Domain.Types (cents, zeroCents)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "parseSignedEuros" $ do
    it "parses a plain positive amount" $
      parseSignedEuros "12.34" `shouldBe` Just (cents 1234)

    it "parses a negative amount with a leading -" $
      parseSignedEuros "-25.50" `shouldBe` Just (cents (-2550))

    it "accepts a comma as the decimal separator" $
      parseSignedEuros "12,34" `shouldBe` Just (cents 1234)

    it "accepts a negative comma-decimal amount" $
      parseSignedEuros "-12,34" `shouldBe` Just (cents (-1234))

    it "accepts a whole-euro amount with no decimal part" $
      parseSignedEuros "12" `shouldBe` Just (cents 1200)

    it "accepts a single decimal digit, padded to two" $
      parseSignedEuros "12.5" `shouldBe` Just (cents 1250)

    it "rejects garbage" $
      parseSignedEuros "not a number" `shouldBe` Nothing

    it "rejects an empty string" $
      parseSignedEuros "" `shouldBe` Nothing

    it "rejects a whole-euro amount over the 100 billion bound, instead of silently overflowing Int64" $
      -- 10^17 euros: previously accepted, then 'whole * 100' overflowed
      -- Int64 (Architect review S-2).
      parseSignedEuros "100000000000000000" `shouldBe` Nothing

    it "accepts exactly the 100 billion euro bound" $
      parseSignedEuros "100000000000" `shouldBe` Just (cents 10000000000000)

    it "rejects one euro over the bound" $
      parseSignedEuros "100000000001" `shouldBe` Nothing

    it "rejects a 20-digit whole-euro amount that would wrap Int64, instead of silently accepting a wrapped amount (AUDIT-20)" $
      parseSignedEuros "18446744073709551617.00" `shouldBe` Nothing

    it "rejects a 20-digit whole-euro amount with no decimal part (AUDIT-20)" $
      parseSignedEuros "18446744073709551622" `shouldBe` Nothing

    it "accepts an explicit leading + (AUDIT-38: parseScaledDecimal2's shared optional-sign parse)" $
      parseSignedEuros "+25,50" `shouldBe` Just (cents 2550)

  describe "parseNonZeroSignedEuros" $ do
    it "rejects a zero amount" $ do
      parseNonZeroSignedEuros "0" `shouldBe` Nothing
      parseNonZeroSignedEuros "0.00" `shouldBe` Nothing
      parseNonZeroSignedEuros "-0.00" `shouldBe` Nothing

    it "accepts any non-zero signed amount" $
      parseNonZeroSignedEuros "-5.00" `shouldBe` Just (cents (-500))

  describe "parsePositiveEuros" $ do
    it "rejects zero" $
      parsePositiveEuros "0.00" `shouldBe` Nothing

    it "rejects a negative amount" $
      parsePositiveEuros "-5.00" `shouldBe` Nothing

    it "accepts a positive amount" $
      parsePositiveEuros "5.00" `shouldBe` Just (cents 500)

  describe "centsToEuroText" $ do
    it "formats a positive amount" $
      centsToEuroText (cents 1234) `shouldBe` "12.34"

    it "formats a negative amount with a single leading -" $
      centsToEuroText (cents (-2550)) `shouldBe` "-25.50"

    it "formats zero" $
      centsToEuroText zeroCents `shouldBe` "0.00"

    it "formats Int64's minBound cleanly, instead of the two's-complement 'abs minBound == minBound' corruption" $
      -- Before going through Integer, this used to format as
      -- "--92233720368547759.92"-style nonsense.
      centsToEuroText (cents minBound) `shouldBe` "-92233720368547758.08"

    it "round-trips through parseSignedEuros for every amount Domain.Gen produces (well within the parser's bound)" $
      property $ \c -> parseSignedEuros (centsToEuroText c) == Just c

  describe "parsePercentToBasisPoints (TF2-04)" $ do
    it "parses a plain positive percent" $
      parsePercentToBasisPoints "4.50" `shouldBe` Just (mkRawBasisPoints 450)

    it "parses a negative percent with a leading -" $
      parsePercentToBasisPoints "-2.50" `shouldBe` Just (mkRawBasisPoints (-250))

    it "accepts a comma as the decimal separator" $
      parsePercentToBasisPoints "4,50" `shouldBe` Just (mkRawBasisPoints 450)

    it "accepts a negative comma-decimal percent" $
      parsePercentToBasisPoints "-2,5" `shouldBe` Just (mkRawBasisPoints (-250))

    it "accepts a whole-percent amount with no decimal part" $
      parsePercentToBasisPoints "12" `shouldBe` Just (mkRawBasisPoints 1200)

    it "accepts a single decimal digit, padded to two" $
      parsePercentToBasisPoints "4.5" `shouldBe` Just (mkRawBasisPoints 450)

    it "rejects garbage" $
      parsePercentToBasisPoints "not a rate" `shouldBe` Nothing

    it "rejects an empty string" $
      parsePercentToBasisPoints "" `shouldBe` Nothing

    it "rejects more than two decimal digits" $
      parsePercentToBasisPoints "4.567" `shouldBe` Nothing

    it "rejects a whole part over the parser's own 1,000,000% bound" $
      parsePercentToBasisPoints "1000001" `shouldBe` Nothing

    it "accepts exactly the parser's own 1,000,000% bound" $
      parsePercentToBasisPoints "1000000" `shouldBe` Just (mkRawBasisPoints 100000000)

    it "rejects a 20-digit whole-percent amount that would otherwise wrap Int64" $
      parsePercentToBasisPoints "18446744073709551622" `shouldBe` Nothing

    it "accepts an explicit leading + (AUDIT-38)" $
      parsePercentToBasisPoints "+4.50" `shouldBe` Just (mkRawBasisPoints 450)

    it "round-trips every in-bounds BasisPoints through its own basisPointsToPercentText rendering (minus the trailing %, which this parser never consumes)" $
      property $
        forAll (choose (-100000099, 100000099)) $ \bp ->
          parsePercentToBasisPoints (Text.dropEnd 1 (basisPointsToPercentText (mkRawBasisPoints bp))) == Just (mkRawBasisPoints bp)

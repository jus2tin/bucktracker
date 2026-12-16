module Domain.ValidationSpec (spec) where

import qualified Data.Text as Text
import Data.Time (fromGregorian)
import Domain.Error (DomainError (DateOutOfRange, EmptyName, InvalidCharacters, NameTooLong))
import Domain.Validation (Validation (..), nonEmptyName, validateDayBounds, validatePayee)
import Test.Hspec
import Test.QuickCheck hiding (Failure, Success)

spec :: Spec
spec = do
  describe "nonEmptyName (AUDIT-08)" $ do
    it "rejects an empty or whitespace-only name" $
      nonEmptyName "account" "   " `shouldBe` Left (EmptyName "account")

    it "trims surrounding whitespace from an otherwise valid name" $
      nonEmptyName "account" "  Checking  " `shouldBe` Right "Checking"

    it "rejects a name containing a control character" $
      nonEmptyName "account" "Checking\t1" `shouldBe` Left (InvalidCharacters "account")

    it "rejects a name longer than 80 characters" $
      nonEmptyName "account" (Text.replicate 81 "x") `shouldBe` Left (NameTooLong "account" 80)

    it "accepts a name exactly 80 characters long" $
      nonEmptyName "account" (Text.replicate 80 "x") `shouldBe` Right (Text.replicate 80 "x")

  describe "validateDayBounds (AUDIT-42)" $ do
    it "accepts both ends of [1900, 2200]" $ do
      validateDayBounds (fromGregorian 1900 1 1) `shouldBe` Right (fromGregorian 1900 1 1)
      validateDayBounds (fromGregorian 2200 12 31) `shouldBe` Right (fromGregorian 2200 12 31)

    it "rejects the day just outside either end" $ do
      validateDayBounds (fromGregorian 1899 12 31) `shouldBe` Left (DateOutOfRange (fromGregorian 1899 12 31))
      validateDayBounds (fromGregorian 2201 1 1) `shouldBe` Left (DateOutOfRange (fromGregorian 2201 1 1))

  describe "validatePayee (AUDIT-08)" $ do
    it "trims surrounding whitespace" $
      validatePayee "  Supermarket  " `shouldBe` Right "Supermarket"

    it "allows an empty payee" $
      validatePayee "   " `shouldBe` Right ""

    it "rejects a payee containing a control character" $
      validatePayee "Super\nmarket" `shouldBe` Left (InvalidCharacters "payee")

    it "rejects a payee longer than 160 characters" $
      validatePayee (Text.replicate 161 "x") `shouldBe` Left (NameTooLong "payee" 160)

    it "accepts a payee exactly 160 characters long" $
      validatePayee (Text.replicate 160 "x") `shouldBe` Right (Text.replicate 160 "x")

  describe "Validation (AUDIT-40)" $ do
    it "combines two Failures via their Semigroup, in left-to-right order, instead of short-circuiting on the first" $
      ((\_ _ -> ()) <$> Failure ["left"] <*> Failure ["right"]) `shouldBe` Failure ["left", "right" :: String]

    it "a single Failure wins over a Success on either side (<*>), unaccumulated" $ do
      ((\_ _ -> ()) <$> Failure ["only"] <*> Success (1 :: Int)) `shouldBe` Failure ["only" :: String]
      ((\_ _ -> ()) <$> Success (1 :: Int) <*> Failure ["only"]) `shouldBe` Failure ["only" :: String]

    it "Success <*> Success applies the function, never touching the Semigroup" $
      (Success (+ 1) <*> Success (41 :: Int) :: Validation [String] Int) `shouldBe` Success 42

    it "accumulates every Failure across a longer applicative chain, not just the first and last" $
      ( (\_ _ _ -> ())
          <$> Failure ["a"]
          <*> Failure ["b"]
          <*> Failure ["c" :: String]
      )
        `shouldBe` Failure ["a", "b", "c"]

    it "property: accumulates both sides' errors regardless of which Failures are present" $
      property $ \(xs :: [Int]) (ys :: [Int]) ->
        let combine = (\_ _ -> ()) <$> asValidation xs <*> asValidation ys
         in case (xs, ys) of
              ([], []) -> combine === Success ()
              _        -> combine === Failure (xs ++ ys)

-- | 'Success' for no errors, 'Failure' otherwise — used by the
-- accumulation property above to build a 'Validation' from either side
-- of an arbitrary error list, regardless of whether it's empty.
asValidation :: [Int] -> Validation [Int] ()
asValidation [] = Success ()
asValidation es = Failure es

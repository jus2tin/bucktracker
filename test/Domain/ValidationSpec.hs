module Domain.ValidationSpec (spec) where

import Data.Proxy (Proxy (Proxy))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (fromGregorian)
import Domain.Error (DomainError (DateOutOfRange, EmptyName, InvalidCharacters, NameTooLong))
import Domain.Gen ()
import Domain.Types (importHashToText, mkImportHash)
import Domain.Validation (Validation (..), boundedDayToDay, mkBoundedDay, mkPayeeText, mkSha256Hex, nonEmptyName, payeeTextToText, sha256HexToText, validateDayBounds, validatePayee)
import Test.Hspec
import Test.QuickCheck hiding (Failure, Success)
import Test.QuickCheck.Classes.Base (applicativeLaws, functorLaws)
import Test.Laws (testLaws)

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

  describe "mkBoundedDay / boundedDayToDay (AUDIT-48-F3: round trip)" $
    it "mkBoundedDay . boundedDayToDay is idempotent on every already-valid BoundedDay (Domain.Gen's Arbitrary Day stays within [1900, 2200])" $
      property $ \day -> case mkBoundedDay day of
        Left err -> counterexample ("Arbitrary Day generated an out-of-range day: " ++ show day ++ " -> " ++ show err) False
        Right bd -> mkBoundedDay (boundedDayToDay bd) === Right bd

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

  describe "mkPayeeText / payeeTextToText (AUDIT-48-F3: round trip)" $
    it "mkPayeeText . payeeTextToText is idempotent on every value mkPayeeText can produce" $
      forAll (genText `suchThatMap` (either (const Nothing) Just . mkPayeeText)) $ \p ->
        mkPayeeText (payeeTextToText p) === Right p

  describe "mkSha256Hex (AUDIT-48)" $ do
    it "accepts exactly 64 lowercase hex characters" $
      mkSha256Hex (Text.replicate 64 "a") `shouldSatisfy` isJustHash

    it "rejects 63 characters" $
      mkSha256Hex (Text.replicate 63 "a") `shouldBe` Nothing

    it "rejects 65 characters" $
      mkSha256Hex (Text.replicate 65 "a") `shouldBe` Nothing

    it "rejects uppercase hex digits (closing the case-confusion edge case)" $
      mkSha256Hex (Text.replicate 64 "A") `shouldBe` Nothing

    it "rejects a non-hex character among otherwise-valid digits" $
      mkSha256Hex (Text.replicate 63 "a" <> "g") `shouldBe` Nothing

    it "round-trips an accepted digest unchanged through sha256HexToText" $
      forAll genHexDigest $ \t -> fmap sha256HexToText (mkSha256Hex t) === Just t

  describe "mkImportHash (AUDIT-48: total/normalizing, never rejects)" $ do
    it "strips control characters" $
      importHashToText (mkImportHash "abc\tdef") `shouldBe` "abcdef"

    it "truncates to 256 characters" $
      Text.length (importHashToText (mkImportHash (Text.replicate 300 "x"))) `shouldBe` 256

    it "is idempotent: re-normalizing an already-normalized hash changes nothing" $
      forAll genText $ \t -> let normalized = mkImportHash t in mkImportHash (importHashToText normalized) === normalized

  -- AUDIT-43: the laws alone would still hold for an 'Applicative'
  -- that stops at its first 'Failure', so the accumulation property
  -- below is what actually pins the one thing 'Validation' exists for.
  testLaws (functorLaws (Proxy @(Validation [Int])))
  testLaws (applicativeLaws (Proxy @(Validation [Int])))

  describe "Validation (AUDIT-40)" $
    it "accumulates both sides' errors left to right, whichever Failures are present" $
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

-- | 'Nothing' means 'mkSha256Hex' unexpectedly rejected an input the
-- test built to already be exactly 64 lowercase hex characters.
isJustHash :: Maybe a -> Bool
isJustHash Nothing  = False
isJustHash (Just _) = True

-- | Exactly 64 lowercase hex characters, for 'mkSha256Hex'’s round-trip
-- property.
genHexDigest :: Gen Text
genHexDigest = Text.pack <$> vectorOf 64 (elements (['0' .. '9'] ++ ['a' .. 'f']))

-- | An arbitrary 'Text', including non-ASCII, for 'mkImportHash'’s
-- idempotence property (mirrors "Api.V1Spec"'s own @genText@).
genText :: Gen Text
genText = Text.pack . getUnicodeString <$> arbitrary

-- | QuickCheck law coverage for 'Api.Form'’s 'Web.HttpApiData'
-- instances (CLAUDE.md "QuickCheck Lawfulness for Non-Derived Type
-- Class Instances"): every id instance and 'Domain.Types.YearMonth'
-- round-trips through 'parseUrlPiece' \/ 'toUrlPiece' for every
-- /strictly positive/ 'Data.Int.Int64' (AUDIT-38: every id instance now
-- goes through 'Domain.Id.mkPositiveId' via @AsPositiveId@ — a
-- 'Servant.Capture'd route segment now rejects @0@ and every negative
-- id outright, exactly like the @parsePositiveXxxId@ form-field
-- parsers already did, rather than letting either reach a handler's
-- own "not found" lookup). Every instance also rejects garbage input
-- (now including the literal @"0"@ and a negative digit string)
-- instead of silently wrapping it.
module Api.FormSpec (spec) where

import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Web.FormUrlEncoded (urlDecodeAsForm)
import Web.HttpApiData (FromHttpApiData (parseUrlPiece), ToHttpApiData (toUrlPiece))

import Api.Form
import Api.Transactions.Form (NewInflowForm (..), NewSpendingForm (..), NewTransferForm (..))
import Domain.Gen (genYearMonth, testId)
import Domain.Id (unsafeSyntheticId)
import Domain.Settings (AccentPalette, DefaultLanding, NumberLocale, ThemeMode, UiDensity)
import Domain.Transaction.Filter (StatusFilter)
import Domain.Types
import Test.Hspec
import Test.QuickCheck

-- | @parseUrlPiece . toUrlPiece == Right@, for any value of a
-- 'FromHttpApiData'\/'ToHttpApiData' pair.
roundTrips :: (Eq a, FromHttpApiData a, ToHttpApiData a) => a -> Bool
roundTrips x = parseUrlPiece (toUrlPiece x) == Right x

-- | A strictly positive 'Int64' (AUDIT-38) — the only range any id's
-- 'FromHttpApiData' instance accepts at all now, via
-- 'Domain.Id.mkPositiveId'.
genPositiveInt64 :: Gen Int64
genPositiveInt64 = getPositive <$> arbitrary

-- | A digit string of 20-40 characters, always starting with a nonzero
-- digit — unlike 'Domain.Gen.genOverflowDigits' (which allows a leading
-- zero and so can, rarely, still land inside 'Data.Int.Int64'’s range
-- once the leading zeroes are stripped), this one's numeric value is
-- always @>= 10^19@, which is always past 'Data.Int.Int64'’s own
-- 19-digit max — so it's guaranteed to be rejected by every id's
-- 'FromHttpApiData' instance, which (unlike @parseIsoDashedDate@'s much
-- narrower @[1900,2200]@ window) accepts the *entire* @Int64@ range.
genGuaranteedOverflowDigits :: Gen Text
genGuaranteedOverflowDigits = do
  n <- choose (19, 39)
  firstDigit <- elements ['1' .. '9']
  rest <- vectorOf n (elements ['0' .. '9'])
  pure (Text.pack (firstDigit : rest))

-- | Text no legitimate id\/'YearMonth' ever renders as: either
-- non-numeric, or a digit string guaranteed to overflow 'Data.Int.Int64'.
garbageUrlPieces :: Gen Text
garbageUrlPieces = oneof
  [ pure ""
  , pure "abc"
  , pure "12.5"
  , pure "-"
  , pure "0"
  , pure "-5"
  , genGuaranteedOverflowDigits
  ]

spec :: Spec
spec = do
  describe "FromHttpApiData/ToHttpApiData round-trip" $ do
    it "AccountId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> AccountId)
    it "CategoryGroupId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> CategoryGroupId)
    it "CategoryId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> CategoryId)
    it "TransactionId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> TransactionId)
    it "TransferId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> TransferId)
    it "RecurringRuleId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> RecurringRuleId)
    it "ScenarioId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> ScenarioId)
    it "ForecastEventId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> ForecastEventId)
    it "PayeeRuleId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> PayeeRuleId)
    it "WebhookId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> WebhookId)
    it "ApiTokenId" $ property $ forAll genPositiveInt64 $ roundTrips . (testId . fromIntegral :: Int64 -> ApiTokenId)
    it "StatusFilter" $ property $ forAll (elements [minBound .. maxBound]) $ \s -> roundTrips (s :: StatusFilter)
    it "YearMonth" $ property $ forAll genYearMonth roundTrips
    it "ThemeMode" $ property $ \m -> roundTrips (m :: ThemeMode)
    it "AccentPalette" $ property $ \p -> roundTrips (p :: AccentPalette)
    it "UiDensity" $ property $ \d -> roundTrips (d :: UiDensity)
    it "NumberLocale" $ property $ \l -> roundTrips (l :: NumberLocale)
    it "DefaultLanding" $ property $ \l -> roundTrips (l :: DefaultLanding)

    it "a non-positive AccountId does not round-trip (AUDIT-38: 0 and every negative value are both rejected)" $
      property $ \(n :: Int64) -> n <= 0 ==> isLeft (parseUrlPiece (toUrlPiece (unsafeSyntheticId n :: AccountId)) :: Either Text AccountId)

  describe "FromHttpApiData invalid URL piece rejection" $ do
    it "AccountId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text AccountId)
    it "CategoryGroupId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text CategoryGroupId)
    it "CategoryId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text CategoryId)
    it "TransactionId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text TransactionId)
    it "TransferId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text TransferId)
    it "RecurringRuleId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text RecurringRuleId)
    it "ScenarioId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text ScenarioId)
    it "ForecastEventId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text ForecastEventId)
    it "PayeeRuleId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text PayeeRuleId)
    it "WebhookId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text WebhookId)
    it "ApiTokenId rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid id" :: Either Text ApiTokenId)
    it "StatusFilter rejects anything but its own four spellings" $
      property $ forAll (oneof [garbageUrlPieces, Text.pack <$> arbitrary, elements ["Cleared", " cleared", "any"]]) $ \t ->
        t `notElem` ["", "uncleared", "cleared", "reconciled"] ==>
          parseUrlPiece t == (Left "invalid status filter" :: Either Text StatusFilter)
    it "YearMonth rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> isLeft (parseUrlPiece t :: Either Text YearMonth)
    it "YearMonth rejects a non-YYYY-MM string" $
      (parseUrlPiece "not-a-month" :: Either Text YearMonth) `shouldBe` Left "invalid YearMonth (expected YYYY-MM)"
    it "YearMonth rejects a month outside [1,12]" $
      parseYearMonth "2026-13" `shouldBe` Nothing
    it "ThemeMode rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid theme mode" :: Either Text ThemeMode)
    it "AccentPalette rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid accent palette" :: Either Text AccentPalette)
    it "UiDensity rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid density" :: Either Text UiDensity)
    it "NumberLocale rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid locale" :: Either Text NumberLocale)
    it "DefaultLanding rejects garbage" $
      property $ forAll garbageUrlPieces $ \t -> parseUrlPiece t == (Left "invalid default landing page" :: Either Text DefaultLanding)

  describe "parsePositiveAccountId" $ do
    it "round-trips every positive Int64" $
      property $ forAll (getPositive <$> arbitrary) $ \n ->
        parsePositiveAccountId (toUrlPiece (n :: Int64)) == Just (testId (fromIntegral n))
    it "rejects zero and every negative value" $
      property $ \n -> n <= 0 ==> isNothing (parsePositiveAccountId (toUrlPiece (n :: Int64)))

  describe "parsePositiveCategoryId" $ do
    it "round-trips every positive Int64" $
      property $ forAll (getPositive <$> arbitrary) $ \n ->
        parsePositiveCategoryId (toUrlPiece (n :: Int64)) == Just (testId (fromIntegral n))
    it "rejects zero and every negative value" $
      property $ \n -> n <= 0 ==> isNothing (parsePositiveCategoryId (toUrlPiece (n :: Int64)))

  describe "parsePositiveCategoryGroupId" $ do
    it "round-trips every positive Int64" $
      property $ forAll (getPositive <$> arbitrary) $ \n ->
        parsePositiveCategoryGroupId (toUrlPiece (n :: Int64)) == Just (testId (fromIntegral n))
    it "rejects zero and every negative value" $
      property $ \n -> n <= 0 ==> isNothing (parsePositiveCategoryGroupId (toUrlPiece (n :: Int64)))

  describe "parsePositiveTransactionId" $ do
    it "round-trips every positive Int64" $
      property $ forAll (getPositive <$> arbitrary) $ \n ->
        parsePositiveTransactionId (toUrlPiece (n :: Int64)) == Just (testId (fromIntegral n))
    it "rejects zero and every negative value" $
      property $ \n -> n <= 0 ==> isNothing (parsePositiveTransactionId (toUrlPiece (n :: Int64)))

  describe "parsePositivePayeeRuleId" $ do
    it "round-trips every positive Int64" $
      property $ forAll (getPositive <$> arbitrary) $ \n ->
        parsePositivePayeeRuleId (toUrlPiece (n :: Int64)) == Just (testId (fromIntegral n))
    it "rejects zero and every negative value" $
      property $ \n -> n <= 0 ==> isNothing (parsePositivePayeeRuleId (toUrlPiece (n :: Int64)))

  describe "parsePositiveRecurringRuleId" $ do
    it "round-trips every positive Int64" $
      property $ forAll (getPositive <$> arbitrary) $ \n ->
        parsePositiveRecurringRuleId (toUrlPiece (n :: Int64)) == Just (testId (fromIntegral n))
    it "rejects zero and every negative value" $
      property $ \n -> n <= 0 ==> isNothing (parsePositiveRecurringRuleId (toUrlPiece (n :: Int64)))

  describe "parsePositiveScenarioId" $ do
    it "round-trips every positive Int64" $
      property $ forAll (getPositive <$> arbitrary) $ \n ->
        parsePositiveScenarioId (toUrlPiece (n :: Int64)) == Just (testId (fromIntegral n))
    it "rejects zero and every negative value" $
      property $ \n -> n <= 0 ==> isNothing (parsePositiveScenarioId (toUrlPiece (n :: Int64)))

  describe "FromForm NewSpendingForm (AUDIT-37)" $ do
    it "round-trips every field, including repeated lineCategoryId/lineAmount split lines" $
      urlDecodeAsForm
        "accountId=5&date=2026-01-15&payee=Groceries&lineCategoryId=1&lineCategoryId=2&lineAmount=12.34&lineAmount=5.00"
        `shouldBe` Right NewSpendingForm
          { accountId = "5"
          , date = "2026-01-15"
          , payee = "Groceries"
          , lineCategoryIds = ["1", "2"]
          , lineAmounts = ["12.34", "5.00"]
          , quickAddSource = Nothing
          }

    it "carries quickAddSource through when present" $
      case (urlDecodeAsForm "accountId=5&date=2026-01-15&payee=Groceries&lineCategoryId=1&lineAmount=12.34&quickAddSource=quick-add" :: Either Text NewSpendingForm) of
        Right f  -> f.quickAddSource `shouldBe` Just "quick-add"
        Left err -> expectationFailure (Text.unpack err)

    it "a single, unrepeated split line still parses (lineCategoryIds/lineAmounts are singleton lists)" $
      case (urlDecodeAsForm "accountId=5&date=2026-01-15&payee=Rent&lineCategoryId=3&lineAmount=900.00" :: Either Text NewSpendingForm) of
        Right f  -> (f.lineCategoryIds, f.lineAmounts) `shouldBe` (["3"], ["900.00"])
        Left err -> expectationFailure (Text.unpack err)

    it "rejects a form missing a required field (no accountId)" $
      isLeft (urlDecodeAsForm "date=2026-01-15&payee=Groceries&lineCategoryId=1&lineAmount=12.34" :: Either Text NewSpendingForm)
        `shouldBe` True

    it "rejects a form missing a required field (no date)" $
      isLeft (urlDecodeAsForm "accountId=5&payee=Groceries&lineCategoryId=1&lineAmount=12.34" :: Either Text NewSpendingForm)
        `shouldBe` True

  describe "FromForm NewInflowForm/NewTransferForm (AUDIT-38: Generic-derived)" $ do
    it "NewInflowForm parses every field, defaulting a missing quickAddSource to Nothing" $
      case (urlDecodeAsForm "accountId=5&date=2026-01-15&payee=Salary&amount=1200.00" :: Either Text NewInflowForm) of
        Right f  -> (f.accountId, f.date, f.payee, f.amount, f.quickAddSource) `shouldBe` ("5", "2026-01-15", "Salary", "1200.00", Nothing)
        Left err -> expectationFailure (Text.unpack err)

    it "NewInflowForm carries quickAddSource through when present" $
      case (urlDecodeAsForm "accountId=5&date=2026-01-15&payee=Salary&amount=1200.00&quickAddSource=quick-add" :: Either Text NewInflowForm) of
        Right f  -> f.quickAddSource `shouldBe` Just "quick-add"
        Left err -> expectationFailure (Text.unpack err)

    it "NewInflowForm rejects a form missing a required field (no amount)" $
      isLeft (urlDecodeAsForm "accountId=5&date=2026-01-15&payee=Salary" :: Either Text NewInflowForm)
        `shouldBe` True

    it "NewTransferForm parses every field, defaulting a missing quickAddSource to Nothing" $
      case (urlDecodeAsForm "fromAccountId=1&toAccountId=2&date=2026-01-15&amount=50.00" :: Either Text NewTransferForm) of
        Right f  -> (f.fromAccountId, f.toAccountId, f.date, f.amount, f.quickAddSource) `shouldBe` ("1", "2", "2026-01-15", "50.00", Nothing)
        Left err -> expectationFailure (Text.unpack err)

    it "NewTransferForm rejects a form missing a required field (no toAccountId)" $
      isLeft (urlDecodeAsForm "fromAccountId=1&date=2026-01-15&amount=50.00" :: Either Text NewTransferForm)
        `shouldBe` True

    it "rejects a form missing a required field (no payee)" $
      isLeft (urlDecodeAsForm "accountId=5&date=2026-01-15&lineCategoryId=1&lineAmount=12.34" :: Either Text NewSpendingForm)
        `shouldBe` True

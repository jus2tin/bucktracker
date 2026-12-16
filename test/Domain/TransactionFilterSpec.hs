module Domain.TransactionFilterSpec (spec) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Text as Text
import Data.Time (Day, fromGregorian)
-- | Just the constructor, deliberately not @TransactionLine(..)@: that
-- would also import its @categoryId@ field label, which collides with
-- 'TransactionFilter''s own @categoryId@ under 'DuplicateRecordFields'
-- and makes any record *update* of either ambiguous (record update,
-- unlike '.'-field access, isn't disambiguated by the updated value's
-- type) — this module never needs to read a 'TransactionLine''s own
-- fields.
import Domain.Transaction (Transaction, TransactionLine (TransactionLine), mkInflowTransaction, mkSpendingTransaction)
import Domain.Transaction.Filter
  ( FilteredPage (..)
  , InvalidFilterRange (..)
  , StatusFilter (AnyStatus, OnlyCleared, OnlyReconciled, OnlyUncleared)
  , TransactionFilter (..)
  , defaultTransactionFilter
  , hasCrossMonthFacet
  , matchesFilter
  , paginateMatches
  , statusFilterFromText
  , statusFilterToText
  , validateFilterRanges
  )
import Domain.Types
  ( AccountId (AccountId)
  , CategoryId (CategoryId)
  , Cents
  , TransactionId (TransactionId)
  , TransactionStatus (Cleared, Uncleared)
  , YearMonth
  , cents
  , mkYearMonth
  )
import Test.Hspec
import Test.QuickCheck

-- | Total, retrying "smart constructor" helper (same convention as
-- "Domain.Gen"'s own 'Domain.Gen.genYearMonth') — every call site below
-- only ever passes an already-valid @(y, m)@, so the 'Left' branch is
-- unreachable, never assumed away with a partial function.
yearMonth :: Int -> Int -> YearMonth
yearMonth y m = case mkYearMonth y m of
  Right ok -> ok
  Left _ -> yearMonth y m

nov2026 :: YearMonth
nov2026 = yearMonth 2026 11

novDay :: Int -> Day
novDay = fromGregorian 2026 11

janDay :: Int -> Day
janDay = fromGregorian 2026 1

mkInflowSt :: TransactionStatus -> Int -> Text.Text -> Day -> Cents -> Transaction
mkInflowSt status n payee day amt = mkInflowTransaction (TransactionId (fromIntegral n)) (AccountId 1) day payee status amt Nothing

mkInflow :: Int -> Text.Text -> Day -> Cents -> Transaction
mkInflow = mkInflowSt Uncleared

mkSpend :: Int -> Int -> Text.Text -> Day -> Cents -> Transaction
mkSpend n catId payee day amt =
  mkSpendingTransaction
    (TransactionId (fromIntegral n))
    (AccountId 1)
    day
    payee
    Uncleared
    (TransactionLine (CategoryId (fromIntegral catId)) amt :| [])
    Nothing

-- | Every cross-month facet off, scoped to no particular month —
-- concrete per-facet assertions below each start from this and
-- override just the one facet (or two) under test.
globalFilter :: TransactionFilter
globalFilter = (defaultTransactionFilter nov2026) {monthScope = Nothing}

genPayeeText :: Gen Text.Text
genPayeeText = Text.pack <$> listOf1 (elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ " "))

genWhitespaceOnly :: Gen Text.Text
genWhitespaceOnly = Text.pack <$> listOf (elements " \t")

-- | A short, printable payee-like string, for the case-insensitivity
-- property: an 'Arbitrary' newtype (rather than a bare 'Gen') so it
-- shrinks sensibly under plain @property $ \\(PayeeText p) -> ...@.
newtype PayeeText = PayeeText Text.Text deriving stock (Show)

instance Arbitrary PayeeText where
  arbitrary = PayeeText <$> genPayeeText

spec :: Spec
spec = do
  describe "matchesFilter — payee search (queryText)" $ do
    it "case-insensitive substring: queryText=Just \"ALDI\" matches \"Aldi Markt 12\" and rejects \"Lidl\"" $ do
      let flt = globalFilter {queryText = Just "ALDI"}
          matching = mkInflow 1 "Aldi Markt 12" (novDay 5) (cents 1000)
          rejecting = mkInflow 2 "Lidl" (novDay 5) (cents 1000)
      matchesFilter flt matching `shouldBe` True
      matchesFilter flt rejecting `shouldBe` False

    it "is identical for an arbitrary payee under toLower vs. toUpper query text" $
      property $ \(PayeeText payee) (PayeeText q) ->
        let tx = mkInflow 1 payee (novDay 5) (cents 1000)
            fltLower = globalFilter {queryText = Just (Text.toLower q)}
            fltUpper = globalFilter {queryText = Just (Text.toUpper q)}
        in matchesFilter fltLower tx === matchesFilter fltUpper tx

    it "a blank/whitespace-only queryText matches identically to Nothing" $
      property $ forAll genPayeeText $ \payee -> forAll genWhitespaceOnly $ \ws ->
        let tx = mkInflow 1 payee (novDay 5) (cents 1000)
            fltBlank = globalFilter {queryText = Just ws}
            fltNothing = globalFilter {queryText = Nothing}
        in matchesFilter fltBlank tx === matchesFilter fltNothing tx

  describe "matchesFilter — month scope vs. global search" $ do
    it "monthScope=Nothing + queryText=Just \"Rent\" matches transactions in both 2026-01 and 2026-11" $ do
      let flt = globalFilter {queryText = Just "Rent"}
          txJan = mkInflow 1 "Rent" (janDay 15) (cents 1000)
          txNov = mkInflow 2 "Rent" (novDay 15) (cents 1000)
      matchesFilter flt txJan `shouldBe` True
      matchesFilter flt txNov `shouldBe` True

    it "monthScope=Just 2026-11 + queryText=Just \"Rent\" only matches the 2026-11 transaction" $ do
      let flt = (defaultTransactionFilter nov2026) {queryText = Just "Rent"}
          txJan = mkInflow 1 "Rent" (janDay 15) (cents 1000)
          txNov = mkInflow 2 "Rent" (novDay 15) (cents 1000)
      matchesFilter flt txJan `shouldBe` False
      matchesFilter flt txNov `shouldBe` True

  describe "matchesFilter — inclusive date bounds" $
    it "dateFrom=2026-11-10, dateTo=2026-11-20 includes both endpoints and excludes just outside them" $ do
      let flt = globalFilter {dateFrom = Just (novDay 10), dateTo = Just (novDay 20)}
          mk d = mkInflow 1 "X" (novDay d) (cents 1000)
      matchesFilter flt (mk 10) `shouldBe` True
      matchesFilter flt (mk 20) `shouldBe` True
      matchesFilter flt (mk 9) `shouldBe` False
      matchesFilter flt (mk 21) `shouldBe` False

  describe "matchesFilter — inclusive magnitude bounds" $
    it "minCents=5000, maxCents=10000 matches an expense of -75.00 and rejects -49.99 and +100.01" $ do
      let flt = globalFilter {minCents = Just (cents 5000), maxCents = Just (cents 10000)}
          mk amt = mkInflow 1 "X" (novDay 5) (cents amt)
      matchesFilter flt (mk (-7500)) `shouldBe` True
      matchesFilter flt (mk (-4999)) `shouldBe` False
      matchesFilter flt (mk 10001) `shouldBe` False

  describe "matchesFilter — account/category/status facets" $ do
    it "categoryId matches any Categorized line naming that category" $ do
      let flt = globalFilter {categoryId = Just (CategoryId 7)}
          matching = mkSpend 1 7 "Groceries" (novDay 5) (cents 4000)
          rejecting = mkSpend 2 8 "Household" (novDay 5) (cents 1000)
      matchesFilter flt matching `shouldBe` True
      matchesFilter flt rejecting `shouldBe` False

    it "status=OnlyUncleared/OnlyCleared narrows to that exact status" $ do
      let uncleared = mkInflowSt Uncleared 1 "X" (novDay 5) (cents 1000)
          cleared = mkInflowSt Cleared 2 "Y" (novDay 5) (cents 1000)
      matchesFilter (globalFilter {status = OnlyUncleared}) uncleared `shouldBe` True
      matchesFilter (globalFilter {status = OnlyUncleared}) cleared `shouldBe` False
      matchesFilter (globalFilter {status = OnlyCleared}) cleared `shouldBe` True
      matchesFilter (globalFilter {status = OnlyCleared}) uncleared `shouldBe` False

  describe "validateFilterRanges (AUDIT-42)" $ do
    let flt = defaultTransactionFilter nov2026
    it "accepts open-ended and equal bounds" $ do
      let openEnded = flt {dateFrom = Just (novDay 5), maxCents = Just (cents 1)}
          equalBounds = flt {dateFrom = Just (novDay 5), dateTo = Just (novDay 5), minCents = Just (cents 1), maxCents = Just (cents 1)}
      validateFilterRanges openEnded `shouldBe` Right openEnded
      validateFilterRanges equalBounds `shouldBe` Right equalBounds

    it "rejects dateFrom > dateTo and minCents > maxCents" $ do
      validateFilterRanges flt {dateFrom = Just (novDay 6), dateTo = Just (novDay 5)} `shouldBe` Left DateRangeReversed
      validateFilterRanges flt {minCents = Just (cents 2), maxCents = Just (cents 1)} `shouldBe` Left AmountRangeReversed

  describe "hasCrossMonthFacet" $ do
    it "is False for the plain default filter" $
      hasCrossMonthFacet (defaultTransactionFilter nov2026) `shouldBe` False

    it "is True once queryText/dateFrom/dateTo/minCents/maxCents is active" $ do
      hasCrossMonthFacet (defaultTransactionFilter nov2026) {queryText = Just "x"} `shouldBe` True
      hasCrossMonthFacet (defaultTransactionFilter nov2026) {dateFrom = Just (novDay 1)} `shouldBe` True
      hasCrossMonthFacet (defaultTransactionFilter nov2026) {dateTo = Just (novDay 1)} `shouldBe` True
      hasCrossMonthFacet (defaultTransactionFilter nov2026) {minCents = Just (cents 1)} `shouldBe` True
      hasCrossMonthFacet (defaultTransactionFilter nov2026) {maxCents = Just (cents 1)} `shouldBe` True

    it "stays False for account/category/status alone" $
      hasCrossMonthFacet
        (defaultTransactionFilter nov2026) {accountId = Just (AccountId 1), categoryId = Just (CategoryId 1), status = OnlyCleared}
        `shouldBe` False

  describe "paginateMatches — clamping & empty edge" $ do
    it "paginateMatches 0 100 [] clamps to currentPage=1, totalPages=1, no items" $
      paginateMatches 0 100 ([] :: [Int])
        `shouldBe` FilteredPage {items = [], totalMatches = 0, currentPage = 1, totalPages = 1}

    it "page=99 on 5 items with pageSize=2 clamps to currentPage=3 of totalPages=3, showing just item 5" $
      paginateMatches 99 2 [1, 2, 3, 4, 5 :: Int]
        `shouldBe` FilteredPage {items = [5], totalMatches = 5, currentPage = 3, totalPages = 3}

  describe "StatusFilter text codec (TG1-02)" $ do
    it "statusFilterFromText . statusFilterToText round-trips for all four constructors" $
      mapM_
        (\s -> statusFilterFromText (statusFilterToText s) `shouldBe` s)
        [AnyStatus, OnlyUncleared, OnlyCleared, OnlyReconciled]

    it "statusFilterFromText falls back to AnyStatus for unrecognized or blank text" $ do
      statusFilterFromText "bogus" `shouldBe` AnyStatus
      statusFilterFromText "" `shouldBe` AnyStatus

  describe "paginateMatches — QuickCheck laws" $ do
    it "partitions the input without gaps or duplicates, each page within pageSize" $
      property $ \(xs :: [Int]) -> forAll (choose (1, 200)) $ \pageSize ->
        let totalPages = (paginateMatches 1 pageSize xs).totalPages
            slices = [(paginateMatches p pageSize xs).items | p <- [1 .. totalPages]]
        in (concat slices === xs) .&&. all (\s -> length s <= pageSize) slices

    it "always clamps currentPage into [1, totalPages], and totalPages is always >= 1" $
      property $ \(pageParam :: Int) (xs :: [Int]) -> forAll (choose (1, 200)) $ \pageSize ->
        let fp = paginateMatches pageParam pageSize xs
        in fp.totalPages >= 1 .&&. fp.currentPage >= 1 .&&. fp.currentPage <= fp.totalPages

-- | QuickCheck law coverage for "Db.Field"'s hand-written
-- 'Database.SQLite.Simple.ToField.ToField'\/'Database.SQLite.Simple.FromField.FromField'
-- instances (CLAUDE.md "QuickCheck Lawfulness for Non-Derived Type
-- Class Instances"): 'Cents' and 'Iban' round-trip through a real
-- @:memory:@ SQLite column exactly as 'Db.*' writes and reads them, and
-- every 'Db.Field.AsTextEnum'-derived enum ('AccountType',
-- 'TransactionStatus', 'RecurringCadence') round-trips the same way and
-- rejects a column holding anything other than its own canonical text.
-- Every instance here is an orphan over an already-foreign type
-- ('Database.SQLite.Simple.ToField.ToField'\/'FromField'), so this is
-- the only place that can observe them actually hitting SQLite, rather
-- than merely type-checking.
{-# LANGUAGE AllowAmbiguousTypes #-}
module Db.FieldSpec (spec) where

import Control.Exception (bracket, try)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.List (isInfixOf)
import qualified Data.Text as Text
import Database.SQLite.Simple (Connection, Only (..), Query, close, execute, execute_, open, query_)
import Database.SQLite.Simple.FromField (FromField, ResultError (..))
import Database.SQLite.Simple.FromRow (FromRow (..))
import Database.SQLite.Simple.ToField (ToField)
import Db.Field (yearMonthField)
import Domain.Category (GroupRole (SavingsGoalsGroup, StandardGroup))
import Domain.Gen (genCents, testId)
import Domain.Goal (GoalKind)
import Domain.Import.Rules (PayeeMatchMode)
import Domain.Projection (ForecastCadence (..))
import Domain.Settings (AccentPalette, DefaultLanding, NumberLocale, OverspendPolicy, ThemeMode, UiDensity)
import Domain.Types
import Domain.Webhook (WebhookEventType)
import Test.Hspec
import Test.QuickCheck

-- | A fresh @:memory:@ connection holding a single, ad-hoc one-column
-- table @t(v)@ of the given declared SQL type — not the real
-- migrated schema (this module only exercises one column's
-- 'ToField'\/'FromField' round-trip in isolation, the same way
-- 'Db.TransactionSpec.corruptRowSpec' builds its own throwaway table).
withOneColumnTable :: Query -> (Connection -> IO a) -> IO a
withOneColumnTable createSql = bracket open' close
  where
    open' = do
      conn <- open ":memory:"
      execute_ conn createSql
      pure conn

-- | Writes @val@ via its real 'ToField' instance, reads it back via its
-- real 'FromField' instance, and checks it comes back unchanged.
roundTripsViaSql :: (ToField a, FromField a, Eq a) => Query -> a -> IO Bool
roundTripsViaSql createSql val = withOneColumnTable createSql $ \conn -> do
  execute conn "INSERT INTO t (v) VALUES (?)" (Only val)
  rows <- query_ conn "SELECT v FROM t"
  case rows of
    [Only v] -> pure (v == val)
    _        -> pure False

-- | Writes @rawText@ directly (bypassing the target type's own
-- 'ToField' instance entirely), then checks that reading it back
-- through the target type's 'FromField' instance throws 'ResultError'
-- instead of silently accepting it.
rejectsRawText :: forall a. FromField a => Query -> Text.Text -> IO Bool
rejectsRawText createSql rawText = withOneColumnTable createSql $ \conn -> do
  execute conn "INSERT INTO t (v) VALUES (?)" (Only rawText)
  result <- try (query_ conn "SELECT v FROM t") :: IO (Either ResultError [Only a])
  pure (isLeft result)

-- | Writes @rawInt@ directly via a plain 'Int64' (bypassing the target
-- type's own 'ToField' instance entirely), then checks that reading it
-- back through the target type's 'FromField' instance throws
-- 'ResultError' instead of silently accepting it — the numeric-column
-- counterpart of 'rejectsRawText', for a type whose own 'ToField' never
-- produces that value in the first place (AUDIT-46-F1).
rejectsRawInt :: forall a. FromField a => Query -> Int64 -> IO Bool
rejectsRawInt createSql rawInt = withOneColumnTable createSql $ \conn -> do
  execute conn "INSERT INTO t (v) VALUES (?)" (Only rawInt)
  result <- try (query_ conn "SELECT v FROM t") :: IO (Either ResultError [Only a])
  pure (isLeft result)

-- | Reads a @(year, month)@ column pair through 'yearMonthField' — the
-- only way to exercise it (and its underlying 'Db.Field.monthField')
-- outside of a full 'FromRow' for a real table (AUDIT-45-F3).
newtype YM = YM YearMonth

instance FromRow YM where
  fromRow = YM <$> yearMonthField

-- | An 'Iban' built from arbitrary uppercase alphanumeric text, always
-- within 'Domain.Types.mkIban''s own non-empty\/@<=34@-char bound —
-- the 'Nothing' branch is unreachable, same convention as
-- 'Domain.Gen''s own retry-on-impossible-failure generators.
genIban :: Gen Iban
genIban = do
  len <- choose (1, 34)
  raw <- Text.pack <$> vectorOf len (elements (['A' .. 'Z'] ++ ['0' .. '9']))
  maybe genIban pure (mkIban raw)

spec :: Spec
spec = do
  describe "ToField/FromField Cents (SQLite round-trip)" $ do
    it "round-trips through an INTEGER column" $
      property $ forAll genCents $ \c ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" c)

    it "rejects a column holding non-numeric text instead of silently coercing it" $
      ioProperty (rejectsRawText @Cents "CREATE TABLE t (v INTEGER)" "not-a-number")

  describe "ToField/FromField Iban (SQLite round-trip)" $ do
    it "round-trips through a TEXT column" $
      property $ forAll genIban $ \iban ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" iban)

    it "rejects an over-length (>34 char) IBAN instead of silently truncating it" $
      ioProperty (rejectsRawText @Iban "CREATE TABLE t (v TEXT)" (Text.replicate 35 "A"))

    it "rejects an empty string (AUDIT-29: a blank IBAN is never a well-formed one)" $
      ioProperty (rejectsRawText @Iban "CREATE TABLE t (v TEXT)" "")

  describe "AsTextEnum AccountType (SQLite round-trip)" $ do
    it "round-trips every AccountType through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \ty ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (ty :: AccountType))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @AccountType "CREATE TABLE t (v TEXT)" "bogus-account-type")

  describe "AsTextEnum TransactionStatus (SQLite round-trip)" $ do
    it "round-trips every TransactionStatus through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \st ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (st :: TransactionStatus))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @TransactionStatus "CREATE TABLE t (v TEXT)" "bogus-status")

  describe "AsTextEnum RecurringCadence (SQLite round-trip)" $ do
    it "round-trips every RecurringCadence through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \c ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (c :: RecurringCadence))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @RecurringCadence "CREATE TABLE t (v TEXT)" "bogus-cadence")

  describe "AsTextEnum ForecastCadence (SQLite round-trip)" $ do
    it "round-trips every ForecastCadence through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \c ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (c :: ForecastCadence))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @ForecastCadence "CREATE TABLE t (v TEXT)" "bogus-cadence")

  describe "ToField/FromField ScenarioId/ForecastEventId (SQLite round-trip, AUDIT-48: FromField re-validates via mkPositiveId)" $ do
    it "ScenarioId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: ScenarioId))

    it "ForecastEventId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: ForecastEventId))

    it "PayeeRuleId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: PayeeRuleId))

  describe "ToField/FromField the remaining id types (SQLite round-trip, AUDIT-37)" $ do
    it "AccountId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: AccountId))

    it "CategoryGroupId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: CategoryGroupId))

    it "CategoryId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: CategoryId))

    it "TransactionId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: TransactionId))

    it "TransferId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: TransferId))

    it "RecurringRuleId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: RecurringRuleId))

    it "ApiTokenId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: ApiTokenId))

    it "WebhookId round-trips through an INTEGER column" $
      property $ \(Positive i) -> ioProperty (roundTripsViaSql "CREATE TABLE t (v INTEGER)" (testId i :: WebhookId))

    it "rejects a non-positive integer column instead of silently wrapping it (AUDIT-48)" $
      ioProperty (rejectsRawInt @AccountId "CREATE TABLE t (v INTEGER)" 0)

  describe "ToField/FromField ImportHash (SQLite round-trip, AUDIT-37)" $
    it "round-trips through a TEXT column" $
      property $ \t -> ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (mkImportHash (Text.pack t)))

  describe "AsTextEnum PayeeMatchMode (SQLite round-trip)" $ do
    it "round-trips every PayeeMatchMode through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \m ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (m :: PayeeMatchMode))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @PayeeMatchMode "CREATE TABLE t (v TEXT)" "bogus-match-mode")

  describe "AsTextEnum ThemeMode (SQLite round-trip)" $ do
    it "round-trips every ThemeMode through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \m ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (m :: ThemeMode))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @ThemeMode "CREATE TABLE t (v TEXT)" "bogus-theme")

  describe "AsTextEnum AccentPalette (SQLite round-trip)" $ do
    it "round-trips every AccentPalette through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \p ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (p :: AccentPalette))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @AccentPalette "CREATE TABLE t (v TEXT)" "bogus-accent")

  describe "AsTextEnum UiDensity (SQLite round-trip)" $ do
    it "round-trips every UiDensity through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \d ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (d :: UiDensity))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @UiDensity "CREATE TABLE t (v TEXT)" "bogus-density")

  describe "AsTextEnum NumberLocale (SQLite round-trip)" $ do
    it "round-trips every NumberLocale through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \l ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (l :: NumberLocale))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @NumberLocale "CREATE TABLE t (v TEXT)" "bogus-locale")

  describe "AsTextEnum DefaultLanding (SQLite round-trip)" $ do
    it "round-trips every DefaultLanding through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \l ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (l :: DefaultLanding))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @DefaultLanding "CREATE TABLE t (v TEXT)" "bogus-landing")

  describe "AsTextEnum OverspendPolicy (SQLite round-trip)" $ do
    it "round-trips every OverspendPolicy through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \p ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (p :: OverspendPolicy))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @OverspendPolicy "CREATE TABLE t (v TEXT)" "bogus-overspend-policy")

  describe "AsTextEnum GoalKind (SQLite round-trip, Step SET-3)" $ do
    it "round-trips every GoalKind through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \k ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (k :: GoalKind))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @GoalKind "CREATE TABLE t (v TEXT)" "bogus-goal-kind")

  describe "AsTextEnum WebhookEventType (SQLite round-trip, Track 9 Step API-3)" $ do
    it "round-trips every WebhookEventType through a TEXT column" $
      property $ forAll (elements [minBound .. maxBound]) $ \t ->
        ioProperty (roundTripsViaSql "CREATE TABLE t (v TEXT)" (t :: WebhookEventType))

    it "rejects a column holding an unknown enum value" $
      ioProperty (rejectsRawText @WebhookEventType "CREATE TABLE t (v TEXT)" "bogus-event-type")

  describe "ToField/FromField GroupRole (SQLite round-trip, AUDIT-46-F1)" $ do
    it "round-trips StandardGroup through an INTEGER column as 0" $
      roundTripsViaSql "CREATE TABLE t (v INTEGER)" StandardGroup `shouldReturn` True

    it "round-trips SavingsGoalsGroup through an INTEGER column as 1" $
      roundTripsViaSql "CREATE TABLE t (v INTEGER)" SavingsGoalsGroup `shouldReturn` True

    it "rejects a column holding 2 (neither StandardGroup nor SavingsGoalsGroup)" $
      rejectsRawInt @GroupRole "CREATE TABLE t (v INTEGER)" 2 `shouldReturn` True

    it "rejects a column holding -1 (neither StandardGroup nor SavingsGoalsGroup)" $
      rejectsRawInt @GroupRole "CREATE TABLE t (v INTEGER)" (-1) `shouldReturn` True

    it "rejects a column holding non-numeric text instead of silently coercing it" $
      rejectsRawText @GroupRole "CREATE TABLE t (v INTEGER)" "bogus" `shouldReturn` True

  describe "yearMonthField / monthField (AUDIT-45-F3)" $ do
    it "reports \"invalid year\" (not \"invalid month\") on an out-of-range year" $
      withOneColumnTable "CREATE TABLE t (year INTEGER, month INTEGER)" $ \conn -> do
        execute conn "INSERT INTO t (year, month) VALUES (?, ?)" (1899 :: Int, 6 :: Int)
        result <- try (query_ conn "SELECT year, month FROM t") :: IO (Either ResultError [YM])
        case result of
          Left err -> errMessage err `shouldSatisfy` ("invalid year" `isInfixOf`)
          Right _  -> expectationFailure "expected a ResultError on year 1899"

    it "reports \"invalid month\" on an out-of-range month" $
      withOneColumnTable "CREATE TABLE t (year INTEGER, month INTEGER)" $ \conn -> do
        execute conn "INSERT INTO t (year, month) VALUES (?, ?)" (2026 :: Int, 13 :: Int)
        result <- try (query_ conn "SELECT year, month FROM t") :: IO (Either ResultError [YM])
        case result of
          Left err -> errMessage err `shouldSatisfy` ("invalid month" `isInfixOf`)
          Right _  -> expectationFailure "expected a ResultError on month 13"

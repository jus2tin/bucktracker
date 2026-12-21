-- | @FromField@/'ToField' instances that connect the Domain newtypes to
-- SQLite columns.
--
-- These are unavoidably orphan instances (neither the class nor the
-- types come from this module) — deliberately bundled here instead of
-- scattered around, so the "bridge" between domain and storage lives in
-- one place. 'YearMonth' doesn't get its own instance: it's stored as
-- two columns (year, month) (see DECISIONS.md §7), hence
-- 'yearMonthField' below instead of a @FromField@/'ToField' pair.
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Field
  ( yearMonthField
  , TextEnum (..)
  , AsTextEnum (..)
  ) where

import Data.Int (Int64)
import Data.Proxy (Proxy (Proxy))
import qualified Data.Text as Text
import Data.Typeable (Typeable, typeRep)
import Database.SQLite.Simple (SQLData (SQLText), field)
import Database.SQLite.Simple.FromField
  ( Field
  , FromField (..)
  , ResultError (ConversionFailed, Incompatible)
  , fieldData
  , returnError
  )
import Database.SQLite.Simple.FromRow (RowParser, fieldWith)
import Database.SQLite.Simple.Ok (Ok (Errors, Ok))
import Database.SQLite.Simple.ToField (ToField (..))
import Domain.Category (GroupRole (SavingsGoalsGroup, StandardGroup))
import Domain.Codec (AsTextEnum (..), TextEnum (..), textEnumFromText)
import Domain.Error (DomainError (InvalidMonth, InvalidYear))
import Domain.Goal (GoalKind (..))
import Domain.Import.Rules (PayeeMatchMode (..))
import Domain.Projection (ForecastCadence (..))
import Domain.Webhook (WebhookEventType (..))
import Domain.Settings
  ( AccentPalette (..)
  , DefaultLanding (..)
  , NumberLocale (..)
  , OverspendPolicy (..)
  , ThemeMode (..)
  , UiDensity (..)
  )
import Domain.Types

-- * IDs and money amounts: plain newtypes over an already-supported
-- type (MOD-2 — one @DerivingVia@ clause per type, via that
-- underlying type's own @FromField@/'ToField', replacing 16 manual,
-- hand-unwrapping instances; @Coercible@ needs no exported
-- constructor, so this works for 'Cents' exactly as it did when that
-- instance unwrapped it via 'centsValue'\/'cents'). 'Domain.Iban.Iban' is the one
-- invariant-bearing exception deliberately left out of this sweep
-- below: its @FromField@ must re-validate via 'mkIban', which a blind
-- coercion can't do.

-- | Every entity id now hides its real constructor (AUDIT-48), so
-- @Coercible@-based @DerivingVia@ (which needs that constructor
-- visible here) no longer applies: 'toField' still goes out through
-- the ordinary 'idKeyInt64' accessor, and 'fromField' re-validates via
-- 'mkPositiveId' on the way back in, throwing the same
-- 'ConversionFailed' a corrupt/zero/negative stored key always should
-- (DECISIONS.md "Db.* error handling" — every corrupt row surfaces,
-- never a silently wrapped bad id).
idFromFieldVia :: (IdKey a, Typeable a) => Field -> Ok a
idFromFieldVia f = do
  n <- fromField f :: Ok Int64
  case mkPositiveId n of
    Just a -> Ok a
    Nothing -> returnError ConversionFailed f ("invalid (non-positive) id: " ++ show n)

instance ToField AccountId where
  toField = toField . idKeyInt64
instance FromField AccountId where
  fromField = idFromFieldVia

instance ToField CategoryGroupId where
  toField = toField . idKeyInt64
instance FromField CategoryGroupId where
  fromField = idFromFieldVia

instance ToField CategoryId where
  toField = toField . idKeyInt64
instance FromField CategoryId where
  fromField = idFromFieldVia

instance ToField TransactionId where
  toField = toField . idKeyInt64
instance FromField TransactionId where
  fromField = idFromFieldVia

instance ToField TransferId where
  toField = toField . idKeyInt64
instance FromField TransferId where
  fromField = idFromFieldVia

instance ToField RecurringRuleId where
  toField = toField . idKeyInt64
instance FromField RecurringRuleId where
  fromField = idFromFieldVia

instance ToField ScenarioId where
  toField = toField . idKeyInt64
instance FromField ScenarioId where
  fromField = idFromFieldVia

instance ToField ForecastEventId where
  toField = toField . idKeyInt64
instance FromField ForecastEventId where
  fromField = idFromFieldVia

instance ToField PayeeRuleId where
  toField = toField . idKeyInt64
instance FromField PayeeRuleId where
  fromField = idFromFieldVia

instance ToField ApiTokenId where
  toField = toField . idKeyInt64
instance FromField ApiTokenId where
  fromField = idFromFieldVia

instance ToField WebhookId where
  toField = toField . idKeyInt64
instance FromField WebhookId where
  fromField = idFromFieldVia

-- 'Cents' is the one simple-newtype exception left as a manual
-- instance: its constructor is deliberately unexported
-- (CLAUDE.md "Invariant Encapsulation"), and @DerivingVia@ needs the
-- coercion between a newtype and its representation to be visible
-- where it's used — which, for an abstract newtype, it structurally
-- can't be from outside its own defining module. 'cents'\/'centsValue'
-- are already its sanctioned public conversion, so this still goes
-- through no fewer safeguards than any other caller does.
instance ToField Cents where
  toField = toField . centsValue

instance FromField Cents where
  fromField f = cents <$> fromField f

-- | 'mkImportHash' is total (normalizing, not rejecting — see its own
-- Haddock), so this can never fail the way the id instances above
-- can; it still goes through the sealed constructor rather than a
-- blind coercion, now that it's hidden (AUDIT-48).
instance ToField ImportHash where
  toField = toField . importHashToText
instance FromField ImportHash where
  fromField f = mkImportHash <$> fromField f

instance ToField Iban where
  toField = toField . ibanToText

-- | Re-validates on the way back out of storage (AUDIT-29) — same
-- defense-in-depth stance as 'AsTextEnum' below: the column is
-- already normalized at write time (via 'mkIban'), so this never
-- actually fails against application-written data, but a row written
-- by anything else never gets to masquerade as a well-formed 'Domain.Iban.Iban'.
instance FromField Iban where
  fromField f = do
    t <- fromField f
    case mkIban t of
      Just iban -> Ok iban
      Nothing -> returnError ConversionFailed f ("invalid IBAN: " ++ Text.unpack t)

-- | @category_groups.is_savings_group@ (@migrations\/0003_category_group_role.sql@)
-- is an @INTEGER ... CHECK (is_savings_group IN (0, 1))@ column, not
-- TEXT — a plain 0\/1 flag, not an 'AsTextEnum' value, so it gets its
-- own manual instance pair instead of a @DerivingVia@ clause.
instance ToField GroupRole where
  toField StandardGroup      = toField (0 :: Int64)
  toField SavingsGoalsGroup  = toField (1 :: Int64)

instance FromField GroupRole where
  fromField f = do
    n <- fromField f :: Ok Int64
    case n of
      0 -> Ok StandardGroup
      1 -> Ok SavingsGoalsGroup
      _ -> returnError ConversionFailed f ("invalid is_savings_group: " ++ show n)

-- * Enums, as TEXT (readable in a DB browser, and the SQL CHECK
-- constraints in the migrations pin down the same valid values). The
-- text <-> value mapping itself lives alongside each enum's own type
-- (canonical, also used by the Api layer for form values) via its own
-- 'TextEnum' instance ("Domain.Codec", AUDIT-38); 'AsTextEnum' just
-- gives every instance of it the exact same @FromField@\/'ToField'
-- behaviour via one shared @DerivingVia@ clause per type below,
-- instead of a hand-written copy of 'parseTextField' per enum.
instance TextEnum a => ToField (AsTextEnum a) where
  toField (AsTextEnum v) = SQLText (textEnumToText v)

instance TextEnum a => FromField (AsTextEnum a) where
  fromField f = case fieldData f of
    SQLText t -> case textEnumFromText t of
      Just v -> Ok (AsTextEnum v)
      Nothing -> returnError ConversionFailed f ("unknown " ++ show (typeRep (Proxy @a)) ++ ": " ++ Text.unpack t)
    _ -> returnError Incompatible f ("expected a text column for " ++ show (typeRep (Proxy @a)))

deriving via AsTextEnum AccountType instance ToField AccountType
deriving via AsTextEnum AccountType instance FromField AccountType

deriving via AsTextEnum TransactionStatus instance ToField TransactionStatus
deriving via AsTextEnum TransactionStatus instance FromField TransactionStatus

deriving via AsTextEnum RecurringCadence instance ToField RecurringCadence
deriving via AsTextEnum RecurringCadence instance FromField RecurringCadence

deriving via AsTextEnum ForecastCadence instance ToField ForecastCadence
deriving via AsTextEnum ForecastCadence instance FromField ForecastCadence

deriving via AsTextEnum PayeeMatchMode instance ToField PayeeMatchMode
deriving via AsTextEnum PayeeMatchMode instance FromField PayeeMatchMode

deriving via AsTextEnum ThemeMode instance ToField ThemeMode
deriving via AsTextEnum ThemeMode instance FromField ThemeMode

deriving via AsTextEnum AccentPalette instance ToField AccentPalette
deriving via AsTextEnum AccentPalette instance FromField AccentPalette

deriving via AsTextEnum UiDensity instance ToField UiDensity
deriving via AsTextEnum UiDensity instance FromField UiDensity

deriving via AsTextEnum NumberLocale instance ToField NumberLocale
deriving via AsTextEnum NumberLocale instance FromField NumberLocale

deriving via AsTextEnum DefaultLanding instance ToField DefaultLanding
deriving via AsTextEnum DefaultLanding instance FromField DefaultLanding

deriving via AsTextEnum OverspendPolicy instance ToField OverspendPolicy
deriving via AsTextEnum OverspendPolicy instance FromField OverspendPolicy

deriving via AsTextEnum GoalKind instance ToField GoalKind
deriving via AsTextEnum GoalKind instance FromField GoalKind

deriving via AsTextEnum WebhookEventType instance ToField WebhookEventType
deriving via AsTextEnum WebhookEventType instance FromField WebhookEventType

-- 'Day' and 'UTCTime' already have a @FromField@/'ToField' in
-- sqlite-simple itself (as TEXT, "YYYY-MM-DD" resp. ISO8601-ish, so
-- sortable and consistent with our own TEXT columns) — no instance of
-- our own needed.

-- | 'YearMonth' reads itself from the *two* columns immediately at this
-- position in the row (year, month) — use this instead of 'field' at
-- the spot where a 'YearMonth' belongs in a @FromRow@ instance.
--
-- 'RowParser' has no 'MonadFail' to report an invalid combination with;
-- instead, the month gets validated via its own @FieldParser@ (the same
-- error-reporting machinery as a normal @FromField@ instance), with the
-- year as a free variable in it.
yearMonthField :: RowParser YearMonth
yearMonthField = do
  y <- field
  fieldWith (monthField y)

monthField :: Int -> Field -> Ok YearMonth
monthField y f = case (fromField f :: Ok Int) of
  Errors es -> Errors es
  Ok m -> case mkYearMonth y m of
    Right ym -> Ok ym
    Left (InvalidYear _) -> returnError ConversionFailed f ("invalid year in (year, month) pair: " ++ show y)
    Left (InvalidMonth _) -> returnError ConversionFailed f ("invalid month in (year, month) pair: " ++ show m)
    Left _ -> returnError ConversionFailed f "invalid (year, month) pair"

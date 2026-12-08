-- | 'FromField'/'ToField' instances that connect the Domain newtypes to
-- SQLite columns.
--
-- These are unavoidably orphan instances (neither the class nor the
-- types come from this module) — deliberately bundled here instead of
-- scattered around, so the "bridge" between domain and storage lives in
-- one place. 'YearMonth' doesn't get its own instance: it's stored as
-- two columns (year, month) (see DECISIONS.md §7), hence
-- 'yearMonthField' below instead of a 'FromField'/'ToField' pair.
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
import Domain.Goal (GoalKind (..), goalKindFromText, goalKindToText)
import Domain.Import.Rules (PayeeMatchMode (..), payeeMatchModeFromText, payeeMatchModeToText)
import Domain.Projection (ForecastCadence (..), forecastCadenceFromText, forecastCadenceToText)
import Domain.Settings
  ( AccentPalette (..)
  , DefaultLanding (..)
  , NumberLocale (..)
  , OverspendPolicy (..)
  , ThemeMode (..)
  , UiDensity (..)
  , accentPaletteFromText
  , accentPaletteToText
  , defaultLandingFromText
  , defaultLandingToText
  , numberLocaleFromText
  , numberLocaleToText
  , overspendPolicyFromText
  , overspendPolicyToText
  , themeModeFromText
  , themeModeToText
  , uiDensityFromText
  , uiDensityToText
  )
import Domain.Types

-- * IDs and money amounts: plain newtypes over an already-supported
-- type (MOD-2 — one 'DerivingVia' clause per type, via that
-- underlying type's own 'FromField'/'ToField', replacing 16 manual,
-- hand-unwrapping instances; 'Coercible' needs no exported
-- constructor, so this works for 'Cents' exactly as it did when that
-- instance unwrapped it via 'centsValue'\/'cents'). 'Iban' is the one
-- invariant-bearing exception deliberately left out of this sweep
-- below: its 'FromField' must re-validate via 'mkIban', which a blind
-- coercion can't do.

deriving via Int64 instance ToField AccountId
deriving via Int64 instance FromField AccountId

deriving via Int64 instance ToField CategoryGroupId
deriving via Int64 instance FromField CategoryGroupId

deriving via Int64 instance ToField CategoryId
deriving via Int64 instance FromField CategoryId

deriving via Int64 instance ToField TransactionId
deriving via Int64 instance FromField TransactionId

deriving via Int64 instance ToField TransferId
deriving via Int64 instance FromField TransferId

deriving via Int64 instance ToField RecurringRuleId
deriving via Int64 instance FromField RecurringRuleId

deriving via Int64 instance ToField ScenarioId
deriving via Int64 instance FromField ScenarioId

deriving via Int64 instance ToField ForecastEventId
deriving via Int64 instance FromField ForecastEventId

deriving via Int64 instance ToField PayeeRuleId
deriving via Int64 instance FromField PayeeRuleId

-- 'Cents' is the one simple-newtype exception left as a manual
-- instance: its constructor is deliberately unexported
-- (CLAUDE.md "Invariant Encapsulation"), and 'DerivingVia' needs the
-- coercion between a newtype and its representation to be visible
-- where it's used — which, for an abstract newtype, it structurally
-- can't be from outside its own defining module. 'cents'\/'centsValue'
-- are already its sanctioned public conversion, so this still goes
-- through no fewer safeguards than any other caller does.
instance ToField Cents where
  toField = toField . centsValue

instance FromField Cents where
  fromField f = cents <$> fromField f

deriving via Text.Text instance ToField ImportHash
deriving via Text.Text instance FromField ImportHash

instance ToField Iban where
  toField = toField . ibanToText

-- | Re-validates on the way back out of storage (AUDIT-29) — same
-- defense-in-depth stance as 'AsTextEnum' below: the column is
-- already normalized at write time (via 'mkIban'), so this never
-- actually fails against application-written data, but a row written
-- by anything else never gets to masquerade as a well-formed 'Iban'.
instance FromField Iban where
  fromField f = do
    t <- fromField f
    case mkIban t of
      Just iban -> Ok iban
      Nothing -> returnError ConversionFailed f ("invalid IBAN: " ++ Text.unpack t)

-- * Enums, as TEXT (readable in a DB browser, and the SQL CHECK
-- constraints in the migrations pin down the same valid values). The
-- text <-> value mapping itself lives in Domain.Types (canonical, also
-- used by the Api layer for form values); 'TextEnum' (MOD-2) is just
-- that mapping lifted to a class, so 'AsTextEnum' can give every
-- instance of it the exact same 'FromField'\/'ToField' behaviour via
-- one shared 'DerivingVia' clause per type, instead of three
-- hand-written copies of 'parseTextField' this replaces.
class Typeable a => TextEnum a where
  textEnumToText :: a -> Text.Text
  textEnumFromText :: Text.Text -> Maybe a

-- | A 'DerivingVia' target, never a value anyone constructs directly:
-- "any 'TextEnum' instance stores and reads back as its own
-- 'textEnumToText'\/'textEnumFromText' mapping, over a TEXT column".
newtype AsTextEnum a = AsTextEnum a

instance TextEnum a => ToField (AsTextEnum a) where
  toField (AsTextEnum v) = SQLText (textEnumToText v)

instance TextEnum a => FromField (AsTextEnum a) where
  fromField f = case fieldData f of
    SQLText t -> case textEnumFromText t of
      Just v -> Ok (AsTextEnum v)
      Nothing -> returnError ConversionFailed f ("unknown " ++ show (typeRep (Proxy @a)) ++ ": " ++ Text.unpack t)
    _ -> returnError Incompatible f ("expected a text column for " ++ show (typeRep (Proxy @a)))

instance TextEnum AccountType where
  textEnumToText = accountTypeToText
  textEnumFromText = accountTypeFromText

instance TextEnum TransactionStatus where
  textEnumToText = transactionStatusToText
  textEnumFromText = transactionStatusFromText

instance TextEnum RecurringCadence where
  textEnumToText = cadenceToText
  textEnumFromText = cadenceFromText

instance TextEnum ForecastCadence where
  textEnumToText = forecastCadenceToText
  textEnumFromText = forecastCadenceFromText

instance TextEnum PayeeMatchMode where
  textEnumToText = payeeMatchModeToText
  textEnumFromText = payeeMatchModeFromText

instance TextEnum ThemeMode where
  textEnumToText = themeModeToText
  textEnumFromText = themeModeFromText

instance TextEnum AccentPalette where
  textEnumToText = accentPaletteToText
  textEnumFromText = accentPaletteFromText

instance TextEnum UiDensity where
  textEnumToText = uiDensityToText
  textEnumFromText = uiDensityFromText

instance TextEnum NumberLocale where
  textEnumToText = numberLocaleToText
  textEnumFromText = numberLocaleFromText

instance TextEnum DefaultLanding where
  textEnumToText = defaultLandingToText
  textEnumFromText = defaultLandingFromText

instance TextEnum OverspendPolicy where
  textEnumToText = overspendPolicyToText
  textEnumFromText = overspendPolicyFromText

instance TextEnum GoalKind where
  textEnumToText = goalKindToText
  textEnumFromText = goalKindFromText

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

-- 'Day' and 'UTCTime' already have a 'FromField'/'ToField' in
-- sqlite-simple itself (as TEXT, "YYYY-MM-DD" resp. ISO8601-ish, so
-- sortable and consistent with our own TEXT columns) — no instance of
-- our own needed.

-- | 'YearMonth' reads itself from the *two* columns immediately at this
-- position in the row (year, month) — use this instead of 'field' at
-- the spot where a 'YearMonth' belongs in a 'FromRow' instance.
--
-- 'RowParser' has no 'MonadFail' to report an invalid combination with;
-- instead, the month gets validated via its own 'FieldParser' (the same
-- error-reporting machinery as a normal 'FromField' instance), with the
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
    Left _ -> returnError ConversionFailed f "invalid month in (year, month) pair"

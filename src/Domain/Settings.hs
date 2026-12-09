{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Track Settings, Step SET-1: user-controlled presentation/locale
-- settings for @\/settings@ (pure types and smart constructors only —
-- no 'IO', no @Db@, CLAUDE.md "Architecture").
--
-- 'OverspendPolicy'\/'SurplusPolicy' are the default *rollover* policy
-- choice this step persists but doesn't yet apply anywhere — Step
-- SET-2's parametric rollover algebra
-- (docs\/phases\/track-settings-and-budget-algebra-spec.md §3) is what
-- actually reads them against a category's carried-in\/activity. They
-- live here, not in "Domain.Budget", simply because this is the one
-- step that needs them to exist at all; SET-2 may relocate or extend
-- them once the algebra itself lands.
module Domain.Settings
  ( -- * Theme, accent, density, locale, landing (plain, total enums)
    ThemeMode (..)
  , themeModeToText
  , themeModeFromText
  , AccentPalette (..)
  , accentPaletteToText
  , accentPaletteFromText
  , UiDensity (..)
  , uiDensityToText
  , uiDensityFromText
  , NumberLocale (..)
  , numberLocaleToText
  , numberLocaleFromText
  , DefaultLanding (..)
  , defaultLandingToText
  , defaultLandingFromText

    -- * Default rollover policy (Step SET-2 reads these; SET-1 only stores them)
  , OverspendPolicy (..)
  , overspendPolicyToText
  , overspendPolicyFromText
  , SurplusPolicy (KeepInCategory, SweepToRta, CapCarryAt)
  , surplusPolicyTag
  , surplusPolicyCap
  , mkSurplusPolicy
  , CategoryRolloverPolicy (..)

    -- * The settings record itself
  , UserSettings (..)
  , defaultUserSettings

    -- * Locale-aware money formatting
  , formatMoney
  ) where

import Data.Text (Text)
import qualified Data.Text as Text

import Domain.Error (DomainError (InvalidSurplusPolicy, SurplusCapMustBeNonNegative))
import Domain.Types (Cents, centsValue, zeroCents)

-- * Theme, accent, density, locale, landing

-- | @system@ follows the OS\/browser's own @prefers-color-scheme@ (via
-- Pico CSS v2's own @light-dark()@ support) — 'Api.Html.pageShell' only
-- ever emits a @data-theme@ attribute for the other two (§2.2).
data ThemeMode = ThemeSystem | ThemeLight | ThemeDark
  deriving stock (Eq, Ord, Show, Enum, Bounded)

themeModeToText :: ThemeMode -> Text
themeModeToText ThemeSystem = "system"
themeModeToText ThemeLight = "light"
themeModeToText ThemeDark = "dark"

themeModeFromText :: Text -> Maybe ThemeMode
themeModeFromText "system" = Just ThemeSystem
themeModeFromText "light" = Just ThemeLight
themeModeFromText "dark" = Just ThemeDark
themeModeFromText _ = Nothing

-- | The 5 semantic accent palettes 'frontend\/css\/themes.css' defines
-- one @[data-accent="..."]@ rule each for.
data AccentPalette = AccentSlate | AccentEmerald | AccentNord | AccentAmber | AccentContrast
  deriving stock (Eq, Ord, Show, Enum, Bounded)

accentPaletteToText :: AccentPalette -> Text
accentPaletteToText AccentSlate = "slate"
accentPaletteToText AccentEmerald = "emerald"
accentPaletteToText AccentNord = "nord"
accentPaletteToText AccentAmber = "amber"
accentPaletteToText AccentContrast = "contrast"

accentPaletteFromText :: Text -> Maybe AccentPalette
accentPaletteFromText "slate" = Just AccentSlate
accentPaletteFromText "emerald" = Just AccentEmerald
accentPaletteFromText "nord" = Just AccentNord
accentPaletteFromText "amber" = Just AccentAmber
accentPaletteFromText "contrast" = Just AccentContrast
accentPaletteFromText _ = Nothing

data UiDensity = DensityComfortable | DensityCompact
  deriving stock (Eq, Ord, Show, Enum, Bounded)

uiDensityToText :: UiDensity -> Text
uiDensityToText DensityComfortable = "comfortable"
uiDensityToText DensityCompact = "compact"

uiDensityFromText :: Text -> Maybe UiDensity
uiDensityFromText "comfortable" = Just DensityComfortable
uiDensityFromText "compact" = Just DensityCompact
uiDensityFromText _ = Nothing

-- | @nl-NL@ renders @1.234,56@ (@.@ thousands, @,@ decimal); @en-US@
-- renders @1,234.56@ — see 'formatMoney'.
data NumberLocale = LocaleNl | LocaleEnUs
  deriving stock (Eq, Ord, Show, Enum, Bounded)

numberLocaleToText :: NumberLocale -> Text
numberLocaleToText LocaleNl = "nl-NL"
numberLocaleToText LocaleEnUs = "en-US"

numberLocaleFromText :: Text -> Maybe NumberLocale
numberLocaleFromText "nl-NL" = Just LocaleNl
numberLocaleFromText "en-US" = Just LocaleEnUs
numberLocaleFromText _ = Nothing

-- | Which page @\/@ redirects to ('Api.rootHandler') — a closed enum of
-- the 4 real top-level routes, not a validated free-form path: rejects
-- a value like @"\/\/evil.com"@ by construction instead of by pattern
-- (Track Settings SET-1 §6.1.1).
data DefaultLanding = LandingBudget | LandingTransactions | LandingReports | LandingForecast
  deriving stock (Eq, Ord, Show, Enum, Bounded)

defaultLandingToText :: DefaultLanding -> Text
defaultLandingToText LandingBudget = "/budget"
defaultLandingToText LandingTransactions = "/transactions"
defaultLandingToText LandingReports = "/reports"
defaultLandingToText LandingForecast = "/forecast"

defaultLandingFromText :: Text -> Maybe DefaultLanding
defaultLandingFromText "/budget" = Just LandingBudget
defaultLandingFromText "/transactions" = Just LandingTransactions
defaultLandingFromText "/reports" = Just LandingReports
defaultLandingFromText "/forecast" = Just LandingForecast
defaultLandingFromText _ = Nothing

-- * Default rollover policy (Step SET-2)

-- | nYNAB's strict reset vs. YNAB4's "Red Arrow Right" category-debt
-- carry — see the spec's §3.1 for the full transition function this
-- feeds once Step SET-2 lands.
data OverspendPolicy = StrictRtaReset | CarryCategoryDebt
  deriving stock (Eq, Ord, Show, Enum, Bounded)

overspendPolicyToText :: OverspendPolicy -> Text
overspendPolicyToText StrictRtaReset = "strict_rta_reset"
overspendPolicyToText CarryCategoryDebt = "carry_category_debt"

overspendPolicyFromText :: Text -> Maybe OverspendPolicy
overspendPolicyFromText "strict_rta_reset" = Just StrictRtaReset
overspendPolicyFromText "carry_category_debt" = Just CarryCategoryDebt
overspendPolicyFromText _ = Nothing

-- | What happens to a category's positive leftover at rollover —
-- 'CapCarryAt''s own cap is never negative: unlike 'KeepInCategory'\/
-- 'SweepToRta' (both plain, invariant-free, and freely constructible),
-- the real capped constructor ('CapCarryAtRaw') is never exported
-- (AUDIT-36); 'CapCarryAt' is instead a read-only pattern synonym
-- (matching 'Domain.Algebra.PosCents'), so 'mkSurplusPolicy' is the only
-- way to build one from outside this module, and a negative cap is
-- unrepresentable rather than merely rejected at the Db boundary.
data SurplusPolicy = KeepInCategory | SweepToRta | CapCarryAtRaw Cents
  deriving stock (Eq, Ord, Show)

-- | Read-only: lets a caller pattern-match a capped 'SurplusPolicy'
-- back down to its 'Cents' cap (@case p of CapCarryAt c -> ...@)
-- without this module ever exporting the real, unchecked
-- 'CapCarryAtRaw' constructor.
pattern CapCarryAt :: Cents -> SurplusPolicy
pattern CapCarryAt c <- CapCarryAtRaw c
{-# COMPLETE KeepInCategory, SweepToRta, CapCarryAt #-}

-- | The @default_surplus_policy@ column's text tag — independent of
-- whether a cap is actually present, see 'surplusPolicyCap'.
surplusPolicyTag :: SurplusPolicy -> Text
surplusPolicyTag KeepInCategory = "keep_in_category"
surplusPolicyTag SweepToRta = "sweep_to_rta"
surplusPolicyTag (CapCarryAtRaw _) = "cap_carry_at"

-- | The @default_surplus_cap_cents@ column — 'Nothing' for every
-- variant but 'CapCarryAt'.
surplusPolicyCap :: SurplusPolicy -> Maybe Cents
surplusPolicyCap (CapCarryAtRaw c) = Just c
surplusPolicyCap _ = Nothing

-- | The one validated way to build a 'SurplusPolicy' from a stored or
-- submitted @(tag, cap)@ pair: rejects a @cap_carry_at@ tag with no
-- cap (or a negative one — the spec's §3.1 "cap >= zeroCents" guard)
-- and a non-@cap_carry_at@ tag carrying a stray cap, mirroring
-- 'Domain.Projection.assembleAction'\'s own tag\/payload coupling
-- check in "Db.Forecast".
mkSurplusPolicy :: Text -> Maybe Cents -> Either DomainError SurplusPolicy
mkSurplusPolicy tag mCap = case (tag, mCap) of
  ("keep_in_category", Nothing) -> Right KeepInCategory
  ("sweep_to_rta", Nothing) -> Right SweepToRta
  ("cap_carry_at", Just cap)
    | cap >= zeroCents -> Right (CapCarryAtRaw cap)
    | otherwise -> Left SurplusCapMustBeNonNegative
  _ -> Left InvalidSurplusPolicy

-- | The resolved rollover policy for one category in one month — the
-- pair 'Domain.Budget.rolloverCategoryMonthWith' actually pattern-matches
-- on, after 'Domain.Budget.effectivePolicy' has already fallen back from
-- a category's own override to these 'UserSettings' defaults (Step
-- SET-2, docs/phases/track-settings-and-budget-algebra-spec.md §3.1).
data CategoryRolloverPolicy = CategoryRolloverPolicy
  { overspend :: OverspendPolicy
  , surplus   :: SurplusPolicy
  } deriving stock (Eq, Show)

-- * The settings record

-- | A plain, non-invariant view record (CLAUDE.md "Invariant
-- Encapsulation"): each field is already individually validated by its
-- own smart constructor\/enum codec before it ever reaches here, so
-- unlike 'Domain.Recurring.RecurringRule' this needs no sealed
-- constructor or 'GHC.Records.HasField' of its own — plain,
-- unprefixed fields under 'NoFieldSelectors' (record-update syntax is
-- exactly how 'Api.Settings.updateSettingsHandler' builds one).
data UserSettings = UserSettings
  { themeMode :: ThemeMode
  , accentPalette :: AccentPalette
  , uiDensity :: UiDensity
  , numberLocale :: NumberLocale
  , defaultLanding :: DefaultLanding
  , defaultOverspendPolicy :: OverspendPolicy
  , defaultSurplusPolicy :: SurplusPolicy
  }
  deriving stock (Eq, Show)

-- | What a brand-new database (no @user_settings@ row yet) behaves as
-- — see 'Db.Settings.getUserSettings'. Matches migration
-- @0009_user_settings.sql@'s own column defaults exactly, so the first
-- @POST \/settings@ a user ever makes starts from the same values the
-- page already rendered.
defaultUserSettings :: UserSettings
defaultUserSettings =
  UserSettings
    { themeMode = ThemeSystem
    , accentPalette = AccentSlate
    , uiDensity = DensityComfortable
    , numberLocale = LocaleEnUs
    , defaultLanding = LandingBudget
    , defaultOverspendPolicy = StrictRtaReset
    , defaultSurplusPolicy = KeepInCategory
    }

-- * Locale-aware money formatting

-- | Groups @digits@ (a plain, unsigned decimal string) into 3-digit
-- runs separated by @sep@, right-to-left — e.g. @groupThousands "." "1234567" == "1.234.567"@.
-- Recurses on the ever-shorter prefix rather than indexing, so this
-- stays total for any length, including @<= 3@ (returned as-is).
groupThousands :: Text -> Text -> Text
groupThousands sep t
  | Text.length t <= 3 = t
  | otherwise = groupThousands sep (Text.dropEnd 3 t) <> sep <> Text.takeEnd 3 t

-- | Renders @c@ as a locale-grouped euro string — @LocaleNl@ gives
-- @"1.234,56"@ (and @"-1.234,56"@, and @"9,50"@ for an amount under
-- €10), @LocaleEnUs@ gives @"1,234.56"@. Goes through 'Integer' (not
-- the caller's fixed-width 'Data.Int.Int64' directly) for the exact
-- same two's-complement-@minBound@ reason as
-- 'Domain.Money.centsToEuroText' — see its own Haddock. Zero float
-- math throughout (CLAUDE.md), same as every other money formatter in
-- this codebase.
formatMoney :: NumberLocale -> Cents -> Text
formatMoney locale c = sign <> groupedWhole <> decSep <> fracText
  where
    raw = toInteger (centsValue c)
    sign = if raw < 0 then "-" else ""
    absValue = abs raw
    (whole, frac) = absValue `quotRem` 100
    fracText = Text.justifyRight 2 '0' (Text.pack (show frac))
    groupedWhole = groupThousands thousandsSep (Text.pack (show whole))
    (thousandsSep, decSep) = case locale of
      LocaleNl -> (".", ",")
      LocaleEnUs -> (",", ".")

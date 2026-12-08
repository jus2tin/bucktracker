-- | 'ExceptT' ergonomics and 'Web.HttpApiData' instances shared across
-- 'Api.*' route handlers (AUDIT-26) — lets later handlers flatten
-- nested 'Either'\/'Maybe' chains into a single linear 'ExceptT' do
-- block, and lets route 'Servant.Capture's parse straight into a
-- Domain id\/'Domain.Types.YearMonth' instead of a bare 'Data.Int.Int64'
-- that every handler then has to re-wrap by hand.
{-# OPTIONS_GHC -Wno-orphans #-}
module Api.Form
  ( -- * 'MonadError' ergonomics
    hoistMaybe
  , hoistEither
  , ensure

    -- * Positive-id form-field parsers
  , parsePositiveAccountId
  , parsePositiveCategoryId
  , parsePositiveCategoryGroupId
  , parsePositiveTransactionId
  , parsePositiveRecurringRuleId
  , parsePositiveScenarioId
  , parsePositivePayeeRuleId
  ) where

import Control.Monad (unless)
import Control.Monad.Except (MonadError, throwError)
import Data.Int (Int64)
import Data.Text (Text)
import Web.HttpApiData (FromHttpApiData (parseUrlPiece), ToHttpApiData (toUrlPiece))

import Domain.Parse (parseStrictInt64)
import Domain.Settings
  ( AccentPalette
  , DefaultLanding
  , NumberLocale
  , ThemeMode
  , UiDensity
  , accentPaletteFromText
  , accentPaletteToText
  , defaultLandingFromText
  , defaultLandingToText
  , numberLocaleFromText
  , numberLocaleToText
  , themeModeFromText
  , themeModeToText
  , uiDensityFromText
  , uiDensityToText
  )
import Domain.Types
  ( AccountId (AccountId)
  , CategoryGroupId (CategoryGroupId)
  , CategoryId (CategoryId)
  , ForecastEventId (ForecastEventId)
  , PayeeRuleId (PayeeRuleId)
  , RecurringRuleId (RecurringRuleId)
  , ScenarioId (ScenarioId)
  , TransactionId (TransactionId)
  , YearMonth
  , parseYearMonth
  , yearMonthToText
  )

-- | Lifts a 'Maybe', failing with @e@ on 'Nothing' — the generic
-- equivalent of @maybe (throwError e) pure@, for "parse this form
-- field, bail out with a specific message if it doesn't parse".
-- Generalized from concrete 'Control.Monad.Except.ExceptT' to any
-- @MonadError e m@ (MTL-01) — 100% source-compatible with existing
-- 'Control.Monad.Except.ExceptT' callers, including "Api.Import" and
-- tests, since @ExceptT e m@ already has @MonadError e@.
hoistMaybe :: MonadError e m => e -> Maybe a -> m a
hoistMaybe e = maybe (throwError e) pure

-- | Lifts an already-computed 'Either', keeping whichever error it
-- already carries — see 'hoistMaybe'.
hoistEither :: MonadError e m => Either e a -> m a
hoistEither = either throwError pure

-- | Fails with @e@ unless the condition holds — the generic
-- equivalent of a guard clause, for checks that don't produce a value
-- of their own (e.g. "this account must not be archived") — see
-- 'hoistMaybe'.
ensure :: MonadError e m => e -> Bool -> m ()
ensure e cond = unless cond (throwError e)

-- * 'Web.HttpApiData' instances for Domain ids and 'YearMonth'.
--
-- Every id instance accepts the *full* 'Data.Int.Int64' range
-- (AUDIT-20's bounded parser, instead of 'Data.Text.Read.decimal'
-- silently wrapping an overlong digit string): these ids are opaque
-- database keys with no further invariant of their own, so narrowing
-- the range here would only reject values a @Capture \"id\" Int64@
-- used to accept just fine — the handler's own lookup (not this parse)
-- is what decides "not found". In practice this always means a
-- non-negative decimal id, never a signed one: 'parseInt64Piece' passes
-- @minBound@ as its lower bound purely so the whole 'Data.Int.Int64'
-- range reads as accepted at a glance, but 'Domain.Parse.parseBoundedInteger'
-- itself only ever decodes plain, sign-free decimal digits
-- ('Data.Text.Read.decimal' never consumes a leading @"-"@) — so a
-- negative route segment is already rejected by the parser itself,
-- long before that lower bound would ever matter.

instance FromHttpApiData AccountId where
  parseUrlPiece = fmap AccountId . parseInt64Piece

instance ToHttpApiData AccountId where
  toUrlPiece (AccountId i) = toUrlPiece i

instance FromHttpApiData CategoryGroupId where
  parseUrlPiece = fmap CategoryGroupId . parseInt64Piece

instance ToHttpApiData CategoryGroupId where
  toUrlPiece (CategoryGroupId i) = toUrlPiece i

instance FromHttpApiData CategoryId where
  parseUrlPiece = fmap CategoryId . parseInt64Piece

instance ToHttpApiData CategoryId where
  toUrlPiece (CategoryId i) = toUrlPiece i

instance FromHttpApiData TransactionId where
  parseUrlPiece = fmap TransactionId . parseInt64Piece

instance ToHttpApiData TransactionId where
  toUrlPiece (TransactionId i) = toUrlPiece i

instance FromHttpApiData RecurringRuleId where
  parseUrlPiece = fmap RecurringRuleId . parseInt64Piece

instance ToHttpApiData RecurringRuleId where
  toUrlPiece (RecurringRuleId i) = toUrlPiece i

instance FromHttpApiData ScenarioId where
  parseUrlPiece = fmap ScenarioId . parseInt64Piece

instance ToHttpApiData ScenarioId where
  toUrlPiece (ScenarioId i) = toUrlPiece i

instance FromHttpApiData ForecastEventId where
  parseUrlPiece = fmap ForecastEventId . parseInt64Piece

instance ToHttpApiData ForecastEventId where
  toUrlPiece (ForecastEventId i) = toUrlPiece i

instance FromHttpApiData PayeeRuleId where
  parseUrlPiece = fmap PayeeRuleId . parseInt64Piece

instance ToHttpApiData PayeeRuleId where
  toUrlPiece (PayeeRuleId i) = toUrlPiece i

-- | Track Settings SET-1's 5 enum codecs (§2.3): not wired into
-- @\/settings@'s own 'Web.FormUrlEncoded.FromForm' (every field there
-- stays plain 'Data.Text.Text', parsed by hand into a friendly error
-- banner — never Servant's generic 400, see 'Api.Settings'), but still
-- part of the codec's own public, lawful surface, same as every
-- 'FromHttpApiData'\/'ToHttpApiData' instance above.
instance FromHttpApiData ThemeMode where
  parseUrlPiece t = maybe (Left "invalid theme mode") Right (themeModeFromText t)

instance ToHttpApiData ThemeMode where
  toUrlPiece = themeModeToText

instance FromHttpApiData AccentPalette where
  parseUrlPiece t = maybe (Left "invalid accent palette") Right (accentPaletteFromText t)

instance ToHttpApiData AccentPalette where
  toUrlPiece = accentPaletteToText

instance FromHttpApiData UiDensity where
  parseUrlPiece t = maybe (Left "invalid density") Right (uiDensityFromText t)

instance ToHttpApiData UiDensity where
  toUrlPiece = uiDensityToText

instance FromHttpApiData NumberLocale where
  parseUrlPiece t = maybe (Left "invalid locale") Right (numberLocaleFromText t)

instance ToHttpApiData NumberLocale where
  toUrlPiece = numberLocaleToText

instance FromHttpApiData DefaultLanding where
  parseUrlPiece t = maybe (Left "invalid default landing page") Right (defaultLandingFromText t)

instance ToHttpApiData DefaultLanding where
  toUrlPiece = defaultLandingToText

instance FromHttpApiData YearMonth where
  parseUrlPiece t = maybe (Left "invalid YearMonth (expected YYYY-MM)") Right (parseYearMonth t)

instance ToHttpApiData YearMonth where
  toUrlPiece = yearMonthToText

-- | Shared by every id instance above.
parseInt64Piece :: Text -> Either Text Int64
parseInt64Piece t = maybe (Left "invalid id") Right (parseStrictInt64 minBound maxBound t)

-- * Positive-id form-field parsers.
--
-- Every id a handler re-parses out of a plain POST-body form field
-- (an HTML @\<select\>@'s value, a hidden input) rather than off a
-- 'Servant.Capture'd route segment (see the 'FromHttpApiData'
-- instances above for that) — total and without 'Prelude.read'
-- (CLAUDE.md "Total functions only"). Unlike 'parseInt64Piece', these
-- reject zero and negative values outright: a form field naming an
-- id is never legitimately non-positive, so there's no reason to let
-- one reach a handler's own lookup just to fail "not found" there
-- instead of here. Previously duplicated once per handler module
-- ('Api.Budget', 'Api.Categories', 'Api.Import', 'Api.Recurring',
-- 'Api.Transactions').

parsePositiveAccountId :: Text -> Maybe AccountId
parsePositiveAccountId t = AccountId <$> parseStrictInt64 1 maxBound t

parsePositiveCategoryId :: Text -> Maybe CategoryId
parsePositiveCategoryId t = CategoryId <$> parseStrictInt64 1 maxBound t

parsePositiveCategoryGroupId :: Text -> Maybe CategoryGroupId
parsePositiveCategoryGroupId t = CategoryGroupId <$> parseStrictInt64 1 maxBound t

parsePositiveTransactionId :: Text -> Maybe TransactionId
parsePositiveTransactionId t = TransactionId <$> parseStrictInt64 1 maxBound t

parsePositiveRecurringRuleId :: Text -> Maybe RecurringRuleId
parsePositiveRecurringRuleId t = RecurringRuleId <$> parseStrictInt64 1 maxBound t

parsePositiveScenarioId :: Text -> Maybe ScenarioId
parsePositiveScenarioId t = ScenarioId <$> parseStrictInt64 1 maxBound t

parsePositivePayeeRuleId :: Text -> Maybe PayeeRuleId
parsePositivePayeeRuleId t = PayeeRuleId <$> parseStrictInt64 1 maxBound t

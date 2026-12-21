-- | @ExceptT@ ergonomics and 'Web.HttpApiData' instances shared across
-- 'Api.*' route handlers (AUDIT-26) — lets later handlers flatten
-- nested 'Either'\/'Maybe' chains into a single linear @ExceptT@ do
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
  , parsePositiveId
  , parsePositiveAccountId
  , parsePositiveCategoryId
  , parsePositiveCategoryGroupId
  , parsePositiveTransactionId
  , parsePositiveRecurringRuleId
  , parsePositiveScenarioId
  , parsePositivePayeeRuleId

    -- * Shared surplus-policy field parse (Api.Settings/Api.Budget)
  , parseSurplusPolicyFields
  ) where

import Control.Monad (unless)
import Control.Monad.Except (MonadError, throwError)
import Data.Bifunctor (first)
import Data.Text (Text)
import qualified Data.Text as Text
import Web.HttpApiData (FromHttpApiData (parseUrlPiece), ToHttpApiData (toUrlPiece))

import Api.Error (domainErrorText)
import Domain.Codec (AsPositiveId (..), AsTextEnum (..), TextEnum (textEnumToText), textEnumFromText)
import Domain.Id (AccountId, ApiTokenId, CategoryGroupId, CategoryId, ForecastEventId, IdKey (idKeyInt64), PayeeRuleId, RecurringRuleId, ScenarioId, TransactionId, TransferId, WebhookId, mkPositiveId)
import Domain.Money (parseSignedEuros)
import Domain.Parse (parseStrictInt64)
import Domain.Settings
  ( AccentPalette
  , DefaultLanding
  , NumberLocale
  , SurplusPolicy
  , ThemeMode
  , UiDensity
  , accentPaletteFromText
  , accentPaletteToText
  , defaultLandingFromText
  , defaultLandingToText
  , mkSurplusPolicy
  , numberLocaleFromText
  , numberLocaleToText
  , themeModeFromText
  , themeModeToText
  , uiDensityFromText
  , uiDensityToText
  )
import Domain.Transaction.Filter (StatusFilter)
import Domain.Types (YearMonth, parseYearMonth, yearMonthToText)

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
-- Every id instance rejects @<= 0@ (AUDIT-38, via 'AsPositiveId' —
-- previously accepted the full 'Data.Int.Int64' range including @0@
-- and let the handler's own lookup fail "not found" instead; an id is
-- never legitimately non-positive, so there's no reason to let one
-- past the parse at all): one generic 'FromHttpApiData'\/'ToHttpApiData'
-- pair for @AsPositiveId id@ below, @deriving via@ for each of the 9
-- concrete id types (including 'TransferId', previously missing this
-- instance entirely).

instance IdKey id => FromHttpApiData (AsPositiveId id) where
  parseUrlPiece = fmap AsPositiveId . parsePositiveIdPiece

instance IdKey id => ToHttpApiData (AsPositiveId id) where
  toUrlPiece (AsPositiveId i) = toUrlPiece (idKeyInt64 i)

-- | Shared by every id instance above: accepts the full
-- 'Data.Int.Int64' range at the decimal-parse step (AUDIT-20's bounded
-- parser), then 'Domain.Id.mkPositiveId' rejects @<= 0@ — in practice
-- this always means a non-negative decimal id, never a signed one:
-- 'Domain.Parse.parseStrictInt64' itself only ever decodes plain,
-- sign-free decimal digits ('Data.Text.Read.decimal' never consumes a
-- leading @"-"@), so a negative route segment is already rejected by
-- the parser itself, long before 'mkPositiveId'’s own bound matters.
parsePositiveIdPiece :: IdKey id => Text -> Either Text id
parsePositiveIdPiece t = maybe (Left "invalid id") Right (parseStrictInt64 minBound maxBound t >>= mkPositiveId)

deriving via AsPositiveId AccountId instance FromHttpApiData AccountId
deriving via AsPositiveId AccountId instance ToHttpApiData AccountId

deriving via AsPositiveId CategoryGroupId instance FromHttpApiData CategoryGroupId
deriving via AsPositiveId CategoryGroupId instance ToHttpApiData CategoryGroupId

deriving via AsPositiveId CategoryId instance FromHttpApiData CategoryId
deriving via AsPositiveId CategoryId instance ToHttpApiData CategoryId

deriving via AsPositiveId TransactionId instance FromHttpApiData TransactionId
deriving via AsPositiveId TransactionId instance ToHttpApiData TransactionId

deriving via AsPositiveId TransferId instance FromHttpApiData TransferId
deriving via AsPositiveId TransferId instance ToHttpApiData TransferId

deriving via AsPositiveId RecurringRuleId instance FromHttpApiData RecurringRuleId
deriving via AsPositiveId RecurringRuleId instance ToHttpApiData RecurringRuleId

deriving via AsPositiveId ScenarioId instance FromHttpApiData ScenarioId
deriving via AsPositiveId ScenarioId instance ToHttpApiData ScenarioId

deriving via AsPositiveId ForecastEventId instance FromHttpApiData ForecastEventId
deriving via AsPositiveId ForecastEventId instance ToHttpApiData ForecastEventId

deriving via AsPositiveId PayeeRuleId instance FromHttpApiData PayeeRuleId
deriving via AsPositiveId PayeeRuleId instance ToHttpApiData PayeeRuleId

deriving via AsPositiveId ApiTokenId instance FromHttpApiData ApiTokenId
deriving via AsPositiveId ApiTokenId instance ToHttpApiData ApiTokenId

deriving via AsPositiveId WebhookId instance FromHttpApiData WebhookId
deriving via AsPositiveId WebhookId instance ToHttpApiData WebhookId

-- | A generic 'FromHttpApiData'\/'ToHttpApiData' pair for
-- @AsTextEnum a@ (AUDIT-38, mirroring "Db.Field"'s @ToField@\/
-- @FromField@ pair) — available as a @deriving via@ target for any
-- future 'Domain.Codec.TextEnum' route parameter; the 5 enum instances
-- below predate it and keep their own hand-written, field-specific
-- error messages ("invalid theme mode", "invalid density", ...)
-- instead of switching to this instance's generic one, since
-- @test\/Api\/FormSpec.hs@ already pins those exact messages.
instance TextEnum a => FromHttpApiData (AsTextEnum a) where
  parseUrlPiece t = maybe (Left "invalid value") (Right . AsTextEnum) (textEnumFromText t)

instance TextEnum a => ToHttpApiData (AsTextEnum a) where
  toUrlPiece (AsTextEnum v) = textEnumToText v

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

-- | Strict, unlike 'Domain.Transaction.Filter.statusFilterFromText'
-- (which degrades an unknown @?status=@ to "any status"): an instance
-- that accepted garbage could never be a lawful inverse of
-- 'toUrlPiece', so the leniency stays with the callers that want it.
instance FromHttpApiData StatusFilter where
  parseUrlPiece t = maybe (Left "invalid status filter") Right (textEnumFromText t)

instance ToHttpApiData StatusFilter where
  toUrlPiece = textEnumToText

instance FromHttpApiData YearMonth where
  parseUrlPiece t = maybe (Left "invalid YearMonth (expected YYYY-MM)") Right (parseYearMonth t)

instance ToHttpApiData YearMonth where
  toUrlPiece = yearMonthToText

-- * Positive-id form-field parsers.
--
-- Every id a handler re-parses out of a plain POST-body form field
-- (an HTML @\<select\>@'s value, a hidden input) rather than off a
-- 'Servant.Capture'd route segment (see the 'FromHttpApiData'
-- instances above for that) — total and without 'Prelude.read'
-- (CLAUDE.md "Total functions only"). One polymorphic 'parsePositiveId'
-- (AUDIT-38) via 'Domain.Id.mkPositiveId', with each previously
-- near-identical @parsePositive*Id@ kept as a thin, concretely-typed
-- alias — call-site type inference still benefits from a name that
-- pins the result type without an explicit type application, and every
-- existing caller ('Api.Budget', 'Api.Categories', 'Api.Import',
-- 'Api.Recurring', 'Api.Transactions') keeps working unchanged.

parsePositiveId :: IdKey id => Text -> Maybe id
parsePositiveId t = parseStrictInt64 minBound maxBound t >>= mkPositiveId

parsePositiveAccountId :: Text -> Maybe AccountId
parsePositiveAccountId = parsePositiveId

parsePositiveCategoryId :: Text -> Maybe CategoryId
parsePositiveCategoryId = parsePositiveId

parsePositiveCategoryGroupId :: Text -> Maybe CategoryGroupId
parsePositiveCategoryGroupId = parsePositiveId

parsePositiveTransactionId :: Text -> Maybe TransactionId
parsePositiveTransactionId = parsePositiveId

parsePositiveRecurringRuleId :: Text -> Maybe RecurringRuleId
parsePositiveRecurringRuleId = parsePositiveId

parsePositiveScenarioId :: Text -> Maybe ScenarioId
parsePositiveScenarioId = parsePositiveId

parsePositivePayeeRuleId :: Text -> Maybe PayeeRuleId
parsePositivePayeeRuleId = parsePositiveId

-- | The shared SET1-02 "surplus cap" field parse: reads @capRaw@ back
-- only when @tag@ is exactly @"cap_carry_at"@, then seals both through
-- 'Domain.Settings.mkSurplusPolicy' — shared between a required field
-- ("Api.Settings.updateSettingsHandler") and an optional per-category
-- override ("Api.Budget.categoryPolicyHandler", whose own @""@ case
-- means "no override" and is handled at its own call site, not here).
parseSurplusPolicyFields :: Text -> Text -> Either Text SurplusPolicy
parseSurplusPolicyFields tag capRaw = do
  mCap <- case (tag, Text.strip capRaw) of
    ("cap_carry_at", "") -> Right Nothing
    ("cap_carry_at", raw) -> Just <$> maybe (Left "Invalid surplus cap amount.") Right (parseSignedEuros raw)
    (_, _) -> Right Nothing
  first domainErrorText (mkSurplusPolicy tag mCap)

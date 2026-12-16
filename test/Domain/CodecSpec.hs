-- | AUDIT-38's mandatory injectivity + round-trip law coverage
-- ('Test.Laws.textEnumLaws') for every 'Domain.Codec.TextEnum'
-- instance in the codebase — one @Proxy@ per enum, so a newly added
-- enum that forgets to wire up a 'Domain.Codec.TextEnum' instance (or
-- that silently reuses another constructor's wire string) fails here
-- immediately, rather than only showing up later as a "Db.Field"\/
-- "Api.Form" round-trip surprise.
module Domain.CodecSpec (spec) where

import Data.Proxy (Proxy (Proxy))
import Test.Hspec (Spec)
import Test.Laws (textEnumLaws)

import Domain.ApiToken (TokenScope)
import Domain.Goal (GoalKind)
import Domain.Import.Rules (PayeeMatchMode)
import Domain.Projection (ForecastCadence)
import Domain.Settings (AccentPalette, DefaultLanding, NumberLocale, OverspendPolicy, ThemeMode, UiDensity)
import Domain.Transaction.Filter (StatusFilter)
import Domain.Types (AccountType, RecurringCadence, TransactionStatus)
import Domain.Webhook (WebhookEventType)

spec :: Spec
spec = do
  textEnumLaws (Proxy @AccountType)
  textEnumLaws (Proxy @TransactionStatus)
  textEnumLaws (Proxy @RecurringCadence)
  textEnumLaws (Proxy @ThemeMode)
  textEnumLaws (Proxy @AccentPalette)
  textEnumLaws (Proxy @UiDensity)
  textEnumLaws (Proxy @NumberLocale)
  textEnumLaws (Proxy @DefaultLanding)
  textEnumLaws (Proxy @OverspendPolicy)
  textEnumLaws (Proxy @GoalKind)
  textEnumLaws (Proxy @ForecastCadence)
  textEnumLaws (Proxy @PayeeMatchMode)
  textEnumLaws (Proxy @TokenScope)
  textEnumLaws (Proxy @WebhookEventType)
  textEnumLaws (Proxy @StatusFilter)

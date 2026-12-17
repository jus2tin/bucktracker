-- | Routes and page for @\/reports@: zero-JS net-worth and monthly
-- spending reports (keep thin, HTTP translation only — CLAUDE.md
-- "Architecture"). All the actual aggregation lives in
-- 'Domain.Report'; all Lucid rendering lives in 'Api.View.Reports'
-- (AUDIT-28) — this module only resolves query parameters, loads the
-- ledger once, and hands the result to it. See
-- @docs\/phases\/track-d-reporting-spec.md@.
module Api.Reports
  ( ReportsApi
  , reportsServer
  ) where

import Data.Aeson (object, (.=))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Monad (AppM, askAssetManifest, askCsrfToken, db, resolveViewedMonth, withConnEnv)
import Api.Response (PageResponse (..), RenderHtmlPage (..), RenderMode (FullPage))
import Api.V1.Dto (toCashFlowMonthDto, toCategorySpendingDto, toNetWorthPointDto)
import Api.View.Reports (ReportsPageView (..), reportsContent)
import qualified Db.Budget as Db
import Domain.Account (buildAccountsStrip)
import Domain.Parse (parseStrictInt)
import Domain.Report
  ( GroupSpending (..)
  , OpeningBalancePolicy (..)
  , buildAccountSnapshots
  , buildCashFlowSeries
  , buildNetWorthSeries
  , buildSpendingBreakdown
  )
import Domain.Settings (UserSettings (..))
import Domain.Types (YearMonth, prevYearMonth)

type ReportsApi =
  "reports"
    :> QueryParam "month" Text
    :> QueryParam "range" Text
    :> QueryParam "excludeOpening" Text
    :> Get '[HTML, JSON] (PageResponse ReportsPageDto)

reportsServer :: ServerT ReportsApi AppM
reportsServer = reportsHandler

-- | A thin wrapper around 'ReportsPageView' (which already carries no
-- 'Api.Middleware.CsrfToken'\/flash fields of its own, unlike every
-- other page here — @\/reports@ never mutates anything): 'RenderHtmlPage'
-- lives in 'Api.Response', 'ReportsPageView' in 'Api.View.Reports', so
-- an instance directly on 'ReportsPageView' here would be an orphan
-- (@-Worphans@\/@-Werror@) — this newtype gives the instance a home.
newtype ReportsPageDto = ReportsPageDto ReportsPageView

-- | @\/reports@ never mutates anything, so (unlike @\/budget@) there's
-- no HTMX fragment branch at all — 'Api.Response.FullPage' always.
instance RenderHtmlPage ReportsPageDto where
  pageTitle _ = "Reports"
  renderMainHtml _ _ _ (ReportsPageDto view) = reportsContent view
  pageJson (ReportsPageDto view) =
    object
      [ "netWorth" .= map toNetWorthPointDto view.netWorth
      , "cashFlow" .= map toCashFlowMonthDto view.cashFlow
      , "spendingByCategory" .= concatMap (\g -> map toCategorySpendingDto g.categories) view.spending
      ]

-- | Exactly one pool checkout per request (Track B §1.4), folding every
-- read into one 'Db.Budget.loadReportsSnapshot' on the single
-- 'Db.Handle.DbConn' 'withConnEnv' borrows — same shape as
-- 'Api.Budget.listBudgetHandler'. @\/reports@
-- never mutates anything, so (unlike @\/budget@) there's no HTMX
-- fragment branch at all: every link here is a plain @\<a href=...\>@,
-- a full page load either way.
reportsHandler :: Maybe Text -> Maybe Text -> Maybe Text -> AppM (PageResponse ReportsPageDto)
reportsHandler monthParam rangeParam excludeOpeningParam = withConnEnv $ do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  ym <- resolveViewedMonth monthParam
  let range = parseRange rangeParam
      excludeOpening = parseExcludeOpening excludeOpeningParam
      months = monthsWindow ym range
  -- AUDIT-47: both reads now share one 'Db.Tx.ReadTx', via
  -- 'Db.Budget.loadReportsPageSnapshot' (previously two separate,
  -- unsynchronized snapshots — 'Db.getUserSettings' then
  -- 'Db.loadReportsSnapshot' — a concurrent write could land between).
  (settings, accounts, groups, categories, txs) <- db Db.loadReportsPageSnapshot
  let stripItems = buildAccountsStrip accounts txs
      netWorth = buildNetWorthSeries accounts months txs
      snapshots = buildAccountSnapshots accounts months txs
      spending = buildSpendingBreakdown accounts categories groups ym txs
      cashFlow = buildCashFlowSeries (if excludeOpening then ExcludeOpeningBalances else IncludeOpeningBalances) accounts months txs
  pure
    PageResponse
      { csrf
      , renderMode = FullPage
      , strip = stripItems
      , flash = Nothing
      , settings
      , manifest
      , payload =
          ReportsPageDto
            ReportsPageView
              { ym
              , range
              , excludeOpening
              , accounts
              , snapshots
              , categories
              , groups
              , netWorth
              , spending
              , cashFlow
              , locale = settings.numberLocale
              }
      }

-- | @?range=@: any whole number of months, defaulting (and falling
-- back on anything unparseable) to @12@, capped at @60@ server-side —
-- same "total fallback on bad input" shape as 'Api.Monad.resolveViewedMonth'.
parseRange :: Maybe Text -> Int
parseRange Nothing = 12
parseRange (Just t) = fromMaybe 12 (parseStrictInt 1 60 t)

-- | @?excludeOpening=true@ is the only value that turns the toggle on
-- — anything else (missing, @"false"@, garbage) behaves as off.
parseExcludeOpening :: Maybe Text -> Bool
parseExcludeOpening (Just "true") = True
parseExcludeOpening _             = False

-- | The trailing @n@ months up to and including @endMonth@, ascending
-- — what every 'Domain.Report' builder in this module is handed as its
-- @[YearMonth]@ window.
monthsWindow :: YearMonth -> Int -> [YearMonth]
monthsWindow endMonth n = reverse (take (max 1 n) (iterate prevYearMonth endMonth))

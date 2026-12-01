-- | Lucid view helpers shared by several 'Api.*' page modules
-- (AUDIT-26) — pulls the half-dozen near-identical copies of month
-- navigation, KPI cards, archive-toggle buttons, table wrappers, and
-- id\/name lookups into one place so a change to any of them (a CSS
-- class, an aria-label convention) lands once instead of once per
-- page. Wiring the existing per-page copies over to these is AUDIT-28's
-- job; this module only needs to exist and be correct.
module Api.View.Common
  ( -- * Navigation & layout
    monthNav
  , monthNavWithSuffix
  , kpiCard
  , archiveToggleButton
  , tableWrapper

    -- * Id rendering
  , idText
  , accountIdText
  , categoryGroupIdText
  , categoryIdText
  , transactionIdText
  , recurringRuleIdText

    -- * O(log N) name lookups
  , accountNameMap
  , categoryNameMap
  , groupNameMap
  , lookupNameOrDash
  ) where

import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Lucid

import Api.Html (ariaLabel_, csrfForm_, hxConfirm_, hxPost_, hxSwap_, hxTarget_)
import Api.Middleware (CsrfToken)
import Domain.Account (Account)
import Domain.Category (Category, CategoryGroup)
import Domain.Types
  ( AccountId (AccountId)
  , CategoryGroupId (CategoryGroupId)
  , CategoryId (CategoryId)
  , RecurringRuleId (RecurringRuleId)
  , TransactionId (TransactionId)
  , YearMonth
  , nextYearMonth
  , prevYearMonth
  , yearMonthToText
  )

-- | @\<- Prev | YYYY-MM | Next -\>@ against @\<basePath\>?month=YYYY-MM@
-- — a plain @\<ul\>@, never a @\<nav\>@: the latter is already what
-- 'Api.Html.page' uses for the site-wide header, and tests tell a
-- fragment from a full page by that element's absence (a second,
-- unrelated @\<nav\>@ here would defeat that check).
monthNav :: Text -> YearMonth -> Html ()
monthNav basePath = monthNavWithSuffix basePath ""

-- | Like 'monthNav', with an extra literal suffix appended to both
-- links' query string (e.g. @"&account=3"@, for 'Api.Transactions''s
-- account filter) — kept as a separate function instead of a 'Maybe'
-- third argument on 'monthNav' so the common, no-filter call sites stay
-- two-argument.
monthNavWithSuffix :: Text -> Text -> YearMonth -> Html ()
monthNavWithSuffix basePath querySuffix ym =
  ul_ [class_ "month-nav"] $ do
    li_ (a_ [href_ (monthLink (prevYearMonth ym))] "<- Prev")
    li_ (toHtml (yearMonthToText ym))
    li_ (a_ [href_ (monthLink (nextYearMonth ym))] "Next ->")
  where
    monthLink m = basePath <> "?month=" <> yearMonthToText m <> querySuffix

-- | A labelled KPI tile, e.g. on 'Api.Recurring'\/'Api.Reports'.
kpiCard :: Text -> Text -> Html ()
kpiCard label value = div_ [class_ "kpi-card"] $ do
  span_ [class_ "kpi-label"] (toHtml label)
  span_ [class_ "kpi-value"] (toHtml value)

-- | An "Archive"\/"Unarchive" toggle button posting to
-- @\<routeBase\>\/archive@ or @\<routeBase\>\/unarchive@ — the shape
-- shared by 'Api.Accounts'\/'Api.Categories''s per-entity archive
-- controls. Only archiving (never unarchiving, which is always
-- harmless) asks for an @hx-confirm@ first, so one misclick doesn't
-- silently hide a row.
archiveToggleButton :: CsrfToken -> Text -> Text -> Bool -> Text -> Html ()
archiveToggleButton csrf routeBase hxTargetSel isArchived confirmMsg
  | isArchived =
      let routePath = routeBase <> "/unarchive"
      in csrfForm_ csrf [method_ "post", action_ routePath] $
           button_
             [type_ "submit", class_ "secondary outline btn-sm", hxPost_ routePath, hxTarget_ hxTargetSel, hxSwap_ "outerHTML"]
             "Unarchive"
  | otherwise =
      let routePath = routeBase <> "/archive"
      in csrfForm_ csrf [method_ "post", action_ routePath] $
           button_
             [ type_ "submit"
             , class_ "secondary outline btn-sm"
             , hxPost_ routePath
             , hxTarget_ hxTargetSel
             , hxSwap_ "outerHTML"
             , hxConfirm_ confirmMsg
             ]
             "Archive"

-- | The @.table-wrapper@\/@role="region"@\/@tabindex="0"@ shell every
-- scrollable table on the site uses (WCAG 2.1.1 — a horizontally
-- scrolling region needs to be keyboard-focusable), labelled by @label@.
tableWrapper :: Text -> Html () -> Html ()
tableWrapper label =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ label]

-- | Shared by every @*IdText@ below: a raw database key rendered as
-- plain decimal text, for building route paths and hidden form fields.
idText :: Int64 -> Text
idText = Text.pack . show

accountIdText :: AccountId -> Text
accountIdText (AccountId i) = idText i

categoryGroupIdText :: CategoryGroupId -> Text
categoryGroupIdText (CategoryGroupId i) = idText i

categoryIdText :: CategoryId -> Text
categoryIdText (CategoryId i) = idText i

transactionIdText :: TransactionId -> Text
transactionIdText (TransactionId i) = idText i

recurringRuleIdText :: RecurringRuleId -> Text
recurringRuleIdText (RecurringRuleId i) = idText i

-- | O(log N) name lookup, built once per render instead of the O(N)
-- 'Data.List.find' every page used to run per table row.
accountNameMap :: [Account] -> Map AccountId Text
accountNameMap accounts = Map.fromList [(acc.id, acc.name) | acc <- accounts]

categoryNameMap :: [Category] -> Map CategoryId Text
categoryNameMap categories = Map.fromList [(cat.id, cat.name) | cat <- categories]

groupNameMap :: [CategoryGroup] -> Map CategoryGroupId Text
groupNameMap groups = Map.fromList [(g.id, g.name) | g <- groups]

-- | "—" for a stale\/missing id (e.g. a category deleted from under a
-- transaction that still names it) instead of a lookup crash — matches
-- the "—" placeholder every per-page @*NameFor@ helper already used.
lookupNameOrDash :: Ord k => Map k Text -> k -> Text
lookupNameOrDash m k = fromMaybe "—" (Map.lookup k m)

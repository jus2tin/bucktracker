-- | Lucid view helpers shared by several 'Api.*' page modules
-- (AUDIT-26) — pulls the half-dozen near-identical copies of month
-- navigation, KPI cards, archive-toggle buttons, table wrappers, and
-- id\/name lookups into one place so a change to any of them (a CSS
-- class, an aria-label convention) lands once instead of once per
-- page. Wiring the existing per-page copies over to these is AUDIT-28's
-- job; this module only needs to exist and be correct.
module Api.View.Common
  ( -- * Lean view seam (UX-P1)
    RenderCtx (..)
  , View
  , runView
  , askRenderCtx
  , askCsrf
  , askManifest
  , askSettings
  , askLocale

    -- * Navigation & layout
  , monthNav
  , monthNavWithSuffix
  , kpiCard
  , archiveToggleButton
  , tableWrapper

    -- * Persistent Accounts Strip (Track UX Step UX-2)
  , RenderTarget (..)
  , renderTargetFromHx
  , StripPlacement (..)
  , ReturnTarget (..)
  , returnTargetHiddenValue
  , accountsStripAside
  , accountsStripAsideWithBanner
  , pageWithStrip
  , pageOrFragmentWithStrip
  , reconcileForm

    -- * Id rendering
  , idText
  , idKeyText

    -- * O(log N) name lookups
  , accountNameMap
  , categoryNameMap
  , groupNameMap
  , lookupNameOrDash
  ) where

import Control.Monad (unless, when)
import Control.Monad.Reader (Reader, ask, lift, runReader)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Lucid
import Lucid.Base (commuteHtmlT, makeAttribute, relaxHtmlT)

import Api.Assets (AssetManifest)
import Api.Html
  ( ariaLabel_
  , csrfForm_
  , errorBanner
  , hxConfirm_
  , hxPost_
  , hxSwap_
  , hxSwapOob_
  , hxTarget_
  , pageShell
  , popover_
  , popovertarget_
  , successBanner
  , xData_
  , xModel_
  , xOn_
  , xText_
  )
import Api.Middleware (CsrfToken)
import Db.Transaction (AccountStripItem (..))
import Domain.Settings (NumberLocale, UserSettings (..), formatMoney)
import Domain.Account (Account)
import qualified Domain.Account as Account (isArchived, isOnBudget)
import Domain.Category (Category, CategoryGroup)
import Domain.Id (IdKey, idKeyInt64)
import Domain.Types
  ( AccountId
  , CategoryGroupId
  , CategoryId
  , Cents
  , YearMonth
  , centsValue
  , nextYearMonth
  , prevYearMonth
  , yearMonthToText
  )

-- * Lean view seam (UX-P1)

-- | Ambient per-request rendering context (zero drift: locale is always
-- read via 'askLocale', off @settings.numberLocale@, never stored as a
-- separate duplicate field) — the one thing every page-level
-- @Api.View.*@ entrypoint and 'Api.Response' build once per response,
-- instead of threading 'csrf'\/'manifest'\/'settings'\/locale as
-- positional arguments or record fields into every helper that needs
-- one of them.
data RenderCtx = RenderCtx
  { csrf     :: CsrfToken
  , manifest :: AssetManifest
  , settings :: UserSettings
  }

-- | A fragment of markup that reads its 'RenderCtx' ambiently, instead
-- of having it threaded in as an explicit argument — every page-level
-- @Api.View.*@ entrypoint (and this module's own Accounts
-- Strip\/reconcile\/archive-toggle helpers) builds one of these; @Lucid@
-- itself still only ever renders a concrete @Html@ (), via 'runView', at
-- the handler\/response boundary ('Api.Response').
type View = HtmlT (Reader RenderCtx) ()

-- | Runs a 'View' down to plain @Html@ (), given the ambient context —
-- via Lucid's own 'commuteHtmlT' (swapping 'View'\'s inner 'Reader'
-- monad out for 'Data.Functor.Identity.Identity') composed with
-- 'runReader'.
runView :: RenderCtx -> View -> Html ()
runView ctx v = runReader (commuteHtmlT v) ctx

-- | The one place a 'View' ever reads its whole ambient 'RenderCtx' —
-- 'askCsrf'\/'askManifest'\/'askSettings'\/'askLocale' are all just this,
-- projected; exported in its own right for a 'View' that needs to
-- 'runView' an already-ambient sub-'View' down to plain @Html@ () before
-- handing it to a still-unmigrated, concretely-@Html ()@-typed helper
-- (e.g. 'Api.View.Accounts.accountsTable' composing 'Api.View.Common.tableWrapper').
askRenderCtx :: HtmlT (Reader RenderCtx) RenderCtx
askRenderCtx = lift ask

askCsrf :: HtmlT (Reader RenderCtx) CsrfToken
askCsrf = (.csrf) <$> askRenderCtx

askManifest :: HtmlT (Reader RenderCtx) AssetManifest
askManifest = (.manifest) <$> askRenderCtx

askSettings :: HtmlT (Reader RenderCtx) UserSettings
askSettings = (.settings) <$> askRenderCtx

-- | Never a separate 'RenderCtx' field (see that type's own Haddock) —
-- always @settings.numberLocale@, read ambiently.
askLocale :: HtmlT (Reader RenderCtx) NumberLocale
askLocale = (.numberLocale) <$> askSettings

-- | @\<- Prev | YYYY-MM | Next -\>@ against @\<basePath\>?month=YYYY-MM@
-- — a plain @\<ul\>@, never a @\<nav\>@: the latter is already what
-- 'Api.Html.page' uses for the site-wide header, and tests tell a
-- fragment from a full page by that element's absence (a second,
-- unrelated @\<nav\>@ here would defeat that check).
monthNav :: Text -> YearMonth -> Html ()
monthNav basePath = monthNavWithSuffix basePath ""

-- | Like 'monthNav', with an extra literal suffix appended to both
-- links' query string (e.g. @"&account=3"@, for 'Api.Transactions'’s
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
-- shared by 'Api.Accounts'\/'Api.Categories'’s per-entity archive
-- controls. Only archiving (never unarchiving, which is always
-- harmless) asks for an @hx-confirm@ first, so one misclick doesn't
-- silently hide a row.
archiveToggleButton :: Text -> Text -> Bool -> Text -> View
archiveToggleButton routeBase hxTargetSel isArchived confirmMsg = do
  csrf <- askCsrf
  relaxHtmlT
    ( if isArchived
        then
          let routePath = routeBase <> "/unarchive"
          in csrfForm_ csrf [method_ "post", action_ routePath] $
               button_
                 [type_ "submit", class_ "secondary outline btn-sm", hxPost_ routePath, hxTarget_ hxTargetSel, hxSwap_ "morph:outerHTML"]
                 "Unarchive"
        else
          let routePath = routeBase <> "/archive"
          in csrfForm_ csrf [method_ "post", action_ routePath] $
               button_
                 [ type_ "submit"
                 , class_ "secondary outline btn-sm"
                 , hxPost_ routePath
                 , hxTarget_ hxTargetSel
                 , hxSwap_ "morph:outerHTML"
                 , hxConfirm_ confirmMsg
                 ]
                 "Archive"
    )

-- | The @.table-wrapper@\/@role="region"@\/@tabindex="0"@ shell every
-- scrollable table on the site uses (WCAG 2.1.1 — a horizontally
-- scrolling region needs to be keyboard-focusable), labelled by @label@.
tableWrapper :: Text -> Html () -> Html ()
tableWrapper label =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ label]

-- * Persistent Accounts Strip (Track UX Step UX-2)

-- | Whether a response renders as a full HTML document or just the
-- triggering HTMX request's own swap target (AUDIT-46, replacing a
-- positional @Header "HX-Request" Text@ pattern-matched against the
-- literal @"true"@ deep inside view-rendering code) — see
-- 'renderTargetFromHx' for the one place that raw header text is ever
-- read.
data RenderTarget = FullDocument | HtmxSwap
  deriving stock (Eq, Show)

-- | The one place @Header "HX-Request" Text@'s raw value is ever
-- matched directly against @"true"@ — a caller still holding that raw
-- header converts it through this as soon as it reaches
-- 'Api.View.Common.pageOrFragmentWithStrip', instead of carrying the bare 'Maybe'
-- 'Text' any further into view code.
renderTargetFromHx :: Maybe Text -> RenderTarget
renderTargetFromHx (Just "true") = HtmxSwap
renderTargetFromHx _             = FullDocument

-- | Where an Accounts Strip render lands (AUDIT-46, replacing a
-- positional @Bool isOob@) — rendered in place, as part of a larger
-- response body, or as a standalone out-of-band @hx-swap-oob@ sibling
-- riding along inside an unrelated HTMX response — see
-- 'accountsStripAside'.
data StripPlacement = InlineStrip | OobStrip
  deriving stock (Eq, Show)

-- | Which page (or strip) a "move money"\/reconcile drawer's own
-- mutation should land back on afterward (AUDIT-46, replacing a
-- positional @Text@ hidden-field value, empty string meaning "no
-- redirect") — shared by 'Api.View.Nudge.coverDrawer' (@moveReturnTo@)
-- and 'reconcileForm' (@returnTo@). 'ReturnAccountsPage' and
-- 'ReturnBudgetPage' both mean "no redirect, fall back to re-rendering
-- that page's own content in place" — see 'returnTargetHiddenValue'.
data ReturnTarget = ReturnAccountsPage | ReturnAccountsStrip | ReturnTransactionsPage | ReturnBudgetPage
  deriving stock (Eq, Show)

-- | The hidden-field value a 'ReturnTarget' becomes, or 'Nothing' to
-- omit the field entirely — the one place any of this module's
-- 'ReturnTarget'-accepting forms ever turns it back into 'Text', for
-- 'Api.Accounts.reconcileAccountHandler'\/'Api.Budget.moveMoneyHandler'
-- to read as a plain posted form field.
returnTargetHiddenValue :: ReturnTarget -> Maybe Text
returnTargetHiddenValue ReturnAccountsPage = Nothing
returnTargetHiddenValue ReturnAccountsStrip = Just "accounts-strip"
returnTargetHiddenValue ReturnTransactionsPage = Just "/transactions"
returnTargetHiddenValue ReturnBudgetPage = Nothing

-- | 'Api.Html.page', with the persistent Accounts Strip rendered
-- between the header\/nav and @\<main\>@ — every full-page load on
-- @\/budget@\/@\/transactions@\/@\/reports@\/@\/accounts@\/@\/recurring@\/
-- @\/import@ goes through this instead of 'Api.Html.page' directly.
pageWithStrip :: Text -> [AccountStripItem] -> View -> View
pageWithStrip title items content = do
  ctx <- askRenderCtx
  relaxHtmlT
    (pageShell ctx.manifest ctx.csrf ctx.settings title (runView ctx (accountsStripAside InlineStrip items)) (runView ctx content))

-- | Like 'Api.Html.pageOrFragment', but for a page that also carries
-- the Accounts Strip: 'FullDocument' gets 'pageWithStrip'; 'HtmxSwap'
-- gets just @content@ plus an out-of-band 'OobStrip' sibling, so a
-- balance-mutating response from @\/accounts\/*@\/@\/transactions\/*@\/
-- @\/import\/commit@ keeps @#accounts-strip@ in sync without that strip
-- ever being the triggering form's own @hx-target@.
pageOrFragmentWithStrip :: RenderTarget -> Text -> [AccountStripItem] -> View -> View
pageOrFragmentWithStrip HtmxSwap      _     items content = content <> accountsStripAside OobStrip items
pageOrFragmentWithStrip FullDocument title items content = pageWithStrip title items content

-- | The @\<aside id="accounts-strip"\>@ itself — every active (and
-- every archived-but-still-non-zero, per 'Db.Transaction.loadAccountsStripSnapshot')
-- account, grouped under @On-Budget@\/@Tracking@\/@Archived@ (never a
-- second @\<nav\>@: fragment-vs-page tests tell the two apart by that
-- element's absence). 'OobStrip' attaches @hx-swap-oob="outerHTML"@ so
-- this same markup can also ride along, out-of-band, inside an
-- unrelated HTMX response (see 'Api.View.Common.pageOrFragmentWithStrip'). No banner
-- slot of its own — see 'accountsStripAsideWithBanner'.
accountsStripAside :: StripPlacement -> [AccountStripItem] -> View
accountsStripAside placement = accountsStripAsideWithBanner placement Nothing Nothing

-- | Like 'accountsStripAside', but with @errorBanner err <> successBanner
-- successMsg@ rendered *inside* @\<aside id="accounts-strip"\>@, before
-- the @.strip-group@s (UX2-01) — so a response whose own @hx-target@ is
-- @#accounts-strip@ itself (reconciling from the strip's own drawer,
-- 'Api.Accounts.reconcileAccountHandler') carries exactly one root
-- element to swap via @hx-swap="outerHTML"@, instead of a banner
-- sibling that would otherwise stack up above the strip on every
-- subsequent swap (each one only ever replacing the @\<aside\>@ it
-- lands inside of, never the stray banner left outside it). The
-- @\<aside\>@ itself stays full-bleed (its background spans the full
-- viewport width, matching a sticky bar's usual look); an inner
-- @\<div class="container"\>@ is what actually aligns the groups\/chips
-- with @\<nav\>@\/@\<main\>@'s own inset margins — but only once there's
-- something to show: with no accounts yet (or nothing else to say),
-- @\<aside\>@ stays completely childless rather than rendering an empty,
-- still-padded bar before the first account exists.
accountsStripAsideWithBanner :: StripPlacement -> Maybe Text -> Maybe Text -> [AccountStripItem] -> View
accountsStripAsideWithBanner placement err successMsg items
  | isEmpty = relaxHtmlT (aside_ asideAttrs mempty)
  | otherwise = do
      locale <- askLocale
      aside_ asideAttrs $
        div_ [class_ "container"] $ do
          relaxHtmlT (errorBanner err)
          relaxHtmlT (successBanner successMsg)
          stripGroup locale "On-Budget" onBudgetItems
          stripGroup locale "Tracking" trackingItems
          stripGroup locale "Archived" archivedItems
  where
    asideAttrs = id_ "accounts-strip" : [hxSwapOob_ "morph:outerHTML" | placement == OobStrip]
    onBudgetItems = filter (\i -> Account.isOnBudget i.account && not (Account.isArchived i.account)) items
    trackingItems = filter (\i -> not (Account.isOnBudget i.account) && not (Account.isArchived i.account)) items
    archivedItems = filter (Account.isArchived . (.account)) items
    isEmpty =
      null onBudgetItems && null trackingItems && null archivedItems && isNothing err && isNothing successMsg

-- | One group heading plus its chips — omitted entirely when empty, so
-- an all-on-budget (or brand new, onboarding) ledger never shows a
-- bare "Tracking"\/"Archived" heading over nothing.
stripGroup :: NumberLocale -> Text -> [AccountStripItem] -> View
stripGroup _ _ [] = mempty
stripGroup locale label items =
  div_ [class_ "strip-group"] $ do
    relaxHtmlT (span_ [class_ "strip-group-label"] (toHtml label))
    mapM_ (stripChip locale) items

-- | One account's chip: name + live balance (linking to its own
-- @\/transactions?account=\<id\>@ filter), its reconciliation status,
-- an "N uncleared" badge when that's non-zero, and — for a non-archived
-- account — an inline, progressive-disclosure reconcile drawer reusing
-- 'reconcileForm'.
stripChip :: NumberLocale -> AccountStripItem -> View
stripChip locale item = div_ [class_ "strip-acc account-chip"] $ do
  relaxHtmlT $ do
    a_ [class_ "strip-acc-link", href_ ("/transactions?account=" <> idKeyText item.account.id)] $ do
      toHtml item.account.name
      " "
      span_ [class_ "amount strip-acc-balance"] (toHtml (formatMoney locale item.balance))
    p_ [class_ "strip-acc-meta"] $ do
      toHtml (reconciledStatusText item.account.lastReconciledAt)
      when (item.unclearedCount > 0) $
        span_ [class_ "strip-uncleared-badge"] (toHtml (" " <> Text.pack (show item.unclearedCount) <> " uncleared"))
  unless (Account.isArchived item.account) $ do
    relaxHtmlT (button_ [type_ "button", class_ "secondary outline btn-sm", popovertarget_ popoverId] "Reconcile")
    div_ [id_ popoverId, popover_ "auto", class_ "strip-reconcile-popover"] $
      reconcileForm "#accounts-strip" ReturnAccountsStrip item.clearedBalance item.account
  where
    popoverId = "strip-reconcile-" <> idKeyText item.account.id

-- | "Reconciled YYYY-MM-DD", or "Never reconciled" — see
-- 'Domain.Account.Account'’s @lastReconciledAt@ field.
reconciledStatusText :: Maybe UTCTime -> Text
reconciledStatusText Nothing = "Never reconciled"
reconciledStatusText (Just t) = "Reconciled " <> Text.pack (formatTime defaultTimeLocale "%Y-%m-%d" t)

-- | Compares against a precomputed 'Domain.Budget.clearedBalance'
-- server-side ('Api.Accounts.reconcileAccountHandler') — signed (an
-- overdrawn checking account or a negative-balance liability can
-- reconcile too, Architect review S-2.2), with a live Alpine
-- @reconcileCalc@ wrapper that shows @Cleared − Statement =
-- Difference@ as the user types, before they even click "Reconcile" —
-- purely a preview; the server-side comparison is still what decides
-- whether anything actually gets written. Shared by 'Api.View.Accounts'
-- (targeting @#accounts-content@, no @returnTo@) and 'stripChip'
-- (targeting @#accounts-strip@ itself, with @returnTo="accounts-strip"@
-- so 'Api.Accounts.reconcileAccountHandler' knows to render back just
-- the strip instead of the full Accounts page content) — moved here
-- from 'Api.View.Accounts' (Track UX Step UX-2) purely so both call
-- sites can share it without an import cycle (that module itself
-- imports this one).
reconcileForm :: Text -> ReturnTarget -> Cents -> Account -> View
reconcileForm hxTargetSel returnTarget cleared acc = do
  csrf <- askCsrf
  let routePath = "/accounts/" <> idKeyText acc.id <> "/reconcile"
  relaxHtmlT $
    csrfForm_
      csrf
      [ method_ "post"
      , action_ routePath
      , hxPost_ routePath
      , hxTarget_ hxTargetSel
      , hxSwap_ "morph:outerHTML"
      , xData_ "reconcileCalc()"
      , dataClearedCents_ (Text.pack (show (centsValue cleared)))
      ]
      $ do
        mapM_ (\v -> input_ [type_ "hidden", name_ "returnTo", value_ v]) (returnTargetHiddenValue returnTarget)
        div_ [class_ "reconcile-inline"] $ do
          input_
            [ type_ "text"
            , name_ "statementBalance"
            , placeholder_ "Statement balance"
            , xModel_ "statementBalance"
            , xOn_ "input" "recalc()"
            ]
          button_ [type_ "submit", class_ "secondary outline btn-sm"] "Reconcile"
          p_ [xText_ "differenceLabel"] ""

-- | @data-cleared-cents@ — the account's current 'clearedBalance', in
-- integer cents, for 'reconcileForm'\'s Alpine component to read
-- without re-deriving it (and without doing its own currency math on
-- anything other than whatever the user is currently typing).
dataClearedCents_ :: Text -> Attribute
dataClearedCents_ = makeAttribute "data-cleared-cents"

-- | A raw database key rendered as plain decimal text, for building
-- route paths and hidden form fields — one 'Domain.Id.IdKey'-polymorphic
-- function (AUDIT-48) replacing the ten near-identical @*IdText@
-- wrappers this module and "Api.View.Import" used to each define by
-- hand (one per entity id), now that every entity id shares the same
-- 'Domain.Id.IdKey' class instead of a bare, directly-pattern-matchable
-- @Int64@ newtype.
idText :: Int64 -> Text
idText = Text.pack . show

idKeyText :: IdKey id => id -> Text
idKeyText = idText . idKeyInt64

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


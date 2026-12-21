-- | Lucid rendering for the two cross-page nudge\/CTA banners (Track
-- UX Steps UX-3\/UX-4), extracted out of 'Api.View.Common'\/
-- 'Api.View.Budget' (Wave MOD-3) so 'Api.Nudge' — shared by
-- 'Api.Transactions' and 'Api.Import' — has one place to render into,
-- instead of each page module owning its own copy.
module Api.View.Nudge
  ( -- * The pure post-write decision (AUDIT-46)
    PostWriteNudge (..)
  , paydayNudgeIfPositive
  , overspentNudgeFrom
  , renderPostWriteNudge

    -- * Payday Allocation CTA (Track UX Step UX-3)
  , paydayCtaIfPositive
  , paydayCtaBanner

    -- * Contextual Overspending Nudge (Track UX Step UX-4)
  , overspendingNudgeBanner
  , coverDrawer
  , coverSources
  ) where

import Lucid
import Lucid.Base (relaxHtmlT)

import Api.Html (csrfForm_, hxPost_, hxSwap_, hxTarget_, popover_, popovertarget_)
import Api.Middleware (CsrfToken)
import Domain.Money (centsToEuroText)
import Api.View.Common (RenderTarget (FullDocument, HtmxSwap), ReturnTarget, View, askCsrf, askLocale, idKeyText, returnTargetHiddenValue)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available, budgetFor)
import Domain.Category (Category, isArchivedCategory)
import Domain.Id (findWithDefaultId, fromListId)
import Domain.Settings (NumberLocale, formatMoney)
import Domain.Types (Cents, CategoryId, YearMonth, negateCents, yearMonthToText, zeroCents)

-- * The pure post-write decision (AUDIT-46)

-- | What a mutating register\/import write might surface afterward —
-- a plain data payload instead of a pre-rendered @Html ()@
-- ('Api.Transactions.RegisterPayload'\/'Api.Transactions.QuickAddPayload', 'Api.View.Transactions.TransactionsPageView'
-- used to each carry their own @cta :: Html ()@ field, decided once at
-- write time and opaque from then on): a test can now inspect exactly
-- which nudge a write produced without parsing rendered markup, and
-- this module stays the one place that ever turns one into @Html@
-- ('renderPostWriteNudge').
data PostWriteNudge
  = NoNudge
  | PaydayNudge YearMonth Cents
  | OverspentNudge YearMonth [(Category, Cents)]
  deriving stock (Eq, Show)

-- | Pure core of 'paydayCtaIfPositive' (Track UX Step UX-3): @ym@'s own
-- Ready to Assign, taken out of an already-folded 'MonthlyBudget'
-- history, as a 'PostWriteNudge' instead of already-rendered @Html@.
paydayNudgeIfPositive :: YearMonth -> [MonthlyBudget] -> PostWriteNudge
paydayNudgeIfPositive ym budgets
  | rta > zeroCents = PaydayNudge ym rta
  | otherwise = NoNudge
  where
    rta = (budgetFor ym budgets).readyToAssign

-- | 'NoNudge' once there's nothing overspent — never an
-- 'OverspentNudge' carrying an empty list, so 'renderPostWriteNudge'
-- never has to re-check that itself.
overspentNudgeFrom :: YearMonth -> [(Category, Cents)] -> PostWriteNudge
overspentNudgeFrom _ [] = NoNudge
overspentNudgeFrom ym overspent = OverspentNudge ym overspent

-- | The one place a 'PostWriteNudge' becomes @Html@ — @returnTo@\/
-- @categories@\/@budgets@ are rendering-time context the pure value
-- itself deliberately doesn't carry (see 'PostWriteNudge'): an
-- 'OverspentNudge'’s own 'coverDrawer' still needs the *whole* ledger's
-- worth of 'coverSources' to offer every "move from" choice, not just
-- the handful of categories that are actually overspent.
renderPostWriteNudge :: ReturnTarget -> [Category] -> [MonthlyBudget] -> PostWriteNudge -> View
renderPostWriteNudge _ _ _ NoNudge = mempty
renderPostWriteNudge _ _ _ (PaydayNudge ym rta) = do
  locale <- askLocale
  relaxHtmlT (paydayCtaBanner locale rta ym)
renderPostWriteNudge returnTarget categories budgets (OverspentNudge ym overspent) = do
  locale <- askLocale
  csrf <- askCsrf
  mapM_ (oneBanner locale csrf) overspent
  where
    mb = budgetFor ym budgets
    sources = coverSources categories mb.categoryMonths
    oneBanner locale csrf (cat, avail) =
      relaxHtmlT $
        div_ [class_ "banner warning", role_ "status"] $ do
          p_ (toHtml (cat.name <> " is overspent by " <> formatMoney locale (negateCents avail)))
          coverDrawer locale FullDocument csrf ym returnTarget mb.readyToAssign sources cat.id (negateCents avail)

-- * Payday Allocation CTA (Track UX Step UX-3)

-- | 'paydayCtaBanner' for @ym@'s own Ready to Assign, taken out of an
-- already-folded 'MonthlyBudget' history ('Db.Budget.loadBudgetHistory'),
-- or nothing at all once Ready to Assign isn't actually positive —
-- shared by 'Api.Transactions.createInflowHandler' (after adding a new
-- inflow) and 'Api.Import.handleCommit' (after a commit that landed at
-- least one row with inflow impact), so a fresh payday\/windfall is
-- never shown as a dead end: there's always a link straight to the one
-- place that money still needs to go.
paydayCtaIfPositive :: NumberLocale -> YearMonth -> [MonthlyBudget] -> Html ()
paydayCtaIfPositive locale ym budgets
  | rta > zeroCents = paydayCtaBanner locale rta ym
  | otherwise = mempty
  where
    rta = (budgetFor ym budgets).readyToAssign

-- | "Payday check: €X Ready to Assign — Allocate now →", linking
-- straight to @ym@'s own @\/budget@ view — see 'paydayCtaIfPositive'.
paydayCtaBanner :: NumberLocale -> Cents -> YearMonth -> Html ()
paydayCtaBanner locale rta ym =
  div_ [class_ "banner action", role_ "status"] $ do
    strong_ "Payday check: "
    toHtml (formatMoney locale rta <> " Ready to Assign — ")
    a_ [href_ ("/budget?month=" <> yearMonthToText ym)] "Allocate now →"

-- * Contextual Overspending Nudge (Track UX Step UX-4)

-- | One @div.banner.warning@ per already-overspent category in
-- @overspent@ (worst shortfall first — see 'Domain.Budget.overspentAmong'),
-- each with an inline 'coverDrawer'. @returnTo@ is threaded straight
-- into that drawer's hidden @moveReturnTo@ field (see
-- 'Api.Budget.moveMoneyHandler') so the one-click fix lands back on
-- whichever page actually showed this banner.
--
-- This banner is rendered on @\/transactions@, its quick-add dialog,
-- and @\/import@ — none of which have a @#budget-content@ element in
-- their DOM (UX4-01) — so its own 'coverDrawer' is always the plain,
-- non-HTMX form: a real browser POST, never an @hx-post@ targeting a
-- swap target that only exists on \/budget. See 'coverDrawer'’s own
-- Haddock.
overspendingNudgeBanner :: NumberLocale -> CsrfToken -> YearMonth -> ReturnTarget -> [Category] -> MonthlyBudget -> [(Category, Cents)] -> Html ()
overspendingNudgeBanner locale csrf ym returnTarget categories mb = mapM_ oneBanner
  where
    sources = coverSources categories mb.categoryMonths
    oneBanner (cat, avail) =
      div_ [class_ "banner warning", role_ "status"] $ do
        p_ (toHtml (cat.name <> " is overspent by " <> formatMoney locale (negateCents avail)))
        coverDrawer locale FullDocument csrf ym returnTarget mb.readyToAssign sources cat.id (negateCents avail)

-- | "Cover from another category" (Track UX Step UX-4): a native
-- @popover="auto"@ (MOD-4b §3.2, replacing the old collapsed
-- @\<details\>@) so it never competes with the figure it sits beside,
-- and — being a top-layer element — can never inflate the numeric
-- column it's anchored to just by opening. Opens onto a small form
-- posting straight to @POST \/budget\/move@ — pre-filled with @amt@
-- (the exact shortfall) and @targetCid@, offering every source
-- @moveFromOptions@ lists out of the page's shared 'coverSources'.
-- @returnTarget@ becomes the hidden @moveReturnTo@ field
-- ('Api.Budget.moveMoneyHandler'’s allowlisted redirect target) via
-- 'Api.View.Common.returnTargetHiddenValue' — 'Api.View.Common.ReturnBudgetPage'
-- omits it entirely for the \/budget page's own inline trigger, which
-- just wants @#budget-content@ re-rendered in place. @popoverId@ is
-- deterministic (@"cover-cat-\<targetCid\>-\<ym\>"@)
-- — @ym@ is part of it (MOD4B-01), not just @targetCid@, because a
-- single \/import commit can span several months
-- ('Api.Import.touchedCategoriesByMonth'\/'Api.Import.nudgeBannerForTouchedMonth')
-- and render one 'overspendingNudgeBanner' per touched month: were
-- two of those months to overspend the very same category, their two
-- @coverDrawer@s would otherwise share one @id@, and this button's
-- @popovertarget@ on the second month's banner would open — via
-- @getElementById@ — the *first* month's popover, submitting its
-- stale @moveMonth@\/@moveAmount@ instead of the one actually
-- clicked.
--
-- @renderTarget@ (UX4-01) is 'Api.View.Common.HtmxSwap' only for that
-- one \/budget inline trigger ('Api.View.Budget.availableCell'):
-- @#budget-content@, the only
-- @hx-target@ this form could ever swap into, exists only on \/budget
-- itself. Every other call site ('overspendingNudgeBanner', reachable
-- from \/transactions, its quick-add dialog, and \/import) instead
-- renders a plain progressive-enhancement form with no @hx-*@
-- attributes at all: a real browser POST to @\/budget\/move@ either
-- follows its @303@ redirect straight back to \/transactions (when
-- @moveReturnTo@ is that allowlisted target) or lands on a full
-- \/budget page — never an HTMX swap into a target\/page that was
-- never there.
coverDrawer :: NumberLocale -> RenderTarget -> CsrfToken -> YearMonth -> ReturnTarget -> Cents -> [(Category, Cents)] -> CategoryId -> Cents -> Html ()
coverDrawer locale renderTarget csrf ym returnTarget rta sources targetCid amt = do
  button_ [type_ "button", class_ "secondary outline btn-sm", popovertarget_ popoverId] "Cover from another category"
  div_ [id_ popoverId, popover_ "auto", class_ "cover-popover"] $
    csrfForm_ csrf formAttrs $ do
      input_ [type_ "hidden", name_ "moveToCategoryId", value_ (idKeyText targetCid)]
      input_ [type_ "hidden", name_ "moveMonth", value_ (yearMonthToText ym)]
      mapM_ (\v -> input_ [type_ "hidden", name_ "moveReturnTo", value_ v]) (returnTargetHiddenValue returnTarget)
      select_ [name_ "moveFrom"] (moveFromOptions locale rta sources targetCid)
      input_ [type_ "text", name_ "moveAmount", value_ (centsToEuroText amt)]
      button_ [type_ "submit", class_ "btn-sm"] "Move"
  where
    popoverId = "cover-cat-" <> idKeyText targetCid <> "-" <> yearMonthToText ym
    formAttrs = case renderTarget of
      HtmxSwap -> [method_ "post", action_ "/budget/move", hxPost_ "/budget/move", hxTarget_ "#budget-content", hxSwap_ "morph:outerHTML"]
      FullDocument -> [method_ "post", action_ "/budget/move"]

-- | Every active category that currently has a positive 'Domain.Budget.available'
-- balance to give up, with that balance. The same for every drawer on
-- a page, so a page builds it once and hands it to each 'coverDrawer'
-- (AUDIT-43) instead of every overspent row working it out again.
coverSources :: [Category] -> [CategoryMonth] -> [(Category, Cents)]
coverSources categories categoryMonths =
  [ (cat, avail)
  | cat <- categories
  , not (isArchivedCategory cat)
  , let avail = findWithDefaultId zeroCents cat.id availableById
  , avail > zeroCents
  ]
  where
    availableById = fromListId [(cm.categoryId, available cm) | cm <- categoryMonths]

-- | Every "move money from" choice 'coverDrawer' offers: Ready to
-- Assign itself, plus every one of 'coverSources' other than the target
-- category itself (see 'Domain.Budget.planMoveMoney', which rejects
-- that as 'Domain.Error.MoveRequiresDistinctCategories').
moveFromOptions :: NumberLocale -> Cents -> [(Category, Cents)] -> CategoryId -> Html ()
moveFromOptions locale rta sources targetCid = do
  option_ [value_ "rta"] (toHtml ("Ready to Assign (" <> formatMoney locale rta <> ")"))
  mapM_ sourceOption (filter ((/= targetCid) . (.id) . fst) sources)
  where
    sourceOption :: (Category, Cents) -> Html ()
    sourceOption (cat, avail) =
      option_
        [value_ ("category:" <> idKeyText cat.id)]
        (toHtml (cat.name <> " (" <> formatMoney locale avail <> " available)"))

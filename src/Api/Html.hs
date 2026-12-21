-- | Shared page layout and small HTMX/Alpine attribute helpers.
--
-- Server-rendered semantic HTML: Pico CSS for styling, HTMX for
-- interactivity, Alpine.js for ephemeral local UI state, served from
-- @\/static\/*@ (DECISIONS.md §12, ARCHITECTURE.md "Static assets").
-- @app.min.js@\/@app.min.css@ are MOD-4b's own committed esbuild\/
-- lightningcss build output (source: @frontend\/ts\/**@\/@frontend\/css\/**@,
-- built via @npm run build@ — see @test\/Api\/AssetsSpec.hs@'s
-- Node-free staleness gate) — @stack build@\/@stack test@ themselves
-- still need zero Node at build or test time.
module Api.Html
  ( page
  , pageShell
  , pageOrFragment
  , csrfForm_
  , hxPostForm_
  , errorBanner
  , successBanner
  , hxPost_
  , hxGet_
  , hxTarget_
  , hxSwap_
  , hxSwapOob_
  , hxConfirm_
  , hxTrigger_
  , hxExt_
  , xData_
  , xShow_
  , xText_
  , xOn_
  , xRef_
  , xModel_
  , ariaLabel_
  , ariaLabelledby_
  , ariaCurrent_
  , ariaPressed_
  , inputmode_
  , dataQuickAddUrl_
  , dataCloseDialog_
  , popovertarget_
  , popover_
  ) where

import Data.Text (Text)
import Lucid
import Lucid.Base (makeAttribute)

import Api.Assets (AssetManifest, assetUrl)
import Api.Middleware (CsrfToken (CsrfToken))
import Domain.Settings
  ( ThemeMode (ThemeDark, ThemeLight, ThemeSystem)
  , UserSettings (..)
  , accentPaletteToText
  , uiDensityToText
  )

-- | Every page's full HTML shell, with an empty Accounts Strip slot —
-- see 'pageShell'.
page :: AssetManifest -> CsrfToken -> UserSettings -> Text -> Html () -> Html ()
page manifest csrf settings title = pageShell manifest csrf settings title mempty

-- | 'Api.Html.page', generalized with an extra slot between the header\/nav and
-- @\<main\>@ for the persistent Accounts Strip (Track UX Step UX-2,
-- @docs\/phases\/phase-02-hardening-and-forecasting.md@ lines 269-332);
-- 'Api.Html.page' itself just calls this with an empty slot. The strip's own
-- rendering ('Api.View.Common.accountsStripAside') lives outside this
-- module, not because it couldn't be inlined here, but because its
-- inline reconcile drawer reuses 'Api.View.Common.reconcileForm' —
-- and that already depends on this module for 'csrfForm_'\/the @hx*@
-- helpers, so this module calling back into 'Api.View.Common' would be
-- an import cycle. 'Api.View.Common.pageWithStrip'\/'Api.View.Common.pageOrFragmentWithStrip'
-- are what actually fill this slot in for every page that renders the
-- strip.
pageShell :: AssetManifest -> CsrfToken -> UserSettings -> Text -> Html () -> Html () -> Html ()
pageShell manifest (CsrfToken tok) settings title stripHtml content = doctype_ <> html_ htmlAttrs (do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    -- Lets the browser set the root canvas and native scrollbars/date
    -- pickers to dark or light mode before stylesheets finish loading.
    meta_ [name_ "color-scheme", content_ "light dark"]
    -- Disables HTMX's own boot-time inline <style> injection
    -- (AUDIT-07): a strict `style-src @self@` CSP (Track B) would
    -- otherwise block it. The indicator styles it would have added live
    -- in /static/app.min.css instead.
    --
    -- responseHandling (Track 9 Step API-1): HTMX's own default table
    -- treats any non-2xx/3xx response as an error and refuses to swap
    -- it in — a 422 from 'Api.Response.PageResponse'’s own UVerb
    -- mutation routes carries the exact same already-rendered
    -- fragment/banner a 200 would, so it must still swap, the same way
    -- a 200 or a 3xx does.
    meta_
      [ name_ "htmx-config"
      , content_
          "{\"includeIndicatorStyles\":false,\"responseHandling\":[{\"code\":\"204\",\"swap\":false},{\"code\":\"[23]..\",\"swap\":true},{\"code\":\"422\",\"swap\":true},{\"code\":\"[45]..\",\"swap\":false,\"error\":true}]}"
      ]
    -- Read by frontend/ts/main.ts's htmx:configRequest listener and
    -- sent back as the X-CSRF-Token header on every HTMX request
    -- (Track B §2.4).
    meta_ [name_ "csrf-token", content_ tok]
    title_ (toHtml title)
    link_
      [ rel_ "icon"
      , type_ "image/svg+xml"
      , href_ "data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 100 100'><text y='.9em' font-size='90'>🦌</text></svg>"
      ]
    link_ [rel_ "stylesheet", href_ (asset "/static/pico.min.css")]
    link_ [rel_ "stylesheet", href_ (asset "/static/app.min.css")]
    script_ [defer_ "", src_ (asset "/static/htmx.min.js")] ("" :: Text)
    -- frontend/ts/main.ts registers Alpine.data components via an
    -- 'alpine:init' listener — it must execute, and so register that
    -- listener, *before* alpine-csp.min.js runs (which dispatches
    -- 'alpine:init' and scans the DOM as soon as it loads). Deferred
    -- scripts run in document order, so this ordering — not
    -- load-completion order — is what guarantees that.
    script_ [defer_ "", src_ (asset "/static/app.min.js")] ("" :: Text)
    -- The official, pinned "morph" HTMX extension (MOD-4a, Idiomorph
    -- 0.8.0 — vendored, zero eval/new Function on the code path this
    -- app's own hx-swap="morph:outerHTML" usage ever reaches; its one
    -- `Function(...)` branch, in the upstream build as shipped, only
    -- fires for a per-element morph *config object* syntax this app
    -- never uses). Loaded right after htmx.min.js and registered via
    -- hx-ext="morph" on <body> below, so every @morph:outerHTML@ swap
    -- (replacing a plain @outerHTML@ one) patches the DOM in place
    -- instead of replacing it wholesale — preserving focus/scroll/
    -- Alpine component state across an HTMX swap.
    script_ [defer_ "", src_ (asset "/static/idiomorph-ext.min.js")] ("" :: Text)
    script_ [defer_ "", src_ (asset "/static/alpine-csp.min.js")] ("" :: Text)
  body_ [hxExt_ "morph"] $ do
    -- Consolidated, single <nav> (Track UX Step UX-2): a fragment-vs-
    -- page test tells the two apart by this element's absence, so there
    -- must only ever be exactly one of these per page, here and nowhere
    -- else — the Accounts Strip right below is deliberately an <aside>.
    header_ [class_ "container"] $
      nav_ $ do
        ul_ (li_ (strong_ "Bucktracker"))
        ul_ $ do
          li_ (topNavLink title "Budget" "/budget")
          li_ (topNavLink title "Transactions" "/transactions")
          li_ (topNavLink title "Reports" "/reports")
          li_ (topNavLink title "Forecast" "/forecast")
          li_ (navMoreMenu title)
          li_ commandPaletteButton
          li_ globalAddTxButton
    stripHtml
    main_ [class_ "container"] content
    globalTxDialog
    commandPaletteDialog)
  where
    asset = assetUrl manifest
    -- @data-theme@ only for 'ThemeLight'\/'ThemeDark' — 'ThemeSystem'
    -- omits it entirely, so Pico CSS v2's own @light-dark()@ support
    -- keeps following @prefers-color-scheme@ (§2.2).
    htmlAttrs =
      [ lang_ "en"
      , dataAccent_ (accentPaletteToText settings.accentPalette)
      , dataDensity_ (uiDensityToText settings.uiDensity)
      ]
        ++ case settings.themeMode of
          ThemeSystem -> []
          ThemeLight -> [dataTheme_ "light"]
          ThemeDark -> [dataTheme_ "dark"]

-- | One top-level nav link, marked @aria-current="page"@ when @title@
-- (the page currently being rendered, see 'pageShell') is this link's
-- own — both the WCAG-recommended way to tell the active page apart
-- and the hook @static/app.min.css@'s @header nav a[aria-current="page"]@
-- rule styles.
topNavLink :: Text -> Text -> Text -> Html ()
topNavLink currentTitle label href
  | currentTitle == label = a_ [href_ href, ariaCurrent_ "page"] (toHtml label)
  | otherwise = a_ [href_ href] (toHtml label)

-- | The @Tools@ disclosure menu folding the less-frequent pages
-- (Recurring\/Import\/Export\/Accounts & Backups) out of the top-level nav —
-- a plain, semantic @\<details\>@\/@\<summary\>@, no JS needed to open
-- or close it. Pico CSS v2's own @.dropdown@ class (alongside
-- @.nav-more@) is what makes it float as a proper dropdown menu
-- instead of expanding inline inside @\<nav\>@ and pushing everything
-- after it sideways. @nav-more-active@ marks the whole menu active
-- (same visual treatment as 'topNavLink'\'s own @aria-current="page"@)
-- whenever @title@ is one of its three pages — otherwise, collapsed,
-- there'd be no @\<a aria-current="page"\>@ visible at all to show
-- "Tools" is where the current page actually lives.
navMoreMenu :: Text -> Html ()
navMoreMenu title =
  details_ [class_ dropdownClasses] $ do
    summary_ "Tools"
    ul_ $ do
      li_ (toolsNavLink title "Recurring" "/recurring" "Recurring")
      li_ (toolsNavLink title "Import" "/import" "Import")
      li_ (toolsNavLink title "Export" "/export" "Export")
      li_ (toolsNavLink title "Accounts" "/accounts" "Accounts & Backups")
      li_ (toolsNavLink title "Settings" "/settings" "Settings")
  where
    dropdownClasses
      | title `elem` toolsTitles = "dropdown nav-more nav-more-active"
      | otherwise = "dropdown nav-more"

-- | Like 'topNavLink', but the link's own visible @label@ can differ
-- from @matchTitle@ (the page's title the way 'pageShell' is actually
-- called with it) — @\/accounts@ renders as @"Accounts & Backups"@
-- here, even though its own page title is just @"Accounts"@.
toolsNavLink :: Text -> Text -> Text -> Text -> Html ()
toolsNavLink currentTitle matchTitle href label
  | currentTitle == matchTitle = a_ [href_ href, ariaCurrent_ "page"] (toHtml label)
  | otherwise = a_ [href_ href] (toHtml label)

toolsTitles :: [Text]
toolsTitles = ["Recurring", "Import", "Export", "Accounts", "Settings"]

-- | Opens 'globalTxDialog' via @static\/app.js@, which reads this
-- button's own @data-quick-add-url@ rather than a hardcoded path.
globalAddTxButton :: Html ()
globalAddTxButton =
  button_
    [type_ "button", id_ "global-add-tx-btn", class_ "nav-add-tx", dataQuickAddUrl_ "/transactions/quick-add"]
    ("+ Transaction " <> kbd_ "n")

-- | Empty on every page load — @static\/app.js@ fills @#global-tx-body@
-- via @htmx.ajax(@GET@, ..., '#global-tx-body')@ when
-- 'globalAddTxButton' is clicked (@GET \/transactions\/quick-add@, see
-- 'Api.Transactions.quickAddHandler'); @static\/app.js@'s own
-- @htmx:afterSwap@ listener then calls @dialog.showModal()@ once that
-- content has actually landed (MOD-4a — calling it immediately on
-- click raced the still-in-flight GET and flashed an empty dialog).
-- A native @\<dialog\>@, not an Alpine component: @showModal()@ and
-- @Escape@-to-close are both already handled by the browser itself, so
-- there's no focus trap to get wrong by hand. @closedby="any"@
-- (MOD-4a) adds native backdrop-click-to-close on browsers that
-- support it; @static\/app.js@ also carries its own click-listener
-- fallback for ones that don't. The @\<header\>@ and
-- @#global-tx-body@ live inside one @\<article\>@ (@dialog > article@)
-- — Pico CSS v2's own modal card selector, without which @\<dialog\>@
-- renders as a bare, unstyled box instead of a centered card with a
-- backdrop.
globalTxDialog :: Html ()
globalTxDialog =
  termWith
    "dialog"
    [id_ "global-tx-dialog", class_ "quick-tx-dialog", ariaLabelledby_ "quick-tx-title", makeAttribute "closedby" "any"]
    $ article_ $ do
      header_ $ do
        strong_ [id_ "quick-tx-title"] "New Transaction"
        button_
          [type_ "button", class_ "close-dialog", dataCloseDialog_ "global-tx-dialog", ariaLabel_ "Close"]
          "✕"
      div_ [id_ "global-tx-body"] mempty

-- | The ⌘K\/Ctrl+K command palette's own nav trigger (MOD-4b §3.3,
-- @frontend\/ts\/command-palette.ts@): a subtle, always-present way in
-- besides the keyboard shortcut itself, for anyone who didn't already
-- know it exists.
commandPaletteButton :: Html ()
commandPaletteButton =
  button_
    [type_ "button", id_ "cmd-palette-btn", class_ "secondary outline btn-sm", ariaLabel_ "Search or open command palette"]
    ("Search " <> kbd_ "⌘K")

-- | Empty results list, filled in and filtered live by
-- @frontend\/ts\/command-palette.ts@ — never server-rendered, since
-- its own index (routes, this page's Accounts Strip entries, which
-- quick-action buttons/forms happen to exist on this exact page) is
-- read straight back out of the DOM\/this page's own request context
-- at open time, not something worth a server round-trip to assemble.
-- Same @dialog > article@ shape as 'globalTxDialog' (and the same
-- @closedby="any"@ \/ JS backdrop-click fallback reasoning), so Pico
-- styles it as a centered modal card too.
commandPaletteDialog :: Html ()
commandPaletteDialog =
  termWith
    "dialog"
    [id_ "cmd-palette", class_ "cmd-palette", ariaLabelledby_ "cmd-palette-title", makeAttribute "closedby" "any"]
    $ article_ $ do
      header_ $ do
        strong_ [id_ "cmd-palette-title"] "Jump to..."
        input_
          [ type_ "search"
          , id_ "cmd-palette-input"
          , placeholder_ "Jump to page, account, or action..."
          , autocomplete_ "off"
          ]
      ul_ [id_ "cmd-palette-results", role_ "listbox"] mempty

-- | Wraps @content@ in 'Api.Html.page' unless this came from an HTMX request
-- (the @HX-Request: true@ header; Servant hands this back as
-- 'Nothing' when the header is absent). A plain browser POST — HTMX
-- failed to load, is blocked, or JS is off — still gets a real,
-- styled page back instead of a bare, unstyled fragment; a genuine
-- HTMX request gets just the fragment it's about to swap in. This is
-- the one place that decides fragment vs. full page, so handlers never
-- have to duplicate that branch (and can't accidentally always return
-- a full page into an @hx-swap="morph:outerHTML"@ target, which is
-- what happened before — see ARCHITECTURE.md "Request lifecycle").
pageOrFragment :: AssetManifest -> CsrfToken -> UserSettings -> Maybe Text -> Text -> Html () -> Html ()
pageOrFragment _        _    _        (Just "true") _     content = content
pageOrFragment manifest csrf settings _             title content = page manifest csrf settings title content

-- | Every mutating @POST \<form\>@ in Bucktracker goes through
-- 'csrfForm_' rather than bare 'Lucid.form_' so non-JS
-- progressive-enhancement submissions carry @_csrf@ automatically
-- (Track B §2.4) — the HTMX path instead relies on @static/app.min.js@'s
-- @htmx:configRequest@ listener sending @X-CSRF-Token@.
csrfForm_ :: CsrfToken -> [Attribute] -> Html () -> Html ()
csrfForm_ (CsrfToken tok) attrs inner =
  form_ attrs $ do
    input_ [type_ "hidden", name_ "_csrf", value_ tok]
    inner

-- | Theme-aware, non-color-reliant error alert (WCAG 1.4.1 / 1.4.3):
-- Pico's calibrated @--pico-del-color@ token plus a structural border
-- and an "Error: " text prefix, rather than a hardcoded red that fails
-- contrast on Pico's dark background and relies on color alone.
errorBanner :: Maybe Text -> Html ()
errorBanner Nothing = mempty
errorBanner (Just msg) =
  p_ [class_ "banner error", role_ "alert"] $ do
    strong_ "Error: "
    toHtml msg

-- | Positive confirmation (e.g. "account reconciled") — same shape as
-- 'Api.Html.errorBanner', styled differently so the two are never confused at a
-- glance.
successBanner :: Maybe Text -> Html ()
successBanner Nothing = mempty
successBanner (Just msg) =
  p_ [class_ "banner success", role_ "status"] $ do
    strong_ "OK: "
    toHtml msg

-- | 'csrfForm_' wrapping the one attribute set almost every mutating
-- form on this site repeats verbatim (Wave MOD-3): the same @path@
-- for both the plain-browser POST (@method_ "post", action_ path@,
-- the progressive-enhancement fallback) and the HTMX one
-- (@hx-post@\/@hx-target@\/@hx-swap="morph:outerHTML"@, MOD-4a's
-- Idiomorph-backed swap, replacing the old plain @"outerHTML"@) —
-- covers every mutating form whose non-JS and HTMX submissions land
-- at the same path and swap the same target; a form with its own
-- distinct fallback\/HTMX behavior (e.g. 'Api.View.Nudge.coverDrawer',
-- which sometimes renders with no @hx-*@ attributes at all) still
-- builds its own attribute list directly.
hxPostForm_ :: CsrfToken -> Text -> Text -> Html () -> Html ()
hxPostForm_ csrf path target =
  csrfForm_ csrf [method_ "post", action_ path, hxPost_ path, hxTarget_ target, hxSwap_ "morph:outerHTML"]

hxPost_ :: Text -> Attribute
hxPost_ = makeAttribute "hx-post"

hxGet_ :: Text -> Attribute
hxGet_ = makeAttribute "hx-get"

hxTarget_ :: Text -> Attribute
hxTarget_ = makeAttribute "hx-target"

hxSwap_ :: Text -> Attribute
hxSwap_ = makeAttribute "hx-swap"

-- | @hx-ext="morph"@ on @\<body\>@ (MOD-4a) — registers the vendored
-- Idiomorph @morph@ extension ('pageShell'’s own
-- @idiomorph-ext.min.js@ @\<script\>@) for every @hx-swap="morph:*"@
-- in the page, instead of each one needing its own @hx-ext@.
hxExt_ :: Text -> Attribute
hxExt_ = makeAttribute "hx-ext"

-- | @hx-swap-oob="morph:outerHTML"@ on an element elsewhere in a
-- response body (Track UX Step UX-2): HTMX swaps it into the matching
-- @id@ in the live DOM in addition to, and independent of, whatever
-- the request's own @hx-target@ swaps in — how a mutation on
-- @\/accounts\/*@\/@\/transactions\/*@\/@\/import\/commit@ keeps the
-- persistent Accounts Strip (@#accounts-strip@) in sync without that
-- strip ever being the thing the triggering form itself targets.
hxSwapOob_ :: Text -> Attribute
hxSwapOob_ = makeAttribute "hx-swap-oob"

hxConfirm_ :: Text -> Attribute
hxConfirm_ = makeAttribute "hx-confirm"

hxTrigger_ :: Text -> Attribute
hxTrigger_ = makeAttribute "hx-trigger"

-- | Alpine.js attribute helpers. Strictly for ephemeral local UI state
-- — never persistent data, never floating-point currency math
-- (DECISIONS.md §12). Shared by every Alpine component in 'Api.Accounts',
-- 'Api.Budget' and 'Api.Transactions' so they all reach for the same
-- names instead of each reinventing its own 'makeAttribute' calls.
xData_ :: Text -> Attribute
xData_ = makeAttribute "x-data"

xShow_ :: Text -> Attribute
xShow_ = makeAttribute "x-show"

xText_ :: Text -> Attribute
xText_ = makeAttribute "x-text"

-- | @x-on:\<event\>="..."@, e.g. @xOn_ "click" "open = true"@. Modifiers
-- go in the event name itself, e.g. @xOn_ "keydown.escape" "cancel"@.
xOn_ :: Text -> Text -> Attribute
xOn_ event = makeAttribute ("x-on:" <> event)

xRef_ :: Text -> Attribute
xRef_ = makeAttribute "x-ref"

xModel_ :: Text -> Attribute
xModel_ = makeAttribute "x-model"

-- | @aria-label@ — not a Lucid built-in attribute helper.
ariaLabel_ :: Text -> Attribute
ariaLabel_ = makeAttribute "aria-label"

-- | @aria-labelledby@ — not a Lucid built-in attribute helper.
ariaLabelledby_ :: Text -> Attribute
ariaLabelledby_ = makeAttribute "aria-labelledby"

-- | @aria-current="page"@ on the active top-level\/@Tools@ nav link
-- (see 'topNavLink'\/'toolsNavLink') — not a Lucid built-in attribute
-- helper.
ariaCurrent_ :: Text -> Attribute
ariaCurrent_ = makeAttribute "aria-current"

-- | @aria-pressed="true"\/"false"@ on a toggle button rendered as
-- @\<a role="button"\>@ (see 'Api.View.Reports.reportsNav'’s opening-
-- balance toggle) — not a Lucid built-in attribute helper.
ariaPressed_ :: Text -> Attribute
ariaPressed_ = makeAttribute "aria-pressed"

-- | @inputmode="decimal"@ — not a Lucid built-in attribute helper.
-- Paired with @type_ "text"@ (MOD-3), never @type_ "number"@, on every
-- euro-amount input: a native @type="number"@ rejects the comma a
-- Dutch keyboard layout types a decimal separator with, while
-- @type="text" inputmode="decimal"@ still gets the numeric-only mobile
-- keypad without that rejection.
inputmode_ :: Text -> Attribute
inputmode_ = makeAttribute "inputmode"

-- | @data-quick-add-url@ on 'globalAddTxButton' — read by
-- @static\/app.js@ instead of hardcoding @\/transactions\/quick-add@
-- there (DECISIONS.md §12: never a dynamically interpolated inline
-- handler, always a @data-*@ attribute the script reads itself).
dataQuickAddUrl_ :: Text -> Attribute
dataQuickAddUrl_ = makeAttribute "data-quick-add-url"

-- | @data-close-dialog="<dialog id>"@ on a @\<button\>@ inside any
-- @\<dialog\>@ — read by @frontend\/ts\/shortcuts.ts@'s one delegated
-- click listener to close that exact dialog, instead of each dialog
-- needing its own inline handler.
dataCloseDialog_ :: Text -> Attribute
dataCloseDialog_ = makeAttribute "data-close-dialog"

-- | @data-theme="light"\/"dark"@ on @\<html\>@ (Track Settings SET-1
-- §2.2) — Pico CSS v2's own, built-in dark-mode hook; 'pageShell' only
-- ever emits this for 'Domain.Settings.ThemeLight'\/'ThemeDark',
-- never 'Domain.Settings.ThemeSystem'.
dataTheme_ :: Text -> Attribute
dataTheme_ = makeAttribute "data-theme"

-- | @data-accent="..."@ on @\<html\>@ — matched by one
-- @[data-accent="..."]@ rule per 'Domain.Settings.AccentPalette' in
-- @frontend\/css\/themes.css@.
dataAccent_ :: Text -> Attribute
dataAccent_ = makeAttribute "data-accent"

-- | @data-density="comfortable"\/"compact"@ on @\<html\>@ — matched by
-- @frontend\/css\/themes.css@'s own @[data-density="compact"]@ rule.
dataDensity_ :: Text -> Attribute
dataDensity_ = makeAttribute "data-density"

-- | @popovertarget="<id>"@ on a @\<button\>@ (MOD-4b §3.2) — pairs
-- with a @\<div popover="auto" id="<id>"\>@ elsewhere on the page
-- ('popover_'): clicking the button natively toggles that div's
-- top-layer visibility, with light-dismiss\/@Escape@ both handled by
-- the browser itself, zero JS required either way.
popovertarget_ :: Text -> Attribute
popovertarget_ = makeAttribute "popovertarget"

-- | @popover="auto"@ on the element a 'popovertarget_' button opens —
-- see that function's own comment.
popover_ :: Text -> Attribute
popover_ = makeAttribute "popover"

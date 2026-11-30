-- | Shared page layout and small HTMX/Alpine attribute helpers.
--
-- Server-rendered semantic HTML: Pico CSS for styling, HTMX for
-- interactivity, Alpine.js for ephemeral local UI state — all vendored,
-- pinned, zero build step, served from @\/static\/*@ (DECISIONS.md §12,
-- ARCHITECTURE.md "Static assets"). No npm/JS build step anywhere.
module Api.Html
  ( page
  , pageOrFragment
  , csrfForm_
  , errorBanner
  , successBanner
  , hxPost_
  , hxGet_
  , hxTarget_
  , hxSwap_
  , hxConfirm_
  , hxTrigger_
  , xData_
  , xShow_
  , xText_
  , xOn_
  , xRef_
  , xModel_
  , ariaLabel_
  ) where

import Data.Text (Text)
import Lucid
import Lucid.Base (makeAttribute)

import Api.Middleware (CsrfToken (CsrfToken))

page :: CsrfToken -> Text -> Html () -> Html ()
page (CsrfToken tok) title content = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    -- Lets the browser set the root canvas and native scrollbars/date
    -- pickers to dark or light mode before stylesheets finish loading.
    meta_ [name_ "color-scheme", content_ "light dark"]
    -- Disables HTMX's own boot-time inline <style> injection
    -- (AUDIT-07): a strict `style-src 'self'` CSP (Track B) would
    -- otherwise block it. The indicator styles it would have added live
    -- in /static/app.css instead.
    meta_ [name_ "htmx-config", content_ "{\"includeIndicatorStyles\":false}"]
    -- Read by static/app.js's htmx:configRequest listener and sent back
    -- as the X-CSRF-Token header on every HTMX request (Track B §2.4).
    meta_ [name_ "csrf-token", content_ tok]
    title_ (toHtml title)
    link_ [rel_ "stylesheet", href_ "/static/pico.min.css"]
    link_ [rel_ "stylesheet", href_ "/static/app.css"]
    script_ [defer_ "", src_ "/static/htmx.min.js"] ("" :: Text)
    -- app.js registers Alpine.data components via an 'alpine:init'
    -- listener — it must execute, and so register that listener,
    -- *before* alpine-csp.min.js runs (which dispatches 'alpine:init'
    -- and scans the DOM as soon as it loads). Deferred scripts run in
    -- document order, so this ordering — not load-completion order —
    -- is what guarantees that.
    script_ [defer_ "", src_ "/static/app.js"] ("" :: Text)
    script_ [defer_ "", src_ "/static/alpine-csp.min.js"] ("" :: Text)
  body_ $ do
    header_ [class_ "container"] $
      nav_ $ do
        ul_ (li_ (strong_ "Bucktracker"))
        ul_ $ do
          li_ (a_ [href_ "/budget"] "Budget")
          li_ (a_ [href_ "/recurring"] "Recurring")
          li_ (a_ [href_ "/reports"] "Reports")
          li_ (a_ [href_ "/accounts"] "Accounts")
          li_ (a_ [href_ "/categories"] "Categories")
          li_ (a_ [href_ "/transactions"] "Transactions")
          li_ (a_ [href_ "/import"] "Import")
    main_ [class_ "container"] content

-- | Wraps @content@ in 'page' unless this came from an HTMX request
-- (the @HX-Request: true@ header; Servant hands this back as
-- 'Nothing' when the header is absent). A plain browser POST — HTMX
-- failed to load, is blocked, or JS is off — still gets a real,
-- styled page back instead of a bare, unstyled fragment; a genuine
-- HTMX request gets just the fragment it's about to swap in. This is
-- the one place that decides fragment vs. full page, so handlers never
-- have to duplicate that branch (and can't accidentally always return
-- a full page into an @hx-swap="outerHTML"@ target, which is what
-- happened before — see ARCHITECTURE.md "Request lifecycle").
pageOrFragment :: CsrfToken -> Maybe Text -> Text -> Html () -> Html ()
pageOrFragment _    (Just "true") _     content = content
pageOrFragment csrf _             title content = page csrf title content

-- | Every mutating @POST \<form\>@ in Bucktracker goes through
-- 'csrfForm_' rather than bare 'Lucid.form_' so non-JS
-- progressive-enhancement submissions carry @_csrf@ automatically
-- (Track B §2.4) — the HTMX path instead relies on @static/app.js@'s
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
-- 'errorBanner', styled differently so the two are never confused at a
-- glance.
successBanner :: Maybe Text -> Html ()
successBanner Nothing = mempty
successBanner (Just msg) =
  p_ [class_ "banner success", role_ "status"] $ do
    strong_ "OK: "
    toHtml msg

hxPost_ :: Text -> Attribute
hxPost_ = makeAttribute "hx-post"

hxGet_ :: Text -> Attribute
hxGet_ = makeAttribute "hx-get"

hxTarget_ :: Text -> Attribute
hxTarget_ = makeAttribute "hx-target"

hxSwap_ :: Text -> Attribute
hxSwap_ = makeAttribute "hx-swap"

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

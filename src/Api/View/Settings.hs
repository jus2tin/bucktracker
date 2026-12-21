-- | Lucid rendering for @\/settings@ (AUDIT-28): the one form posting
-- every presentation\/locale\/default-rollover-policy choice back to
-- @POST \/settings@ in a single submission, plus (Track 9 Step API-2)
-- the @\/settings\/tokens@ API-token management section.
module Api.View.Settings
  ( SettingsPageView (..)
  , OneTimeSecret (..)
  , settingsContent
  ) where

import Data.List (sortOn)
import Data.Ord (Down (Down))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Lucid
import Lucid.Base (makeAttribute, relaxHtmlT)

import Api.Html (ariaLabel_, csrfForm_, errorBanner, inputmode_, successBanner)
import Api.Middleware (CsrfToken)
import Api.View.Common (View, askCsrf, askSettings)
import Domain.ApiToken (ApiToken, TokenScope (..), isRevoked, scopesToText)
import Domain.Codec (TextEnum (textEnumToText))
import Domain.Id (IdKey (idKeyInt64))
import Domain.Money (centsToEuroText)
import Domain.Types (cents)
import Domain.Webhook (Webhook, WebhookEventType, webhookEventTypesToText)
import Domain.Settings
  ( AccentPalette
  , DefaultLanding
  , NumberLocale
  , OverspendPolicy (CarryCategoryDebt, StrictRtaReset)
  , SurplusPolicy (CapCarryAt, KeepInCategory, SweepToRta)
  , ThemeMode
  , UiDensity
  , UserSettings (..)
  , accentPaletteToText
  , defaultLandingToText
  , formatMoney
  , numberLocaleToText
  , overspendPolicyToText
  , surplusPolicyTag
  , themeModeToText
  , uiDensityToText
  )

-- | A freshly-minted @bt_pat_...@ token secret or webhook secret
-- (AUDIT-46, replacing a positional @Maybe Text@): the hand-written
-- 'Show' instance prints @"\<redacted\>"@ so one can never end up in a
-- stray log line or test failure message carrying the real secret —
-- see @tokensSection@\/@webhooksSection@, the only places this ever
-- gets unwrapped back to 'Text' for rendering, right after the one
-- request that minted it (§3.1's "shown exactly once" rule).
newtype OneTimeSecret = OneTimeSecret Text

instance Show OneTimeSecret where
  show _ = "<redacted>"

-- | Every argument 'settingsContent' needs, bundled so its own 8
-- positional parameters (4 of them bare @Maybe Text@) can no longer be
-- passed in the wrong order by mistake (AUDIT-46) — see
-- 'Api.Settings.renderFragment', the one place this gets built.
data SettingsPageView = SettingsPageView
  { err :: Maybe Text
  , successMsg :: Maybe Text
  , tokens :: [ApiToken]
  , newRawToken :: Maybe OneTimeSecret
  , webhooks :: [Webhook]
  , newWebhookSecret :: Maybe OneTimeSecret
  }

-- | The page\/fragment body for @\/settings@ — see 'Api.Settings.renderFragment'.
-- @tokens@\/@newRawToken@ are Track 9 Step API-2's own addition: every
-- currently-issued 'Domain.ApiToken.ApiToken' (never the raw secret —
-- that's never stored, see 'Domain.ApiToken.hashToken'), and, only on
-- the response immediately after a successful @POST \/settings\/tokens@,
-- the one raw @bt_pat_...@ secret this request's own token was just
-- issued with (§3.1's "shown exactly once" rule — no page render ever
-- shows a previously created token's secret again).
settingsContent :: SettingsPageView -> View
settingsContent view = do
  csrf <- askCsrf
  settings <- askSettings
  relaxHtmlT $
    div_ [id_ "settings-content"] $ do
      errorBanner view.err
      successBanner view.successMsg
      h1_ "Settings"
      -- SET1-03: a plain full-page POST, deliberately *not* an HTMX
      -- fragment swap (unlike every other mutating form on this page) —
      -- <html> itself (which carries data-theme/data-accent/data-density,
      -- see 'Api.Html.pageShell') sits outside #settings-content, so a
      -- fragment-only swap would leave the page showing the old
      -- theme/accent/density until a manual reload. A real full navigation
      -- re-renders the whole document, <html> attributes included.
      div_ [class_ "form-card"] $
        csrfForm_
          csrf
          [method_ "post", action_ "/settings"]
          $ do
            fieldset_ [class_ "form-section"] $ do
              legend_ "Appearance"
              segmentedRadioField "theme" "Theme" themeModeToText themeModeLabel settings.themeMode
              accentPillsField settings.accentPalette
              segmentedRadioField "density" "Table density" uiDensityToText uiDensityLabel settings.uiDensity
            fieldset_ [class_ "form-section"] $ do
              legend_ "Locale"
              localePillsField settings.numberLocale
            fieldset_ [class_ "form-section"] $ do
              legend_ "Navigation"
              segmentedRadioField "landing" "Default landing page" defaultLandingToText defaultLandingLabel settings.defaultLanding
            fieldset_ [class_ "form-section"] $ do
              legend_ "Rollover defaults (applied starting Step SET-2)"
              segmentedRadioField "overspendPolicy" "When a category goes negative" overspendPolicyToText overspendPolicyLabel settings.defaultOverspendPolicy
              surplusPolicyFields settings.defaultSurplusPolicy
            button_ [type_ "submit"] "Save settings"
      tokensSection csrf view.tokens view.newRawToken
      webhooksSection csrf view.webhooks view.newWebhookSecret
      dangerZone csrf

-- | Track 9 Step API-2's @\/settings\/tokens@ section (@docs\/phases\/track-api-json-plugins-spec.md@
-- §3.1): the one place a @bt_pat_...@ personal access token for the
-- @\/api\/v1\/*@ plugin surface is created, listed and revoked. The
-- freshly-minted raw secret (@newRawToken@) renders above the create
-- form, once, right after this very request's own @POST@ — reloading
-- the page afterward never shows it again, since nothing but its hash
-- was ever stored (see 'Domain.ApiToken.hashToken').
tokensSection :: CsrfToken -> [ApiToken] -> Maybe OneTimeSecret -> Html ()
tokensSection csrf tokens newRawToken =
  section_ [id_ "api-tokens"] $ do
    h2_ "API Tokens"
    p_ "Personal access tokens for the plugin API (/api/v1/*) — each is scoped to only the operations it was issued for."
    maybe mempty (\(OneTimeSecret raw) -> newTokenBanner raw) newRawToken
    if null tokens
      then p_ "No tokens yet."
      else table_ $ do
        thead_ (tr_ (mapM_ th_cell ["Name", "Scopes", "Created", "Last used", "Status", ""]))
        tbody_ (mapM_ tokenRow (sortOn (Down . idKeyInt64 . (.id)) tokens))
    csrfForm_ csrf [method_ "post", action_ "/settings/tokens"] $ do
      label_ $ do
        "Name "
        input_ [type_ "text", name_ "tokenName", autocomplete_ "off", required_ ""]
      fieldset_ $ do
        legend_ "Scopes"
        mapM_ scopeCheckbox [minBound .. maxBound]
      button_ [type_ "submit"] "Create token"
  where
    th_cell :: Text -> Html ()
    th_cell lbl = th_ (toHtml lbl)

    newTokenBanner :: Text -> Html ()
    newTokenBanner raw =
      p_ [class_ "banner success", role_ "status"] $ do
        strong_ "Token created — copy it now, it will not be shown again: "
        code_ (toHtml raw)

    scopeCheckbox :: TokenScope -> Html ()
    scopeCheckbox scope =
      label_ $ do
        input_ [type_ "checkbox", name_ "scopes", value_ (textEnumToText scope)]
        toHtml (" " <> textEnumToText scope)

    tokenRow :: ApiToken -> Html ()
    tokenRow tok =
      tr_ $ do
        td_ (toHtml tok.name)
        td_ (toHtml (scopesToText tok.scopes))
        td_ (toHtml (formatTimestamp tok.createdAt))
        td_ (toHtml (maybe "never" formatTimestamp tok.lastUsedAt))
        td_ [dataTokenStatus_ (if isRevoked tok then "revoked" else "active")] (if isRevoked tok then "revoked" else "active")
        td_ $
          if isRevoked tok
            then mempty
            else
              csrfForm_
                csrf
                [method_ "post", action_ (tokenRevokeUrl tok), class_ "inline-form"]
                (button_ [type_ "submit"] "Revoke")

    tokenRevokeUrl :: ApiToken -> Text
    tokenRevokeUrl tok = "/settings/tokens/" <> Text.pack (show (idKeyInt64 tok.id)) <> "/revoke"

    formatTimestamp :: UTCTime -> Text
    formatTimestamp = Text.pack . take 19 . show

-- | AUDIT-46 item 4: a semantic hook for 'test/Api/SecuritySpec.hs' to
-- assert against directly, instead of the loose @bodyContains "active"@
-- it used before — "active" is also a plain English word that can
-- appear anywhere else on the page by coincidence.
dataTokenStatus_ :: Text -> Attribute
dataTokenStatus_ = makeAttribute "data-token-status"

-- | Same AUDIT-46 item 4 rationale as 'dataTokenStatus_', for
-- @\/settings\/webhooks@'s own @"enabled"@\/@"disabled"@ cell.
dataWebhookStatus_ :: Text -> Attribute
dataWebhookStatus_ = makeAttribute "data-webhook-status"

-- | Track 9 Step API-3's @\/settings\/webhooks@ section
-- (@docs\/phases\/track-api-json-plugins-spec.md@ §4): the one place an
-- outbound signed webhook is created, listed, toggled, and deleted.
-- Mirrors @tokensSection@ exactly: the freshly-minted raw secret
-- (@newWebhookSecret@) renders above the create form, once, right
-- after this very request's own @POST@ — reloading the page afterward
-- never shows it again (a webhook's secret is stored in the clear, so
-- it could in principle be re-displayed, but never is, for the same
-- "shown exactly once" discipline as a token's own raw secret).
webhooksSection :: CsrfToken -> [Webhook] -> Maybe OneTimeSecret -> Html ()
webhooksSection csrf webhooks newWebhookSecret =
  section_ [id_ "webhooks"] $ do
    h2_ "Webhooks"
    p_ "Outbound HTTPS webhooks for budget/ledger events — each delivery is signed with HMAC-SHA256 (X-Bucktracker-Signature)."
    maybe mempty (\(OneTimeSecret raw) -> newSecretBanner raw) newWebhookSecret
    if null webhooks
      then p_ "No webhooks yet."
      else table_ $ do
        thead_ (tr_ (mapM_ th_cell ["Name", "URL", "Events", "Status", ""]))
        tbody_ (mapM_ webhookRow (sortOn (Down . idKeyInt64 . (.id)) webhooks))
    csrfForm_ csrf [method_ "post", action_ "/settings/webhooks"] $ do
      label_ $ do
        "Name "
        input_ [type_ "text", name_ "webhookName", autocomplete_ "off", required_ ""]
      label_ $ do
        "Target URL "
        input_ [type_ "text", name_ "targetUrl", autocomplete_ "off", required_ ""]
      fieldset_ $ do
        legend_ "Events"
        mapM_ eventCheckbox [minBound .. maxBound]
      button_ [type_ "submit"] "Create webhook"
  where
    th_cell :: Text -> Html ()
    th_cell lbl = th_ (toHtml lbl)

    newSecretBanner :: Text -> Html ()
    newSecretBanner secret =
      p_ [class_ "banner success", role_ "status"] $ do
        strong_ "Webhook created — copy its secret now, it will not be shown again: "
        code_ (toHtml secret)

    eventCheckbox :: WebhookEventType -> Html ()
    eventCheckbox et =
      label_ $ do
        input_ [type_ "checkbox", name_ "eventTypes", value_ (textEnumToText et)]
        toHtml (" " <> textEnumToText et)

    webhookRow :: Webhook -> Html ()
    webhookRow hook =
      tr_ $ do
        td_ (toHtml hook.name)
        td_ (toHtml hook.targetUrl)
        td_ (toHtml (webhookEventTypesToText hook.eventTypes))
        td_ [dataWebhookStatus_ (if hook.isEnabled then "enabled" else "disabled")] (if hook.isEnabled then "enabled" else "disabled")
        td_ $ do
          csrfForm_
            csrf
            [method_ "post", action_ (webhookToggleUrl hook), class_ "inline-form"]
            (button_ [type_ "submit"] (if hook.isEnabled then "Disable" else "Enable"))
          csrfForm_
            csrf
            [method_ "post", action_ (webhookDeleteUrl hook), class_ "inline-form"]
            (button_ [type_ "submit"] "Delete")

    webhookToggleUrl :: Webhook -> Text
    webhookToggleUrl hook = "/settings/webhooks/" <> Text.pack (show (idKeyInt64 hook.id)) <> "/toggle"

    webhookDeleteUrl :: Webhook -> Text
    webhookDeleteUrl hook = "/settings/webhooks/" <> Text.pack (show (idKeyInt64 hook.id)) <> "/delete"

-- | Track 7 Step T7-2's GDPR hard erasure (@docs\/phases\/gdpr-portable-bundle-spec.md@
-- §4): a clearly separated section, outside the appearance\/locale
-- form above — plain (non-HTMX) full-page @POST@, same SET1-03
-- reasoning as 'settingsContent'’s own main form (and, here, no reason
-- to mask this as a snappy fragment swap in the first place). Requires
-- typing the exact phrase @"ERASE"@, never a plain checkbox (see
-- 'Api.View.Export.restoreSection' for the same reasoning on the
-- archive restore form).
dangerZone :: CsrfToken -> Html ()
dangerZone csrf =
  section_ [class_ "danger-zone"] $ do
    h2_ "Danger Zone — Erase All Ledger Data"
    div_ [class_ "form-card"] $ do
      p_ "Permanently deletes every account, category, transaction, and rule — forensic-clean, with no way to undo it. Export a backup first if you want to keep a copy."
      csrfForm_ csrf [method_ "post", action_ "/settings/erase-ledger"] $ do
        label_ $ do
          "Type ERASE to confirm "
          input_ [type_ "text", name_ "confirmPhrase", autocomplete_ "off"]
        button_ [type_ "submit"] "Erase all ledger data"

-- | UX-P2 item 3: a pure-HTML/CSS @\<div class="segmented-pills"
-- role="radiogroup"\>@ of @\<input type="radio"\>@ pills over every
-- value of a 'Bounded'\/'Enum' codec, pre-checking @current@ — zero
-- JavaScript, replacing @selectField@’s old @\<select\>@ for every
-- plain enum field above. @toValue@ keeps the exact existing @name@\/
-- @value@ strings 'Api.Settings.parseUpdateSettingsForm' already reads
-- back (the crucial invariant AUDIT-28's successor ticket calls for);
-- @toLabel@ is purely the visible text, free to read nicer than the raw
-- wire value (see 'themeModeLabel' and friends below).
segmentedRadioField :: forall a. (Bounded a, Enum a, Eq a) => Text -> Text -> (a -> Text) -> (a -> Text) -> a -> Html ()
segmentedRadioField fieldName label toValue toLabel current =
  settingsField label $
    pillsGroup label (mapM_ pillFor [minBound .. maxBound])
  where
    pillFor :: a -> Html ()
    pillFor v =
      label_ [class_ "segmented-pill"] $ do
        input_ (type_ "radio" : name_ fieldName : value_ (toValue v) : [checked_ | v == current])
        span_ (toHtml (toLabel v))

-- | A field label above its own @\<div class="segmented-pills"\>@ —
-- shared by every segmented field below.
settingsField :: Text -> Html () -> Html ()
settingsField label body = div_ [class_ "settings-field"] $ do
  span_ [class_ "settings-field-label"] (toHtml (label <> " "))
  body

pillsGroup :: Text -> Html () -> Html ()
pillsGroup label = div_ [class_ "segmented-pills", role_ "radiogroup", ariaLabel_ label]

themeModeLabel :: ThemeMode -> Text
themeModeLabel = toTitleCase . themeModeToText

uiDensityLabel :: UiDensity -> Text
uiDensityLabel = toTitleCase . uiDensityToText

defaultLandingLabel :: DefaultLanding -> Text
defaultLandingLabel v = case Text.stripPrefix "/" (defaultLandingToText v) of
  Just rest -> toTitleCase rest
  Nothing -> toTitleCase (defaultLandingToText v)

overspendPolicyLabel :: OverspendPolicy -> Text
overspendPolicyLabel StrictRtaReset = "Strict RTA reset"
overspendPolicyLabel CarryCategoryDebt = "Carry category debt"

-- | Capitalizes just the first character of an already-lowercase word
-- (e.g. @"system"@ -> @"System"@) — total: 'Data.Text.uncons' on an
-- empty 'Text' is 'Nothing', left as-is.
toTitleCase :: Text -> Text
toTitleCase t = case Text.uncons t of
  Nothing -> t
  Just (c, rest) -> Text.toUpper (Text.singleton c) <> rest

-- | The 5 accent pills (UX-P2 item 3): each carries a
-- @\<span class="accent-swatch" data-swatch="\<value\>"\>@ color-preview
-- dot, styled in @frontend\/css\/themes.css@ from the exact same
-- @[data-accent="..."]@ tokens 'Api.Html.pageShell' applies on save —
-- so what's previewed here is exactly what Save applies.
accentPillsField :: AccentPalette -> Html ()
accentPillsField current =
  settingsField "Accent palette" $
    pillsGroup "Accent palette" (mapM_ pillFor [minBound .. maxBound])
  where
    pillFor :: AccentPalette -> Html ()
    pillFor v =
      label_ [class_ "segmented-pill"] $ do
        input_ (type_ "radio" : name_ "accent" : value_ (accentPaletteToText v) : [checked_ | v == current])
        span_ [class_ "accent-swatch", dataSwatch_ (accentPaletteToText v), ariaHidden_] mempty
        span_ (toHtml (toTitleCase (accentPaletteToText v)))

-- | The 2 locale pills (UX-P2 item 3): each shows a concrete format
-- preview (@"en-US (1,234.56)"@\/@"nl-NL (1.234,56)"@) computed via
-- 'formatMoney' itself, so the preview can never drift out of sync with
-- what 'Domain.Settings.formatMoney' actually renders elsewhere.
localePillsField :: NumberLocale -> Html ()
localePillsField current =
  settingsField "Number format" $
    pillsGroup "Number format" (mapM_ pillFor [minBound .. maxBound])
  where
    pillFor :: NumberLocale -> Html ()
    pillFor v =
      label_ [class_ "segmented-pill"] $ do
        input_ (type_ "radio" : name_ "locale" : value_ (numberLocaleToText v) : [checked_ | v == current])
        span_ (toHtml (numberLocaleToText v <> " (" <> formatMoney v (cents 123456) <> ")"))

dataSwatch_ :: Text -> Attribute
dataSwatch_ = makeAttribute "data-swatch"

ariaHidden_ :: Attribute
ariaHidden_ = makeAttribute "aria-hidden" "true"

-- | 'SurplusPolicy' isn't a plain 'Bounded'\/'Enum' codec (its
-- 'CapCarryAt' variant carries a 'Domain.Types.Cents' payload), so it
-- gets its own tag segmented-pills group plus a companion amount field
-- — always rendered (never JS-toggled, DECISIONS.md §12's "Alpine
-- strictly for ephemeral UI" bias): 'Api.Settings.updateSettingsHandler'
-- only ever reads the amount back when the tag it was submitted
-- alongside is actually @cap_carry_at@.
surplusPolicyFields :: SurplusPolicy -> Html ()
surplusPolicyFields surplus = do
  settingsField "Surplus handling" $
    pillsGroup "Surplus handling" $ do
      tagPill "keep_in_category" "Keep in category"
      tagPill "sweep_to_rta" "Sweep to Ready to Assign"
      tagPill "cap_carry_at" "Cap carry at amount below"
  label_ $ do
    "Surplus cap (only used for \"Cap carry at\") "
    input_ [type_ "text", name_ "surplusCap", inputmode_ "decimal", value_ capText]
  where
    currentTag = surplusPolicyTag surplus
    tagPill :: Text -> Text -> Html ()
    tagPill v lbl =
      label_ [class_ "segmented-pill"] $ do
        input_ (type_ "radio" : name_ "surplusPolicy" : value_ v : [checked_ | v == currentTag])
        span_ (toHtml lbl)
    capText = case surplus of
      CapCarryAt c -> centsToEuroText c
      KeepInCategory -> ""
      SweepToRta -> ""

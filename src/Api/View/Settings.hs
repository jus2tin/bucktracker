-- | Lucid rendering for @\/settings@ (AUDIT-28): the one form posting
-- every presentation\/locale\/default-rollover-policy choice back to
-- @POST \/settings@ in a single submission.
module Api.View.Settings
  ( settingsContent
  ) where

import Data.Text (Text)
import Lucid

import Api.Html (csrfForm_, errorBanner, inputmode_, successBanner)
import Api.Middleware (CsrfToken)
import Domain.Money (centsToEuroText)
import Domain.Settings
  ( SurplusPolicy (CapCarryAt)
  , UserSettings (..)
  , accentPaletteToText
  , defaultLandingToText
  , numberLocaleToText
  , overspendPolicyToText
  , surplusPolicyTag
  , themeModeToText
  , uiDensityToText
  )

-- | The page\/fragment body for @\/settings@ — see 'Api.Settings.renderFragment'.
settingsContent :: CsrfToken -> UserSettings -> Maybe Text -> Maybe Text -> Html ()
settingsContent csrf settings err successMsg = div_ [id_ "settings-content"] $ do
  errorBanner err
  successBanner successMsg
  h1_ "Settings"
  -- SET1-03: a plain full-page POST, deliberately *not* an HTMX
  -- fragment swap (unlike every other mutating form on this page) —
  -- <html> itself (which carries data-theme/data-accent/data-density,
  -- see 'Api.Html.pageShell') sits outside #settings-content, so a
  -- fragment-only swap would leave the page showing the old
  -- theme/accent/density until a manual reload. A real full navigation
  -- re-renders the whole document, <html> attributes included.
  csrfForm_
    csrf
    [method_ "post", action_ "/settings"]
    $ do
      fieldset_ $ do
        legend_ "Appearance"
        selectField "theme" "Theme" themeModeToText settings.themeMode
        selectField "accent" "Accent palette" accentPaletteToText settings.accentPalette
        selectField "density" "Table density" uiDensityToText settings.uiDensity
      fieldset_ $ do
        legend_ "Locale"
        selectField "locale" "Number format" numberLocaleToText settings.numberLocale
      fieldset_ $ do
        legend_ "Navigation"
        selectField "landing" "Default landing page" defaultLandingToText settings.defaultLanding
      fieldset_ $ do
        legend_ "Rollover defaults (applied starting Step SET-2)"
        selectField "overspendPolicy" "When a category goes negative" overspendPolicyToText settings.defaultOverspendPolicy
        surplusPolicyFields settings.defaultSurplusPolicy
      button_ [type_ "submit"] "Save settings"
  dangerZone csrf

-- | Track 7 Step T7-2's GDPR hard erasure (@docs\/phases\/gdpr-portable-bundle-spec.md@
-- §4): a clearly separated section, outside the appearance\/locale
-- form above — plain (non-HTMX) full-page @POST@, same SET1-03
-- reasoning as 'settingsContent''s own main form (and, here, no reason
-- to mask this as a snappy fragment swap in the first place). Requires
-- typing the exact phrase @"ERASE"@, never a plain checkbox (see
-- 'Api.View.Export.restoreSection' for the same reasoning on the
-- archive restore form).
dangerZone :: CsrfToken -> Html ()
dangerZone csrf =
  section_ [class_ "danger-zone"] $ do
    h2_ "Danger Zone — Erase All Ledger Data"
    p_ "Permanently deletes every account, category, transaction, and rule — forensic-clean, with no way to undo it. Export a backup first if you want to keep a copy."
    csrfForm_ csrf [method_ "post", action_ "/settings/erase-ledger"] $ do
      label_ $ do
        "Type ERASE to confirm "
        input_ [type_ "text", name_ "confirmPhrase", autocomplete_ "off"]
      button_ [type_ "submit"] "Erase all ledger data"

-- | One @\<select name="fieldName"\>@ over every value of a 'Bounded'\/
-- 'Enum' codec, pre-selecting @current@ — shared by every plain enum
-- field above.
selectField :: forall a. (Bounded a, Enum a, Eq a) => Text -> Text -> (a -> Text) -> a -> Html ()
selectField fieldName label toText current =
  label_ $ do
    toHtml (label <> " ")
    select_ [name_ fieldName] (mapM_ optionFor [minBound .. maxBound])
  where
    optionFor :: a -> Html ()
    optionFor v
      | v == current = option_ [value_ (toText v), selected_ ""] (toHtml (toText v))
      | otherwise = option_ [value_ (toText v)] (toHtml (toText v))

-- | 'SurplusPolicy' isn't a plain 'Bounded'\/'Enum' codec (its
-- 'CapCarryAt' variant carries a 'Domain.Types.Cents' payload), so it
-- gets its own tag @\<select\>@ plus a companion amount field — always
-- rendered (never JS-toggled, DECISIONS.md §12's "Alpine strictly for
-- ephemeral UI" bias): 'Api.Settings.updateSettingsHandler' only ever
-- reads the amount back when the tag it was submitted alongside is
-- actually @cap_carry_at@.
surplusPolicyFields :: SurplusPolicy -> Html ()
surplusPolicyFields surplus = do
  label_ $ do
    "Surplus handling "
    select_ [name_ "surplusPolicy"] $ do
      tagOption "keep_in_category" "Keep in category"
      tagOption "sweep_to_rta" "Sweep to Ready to Assign"
      tagOption "cap_carry_at" "Cap carry at amount below"
  label_ $ do
    "Surplus cap (only used for \"Cap carry at\") "
    input_ [type_ "text", name_ "surplusCap", inputmode_ "decimal", value_ capText]
  where
    currentTag = surplusPolicyTag surplus
    tagOption v lbl
      | v == currentTag = option_ [value_ v, selected_ ""] lbl
      | otherwise = option_ [value_ v] lbl
    capText = case surplus of
      CapCarryAt c -> centsToEuroText c
      _ -> ""

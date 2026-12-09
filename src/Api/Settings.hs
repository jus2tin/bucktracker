-- | Routes and handlers for @\/settings@ (Track Settings SET-1): keep
-- thin, HTTP translation only (CLAUDE.md "Architecture") — the real
-- logic lives in 'Domain.Settings'\/'Db.Settings', and all Lucid
-- rendering lives in 'Api.View.Settings' (AUDIT-28).
module Api.Settings
  ( SettingsApi
  , settingsServer
  ) where

import Data.Bifunctor (first)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Lucid (Html)
import Servant
import Servant.HTML.Lucid (HTML)
import Web.FormUrlEncoded (FromForm)

import Api.Error (domainErrorText)
import Api.Form (hoistEither, hoistMaybe)
import Api.Monad (AppM, ConnM, askAssetManifest, askCsrfToken, db, dbE, runConnMutation, withConnEnv)
import Domain.Money (parseSignedEuros)
import Api.View.Common (pageOrFragmentWithStrip)
import Api.View.Settings (settingsContent)
import qualified Db.Settings as Db
import qualified Db.Transaction as Db
import Domain.Account (buildAccountsStrip)
import Domain.Settings
  ( UserSettings (..)
  , accentPaletteFromText
  , defaultLandingFromText
  , mkSurplusPolicy
  , numberLocaleFromText
  , overspendPolicyFromText
  , themeModeFromText
  , uiDensityFromText
  )

type SettingsApi =
  "settings" :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "settings" :> ReqBody '[FormUrlEncoded] UpdateSettingsForm :> Post '[HTML] (Html ())

-- | Field names must match 'Api.View.Settings.settingsContent''s own
-- @name@ attributes. Every enum field stays plain 'Data.Text.Text'
-- here (never 'Domain.Settings.ThemeMode' etc. directly via
-- 'Web.HttpApiData.FromHttpApiData') so an unrecognized value fails
-- inside 'updateSettingsHandler''s own 'Api.Monad.ActionM' pipeline as
-- a friendly error banner, never as Servant's generic, unstyled @400@
-- (Track Settings SET-1 §6.1.1).
data UpdateSettingsForm = UpdateSettingsForm
  { theme :: Text
  , accent :: Text
  , density :: Text
  , locale :: Text
  , landing :: Text
  , overspendPolicy :: Text
  , surplusPolicy :: Text
  , surplusCap :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

settingsServer :: ServerT SettingsApi AppM
settingsServer = listSettingsHandler :<|> updateSettingsHandler

-- | Exactly one pool checkout per request (Track B §1.4): 'renderFragment'
-- folds its own two reads ('Db.Settings.getUserSettings',
-- 'Db.Transaction.loadAccountsSnapshot') onto the single
-- 'Db.Handle.DbConn' 'withConnEnv' borrows here.
listSettingsHandler :: AppM (Html ())
listSettingsHandler = withConnEnv (renderFragment Nothing Nothing Nothing)

updateSettingsHandler :: Maybe Text -> UpdateSettingsForm -> AppM (Html ())
updateSettingsHandler hx form = runConnMutation (renderOutcome hx) $ do
  theme' <- hoistMaybe "Unknown theme." (themeModeFromText form.theme)
  accent' <- hoistMaybe "Unknown accent palette." (accentPaletteFromText form.accent)
  density' <- hoistMaybe "Unknown density." (uiDensityFromText form.density)
  locale' <- hoistMaybe "Unknown locale." (numberLocaleFromText form.locale)
  landing' <- hoistMaybe "Unknown default landing page." (defaultLandingFromText form.landing)
  overspend' <- hoistMaybe "Unknown overspend policy." (overspendPolicyFromText form.overspendPolicy)
  -- SET1-02: only read the cap field back when the submitted tag is
  -- actually "cap_carry_at" — a stale, non-empty surplusCap left over
  -- from a previous save (the <input> has no reason to self-clear
  -- when the <select> next to it changes) must never block switching
  -- to "keep_in_category"/"sweep_to_rta", both of which reject any
  -- cap at all (see 'Domain.Settings.mkSurplusPolicy').
  mCap <- case (form.surplusPolicy, Text.strip form.surplusCap) of
    ("cap_carry_at", "") -> pure Nothing
    ("cap_carry_at", raw) -> Just <$> hoistMaybe "Invalid surplus cap amount." (parseSignedEuros raw)
    (_, _) -> pure Nothing
  surplus' <- hoistEither (first domainErrorText (mkSurplusPolicy form.surplusPolicy mCap))
  _ <-
    dbE
      domainErrorText
      ( \conn ->
          Db.updateUserSettings
            conn
            UserSettings
              { themeMode = theme'
              , accentPalette = accent'
              , uiDensity = density'
              , numberLocale = locale'
              , defaultLanding = landing'
              , defaultOverspendPolicy = overspend'
              , defaultSurplusPolicy = surplus'
              }
      )
  pure (Just "Settings saved.")

-- | Every mutating handler's single entry point (AUDIT-28) — same
-- shape as 'Api.Accounts.renderOutcome'.
renderOutcome :: Maybe Text -> Either Text (Maybe Text) -> ConnM (Html ())
renderOutcome hx (Left msg) = renderFragment hx (Just msg) Nothing
renderOutcome hx (Right successMsg) = renderFragment hx Nothing successMsg

-- | A plain (non-HTMX) request gets a full page back — the
-- progressive-enhancement fallback for when HTMX didn't load — an
-- HTMX request gets just the @#settings-content@ fragment it's about
-- to swap in (hx-swap="morph:outerHTML"); see
-- 'Api.View.Common.pageOrFragmentWithStrip'.
renderFragment :: Maybe Text -> Maybe Text -> Maybe Text -> ConnM (Html ())
renderFragment hx err successMsg = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  settings <- db Db.getUserSettings
  (accounts, txs) <- db Db.loadAccountsSnapshot
  let stripItems = buildAccountsStrip accounts txs
  pure (pageOrFragmentWithStrip manifest csrf settings hx "Settings" stripItems (settingsContent csrf settings err successMsg))

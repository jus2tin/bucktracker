-- | Routes and handlers for @\/settings@ (Track Settings SET-1): keep
-- thin, HTTP translation only (CLAUDE.md "Architecture") — the real
-- logic lives in 'Domain.Settings'\/'Db.Settings', and all Lucid
-- rendering lives in 'Api.View.Settings' (AUDIT-28).
module Api.Settings
  ( SettingsApi
  , settingsServer
  ) where

import Control.Exception.Safe (displayException, try)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import GHC.Generics (Generic)
import Lucid (Html, renderBS)
import Network.HTTP.Types (hContentType)
import Servant
import Servant.HTML.Lucid (HTML)
import Web.FormUrlEncoded (FromForm)

import Data.Bifunctor (first)

import Api.Auth.Token (createApiToken)
import Api.Error (appErrorText, domainErrorText)
import Api.Form (hoistEither, parseSurplusPolicyFields)
import Api.Monad (AppError (..), AppM, ConnM, askAssetManifest, askCsrfToken, askDbConn, db, dbE, runConnMutation, withConnEnv)
import Api.View.Common (pageOrFragmentWithStrip)
import Api.View.Settings (settingsContent)
import qualified Db.ApiToken as ApiToken
import qualified Db.Maintenance as Maintenance
import qualified Db.Settings as Db
import qualified Db.Transaction as Db
import qualified Db.Webhook as Webhook
import Domain.ApiToken (TokenScope)
import Domain.Account (buildAccountsStrip)
import Domain.Codec (textEnumFromText)
import Domain.Id (ApiTokenId, WebhookId)
import Domain.Settings
  ( UserSettings (..)
  , accentPaletteFromText
  , defaultLandingFromText
  , numberLocaleFromText
  , overspendPolicyFromText
  , themeModeFromText
  , uiDensityFromText
  )
import Domain.Validation (nonEmptyName)
import Domain.Webhook (WebhookEventType)

type SettingsApi =
  "settings" :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "settings" :> ReqBody '[FormUrlEncoded] UpdateSettingsForm :> Post '[HTML] (Html ())
    :<|> "settings" :> "erase-ledger" :> ReqBody '[FormUrlEncoded] EraseLedgerForm :> Post '[HTML] (Html ())
    :<|> "settings" :> "tokens" :> ReqBody '[FormUrlEncoded] CreateTokenForm :> Post '[HTML] (Html ())
    :<|> "settings" :> "tokens" :> Capture "id" ApiTokenId :> "revoke" :> Post '[HTML] (Html ())
    :<|> "settings" :> "webhooks" :> ReqBody '[FormUrlEncoded] CreateWebhookForm :> Post '[HTML] (Html ())
    :<|> "settings" :> "webhooks" :> Capture "id" WebhookId :> "toggle" :> Post '[HTML] (Html ())
    :<|> "settings" :> "webhooks" :> Capture "id" WebhookId :> "delete" :> Post '[HTML] (Html ())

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

-- | @docs\/phases\/gdpr-portable-bundle-spec.md@ §4's own Danger Zone
-- confirmation field — mirrors 'UpdateSettingsForm''s own reasoning for
-- keeping 'confirmPhrase' plain 'Data.Text.Text' rather than a typed
-- codec: 'eraseLedgerHandler' itself is the only place that needs to
-- compare it against the literal phrase @"ERASE"@.
newtype EraseLedgerForm = EraseLedgerForm
  { confirmPhrase :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | @POST \/settings\/tokens@ (Track 9 Step API-2): @scopes@ collects
-- every checked @\<input type="checkbox" name="scopes"\>@ value (an
-- unchecked box simply submits nothing under that name) — plain
-- 'Data.Text.Text' values, parsed by 'parseScopeSet' below, mirroring
-- 'UpdateSettingsForm''s own "never a typed codec straight off
-- 'Web.FormUrlEncoded.FromForm'" reasoning.
data CreateTokenForm = CreateTokenForm
  { tokenName :: Text
  , scopes    :: [Text]
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | @POST \/settings\/webhooks@ (Track 9 Step API-3, §4): @eventTypes@
-- collects every checked @\<input type="checkbox" name="eventTypes"\>@
-- value, same "plain 'Data.Text.Text', never a typed codec straight off
-- 'Web.FormUrlEncoded.FromForm'" reasoning as 'CreateTokenForm''s own
-- @scopes@.
data CreateWebhookForm = CreateWebhookForm
  { webhookName :: Text
  , targetUrl   :: Text
  , eventTypes  :: [Text]
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

settingsServer :: ServerT SettingsApi AppM
settingsServer =
  listSettingsHandler
    :<|> updateSettingsHandler
    :<|> eraseLedgerHandler
    :<|> createTokenHandler
    :<|> revokeTokenHandler
    :<|> createWebhookHandler
    :<|> toggleWebhookHandler
    :<|> deleteWebhookHandler

-- | Exactly one pool checkout per request (Track B §1.4): 'renderFragment'
-- folds its own two reads ('Db.Settings.getUserSettings',
-- 'Db.Transaction.loadAccountsSnapshot') onto the single
-- 'Db.Handle.DbConn' 'withConnEnv' borrows here.
listSettingsHandler :: AppM (Html ())
listSettingsHandler = withConnEnv (renderFragment Nothing Nothing Nothing Nothing Nothing)

updateSettingsHandler :: Maybe Text -> UpdateSettingsForm -> AppM (Html ())
updateSettingsHandler hx form = runConnMutation (renderOutcome hx) $ do
  settings' <- hoistEither (first ErrForm (parseUpdateSettingsForm form))
  _ <- dbE (`Db.updateUserSettings` settings')
  pure (Just "Settings saved.")

-- | AUDIT-38: pure extraction of 'updateSettingsHandler''s whole
-- field-by-field parse — every field here is a total parse against
-- plain 'Text', with no 'ConnM' dependency.
--
-- SET1-02: only reads the cap field back when the submitted tag is
-- actually "cap_carry_at" — a stale, non-empty surplusCap left over
-- from a previous save (the <input> has no reason to self-clear
-- when the <select> next to it changes) must never block switching
-- to "keep_in_category"/"sweep_to_rta", both of which reject any
-- cap at all (see 'Api.Form.parseSurplusPolicyFields').
parseUpdateSettingsForm :: UpdateSettingsForm -> Either Text UserSettings
parseUpdateSettingsForm form = do
  theme' <- maybe (Left "Unknown theme.") Right (themeModeFromText form.theme)
  accent' <- maybe (Left "Unknown accent palette.") Right (accentPaletteFromText form.accent)
  density' <- maybe (Left "Unknown density.") Right (uiDensityFromText form.density)
  locale' <- maybe (Left "Unknown locale.") Right (numberLocaleFromText form.locale)
  landing' <- maybe (Left "Unknown default landing page.") Right (defaultLandingFromText form.landing)
  overspend' <- maybe (Left "Unknown overspend policy.") Right (overspendPolicyFromText form.overspendPolicy)
  surplus' <- parseSurplusPolicyFields form.surplusPolicy form.surplusCap
  pure
    UserSettings
      { themeMode = theme'
      , accentPalette = accent'
      , uiDensity = density'
      , numberLocale = locale'
      , defaultLanding = landing'
      , defaultOverspendPolicy = overspend'
      , defaultSurplusPolicy = surplus'
      }

-- | @docs\/phases\/gdpr-portable-bundle-spec.md@ §4's web GDPR hard
-- erasure: requires the exact confirmation phrase @"ERASE"@ before a
-- single row is touched, rejecting a missing\/wrong phrase with a real
-- @400@ (not merely a friendly-but-@200@ banner the way
-- 'updateSettingsHandler''s own 'Api.Monad.runConnMutation' renders an
-- invalid field — the spec calls for an explicit @400@ here) — mirrors
-- 'Api.Import.importCommitHandler''s own @(Int, Html ())@-carrying
-- 'ExceptT' shape. 'Db.Maintenance.eraseAllLedgerDataConn' is never
-- called on that rejecting path, so a missing\/wrong phrase changes
-- nothing. Forensic-clean, not a soft @archived_at@ delete — see
-- 'Db.Maintenance.eraseAllLedgerData''s own Haddock for exactly what
-- "forensic-clean" means on SQLite (@PRAGMA secure_delete@, then
-- @VACUUM@\/@wal_checkpoint(TRUNCATE)@ once the deletes themselves have
-- committed). A 'Db.Maintenance.WalCheckpointBusy' is a @503@ banner,
-- never a success message: erased bytes may still sit in the @-wal@ file
-- (AUDIT-42).
eraseLedgerHandler :: EraseLedgerForm -> AppM (Html ())
eraseLedgerHandler form = do
  outcome <- runExceptT eraseSteps
  case outcome of
    Right html -> pure html
    Left (200, html) -> pure html
    Left (code, html) ->
      throwError
        err400
          { errHTTPCode = code
          , errBody = renderBS html
          , errHeaders = [(hContentType, "text/html; charset=utf-8")]
          }
  where
    eraseSteps :: ExceptT (Int, Html ()) AppM (Html ())
    eraseSteps
      | form.confirmPhrase /= "ERASE" = do
          html <- lift (withConnEnv (renderFragment Nothing (Just "Type ERASE to confirm.") Nothing Nothing Nothing))
          throwError (400, html)
      | otherwise = do
          outcome <- lift $ withConnEnv $ do
            conn <- askDbConn
            erased <- liftIO (try (Maintenance.eraseAllLedgerDataConn conn))
            case erased of
              Right () -> Right <$> renderFragment Nothing Nothing (Just "All ledger data has been erased.") Nothing Nothing
              Left busy -> Left <$> renderFragment Nothing (Just (incompleteErasureText busy)) Nothing Nothing Nothing
          either (\html -> throwError (503, html)) pure outcome

    incompleteErasureText :: Maintenance.WalCheckpointBusy -> Text
    incompleteErasureText busy = "Erasure incomplete: " <> Text.pack (displayException busy)

-- | Track 9 Step API-2's own @POST \/settings\/tokens@: creates a
-- scoped token and shows its raw secret exactly once, directly in the
-- re-rendered page (never via 'runConnMutation''s generic
-- success\/error banner, which has no slot for a one-time secret).
createTokenHandler :: CreateTokenForm -> AppM (Html ())
createTokenHandler form = withConnEnv $ do
  conn <- askDbConn
  case nonEmptyName "token" form.tokenName of
    Left err -> renderFragment Nothing (Just (domainErrorText err)) Nothing Nothing Nothing
    Right name'
      | Set.null scopeSet -> renderFragment Nothing (Just "Select at least one scope.") Nothing Nothing Nothing
      | otherwise -> do
          (raw, _tok) <- liftIO (createApiToken conn name' scopeSet)
          renderFragment Nothing Nothing (Just "Token created.") (Just raw) Nothing
      where
        scopeSet = parseScopeSet form.scopes

-- | Every checked scope checkbox that parses as a real
-- 'Domain.ApiToken.TokenScope' — an unrecognized value (never possible
-- from 'Api.View.Settings.tokensSection''s own fixed checkbox list,
-- only from a hand-crafted request) is silently dropped rather than
-- failing the whole submission, mirroring 'Domain.ApiToken.scopesFromText'.
parseScopeSet :: [Text] -> Set TokenScope
parseScopeSet = Set.fromList . mapMaybe textEnumFromText

revokeTokenHandler :: ApiTokenId -> AppM (Html ())
revokeTokenHandler tid = withConnEnv $ do
  conn <- askDbConn
  liftIO (ApiToken.revokeApiToken conn tid)
  renderFragment Nothing Nothing (Just "Token revoked.") Nothing Nothing

-- | Track 9 Step API-3's own @POST \/settings\/webhooks@: creates a
-- webhook and shows its raw secret exactly once, mirroring
-- 'createTokenHandler' exactly — @eventTypes@ validation and the
-- 256-bit CSPRNG secret both happen here (the Api layer), since
-- @\/settings\/webhooks@'s own name\/URL validation already happens one
-- layer down, inside 'Db.Webhook.insertWebhook''s own 'withWriteTxE'.
createWebhookHandler :: CreateWebhookForm -> AppM (Html ())
createWebhookHandler form = withConnEnv $ do
  conn <- askDbConn
  secret <- liftIO generateWebhookSecret
  outcome <- liftIO (Webhook.insertWebhook conn form.webhookName form.targetUrl eventTypeSet secret)
  case outcome of
    Left err -> renderFragment Nothing (Just (domainErrorText err)) Nothing Nothing Nothing
    Right _webhook -> renderFragment Nothing Nothing (Just "Webhook created.") Nothing (Just secret)
  where
    eventTypeSet :: Set WebhookEventType
    eventTypeSet = Set.fromList (mapMaybe textEnumFromText form.eventTypes)

-- | A fresh 256-bit CSPRNG hex secret (two 'Data.UUID.V4.nextRandom'
-- values, hyphens stripped and concatenated — 64 lowercase hex chars)
-- — the bare-secret counterpart to 'Api.Auth.Token.generateRawToken''s
-- @bt_pat_...@-prefixed one; matches migration
-- @0002_api_tokens_and_webhooks.sql@'s own @CHECK (length(secret_hex) = 64)@.
generateWebhookSecret :: IO Text
generateWebhookSecret = do
  a <- nextRandom
  b <- nextRandom
  pure (stripHyphens (UUID.toText a) <> stripHyphens (UUID.toText b))
  where
    stripHyphens = Text.filter (/= '-')

toggleWebhookHandler :: WebhookId -> AppM (Html ())
toggleWebhookHandler wid = withConnEnv $ do
  conn <- askDbConn
  webhooks <- liftIO (Webhook.listWebhooks conn)
  case filter ((== wid) . (.id)) webhooks of
    (hook : _) -> do
      liftIO (Webhook.setWebhookEnabled conn wid (not hook.isEnabled))
      renderFragment Nothing Nothing (Just "Webhook updated.") Nothing Nothing
    [] -> renderFragment Nothing Nothing (Just "Webhook updated.") Nothing Nothing

deleteWebhookHandler :: WebhookId -> AppM (Html ())
deleteWebhookHandler wid = withConnEnv $ do
  conn <- askDbConn
  liftIO (Webhook.deleteWebhook conn wid)
  renderFragment Nothing Nothing (Just "Webhook deleted.") Nothing Nothing

-- | Every mutating handler's single entry point (AUDIT-28) — same
-- shape as 'Api.Accounts.renderOutcome'.
renderOutcome :: Maybe Text -> Either AppError (Maybe Text) -> ConnM (Html ())
renderOutcome hx (Left err) = renderFragment hx (Just (appErrorText err)) Nothing Nothing Nothing
renderOutcome hx (Right successMsg) = renderFragment hx Nothing successMsg Nothing Nothing

-- | A plain (non-HTMX) request gets a full page back — the
-- progressive-enhancement fallback for when HTMX didn't load — an
-- HTMX request gets just the @#settings-content@ fragment it's about
-- to swap in (hx-swap="morph:outerHTML"); see
-- 'Api.View.Common.pageOrFragmentWithStrip'. @newRawToken@\/@newWebhookSecret@:
-- see 'Api.View.Settings.settingsContent''s own Haddock.
renderFragment :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ConnM (Html ())
renderFragment hx err successMsg newRawToken newWebhookSecret = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  (settings, accounts, txs) <- db Db.loadAccountsSnapshot
  tokens <- db ApiToken.listApiTokens
  webhooks <- db Webhook.listWebhooks
  let stripItems = buildAccountsStrip accounts txs
  pure
    ( pageOrFragmentWithStrip
        manifest
        csrf
        settings
        hx
        "Settings"
        stripItems
        (settingsContent csrf settings err successMsg tokens newRawToken webhooks newWebhookSecret)
    )

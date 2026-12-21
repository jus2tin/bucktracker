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
import Lucid (Html)
import Servant
import Servant.HTML.Lucid (HTML)
import Web.FormUrlEncoded (FromForm)

import Api.Auth.Token (createApiToken)
import Api.Error (domainErrorText)
import Api.Form (parseSurplusPolicyFields)
import Api.Monad
  ( AppM
  , ConnM
  , RestoreFailureStatus (RestoreBadRequest, RestoreServerError)
  , askAssetManifest
  , askCsrfToken
  , askDbConn
  , db
  , htmlStatus
  , restoreFailureStatusCode
  , withConnEnv
  )
import Api.View.Common (RenderCtx (..), pageOrFragmentWithStrip, renderTargetFromHx, runView)
import Api.View.Settings (OneTimeSecret (OneTimeSecret), SettingsPageView (..), settingsContent)
import qualified Db.ApiToken as ApiToken
import qualified Db.Maintenance as Maintenance
import qualified Db.Settings as Db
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
    :<|> Header "HX-Request" Text :> "settings" :> "erase-ledger" :> ReqBody '[FormUrlEncoded] EraseLedgerForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "settings" :> "tokens" :> ReqBody '[FormUrlEncoded] CreateTokenForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "settings" :> "tokens" :> Capture "id" ApiTokenId :> "revoke" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "settings" :> "webhooks" :> ReqBody '[FormUrlEncoded] CreateWebhookForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "settings" :> "webhooks" :> Capture "id" WebhookId :> "toggle" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "settings" :> "webhooks" :> Capture "id" WebhookId :> "delete" :> Post '[HTML] (Html ())

-- | Field names must match 'Api.View.Settings.settingsContent'’s own
-- @name@ attributes. Every enum field stays plain 'Data.Text.Text'
-- here (never 'Domain.Settings.ThemeMode' etc. directly via
-- 'Web.HttpApiData.FromHttpApiData') so an unrecognized value fails
-- inside 'updateSettingsHandler'’s own pipeline as a friendly error
-- banner (AUDIT-45-F1: at a real @422@), never as Servant's generic,
-- unstyled @400@ (Track Settings SET-1 §6.1.1).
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
-- confirmation field — mirrors 'UpdateSettingsForm'’s own reasoning for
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
-- 'UpdateSettingsForm'’s own "never a typed codec straight off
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
-- 'Web.FormUrlEncoded.FromForm'" reasoning as 'CreateTokenForm'’s own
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

-- | AUDIT-45-F1: an invalid field, or a 'Db.updateUserSettings'
-- rejection, now answers with a real @422@ (via 'htmlStatus') and
-- leaves persisted settings untouched, instead of the former
-- 'Api.Monad.runConnMutation'’s generic @200@-with-banner — mirrors
-- 'Api.Forecast.createScenarioHandler'’s own single-@withConnEnv@
-- @Either (Int, Html ()) (Html ())@ shape.
updateSettingsHandler :: Maybe Text -> UpdateSettingsForm -> AppM (Html ())
updateSettingsHandler hx form = do
  outcome <- withConnEnv steps
  either (throwError . uncurry htmlStatus) pure outcome
  where
    steps :: ConnM (Either (Int, Html ()) (Html ()))
    steps = case parseUpdateSettingsForm form of
      Left err -> do
        html <- renderFragment hx (Just err) Nothing Nothing Nothing
        pure (Left (422, html))
      Right settings' -> do
        result <- db (`Db.updateUserSettings` settings')
        case result of
          Left domErr -> do
            html <- renderFragment hx (Just (domainErrorText domErr)) Nothing Nothing Nothing
            pure (Left (422, html))
          Right () -> Right <$> renderFragment hx Nothing (Just "Settings saved.") Nothing Nothing

-- | AUDIT-38: pure extraction of 'updateSettingsHandler'’s whole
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
-- @400@ (the spec calls for an explicit @400@ here, not merely a
-- friendly-but-@200@ banner) — mirrors
-- 'Api.Import.importCommitHandler'’s own @(Int, Html ())@-carrying
-- @ExceptT@ shape. 'Db.Maintenance.eraseAllLedgerData' is never
-- called on that rejecting path, so a missing\/wrong phrase changes
-- nothing. Forensic-clean, not a soft @archived_at@ delete — see
-- 'Db.Maintenance.eraseAllLedgerData'’s own Haddock for exactly what
-- "forensic-clean" means on SQLite (@PRAGMA secure_delete@, then
-- @VACUUM@\/@wal_checkpoint(TRUNCATE)@ once the deletes themselves have
-- committed). A 'Db.Maintenance.WalCheckpointBusy' is a @503@ banner,
-- never a success message: erased bytes may still sit in the @-wal@ file
-- (AUDIT-42).
eraseLedgerHandler :: Maybe Text -> EraseLedgerForm -> AppM (Html ())
eraseLedgerHandler hx form = do
  outcome <- runExceptT eraseSteps
  case outcome of
    Right html -> pure html
    Left (status, html) -> throwError (htmlStatus (restoreFailureStatusCode status) html)
  where
    eraseSteps :: ExceptT (RestoreFailureStatus, Html ()) AppM (Html ())
    eraseSteps
      | form.confirmPhrase /= "ERASE" = do
          html <- lift (withConnEnv (renderFragment hx (Just "Type ERASE to confirm.") Nothing Nothing Nothing))
          throwError (RestoreBadRequest, html)
      | otherwise = do
          outcome <- lift $ withConnEnv $ do
            conn <- askDbConn
            erased <- liftIO (try (Maintenance.eraseAllLedgerData conn))
            case erased of
              Right () -> Right <$> renderFragment hx Nothing (Just "All ledger data has been erased.") Nothing Nothing
              Left busy -> Left <$> renderFragment hx (Just (incompleteErasureText busy)) Nothing Nothing Nothing
          either (\html -> throwError (RestoreServerError, html)) pure outcome

    incompleteErasureText :: Maintenance.WalCheckpointBusy -> Text
    incompleteErasureText busy = "Erasure incomplete: " <> Text.pack (displayException busy)

-- | Track 9 Step API-2's own @POST \/settings\/tokens@: creates a
-- scoped token and shows its raw secret exactly once, directly in the
-- re-rendered page (a generic success\/error banner has no slot for a
-- one-time secret).
-- | AUDIT-45: an invalid name\/empty scope set now rejects at a real
-- @422@ (via 'htmlStatus'), not a friendly-but-@200@ banner — mirrors
-- 'eraseLedgerHandler'’s own @ExceptT (Int, Html ())@ shape.
createTokenHandler :: Maybe Text -> CreateTokenForm -> AppM (Html ())
createTokenHandler hx form = do
  outcome <- runExceptT steps
  either (throwError . uncurry htmlStatus) pure outcome
  where
    scopeSet = parseScopeSet form.scopes

    reject :: Text -> ExceptT (Int, Html ()) AppM a
    reject msg = do
      html <- lift (withConnEnv (renderFragment hx (Just msg) Nothing Nothing Nothing))
      throwError (422, html)

    steps :: ExceptT (Int, Html ()) AppM (Html ())
    steps = case nonEmptyName "token" form.tokenName of
      Left err -> reject (domainErrorText err)
      Right name'
        | Set.null scopeSet -> reject "Select at least one scope."
        | otherwise -> lift (withConnEnv (createSteps name')) >>= either throwError pure

    -- AUDIT-47: 'createApiToken' now validates @name'@\/@scopeSet@\/the
    -- generated hash itself (defense in depth — both are already
    -- checked above) and can report a 'Left', so this mirrors
    -- 'createWebhookHandler'’s own single-checkout shape rather than
    -- assuming an always-succeeding write.
    createSteps :: Text -> ConnM (Either (Int, Html ()) (Html ()))
    createSteps name' = do
      conn <- askDbConn
      created <- liftIO (createApiToken conn name' scopeSet)
      case created of
        Left err -> do
          html <- renderFragment hx (Just (domainErrorText err)) Nothing Nothing Nothing
          pure (Left (422, html))
        Right (raw, _tok) -> Right <$> renderFragment hx Nothing (Just "Token created.") (Just raw) Nothing

-- | Every checked scope checkbox that parses as a real
-- 'Domain.ApiToken.TokenScope' — an unrecognized value (never possible
-- from 'Api.View.Settings.tokensSection'’s own fixed checkbox list,
-- only from a hand-crafted request) is silently dropped rather than
-- failing the whole submission, mirroring 'Domain.ApiToken.scopesFromText'.
parseScopeSet :: [Text] -> Set TokenScope
parseScopeSet = Set.fromList . mapMaybe textEnumFromText

revokeTokenHandler :: Maybe Text -> ApiTokenId -> AppM (Html ())
revokeTokenHandler hx tid = withConnEnv $ do
  conn <- askDbConn
  liftIO (ApiToken.revokeApiToken conn tid)
  renderFragment hx Nothing (Just "Token revoked.") Nothing Nothing

-- | Track 9 Step API-3's own @POST \/settings\/webhooks@: creates a
-- webhook and shows its raw secret exactly once, mirroring
-- 'createTokenHandler' exactly (AUDIT-45: including its real @422@ on
-- a validation failure) — @eventTypes@ validation and the 256-bit
-- CSPRNG secret both happen here (the Api layer), since
-- @\/settings\/webhooks@'s own name\/URL validation already happens one
-- layer down, inside 'Db.Webhook.insertWebhook'’s own 'Db.Tx.withWriteTxE'.
-- AUDIT-45-F1: the write and the re-render now share one 'withConnEnv'
-- checkout per request (previously two: one for 'Webhook.insertWebhook',
-- a second for 'renderFragment'), matching every other handler here.
createWebhookHandler :: Maybe Text -> CreateWebhookForm -> AppM (Html ())
createWebhookHandler hx form = do
  secret <- liftIO generateWebhookSecret
  outcome <- withConnEnv (steps secret)
  either (throwError . uncurry htmlStatus) pure outcome
  where
    eventTypeSet :: Set WebhookEventType
    eventTypeSet = Set.fromList (mapMaybe textEnumFromText form.eventTypes)

    steps :: Text -> ConnM (Either (Int, Html ()) (Html ()))
    steps secret = do
      inserted <- db (\conn -> Webhook.insertWebhook conn form.webhookName form.targetUrl eventTypeSet secret)
      case inserted of
        Left err -> do
          html <- renderFragment hx (Just (domainErrorText err)) Nothing Nothing Nothing
          pure (Left (422, html))
        Right _webhook -> Right <$> renderFragment hx Nothing (Just "Webhook created.") Nothing (Just secret)

-- | A fresh 256-bit CSPRNG hex secret (two 'Data.UUID.V4.nextRandom'
-- values, hyphens stripped and concatenated — 64 lowercase hex chars)
-- — the bare-secret counterpart to 'Api.Auth.Token.generateRawToken'’s
-- @bt_pat_...@-prefixed one; matches migration
-- @0002_api_tokens_and_webhooks.sql@'s own @CHECK (length(secret_hex) = 64)@.
generateWebhookSecret :: IO Text
generateWebhookSecret = do
  a <- nextRandom
  b <- nextRandom
  pure (stripHyphens (UUID.toText a) <> stripHyphens (UUID.toText b))
  where
    stripHyphens = Text.filter (/= '-')

toggleWebhookHandler :: Maybe Text -> WebhookId -> AppM (Html ())
toggleWebhookHandler hx wid = withConnEnv $ do
  conn <- askDbConn
  liftIO (Webhook.toggleWebhookEnabled conn wid)
  renderFragment hx Nothing (Just "Webhook updated.") Nothing Nothing

deleteWebhookHandler :: Maybe Text -> WebhookId -> AppM (Html ())
deleteWebhookHandler hx wid = withConnEnv $ do
  conn <- askDbConn
  liftIO (Webhook.deleteWebhook conn wid)
  renderFragment hx Nothing (Just "Webhook deleted.") Nothing Nothing

-- | A plain (non-HTMX) request gets a full page back — the
-- progressive-enhancement fallback for when HTMX didn't load — an
-- HTMX request gets just the @#settings-content@ fragment it's about
-- to swap in (hx-swap="morph:outerHTML"); see
-- 'Api.View.Common.pageOrFragmentWithStrip'. @newRawToken@\/@newWebhookSecret@:
-- see 'Api.View.Settings.settingsContent'’s own Haddock.
renderFragment :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ConnM (Html ())
renderFragment hx err successMsg newRawToken newWebhookSecret = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  -- AUDIT-47: all three reads now share one 'Db.Tx.ReadTx', via
  -- 'Db.Webhook.loadSettingsPageSnapshot' (previously three separate,
  -- unsynchronized snapshots — a concurrent write could land between
  -- any two of them).
  ((settings, accounts, txs), tokens, webhooks) <- db Webhook.loadSettingsPageSnapshot
  let stripItems = buildAccountsStrip accounts txs
      ctx = RenderCtx {csrf, manifest, settings}
  pure
    ( runView
        ctx
        ( pageOrFragmentWithStrip
            (renderTargetFromHx hx)
            "Settings"
            stripItems
            ( settingsContent
                SettingsPageView
                  { err = err
                  , successMsg = successMsg
                  , tokens = tokens
                  , newRawToken = OneTimeSecret <$> newRawToken
                  , webhooks = webhooks
                  , newWebhookSecret = OneTimeSecret <$> newWebhookSecret
                  }
            )
        )
    )

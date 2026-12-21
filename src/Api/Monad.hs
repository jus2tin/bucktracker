-- | The handler monad: 'ReaderT' 'AppEnv' over Servant's 'Handler' (see
-- CLAUDE.md "Error handling" and DECISIONS.md §2) — handlers can be
-- tested this way without a running server, by supplying your own
-- 'AppEnv' and calling 'runAppM'.
--
-- MTL `Has*` `ReaderT`\/`ExceptT` pattern (Option B,
-- @docs\/phases\/mtl-has-reader-pattern-spec.md@, simplified AUDIT-39):
-- a request-scoped 'ConnEnv' embeds the whole boot-time 'AppEnv'
-- alongside its own 'DbConn', and the single 'HasAppEnv' class (not one
-- class per field) is all 'askCsrfToken'\/'askCreateBackup'\/
-- 'askDbPath'\/'askAssetManifest' need — polymorphic over any
-- 'MonadReader' environment that has an 'AppEnv' inside it ('AppM',
-- 'ConnM', 'Api.Monad.ActionM', or a future test environment) — instead of each
-- 'Api.*' module hand-rolling its own @runMutation@\/@hoistDb@ and
-- threading every one of 'AppEnv'’s fields through separately. 'db'\/
-- 'Api.Monad.dbE'\/'askDbConn' stay concrete to 'ConnEnv' (the one environment
-- that actually holds a checked-out 'DbConn'), preserving the
-- single-pool-checkout firewall exactly as before.
module Api.Monad
  ( AppEnv (..)
  , AppM
  , runAppM
  , withConn
  , HasAppEnv (..)
  , ConnEnv (..)
  , ConnM
  , ActionM
  , AppError (..)
  , askCsrfToken
  , askCreateBackup
  , askDbConn
  , askDbPath
  , askAssetManifest
  , askWebhookDispatcher
  , askLedgerEnv
  , ledger
  , db
  , dbE
  , withConnEnv
  , runConnMutation
  , localToday
  , resolveViewedMonth
  , RestoreFailureStatus (..)
  , restoreFailureStatusCode
  , htmlStatus
  ) where

import Api.Assets (AssetManifest)
import Api.Middleware (CsrfToken)
import Api.Multipart (ParsedMultipart)
import App.LedgerService (LedgerEnv (LedgerEnv))
import Control.Monad.Except (ExceptT, MonadError, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT, ask, asks, runReaderT)
import Data.Text (Text)
import Data.Time (Day)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import qualified Data.Vault.Lazy as Vault
import Db.Handle (DbConn, DbPool, withDbConn)
import Domain.Error (DomainError)
import Domain.Types (YearMonth, dayToYearMonth, parseYearMonth)
import Infra.Webhook (WebhookDispatcher)
import Lucid (Html, renderBS)
import Network.HTTP.Types (hContentType)
import Servant (Handler, ServerError (..), err400)

data AppEnv = AppEnv
  { appPool      :: DbPool
  , appStaticDir :: FilePath
    -- ^ Where the vendored, pinned static assets (Pico CSS, HTMX,
    -- Alpine.js, @app.js@) live on disk — resolved once at startup via
    -- @Paths_bucktracker.getDataDir@, the same mechanism already used
    -- for @migrations/@ (DECISIONS.md §7/§12). Served by 'Api.application'
    -- at @\/static\/*@.
  , appDbPath    :: FilePath
    -- ^ Track 7 Step T7-2: the configured SQLite file's own on-disk
    -- path (@Config.configDbPath@) — needed, read-only, by
    -- 'Api.Export'’s @\/export\/snapshot.db@ ('Db.Backup.backupTo'’s
    -- own @sourceDbPath@) and @\/export\/restore-json@
    -- ('Db.Archive.restoreLedgerArchive'’s own pre-restore backup).
    -- Never used to open a second, independent connection of its own —
    -- every read\/write still goes through the one 'DbConn' 'withConnEnv'
    -- already checked out of 'appPool'.
  , appPort      :: Int
    -- ^ The port Warp actually binds to — 'Api.Middleware's @Host@\/
    -- @Origin@ allowlists need it to accept @localhost:\<port\>@.
  , appCsrfToken :: CsrfToken
    -- ^ The one per-boot CSRF secret, generated once in @app\/Main.hs@
    -- (Track B §2.2).
  , appMultipartVaultKey :: Vault.Key ParsedMultipart
    -- ^ The 'Vault.Key' "Api.Middleware" stores an upload's one
    -- parse under, and 'Api.Import.requireMultipart' reads back (AUDIT-24) —
    -- generated once in @app\/Main.hs@ via 'Vault.newKey', so it stays
    -- ordinary 'IO' rather than an @unsafePerformIO@ top-level constant.
  , appCreateBackup :: Maybe (IO (Either Text FilePath))
    -- ^ Storage Decoupling Level 1 (DECOUPLE-02): the one, already-
    -- serialized backup action 'app\/Main.hs' wires up once at startup
    -- via 'Db.Backup.mkSerializedBackupAction', replacing the SQLite
    -- file path\/lock this used to leak onto 'AppEnv' directly.
    -- 'Nothing' for a backend with no file-level local backup of its
    -- own — 'Api.View.Accounts' hides the "Create Backup" control
    -- then, and 'Api.Accounts.createBackupHandler' no-ops on it.
  , appAssetManifest :: AssetManifest
    -- ^ MOD-4a: the boot-time @\/static\/*@ content hash map
    -- ('Api.Assets.loadAssetManifest', computed once in @app\/Main.hs@)
    -- — every @\<link\>@\/@\<script\>@ 'Api.Html.pageShell' renders
    -- goes through 'Api.Assets.assetUrl' with this.
  , appWebhookDispatcher :: WebhookDispatcher
    -- ^ Track 9 Step API-3: the non-blocking front end of
    -- 'Infra.Webhook.withWebhookWorker'’s delivery queue, wired up
    -- once in @app\/Main.hs@ (or 'Infra.Webhook.noopWebhookDispatcher'
    -- in test fixtures) — see 'askLedgerEnv'.
  }

newtype AppM a = AppM (ReaderT AppEnv Handler a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader AppEnv, MonadError ServerError)

runAppM :: AppEnv -> AppM a -> Handler a
runAppM env (AppM action) = runReaderT action env

-- | Borrow a connection from the pool for the duration of @action@ —
-- 'Api.*' never sees a raw 'Database.SQLite.Simple.Connection' at all,
-- only the opaque 'DbConn' (Storage Decoupling Level 1, DECOUPLE-02).
-- Kept exported for "Api.Import" (a raw WAI @Application@, with no
-- 'ConnM' of its own to run in) and for @test\/Api\/@ setups that still
-- want a bare connection.
withConn :: (DbConn -> IO a) -> AppM a
withConn action = do
  pool <- asks (.appPool)
  liftIO (withDbConn pool action)

-- | The one capability every environment below has: a way back to the
-- boot-time 'AppEnv' — 'AppM' trivially (it already *is* one), 'ConnM'\/
-- 'Api.Monad.ActionM' via 'connApp' (AUDIT-39, replacing the former one-class-
-- per-field @HasCsrfToken@\/@HasCreateBackup@\/@HasAssetManifest@\/
-- @HasDbPath@, none of which any 'Api.*' module ever needed in
-- isolation from the others).
class HasAppEnv env where
  getAppEnv :: env -> AppEnv

instance HasAppEnv AppEnv where
  getAppEnv = id

-- | Single-connection request context created once per HTTP request by
-- 'withConnEnv' (preserving Track B §1.4's one-pool-checkout rule):
-- the one 'DbConn' borrowed for this request, alongside the whole
-- 'AppEnv' it was borrowed from (AUDIT-39) — so a handler running in
-- 'ConnM'\/'Api.Monad.ActionM' has every boot-time capability 'AppM' does,
-- without 'ConnEnv' re-declaring one field per capability.
data ConnEnv = ConnEnv
  { connDb  :: DbConn
  , connApp :: AppEnv
  }

instance HasAppEnv ConnEnv where
  getAppEnv = (.connApp)

-- | The request-scoped monad every mutation\/read handler below runs
-- in once it has checked out its one 'DbConn' via 'withConnEnv'.
type ConnM = ReaderT ConnEnv IO

-- | 'ConnM' plus linear @ExceptT@ error short-circuiting — a mutating
-- handler's validation pipeline runs here, so a 'throwError' anywhere
-- in the chain skips straight to 'runConnMutation'’s @onOutcome@.
type ActionM = ExceptT AppError ConnM

-- | Every error an 'Api.Monad.ActionM' pipeline can short-circuit on (AUDIT-40):
-- a plain form/parse message at the HTTP edge ('ErrForm', never seen
-- outside 'Api.*'), or a structured 'Domain.Error.DomainError' surfaced by 'Api.Monad.dbE'
-- from a 'Db.*' write. Kept as a sum rather than flattening both to
-- 'Text' at the 'Api.Monad.dbE' call site itself, so a page-specific override
-- (e.g. 'Api.Transactions.reconciledErrorText') can still pattern-match
-- the original 'Domain.Error.DomainError' constructor at its own @onOutcome@
-- rendering boundary, ahead of Track 9's @200@\/@422@ split.
data AppError
  = ErrForm Text
  | ErrDomain DomainError
  deriving stock (Eq, Show)

-- | The current boot's CSRF secret — see 'appCsrfToken'.
askCsrfToken :: (MonadReader env m, HasAppEnv env) => m CsrfToken
askCsrfToken = asks ((.appCsrfToken) . getAppEnv)

-- | The one backup action, if this backend has one — see
-- 'appCreateBackup'.
askCreateBackup :: (MonadReader env m, HasAppEnv env) => m (Maybe (IO (Either Text FilePath)))
askCreateBackup = asks ((.appCreateBackup) . getAppEnv)

-- | The configured SQLite file's own on-disk path — see 'appDbPath'.
askDbPath :: (MonadReader env m, HasAppEnv env) => m FilePath
askDbPath = asks ((.appDbPath) . getAppEnv)

-- | The boot-time @\/static\/*@ content hash map — see 'appAssetManifest'.
askAssetManifest :: (MonadReader env m, HasAppEnv env) => m AssetManifest
askAssetManifest = asks ((.appAssetManifest) . getAppEnv)

-- | The current boot's webhook dispatcher — see 'appWebhookDispatcher'.
-- Commands get it through 'askLedgerEnv'.
askWebhookDispatcher :: (MonadReader env m, HasAppEnv env) => m WebhookDispatcher
askWebhookDispatcher = asks ((.appWebhookDispatcher) . getAppEnv)

-- | This request's 'LedgerEnv', on its one checked-out connection.
-- @viewedMonth@ is the month the response renders.
askLedgerEnv :: MonadReader ConnEnv m => YearMonth -> m LedgerEnv
askLedgerEnv viewedMonth = LedgerEnv <$> askDbConn <*> askWebhookDispatcher <*> pure viewedMonth

-- | 'Api.Monad.dbE' for an "App.LedgerService" command.
ledger
  :: (MonadIO m, MonadReader ConnEnv m, MonadError AppError m)
  => YearMonth
  -> (LedgerEnv -> ExceptT DomainError IO a)
  -> m a
ledger viewedMonth command = do
  env <- askLedgerEnv viewedMonth
  either (throwError . ErrDomain) pure =<< liftIO (runExceptT (command env))

-- | The connection checked out for this request — see 'connDb'. Stays
-- concrete to 'ConnEnv' (AUDIT-39), the one environment that actually
-- holds a checked-out 'DbConn' — unlike the capabilities above, no
-- 'Api.*' module ever needs this one from plain 'AppM'.
askDbConn :: MonadReader ConnEnv m => m DbConn
askDbConn = asks (.connDb)

-- | Run a plain @Db.*@ query or action against the checked-out 'DbConn'
-- without repeating @askDbConn@ + @liftIO@ at every handler call site.
-- Maps 1:1 to a future @withStore@ combinator in Level 2.
db :: (MonadIO m, MonadReader ConnEnv m) => (DbConn -> IO a) -> m a
db f = askDbConn >>= liftIO . f

-- | Run a fallible @Db.*@ action returning @IO (Either DomainError a)@
-- against the checked-out 'DbConn', wrapping any 'Domain.Error.DomainError' as
-- 'ErrDomain' in the active @MonadError AppError@ stack (AUDIT-40) —
-- callers that need a page-specific wording override apply it at their
-- own @onOutcome@ rendering boundary instead of here (see
-- 'Api.Transactions.reconciledErrorText').
dbE
  :: (MonadIO m, MonadReader ConnEnv m, MonadError AppError m)
  => (DbConn -> IO (Either DomainError a))
  -> m a
dbE f = do
  conn <- askDbConn
  result <- liftIO (f conn)
  either (throwError . ErrDomain) pure result

-- | Checks out exactly one 'DbConn' from 'appPool' for the duration
-- of @action@, pairing it with the whole 'AppEnv' it came from in
-- 'ConnEnv' (AUDIT-39).
withConnEnv :: ConnM a -> AppM a
withConnEnv action = do
  env <- ask
  liftIO $ withDbConn env.appPool $ \conn ->
    runReaderT action (ConnEnv conn env)

-- | Shared entry point for HTMX/HTML mutations running inside one
-- 'withConnEnv' checkout with linear 'ExceptT AppError' error
-- short-circuiting.
runConnMutation :: (Either AppError a -> ConnM b) -> ActionM a -> AppM b
runConnMutation onOutcome action =
  withConnEnv (runExceptT action >>= onOutcome)

-- | Today's date in the system's *local* timezone, not UTC
-- (@getCurrentTime@/@utctDay@ alone) — a user west of UTC (anywhere in
-- the Americas, say) could otherwise see "today" roll over several
-- hours early or late (Track A Step 5, S-4). Generalized to 'MonadIO'
-- (MTL-01) so callers in 'AppM', 'ConnM', 'Api.Monad.ActionM', or plain 'IO' call
-- it directly without manual 'liftIO'.
localToday :: MonadIO m => m Day
localToday = liftIO (localDay . zonedTimeToLocalTime <$> getZonedTime)

-- | @?month=YYYY-MM@ if present and valid, otherwise today's local
-- month — never an error either way: an unparseable or missing
-- @?month=@ just falls back, exactly as if it had been omitted.
-- Shared by "Api.Budget" and "Api.Transactions", the two pages with
-- month navigation (Track A Step 5, S-4). Generalized to 'MonadIO' —
-- see 'localToday'.
resolveViewedMonth :: MonadIO m => Maybe Text -> m YearMonth
resolveViewedMonth monthParam = case monthParam >>= parseYearMonth of
  Just ym -> pure ym
  Nothing -> dayToYearMonth <$> localToday

-- | The honest HTTP status behind a rejected GDPR restore\/erase
-- action (AUDIT-45) — 'Api.Export.restoreSteps' and
-- 'Api.Settings.eraseLedgerHandler' both short-circuit through an
-- @ExceptT (RestoreFailureStatus, Html ())@ rather than a bare 'Int',
-- so every reject site names one of exactly three outcomes instead of
-- a magic number a reviewer has to cross-reference against
-- 'restoreFailureStatusCode' by hand. Closed (no wildcard caller could
-- silently keep compiling against a status that no longer exists).
data RestoreFailureStatus
  = -- | The request itself never got far enough to touch the database:
    -- a missing\/wrong confirmation phrase, a missing upload, or a
    -- file that doesn't even parse as a Bucktracker archive.
    RestoreBadRequest
  | -- | The request parsed, but the archive\/erase it names can't be
    -- applied as-is (a tampered\/invalid archive, a non-empty restore
    -- target, a wrong confirmation phrase on erase).
    RestoreUnprocessable
  | -- | The request was valid, but the server-side step that must
    -- happen first (the pre-restore backup, the @WAL@ checkpoint)
    -- failed — the caller's own data was never touched.
    RestoreServerError
  deriving stock (Eq, Show)

-- | The one place a 'RestoreFailureStatus' becomes an actual HTTP
-- status code.
restoreFailureStatusCode :: RestoreFailureStatus -> Int
restoreFailureStatusCode RestoreBadRequest = 400
restoreFailureStatusCode RestoreUnprocessable = 422
restoreFailureStatusCode RestoreServerError = 503

-- | Overrides a plain @Post '[HTML] (Html ())@ route's status code
-- away from the @200@ Servant would otherwise send — the same
-- lightweight mechanism 'Api.Import.importCommitHandler' and
-- 'Api.Export.exportRestoreJsonHandler' already used for their own
-- non-200 responses (AUDIT-45: now shared, rather than each handler
-- re-deriving its own 'Servant.ServerError'-override literal), so a
-- route can return an honest status (most often @422@, on a
-- validation failure) without adopting 'Servant.API.UVerb'.
htmlStatus :: Int -> Html () -> ServerError
htmlStatus code html =
  err400
    { errHTTPCode = code
    , errBody = renderBS html
    , errHeaders = [(hContentType, "text/html; charset=utf-8")]
    }

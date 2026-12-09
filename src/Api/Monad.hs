-- | The handler monad: 'ReaderT' 'AppEnv' over Servant's 'Handler' (see
-- CLAUDE.md "Error handling" and DECISIONS.md §2) — handlers can be
-- tested this way without a running server, by supplying your own
-- 'AppEnv' and calling 'runAppM'.
--
-- MTL `Has*` `ReaderT`\/`ExceptT` pattern (Option B,
-- @docs\/phases\/mtl-has-reader-pattern-spec.md@): a request-scoped
-- 'ConnEnv' carries exactly the capabilities ('HasDbConn',
-- 'HasCsrfToken', 'HasCreateBackup') a handler needs, and
-- 'askCsrfToken'\/'askCreateBackup'\/'askDbConn'\/'db'\/'dbE' are
-- polymorphic over any 'MonadReader' environment that has them —
-- 'AppM', 'ConnM', 'ActionM', or a future test environment — instead of
-- each 'Api.*' module hand-rolling its own @runMutation@\/@hoistDb@ and
-- threading 'DbConn'\/'CsrfToken'\/@canBackUp@ through every call.
module Api.Monad
  ( AppEnv (..)
  , AppM
  , runAppM
  , withConn
  , HasCsrfToken (..)
  , HasCreateBackup (..)
  , HasDbConn (..)
  , HasDbPath (..)
  , HasAssetManifest (..)
  , ConnEnv (..)
  , ConnM
  , ActionM
  , askCsrfToken
  , askCreateBackup
  , askDbConn
  , askDbPath
  , askAssetManifest
  , db
  , dbE
  , withConnEnv
  , runConnMutation
  , localToday
  , resolveViewedMonth
  ) where

import Api.Assets (AssetManifest)
import Api.Middleware (CsrfToken)
import Control.Monad.Except (ExceptT, MonadError, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT, ask, asks, runReaderT)
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import Data.Time (Day)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import qualified Data.Vault.Lazy as Vault
import Db.Handle (DbConn, DbPool, withDbConn)
import Domain.Error (DomainError)
import Domain.Types (YearMonth, dayToYearMonth, parseYearMonth)
import qualified Network.Wai.Parse as WaiParse
import Servant (Handler, ServerError)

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
    -- 'Api.Export''s @\/export\/snapshot.db@ ('Db.Backup.backupToConn''s
    -- own @sourceDbPath@) and @\/export\/restore-json@
    -- ('Db.Archive.restoreLedgerArchiveConn''s own pre-restore backup).
    -- Never used to open a second, independent connection of its own —
    -- every read\/write still goes through the one 'DbConn' 'withConnEnv'
    -- already checked out of 'appPool'.
  , appPort      :: Int
    -- ^ The port Warp actually binds to — 'Api.Middleware's @Host@\/
    -- @Origin@ allowlists need it to accept @localhost:\<port\>@.
  , appCsrfToken :: CsrfToken
    -- ^ The one per-boot CSRF secret, generated once in @app\/Main.hs@
    -- (Track B §2.2).
  , appMultipartVaultKey :: Vault.Key ([WaiParse.Param], [WaiParse.File LBS.ByteString])
    -- ^ The 'Vault.Key' "Api.Middleware" caches its own one-shot
    -- multipart parse under, and "Api.Import" reads back (AUDIT-24) —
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
  }

newtype AppM a = AppM (ReaderT AppEnv Handler a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader AppEnv, MonadError ServerError)

runAppM :: AppEnv -> AppM a -> Handler a
runAppM env (AppM action) = runReaderT action env

-- | Borrow a connection from the pool for the duration of @action@ —
-- 'Api.*' never sees a raw 'Database.SQLite.Simple.Connection' at all,
-- only the opaque 'DbConn' (Storage Decoupling Level 1, DECOUPLE-02).
-- Kept exported for "Api.Import" (a raw WAI 'Application', with no
-- 'ConnM' of its own to run in) and for @test\/Api\/@ setups that still
-- want a bare connection.
withConn :: (DbConn -> IO a) -> AppM a
withConn action = do
  pool <- asks appPool
  liftIO (withDbConn pool action)

-- | Environment capabilities readable by 'AppM', 'ConnM', and
-- 'ActionM' (and any future test environment) via 'MonadReader' —
-- see the module header.
class HasCsrfToken env where
  getCsrfToken :: env -> CsrfToken

class HasCreateBackup env where
  getCreateBackup :: env -> Maybe (IO (Either Text FilePath))

class HasDbConn env where
  getDbConn :: env -> DbConn

class HasDbPath env where
  getDbPath :: env -> FilePath

class HasAssetManifest env where
  getAssetManifest :: env -> AssetManifest

instance HasCsrfToken AppEnv where
  getCsrfToken = appCsrfToken

instance HasCreateBackup AppEnv where
  getCreateBackup = appCreateBackup

instance HasAssetManifest AppEnv where
  getAssetManifest = appAssetManifest

-- | Single-connection request context created once per HTTP request by
-- 'withConnEnv' (preserving Track B §1.4's one-pool-checkout rule).
data ConnEnv = ConnEnv
  { connDb            :: DbConn
  , connDbPath        :: FilePath
  , connCsrfToken     :: CsrfToken
  , connCreateBackup  :: Maybe (IO (Either Text FilePath))
  , connAssetManifest :: AssetManifest
  }

instance HasDbConn ConnEnv where
  getDbConn = connDb

instance HasDbPath ConnEnv where
  getDbPath = connDbPath

instance HasCsrfToken ConnEnv where
  getCsrfToken = connCsrfToken

instance HasCreateBackup ConnEnv where
  getCreateBackup = connCreateBackup

instance HasAssetManifest ConnEnv where
  getAssetManifest = connAssetManifest

-- | The request-scoped monad every mutation\/read handler below runs
-- in once it has checked out its one 'DbConn' via 'withConnEnv'.
type ConnM = ReaderT ConnEnv IO

-- | 'ConnM' plus linear 'ExceptT' error short-circuiting — a mutating
-- handler's validation pipeline runs here, so a 'throwError' anywhere
-- in the chain skips straight to 'runConnMutation''s @onOutcome@.
type ActionM = ExceptT Text ConnM

-- | The current boot's CSRF secret — see 'appCsrfToken'\/'connCsrfToken'.
askCsrfToken :: (MonadReader env m, HasCsrfToken env) => m CsrfToken
askCsrfToken = asks getCsrfToken

-- | The one backup action, if this backend has one — see
-- 'appCreateBackup'\/'connCreateBackup'.
askCreateBackup :: (MonadReader env m, HasCreateBackup env) => m (Maybe (IO (Either Text FilePath)))
askCreateBackup = asks getCreateBackup

-- | The connection checked out for this request — see 'connDb'.
askDbConn :: (MonadReader env m, HasDbConn env) => m DbConn
askDbConn = asks getDbConn

-- | The configured SQLite file's own on-disk path — see 'appDbPath'\/'connDbPath'.
askDbPath :: (MonadReader env m, HasDbPath env) => m FilePath
askDbPath = asks getDbPath

-- | The boot-time @\/static\/*@ content hash map — see
-- 'appAssetManifest'\/'connAssetManifest'.
askAssetManifest :: (MonadReader env m, HasAssetManifest env) => m AssetManifest
askAssetManifest = asks getAssetManifest

-- | Run a plain @Db.*@ query or action against the checked-out 'DbConn'
-- without repeating @askDbConn@ + @liftIO@ at every handler call site.
-- Maps 1:1 to a future @withStore@ combinator in Level 2.
db :: (MonadIO m, MonadReader env m, HasDbConn env) => (DbConn -> IO a) -> m a
db f = askDbConn >>= liftIO . f

-- | Run a fallible @Db.*@ action returning @IO (Either DomainError a)@
-- against the checked-out 'DbConn', mapping 'DomainError' into the
-- active @MonadError Text@ stack via @toText@.
dbE
  :: (MonadIO m, MonadReader env m, HasDbConn env, MonadError Text m)
  => (DomainError -> Text)
  -> (DbConn -> IO (Either DomainError a))
  -> m a
dbE toText f = do
  conn <- askDbConn
  result <- liftIO (f conn)
  either throwError pure (first toText result)

-- | Checks out exactly one 'DbConn' from 'appPool' for the duration
-- of @action@, packing it alongside CSRF/backup capabilities into 'ConnEnv'.
withConnEnv :: ConnM a -> AppM a
withConnEnv action = do
  env <- ask
  liftIO $ withDbConn (appPool env) $ \conn ->
    runReaderT
      action
      ConnEnv
        { connDb = conn
        , connDbPath = appDbPath env
        , connCsrfToken = appCsrfToken env
        , connCreateBackup = appCreateBackup env
        , connAssetManifest = appAssetManifest env
        }

-- | Shared entry point for HTMX/HTML mutations running inside one
-- 'withConnEnv' checkout with linear 'ExceptT Text' error short-circuiting.
runConnMutation :: (Either Text a -> ConnM b) -> ActionM a -> AppM b
runConnMutation onOutcome action =
  withConnEnv (runExceptT action >>= onOutcome)

-- | Today's date in the system's *local* timezone, not UTC
-- ('getCurrentTime'/'utctDay' alone) — a user west of UTC (anywhere in
-- the Americas, say) could otherwise see "today" roll over several
-- hours early or late (Track A Step 5, S-4). Generalized to 'MonadIO'
-- (MTL-01) so callers in 'AppM', 'ConnM', 'ActionM', or plain 'IO' call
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

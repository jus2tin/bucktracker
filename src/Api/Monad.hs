-- | The handler monad: 'ReaderT' 'AppEnv' over Servant's 'Handler' (see
-- CLAUDE.md "Error handling" and DECISIONS.md §2) — handlers can be
-- tested this way without a running server, by supplying your own
-- 'AppEnv' and calling 'runAppM'.
module Api.Monad
  ( AppEnv (..)
  , AppM
  , runAppM
  , withConn
  , askCsrfToken
  , askCreateBackup
  , localToday
  , resolveViewedMonth
  ) where

import Api.Middleware (CsrfToken)
import Control.Monad.Except (MonadError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT, asks, runReaderT)
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import Data.Time (Day)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import qualified Data.Vault.Lazy as Vault
import Db.Handle (DbConn, DbPool, withDbConn)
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
  }

newtype AppM a = AppM (ReaderT AppEnv Handler a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader AppEnv, MonadError ServerError)

runAppM :: AppEnv -> AppM a -> Handler a
runAppM env (AppM action) = runReaderT action env

-- | Borrow a connection from the pool for the duration of @action@ —
-- 'Api.*' never sees a raw 'Database.SQLite.Simple.Connection' at all,
-- only the opaque 'DbConn' (Storage Decoupling Level 1, DECOUPLE-02).
withConn :: (DbConn -> IO a) -> AppM a
withConn action = do
  pool <- asks appPool
  liftIO (withDbConn pool action)

-- | The current boot's CSRF secret — see 'appCsrfToken'.
askCsrfToken :: AppM CsrfToken
askCsrfToken = asks appCsrfToken

-- | The one backup action, if this backend has one — see
-- 'appCreateBackup'.
askCreateBackup :: AppM (Maybe (IO (Either Text FilePath)))
askCreateBackup = asks appCreateBackup

-- | Today's date in the system's *local* timezone, not UTC
-- ('getCurrentTime'/'utctDay' alone) — a user west of UTC (anywhere in
-- the Americas, say) could otherwise see "today" roll over several
-- hours early or late (Track A Step 5, S-4). Plain 'IO', not 'AppM'
-- (Track B §1.4): every handler now does its own single 'withConn' per
-- request and runs its whole body — including this — inside that one
-- 'IO' callback, rather than opening a connection just to reach an
-- 'AppM' action that never needed one.
localToday :: IO Day
localToday = localDay . zonedTimeToLocalTime <$> getZonedTime

-- | @?month=YYYY-MM@ if present and valid, otherwise today's local
-- month — never an error either way: an unparseable or missing
-- @?month=@ just falls back, exactly as if it had been omitted.
-- Shared by "Api.Budget" and "Api.Transactions", the two pages with
-- month navigation (Track A Step 5, S-4). Plain 'IO' — see 'localToday'.
resolveViewedMonth :: Maybe Text -> IO YearMonth
resolveViewedMonth monthParam = case monthParam >>= parseYearMonth of
  Just ym -> pure ym
  Nothing -> dayToYearMonth <$> localToday

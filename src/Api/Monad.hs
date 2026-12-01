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
  , askDbPath
  , localToday
  , resolveViewedMonth
  ) where

import Api.Middleware (CsrfToken)
import Control.Monad.Except (MonadError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT, asks, runReaderT)
import qualified Data.Vault.Lazy as Vault
import Data.Pool (Pool)
import Data.Text (Text)
import Data.Time (Day)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import Database.SQLite.Simple (Connection)
import qualified Db.Pool as Pool
import Domain.Types (YearMonth, dayToYearMonth, parseYearMonth)
import qualified Network.Wai.Parse as WaiParse
import qualified Data.ByteString.Lazy as LBS
import Servant (Handler, ServerError)

data AppEnv = AppEnv
  { appPool      :: Pool Connection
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
  , appDbPath :: FilePath
    -- ^ The SQLite file 'appPool' is connected to — needed by the
    -- @POST \/accounts\/backup@ handler (Track B §3.2), which calls
    -- 'Db.Backup.createTimestampedBackup' directly on it rather than
    -- taking any path from the request (there is no path parameter to
    -- validate: path traversal is eliminated by construction).
  , appMultipartVaultKey :: Vault.Key ([WaiParse.Param], [WaiParse.File LBS.ByteString])
    -- ^ The 'Vault.Key' "Api.Middleware" caches its own one-shot
    -- multipart parse under, and "Api.Import" reads back (AUDIT-24) —
    -- generated once in @app\/Main.hs@ via 'Vault.newKey', so it stays
    -- ordinary 'IO' rather than an @unsafePerformIO@ top-level constant.
  }

newtype AppM a = AppM (ReaderT AppEnv Handler a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader AppEnv, MonadError ServerError)

runAppM :: AppEnv -> AppM a -> Handler a
runAppM env (AppM action) = runReaderT action env

-- | Borrow a connection from the pool for the duration of @action@ (see
-- Db.Pool: repository functions always work with a plain 'Connection',
-- never with the 'Pool' itself).
withConn :: (Connection -> IO a) -> AppM a
withConn action = do
  pool <- asks appPool
  liftIO (Pool.withConnection pool action)

-- | The current boot's CSRF secret — see 'appCsrfToken'.
askCsrfToken :: AppM CsrfToken
askCsrfToken = asks appCsrfToken

-- | The SQLite file in use — see 'appDbPath'.
askDbPath :: AppM FilePath
askDbPath = asks appDbPath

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

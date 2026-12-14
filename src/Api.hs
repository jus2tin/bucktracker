-- | The combined Servant API and the WAI 'Application' that Warp runs.
module Api
  ( application
  ) where

import Data.Text.Encoding (encodeUtf8)
import Lucid (Html)
import Network.Wai.Application.Static (defaultWebAppSettings, ssMaxAge)
import Network.Wai.Middleware.Gzip (defaultGzipSettings, gzip)
import Servant
import Servant.HTML.Lucid (HTML)
import WaiAppStatic.Types (MaxAge (NoMaxAge))

import Api.Accounts (AccountsApi, accountsServer)
import Api.Budget (BudgetApi, budgetServer)
import Api.Categories (CategoriesApi, categoriesServer)
import Api.Export (ExportApi, exportServer)
import Api.Forecast (ForecastApi, forecastServer)
import Api.Import (ImportApi, MultipartVaultKey (..), importServer)
import Api.Middleware (SecurityConfig (..), securityMiddleware, staticCacheMiddleware)
import Api.Monad (AppEnv (appCsrfToken, appMultipartVaultKey, appPort, appStaticDir), AppM, runAppM, withConn)
import Api.Recurring (RecurringApi, recurringServer)
import Api.Reports (ReportsApi, reportsServer)
import Api.Settings (SettingsApi, settingsServer)
import Api.Transactions (TransactionsApi, transactionsServer)
import Api.V1 (V1Api, v1Server)
import qualified Db.Settings as Db
import Domain.Settings (UserSettings (..), defaultLandingToText)

type RootApi =
  Get '[HTML] (Html ())
    :<|> AccountsApi
    :<|> CategoriesApi
    :<|> TransactionsApi
    :<|> BudgetApi
    :<|> RecurringApi
    :<|> ReportsApi
    :<|> ForecastApi
    :<|> ImportApi
    :<|> ExportApi
    :<|> SettingsApi
    :<|> V1Api
    :<|> "static" :> Raw

rootApi :: Proxy RootApi
rootApi = Proxy

-- | The @"static" :> Raw@ branch needs 'appStaticDir' from the
-- 'AppEnv', so unlike the other (env-independent) sub-servers, this one
-- has to be built per-request-environment rather than once as a plain
-- top-level value.
--
-- Deliberately 'serveDirectoryWith' with 'NoMaxAge', not the
-- 'serveDirectoryWebApp' default (a blanket one-year
-- @Cache-Control: max-age@ regardless of the request) — @wai-app-static@
-- itself has no idea whether a given request's URL carries MOD-4a's
-- own @?v=\<8hex>@ content-hash suffix ('Api.Assets.AssetManifest'),
-- so that decision instead lives in 'Api.Middleware.staticCacheMiddleware',
-- 'fmap'ped over the @Raw@ handler (@'Tagged' m 'Application'@'s own
-- 'Functor' instance): @immutable@ for a hashed URL, @no-cache@
-- otherwise, so every un-hashed load still revalidates.
server :: AppEnv -> ServerT RootApi AppM
server env =
  rootHandler
    :<|> accountsServer
    :<|> categoriesServer
    :<|> transactionsServer
    :<|> budgetServer
    :<|> recurringServer
    :<|> reportsServer
    :<|> forecastServer
    :<|> importServer
    :<|> exportServer
    :<|> settingsServer
    :<|> v1Server
    :<|> fmap staticCacheMiddleware (serveDirectoryWith (defaultWebAppSettings (appStaticDir env)) {ssMaxAge = NoMaxAge})

-- | "/" redirects to the user's own chosen landing page (Track
-- Settings SET-1, default @\/budget@ — see
-- 'Domain.Settings.defaultUserSettings').
rootHandler :: AppM (Html ())
rootHandler = do
  landing <- withConn (fmap (defaultLandingToText . (.defaultLanding)) . Db.getUserSettings)
  throwError err303 {errHeaders = [("Location", encodeUtf8 landing)]}

-- | Wraps the Servant 'Application' directly in 'securityMiddleware'
-- (Track B §2.2) so @app\/Main.hs@ and every @test\/Api\/*@ spec
-- exercise the exact same middleware stack — wrapping inside
-- 'application' rather than only in @app\/Main.hs@ is what guarantees
-- that. @gzip defaultGzipSettings@ (MOD-4a; @defaultGzipSettings@, not
-- the now-deprecated @def@, which @-Werror@ would otherwise reject)
-- sits *inside* 'securityMiddleware', not outside it: 'securityMiddleware'
-- composes its own response-header layer outermost
-- (@securityHeadersMiddleware . hostAllowlistMiddleware ... .
-- csrfAndBodyLimitMiddleware ...@), so the CSP\/@X-Content-Type-
-- Options@\/@Referrer-Policy@\/@X-Frame-Options@ headers it adds still
-- land on every response, compressed or not — nesting it the other
-- way around would let @gzip@'s own response construction bypass that
-- layer entirely.
application :: AppEnv -> Application
application env =
  securityMiddleware
    SecurityConfig
      { secPort = appPort env
      , secCsrfToken = appCsrfToken env
      , secMultipartVaultKey = appMultipartVaultKey env
      }
    (gzip defaultGzipSettings (serveWithContext rootApi context (hoistServerWithContext rootApi contextProxy (runAppM env) (server env))))
  where
    -- | 'Api.Import.VaultMultipart' reads this through 'Servant.Context'
    -- (MOD-3b) rather than as a type parameter, since the actual
    -- 'Data.Vault.Lazy.Key' value is only known once, at boot, from
    -- 'Api.Monad.appMultipartVaultKey' — not something expressible at
    -- the type level.
    context = MultipartVaultKey (appMultipartVaultKey env) :. EmptyContext
    contextProxy = Proxy :: Proxy '[MultipartVaultKey]

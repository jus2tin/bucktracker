-- | The combined Servant API and the WAI 'Application' that Warp runs.
module Api
  ( application
  ) where

import Lucid (Html)
import Network.Wai.Application.Static (defaultWebAppSettings, ssMaxAge)
import Servant
import Servant.HTML.Lucid (HTML)
import WaiAppStatic.Types (MaxAge (NoMaxAge))

import Api.Accounts (AccountsApi, accountsServer)
import Api.Budget (BudgetApi, budgetServer)
import Api.Categories (CategoriesApi, categoriesServer)
import Api.Import (ImportApi, MultipartVaultKey (..), importServer)
import Api.Middleware (SecurityConfig (..), securityMiddleware, staticNoCacheMiddleware)
import Api.Monad (AppEnv (appCsrfToken, appMultipartVaultKey, appPort, appStaticDir), AppM, runAppM)
import Api.Recurring (RecurringApi, recurringServer)
import Api.Reports (ReportsApi, reportsServer)
import Api.Transactions (TransactionsApi, transactionsServer)

type RootApi =
  Get '[HTML] (Html ())
    :<|> AccountsApi
    :<|> CategoriesApi
    :<|> TransactionsApi
    :<|> BudgetApi
    :<|> RecurringApi
    :<|> ReportsApi
    :<|> ImportApi
    :<|> "static" :> Raw

rootApi :: Proxy RootApi
rootApi = Proxy

-- | The @"static" :> Raw@ branch needs 'appStaticDir' from the
-- 'AppEnv', so unlike the other (env-independent) sub-servers, this one
-- has to be built per-request-environment rather than once as a plain
-- top-level value.
--
-- Deliberately 'serveDirectoryWith' with 'NoMaxAge', not the
-- 'serveDirectoryWebApp' default (a one-year @Cache-Control: max-age@)
-- — these files have no content hash in their names, and change every
-- time a Track A step touches @static/app.js@; a year-long browser
-- cache silently kept serving a stale script past several rebuilds
-- during Step 4's own live-browser verification (ARCHITECTURE.md
-- "Static assets"). 'NoMaxAge' alone only omits the header, which
-- still leaves a browser free to cache heuristically — 'fmap'ping
-- 'Api.Middleware.staticNoCacheMiddleware' over the @Raw@ handler
-- (@'Tagged' m 'Application'@'s own 'Functor' instance) explicitly
-- sends @Cache-Control: no-cache@ instead, so every load revalidates.
server :: AppEnv -> ServerT RootApi AppM
server env =
  rootHandler
    :<|> accountsServer
    :<|> categoriesServer
    :<|> transactionsServer
    :<|> budgetServer
    :<|> recurringServer
    :<|> reportsServer
    :<|> importServer
    :<|> fmap staticNoCacheMiddleware (serveDirectoryWith (defaultWebAppSettings (appStaticDir env)) {ssMaxAge = NoMaxAge})

-- | "/" redirects to "/budget", the closest thing to a dashboard today.
rootHandler :: AppM (Html ())
rootHandler = throwError err303 {errHeaders = [("Location", "/budget")]}

-- | Wraps the Servant 'Application' directly in 'securityMiddleware'
-- (Track B §2.2) so @app\/Main.hs@ and every @test\/Api\/*@ spec
-- exercise the exact same middleware stack — wrapping inside
-- 'application' rather than only in @app\/Main.hs@ is what guarantees
-- that.
application :: AppEnv -> Application
application env =
  securityMiddleware
    SecurityConfig
      { secPort = appPort env
      , secCsrfToken = appCsrfToken env
      , secMultipartVaultKey = appMultipartVaultKey env
      }
    (serveWithContext rootApi context (hoistServerWithContext rootApi contextProxy (runAppM env) (server env)))
  where
    -- | 'Api.Import.VaultMultipart' reads this through 'Servant.Context'
    -- (MOD-3b) rather than as a type parameter, since the actual
    -- 'Data.Vault.Lazy.Key' value is only known once, at boot, from
    -- 'Api.Monad.appMultipartVaultKey' — not something expressible at
    -- the type level.
    context = MultipartVaultKey (appMultipartVaultKey env) :. EmptyContext
    contextProxy = Proxy :: Proxy '[MultipartVaultKey]

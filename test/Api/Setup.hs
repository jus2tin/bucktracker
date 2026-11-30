-- | Test helper, not a *Spec.hs. Builds a real 'Application' on a
-- fresh, temporary, file-backed SQLite db, through the exact same
-- 'Api.Middleware.securityMiddleware' stack @app\/Main.hs@ runs (Track
-- B §2.5).
--
-- Deliberately no @:memory:@ here (unlike 'Db.Setup.withTestDb'): the
-- Api layer goes through 'Db.Pool', and @:memory:@ is its own empty
-- database per connection — with a pool of more than one connection,
-- requests could therefore sometimes see a "different" database. A
-- temp file is exactly what the pool uses in production too.
--
-- Two harnesses:
--
--   * 'withRawTestApp' hands back the 'Application' completely
--     unwrapped, alongside the boot 'CsrfToken' — for
--     "Api.SecuritySpec", which needs to control every header itself
--     (missing @Host@, a forged @Origin@, a stale cookie, ...).
--   * 'withTestApp' wraps that in 'defaultLocalBrowserHeaders', a
--     test-only 'Middleware' that fills in @Host@\/@Cookie@\/
--     @X-CSRF-Token@ — whatever a real same-origin browser tab would
--     already be sending — only when the test didn't set them itself,
--     so every pre-existing spec keeps exercising its own business
--     logic through the real security stack without having to repeat
--     those three headers on every single request.
--
-- Both close their pool and delete their temp directory after every
-- @it@ block ('Control.Exception.bracket', nested so 'closePool'
-- always runs — and releases every Windows SQLite file lock — before
-- 'removePathForcibly' touches the directory it lived in).
module Api.Setup
  ( withTestApp
  , withRawTestApp
  , postHtmlFormHx
  ) where

import Api (application)
import Api.Middleware (CsrfToken (unCsrfToken), generateCsrfToken)
import Api.Monad (AppEnv (AppEnv))
import Control.Applicative ((<|>))
import Control.Exception (bracket)
import Data.Bifunctor (bimap)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding as TextEncoding
import Db.Pool (closePool, createPool)
import Network.HTTP.Types (hContentType, hCookie, methodPost)
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai (Application, Middleware, requestHeaderHost, requestHeaders)
import Network.Wai.Test (SResponse)
import Paths_bucktracker (getDataDir)
import System.Directory (createDirectory, getTemporaryDirectory, removeFile, removePathForcibly)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec (Spec, SpecWith, around)
import Test.Hspec.Wai (WaiSession, request)

-- | Matches the @Host@/@Origin@ allowlist every test request needs to
-- pass (Track B §2.3) — fixed, not read from 'Config', since tests
-- never actually bind a socket to this port.
testPort :: Int
testPort = 8080

-- | See the module header. Each call gets its own temp directory and
-- pool, both released before returning — even if @action@ throws.
withRawTestApp :: ((CsrfToken, Application) -> IO ()) -> IO ()
withRawTestApp action =
  bracket acquireDir removePathForcibly $ \dir ->
    bracket (createPool (dir </> "test.db")) closePool $ \pool -> do
      staticDir <- (</> "static") <$> getDataDir
      csrfToken <- generateCsrfToken
      let env = AppEnv pool staticDir testPort csrfToken (dir </> "test.db")
      action (csrfToken, application env)
  where
    -- 'openTempFile' (not 'System.Directory.createTempDirectory',
    -- unavailable here) for a guaranteed-unique name, then swapped for
    -- a same-named *directory* ('Db.Pool.createPool' itself creates
    -- the one remaining file, @test.db@): 'removeFile' before
    -- 'createDirectory' so the empty file 'openTempFile' leaves behind
    -- never collides with it.
    acquireDir = do
      tmpDir <- getTemporaryDirectory
      (path, handle) <- openTempFile tmpDir "bucktracker-api-test"
      hClose handle
      removeFile path
      createDirectory path
      pure path

-- | See the module header.
withTestApp :: SpecWith ((), Application) -> Spec
withTestApp =
  around $ \runExample ->
    withRawTestApp $ \(csrf, app) -> runExample ((), defaultLocalBrowserHeaders csrf app)

-- | Fills in whatever a same-origin browser tab would already be
-- sending — @Host@, the @bt_csrf@ cookie, and @X-CSRF-Token@ — but
-- only when the request doesn't already carry it, so a spec that
-- deliberately sets one of these itself (none do today; "Api.SecuritySpec"
-- uses 'withRawTestApp' directly instead) is never silently overridden.
defaultLocalBrowserHeaders :: CsrfToken -> Middleware
defaultLocalBrowserHeaders csrf app req respond = app (addDefaults req) respond
  where
    addDefaults r =
      r
        { requestHeaderHost = requestHeaderHost r <|> Just hostValue
        , requestHeaders = foldr addIfAbsent (requestHeaders r) extraHeaders
        }
    hostValue = "localhost:" <> BS8.pack (show testPort)
    tokenBytes = TextEncoding.encodeUtf8 (unCsrfToken csrf)
    extraHeaders = [(hCookie, "bt_csrf=" <> tokenBytes), ("X-CSRF-Token", tokenBytes)]
    addIfAbsent (k, v) hdrs
      | any ((== k) . fst) hdrs = hdrs
      | otherwise = (k, v) : hdrs

-- | Like 'Test.Hspec.Wai.postHtmlForm', but also sends
-- @HX-Request: true@ — simulates a real HTMX-driven POST, as opposed
-- to a plain browser form submission (the progressive-enhancement
-- fallback for when HTMX didn't load). Use this to assert the two
-- cases render differently: a bare @#...-content@ fragment here, a
-- full 'Api.Html.page' when the header is absent (see
-- 'Api.Html.pageOrFragment' — the S-1 fix).
postHtmlFormHx :: BS8.ByteString -> [(String, String)] -> WaiSession st SResponse
postHtmlFormHx path formParams =
  request methodPost path [(hContentType, "application/x-www-form-urlencoded"), ("HX-Request", "true")] body
  where
    body = LBS.fromStrict (renderSimpleQuery False (map (bimap BS8.pack BS8.pack) formParams))

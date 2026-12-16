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
-- @it@ block ('System.IO.Temp.withSystemTempDirectory' nested inside
-- 'Control.Exception.bracket', so 'closePool' always runs — and
-- releases every Windows SQLite file lock — before the temp directory
-- callback returns and the directory itself is removed; AUDIT-33
-- replaced the former 'System.IO.openTempFile'\/'removeFile'\/
-- 'createDirectory' dance, a TOCTOU race between two processes'
-- test runs picking the same unique name).
module Api.Setup
  ( withTestApp
  , withRawTestApp
  , withRawTestAppAndPool
  , withRawTestAppAndSpy
  , withTracedTestApp
  , spyWebhookDispatcher
  , postFormAs
  , postFormFrom
  , postJsonAs
  , postHtmlFormHx
  , getAcceptJson
  , postHtmlFormAcceptJson
  , expectJsonEnvelope
  , bodyContains
  , bodyContainsCI
  , localToday
  , localThisMonth
  ) where

import Api (application)
import qualified Api.Monad as Monad
import Api.Assets (emptyAssetManifest)
import Api.Middleware (CsrfToken (unCsrfToken), generateCsrfToken)
import Api.Monad (AppEnv (AppEnv))
import Control.Applicative ((<|>))
import Control.Exception (bracket)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Vault.Lazy as Vault
import Data.Bifunctor (bimap)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Time (Day)
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Db.Backup (mkSerializedBackupAction)
import Db.Handle (DbPool, wrapDbPool)
import Db.Pool (closePool, createPool)
import Domain.Types (YearMonth, dayToYearMonth)
import Domain.Webhook (WebhookEvent)
import Infra.Webhook (WebhookDispatcher (WebhookDispatcher), noopWebhookDispatcher)
import Network.HTTP.Types (Header, Status, hAccept, hAuthorization, hContentType, hCookie, methodGet, methodPost)
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai (Application, Middleware, defaultRequest, requestHeaderHost, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleBody, simpleHeaders, simpleStatus), runSession, setPath, srequest)
import Paths_bucktracker (getDataDir)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, SpecWith, around, expectationFailure, shouldBe)
import Test.Hspec.Wai (WaiSession, request)

-- | The app's own "today" ('Api.Monad.localToday' — local time, not
-- UTC), shared by every spec that needs to post a hidden
-- @...Month@/@...Date@ field matching whatever the server itself
-- would render as today's date/month — replaces each spec computing
-- its own, separate @utctDay \<$\> getCurrentTime@ (AUDIT-26-style
-- dedup, Wave MOD-3): a test built against UTC's own idea of "today"
-- can disagree with the server's local one right around local
-- midnight, which 'Api.Monad.localToday' never does since it's the
-- exact function the app itself calls.
localToday :: IO Day
localToday = Monad.localToday

-- | 'localToday', folded into its own 'YearMonth' — see 'localToday'.
localThisMonth :: IO YearMonth
localThisMonth = dayToYearMonth <$> localToday

-- | Matches the @Host@/@Origin@ allowlist every test request needs to
-- pass (Track B §2.3) — fixed, not read from 'Config', since tests
-- never actually bind a socket to this port.
testPort :: Int
testPort = 8080

-- | See the module header. Each call gets its own temp directory and
-- pool, both released before returning — even if @action@ throws.
withRawTestApp :: ((CsrfToken, Application) -> IO ()) -> IO ()
withRawTestApp action = withRawTestAppAndPool $ \(csrf, app, _dbPool) -> action (csrf, app)

-- | Like 'withRawTestApp', but also hands back the 'DbPool' backing the
-- app — for a spec ("Api.V1Spec") that needs to seed a row no HTTP
-- request can produce on its own, e.g. a known API token's raw secret
-- (only ever visible once, at creation, and "Api.V1Spec" needs a fixed
-- one to send as a @Bearer@ header up front).
withRawTestAppAndPool :: ((CsrfToken, Application, DbPool) -> IO ()) -> IO ()
withRawTestAppAndPool = withHarness Nothing noopWebhookDispatcher

-- | Like 'withRawTestAppAndPool', plus every 'WebhookEvent' the app
-- raised so far, oldest first (AUDIT-44). With the no-op dispatcher a
-- surface that forgets to raise an event looks exactly like one that
-- does, which is how four of them drifted apart unnoticed.
withRawTestAppAndSpy :: ((CsrfToken, Application, DbPool, IORef [WebhookEvent]) -> IO ()) -> IO ()
withRawTestAppAndSpy action = do
  events <- newIORef []
  withHarness Nothing (spyWebhookDispatcher events) $ \(csrf, app, pool) -> action (csrf, app, pool, events)

spyWebhookDispatcher :: IORef [WebhookEvent] -> WebhookDispatcher
spyWebhookDispatcher events = WebhookDispatcher (\event -> atomicModifyIORef' events (\seen -> (seen ++ [event], ())))

-- | Like 'withRawTestAppAndPool', with every SQL statement traced to
-- stderr, for a spec that counts what one request reads.
withTracedTestApp :: ((CsrfToken, Application, DbPool) -> IO ()) -> IO ()
withTracedTestApp = withHarness (Just 0) noopWebhookDispatcher

withHarness :: Maybe Int -> WebhookDispatcher -> ((CsrfToken, Application, DbPool) -> IO ()) -> IO ()
withHarness traceMs dispatcher action =
  withSystemTempDirectory "bucktracker-api-test" $ \dir ->
    bracket (createPool (dir </> "test.db") Nothing) closePool $ \pool -> do
      staticDir <- (</> "static") <$> getDataDir
      csrfToken <- generateCsrfToken
      multipartVaultKey <- Vault.newKey
      let dbPool = wrapDbPool traceMs pool
      createBackup <- mkSerializedBackupAction dbPool (dir </> "test.db")
      let env = AppEnv dbPool staticDir (dir </> "test.db") testPort csrfToken multipartVaultKey (Just createBackup) emptyAssetManifest dispatcher
      action (csrfToken, application env, dbPool)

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
defaultLocalBrowserHeaders csrf app req = app (addDefaults req)
  where
    addDefaults r =
      r
        { requestHeaderHost = requestHeaderHost r <|> Just hostValue
        , requestHeaders = foldr addIfAbsent (requestHeaders r) extraHeaders
        }
    hostValue = "localhost:" <> BS8.pack (show testPort)
    tokenBytes = TextEncoding.encodeUtf8 csrf.unCsrfToken
    extraHeaders = [(hCookie, "bt_csrf=" <> tokenBytes), ("X-CSRF-Token", tokenBytes)]
    addIfAbsent (k, v) hdrs
      | any ((== k) . fst) hdrs = hdrs
      | otherwise = (k, v) : hdrs

-- | An HTMX form post from a same-origin browser tab, against an
-- 'Application' from one of the @withRawTestApp*@ harnesses.
postFormAs :: CsrfToken -> Application -> BS.ByteString -> [(BS.ByteString, BS.ByteString)] -> IO SResponse
postFormAs csrf app = postFormFrom csrf app "http://localhost:8080/"

-- | 'postFormAs' from the page at this URL, which is what a handler
-- re-renders afterwards.
postFormFrom :: CsrfToken -> Application -> BS.ByteString -> BS.ByteString -> [(BS.ByteString, BS.ByteString)] -> IO SResponse
postFormFrom csrf app currentUrl path fields =
  post (defaultLocalBrowserHeaders csrf app) path [(hContentType, "application/x-www-form-urlencoded"), ("HX-Request", "true"), ("HX-Current-URL", currentUrl)] $
    LBS.fromStrict (renderSimpleQuery False fields)

-- | A plugin's @\/api\/v1@ post, authenticated by its raw bearer token.
postJsonAs :: Aeson.ToJSON a => Text -> Application -> BS.ByteString -> a -> IO SResponse
postJsonAs token app path =
  post app path [(hContentType, "application/json"), (hAuthorization, "Bearer " <> TextEncoding.encodeUtf8 token)] . Aeson.encode

post :: Application -> BS.ByteString -> [Header] -> LBS.ByteString -> IO SResponse
post app path headers body = runSession (srequest (SRequest req body)) app
  where
    req = (setPath defaultRequest path) {requestMethod = methodPost, requestHeaders = headers, requestHeaderHost = Just "localhost:8080"}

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

-- | A plain @GET@ with @Accept: application/json@ (Track 9 Step
-- API-1) — exercises 'Servant.servedMimeRenders''s own content
-- negotiation on a @PageResponse a@ route the exact same way a plugin
-- client would, as opposed to every other GET helper here (a bare
-- browser tab, implicitly negotiating HTML).
getAcceptJson :: BS8.ByteString -> WaiSession st SResponse
getAcceptJson path = request methodGet path [(hAccept, "application/json")] ""

-- | Like 'postHtmlFormHx', but negotiating JSON instead of HTML (Track
-- 9 Step API-1) — asserts a mutating @UVerb@ route's @200@\/@422@
-- 'Api.Response.PageResponse' still serializes correctly when a
-- plugin, not a browser, is the one submitting the form.
postHtmlFormAcceptJson :: BS8.ByteString -> [(String, String)] -> WaiSession st SResponse
postHtmlFormAcceptJson path formParams =
  request methodPost path [(hContentType, "application/x-www-form-urlencoded"), (hAccept, "application/json")] body
  where
    body = LBS.fromStrict (renderSimpleQuery False (map (bimap BS8.pack BS8.pack) formParams))

-- | Asserts a 'Api.Response.PageResponse' JSON response's full envelope
-- shape (Track 9 Step API-1, `API1-02`) — every @Accept:
-- application/json@ test on a converted page uses this instead of a
-- loose negative substring check, which would pass just as happily on
-- an empty body or a plain-text @500@: @expectedStatus@ matches
-- exactly, the @Content-Type@ starts with @"application/json"@, the
-- body decodes as a genuine JSON object carrying @"data"@\/
-- @"accountsStrip"@\/@"flash"@, and @"csrf"@\/@"renderMode"@ are absent
-- both as object keys and anywhere in the raw body (so a stray
-- @"csrf"@ nested inside @"data"@ or @"accountsStrip"@ would still be
-- caught). Returns the decoded object so a caller can inspect
-- @"data"@'s own page-specific shape further.
expectJsonEnvelope :: Status -> SResponse -> IO Aeson.Object
expectJsonEnvelope expectedStatus response = do
  simpleStatus response `shouldBe` expectedStatus
  case lookup hContentType (simpleHeaders response) of
    Just ct | "application/json" `BS.isPrefixOf` ct -> pure ()
    other -> expectationFailure ("expected a Content-Type starting with \"application/json\", got " <> show other)
  obj <- case Aeson.eitherDecode (simpleBody response) of
    Right (Aeson.Object obj) -> pure obj
    Right other -> expectationFailure ("expected a JSON object, got " <> show other) >> pure KeyMap.empty
    Left err -> expectationFailure ("failed to decode JSON body: " <> err) >> pure KeyMap.empty
  mapM_ (\k -> KeyMap.member k obj `shouldBe` True) ["data", "accountsStrip", "flash"]
  mapM_ (\k -> KeyMap.member k obj `shouldBe` False) ["csrf", "renderMode"]
  ("csrf" `BS.isInfixOf` LBS.toStrict (simpleBody response)) `shouldBe` False
  pure obj

-- | Whether a response body contains @needle@ — decoded as UTF-8
-- ('Data.Text.Lazy.Encoding.decodeUtf8With' 'TextEncodingError.lenientDecode'),
-- not 'Data.ByteString.Lazy.Char8.unpack' (which mis-decodes any
-- multi-byte character, e.g. an accented payee or category name, as
-- several garbled Latin-1 characters instead) and not the partial
-- 'TLE.decodeUtf8' (AUDIT-33: a byte sequence Lucid itself would never
-- emit, but one a *test* assertion built from an XSS/escaping fixture
-- could, must not crash the test with a decode exception instead of a
-- clean assertion failure).
bodyContains :: String -> SResponse -> Bool
bodyContains needle = (TL.pack needle `TL.isInfixOf`) . TLE.decodeUtf8With TextEncodingError.lenientDecode . simpleBody

-- | Case-insensitive 'bodyContains' — e.g. Lucid's exact casing for the
-- doctype declaration isn't a contract worth pinning a test to.
bodyContainsCI :: String -> SResponse -> Bool
bodyContainsCI needle =
  (TL.toLower (TL.pack needle) `TL.isInfixOf`) . TL.toLower . TLE.decodeUtf8With TextEncodingError.lenientDecode . simpleBody

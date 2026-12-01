module Api.SecuritySpec (spec) where

import Api.Middleware (CsrfToken (unCsrfToken))
import Api.Setup (bodyContains, withRawTestApp)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as BSL8
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Network.HTTP.Types
  ( Header
  , Status
  , hContentType
  , hCookie
  , hHost
  , hOrigin
  , methodGet
  , methodPost
  , status200
  , status303
  , status403
  , status413
  )
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai (Application, Request, defaultRequest, requestHeaderHost, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleHeaders, simpleStatus), runSession, setPath, srequest)
import Test.Hspec

-- | The exact CSP string 'Api.Middleware.securityHeaders' sends — kept
-- in sync by hand; a copy-paste drift here is exactly what this test
-- is meant to catch.
expectedCsp :: BS.ByteString
expectedCsp =
  "default-src 'none'; script-src 'self'; style-src 'self'; img-src 'self' data:; font-src 'self'; connect-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'"

spec :: Spec
spec = describe "Localhost security middleware (Track B §2)" $ do
  describe "Host header allowlist" $ do
    it "rejects a missing Host header" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/budget" []
        simpleStatus resp `shouldBe` status403

    it "rejects a forged or mismatched Host header" $
      withRawTestApp $ \(_, app) ->
        mapM_
          ( \h -> do
              resp <- get1 app "/budget" [hostHeader h]
              simpleStatus resp `shouldBe` status403
          )
          ["evil.example", "localhost.evil.example", "localhost:9999"]

    it "allows every valid localhost Host spelling" $
      withRawTestApp $ \(_, app) ->
        mapM_
          ( \h -> do
              resp <- get1 app "/budget" [hostHeader h]
              simpleStatus resp `shouldBe` status200
          )
          ["localhost:8080", "127.0.0.1:8080", "localhost", "127.0.0.1", "LOCALHOST:8080"]

  describe "CSRF cookie delivery & HTML embedding" $ do
    it "a fresh GET sets bt_csrf and embeds the csrf-token meta tag" $
      withRawTestApp $ \(csrf, app) -> do
        resp <- get1 app "/budget" [hostHeader "localhost:8080"]
        simpleStatus resp `shouldBe` status200
        setCookieOf resp
          `shouldSatisfy` maybe
            False
            (\v -> all (`BS.isInfixOf` v) [tokenBytes csrf, "HttpOnly", "SameSite=Strict", "Path=/"])
        bodyContains ("name=\"csrf-token\" content=\"" <> tokenString csrf <> "\"") resp `shouldBe` True

    it "refreshes a stale bt_csrf cookie" $
      withRawTestApp $ \(csrf, app) -> do
        resp <- get1 app "/budget" [hostHeader "localhost:8080", (hCookie, "bt_csrf=stale-token")]
        setCookieOf resp `shouldSatisfy` maybe False (tokenBytes csrf `BS.isInfixOf`)

    it "does not re-set an already-valid bt_csrf cookie" $
      withRawTestApp $ \(csrf, app) -> do
        resp <- get1 app "/budget" [hostHeader "localhost:8080", cookieHeader csrf]
        setCookieOf resp `shouldBe` Nothing

    it "never sets bt_csrf on a static asset" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/static/app.js" [hostHeader "localhost:8080"]
        setCookieOf resp `shouldBe` Nothing

    it "sends Cache-Control: no-cache on /static/* so a rebuilt app.js/app.css is never served stale out of a browser's own heuristic cache (fix/ux2-pico-and-cache)" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/static/app.js" [hostHeader "localhost:8080"]
        lookup "Cache-Control" (simpleHeaders resp) `shouldBe` Just "no-cache"

    it "renders the _csrf hidden field on /accounts forms" $
      withRawTestApp $ \(csrf, app) -> do
        resp <- get1 app "/accounts" [hostHeader "localhost:8080"]
        bodyContains ("name=\"_csrf\" value=\"" <> tokenString csrf <> "\"") resp `shouldBe` True

  describe "global +Transaction dialog markup (Track UX Step UX-2)" $
    it "carries no inline event handler or inline style, consistent with the strict CSP" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/budget" [hostHeader "localhost:8080"]
        bodyContains "global-tx-dialog" resp `shouldBe` True
        bodyContains "global-add-tx-btn" resp `shouldBe` True
        bodyContains "onclick=" resp `shouldBe` False
        bodyContains "style=" resp `shouldBe` False

  describe "CSRF enforcement & non-mutation on POST /accounts" $ do
    it "rejects a POST with no Cookie, without creating the account" $
      withRawTestApp $ \(_, app) -> do
        resp <- srequest' app (postAccounts [hostHeader "localhost:8080"] "NoCookie")
        simpleStatus resp `shouldBe` status403
        accountsPage <- get1 app "/accounts" [hostHeader "localhost:8080"]
        bodyContains "NoCookie" accountsPage `shouldBe` False

    it "rejects a POST with a valid Cookie but no CSRF token at all" $
      withRawTestApp $ \(csrf, app) -> do
        resp <- srequest' app (postAccounts [hostHeader "localhost:8080", cookieHeader csrf] "NoToken")
        simpleStatus resp `shouldBe` status403
        accountsPage <- get1 app "/accounts" [hostHeader "localhost:8080"]
        bodyContains "NoToken" accountsPage `shouldBe` False

    it "rejects a POST with a wrong, same-length X-CSRF-Token" $
      withRawTestApp $ \(csrf, app) -> do
        let bogus = wrongToken csrf
        resp <-
          srequest'
            app
            (postAccounts [hostHeader "localhost:8080", cookieHeader csrf, ("X-CSRF-Token", bogus)] "WrongToken")
        simpleStatus resp `shouldBe` status403
        accountsPage <- get1 app "/accounts" [hostHeader "localhost:8080"]
        bodyContains "WrongToken" accountsPage `shouldBe` False

    it "rejects a cross-site Sec-Fetch-Site even with a valid token" $
      withRawTestApp $ \(csrf, app) -> do
        resp <-
          srequest'
            app
            ( postAccounts
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, ("Sec-Fetch-Site", "cross-site")]
                "CrossSite"
            )
        simpleStatus resp `shouldBe` status403

    it "rejects a foreign or mismatched-port Origin even with a valid token" $
      withRawTestApp $ \(csrf, app) ->
        mapM_
          ( \origin -> do
              resp <-
                srequest'
                  app
                  (postAccounts [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hOrigin, origin)] "BadOrigin")
              simpleStatus resp `shouldBe` status403
          )
          ["https://evil.example", "http://localhost:9999"]

    it "accepts the HTMX header path and creates the account" $
      withRawTestApp $ \(csrf, app) -> do
        resp <-
          srequest'
            app
            ( postAccounts
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, ("HX-Request", "true")]
                "HtmxAccount"
            )
        simpleStatus resp `shouldBe` status200
        bodyContains "HtmxAccount" resp `shouldBe` True

    it "accepts a valid bt_csrf cookie preceded by another cookie or a stale bt_csrf pair" $
      withRawTestApp $ \(csrf, app) -> do
        let multiCookie = (hCookie, "other=1; bt_csrf=stale; bt_csrf=" <> tokenBytes csrf)
        resp <-
          srequest'
            app
            (postAccounts [hostHeader "localhost:8080", multiCookie, csrfHeader csrf] "MultiCookieAccount")
        simpleStatus resp `shouldBe` status200
        bodyContains "MultiCookieAccount" resp `shouldBe` True

    it "accepts a quoted bt_csrf cookie value and tolerates extra whitespace around ';' (AUDIT-24: Web.Cookie.parseCookies, RFC 6265)" $
      withRawTestApp $ \(csrf, app) -> do
        let quotedAndSpaced = (hCookie, "other=1 ;  bt_csrf=\"" <> tokenBytes csrf <> "\"")
        resp <-
          srequest'
            app
            (postAccounts [hostHeader "localhost:8080", quotedAndSpaced, csrfHeader csrf] "QuotedCookieAccount")
        simpleStatus resp `shouldBe` status200
        bodyContains "QuotedCookieAccount" resp `shouldBe` True

    it "accepts the non-JS progressive-enhancement _csrf form field" $
      withRawTestApp $ \(csrf, app) -> do
        let body =
              LBS.fromStrict
                (renderSimpleQuery False [("_csrf", tokenBytes csrf), ("name", "Main Checking"), ("accountType", "checking")])
            sreq =
              SRequest
                (mkRequest methodPost "/accounts" [hostHeader "localhost:8080", cookieHeader csrf, (hContentType, "application/x-www-form-urlencoded")])
                body
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status200
        bodyContains "Main Checking" resp `shouldBe` True

  describe "streaming request body size limit" $
    it "returns 413 for a body over 64KB on a POST route" $
      withRawTestApp $ \(csrf, app) -> do
        let oversized = BSL8.replicate 70000 'a'
            sreq =
              SRequest
                ( mkRequest
                    methodPost
                    "/accounts"
                    [ hostHeader "localhost:8080"
                    , cookieHeader csrf
                    , csrfHeader csrf
                    , (hContentType, "application/x-www-form-urlencoded")
                    ]
                )
                oversized
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status413

  describe "security response headers" $
    it "sets the exact CSP/nosniff/Referrer-Policy/X-Frame-Options headers on every response" $
      withRawTestApp $ \(_, app) -> do
        checkSecurityHeaders app (mkRequest methodGet "/budget" [hostHeader "localhost:8080"]) status200
        checkSecurityHeaders app (mkRequest methodGet "/" [hostHeader "localhost:8080"]) status303
        checkSecurityHeaders app (mkRequest methodGet "/static/app.js" [hostHeader "localhost:8080"]) status200
        checkSecurityHeaders app (mkRequest methodGet "/budget" []) status403

checkSecurityHeaders :: Application -> Request -> Status -> IO ()
checkSecurityHeaders app request expectedStatus = do
  resp <- srequest' app (SRequest request "")
  simpleStatus resp `shouldBe` expectedStatus
  lookup "Content-Security-Policy" (simpleHeaders resp) `shouldBe` Just expectedCsp
  lookup "X-Content-Type-Options" (simpleHeaders resp) `shouldBe` Just "nosniff"
  lookup "Referrer-Policy" (simpleHeaders resp) `shouldBe` Just "no-referrer"
  lookup "X-Frame-Options" (simpleHeaders resp) `shouldBe` Just "DENY"

-- * Request-building helpers

mkRequest :: BS.ByteString -> BS.ByteString -> [Header] -> Request
mkRequest method path headers =
  (setPath defaultRequest path)
    { requestMethod = method
    , requestHeaders = headers
    , requestHeaderHost = lookup hHost headers
    }

get1 :: Application -> BS.ByteString -> [Header] -> IO SResponse
get1 app path headers = srequest' app (SRequest (mkRequest methodGet path headers) "")

srequest' :: Application -> SRequest -> IO SResponse
srequest' app sreq = runSession (srequest sreq) app

postAccounts :: [Header] -> BS.ByteString -> SRequest
postAccounts headers nameValue =
  SRequest
    (mkRequest methodPost "/accounts" ((hContentType, "application/x-www-form-urlencoded") : headers))
    (LBS.fromStrict (renderSimpleQuery False [("name", nameValue), ("accountType", "checking")]))

hostHeader :: BS.ByteString -> Header
hostHeader h = (hHost, h)

cookieHeader :: CsrfToken -> Header
cookieHeader csrf = (hCookie, "bt_csrf=" <> tokenBytes csrf)

csrfHeader :: CsrfToken -> Header
csrfHeader csrf = ("X-CSRF-Token", tokenBytes csrf)

-- | Same length as the real token (so the constant-time comparison
-- actually runs its byte-by-byte path instead of short-circuiting on
-- length), but never equal to it.
wrongToken :: CsrfToken -> BS.ByteString
wrongToken csrf = BS8.map (const '0') (tokenBytes csrf)

tokenBytes :: CsrfToken -> BS.ByteString
tokenBytes = TextEncoding.encodeUtf8 . unCsrfToken

tokenString :: CsrfToken -> String
tokenString = Text.unpack . unCsrfToken

setCookieOf :: SResponse -> Maybe BS.ByteString
setCookieOf = lookup "Set-Cookie" . simpleHeaders

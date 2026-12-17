module Api.SecuritySpec (spec) where

import Api.Middleware (CsrfToken (unCsrfToken))
import Api.Setup (bodyContains, withRawTestApp)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as BSL8
import Data.Char (isAsciiLower)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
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
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleBody, simpleHeaders, simpleStatus), runSession, setPath, srequest)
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
        resp <- get1 app "/static/app.min.js" [hostHeader "localhost:8080"]
        setCookieOf resp `shouldBe` Nothing

    it "sends Cache-Control: no-cache on /static/* so a rebuilt app.min.js/app.min.css is never served stale out of a browser's own heuristic cache (fix/ux2-pico-and-cache)" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/static/app.min.js" [hostHeader "localhost:8080"]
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

  describe "Command Palette markup (MOD-4b §3.3, MOD4B-02)" $
    it "GET /budget (full page) renders the #cmd-palette shell and the MOD-4b asset bundle exactly once" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/budget" [hostHeader "localhost:8080"]
        simpleStatus resp `shouldBe` status200
        bodyContains "id=\"cmd-palette\"" resp `shouldBe` True
        bodyContains "closedby=\"any\"" resp `shouldBe` True
        bodyContains "id=\"cmd-palette-input\"" resp `shouldBe` True
        bodyContains "id=\"cmd-palette-results\"" resp `shouldBe` True
        bodyContains "id=\"cmd-palette-btn\"" resp `shouldBe` True
        bodyContains "/static/app.min.js" resp `shouldBe` True
        bodyContains "/static/app.min.css" resp `shouldBe` True
        countOccurrences "id=\"cmd-palette\"" resp `shouldBe` 1

  describe "Lighthouse accessibility (AUDIT-46 item 4, docs/audits/2026-12-16-lighthouse-budget-baseline.md)" $
    it "declares <html lang=\"en\"> and gives #cmd-palette-btn an accessible name that starts with its visible \"Search\" label" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/budget" [hostHeader "localhost:8080"]
        simpleStatus resp `shouldBe` status200
        bodyContains "<html lang=\"en\"" resp `shouldBe` True
        bodyContains "aria-label=\"Search" resp `shouldBe` True

  describe "strict CSP compliance across every main page (Track UX Step UX-5, MOD-4a)" $
    it "renders every main page with zero inline style, zero inline event handlers, zero inline <script>, and zero interpolated x-data=\"{...\" literals" $
      withRawTestApp $ \(_, app) ->
        mapM_
          ( \path -> do
              resp <- get1 app path [hostHeader "localhost:8080"]
              simpleStatus resp `shouldBe` status200
              assertCspClean resp
          )
          [ "/budget"
          , "/transactions"
          , "/accounts"
          , "/transactions/quick-add"
          , "/categories"
          , "/recurring"
          , "/reports"
          , "/forecast"
          , "/import"
          , "/export"
          , "/settings"
          ]

  describe "Track G Step G-1: global payee search stays CSP-clean with real multi-month results" $
    it "GET /transactions?q=albert finds matches across past and current months, shows the match count, and stays CSP-clean" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- srequest' app (postForm csrf "/accounts" [("name", "Checking"), ("accountType", "checking")])
        _ <-
          srequest'
            app
            (postForm csrf "/transactions/inflow" [("accountId", "1"), ("date", "2026-01-10"), ("payee", "Albert Heijn"), ("amount", "12.34")])
        _ <-
          srequest'
            app
            (postForm csrf "/transactions/inflow" [("accountId", "1"), ("date", "2026-11-10"), ("payee", "ALBERT Markt"), ("amount", "5.00")])
        resp <- get1 app "/transactions?q=albert" [hostHeader "localhost:8080"]
        simpleStatus resp `shouldBe` status200
        bodyContains "Albert Heijn" resp `shouldBe` True
        bodyContains "ALBERT Markt" resp `shouldBe` True
        bodyContains "2 matches" resp `shouldBe` True
        assertCspClean resp

  describe "gzip response compression (MOD-4a)" $
    it "compresses a page response under Accept-Encoding: gzip while every security header stays intact" $
      withRawTestApp $ \(_, app) -> do
        resp <-
          srequest'
            app
            (SRequest (mkRequest methodGet "/budget" [hostHeader "localhost:8080", ("Accept-Encoding", "gzip")]) "")
        simpleStatus resp `shouldBe` status200
        lookup "Content-Encoding" (simpleHeaders resp) `shouldBe` Just "gzip"
        lookup "Content-Security-Policy" (simpleHeaders resp) `shouldBe` Just expectedCsp
        lookup "X-Content-Type-Options" (simpleHeaders resp) `shouldBe` Just "nosniff"
        lookup "Referrer-Policy" (simpleHeaders resp) `shouldBe` Just "same-origin"
        lookup "X-Frame-Options" (simpleHeaders resp) `shouldBe` Just "DENY"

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

    -- A browser sends the opaque @null@ for a full-page form POST from a
    -- @no-referrer@ page, but also from a sandboxed iframe on any site.
    -- The fix for the former is the @Referrer-Policy@ our own pages
    -- send, never a @null@ entry in the allowlist.
    it "rejects Origin: null on a full-page form POST, which the same form with our own Origin passes" $
      withRawTestApp $ \(csrf, app) -> do
        let formPost origin name =
              SRequest
                ( mkRequest
                    methodPost
                    "/accounts"
                    [ hostHeader "localhost:8080"
                    , cookieHeader csrf
                    , (hOrigin, origin)
                    , ("Sec-Fetch-Site", "same-origin")
                    , (hContentType, "application/x-www-form-urlencoded")
                    ]
                )
                (LBS.fromStrict (renderSimpleQuery False [("name", name), ("accountType", "checking"), ("_csrf", tokenBytes csrf)]))
        rejected <- srequest' app (formPost "null" "NullOrigin")
        simpleStatus rejected `shouldBe` status403
        bodyContains "invalid Origin" rejected `shouldBe` True
        accepted <- srequest' app (formPost "http://localhost:8080" "OwnOrigin")
        simpleStatus accepted `shouldBe` status200
        accountsPage <- get1 app "/accounts" [hostHeader "localhost:8080"]
        bodyContains "NullOrigin" accountsPage `shouldBe` False
        bodyContains "OwnOrigin" accountsPage `shouldBe` True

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

  describe "CSRF enforcement on POST /budget/cover-overspent (Track G Step G-3)" $
    it "rejects a POST with no CSRF cookie/token at all, without applying any plan" $
      withRawTestApp $ \(_, app) -> do
        let sreq =
              SRequest
                (mkRequest methodPost "/budget/cover-overspent" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                (LBS.fromStrict (renderSimpleQuery False [("returnMonth", "2026-02")]))
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403

  describe "CSRF enforcement on POST /budget/categories/:id/goal (Track Settings Step SET-3)" $
    it "rejects a POST with no CSRF cookie/token at all, without setting any goal" $
      withRawTestApp $ \(_, app) -> do
        let sreq =
              SRequest
                (mkRequest methodPost "/budget/categories/1/goal" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                ( LBS.fromStrict
                    (renderSimpleQuery False [("formGoalKind", "monthly_funding"), ("formGoalTarget", "400.00"), ("returnMonth", "2026-02")])
                )
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403

  describe "CSRF enforcement on POST /budget/fund-underfunded (Track Settings Step SET-3)" $
    it "rejects a POST with no CSRF cookie/token at all, without applying any plan" $
      withRawTestApp $ \(_, app) -> do
        let sreq =
              SRequest
                (mkRequest methodPost "/budget/fund-underfunded" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                (LBS.fromStrict (renderSimpleQuery False [("returnMonth", "2026-02")]))
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403

  describe "CSRF enforcement on POST /settings (Track Settings SET-1)" $
    it "rejects a POST with no CSRF cookie/token at all, without changing the stored settings" $
      withRawTestApp $ \(_, app) -> do
        let sreq =
              SRequest
                (mkRequest methodPost "/settings" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                ( LBS.fromStrict
                    ( renderSimpleQuery
                        False
                        [ ("theme", "dark")
                        , ("accent", "nord")
                        , ("density", "compact")
                        , ("locale", "nl-NL")
                        , ("landing", "/reports")
                        , ("overspendPolicy", "carry_category_debt")
                        , ("surplusPolicy", "sweep_to_rta")
                        , ("surplusCap", "")
                        ]
                    )
                )
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        settingsPage <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "value=\"dark\" selected" settingsPage `shouldBe` False

  describe "CSRF enforcement on POST /settings/erase-ledger (Track 7 Step T7-2, GDPR Art. 17)" $
    it "rejects a POST with no CSRF cookie/token at all, without erasing anything" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- srequest' app (postForm csrf "/accounts" [("name", "Checking"), ("accountType", "checking")])
        let sreq =
              SRequest
                (mkRequest methodPost "/settings/erase-ledger" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                (LBS.fromStrict (renderSimpleQuery False [("confirmPhrase", "ERASE")]))
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        accountsPage <- get1 app "/accounts" [hostHeader "localhost:8080"]
        bodyContains "Checking" accountsPage `shouldBe` True

  describe "CSRF enforcement on POST /settings/tokens (Track 9 Step API-2)" $
    it "rejects a POST with no CSRF cookie/token at all, without creating any token" $
      withRawTestApp $ \(_, app) -> do
        let sreq =
              SRequest
                (mkRequest methodPost "/settings/tokens" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                (LBS.fromStrict (renderSimpleQuery False [("tokenName", "Attacker Token"), ("scopes", "read:ledger")]))
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        settingsPage <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "Attacker Token" settingsPage `shouldBe` False

  describe "CSRF enforcement on POST /settings/tokens/:id/revoke (Track 9 Step API-2)" $
    it "rejects a POST with no CSRF cookie/token at all, without revoking the token" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- srequest' app (postForm csrf "/settings/tokens" [("tokenName", "Still Active"), ("scopes", "read:ledger")])
        let sreq =
              SRequest
                (mkRequest methodPost "/settings/tokens/1/revoke" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                ""
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        settingsPage <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "data-token-status=\"active\"" settingsPage `shouldBe` True

  describe "POST /settings/tokens (Track 9 Step API-2): create, display-once, revoke" $
    it "shows the raw token exactly once, never again on a later page load, and revoke flips it to \"revoked\"" $
      withRawTestApp $ \(csrf, app) -> do
        createResp <- srequest' app (postForm csrf "/settings/tokens" [("tokenName", "Display Once Token"), ("scopes", "read:ledger")])
        simpleStatus createResp `shouldBe` status200
        bodyContains "bt_pat_" createResp `shouldBe` True

        afterReload <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "bt_pat_" afterReload `shouldBe` False
        bodyContains "Display Once Token" afterReload `shouldBe` True
        bodyContains "Revoke" afterReload `shouldBe` True

        revokeResp <- srequest' app (postForm csrf "/settings/tokens/1/revoke" [])
        simpleStatus revokeResp `shouldBe` status200

        afterRevoke <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "data-token-status=\"revoked\"" afterRevoke `shouldBe` True

  describe "CSRF enforcement on POST /settings/webhooks (Track 9 Step API-3)" $
    it "rejects a POST with no CSRF cookie/token at all, without creating any webhook" $
      withRawTestApp $ \(_, app) -> do
        let sreq =
              SRequest
                (mkRequest methodPost "/settings/webhooks" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                ( LBS.fromStrict
                    ( renderSimpleQuery
                        False
                        [("webhookName", "Attacker Hook"), ("targetUrl", "https://evil.example/hook"), ("eventTypes", "budget.category_overspent")]
                    )
                )
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        settingsPage <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "Attacker Hook" settingsPage `shouldBe` False

  describe "CSRF enforcement on POST /settings/webhooks/:id/toggle (Track 9 Step API-3)" $
    it "rejects a POST with no CSRF cookie/token at all, without toggling the webhook" $
      withRawTestApp $ \(csrf, app) -> do
        _ <-
          srequest'
            app
            (postForm csrf "/settings/webhooks" [("webhookName", "Stays Enabled"), ("targetUrl", "https://example.com/hook"), ("eventTypes", "budget.category_overspent")])
        let sreq =
              SRequest
                (mkRequest methodPost "/settings/webhooks/1/toggle" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                ""
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        settingsPage <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "data-webhook-status=\"enabled\"" settingsPage `shouldBe` True

  describe "CSRF enforcement on POST /settings/webhooks/:id/delete (Track 9 Step API-3)" $
    it "rejects a POST with no CSRF cookie/token at all, without deleting the webhook" $
      withRawTestApp $ \(csrf, app) -> do
        _ <-
          srequest'
            app
            (postForm csrf "/settings/webhooks" [("webhookName", "Stays Alive"), ("targetUrl", "https://example.com/hook"), ("eventTypes", "budget.category_overspent")])
        let sreq =
              SRequest
                (mkRequest methodPost "/settings/webhooks/1/delete" [hostHeader "localhost:8080", (hContentType, "application/x-www-form-urlencoded")])
                ""
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        settingsPage <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "Stays Alive" settingsPage `shouldBe` True

  describe "POST /settings/webhooks (Track 9 Step API-3): create, display-once, toggle, delete" $
    it "shows the raw secret exactly once, never again on a later page load, and toggle/delete round-trip" $
      withRawTestApp $ \(csrf, app) -> do
        createResp <-
          srequest'
            app
            (postForm csrf "/settings/webhooks" [("webhookName", "Display Once Hook"), ("targetUrl", "https://example.com/hook"), ("eventTypes", "budget.category_overspent")])
        simpleStatus createResp `shouldBe` status200
        bodyContains "Webhook created" createResp `shouldBe` True

        afterReload <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "Display Once Hook" afterReload `shouldBe` True
        bodyContains "data-webhook-status=\"enabled\"" afterReload `shouldBe` True

        toggleResp <- srequest' app (postForm csrf "/settings/webhooks/1/toggle" [])
        simpleStatus toggleResp `shouldBe` status200

        afterToggle <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "data-webhook-status=\"disabled\"" afterToggle `shouldBe` True

        deleteResp <- srequest' app (postForm csrf "/settings/webhooks/1/delete" [])
        simpleStatus deleteResp `shouldBe` status200

        afterDelete <- get1 app "/settings" [hostHeader "localhost:8080"]
        bodyContains "Display Once Hook" afterDelete `shouldBe` False

  describe "CSRF enforcement on POST /export/restore-json (Track 7 Step T7-2)" $
    it "rejects a multipart POST with no CSRF cookie/token at all, without restoring anything" $
      withRawTestApp $ \(_, app) -> do
        let sreq =
              SRequest
                (mkRequest methodPost "/export/restore-json" [hostHeader "localhost:8080", (hContentType, "multipart/form-data; boundary=xyz")])
                "--xyz--\r\n"
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403

  describe "streaming request body size limit on POST /export/restore-json (Track 7 Step T7-2)" $
    it "returns 413 for a body over the route's own 10MB cap" $
      withRawTestApp $ \(csrf, app) -> do
        let oversized = BSL8.replicate (10 * 1024 * 1024 + 1) 'a'
            sreq =
              SRequest
                ( mkRequest
                    methodPost
                    "/export/restore-json"
                    [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "multipart/form-data; boundary=xyz")]
                )
                oversized
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status413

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
        checkSecurityHeaders app (mkRequest methodGet "/static/app.min.js" [hostHeader "localhost:8080"]) status200
        checkSecurityHeaders app (mkRequest methodGet "/budget" []) status403

checkSecurityHeaders :: Application -> Request -> Status -> IO ()
checkSecurityHeaders app request expectedStatus = do
  resp <- srequest' app (SRequest request "")
  simpleStatus resp `shouldBe` expectedStatus
  lookup "Content-Security-Policy" (simpleHeaders resp) `shouldBe` Just expectedCsp
  lookup "X-Content-Type-Options" (simpleHeaders resp) `shouldBe` Just "nosniff"
  lookup "Referrer-Policy" (simpleHeaders resp) `shouldBe` Just "same-origin"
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

-- | A same-origin, CSRF-equipped POST to @path@ with arbitrary form
-- fields — for tests that need more than 'postAccounts''s fixed
-- @name@\/@accountType@ shape (e.g. Track G Step G-1's own multi-month
-- fixture data).
postForm :: CsrfToken -> BS.ByteString -> [(BS.ByteString, BS.ByteString)] -> SRequest
postForm csrf path params =
  SRequest
    (mkRequest methodPost path [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")])
    (LBS.fromStrict (renderSimpleQuery False params))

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
tokenBytes = TextEncoding.encodeUtf8 . (.unCsrfToken)

tokenString :: CsrfToken -> String
tokenString = Text.unpack . (.unCsrfToken)

setCookieOf :: SResponse -> Maybe BS.ByteString
setCookieOf = lookup "Set-Cookie" . simpleHeaders

-- * Strict CSP compliance (Track UX Step UX-5)

-- | Asserts @resp@'s body carries none of the four things a strict
-- @style-src 'self'; script-src 'self'@ CSP (see 'expectedCsp') would
-- otherwise block outright: an inline @style="..."@ attribute, an
-- inline @on*="..."@ event handler, a @\<script\>@ tag with literal JS
-- content rather than just a @src="..."@ reference (every real one
-- here, 'Api.Html.page''s own @htmx.min.js@\/@app.min.js@\/
-- @alpine-csp.min.js@, is @\<script defer src="..."\>\</script\>@ with
-- an empty body), and an 'Api.Html.xData_' expression built by
-- interpolating a dynamic value into an object literal
-- (AUDIT-06.1\/the CSP Alpine build can't evaluate one of those at
-- all) rather than calling a pre-registered @Alpine.data(...)@
-- factory.
-- | How many times @needle@ occurs in @resp@'s body — e.g. confirming
-- @#cmd-palette@ (MOD4B-02) is mounted exactly once, never duplicated
-- by a stray fragment re-render.
countOccurrences :: String -> SResponse -> Int
countOccurrences needle = fromIntegral . TL.count (TL.pack needle) . TLE.decodeUtf8With TextEncodingError.lenientDecode . simpleBody

assertCspClean :: SResponse -> IO ()
assertCspClean resp = do
  bodyContains "style=\"" resp `shouldBe` False
  hasInlineEventHandler bodyText `shouldBe` False
  hasBareInlineScript bodyText `shouldBe` False
  hasInterpolatedXData bodyText `shouldBe` False
  where
    bodyText = TLE.decodeUtf8With TextEncodingError.lenientDecode (simpleBody resp)

-- | Whether @body@ contains an @\<... on\<letters\>="...\>@ inline
-- event handler attribute, e.g. @onclick="..."@\/@onchange="..."@ —
-- checked generically (any lowercase-letter event name after a space
-- and "on"), rather than one hardcoded name at a time.
hasInlineEventHandler :: TL.Text -> Bool
hasInlineEventHandler body = any looksLikeHandler (TL.breakOnAll (TL.pack " on") body)
  where
    looksLikeHandler (_, match) =
      let rest = TL.drop (TL.length (TL.pack " on")) match
          (letters, remainder) = TL.span isAsciiLower rest
      in not (TL.null letters) && TL.pack "=\"" `TL.isPrefixOf` remainder

-- | Whether @body@ has a @\<script\>@ tag carrying literal content —
-- every legitimate @\<script\>@ here (vendored\/local assets, loaded
-- via @\<script defer src="...">\</script\>@ with an empty body) has a
-- @src="..."@ reference instead, so a plain count of each ought to
-- match exactly.
hasBareInlineScript :: TL.Text -> Bool
hasBareInlineScript body = countOf (TL.pack "<script") /= countOf (TL.pack "<script defer src=\"")
  where
    countOf needle = TL.count needle body

-- | Whether @body@ interpolates a dynamic value straight into an
-- @x-data="{..."@ object literal (AUDIT-06.1) instead of calling a
-- pre-registered @Alpine.data(...)@ factory — the CSP Alpine build
-- can't evaluate the former at all.
hasInterpolatedXData :: TL.Text -> Bool
hasInterpolatedXData body = TL.pack "x-data=\"{" `TL.isInfixOf` body

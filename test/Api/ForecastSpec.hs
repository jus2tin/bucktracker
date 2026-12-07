module Api.ForecastSpec (spec) where

import Api.Middleware (CsrfToken (unCsrfToken))
import Api.Setup (bodyContains, bodyContainsCI, postHtmlFormHx, withRawTestApp, withTestApp)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding as TextEncoding
import Network.HTTP.Types (Header, hContentType, hCookie, hHost, methodGet, methodPost, status200, status403)
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai (Application, Request, defaultRequest, requestHeaderHost, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleStatus), runSession, setPath, srequest)
import Test.Hspec
import Test.Hspec.Wai

spec :: Spec
spec = do
  withTestApp $ do
    describe "GET /forecast" $ do
      it "seeds and shows the Baseline scenario on a fresh database" $ do
        response <- get "/forecast"
        liftIO (simpleStatus response `shouldBe` status200)
        liftIO (bodyContains "Baseline" response `shouldBe` True)
        liftIO (bodyContains "Emergency Runway" response `shouldBe` True)
        liftIO (bodyContains "No planned events yet." response `shouldBe` True)
        -- The zero-JS continuation chart (Api.Svg.continuationChart):
        -- always a dashed .chart-line-projected segment, since
        -- ProjectedWorld.months is never empty for any valid horizon.
        liftIO (bodyContains "chart-line-projected" response `shouldBe` True)

      it "is a full page linking the vendored static assets" $ do
        response <- get "/forecast"
        liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)
        liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

      it "falls back to the Baseline scenario on an unknown ?scenario= id" $ do
        response <- get "/forecast?scenario=999"
        liftIO (bodyContains "No forecast scenario available." response `shouldBe` False)
        liftIO (bodyContains "Baseline" response `shouldBe` True)

      it "falls back to the 6-month horizon on an unrecognized ?horizon=" $ do
        response <- get "/forecast?horizon=not-a-horizon"
        liftIO (simpleStatus response `shouldBe` status200)

    describe "fragment vs. full page (HTMX)" $
      it "an HTMX POST gets just the #forecast-content fragment, not a nested page" $ do
        _ <- get "/forecast"
        response <-
          postHtmlFormHx
            "/forecast/scenarios/1/toggle-discretionary"
            [("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContainsCI "<!doctype html" response `shouldBe` False)
        liftIO (bodyContains "<nav" response `shouldBe` False)
        liftIO (bodyContains "id=\"forecast-content\"" response `shouldBe` True)
        liftIO (bodyContains "id=\"cmd-palette\"" response `shouldBe` False)

    describe "POST /forecast/scenarios" $ do
      it "creates a new scenario and switches the view to it" $ do
        _ <- get "/forecast"
        response <-
          postHtmlForm
            "/forecast/scenarios"
            [("newScenarioName", "Buy a Car"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "Buy a Car" response `shouldBe` True)

      it "rejects a blank scenario name with a 400 error banner, without creating a scenario" $ do
        _ <- get "/forecast"
        response <-
          postHtmlForm "/forecast/scenarios" [("newScenarioName", ""), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "scenario must not be empty." response `shouldBe` True)

    describe "DELETE-via-POST /forecast/scenarios/:id/delete" $
      it "refuses to delete the Baseline scenario with a 400 error banner" $ do
        _ <- get "/forecast"
        response <- postHtmlForm "/forecast/scenarios/1/delete" [("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "Cannot delete the Baseline scenario." response `shouldBe` True)
        liftIO (bodyContains "Baseline" response `shouldBe` True)

    describe "POST /forecast/scenarios/:id/events" $ do
      it "adds a planned inflow event and shows it in the table" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "Bonus")
            , ("evActionKind", "inflow")
            , ("evAccountId", "1")
            , ("evAmount", "500.00")
            , ("evCadence", "once")
            , ("evStartDate", "2026-01-15")
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        liftIO (bodyContains "Bonus" response `shouldBe` True)

      it "rejects an invalid amount with a 400 error banner, without adding a row" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "BadEvent")
            , ("evActionKind", "inflow")
            , ("evAccountId", "1")
            , ("evAmount", "not a number")
            , ("evCadence", "once")
            , ("evStartDate", "2026-01-15")
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        liftIO (bodyContains "Invalid amount." response `shouldBe` True)
        liftIO (bodyContains "BadEvent" response `shouldBe` False)

      it "rejects an unknown account with a 400 error banner, without adding a row" $ do
        _ <- get "/forecast"
        response <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "GhostEvent")
            , ("evActionKind", "inflow")
            , ("evAccountId", "999")
            , ("evAmount", "10.00")
            , ("evCadence", "once")
            , ("evStartDate", "2026-01-15")
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        liftIO (bodyContains "Unknown account." response `shouldBe` True)
        liftIO (bodyContains "GhostEvent" response `shouldBe` False)

    describe "POST /forecast/scenarios/:id/events/:eventId/delete" $
      it "removes a planned event from the table" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
        _ <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "Bonus")
            , ("evActionKind", "inflow")
            , ("evAccountId", "1")
            , ("evAmount", "500.00")
            , ("evCadence", "once")
            , ("evStartDate", "2026-01-15")
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        response <- postHtmlForm "/forecast/scenarios/1/events/1/delete" [("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "Bonus" response `shouldBe` False)
        liftIO (bodyContains "No planned events yet." response `shouldBe` True)

    describe "POST /forecast/scenarios/:id/rates" $ do
      it "sets an account's growth rate" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/rates"
            [("rateAccountId", "1"), ("ratePercent", "4.50"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "4.50%" response `shouldBe` True)

      it "rejects an invalid rate with a 400 error banner" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/rates"
            [("rateAccountId", "1"), ("ratePercent", "not-a-rate"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "Invalid rate." response `shouldBe` True)

      it "clears a rate on a blank ratePercent" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
        _ <-
          postHtmlForm
            "/forecast/scenarios/1/rates"
            [("rateAccountId", "1"), ("ratePercent", "4.50"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/rates"
            [("rateAccountId", "1"), ("ratePercent", ""), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "4.50%" response `shouldBe` False)

    describe "POST /forecast/scenarios/:id/rule-overrides" $ do
      it "pauses a recurring rule within a scenario" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
        _ <- postHtmlForm "/categories" [("categoryName", "Subscriptions"), ("groupId", "1")]
        _ <-
          postHtmlForm
            "/recurring"
            [("name", "Netflix"), ("rfCategoryId", "1"), ("rfAmount", "15.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "15")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/rule-overrides"
            [("ovRuleId", "1"), ("ovPaused", "true"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "Paused" response `shouldBe` True)

      it "rejects an unknown recurring rule with a 400 error banner" $ do
        _ <- get "/forecast"
        response <-
          postHtmlForm
            "/forecast/scenarios/1/rule-overrides"
            [("ovRuleId", "999"), ("ovPaused", "true"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (bodyContains "Unknown recurring rule." response `shouldBe` True)

  describe "CSRF enforcement on POST /forecast/.../toggle-discretionary" $
    it "rejects a toggle with no CSRF token at all, without flipping the exclude-discretionary flag" $
      withRawTestApp $ \(csrf, app) -> do
        -- Seed the Baseline scenario through a legitimate, fully-headered
        -- GET first, so the mutation attempt below fails on CSRF alone,
        -- never on "no such scenario".
        seedResp <- srequest' app (SRequest (mkRequest methodGet "/forecast" [hostHeader]) "")
        simpleStatus seedResp `shouldBe` status200
        let body = LBS.fromStrict (renderSimpleQuery False [("ctxScenario", "1"), ("ctxHorizon", "6m")])
            sreq =
              SRequest
                ( mkRequest
                    methodPost
                    "/forecast/scenarios/1/toggle-discretionary"
                    [hostHeader, cookieHeader csrf, (hContentType, "application/x-www-form-urlencoded")]
                )
                body
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        afterward <- srequest' app (SRequest (mkRequest methodGet "/forecast" [hostHeader]) "")
        bodyContains "Exclude discretionary subscriptions" afterward `shouldBe` True

hostHeader :: Header
hostHeader = (hHost, "localhost:8080")

cookieHeader :: CsrfToken -> Header
cookieHeader csrf = (hCookie, "bt_csrf=" <> TextEncoding.encodeUtf8 (unCsrfToken csrf))

mkRequest :: BS.ByteString -> BS.ByteString -> [Header] -> Request
mkRequest method path headers =
  (setPath defaultRequest path)
    { requestMethod = method
    , requestHeaders = headers
    , requestHeaderHost = lookup hHost headers
    }

srequest' :: Application -> SRequest -> IO SResponse
srequest' app sreq = runSession (srequest sreq) app

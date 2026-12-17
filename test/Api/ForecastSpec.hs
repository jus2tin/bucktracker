module Api.ForecastSpec (spec) where

import Api.Middleware (CsrfToken (unCsrfToken))
import Api.Setup (bodyContains, bodyContainsCI, localToday, postHtmlFormHx, withRawTestApp, withTestApp)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Time.Calendar (addDays, showGregorian)
import Domain.Parse (parseBoundedInteger)
import Network.HTTP.Types (Header, hContentType, hCookie, hHost, methodGet, methodPost, status200, status403, status422)
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai (Application, Request, defaultRequest, requestHeaderHost, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleBody, simpleStatus), runSession, setPath, srequest)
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

      it "shows a solid .chart-line-actual segment alongside the dashed .chart-line-projected one" $ do
        response <- get "/forecast"
        liftIO (bodyContains "chart-line-actual" response `shouldBe` True)
        liftIO (bodyContains "chart-line-projected" response `shouldBe` True)

      it "joins the actual and projected polylines at a shared vertex, instead of leaving a visible break (TF2-02)" $ do
        response <- get "/forecast"
        let body = bodyText response
            actualPts = chartPoints "chart-line-actual" body
            projPts = chartPoints "chart-line-projected" body
        case (reverse actualPts, projPts) of
          (lastActual : _, firstProj : _) -> liftIO (lastActual `shouldBe` firstProj)
          _ -> liftIO (expectationFailure "expected non-empty actual and projected chart points")

    describe "GET /forecast net worth continuation chart with scheduled activity" $
      it "joins the actual and projected polylines at the same vertex even when the current month still has future scheduled activity (TF2-02)" $ do
        today <- liftIO localToday
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
        _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
        _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
        let startDate = showGregorian (addDays 5 today)
        _ <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "Upcoming Rent")
            , ("evActionKind", "expense")
            , ("evAccountId", "1")
            , ("evCategoryId", "1")
            , ("evAmount", "50.00")
            , ("evCadence", "once")
            , ("evStartDate", startDate)
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        response <- get "/forecast"
        let body = bodyText response
            actualPts = chartPoints "chart-line-actual" body
            projPts = chartPoints "chart-line-projected" body
        case (reverse actualPts, projPts) of
          (lastActual : _, firstProj : _) -> liftIO (lastActual `shouldBe` firstProj)
          _ -> liftIO (expectationFailure "expected non-empty actual and projected chart points")

    describe "GET /forecast?horizon=5y" $
      it "renders a clean yearly-snapshot breakdown for a multi-year horizon" $ do
        response <- get "/forecast?horizon=5y"
        liftIO (simpleStatus response `shouldBe` status200)
        liftIO (bodyContains "Forecast breakdown" response `shouldBe` True)
        liftIO (bodyContains "No projected months in this horizon." response `shouldBe` False)

    describe "GET /forecast?compare=" $ do
      it "shows a .chart-line-compare line, a 'vs comparison:' delta, and a shared join vertex, for a distinct comparison scenario" $ do
        _ <- get "/forecast"
        _ <-
          postHtmlForm
            "/forecast/scenarios"
            [("newScenarioName", "Scenario B"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        response <- get "/forecast?scenario=1&compare=2"
        liftIO (bodyContains "chart-line-compare" response `shouldBe` True)
        liftIO (bodyContains "vs comparison:" response `shouldBe` True)
        let body = bodyText response
            actualPts = chartPoints "chart-line-actual" body
            comparePts = chartPoints "chart-line-compare" body
        case (reverse actualPts, comparePts) of
          (lastActual : _, firstCompare : _) -> liftIO (lastActual `shouldBe` firstCompare)
          _ -> liftIO (expectationFailure "expected non-empty actual and compare chart points")

      it "suppresses the comparison line and delta when ?compare= names the scenario currently being viewed (self-compare, TF2-02)" $ do
        _ <- get "/forecast"
        response <- get "/forecast?scenario=1&compare=1"
        liftIO (bodyContains "chart-line-compare" response `shouldBe` False)
        liftIO (bodyContains "vs comparison:" response `shouldBe` False)

    describe "Overdraft KPI banner placement (TF2-02)" $
      it "renders the overdraft banner after all four KPI cards, not as a disruptive 5th .kpi-grid child" $ do
        today <- liftIO localToday
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
        _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
        _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
        let startDate = showGregorian (addDays 5 today)
        _ <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "Big Rent")
            , ("evActionKind", "expense")
            , ("evAccountId", "1")
            , ("evCategoryId", "1")
            , ("evAmount", "50.00")
            , ("evCadence", "once")
            , ("evStartDate", startDate)
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        response <- get "/forecast"
        liftIO (bodyContains "Projected to go into overdraft." response `shouldBe` True)
        let (_, afterLastCard) = Text.breakOn "Overdraft Months / Category Shortfalls" (bodyText response)
        liftIO (Text.isInfixOf "Projected to go into overdraft." afterLastCard `shouldBe` True)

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

      it "rejects a blank scenario name with an HTTP 422 and an error banner, without creating a scenario (AUDIT-45)" $ do
        _ <- get "/forecast"
        response <-
          postHtmlForm "/forecast/scenarios" [("newScenarioName", ""), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
        liftIO (bodyContains "scenario must not be empty." response `shouldBe` True)

      it "clones an existing scenario's events and rates via cloneFromId, as an isolated #forecast-content fragment (TF2-04)" $ do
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
        _ <-
          postHtmlForm
            "/forecast/scenarios/1/rates"
            [("rateAccountId", "1"), ("ratePercent", "4.50"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        response <-
          postHtmlFormHx
            "/forecast/scenarios"
            [("newScenarioName", "Cloned Plan"), ("cloneFromId", "1"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (simpleStatus response `shouldBe` status200)
        liftIO (bodyContains "Cloned Plan" response `shouldBe` True)
        liftIO (bodyContains "Bonus" response `shouldBe` True)
        liftIO (bodyContains "4.50%" response `shouldBe` True)
        liftIO (bodyContainsCI "<!doctype html" response `shouldBe` False)
        liftIO (bodyContains "<nav" response `shouldBe` False)
        liftIO (bodyContains "id=\"cmd-palette\"" response `shouldBe` False)

    describe "DELETE-via-POST /forecast/scenarios/:id/delete" $
      it "refuses to delete the Baseline scenario with an HTTP 422 and an error banner (AUDIT-45)" $ do
        _ <- get "/forecast"
        response <- postHtmlForm "/forecast/scenarios/1/delete" [("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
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

      it "rejects an invalid amount with an HTTP 422 and an error banner, without adding a row (AUDIT-45)" $ do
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
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
        liftIO (bodyContains "Invalid amount." response `shouldBe` True)
        liftIO (bodyContains "BadEvent" response `shouldBe` False)

      it "rejects an unknown account with an HTTP 422 and an error banner, without adding a row (AUDIT-45)" $ do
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
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
        liftIO (bodyContains "Unknown account." response `shouldBe` True)
        liftIO (bodyContains "GhostEvent" response `shouldBe` False)

      it "rejects a zero amount with an error banner, without adding a row (TF2-04)" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "ZeroEvent")
            , ("evActionKind", "inflow")
            , ("evAccountId", "1")
            , ("evAmount", "0.00")
            , ("evCadence", "once")
            , ("evStartDate", "2026-01-15")
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
        liftIO (bodyContains "Invalid amount." response `shouldBe` True)
        liftIO (bodyContains "ZeroEvent" response `shouldBe` False)

      it "rejects a negative amount with an error banner, without adding a row (TF2-04)" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "NegativeEvent")
            , ("evActionKind", "inflow")
            , ("evAccountId", "1")
            , ("evAmount", "-5.00")
            , ("evCadence", "once")
            , ("evStartDate", "2026-01-15")
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
        liftIO (bodyContains "Invalid amount." response `shouldBe` True)
        liftIO (bodyContains "NegativeEvent" response `shouldBe` False)

      it "rejects a cross-budget-status transfer (on-budget to tracking), without adding a row (TF2-04)" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
        _ <- postHtmlForm "/accounts" [("name", "House Value"), ("accountType", "tracking")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/events"
            [ ("evName", "BadTransfer")
            , ("evActionKind", "transfer")
            , ("evAccountId", "1")
            , ("evCounterpartId", "2")
            , ("evAmount", "10.00")
            , ("evCadence", "once")
            , ("evStartDate", "2026-01-15")
            , ("evExpectedDay", "15")
            , ("ctxScenario", "1")
            , ("ctxHorizon", "6m")
            ]
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
        liftIO (bodyContains "Cannot transfer between an on-budget and a tracking account." response `shouldBe` True)
        liftIO (bodyContains "BadTransfer" response `shouldBe` False)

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

      it "rejects an invalid rate with an HTTP 422 and an error banner (AUDIT-45)" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/rates"
            [("rateAccountId", "1"), ("ratePercent", "not-a-rate"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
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

      it "rejects a rate outside [-50.00%, 50.00%], without saving it (AUDIT-45)" $ do
        _ <- get "/forecast"
        _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
        response <-
          postHtmlForm
            "/forecast/scenarios/1/rates"
            [("rateAccountId", "1"), ("ratePercent", "55.00"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
        liftIO (bodyContains "Growth rate must be between -50.00% and 50.00%." response `shouldBe` True)
        liftIO (bodyContains "55.00%" response `shouldBe` False)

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

      it "rejects an unknown recurring rule with an HTTP 422 and an error banner (AUDIT-45)" $ do
        _ <- get "/forecast"
        response <-
          postHtmlForm
            "/forecast/scenarios/1/rule-overrides"
            [("ovRuleId", "999"), ("ovPaused", "true"), ("ctxScenario", "1"), ("ctxHorizon", "6m")]
        liftIO (simpleStatus response `shouldBe` status422)
        liftIO (bodyContains "banner error" response `shouldBe` True)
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

  describe "CSRF enforcement on POST /forecast/scenarios" $
    it "rejects a scenario creation with no CSRF token at all, without creating a scenario (TF2-04)" $
      withRawTestApp $ \(csrf, app) -> do
        seedResp <- srequest' app (SRequest (mkRequest methodGet "/forecast" [hostHeader]) "")
        simpleStatus seedResp `shouldBe` status200
        let body = LBS.fromStrict (renderSimpleQuery False [("newScenarioName", "Sneaky"), ("ctxScenario", "1"), ("ctxHorizon", "6m")])
            sreq =
              SRequest
                ( mkRequest
                    methodPost
                    "/forecast/scenarios"
                    [hostHeader, cookieHeader csrf, (hContentType, "application/x-www-form-urlencoded")]
                )
                body
        resp <- srequest' app sreq
        simpleStatus resp `shouldBe` status403
        afterward <- srequest' app (SRequest (mkRequest methodGet "/forecast" [hostHeader]) "")
        bodyContains "Sneaky" afterward `shouldBe` False

hostHeader :: Header
hostHeader = (hHost, "localhost:8080")

cookieHeader :: CsrfToken -> Header
cookieHeader csrf = (hCookie, "bt_csrf=" <> TextEncoding.encodeUtf8 csrf.unCsrfToken)

mkRequest :: BS.ByteString -> BS.ByteString -> [Header] -> Request
mkRequest method path headers =
  (setPath defaultRequest path)
    { requestMethod = method
    , requestHeaders = headers
    , requestHeaderHost = lookup hHost headers
    }

srequest' :: Application -> SRequest -> IO SResponse
srequest' app sreq = runSession (srequest sreq) app

-- | Decodes an 'SResponse' body as lenient UTF-8 'Text' — same decode
-- 'Api.Setup.bodyContains' itself uses internally, exposed here so
-- 'chartPoints' can inspect the raw rendered SVG instead of only
-- checking a CSS class name is present somewhere in the page (TF2-02).
bodyText :: SResponse -> Text
bodyText = TL.toStrict . TLE.decodeUtf8With TextEncodingError.lenientDecode . simpleBody

-- | Every @(x, y)@ coordinate pair out of the one
-- @\<polyline ... class="cls" ... points="..." ...\>@ in @body@ whose
-- @class@ is exactly @cls@ — AUDIT-46 item 4: finds the whole
-- @\<polyline ...\>@ tag first and reads its @points@ attribute out of
-- that, rather than assuming (as the old implementation did) that
-- 'Api.Svg.points_' is always listed before @class_@ at every
-- 'Api.Svg.continuationChart' call site, so the chart-join-vertex tests
-- above can assert the actual\/projected\/compare polylines meet at a
-- shared @(x, y)@ regardless of future attribute reordering. Every
-- chart coordinate is a non-negative 'Integer' ('Api.Svg.scaleToRange'\'s
-- own range is always @[0, chartH]@ or @[0, chartW]@), so no sign
-- handling is needed here. Returns @[]@ on anything that doesn't parse
-- (no such @class@, a malformed @points@ attribute) rather than
-- erroring, same "degrade cleanly" shape as 'Api.Svg.continuationChart'
-- itself.
chartPoints :: Text -> Text -> [(Integer, Integer)]
chartPoints cls body = case findPolylineTag body >>= extractAttr "points" of
  Nothing  -> []
  Just raw -> [pt | pair <- Text.words raw, Just pt <- [parsePair pair]]
  where
    classMarker = "class=\"" <> cls <> "\""

    -- | The full text of the first @\<polyline ...\>@ tag (up to, but
    -- not including, its closing @\>@) whose attributes contain
    -- @class="cls"@ verbatim — re-tried against every later @\<polyline@
    -- occurrence until one matches or the body runs out, so a
    -- same-prefixed class elsewhere (@"chart-line-actual"@ vs.
    -- @"chart-line-actual-compare"@) never false-matches, since the
    -- trailing quote in @classMarker@ is itself part of the search key.
    findPolylineTag :: Text -> Maybe Text
    findPolylineTag remaining
      | Text.null afterOpen = Nothing
      | classMarker `Text.isInfixOf` tagContent = Just tagContent
      | otherwise = findPolylineTag (Text.drop 1 afterCloseAngle)
      where
        afterOpen = snd (Text.breakOn "<polyline" remaining)
        (tagContent, afterCloseAngle) = Text.breakOn ">" afterOpen

    extractAttr :: Text -> Text -> Maybe Text
    extractAttr name tag
      | Text.null valueAndRest = Nothing
      | otherwise = Just value
      where
        marker = name <> "=\""
        valueAndRest = snd (Text.breakOn marker tag)
        (value, _) = Text.breakOn "\"" (Text.drop (Text.length marker) valueAndRest)

    parsePair pair = case Text.breakOn "," pair of
      (xText, yRaw)
        | Text.null yRaw -> Nothing
        | otherwise -> (,) <$> readInteger xText <*> readInteger (Text.drop 1 yRaw)
    readInteger = parseBoundedInteger 10 0 1000000

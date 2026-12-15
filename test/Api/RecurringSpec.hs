module Api.RecurringSpec (spec) where

import Api.Middleware (CsrfToken (unCsrfToken))
import Api.Setup (bodyContains, bodyContainsCI, getAcceptJson, withRawTestApp, withTestApp)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding as TextEncoding
import Network.HTTP.Types
  ( hCookie
  , hLocation
  , methodPost
  , status303
  , status400
  , status403
  , status404
  )
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai (Application, defaultRequest, requestHeaderHost, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleBody, simpleHeaders, simpleStatus), runSession, setPath, srequest)
import Test.Hspec
import Test.Hspec.Wai

spec :: Spec
spec = do
  withTestApp mainSpec
  csrfSpec

mainSpec :: SpecWith ((), Application)
mainSpec = do
  describe "GET /recurring" $ do
    it "shows the empty state with KPI cards" $ do
      response <- get "/recurring"
      liftIO (bodyContains "Fixed Obligations / mo" response `shouldBe` True)
      liftIO (bodyContains "None yet." response `shouldBe` True)

    it "with Accept: application/json returns JSON, never the csrf token (Track 9 Step API-1) -- mutations here are unchanged, HTML-only" $ do
      response <- getAcceptJson "/recurring"
      liftIO (bodyContains "\"csrf\"" response `shouldBe` False)
      liftIO (bodyContains "<!doctype" response `shouldBe` False)
      liftIO (bodyContains "\"fixedBaselineCents\"" response `shouldBe` True)

    it "is a full page linking the vendored static assets, and the site nav links to it" $ do
      response <- get "/recurring"
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)
      liftIO (bodyContains "href=\"/recurring\"" response `shouldBe` True)

    it "shows a newly created fixed rule in the Fixed Obligations table" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <-
        postHtmlForm
          "/recurring"
          [ ("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00")
          , ("rfCadence", "monthly"), ("rfExpectedDay", "1"), ("rfIsFixed", "true")
          ]
      response <- get "/recurring"
      liftIO (bodyContains "Rent" response `shouldBe` True)
      liftIO (bodyContains "1000.00" response `shouldBe` True)

  describe "full CRUD roundtrip" $
    it "creates, edits, archives, and unarchives a recurring rule" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Entertainment")]
      _ <- postHtmlForm "/categories" [("categoryName", "Streaming"), ("groupId", "1")]

      createResp <-
        postHtmlForm
          "/recurring"
          [("name", "Netflix"), ("rfCategoryId", "1"), ("rfAmount", "15.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "15")]
      liftIO (simpleStatus createResp `shouldBe` status303)
      afterCreate <- get "/recurring"
      liftIO (bodyContains "Netflix" afterCreate `shouldBe` True)

      editResp <-
        postHtmlForm
          "/recurring/1/edit"
          [("name", "Netflix Premium"), ("rfCategoryId", "1"), ("rfAmount", "19.99"), ("rfCadence", "monthly"), ("rfExpectedDay", "15")]
      liftIO (simpleStatus editResp `shouldBe` status303)
      afterEdit <- get "/recurring"
      liftIO (bodyContains "Netflix Premium" afterEdit `shouldBe` True)
      liftIO (bodyContains "19.99" afterEdit `shouldBe` True)

      archiveResp <- postHtmlForm "/recurring/1/archive" []
      liftIO (simpleStatus archiveResp `shouldBe` status303)
      afterArchive <- get "/recurring"
      liftIO (bodyContains "Archived Rules" afterArchive `shouldBe` True)

      unarchiveResp <- postHtmlForm "/recurring/1/unarchive" []
      liftIO (simpleStatus unarchiveResp `shouldBe` status303)
      afterUnarchive <- get "/recurring"
      liftIO (bodyContains "Netflix Premium" afterUnarchive `shouldBe` True)

  describe "validation errors (never a bare 500)" $ do
    it "rejects an unknown category with a 400 and an error banner" $ do
      response <-
        postHtmlForm
          "/recurring"
          [("name", "X"), ("rfCategoryId", "999"), ("rfAmount", "10.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "Unknown category" response `shouldBe` True)

    it "editing an unknown rule id returns 404" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      response <-
        postHtmlForm
          "/recurring/999/edit"
          [("name", "X"), ("rfCategoryId", "1"), ("rfAmount", "10.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]
      liftIO (simpleStatus response `shouldBe` status404)

    it "rejects an invalid /recurring/fund month with a 400" $ do
      response <- postHtmlForm "/recurring/fund" [("frfMonth", "not-a-month"), ("frfMode", "fixed")]
      liftIO (simpleStatus response `shouldBe` status400)

  describe "POST /recurring/fund" $
    it "funds fixed obligations into the budget, idempotently" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-01"), ("payee", "Salary"), ("amount", "2000.00")]
      _ <-
        postHtmlForm
          "/recurring"
          [ ("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00")
          , ("rfCadence", "monthly"), ("rfExpectedDay", "1"), ("rfIsFixed", "true")
          ]

      fundResp <- postHtmlForm "/recurring/fund" [("frfMonth", "2026-11"), ("frfMode", "fixed")]
      liftIO (simpleStatus fundResp `shouldBe` status303)
      liftIO (lookup hLocation (simpleHeaders fundResp) `shouldBe` Just "/recurring?month=2026-11&funded=1")

      afterFund <- get "/recurring?month=2026-11&funded=1"
      liftIO (bodyContains "Funded 1 categories for 2026-11." afterFund `shouldBe` True)

      budgetAfterFirst <- get "/budget?month=2026-11"
      -- Track Settings SET-1: /budget's own amounts go through
      -- 'Domain.Settings.formatMoney' (default locale en-US), which
      -- groups thousands — unlike /recurring's plain, ungrouped
      -- 'Api.Money.centsToEuroText' above.
      liftIO (bodyContains "1,000.00" budgetAfterFirst `shouldBe` True)

      -- A second click is a no-op: nothing left to fund, and the
      -- budget page (in particular Ready to Assign) is byte-identical.
      fundResp2 <- postHtmlForm "/recurring/fund" [("frfMonth", "2026-11"), ("frfMode", "fixed")]
      liftIO (simpleStatus fundResp2 `shouldBe` status303)
      liftIO (lookup hLocation (simpleHeaders fundResp2) `shouldBe` Just "/recurring?month=2026-11&funded=0")

      afterFund2 <- get "/recurring?month=2026-11&funded=0"
      liftIO (bodyContains "All recurring categories already funded for 2026-11." afterFund2 `shouldBe` True)

      budgetAfterSecond <- get "/budget?month=2026-11"
      liftIO (simpleBody budgetAfterSecond `shouldBe` simpleBody budgetAfterFirst)

  describe "POST /recurring/fund with mode=all (AUDIT-35)" $
    it "funds a fixed and a discretionary rule in one click, leaving the correct Ready to Assign" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <- postHtmlForm "/category-groups" [("name", "Entertainment")]
      _ <- postHtmlForm "/categories" [("categoryName", "Streaming"), ("groupId", "2")]
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-01"), ("payee", "Salary"), ("amount", "3000.00")]
      _ <-
        postHtmlForm
          "/recurring"
          [ ("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00")
          , ("rfCadence", "monthly"), ("rfExpectedDay", "1"), ("rfIsFixed", "true")
          ]
      _ <-
        postHtmlForm
          "/recurring"
          [("name", "Netflix"), ("rfCategoryId", "2"), ("rfAmount", "500.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]

      fundResp <- postHtmlForm "/recurring/fund" [("frfMonth", "2026-11"), ("frfMode", "all")]
      liftIO (simpleStatus fundResp `shouldBe` status303)
      liftIO (lookup hLocation (simpleHeaders fundResp) `shouldBe` Just "/recurring?month=2026-11&funded=2")

      budgetAfter <- get "/budget?month=2026-11"
      -- Track Settings SET-1: /budget groups thousands (default locale
      -- en-US) — see the same note on the single-rule test above.
      liftIO (bodyContains "1,000.00" budgetAfter `shouldBe` True)
      liftIO (bodyContains "500.00" budgetAfter `shouldBe` True)
      -- budgetBalancesAccounts (Invariant 1): 3000.00 inflow - 1000.00
      -- - 500.00 assigned leaves exactly 1500.00 Ready to Assign.
      liftIO (bodyContains "Ready to Assign: 1,500.00" budgetAfter `shouldBe` True)

  describe "POST /recurring targeting an archived category (AUDIT-35)" $
    it "is rejected with a 400 and a clear error banner" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <- postHtmlForm "/categories/1/archive" []
      response <-
        postHtmlForm
          "/recurring"
          [("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "archived category" response `shouldBe` True)

  describe "POST /recurring with quarterly/annual cadence (AUDIT-35)" $ do
    it "creates a quarterly rule when a valid anchor month is given" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Insurance")]
      _ <- postHtmlForm "/categories" [("categoryName", "Car Insurance"), ("groupId", "1")]
      response <-
        postHtmlForm
          "/recurring"
          [ ("name", "Car Insurance"), ("rfCategoryId", "1"), ("rfAmount", "300.00")
          , ("rfCadence", "quarterly"), ("rfExpectedDay", "1"), ("rfAnchorMonth", "2")
          ]
      liftIO (simpleStatus response `shouldBe` status303)
      afterCreate <- get "/recurring"
      liftIO (bodyContains "Car Insurance" afterCreate `shouldBe` True)
      liftIO (bodyContains "Quarterly" afterCreate `shouldBe` True)

    it "rejects a quarterly rule missing its anchor month with a 400" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Insurance")]
      _ <- postHtmlForm "/categories" [("categoryName", "Car Insurance"), ("groupId", "1")]
      response <-
        postHtmlForm
          "/recurring"
          [ ("name", "Car Insurance"), ("rfCategoryId", "1"), ("rfAmount", "300.00")
          , ("rfCadence", "quarterly"), ("rfExpectedDay", "1")
          ]
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "Anchor month" response `shouldBe` True)

    it "rejects an annual rule with an out-of-range anchor month with a 400" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Insurance")]
      _ <- postHtmlForm "/categories" [("categoryName", "Home Insurance"), ("groupId", "1")]
      response <-
        postHtmlForm
          "/recurring"
          [ ("name", "Home Insurance"), ("rfCategoryId", "1"), ("rfAmount", "600.00")
          , ("rfCadence", "annual"), ("rfExpectedDay", "1"), ("rfAnchorMonth", "13")
          ]
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "Anchor month" response `shouldBe` True)

  describe "archiving a category an active recurring rule still targets (AUDIT-34)" $
    it "is blocked, so /recurring never has to render an active rule against an archived category" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <-
        postHtmlForm
          "/recurring"
          [("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]
      -- Before AUDIT-34, the category carried no balance yet so this
      -- archive used to succeed even with the rule above still
      -- targeting it (the scenario the old "(archived)" editRuleForm
      -- label test here exercised) — leaving /recurring counting the
      -- rule as StatusDue forever while "Fund All Recurring" silently
      -- skipped it. Now it's rejected outright; see
      -- test/Api/CategoriesSpec.hs for the error-banner assertion.
      _ <- postHtmlForm "/categories/1/archive" []
      response <- get "/recurring"
      liftIO (bodyContains "Rent" response `shouldBe` True)
      liftIO (bodyContains "Rent (archived)" response `shouldBe` False)

  describe "unarchiving a rule onto an archived target category (AUDIT-34)" $
    it "rejects with a 400 and an error banner, leaving the rule archived" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <-
        postHtmlForm
          "/recurring"
          [("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]
      _ <- postHtmlForm "/recurring/1/archive" []
      _ <- postHtmlForm "/categories/1/archive" []
      response <- postHtmlForm "/recurring/1/unarchive" []
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "archived category" response `shouldBe` True)
      afterRejectedUnarchive <- get "/recurring"
      liftIO (bodyContains "Archived Rules" afterRejectedUnarchive `shouldBe` True)

  describe "negative ?funded= (AUDIT-28)" $
    it "ignores a negative funded count instead of showing a nonsensical banner" $ do
      response <- get "/recurring?funded=-1"
      liftIO (bodyContains "Funded" response `shouldBe` False)
      liftIO (bodyContains "already funded" response `shouldBe` False)

  describe "CSP compliance" $
    it "never renders an inline style=\" attribute, even with rules and status badges present" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <-
        postHtmlForm
          "/recurring"
          [ ("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00")
          , ("rfCadence", "monthly"), ("rfExpectedDay", "1"), ("rfIsFixed", "true")
          ]
      response <- get "/recurring"
      liftIO (bodyContains "style=\"" response `shouldBe` False)

csrfSpec :: Spec
csrfSpec =
  describe "CSRF enforcement" $
    it "rejects a POST with no CSRF proof at all (no X-CSRF-Token header, no _csrf field) with 403" $
      withRawTestApp $ \(csrf, app) -> do
        let body =
              LBS.fromStrict
                ( renderSimpleQuery
                    False
                    [("name", "Netflix"), ("rfCategoryId", "1"), ("rfAmount", "10.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]
                )
            req =
              defaultRequest
                { requestMethod = methodPost
                , requestHeaderHost = Just "localhost:8080"
                , requestHeaders =
                    [ ("Host", "localhost:8080")
                    , (hCookie, "bt_csrf=" <> TextEncoding.encodeUtf8 csrf.unCsrfToken)
                    , ("Content-Type", "application/x-www-form-urlencoded")
                    ]
                }
        resp <- runSession (srequest (SRequest (setPath req "/recurring") body)) app
        simpleStatus resp `shouldBe` status403

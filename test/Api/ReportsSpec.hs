module Api.ReportsSpec (spec) where

import Api.Setup (bodyContains, bodyContainsCI, expectJsonEnvelope, getAcceptJson, withTestApp)
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Network.HTTP.Types (status200)
import Network.Wai.Test (SResponse (simpleBody))
import Test.Hspec
import Test.Hspec.Wai

-- | How many times @needle@ appears in the response body — used where
-- a single figure (e.g. "500.00") can legitimately appear in more than
-- one place on the page, so the test needs to distinguish "appears
-- once" from "appears in the cash-flow row too".
occurrences :: TL.Text -> SResponse -> Int
occurrences needle = fromIntegral . TL.count needle . TLE.decodeUtf8 . simpleBody

spec :: Spec
spec = withTestApp $ do
  describe "GET /reports" $ do
    it "shows an empty report as long as there is no data" $
      get "/reports" `shouldRespondWith` 200

    it "is a full page linking the vendored static assets" $ do
      response <- get "/reports"
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

    it "is linked from the site nav" $ do
      response <- get "/accounts"
      liftIO (bodyContains "href=\"/reports\"" response `shouldBe` True)

    it "with Accept: application/json returns the PageResponse envelope (Track 9 Step API-1)" $ do
      response <- getAcceptJson "/reports"
      _ <- liftIO (expectJsonEnvelope status200 response)
      liftIO (bodyContains "\"netWorth\"" response `shouldBe` True)

  describe "net worth KPIs (On-Budget + Tracking math)" $
    it "sums on-budget cash and tracking assets into one net worth figure" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Brokerage"), ("accountType", "tracking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-01-10"), ("payee", "Salary"), ("amount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "2"), ("date", "2026-01-10"), ("payee", "Deposit"), ("amount", "50.00")]
      response <- get "/reports?month=2026-01&range=1"
      liftIO (bodyContains "150.00" response `shouldBe` True) -- Total Net Worth
      liftIO (bodyContains "100.00" response `shouldBe` True) -- On-Budget Liquid Cash
      liftIO (bodyContains "50.00" response `shouldBe` True) -- Tracking Investments/Assets

  describe "AUDIT-46-F3: nl-NL locale formats /reports' KPI figures" $
    it "shows a grouped 1.234,56 Total Net Worth KPI under an nl-NL locale" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/settings"
          [ ("theme", "system")
          , ("accent", "slate")
          , ("density", "comfortable")
          , ("locale", "nl-NL")
          , ("landing", "/budget")
          , ("overspendPolicy", "strict_rta_reset")
          , ("surplusPolicy", "keep_in_category")
          , ("surplusCap", "")
          ]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-01-10"), ("payee", "Salary"), ("amount", "1234.56")]
      response <- get "/reports?month=2026-01&range=1"
      liftIO (bodyContains "kpi-value\">1.234,56<" response `shouldBe` True) -- Total Net Worth KPI, grouped (not just #accounts-strip's own balance)

  describe "historical net worth after archiving an account (spec §2.1 Historical Truth Rule)" $
    it "keeps an earlier month's balance in the net-worth series after the account is later archived" $ do
      _ <- postHtmlForm "/accounts" [("name", "Bank A"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Bank B"), ("accountType", "checking")]

      -- January: Bank A holds EUR 100 alone.
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-01-10"), ("payee", "Salary"), ("amount", "100.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      _ <- postHtmlForm "/accounts/1/reconcile" [("statementBalance", "100.00")]

      -- February: the whole balance moves to Bank B, zeroing Bank A.
      _ <-
        postHtmlForm
          "/transactions/transfer"
          [ ("fromAccountId", "1")
          , ("toAccountId", "2")
          , ("date", "2026-02-10")
          , ("amount", "100.00")
          ]
      _ <- postHtmlForm "/transactions/2/clear" []
      _ <- postHtmlForm "/accounts/1/reconcile" [("statementBalance", "0.00")]

      -- Bank A is now zero-balance and fully reconciled, so it can be archived.
      archiveResponse <- postHtmlForm "/accounts/1/archive" []
      liftIO (bodyContains "Archived" archiveResponse `shouldBe` True)

      -- January's net worth must still read EUR 100, not EUR 0 — Bank
      -- A's archived status must never retroactively erase it.
      januaryResponse <- get "/reports?month=2026-01&range=1"
      liftIO (bodyContains "100.00" januaryResponse `shouldBe` True)

  describe "monthly spending breakdown (refund netting)" $
    it "nets a same-month refund against its outflow, instead of counting them separately" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Shopping")]
      _ <- postHtmlForm "/categories" [("categoryName", "Clothing"), ("groupId", "1")]
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1"), ("date", "2026-01-10"), ("payee", "Store")
          , ("lineCategoryId", "1"), ("lineAmount", "100.00")
          ]
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1"), ("date", "2026-01-15"), ("payee", "Refund")
          , ("lineCategoryId", "1"), ("lineAmount", "-40.00")
          ]
      response <- get "/reports?month=2026-01&range=1"
      liftIO (bodyContains "Clothing" response `shouldBe` True)
      liftIO (bodyContains "60.00" response `shouldBe` True)

  describe "cash flow excludeOpening toggle" $
    it "drops the Inflows figure from the cash-flow row only, when ?excludeOpening=true" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-01-05"), ("payee", "Opening Balance"), ("amount", "500.00")]
      includedResponse <- get "/reports?month=2026-01&range=1"
      excludedResponse <- get "/reports?month=2026-01&range=1&excludeOpening=true"
      liftIO (bodyContains "included in Inflows below" includedResponse `shouldBe` True)
      liftIO (bodyContains "excluded from Inflows below" excludedResponse `shouldBe` True)
      -- EUR 500.00 legitimately appears more than once on the page
      -- (net worth, the On-Budget KPI, the account snapshot) in both
      -- responses equally — the toggle should only zero out the
      -- cash-flow table's own Inflows *and* Net Cash Flow cells
      -- (there's no spending this month, so with the opening inflow
      -- excluded both read EUR 0.00), two fewer "500.00" than the
      -- default (included) response.
      liftIO (occurrences "500.00" includedResponse - occurrences "500.00" excludedResponse `shouldBe` 2)

  describe "UX-P2: opening-balance toggle is a matching outline toggle button" $ do
    it "renders role=\"button\" aria-pressed=\"false\" by default" $ do
      response <- get "/reports"
      liftIO (bodyContains "role=\"button\" class=\"outline btn-sm\" aria-pressed=\"false\"" response `shouldBe` True)

    it "renders aria-pressed=\"true\" once ?excludeOpening=true is active" $ do
      response <- get "/reports?excludeOpening=true"
      liftIO (bodyContains "aria-pressed=\"true\"" response `shouldBe` True)

  describe "CSP compliance" $
    it "never renders an inline style=\" attribute, even with chart data present" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Brokerage"), ("accountType", "tracking")]
      _ <- postHtmlForm "/category-groups" [("name", "Shopping")]
      _ <- postHtmlForm "/categories" [("categoryName", "Clothing"), ("groupId", "1")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-01-05"), ("payee", "Salary"), ("amount", "500.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "2"), ("date", "2026-01-05"), ("payee", "Deposit"), ("amount", "200.00")]
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1"), ("date", "2026-01-10"), ("payee", "Store")
          , ("lineCategoryId", "1"), ("lineAmount", "50.00")
          ]
      response <- get "/reports?month=2026-01&range=3"
      liftIO (bodyContains "style=\"" response `shouldBe` False)

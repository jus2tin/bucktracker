module Api.AccountsSpec (spec) where

import Api.Setup (bodyContains, bodyContainsCI, expectJsonEnvelope, getAcceptJson, localToday, postHtmlFormAcceptJson, postHtmlFormHx, withTestApp)
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Data.Text.Encoding.Error as TextEncodingError
import Data.Time (showGregorian)
import Network.HTTP.Types (hLocation, status200, status422)
import Network.Wai.Test (SResponse (simpleBody, simpleStatus), simpleHeaders)
import Test.Hspec
import Test.Hspec.Wai

spec :: Spec
spec = withTestApp $ do
  describe "GET /" $
    it "redirects to /budget" $ do
      response <- get "/"
      liftIO (response `shouldSatisfy` ((== Just "/budget") . lookup hLocation . simpleHeaders))

  describe "GET /accounts" $ do
    it "shows an empty table as long as there are no accounts" $
      get "/accounts" `shouldRespondWith` 200

    it "is a full page linking the vendored static assets" $ do
      response <- get "/accounts"
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)
      liftIO (bodyContains "/static/htmx.min.js" response `shouldBe` True)
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

  describe "content negotiation (Track 9 Step API-1)" $ do
    it "GET /accounts with Accept: application/json returns the PageResponse envelope" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking Account"), ("accountType", "checking")]
      response <- getAcceptJson "/accounts"
      _ <- liftIO (expectJsonEnvelope status200 response)
      liftIO (bodyContains "Checking Account" response `shouldBe` True)

    it "a failed POST /accounts with Accept: application/json still returns the 422 envelope, not a redirect/HTML error page" $ do
      response <- postHtmlFormAcceptJson "/accounts" [("name", ""), ("accountType", "checking")]
      _ <- liftIO (expectJsonEnvelope status422 response)
      liftIO (bodyContains "Name must not be empty" response `shouldBe` True)

  describe "fragment vs. full page (S-1 fix)" $ do
    it "a plain (non-HTMX) POST gets a full page back, not a bare fragment" $ do
      response <- postHtmlForm "/accounts" [("name", "Checking Account"), ("accountType", "checking")]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)
      liftIO (bodyContains "<nav" response `shouldBe` True)

    it "an HTMX POST (HX-Request: true) gets just the #accounts-content fragment" $ do
      response <- postHtmlFormHx "/accounts" [("name", "Checking Account"), ("accountType", "checking")]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` False)
      liftIO (bodyContains "<nav" response `shouldBe` False)
      liftIO (bodyContains "Checking Account" response `shouldBe` True)

  describe "POST /accounts" $ do
    it "creates an account and shows it in the table" $ do
      response <- postHtmlForm "/accounts" [("name", "Checking Account"), ("accountType", "checking")]
      liftIO (bodyContains "Checking Account" response `shouldBe` True)

    it "escapes a <script>/\"/'/& payload in an account name instead of rendering it as live HTML (AUDIT-33 XSS regression)" $ do
      response <- postHtmlForm "/accounts" [("name", "<script>alert(1)</script> \"quoted\" 'single' & more"), ("accountType", "checking")]
      liftIO (bodyContains "<script>alert(1)</script>" response `shouldBe` False)
      liftIO (bodyContains "&lt;script&gt;alert(1)&lt;/script&gt;" response `shouldBe` True)
      liftIO (bodyContains "\"quoted\" 'single' & more" response `shouldBe` False)
      liftIO (bodyContains "&amp; more" response `shouldBe` True)

    it "rejects an empty name with an error message, without adding a row" $ do
      response <- postHtmlForm "/accounts" [("name", ""), ("accountType", "checking")]
      liftIO (bodyContains "Name must not be empty" response `shouldBe` True)

    it "rejects an empty name with a 422, not a 200 (Track 9 Step API-1: an honest validation-error status)" $ do
      response <- postHtmlForm "/accounts" [("name", ""), ("accountType", "checking")]
      liftIO (simpleStatus response `shouldBe` status422)

  describe "IBAN rejection (AUDIT-42: a 422 banner, never a 500 or a silently dropped IBAN)" $ do
    it "rejects creating an account with an IBAN already in use, or an invalid one" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking"), ("accountIban", "NL91ABNA0417164300")]
      duplicate <- postHtmlForm "/accounts" [("name", "Second"), ("accountType", "checking"), ("accountIban", "NL91 ABNA 0417 1643 00")]
      liftIO (simpleStatus duplicate `shouldBe` status422)
      liftIO (bodyContains "already linked to this IBAN" duplicate `shouldBe` True)
      invalid <- postHtmlForm "/accounts" [("name", "Third"), ("accountType", "checking"), ("accountIban", replicate 35 '1')]
      liftIO (simpleStatus invalid `shouldBe` status422)
      liftIO (bodyContains "Invalid IBAN" invalid `shouldBe` True)

    it "rejects linking a duplicate or invalid IBAN afterward, keeping the account's current one" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking"), ("accountIban", "NL91ABNA0417164300")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings"), ("accountIban", "NL11ABNA0417164311")]
      duplicate <- postHtmlForm "/accounts/2/iban" [("iban", "NL91ABNA0417164300")]
      liftIO (simpleStatus duplicate `shouldBe` status422)
      invalid <- postHtmlForm "/accounts/2/iban" [("iban", replicate 35 '1')]
      liftIO (simpleStatus invalid `shouldBe` status422)
      page <- get "/accounts"
      liftIO (bodyContains "NL11ABNA0417164311" page `shouldBe` True)

  describe "POST /accounts/:id/archive" $ do
    it "archives the account: the button disappears, the status changes" $ do
      _ <- postHtmlForm "/accounts" [("name", "Old Account"), ("accountType", "cash")]
      response <- postHtmlForm "/accounts/1/archive" []
      liftIO (bodyContains "Archived" response `shouldBe` True)
      liftIO (bodyContains "Archive<" response `shouldBe` False)
      liftIO (bodyContains "Unarchive" response `shouldBe` True)

    it "rejects archiving an account with a non-zero balance, without changing anything" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      today <- liftIO (showGregorian <$> localToday)
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "100.00")]
      response <- postHtmlForm "/accounts/1/archive" []
      liftIO (bodyContains "non-zero balance" response `shouldBe` True)
      liftIO (bodyContains "Archived" response `shouldBe` False)
      liftIO (simpleStatus response `shouldBe` status422)

    it "rejects archiving a zero-balance account that still has unreconciled rows (AUDIT-04)" $ do
      -- Offsetting +100/-100 nets to a zero balance, but neither row
      -- has been reconciled — archiving must not permanently hide the
      -- only way left to reconcile them (Api.Accounts.reconcileCell).
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      today <- liftIO (showGregorian <$> localToday)
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Correction"), ("amount", "-100.00")]
      response <- postHtmlForm "/accounts/1/archive" []
      liftIO (bodyContains "unreconciled transactions" response `shouldBe` True)
      liftIO (bodyContains "Archived" response `shouldBe` False)

  describe "POST /accounts/:id/unarchive" $
    it "unarchives the account: the status reverts, Archive comes back" $ do
      _ <- postHtmlForm "/accounts" [("name", "Old Account"), ("accountType", "cash")]
      _ <- postHtmlForm "/accounts/1/archive" []
      response <- postHtmlForm "/accounts/1/unarchive" []
      liftIO (bodyContains "Archived" response `shouldBe` False)
      liftIO (bodyContains "Archive<" response `shouldBe` True)

  describe "the reconcile control on an archived account" $
    it "is hidden once the account is archived" $ do
      _ <- postHtmlForm "/accounts" [("name", "Old Account"), ("accountType", "cash")]
      _ <- postHtmlForm "/accounts/1/archive" []
      response <- get "/accounts"
      liftIO (bodyContains "statementBalance" response `shouldBe` False)

  describe "onboarding" $
    it "shows a hint to add the first account when there are none yet" $ do
      response <- get "/accounts"
      liftIO (bodyContains "No accounts yet" response `shouldBe` True)

  describe "GET /accounts (balance column)" $
    it "shows an account's running balance, not just its name/type/status" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking Account"), ("accountType", "checking")]
      today <- liftIO (showGregorian <$> localToday)
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "123.45")]
      liftIO (bodyContains "123.45" response `shouldBe` True) -- sanity: the inflow itself was accepted
      accountsPage <- get "/accounts"
      liftIO (bodyContains "123.45" accountsPage `shouldBe` True)

  describe "POST /accounts/:id/reconcile" $ do
    it "reconciles when the statement balance matches the cleared balance" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      today <- liftIO (showGregorian <$> localToday)
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "100.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      response <- postHtmlForm "/accounts/1/reconcile" [("statementBalance", "100.00")]
      liftIO (bodyContains "reconciled" response `shouldBe` True)
      -- the actual status change lives on the Transactions page, not Accounts
      transactionsPage <- get "/transactions"
      liftIO (bodyContains "reconciled" transactionsPage `shouldBe` True)

    it "rejects a mismatched statement balance, without changing anything" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      today <- liftIO (showGregorian <$> localToday)
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "100.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      response <- postHtmlForm "/accounts/1/reconcile" [("statementBalance", "999.00")]
      -- not "Doesn't match": Lucid HTML-escapes the apostrophe, so the
      -- raw string wouldn't be found verbatim in the response body
      liftIO (bodyContains "Nothing was changed" response `shouldBe` True)
      transactionsPage <- get "/transactions"
      -- "status-reconciled" (the badge's own CSS class/text), not the
      -- bare substring "reconciled": the persistent Accounts Strip
      -- (Track UX Step UX-2) always shows "Never reconciled" on this
      -- page too, which would otherwise make this assertion vacuous.
      liftIO (bodyContains "status-reconciled" transactionsPage `shouldBe` False)

    it "rejects an unknown account, without creating or changing anything" $ do
      response <- postHtmlForm "/accounts/999/reconcile" [("statementBalance", "0.00")]
      liftIO (bodyContains "Unknown account" response `shouldBe` True)

    it "reconciles a negative (overdrawn) statement balance (S-2.2 fix)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      today <- liftIO (showGregorian <$> localToday)
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "50.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1")
          , ("date", today)
          , ("payee", "Supermarket")
          , ("lineCategoryId", "1")
          , ("lineAmount", "80.00")
          ]
      _ <- postHtmlForm "/transactions/2/clear" []
      -- cleared = 50.00 - 80.00 = -30.00
      response <- postHtmlForm "/accounts/1/reconcile" [("statementBalance", "-30.00")]
      liftIO (bodyContains "reconciled" response `shouldBe` True)

  describe "POST /accounts/backup (Track B §3.2)" $
    it "creates a verified backup file and shows a success banner" $ do
      response <- postHtmlForm "/accounts/backup" []
      liftIO (bodyContains "Backup created and verified: bucktracker-" response `shouldBe` True)

  describe "persistent Accounts Strip (Track UX Step UX-2)" $ do
    it "shows 'Never reconciled' before, and 'Reconciled <today>' after, reconciling" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      today <- liftIO (showGregorian <$> localToday)
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "100.00")]
      beforeReconcile <- get "/accounts"
      liftIO (bodyContains "Never reconciled" beforeReconcile `shouldBe` True)
      _ <- postHtmlForm "/transactions/1/clear" []
      _ <- postHtmlForm "/accounts/1/reconcile" [("statementBalance", "100.00")]
      afterReconcile <- get "/accounts"
      liftIO (bodyContains "Reconciled " afterReconcile `shouldBe` True)
      liftIO (bodyContains "Never reconciled" afterReconcile `shouldBe` False)

    it "the strip's own reconcile drawer renders a hidden returnTo=accounts-strip field (AUDIT-46, 'Api.View.Common.ReturnAccountsStrip')" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- get "/accounts"
      liftIO (bodyContains "name=\"returnTo\"" response `shouldBe` True)
      liftIO (bodyContains "value=\"accounts-strip\"" response `shouldBe` True)

    it "reconciling via the strip's own drawer (returnTo=accounts-strip) re-renders just #accounts-strip, with no <nav> and no #accounts-content" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      today <- liftIO (showGregorian <$> localToday)
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "100.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      response <-
        postHtmlFormHx "/accounts/1/reconcile" [("statementBalance", "100.00"), ("returnTo", "accounts-strip")]
      liftIO (bodyContains "id=\"accounts-strip\"" response `shouldBe` True)
      liftIO (bodyContains "<nav" response `shouldBe` False)
      liftIO (bodyContains "id=\"accounts-content\"" response `shouldBe` False)

    it "reconciling from the strip with a mismatched statement balance wraps its error banner *inside* <aside id=\"accounts-strip\">, as a single-root response (UX2-01)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      today <- liftIO (showGregorian <$> localToday)
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", today), ("payee", "Salary"), ("amount", "100.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      response <-
        postHtmlFormHx "/accounts/1/reconcile" [("statementBalance", "999.00"), ("returnTo", "accounts-strip")]
      liftIO (bodyStartsWith "<aside id=\"accounts-strip\"" response `shouldBe` True)
      liftIO (bodyContains "Nothing was changed" response `shouldBe` True)

-- | Whether the response body starts with @needle@ (UX2-01: a single
-- root element, never a banner rendered as a stray sibling *before*
-- @\<aside id="accounts-strip"\>@) — same lenient-UTF-8 decoding as
-- 'Api.Setup.bodyContains'.
bodyStartsWith :: String -> SResponse -> Bool
bodyStartsWith needle = (TL.pack needle `TL.isPrefixOf`) . TLE.decodeUtf8With TextEncodingError.lenientDecode . simpleBody

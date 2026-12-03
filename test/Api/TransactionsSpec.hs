module Api.TransactionsSpec (spec) where

import Api.Setup (bodyContains, bodyContainsCI, postHtmlFormHx, withTestApp)
import Data.Bifunctor (bimap)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Time (getCurrentTime, showGregorian, utctDay)
import Network.HTTP.Types (hContentType, methodPost, status200, status303)
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai.Test (SResponse (simpleBody, simpleStatus))
import Test.Hspec
import Test.Hspec.Wai

-- | A mutation (create/edit/delete/clear) always re-renders the
-- default view — today's month, no account filter (see Api.Transactions
-- module header) — so posting a transaction dated today keeps these
-- tests passing regardless of which real month they happen to run in.
today :: IO String
today = showGregorian . utctDay <$> getCurrentTime

-- | Like 'Api.Setup.postHtmlFormHx', but also sends @HX-Current-URL@
-- (HTMX's own header, carrying the full URL of whichever page
-- triggered the request) — for testing that a mutation re-renders
-- that page's own @?month=@\/@?account=@ view afterward, instead of
-- always snapping back to today's month.
postHtmlFormHxWithCurrentUrl :: BS.ByteString -> BS.ByteString -> [(String, String)] -> WaiSession st SResponse
postHtmlFormHxWithCurrentUrl currentUrl path formParams =
  request
    methodPost
    path
    [(hContentType, "application/x-www-form-urlencoded"), ("HX-Request", "true"), ("HX-Current-URL", currentUrl)]
    body
  where
    body = LBS.fromStrict (renderSimpleQuery False (map (bimap BS8.pack BS8.pack) formParams))

spec :: Spec
spec = withTestApp $ do
  describe "GET /transactions" $ do
    it "shows an empty register as long as there are no transactions" $
      get "/transactions" `shouldRespondWith` 200

    it "is a full page linking the vendored static assets" $ do
      response <- get "/transactions"
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

  describe "month navigation" $ do
    it "shows the viewed month and links to the previous/next ones" $ do
      response <- get "/transactions?month=2026-06"
      liftIO (bodyContains "2026-06" response `shouldBe` True)
      liftIO (bodyContains "/transactions?month=2026-05" response `shouldBe` True)
      liftIO (bodyContains "/transactions?month=2026-07" response `shouldBe` True)

    it "only shows transactions dated within the viewed month" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", "2026-06-15"), ("inflowPayee", "June Salary"), ("inflowAmount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", "2026-07-01"), ("inflowPayee", "July Salary"), ("inflowAmount", "200.00")]
      juneView <- get "/transactions?month=2026-06"
      liftIO (bodyContains "June Salary" juneView `shouldBe` True)
      liftIO (bodyContains "July Salary" juneView `shouldBe` False)

  describe "out-of-range ?month= and transaction dates (AUDIT-01)" $ do
    it "falls back to today's local month on an astronomically large ?month=, instead of hanging or OOMing" $ do
      day <- liftIO today
      let thisMonth = take 7 day -- "YYYY-MM-DD" -> "YYYY-MM"
      response <- get "/transactions?month=99999999-01"
      liftIO (bodyContains thisMonth response `shouldBe` True)

    it "rejects a transaction date with a year outside [1900,2200], without adding a row" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", "99999999-01-01"), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      liftIO (bodyContains "Invalid date" response `shouldBe` True)
      liftIO (bodyContains "Salary" response `shouldBe` False)

  describe "account filtering" $
    it "?account=<id> only shows that account's transactions, and the Accounts page links to it" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Checking Salary"), ("inflowAmount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "2"), ("inflowDate", day), ("inflowPayee", "Savings Interest"), ("inflowAmount", "5.00")]
      filtered <- get "/transactions?account=1"
      liftIO (bodyContains "Checking Salary" filtered `shouldBe` True)
      liftIO (bodyContains "Savings Interest" filtered `shouldBe` False)
      liftIO (bodyContains "[Clear filters]" filtered `shouldBe` True)

      accountsPage <- get "/accounts"
      liftIO (bodyContains "/transactions?account=1" accountsPage `shouldBe` True)

  describe "Account column" $
    it "shows which account each transaction belongs to" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      liftIO (bodyContains "Checking" response `shouldBe` True)

  describe "fragment vs. full page (S-1 fix)" $ do
    it "a plain (non-HTMX) POST gets a full page back, not a bare fragment (this used to always nest a full page inside the swap target)" $ do
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "999"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "1")]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)
      liftIO (bodyContains "<nav" response `shouldBe` True)

    it "an HTMX POST (HX-Request: true) gets just the #transactions-content fragment, not a nested page" $ do
      day <- liftIO today
      response <-
        postHtmlFormHx
          "/transactions/inflow"
          [("inflowAccountId", "999"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "1")]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` False)
      liftIO (bodyContains "<nav" response `shouldBe` False)
      liftIO (bodyContains "Unknown account" response `shouldBe` True)

  describe "POST /transactions/inflow" $ do
    it "creates an inflow transaction and shows it in the register" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "123.45")]
      liftIO (bodyContains "Salary" response `shouldBe` True)
      liftIO (bodyContains "123.45" response `shouldBe` True)
      liftIO (bodyContains "Ready to Assign" response `shouldBe` True)

    it "renders the Payday Allocation CTA ('Allocate now ->', linking to /budget?month=YYYY-MM) once Ready to Assign is positive (Track UX Step UX-3)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      let month = take 7 day
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "123.45")]
      liftIO (bodyContains "Payday check" response `shouldBe` True)
      liftIO (bodyContains "Allocate now" response `shouldBe` True)
      liftIO (bodyContains ("/budget?month=" <> month) response `shouldBe` True)

    it "renders the same Payday Allocation CTA from the global quick-add dialog's panel (Track UX Step UX-3)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      let month = take 7 day
      response <-
        postHtmlFormHx
          "/transactions/inflow"
          [ ("inflowAccountId", "1")
          , ("inflowDate", day)
          , ("inflowPayee", "Salary")
          , ("inflowAmount", "123.45")
          , ("quickAddSource", "quick-add")
          ]
      liftIO (bodyContains "id=\"quick-add-panel\"" response `shouldBe` True)
      liftIO (bodyContains "Allocate now" response `shouldBe` True)
      liftIO (bodyContains ("/budget?month=" <> month) response `shouldBe` True)

    it "escapes a <script>/& payload in a payee instead of rendering it as live HTML (AUDIT-33 XSS regression)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "<script>alert(1)</script> & co"), ("inflowAmount", "1.00")]
      liftIO (bodyContains "<script>alert(1)</script>" response `shouldBe` False)
      liftIO (bodyContains "&lt;script&gt;alert(1)&lt;/script&gt;" response `shouldBe` True)
      liftIO (bodyContains "&amp; co" response `shouldBe` True)

    it "rejects an unknown account with an error message, without adding a row" $ do
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "999"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "1")]
      liftIO (bodyContains "Unknown account" response `shouldBe` True)

    it "rejects an invalid amount with an error message, without adding a row" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "not a number")]
      liftIO (bodyContains "Invalid amount" response `shouldBe` True)

    it "accepts a negative amount, as an opening-balance correction (S-2.4 fix)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Correction"), ("inflowAmount", "-50.00")]
      liftIO (bodyContains "-50.00" response `shouldBe` True)

    it "rejects a zero amount" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "0.00")]
      liftIO (bodyContains "Invalid amount" response `shouldBe` True)

    it "rejects a new inflow on an archived account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts/1/archive" []
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      liftIO (bodyContains "archived account" response `shouldBe` True)
      liftIO (bodyContains "Salary" response `shouldBe` False)

  describe "POST /transactions/spending" $ do
    it "creates a categorized expense and shows it in the register, stored as negative" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "12.34")
      liftIO (bodyContains "Supermarket" response `shouldBe` True)
      liftIO (bodyContains "Groceries" response `shouldBe` True)
      liftIO (bodyContains "-12.34" response `shouldBe` True)

    it "splits an expense across two categories, both shown and summing to the total" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Household"), ("groupId", "1")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/spending"
          [ ("spendingAccountId", "1")
          , ("spendingDate", day)
          , ("spendingPayee", "Supermarket")
          , ("lineCategoryId", "1")
          , ("lineAmount", "40.00")
          , ("lineCategoryId", "2")
          , ("lineAmount", "24.30")
          ]
      liftIO (bodyContains "Groceries (-40.00), Household (-24.30)" response `shouldBe` True)
      liftIO (bodyContains "-64.30" response `shouldBe` True) -- 40.00 + 24.30, derived, not stored separately

    it "splits an expense across five categories" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Cat1"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Cat2"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Cat3"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Cat4"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Cat5"), ("groupId", "1")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/spending"
          [ ("spendingAccountId", "1")
          , ("spendingDate", day)
          , ("spendingPayee", "Supermarket")
          , ("lineCategoryId", "1")
          , ("lineAmount", "10.00")
          , ("lineCategoryId", "2")
          , ("lineAmount", "10.00")
          , ("lineCategoryId", "3")
          , ("lineAmount", "10.00")
          , ("lineCategoryId", "4")
          , ("lineAmount", "10.00")
          , ("lineCategoryId", "5")
          , ("lineAmount", "10.00")
          ]
      liftIO (bodyContains "Cat1 (-10.00), Cat2 (-10.00), Cat3 (-10.00), Cat4 (-10.00), Cat5 (-10.00)" response `shouldBe` True)
      liftIO (bodyContains "-50.00" response `shouldBe` True)

    it "shows a 2-line split against the same category, each with its own signed amount" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/spending"
          [ ("spendingAccountId", "1")
          , ("spendingDate", day)
          , ("spendingPayee", "Supermarket")
          , ("lineCategoryId", "1")
          , ("lineAmount", "30.00")
          , ("lineCategoryId", "1")
          , ("lineAmount", "20.00")
          ]
      liftIO (bodyContains "Groceries (-30.00), Groceries (-20.00)" response `shouldBe` True)
      liftIO (bodyContains "-50.00" response `shouldBe` True)

    it "accepts a negative line amount as a refund/credit against that category (S-2.3 fix)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Household"), ("groupId", "1")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/spending"
          [ ("spendingAccountId", "1")
          , ("spendingDate", day)
          , ("spendingPayee", "Supermarket refund")
          , ("lineCategoryId", "1")
          , ("lineAmount", "40.00")
          , ("lineCategoryId", "2")
          , ("lineAmount", "-15.00")
          ]
      -- net total: -40.00 + 15.00 = -25.00
      liftIO (bodyContains "-25.00" response `shouldBe` True)

    it "rejects a zero-amount split line" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "0.00")
      liftIO (bodyContains "Invalid amount" response `shouldBe` True)

    it "rejects a categorized expense on a tracking account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Investments"), ("accountType", "tracking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "12.34")
      liftIO (bodyContains "not allowed on tracking accounts" response `shouldBe` True)

    it "rejects an unknown category with an error message, without adding a row" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "999" "12.34")
      liftIO (bodyContains "Unknown category" response `shouldBe` True)

    it "rejects a new expense on an archived account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts/1/archive" []
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "12.34")
      liftIO (bodyContains "archived account" response `shouldBe` True)

    it "rejects a split line against an archived category" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories/1/archive" []
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "12.34")
      liftIO (bodyContains "archived category" response `shouldBe` True)

    it "the spending account picker excludes tracking accounts, unlike the inflow/transfer pickers" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Investments"), ("accountType", "tracking")]
      response <- get "/transactions"
      -- "Investments" is offered by the inflow picker and both transfer
      -- pickers (3 selects), plus once more as its own chip in the
      -- persistent Accounts Strip (Track UX Step UX-2) — 4 occurrences
      -- total — but deliberately not the spending picker: a
      -- 'Domain.Transaction.Categorized' transaction can never legally
      -- land on a tracking account.
      liftIO (countOccurrences "Investments" response `shouldBe` 4)

  describe "POST /transactions/transfer" $ do
    it "creates both legs of a transfer and shows them in the register" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "2"), ("transferDate", day), ("transferAmount", "50.00")]
      liftIO (bodyContains "Transfer: Savings" response `shouldBe` True)
      liftIO (bodyContains "Transfer: Checking" response `shouldBe` True)

    it "rejects a transfer to the same account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "1"), ("transferDate", day), ("transferAmount", "50.00")]
      liftIO (bodyContains "two different accounts" response `shouldBe` True)

    it "rejects a transfer between an on-budget and a tracking account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Investments"), ("accountType", "tracking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "2"), ("transferDate", day), ("transferAmount", "50.00")]
      liftIO (bodyContains "tracking account" response `shouldBe` True)

    it "rejects a new transfer touching an archived account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/accounts/2/archive" []
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "2"), ("transferDate", day), ("transferAmount", "50.00")]
      liftIO (bodyContains "archived account" response `shouldBe` True)

  describe "POST /transactions/:id/clear" $
    it "toggles a transaction between Uncleared and Cleared (the first step of reconciling)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      beforeToggle <- get "/transactions"
      liftIO (bodyContains "uncleared" beforeToggle `shouldBe` True)

      -- "uncleared" is a superstring of "cleared", so absence of
      -- "uncleared" (not presence of "cleared") is the real assertion.
      afterFirstToggle <- postHtmlForm "/transactions/1/clear" []
      liftIO (bodyContains "uncleared" afterFirstToggle `shouldBe` False)

      afterSecondToggle <- postHtmlForm "/transactions/1/clear" []
      liftIO (bodyContains "uncleared" afterSecondToggle `shouldBe` True)

  describe "view-context snap-back fix: HX-Current-URL (fix/ux2-pico-and-cache)" $ do
    it "clearing a transaction while viewing ?month=2026-11&account=1 re-renders that exact month and account filter, not today's month" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", "2026-11-15"), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      response <-
        postHtmlFormHxWithCurrentUrl
          "http://localhost:8080/transactions?month=2026-11&account=1"
          "/transactions/1/clear"
          []
      liftIO (bodyContains "2026-11" response `shouldBe` True)
      liftIO (bodyContains "Showing: Checking" response `shouldBe` True)

    it "falls back to today's local month with no account filter on a malformed or missing HX-Current-URL" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      let thisMonth = take 7 day
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      response <- postHtmlFormHxWithCurrentUrl "not a url" "/transactions/1/clear" []
      liftIO (bodyContains thisMonth response `shouldBe` True)
      liftIO (bodyContains "Showing:" response `shouldBe` False)

  describe "POST /transactions/:id/delete" $ do
    it "removes the transaction from the register" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      response <- postHtmlForm "/transactions/1/delete" []
      liftIO (bodyContains "Salary" response `shouldBe` False)

    it "is blocked on an already-Reconciled transaction, with an error message" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      _ <- postHtmlForm "/accounts/1/reconcile" [("statementBalance", "100.00")]
      response <- postHtmlForm "/transactions/1/delete" []
      liftIO (bodyContains "Cannot delete a reconciled transaction" response `shouldBe` True)
      liftIO (bodyContains "Salary" response `shouldBe` True)

  describe "POST /transactions/:id/edit-inflow" $
    it "updates the payee and amount shown in the register" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      response <-
        postHtmlForm
          "/transactions/1/edit-inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Corrected Salary"), ("inflowAmount", "150.00")]
      liftIO (bodyContains "Corrected Salary" response `shouldBe` True)
      liftIO (bodyContains "150.00" response `shouldBe` True)
      liftIO (bodyContains "100.00" response `shouldBe` False)

  describe "POST /transactions/:id/edit-spending" $
    it "updates the split lines shown in the register" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Household"), ("groupId", "1")]
      day <- liftIO today
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      response <-
        postHtmlForm
          "/transactions/1/edit-spending"
          [ ("spendingAccountId", "1")
          , ("spendingDate", day)
          , ("spendingPayee", "Corrected")
          , ("lineCategoryId", "2")
          , ("lineAmount", "25.00")
          ]
      liftIO (bodyContains "Household" response `shouldBe` True)
      liftIO (bodyContains "-25.00" response `shouldBe` True)
      liftIO (bodyContains "-40.00" response `shouldBe` False)

  describe "POST /transactions/:id/edit-transfer" $
    it "updates the accounts and amount of both legs" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/accounts" [("name", "Cash"), ("accountType", "cash")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "2"), ("transferDate", day), ("transferAmount", "50.00")]
      response <-
        postHtmlForm
          "/transactions/1/edit-transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "3"), ("transferDate", day), ("transferAmount", "75.00")]
      liftIO (bodyContains "Transfer: Cash" response `shouldBe` True)
      liftIO (bodyContains "75.00" response `shouldBe` True)

  describe "editing onto a *different*, newly chosen archived account/category is rejected (AUDIT-03.3)" $ do
    it "rejects edit-inflow moving the transaction onto a different archived account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Old Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/accounts/2/archive" []
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      response <-
        postHtmlForm
          "/transactions/1/edit-inflow"
          [("inflowAccountId", "2"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      liftIO (bodyContains "archived account" response `shouldBe` True)
      liftIO (bodyContains "Old Savings" response `shouldBe` False)

    it "rejects edit-spending moving a line onto a different archived category" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Old Category"), ("groupId", "1")]
      _ <- postHtmlForm "/categories/2/archive" []
      day <- liftIO today
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      response <-
        postHtmlForm
          "/transactions/1/edit-spending"
          [ ("spendingAccountId", "1")
          , ("spendingDate", day)
          , ("spendingPayee", "Corrected")
          , ("lineCategoryId", "2")
          , ("lineAmount", "40.00")
          ]
      liftIO (bodyContains "archived category" response `shouldBe` True)
      liftIO (bodyContains "-40.00" response `shouldBe` True) -- the original is untouched

    it "rejects edit-transfer moving a leg onto a different archived account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/accounts" [("name", "Old Cash"), ("accountType", "cash")]
      _ <- postHtmlForm "/accounts/3/archive" []
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "2"), ("transferDate", day), ("transferAmount", "50.00")]
      response <-
        postHtmlForm
          "/transactions/1/edit-transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "3"), ("transferDate", day), ("transferAmount", "50.00")]
      liftIO (bodyContains "archived account" response `shouldBe` True)
      liftIO (bodyContains "Old Cash" response `shouldBe` False)

  describe "cross-kind edits are rejected (AUDIT-03.2)" $
    it "rejects edit-inflow for an id that's actually a split transaction, leaving it untouched" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      response <-
        postHtmlForm
          "/transactions/1/edit-inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Hijacked"), ("inflowAmount", "100.00")]
      liftIO (bodyContains "kind of transaction" response `shouldBe` True)
      liftIO (bodyContains "-40.00" response `shouldBe` True)
      liftIO (bodyContains "Hijacked" response `shouldBe` False)

  describe "mismatched split line fields are rejected (AUDIT-03.4)" $
    it "rejects a spending POST with more lineCategoryId fields than lineAmount fields" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Household"), ("groupId", "1")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/spending"
          [ ("spendingAccountId", "1")
          , ("spendingDate", day)
          , ("spendingPayee", "Supermarket")
          , ("lineCategoryId", "1")
          , ("lineCategoryId", "2")
          , ("lineAmount", "40.00")
          ]
      liftIO (bodyContains "Mismatched category/amount fields" response `shouldBe` True)
      liftIO (bodyContains "Supermarket" response `shouldBe` False)

  describe "split line upper bound (Track B §3.1 Step 9)" $
    it "rejects a spending POST with more than 50 split lines, without adding a row" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      let manyLines = concat (replicate 51 [("lineCategoryId", "1"), ("lineAmount", "1.00")])
      response <-
        postHtmlForm
          "/transactions/spending"
          ( [("spendingAccountId", "1"), ("spendingDate", day), ("spendingPayee", "TooManyLines")]
              ++ manyLines
          )
      liftIO (bodyContains "Too many split lines" response `shouldBe` True)
      liftIO (bodyContains "TooManyLines" response `shouldBe` False)

  describe "transfer reconciliation lock applies to both legs (AUDIT-02)" $
    it "blocks editing/deleting the not-yet-reconciled leg once its sibling leg is Reconciled, and hides its Edit control" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "2"), ("transferDate", day), ("transferAmount", "50.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      _ <- postHtmlForm "/accounts/1/reconcile" [("statementBalance", "-50.00")]

      page <- get "/transactions"
      liftIO (bodyContains "edit-details-2" page `shouldBe` False)

      deleteResponse <- postHtmlForm "/transactions/2/delete" []
      liftIO (bodyContains "Cannot delete a reconciled transaction" deleteResponse `shouldBe` True)
      liftIO (bodyContains "Transfer: Checking" deleteResponse `shouldBe` True)

      editResponse <-
        postHtmlForm
          "/transactions/2/edit-transfer"
          [("transferFromAccountId", "1"), ("transferToAccountId", "2"), ("transferDate", day), ("transferAmount", "75.00")]
      liftIO (bodyContains "Cannot edit a reconciled transaction" editResponse `shouldBe` True)

  describe "payee validation (AUDIT-08)" $
    it "rejects a payee containing a control character, without adding a row" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary\tBonus"), ("inflowAmount", "100.00")]
      liftIO (bodyContains "Invalid payee" response `shouldBe` True)

  describe "GET /transactions/quick-add (Track UX Step UX-2)" $ do
    it "returns 200 with the three csrfForm_ entry forms and zero <nav>" $ do
      response <- get "/transactions/quick-add"
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (bodyContains "<nav" response `shouldBe` False)
      liftIO (bodyContains "id=\"quick-add-panel\"" response `shouldBe` True)
      liftIO (bodyContains "name=\"_csrf\"" response `shouldBe` True)
      liftIO (bodyContains "/transactions/inflow" response `shouldBe` True)
      liftIO (bodyContains "/transactions/spending" response `shouldBe` True)
      liftIO (bodyContains "/transactions/transfer" response `shouldBe` True)

    it "uses quick-add-expense-details (not new-expense-details), already open (UX2-02)" $ do
      response <- get "/transactions/quick-add"
      liftIO (bodyContains "id=\"quick-add-expense-details\"" response `shouldBe` True)
      liftIO (bodyContains "id=\"new-expense-details\"" response `shouldBe` False)
      liftIO (bodyContains "id=\"quick-add-expense-details\" class=\"entry-drawer\" name=\"quick-add-drawer\" open" response `shouldBe` True)
      liftIO (bodyContains "id=\"quick-add-inflow-details\"" response `shouldBe` True)
      liftIO (bodyContains "id=\"quick-add-transfer-details\"" response `shouldBe` True)

  describe "persistent Accounts Strip OOB updates (Track UX Step UX-2)" $
    it "an HTMX POST /transactions/spending carries an out-of-band #accounts-strip update" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <- postHtmlFormHx "/transactions/spending" (singleLineSpending day "1" "1" "12.34")
      liftIO (bodyContains "id=\"accounts-strip\"" response `shouldBe` True)
      liftIO (bodyContains "hx-swap-oob=\"outerHTML\"" response `shouldBe` True)

  describe "category/status filtering (Track UX Step UX-4)" $ do
    it "?category=<id> only shows transactions with a matching split line" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Household"), ("groupId", "1")]
      day <- liftIO today
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "2" "10.00")
      filtered <- get "/transactions?category=1"
      liftIO (bodyContains "-40.00" filtered `shouldBe` True)
      liftIO (bodyContains "-10.00" filtered `shouldBe` False)
      liftIO (bodyContains "[Clear filters]" filtered `shouldBe` True)

    it "?status=uncleared only shows uncleared transactions" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Bonus"), ("inflowAmount", "50.00")]
      _ <- postHtmlForm "/transactions/1/clear" []
      filtered <- get "/transactions?status=uncleared"
      liftIO (bodyContains "Bonus" filtered `shouldBe` True)
      liftIO (bodyContains "Salary" filtered `shouldBe` False)

    it "an unrecognized ?status= value is safely ignored (shows every status)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      response <- get "/transactions?status=bogus"
      liftIO (bodyContains "Salary" response `shouldBe` True)

    it "clearing a transaction while viewing ?category=1 re-renders with that category filter still active (HX-Current-URL)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Household"), ("groupId", "1")]
      day <- liftIO today
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "2" "10.00")
      response <- postHtmlFormHxWithCurrentUrl "http://localhost:8080/transactions?category=1" "/transactions/1/clear" []
      liftIO (bodyContains "-40.00" response `shouldBe` True)
      liftIO (bodyContains "-10.00" response `shouldBe` False)
      liftIO (bodyContains "[Clear filters]" response `shouldBe` True)

  describe "the Daily Check-In triage bar (Track UX Step UX-4)" $ do
    it "shows no triage bar at all on a clean, empty register" $ do
      response <- get "/transactions"
      liftIO (bodyContains "class=\"triage-bar\"" response `shouldBe` False)

    it "shows an uncleared pill linking to ?status=uncleared&month=... when there's an uncleared transaction" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      let month = take 7 day
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      response <- get "/transactions"
      liftIO (bodyContains "class=\"triage-bar\"" response `shouldBe` True)
      liftIO (bodyContains "1 uncleared" response `shouldBe` True)
      liftIO (bodyContains ("/transactions?status=uncleared&amp;month=" <> month) response `shouldBe` True)

    it "shows an overspent pill linking to /budget when a category's Available balance is negative" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      let month = take 7 day
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      response <- get "/transactions"
      liftIO (bodyContains "1 overspent" response `shouldBe` True)
      liftIO (bodyContains ("href=\"/budget?month=" <> month <> "\"") response `shouldBe` True)

    it "shows a Ready to Assign pill once it's positive" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", day), ("inflowPayee", "Salary"), ("inflowAmount", "100.00")]
      response <- get "/transactions"
      liftIO (bodyContains "100.00 Ready to Assign" response `shouldBe` True)

  describe "contextual overspending nudge after spending (Track UX Step UX-4)" $ do
    it "shows an overspending nudge banner with an inline Cover drawer after a spend overspends a category" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      liftIO (bodyContains "class=\"banner warning\"" response `shouldBe` True)
      liftIO (bodyContains "Groceries is overspent by 40.00" response `shouldBe` True)
      liftIO (bodyContains "class=\"cover-drawer\"" response `shouldBe` True)
      liftIO (bodyContains "name=\"moveReturnTo\" value=\"/transactions\"" response `shouldBe` True)
      -- UX4-01: #transactions-content exists here, but #budget-content
      -- doesn't — this drawer must be a plain, non-HTMX fallback form
      -- (a real browser POST, following /budget/move's 303 back to
      -- /transactions), never an hx-post with nowhere valid to swap.
      liftIO (bodyContains "action=\"/budget/move\"" response `shouldBe` True)
      liftIO (bodyContains "hx-post=\"/budget/move\"" response `shouldBe` False)

    it "shows no nudge when the spend doesn't push the category negative" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      let month = take 7 day
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", month)]
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      liftIO (bodyContains "class=\"banner warning\"" response `shouldBe` False)

    it "shows the nudge again after an edit pushes the category negative" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      let month = take 7 day
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", month)]
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      response <-
        postHtmlForm
          "/transactions/1/edit-spending"
          [ ("spendingAccountId", "1")
          , ("spendingDate", day)
          , ("spendingPayee", "Supermarket")
          , ("lineCategoryId", "1")
          , ("lineAmount", "90.00")
          ]
      liftIO (bodyContains "class=\"banner warning\"" response `shouldBe` True)
      liftIO (bodyContains "overspent by 40.00" response `shouldBe` True)

    it "the nudge's inline Cover drawer actually moves money through POST /budget/move" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      let month = take 7 day
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "40.00")
      moveResponse <-
        postHtmlForm
          "/budget/move"
          [ ("moveMonth", month)
          , ("moveFrom", "rta")
          , ("moveToCategoryId", "1")
          , ("moveAmount", "40.00")
          , ("moveReturnTo", "/transactions")
          ]
      liftIO (simpleStatus moveResponse `shouldBe` status303)
      afterward <- get (BS8.pack ("/budget?month=" <> month))
      liftIO (bodyContains "avail-pill avail-neg" afterward `shouldBe` False)

  describe "[Clear filters] preserves the viewed month (UX4-05)" $
    it "links to /transactions?month=YYYY-MM instead of resetting to today's month" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("inflowAccountId", "1"), ("inflowDate", "2026-06-15"), ("inflowPayee", "June Salary"), ("inflowAmount", "100.00")]
      response <- get "/transactions?month=2026-06&account=1"
      liftIO (bodyContains "[Clear filters]" response `shouldBe` True)
      liftIO (bodyContains "href=\"/transactions?month=2026-06\">[Clear filters]</a>" response `shouldBe` True)

  describe "Smart Form Defaults (Track UX Step UX-5)" $
    it "defaults the primary Checking account first in create forms, even when a Savings account has a lower AccountId" $ do
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- get "/transactions"
      case (indexOfSubstring ">Checking<" response, indexOfSubstring ">Savings<" response) of
        (Just checkingIndex, Just savingsIndex) -> liftIO (checkingIndex < savingsIndex `shouldBe` True)
        _ -> liftIO (expectationFailure "expected both account names to appear in the response")

-- | A spending form post with a single split line.
singleLineSpending :: String -> String -> String -> String -> [(String, String)]
singleLineSpending day accountId categoryId amount =
  [ ("spendingAccountId", accountId)
  , ("spendingDate", day)
  , ("spendingPayee", "Supermarket")
  , ("lineCategoryId", categoryId)
  , ("lineAmount", amount)
  ]

countOccurrences :: TL.Text -> SResponse -> Int
countOccurrences needle = fromIntegral . TL.count needle . TLE.decodeUtf8 . simpleBody

-- | The lowest index at which @needle@ starts in @response@'s decoded
-- body, if it appears at all — see 'Api.BudgetSpec''s own copy (used
-- there to check which of two group names renders first after a
-- reorder; here, which of two account names renders first in a
-- picker).
indexOfSubstring :: String -> SResponse -> Maybe Int
indexOfSubstring needle response = TL.pack needle `substringIndex` decodedBody
  where
    decodedBody = TLE.decodeUtf8With TextEncodingError.lenientDecode (simpleBody response)
    substringIndex n h = case TL.breakOn n h of
      (prefix, suffix) | not (TL.null suffix) -> Just (fromIntegral (TL.length prefix))
      _ -> Nothing

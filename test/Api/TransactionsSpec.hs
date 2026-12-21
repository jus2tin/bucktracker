module Api.TransactionsSpec (spec) where

import Api.Setup (bodyContains, bodyContainsCI, expectJsonEnvelope, getAcceptJson, localToday, postHtmlFormAcceptJson, postHtmlFormHx, withTestApp)
import Api.View.Transactions (isLockedTransaction, reconciledTransfers)
import Data.Bifunctor (bimap)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Time (fromGregorian, showGregorian)
import Network.HTTP.Types (hContentType, methodPost, status200, status303, status422)
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai.Test (SResponse (simpleBody, simpleStatus))
import Domain.Gen (testId)
import Domain.Internal.Reconstruct (TransactionFields (..), unsafeMkTransferLeg, unsafeReconstructTransaction)
import Domain.Types (TransactionStatus (Reconciled), cents)
import Test.Hspec
import Test.Hspec.Wai
import Test.QuickCheck (property, (===))

-- | A mutation (create/edit/delete/clear) always re-renders the
-- default view — today's month, no account filter (see Api.Transactions
-- module header) — so posting a transaction dated today keeps these
-- tests passing regardless of which real month they happen to run in.
today :: IO String
today = showGregorian <$> localToday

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
spec = lockRuleSpec >> routesSpec

-- | The lock rule itself, without a running app around it.
lockRuleSpec :: Spec
lockRuleSpec = describe "isLockedTransaction / reconciledTransfers (AUDIT-43)" $
  it "locks a transfer leg iff either of its own two legs is Reconciled, whatever the rest of the ledger holds" $
    property $ \statusA statusB otherStatus ->
      let leg txId tid status = unsafeReconstructTransaction
            TransactionFields
              { id = testId txId, accountId = testId txId, date = fromGregorian 2026 1 1, payee = "Transfer"
              , status, categorization = unsafeMkTransferLeg (testId tid) (testId (txId + 1)) (cents 100), importHash = Nothing
              }
          ledger = [leg 1 1 statusA, leg 2 1 statusB, leg 3 2 otherStatus, leg 4 2 otherStatus]
          eitherReconciled = Reconciled `elem` [statusA, statusB]
       in map (isLockedTransaction (reconciledTransfers ledger)) ledger
            === [eitherReconciled, eitherReconciled, otherStatus == Reconciled, otherStatus == Reconciled]

routesSpec :: Spec
routesSpec = withTestApp $ do
  describe "GET /transactions" $ do
    it "shows an empty register as long as there are no transactions" $
      get "/transactions" `shouldRespondWith` 200

    it "is a full page linking the vendored static assets" $ do
      response <- get "/transactions"
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

    it "renders #accounts-strip's Reconcile disclosure as a native popover, not a legacy <details> (MOD4B-02)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- get "/transactions"
      liftIO (bodyContains "popovertarget=\"strip-reconcile-1\"" response `shouldBe` True)
      liftIO (bodyContains "id=\"strip-reconcile-1\" popover=\"auto\"" response `shouldBe` True)
      liftIO (bodyContains "<details class=\"strip-reconcile-drawer\"" response `shouldBe` False)
      liftIO (bodyContains "<details class=\"cover-drawer\"" response `shouldBe` False)
      liftIO (bodyContains "<details class=\"rename-toggle\"" response `shouldBe` False)

  describe "AUDIT-46-F3: nl-NL locale formats /transactions' display cells while keeping the editable amount input machine-parseable" $
    it "shows a grouped 1.234,56 in #accounts-strip and the register's amount cell, but keeps the edit-row <input> at 1234.56" $ do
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
      day <- liftIO today
      _ <- postHtmlForm "/transactions/inflow" [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "1234.56")]
      response <- get "/transactions"
      liftIO (countOccurrences "1.234,56" response `shouldSatisfy` (>= 2)) -- #accounts-strip + the register's amount cell
      liftIO (bodyContains "value=\"1234.56\"" response `shouldBe` True) -- the edit-row <input>, still ungrouped

  describe "content negotiation (Track 9 Step API-1)" $ do
    it "GET /transactions with Accept: application/json returns the PageResponse envelope" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- getAcceptJson "/transactions"
      _ <- liftIO (expectJsonEnvelope status200 response)
      pure ()

    it "a failed POST /transactions/inflow with Accept: application/json still returns the 422 envelope" $ do
      day <- liftIO today
      response <-
        postHtmlFormAcceptJson
          "/transactions/inflow"
          [("accountId", "999"), ("date", day), ("payee", "Salary"), ("amount", "1")]
      _ <- liftIO (expectJsonEnvelope status422 response)
      liftIO (bodyContains "Unknown account" response `shouldBe` True)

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
          [("accountId", "1"), ("date", "2026-06-15"), ("payee", "June Salary"), ("amount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-07-01"), ("payee", "July Salary"), ("amount", "200.00")]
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
          [("accountId", "1"), ("date", "99999999-01-01"), ("payee", "Salary"), ("amount", "100.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Checking Salary"), ("amount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "2"), ("date", day), ("payee", "Savings Interest"), ("amount", "5.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      liftIO (bodyContains "Checking" response `shouldBe` True)

  describe "fragment vs. full page (S-1 fix)" $ do
    it "a plain (non-HTMX) POST gets a full page back, not a bare fragment (this used to always nest a full page inside the swap target)" $ do
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "999"), ("date", day), ("payee", "Salary"), ("amount", "1")]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)
      liftIO (bodyContains "<nav" response `shouldBe` True)

    it "an HTMX POST (HX-Request: true) gets just the #transactions-content fragment, not a nested page" $ do
      day <- liftIO today
      response <-
        postHtmlFormHx
          "/transactions/inflow"
          [("accountId", "999"), ("date", day), ("payee", "Salary"), ("amount", "1")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "123.45")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "123.45")]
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Salary")
          , ("amount", "123.45")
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
          [("accountId", "1"), ("date", day), ("payee", "<script>alert(1)</script> & co"), ("amount", "1.00")]
      liftIO (bodyContains "<script>alert(1)</script>" response `shouldBe` False)
      liftIO (bodyContains "&lt;script&gt;alert(1)&lt;/script&gt;" response `shouldBe` True)
      liftIO (bodyContains "&amp; co" response `shouldBe` True)

    it "rejects an unknown account with an error message, without adding a row" $ do
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "999"), ("date", day), ("payee", "Salary"), ("amount", "1")]
      liftIO (bodyContains "Unknown account" response `shouldBe` True)

    it "rejects an unknown account with a 422, not a 200 (Track 9 Step API-1: an honest validation-error status)" $ do
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "999"), ("date", day), ("payee", "Salary"), ("amount", "1")]
      liftIO (simpleStatus response `shouldBe` status422)

    it "rejects an invalid amount with an error message, without adding a row" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "not a number")]
      liftIO (bodyContains "Invalid amount" response `shouldBe` True)

    it "accepts a negative amount, as an opening-balance correction (S-2.4 fix)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Correction"), ("amount", "-50.00")]
      liftIO (bodyContains "-50.00" response `shouldBe` True)

    it "rejects a zero amount" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "0.00")]
      liftIO (bodyContains "Invalid amount" response `shouldBe` True)

    it "rejects a new inflow on an archived account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts/1/archive" []
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      liftIO (bodyContains "This account is archived." response `shouldBe` True)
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Supermarket")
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Supermarket")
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Supermarket")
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Supermarket refund")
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

    it "rejects an unknown category with an error message, without adding a row (AUDIT-45: no longer reported as archived)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "999" "12.34")
      liftIO (bodyContains "Unknown category." response `shouldBe` True)

    it "rejects a new expense on an archived account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts/1/archive" []
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "12.34")
      liftIO (bodyContains "This account is archived." response `shouldBe` True)

    it "rejects a split line against an archived category" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories/1/archive" []
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "12.34")
      liftIO (bodyContains "This category is archived." response `shouldBe` True)

    it "the spending account picker excludes tracking accounts, unlike the inflow/transfer pickers" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Investments"), ("accountType", "tracking")]
      response <- get "/transactions"
      -- "Investments" is offered by the inflow picker and both transfer
      -- pickers (3 selects), the Track G Step G-1 search toolbar's own
      -- account filter (every account, including tracking ones, since
      -- you can filter the register by one), plus once more as its own
      -- chip in the persistent Accounts Strip (Track UX Step UX-2) — 5
      -- occurrences total — but deliberately not the spending picker: a
      -- 'Domain.Transaction.Categorized' transaction can never legally
      -- land on a tracking account.
      liftIO (countOccurrences "Investments" response `shouldBe` 5)

  describe "Step SET-4: CreditCard accounts (credit-card payment envelopes, AUDIT SET4-01 fix)" $ do
    -- Every test here creates the ordinary "Everyday Expenses"
    -- group/"Groceries" category FIRST (group 1, category 1), then the
    -- CreditCard account SECOND (its own auto-created "Credit Card
    -- Payments" group/payment category land on 2/2) — the fixed
    -- adversarial-review finding (SET4-01) is that the opposite order
    -- put "Groceries" at category id 2 while "assignCategoryId"\/
    -- "lineCategoryId" literals of "1" kept pointing at the card's *own*
    -- payment category, a self-categorization bug the old double-debit
    -- law happened to mask.
    it "accepts a categorized purchase on a CreditCard account, exactly like any other on-budget account" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")] -- group 1
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")] -- category 1
      _ <- postHtmlForm "/accounts" [("name", "ICS Visa"), ("accountType", "credit_card")] -- account 1; payment category 2
      day <- liftIO today
      response <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "30.00")
      liftIO (bodyContains "Groceries" response `shouldBe` True)
      liftIO (bodyContains "-30.00" response `shouldBe` True)
      -- the card's own balance, in the persistent Accounts Strip, is
      -- now negative too — real on-budget spending, not tracked debt.
      balanceResponse <- get "/accounts"
      liftIO (bodyContains "-30.00" balanceResponse `shouldBe` True)

    it "auto-creates a dedicated \"Credit Card Payments\" category, and reserves the cash-backed portion of a purchase into it, debiting Groceries only once" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")] -- group 1
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")] -- category 1
      _ <- postHtmlForm "/accounts" [("name", "ICS Visa"), ("accountType", "credit_card")] -- account 1; payment category 2
      day <- liftIO today
      let thisMonth = take 7 day -- "YYYY-MM-DD" -> "YYYY-MM"
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "100.00"), ("assignMonth", thisMonth)]
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "1" "1" "30.00")
      response <- get "/budget"
      liftIO (bodyContains "Credit Card Payments" response `shouldBe` True)
      -- Groceries: 100.00 assigned, minus the 30.00 purchase, debited
      -- ONCE -- 70.00 available, never the old buggy double-debited
      -- 40.00 -- and the card's own "ICS Visa" payment envelope reserves
      -- the full, cash-backed 30.00 purchase. Matched against the exact
      -- rendered "avail-pill" marker (Api.View.Budget.availableCell), not
      -- a bare substring: Groceries' own "-30.00" purchase line would
      -- otherwise also satisfy a bare @bodyContains "30.00"@.
      liftIO (bodyContains "avail-pos\">70.00<" response `shouldBe` True)
      liftIO (bodyContains "avail-pos\">40.00<" response `shouldBe` False)
      liftIO (bodyContains "avail-pos\">30.00<" response `shouldBe` True)

    it "settles the card's payment envelope to zero via an ordinary Transfer from Checking, with no special handling needed" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")] -- group 1
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")] -- category 1
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")] -- account 1
      _ <- postHtmlForm "/accounts" [("name", "ICS Visa"), ("accountType", "credit_card")] -- account 2; payment category 2
      day <- liftIO today
      let thisMonth = take 7 day
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "100.00"), ("assignMonth", thisMonth)]
      _ <- postHtmlForm "/transactions/spending" (singleLineSpending day "2" "1" "30.00")
      beforePayoff <- get "/budget"
      liftIO (bodyContains "avail-pos\">70.00<" beforePayoff `shouldBe` True) -- Groceries, debited once
      liftIO (bodyContains "avail-pos\">30.00<" beforePayoff `shouldBe` True) -- the payment envelope's own reservation
      transferResponse <-
        postHtmlForm
          "/transactions/transfer"
          [("fromAccountId", "1"), ("toAccountId", "2"), ("date", day), ("amount", "30.00")]
      liftIO (bodyContains "Transfer: ICS Visa" transferResponse `shouldBe` True)
      liftIO (bodyContains "Transfer: Checking" transferResponse `shouldBe` True)
      afterPayoff <- get "/budget"
      liftIO (bodyContains "avail-pos\">70.00<" afterPayoff `shouldBe` True) -- Groceries: untouched by the payoff transfer
      liftIO (bodyContains "avail-zero\">0.00<" afterPayoff `shouldBe` True) -- the payment envelope settles to zero
      liftIO (bodyContains "avail-pos\">30.00<" afterPayoff `shouldBe` False) -- the reservation is gone
      balanceResponse <- get "/accounts"
      liftIO (bodyContains "0.00" balanceResponse `shouldBe` True) -- the card itself is back to zero

  describe "POST /transactions/transfer" $ do
    it "creates both legs of a transfer and shows them in the register" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/transfer"
          [("fromAccountId", "1"), ("toAccountId", "2"), ("date", day), ("amount", "50.00")]
      liftIO (bodyContains "Transfer: Savings" response `shouldBe` True)
      liftIO (bodyContains "Transfer: Checking" response `shouldBe` True)

    it "rejects a transfer to the same account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/transfer"
          [("fromAccountId", "1"), ("toAccountId", "1"), ("date", day), ("amount", "50.00")]
      liftIO (bodyContains "two different accounts" response `shouldBe` True)

    it "rejects a transfer between an on-budget and a tracking account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Investments"), ("accountType", "tracking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/transfer"
          [("fromAccountId", "1"), ("toAccountId", "2"), ("date", day), ("amount", "50.00")]
      liftIO (bodyContains "tracking account" response `shouldBe` True)

    it "rejects a new transfer touching an archived account" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/accounts/2/archive" []
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/transfer"
          [("fromAccountId", "1"), ("toAccountId", "2"), ("date", day), ("amount", "50.00")]
      liftIO (bodyContains "This account is archived." response `shouldBe` True)

  describe "POST /transactions/:id/clear" $
    it "toggles a transaction between Uncleared and Cleared (the first step of reconciling)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      beforeToggle <- get "/transactions"
      liftIO (bodyContains "status-badge status-uncleared" beforeToggle `shouldBe` True)

      -- Scoped to the status *badge* specifically (not a bare
      -- "uncleared" substring): the Track G Step G-1 search toolbar's
      -- own @\<option value="uncleared"\>@ is always present regardless
      -- of any transaction's actual status, so a page-wide "uncleared"
      -- substring check would never go False.
      afterFirstToggle <- postHtmlForm "/transactions/1/clear" []
      liftIO (bodyContains "status-badge status-uncleared" afterFirstToggle `shouldBe` False)
      liftIO (bodyContains "status-badge status-cleared" afterFirstToggle `shouldBe` True)

      afterSecondToggle <- postHtmlForm "/transactions/1/clear" []
      liftIO (bodyContains "status-badge status-uncleared" afterSecondToggle `shouldBe` True)

  describe "view-context snap-back fix: HX-Current-URL (fix/ux2-pico-and-cache)" $ do
    it "clearing a transaction while viewing ?month=2026-11&account=1 re-renders that exact month and account filter, not today's month" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-15"), ("payee", "Salary"), ("amount", "100.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      response <- postHtmlForm "/transactions/1/delete" []
      liftIO (bodyContains "Salary" response `shouldBe` False)

    it "is blocked on an already-Reconciled transaction, with an error message" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      response <-
        postHtmlForm
          "/transactions/1/edit-inflow"
          [("accountId", "1"), ("date", day), ("payee", "Corrected Salary"), ("amount", "150.00")]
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Corrected")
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
          [("fromAccountId", "1"), ("toAccountId", "2"), ("date", day), ("amount", "50.00")]
      response <-
        postHtmlForm
          "/transactions/1/edit-transfer"
          [("fromAccountId", "1"), ("toAccountId", "3"), ("date", day), ("amount", "75.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      response <-
        postHtmlForm
          "/transactions/1/edit-inflow"
          [("accountId", "2"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Corrected")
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
          [("fromAccountId", "1"), ("toAccountId", "2"), ("date", day), ("amount", "50.00")]
      response <-
        postHtmlForm
          "/transactions/1/edit-transfer"
          [("fromAccountId", "1"), ("toAccountId", "3"), ("date", day), ("amount", "50.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Hijacked"), ("amount", "100.00")]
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Supermarket")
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
          ( [("accountId", "1"), ("date", day), ("payee", "TooManyLines")]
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
          [("fromAccountId", "1"), ("toAccountId", "2"), ("date", day), ("amount", "50.00")]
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
          [("fromAccountId", "1"), ("toAccountId", "2"), ("date", day), ("amount", "75.00")]
      liftIO (bodyContains "Cannot edit a reconciled transaction" editResponse `shouldBe` True)

  describe "payee validation (AUDIT-08)" $
    it "rejects a payee containing a control character, without adding a row" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      response <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Salary\tBonus"), ("amount", "100.00")]
      liftIO (bodyContains "Invalid payee" response `shouldBe` True)

  describe "GET /transactions/quick-add (Track UX Step UX-2)" $ do
    it "returns 200 with the three csrfForm_ entry forms and zero <nav>" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- get "/transactions/quick-add"
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (bodyContains "<nav" response `shouldBe` False)
      liftIO (bodyContains "id=\"quick-add-panel\"" response `shouldBe` True)
      liftIO (bodyContains "name=\"_csrf\"" response `shouldBe` True)
      liftIO (bodyContains "/transactions/inflow" response `shouldBe` True)
      liftIO (bodyContains "/transactions/spending" response `shouldBe` True)
      liftIO (bodyContains "/transactions/transfer" response `shouldBe` True)

    it "uses quick-add-expense-details (not new-expense-details), already open (UX2-02)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- get "/transactions/quick-add"
      liftIO (bodyContains "id=\"quick-add-expense-details\"" response `shouldBe` True)
      liftIO (bodyContains "id=\"new-expense-details\"" response `shouldBe` False)
      liftIO (bodyContains "id=\"quick-add-expense-details\" class=\"entry-drawer\" name=\"quick-add-drawer\" open" response `shouldBe` True)
      liftIO (bodyContains "id=\"quick-add-inflow-details\"" response `shouldBe` True)
      liftIO (bodyContains "id=\"quick-add-transfer-details\"" response `shouldBe` True)

  describe "UX-P2 item 2: empty-account/category/transfer guards" $ do
    it "GET /transactions and GET /transactions/quick-add render the no-accounts guard on a fresh ledger, with no accountId <select>" $ do
      response <- get "/transactions"
      liftIO (bodyContains "data-empty-guard=\"no-accounts\"" response `shouldBe` True)
      liftIO (bodyContains "href=\"/accounts\" role=\"button\"" response `shouldBe` True)
      liftIO (bodyContains "name=\"accountId\"" response `shouldBe` False)

      quickAdd <- get "/transactions/quick-add"
      liftIO (bodyContains "data-empty-guard=\"no-accounts\"" quickAdd `shouldBe` True)
      liftIO (bodyContains "name=\"accountId\"" quickAdd `shouldBe` False)

    it "with 1 active checking account and 0 categories, shows no-categories inside Expense and need-two-accounts inside Transfer, while Inflow stays usable" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- get "/transactions"
      liftIO (bodyContains "data-empty-guard=\"no-accounts\"" response `shouldBe` False)
      liftIO (bodyContains "data-empty-guard=\"no-categories\"" response `shouldBe` True)
      liftIO (bodyContains "data-empty-guard=\"need-two-accounts\"" response `shouldBe` True)
      liftIO (bodyContains "data-empty-guard=\"no-on-budget-accounts\"" response `shouldBe` False)
      liftIO (bodyContains "/transactions/inflow" response `shouldBe` True)

    it "a second active account clears need-two-accounts, and a category clears no-categories" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Savings"), ("accountType", "savings")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- get "/transactions"
      liftIO (bodyContains "data-empty-guard" response `shouldBe` False)
      liftIO (bodyContains "/transactions/spending" response `shouldBe` True)
      liftIO (bodyContains "/transactions/transfer" response `shouldBe` True)

  describe "persistent Accounts Strip OOB updates (Track UX Step UX-2)" $
    it "an HTMX POST /transactions/spending carries an out-of-band #accounts-strip update" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      day <- liftIO today
      response <- postHtmlFormHx "/transactions/spending" (singleLineSpending day "1" "1" "12.34")
      liftIO (bodyContains "id=\"accounts-strip\"" response `shouldBe` True)
      liftIO (bodyContains "hx-swap-oob=\"morph:outerHTML\"" response `shouldBe` True)
      -- MOD4B-02: #cmd-palette lives in pageShell alongside <nav>,
      -- never in an HTMX fragment response.
      liftIO (bodyContains "id=\"cmd-palette\"" response `shouldBe` False)
      liftIO (bodyContains "<nav" response `shouldBe` False)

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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Bonus"), ("amount", "50.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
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

  describe "Track G Step G-1: transaction search, filtering & pagination" $ do
    it "GET /transactions?q=... performs a global, cross-month, case-insensitive payee search and shows the match count" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-01-10"), ("payee", "Albert Heijn"), ("amount", "10.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-10"), ("payee", "ALBERT Markt"), ("amount", "5.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-11"), ("payee", "Lidl"), ("amount", "3.00")]
      response <- get "/transactions?q=albert"
      liftIO (bodyContains "Albert Heijn" response `shouldBe` True)
      liftIO (bodyContains "ALBERT Markt" response `shouldBe` True)
      liftIO (bodyContains "Lidl" response `shouldBe` False)
      liftIO (bodyContains "2 matches" response `shouldBe` True)

    it "preserves the active search/status/page context across a clear mutation via HX-Current-URL, instead of snapping back to an unfiltered month" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-01-10"), ("payee", "Albert Heijn"), ("amount", "10.00")]
      response <-
        postHtmlFormHxWithCurrentUrl
          "http://localhost:8080/transactions?q=albert&status=uncleared&page=1"
          "/transactions/1/clear"
          []
      liftIO (bodyContains "value=\"albert\"" response `shouldBe` True)
      -- clearing moved it to Cleared, so it no longer matches
      -- status=uncleared: the filtered register must not snap back to
      -- an unfiltered view that would otherwise still show it.
      liftIO (bodyContains "Albert Heijn" response `shouldBe` False)

    it "degrades gracefully (200, no crash) on invalid combined query values" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      -- every garbage facet here (min/from/status) parses to "ignored",
      -- so this stays scoped to today's own month (no cross-month
      -- facet survives parsing) rather than searching globally.
      response <- get "/transactions?min=-50&from=not-a-date&page=-3&status=bogus"
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (bodyContains "Salary" response `shouldBe` True)

    it "filters by ?from=/?to= date range and ?min=/?max= amount range via GET (TG1-02)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-05"), ("payee", "Early"), ("amount", "10.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-15"), ("payee", "Mid"), ("amount", "75.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-25"), ("payee", "Late"), ("amount", "200.00")]
      response <- get "/transactions?month=2026-11&from=2026-11-10&to=2026-11-20&min=50.00&max=100.00"
      liftIO (bodyContains "Mid" response `shouldBe` True)
      liftIO (bodyContains "Early" response `shouldBe` False)
      liftIO (bodyContains "Late" response `shouldBe` False)

    it "preserves ?q= across a delete mutation via HX-Current-URL (TG1-02)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-10"), ("payee", "Keepme"), ("amount", "10.00")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", "2026-11-11"), ("payee", "Deleteme"), ("amount", "5.00")]
      response <-
        postHtmlFormHxWithCurrentUrl
          "http://localhost:8080/transactions?q=keep"
          "/transactions/2/delete"
          []
      liftIO (bodyContains "value=\"keep\"" response `shouldBe` True)
      liftIO (bodyContains "Keepme" response `shouldBe` True)
      liftIO (bodyContains "Deleteme" response `shouldBe` False)

    it "the search toolbar does not emit a hidden name=\"month\" field that would lock every search submission to one month (TG1-01)" $ do
      response <- get "/transactions"
      liftIO (bodyContains "name=\"month\"" response `shouldBe` False)

    it "UX-P2 item 1: renders a .filter-toolbar-primary row and a closed <details class=\"filter-more\"> with no active secondary facet" $ do
      response <- get "/transactions"
      liftIO (bodyContains "class=\"filter-toolbar-primary\"" response `shouldBe` True)
      liftIO (bodyContains "<details class=\"filter-more\">" response `shouldBe` True)
      liftIO (bodyContains "class=\"filter-more\" open" response `shouldBe` False)
      -- every pre-existing name= is still present, just relocated
      mapM_
        (\field -> liftIO (bodyContains ("name=\"" <> field <> "\"") response `shouldBe` True))
        ["q", "account", "category", "status", "from", "to", "min", "max"]

    it "UX-P2 item 1: ?min=10 auto-opens <details class=\"filter-more\">" $ do
      response <- get "/transactions?min=10.00"
      liftIO (bodyContains "class=\"filter-more\" open" response `shouldBe` True)

    it "a global multi-page search (monthScope == Nothing) renders its Next link without month= (TG1-01)" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      mapM_
        ( const
            ( postHtmlForm
                "/transactions/inflow"
                [("accountId", "1"), ("date", "2026-11-10"), ("payee", "Foo"), ("amount", "1.00")]
            )
        )
        [1 .. 101 :: Int]
      response <- get "/transactions?q=foo"
      liftIO (bodyContains "href=\"/transactions?q=foo&amp;page=2\"" response `shouldBe` True)

    it "a month-scoped multi-page browse (monthScope == Just ym) preserves month= on its Next link" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      mapM_
        ( const
            ( postHtmlForm
                "/transactions/inflow"
                [("accountId", "1"), ("date", "2026-11-10"), ("payee", "Bar"), ("amount", "1.00")]
            )
        )
        [1 .. 101 :: Int]
      response <- get "/transactions?month=2026-11"
      liftIO (bodyContains "href=\"/transactions?month=2026-11&amp;page=2\"" response `shouldBe` True)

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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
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
          [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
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
      liftIO (bodyContains "class=\"cover-popover\"" response `shouldBe` True)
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
          [ ("accountId", "1")
          , ("date", day)
          , ("payee", "Supermarket")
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
          [("accountId", "1"), ("date", "2026-06-15"), ("payee", "June Salary"), ("amount", "100.00")]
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
  [ ("accountId", accountId)
  , ("date", day)
  , ("payee", "Supermarket")
  , ("lineCategoryId", categoryId)
  , ("lineAmount", amount)
  ]

countOccurrences :: TL.Text -> SResponse -> Int
countOccurrences needle = fromIntegral . TL.count needle . TLE.decodeUtf8 . simpleBody

-- | The lowest index at which @needle@ starts in @response@'s decoded
-- body, if it appears at all — see 'Api.BudgetSpec'’s own copy (used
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

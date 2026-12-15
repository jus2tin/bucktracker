module Api.BudgetSpec (spec) where

import Api.Setup (bodyContains, bodyContainsCI, getAcceptJson, localThisMonth, postHtmlFormAcceptJson, postHtmlFormHx, withTestApp)
import qualified Data.Text as Text
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Domain.Types (yearMonthToText)
import Network.HTTP.Types (hLocation, status200, status303, status422)
import Network.Wai.Test (SResponse, simpleBody, simpleHeaders, simpleStatus)
import Test.Hspec
import Test.Hspec.Wai

-- | "YYYY-MM" for right now — the hidden @assignMonth@ field every
-- @/budget/assign@ post needs now (Track A Step 5 month navigation).
-- Using the real current month (not a fixed one) keeps a bare
-- @GET \/budget@ later in the same test seeing the same month's
-- assignment, since that defaults to today's local month too.
thisMonth :: IO String
thisMonth = Text.unpack . yearMonthToText <$> localThisMonth

spec :: Spec
spec = withTestApp $ do
  describe "GET /budget" $ do
    it "shows an empty budget as long as there are no categories" $ do
      response <- get "/budget"
      liftIO (bodyContains "Ready to Assign" response `shouldBe` True)

    it "is a full page linking the vendored static assets" $ do
      response <- get "/budget"
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

  describe "fragment vs. full page (S-1 fix)" $ do
    it "a plain (non-HTMX) POST gets a full page back (this used to always nest a full page inside the swap target)" $ do
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "999"), ("assignAmount", "50.00"), ("assignMonth", month)]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)
      liftIO (bodyContains "<nav" response `shouldBe` True)

    it "an HTMX POST (HX-Request: true) gets just the #budget-content fragment, not a nested page" $ do
      month <- liftIO thisMonth
      response <- postHtmlFormHx "/budget/assign" [("assignCategoryId", "999"), ("assignAmount", "50.00"), ("assignMonth", month)]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` False)
      liftIO (bodyContains "<nav" response `shouldBe` False)
      liftIO (bodyContains "Unknown category" response `shouldBe` True)
      -- MOD4B-02: the command palette dialog lives in Api.Html.pageShell
      -- alongside <nav>, never in a bare #budget-content fragment -
      -- a duplicate #cmd-palette would mean a second dialog mounted on
      -- every HTMX swap.
      liftIO (bodyContains "id=\"cmd-palette\"" response `shouldBe` False)

  describe "POST /budget/assign" $ do
    it "assigns money to a category and shows it in the table" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", month)]
      liftIO (bodyContains "Groceries" response `shouldBe` True)
      liftIO (bodyContains "50.00" response `shouldBe` True)

    it "is an upsert: assigning again overwrites rather than adding a row" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", month)]
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "20.00"), ("assignMonth", month)]
      liftIO (bodyContains "50.00" response `shouldBe` False)
      liftIO (bodyContains "20.00" response `shouldBe` True)

    it "rejects an unknown category with an error message, without adding a row" $ do
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "999"), ("assignAmount", "50.00"), ("assignMonth", month)]
      liftIO (bodyContains "Unknown category" response `shouldBe` True)

    it "rejects an unknown category with a 422, not a 200 (Track 9 Step API-1: an honest validation-error status)" $ do
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "999"), ("assignAmount", "50.00"), ("assignMonth", month)]
      liftIO (simpleStatus response `shouldBe` status422)

    it "rejects an invalid amount with an error message, without adding a row" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      response <-
        postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "not a number"), ("assignMonth", month)]
      liftIO (bodyContains "Invalid amount" response `shouldBe` True)

  describe "content negotiation (Track 9 Step API-1)" $ do
    it "GET /budget with Accept: application/json returns JSON, never the csrf token" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- getAcceptJson "/budget"
      liftIO (bodyContains "\"csrf\"" response `shouldBe` False)
      liftIO (bodyContains "<!doctype" response `shouldBe` False)

    it "a failed POST /budget/assign with Accept: application/json still returns 422 JSON" $ do
      month <- liftIO thisMonth
      response <- postHtmlFormAcceptJson "/budget/assign" [("assignCategoryId", "999"), ("assignAmount", "50.00"), ("assignMonth", month)]
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "Unknown category" response `shouldBe` True)
      liftIO (bodyContains "<!doctype" response `shouldBe` False)

    it "accepts a negative assignment, moving money back toward Ready to Assign (S-2 fix)" $ do
      -- Previously impossible: the unsigned-only parser rejected "-",
      -- so money that had rolled into a category could never move
      -- back out of it.
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "-50.00"), ("assignMonth", month)]
      liftIO (bodyContains "-50.00" response `shouldBe` True)
      -- zero inflows, assignedTotal = -50.00, so RTA = 0 - (-50.00) = 50.00
      liftIO (bodyContains "Ready to Assign: 50.00" response `shouldBe` True)

    it "falls back to today's local month on a missing or invalid assignMonth" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", "not-a-month")]
      liftIO (bodyContains "50.00" response `shouldBe` True)
      afterward <- get "/budget"
      liftIO (bodyContains "50.00" afterward `shouldBe` True)

  describe "Carried In column" $
    it "shows a Carried In figure alongside Assigned/Activity/Available" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- get "/budget"
      liftIO (bodyContains "Carried In" response `shouldBe` True)

  describe "month navigation" $ do
    it "shows the viewed month and links to the previous/next ones" $ do
      response <- get "/budget?month=2026-06"
      liftIO (bodyContains "2026-06" response `shouldBe` True)
      liftIO (bodyContains "/budget?month=2026-05" response `shouldBe` True)
      liftIO (bodyContains "/budget?month=2026-07" response `shouldBe` True)

    it "falls back to today's local month on an out-of-range ?month=, instead of hanging or OOMing (AUDIT-01)" $ do
      month <- liftIO thisMonth
      response <- get "/budget?month=99999999-01"
      liftIO (bodyContains month response `shouldBe` True)

    it "rolls over a category's carried-in balance into a later viewed month" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", "2026-01")]
      response <- get "/budget?month=2026-02"
      liftIO (bodyContains "Groceries" response `shouldBe` True)

  describe "hiding zero-balance archived categories" $ do
    it "moves an archived, zero-balance category out of the main table and into the manage-categories drawer's archived list (Track UX Step UX-3)" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "OldCategory"), ("groupId", "1")]
      beforeArchive <- get "/budget"
      liftIO (bodyContains "OldCategory" beforeArchive `shouldBe` True)
      -- Only 'archivedCategoryRow' (the drawer's archived list) renders
      -- the parenthetical group name; a plain table row doesn't.
      liftIO (bodyContains "OldCategory (Everyday Expenses)" beforeArchive `shouldBe` False)
      _ <- postHtmlForm "/categories/1/archive" []
      afterArchive <- get "/budget"
      liftIO (bodyContains "OldCategory (Everyday Expenses)" afterArchive `shouldBe` True)

    it "refuses to archive (and so still shows) a category that carries a nonzero balance (DECISIONS.md §11)" $ do
      -- Archiving a nonzero-balance category is rejected server-side
      -- (Track A Step 6, see Api.Categories.archiveCategoryHandler) —
      -- it stays Active and visible, not silently archived-but-visible
      -- as it would have been before that guard existed.
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "OldCategory"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "25.00"), ("assignMonth", month)]
      _ <- postHtmlForm "/categories/1/archive" []
      response <- get "/budget"
      liftIO (bodyContains "OldCategory" response `shouldBe` True)

  describe "assigning to an archived category" $
    it "is rejected, without changing anything" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "OldCategory"), ("groupId", "1")]
      _ <- postHtmlForm "/categories/1/archive" []
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", month)]
      liftIO (bodyContains "This category is archived." response `shouldBe` True)
      liftIO (bodyContains "50.00" response `shouldBe` False)

  describe "Persistent Accounts Strip & consolidated nav (Track UX Step UX-2)" $ do
    it "renders #accounts-strip on /budget, /transactions, /reports, /accounts and /recurring, grouped by On-Budget/Tracking, with a /transactions?account= link and reconciliation status" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/accounts" [("name", "Old Car"), ("accountType", "tracking")]
      mapM_
        ( \path -> do
            response <- get path
            liftIO (bodyContains "id=\"accounts-strip\"" response `shouldBe` True)
            liftIO (bodyContains "On-Budget" response `shouldBe` True)
            liftIO (bodyContains "Tracking" response `shouldBe` True)
            liftIO (bodyContains "/transactions?account=1" response `shouldBe` True)
            liftIO (bodyContains "Never reconciled" response `shouldBe` True)
        )
        ["/budget", "/transactions", "/reports", "/accounts", "/recurring"]

    it "shows the consolidated <nav> (Budget/Transactions/Reports/Tools) and the global +Transaction button, exactly once" $ do
      response <- get "/budget"
      liftIO (bodyContains "<nav" response `shouldBe` True)
      liftIO (bodyContains ">Budget<" response `shouldBe` True)
      liftIO (bodyContains ">Transactions<" response `shouldBe` True)
      liftIO (bodyContains ">Reports<" response `shouldBe` True)
      liftIO (bodyContains ">Tools<" response `shouldBe` True)
      liftIO (bodyContains "id=\"global-add-tx-btn\"" response `shouldBe` True)

    it "renders the Tools menu with Pico CSS v2's own 'dropdown' class, so it floats instead of expanding inline (fix/ux2-pico-and-cache)" $ do
      response <- get "/budget"
      liftIO (bodyContains "class=\"dropdown nav-more\"" response `shouldBe` True)

    it "wraps the global +Transaction dialog's header/body in a single <article>, matching Pico CSS v2's modal card selector (fix/ux2-pico-and-cache)" $ do
      response <- get "/budget"
      liftIO (bodyContains "<dialog id=\"global-tx-dialog\"" response `shouldBe` True)
      liftIO
        ( bodyContains
            "<dialog id=\"global-tx-dialog\" class=\"quick-tx-dialog\" aria-labelledby=\"quick-tx-title\" closedby=\"any\"><article>"
            response
            `shouldBe` True
        )

  describe "active-page nav highlight (fix/ux2-pico-and-cache)" $
    it "marks the /budget link aria-current=\"page\" on GET /budget, and leaves /transactions unmarked" $ do
      response <- get "/budget"
      liftIO (bodyContains "<a href=\"/budget\" aria-current=\"page\">Budget</a>" response `shouldBe` True)
      liftIO (bodyContains "<a href=\"/transactions\" aria-current=\"page\">" response `shouldBe` False)
      liftIO (bodyContains "<a href=\"/transactions\">Transactions</a>" response `shouldBe` True)

  describe "inline category management on /budget (Track UX Step UX-3)" $ do
    it "POST /budget/groups creates a group, preserving the viewed month" $ do
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", month)]
      liftIO (bodyContains "Everyday Expenses" response `shouldBe` True)
      liftIO (bodyContains month response `shouldBe` True)

    it "POST /budget/categories creates a category under an existing group" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", month)]
      response <-
        postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", month)]
      liftIO (bodyContains "Groceries" response `shouldBe` True)

    it "POST /budget/categories rejects an unknown group, without adding a row" $ do
      month <- liftIO thisMonth
      response <-
        postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "999"), ("returnMonth", month)]
      liftIO (bodyContains "Unknown category group" response `shouldBe` True)

    it "POST /budget/groups/:id/rename renames a group in place" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", month)]
      response <- postHtmlForm "/budget/groups/1/rename" [("renameName", "Daily Life"), ("returnMonth", month)]
      liftIO (bodyContains "Daily Life" response `shouldBe` True)
      liftIO (bodyContains "Everyday Expenses" response `shouldBe` False)

    it "POST /budget/categories/:id/rename renames a category in place" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", month)]
      response <- postHtmlForm "/budget/categories/1/rename" [("renameName", "Supermarket"), ("returnMonth", month)]
      liftIO (bodyContains "Supermarket" response `shouldBe` True)
      liftIO (bodyContains "Groceries" response `shouldBe` False)

    it "renders the rename-group/rename-category disclosures as native popovers, not legacy <details> (MOD4B-02)" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", month)]
      response <- get "/budget"
      liftIO (bodyContains "popovertarget=\"rename-group-1\"" response `shouldBe` True)
      liftIO (bodyContains "id=\"rename-group-1\" popover=\"auto\"" response `shouldBe` True)
      liftIO (bodyContains "popovertarget=\"rename-cat-1\"" response `shouldBe` True)
      liftIO (bodyContains "id=\"rename-cat-1\" popover=\"auto\"" response `shouldBe` True)
      liftIO (bodyContains "<details class=\"rename-toggle\"" response `shouldBe` False)
      liftIO (bodyContains "<details class=\"cover-drawer\"" response `shouldBe` False)
      liftIO (bodyContains "<details class=\"strip-reconcile-drawer\"" response `shouldBe` False)

    it "POST /budget/groups/:id/reorder (up/down) swaps sort_order with the active sibling" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Group A"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/groups" [("groupName", "Group B"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Cat A"), ("newCategoryGroupId", "1"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Cat B"), ("newCategoryGroupId", "2"), ("returnMonth", month)]
      response <- postHtmlForm "/budget/groups/2/reorder" [("reorderDirection", "up"), ("returnMonth", month)]
      let groupAIndex = indexOfSubstring "Group A" response
          groupBIndex = indexOfSubstring "Group B" response
      case (groupAIndex, groupBIndex) of
        (Just a, Just b) -> liftIO (b < a `shouldBe` True)
        _ -> liftIO (expectationFailure "expected both group names to appear in the response")

    it "POST /budget/categories/:id/reorder rejects an invalid direction" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", month)]
      response <- postHtmlForm "/budget/categories/1/reorder" [("reorderDirection", "sideways"), ("returnMonth", month)]
      liftIO (bodyContains "Invalid reorder direction" response `shouldBe` True)

    it "POST /budget/groups/:id/archive and /unarchive move a group between the active table and the archived list" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Old Group"), ("returnMonth", month)]
      archived <- postHtmlForm "/budget/groups/1/archive" [("returnMonth", month)]
      liftIO (bodyContains "Old Group" archived `shouldBe` True)
      liftIO (bodyContains "Unarchive" archived `shouldBe` True)
      unarchived <- postHtmlForm "/budget/groups/1/unarchive" [("returnMonth", month)]
      liftIO (bodyContains "Unarchive" unarchived `shouldBe` False)

    it "POST /budget/categories/:id/archive is rejected while the category still carries a non-zero balance" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "25.00"), ("assignMonth", month)]
      response <- postHtmlForm "/budget/categories/1/archive" [("returnMonth", month)]
      liftIO (bodyContains "non-zero balance" response `shouldBe` True)

  describe "Category rollover policy override (Track Settings SET-2)" $ do
    it "CarryCategoryDebt (\"Red Arrow Right\") carries a negative balance into next month and surfaces the amber carried-debt pill" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <-
        postHtmlForm
          "/budget/categories"
          [("newCategoryName", "Freelance Reimbursements"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      _ <-
        postHtmlForm
          "/budget/categories/1/policy"
          [("policyOverspend", "carry_category_debt"), ("policySurplus", ""), ("policySurplusCap", ""), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "-120.00"), ("assignMonth", "2026-01")]
      response <- get "/budget?month=2026-02"
      liftIO (bodyContains "120.00 pending reimbursement debt carried" response `shouldBe` True)
      liftIO (bodyContains "-120.00" response `shouldBe` True)

    it "without an override, the same negative balance resets to zero instead (no carried-debt pill)" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "-120.00"), ("assignMonth", "2026-01")]
      response <- get "/budget?month=2026-02"
      liftIO (bodyContains "pending reimbursement debt carried" response `shouldBe` False)

    it "CapCarryAt carries only up to the cap into next month, sweeping the rest back to Ready to Assign" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      _ <-
        postHtmlForm
          "/budget/categories/1/policy"
          [("policyOverspend", ""), ("policySurplus", "cap_carry_at"), ("policySurplusCap", "50.00"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "120.00"), ("assignMonth", "2026-01")]
      response <- get "/budget?month=2026-02"
      -- Carries exactly the cap (50.00), not the full 120.00 surplus —
      -- the rest sweeps back to Ready to Assign instead (the net Ready
      -- to Assign figure also reflects this month's own un-inflowed
      -- assignment, so it's not asserted on directly here).
      liftIO (bodyContains "50.00" response `shouldBe` True)

    it "rejects an unknown overspend override tag with a friendly error banner, without writing anything" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      response <-
        postHtmlForm
          "/budget/categories/1/policy"
          [("policyOverspend", "nonsense"), ("policySurplus", ""), ("policySurplusCap", ""), ("returnMonth", "2026-01")]
      liftIO (bodyContains "Invalid overspend policy" response `shouldBe` True)

    it "rejects a negative surplus cap with a friendly error banner, without writing anything" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      response <-
        postHtmlForm
          "/budget/categories/1/policy"
          [("policyOverspend", ""), ("policySurplus", "cap_carry_at"), ("policySurplusCap", "-50.00"), ("returnMonth", "2026-01")]
      liftIO (bodyContains "Surplus cap must not be negative" response `shouldBe` True)

  describe "the payday allocation loop (Track UX Step UX-3)" $ do
    it "POST /budget/copy-previous copies a positive previous-month assignment forward into this month" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", "2026-01")]
      response <- postHtmlForm "/budget/copy-previous" [("returnMonth", "2026-02")]
      liftIO (bodyContains "Copied 1 categories from last month." response `shouldBe` True)
      liftIO (bodyContains "50.00" response `shouldBe` True)

    it "POST /budget/copy-previous is a harmless no-op when nothing qualifies" $ do
      response <- postHtmlForm "/budget/copy-previous" [("returnMonth", "2026-02")]
      liftIO (bodyContains "Copied 0 categories from last month." response `shouldBe` True)

    it "POST /budget/copy-previous in overwrite mode replaces an already non-zero current-month assignment (Track G Step G-3)" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", "2026-01")]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "5.00"), ("assignMonth", "2026-02")]
      response <- postHtmlForm "/budget/copy-previous" [("returnMonth", "2026-02"), ("copyMode", "overwrite")]
      liftIO (bodyContains "Copied 1 categories from last month." response `shouldBe` True)
      liftIO (bodyContains "50.00" response `shouldBe` True)
      liftIO (bodyContains "5.00" response `shouldBe` False)

    it "POST /budget/fund-recurring funds every recurring rule's required amount this month" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Subscriptions"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Streaming"), ("newCategoryGroupId", "1"), ("returnMonth", month)]
      _ <-
        postHtmlForm
          "/recurring"
          [ ("name", "Netflix")
          , ("rfCategoryId", "1")
          , ("rfAmount", "15.00")
          , ("rfCadence", "monthly")
          , ("rfExpectedDay", "1")
          ]
      response <- postHtmlForm "/budget/fund-recurring" [("returnMonth", month)]
      liftIO (bodyContains "Funded 1 recurring categories." response `shouldBe` True)
      liftIO (bodyContains "15.00" response `shouldBe` True)

  describe "Category goals (Track Settings Step SET-3)" $ do
    it "POST /budget/categories/1/goal sets a monthly_funding goal, shown as a shortfall pill" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      response <-
        postHtmlForm
          "/budget/categories/1/goal"
          [("formGoalKind", "monthly_funding"), ("formGoalTarget", "400.00"), ("returnMonth", "2026-01")]
      liftIO (bodyContains "400.00" response `shouldBe` True)

    it "the shortfall pill clears to 'On track' once the category is assigned enough to meet the goal" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      _ <-
        postHtmlForm
          "/budget/categories/1/goal"
          [("formGoalKind", "monthly_funding"), ("formGoalTarget", "400.00"), ("returnMonth", "2026-01")]
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "400.00"), ("assignMonth", "2026-01")]
      liftIO (bodyContains "On track" response `shouldBe` True)

    it "an empty formGoalKind clears an existing goal outright" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      _ <-
        postHtmlForm
          "/budget/categories/1/goal"
          [("formGoalKind", "monthly_funding"), ("formGoalTarget", "400.00"), ("returnMonth", "2026-01")]
      response <- postHtmlForm "/budget/categories/1/goal" [("formGoalKind", ""), ("formGoalTarget", ""), ("returnMonth", "2026-01")]
      liftIO (bodyContains "400.00" response `shouldBe` False)
      liftIO (bodyContains "On track" response `shouldBe` False)

    it "rejects an unknown goal kind with a friendly error banner, without writing anything" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      response <-
        postHtmlForm
          "/budget/categories/1/goal"
          [("formGoalKind", "weekly_funding"), ("formGoalTarget", "400.00"), ("returnMonth", "2026-01")]
      liftIO (bodyContains "Invalid goal kind." response `shouldBe` True)

    it "rejects an invalid amount with a friendly error banner, without writing anything" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      response <-
        postHtmlForm
          "/budget/categories/1/goal"
          [("formGoalKind", "monthly_funding"), ("formGoalTarget", "not a number"), ("returnMonth", "2026-01")]
      liftIO (bodyContains "Invalid amount." response `shouldBe` True)

    it "rejects target_by_month with a missing target month, without writing anything" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      response <-
        postHtmlForm
          "/budget/categories/1/goal"
          [("formGoalKind", "target_by_month"), ("formGoalTarget", "400.00"), ("returnMonth", "2026-01")]
      liftIO
        ( bodyContains
            "Target month must be set for a target-by-month goal, and absent for any other goal kind."
            response
            `shouldBe` True
        )

    it "SET3-01: switching a saved target_by_month goal to monthly_funding succeeds despite stale formGoalYear/formGoalMonth still being submitted (as the popover does)" $ do
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", "2026-01")]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", "2026-01")]
      _ <-
        postHtmlForm
          "/budget/categories/1/goal"
          [ ("formGoalKind", "target_by_month")
          , ("formGoalTarget", "600.00")
          , ("formGoalYear", "2026")
          , ("formGoalMonth", "6")
          , ("returnMonth", "2026-01")
          ]
      response <-
        postHtmlForm
          "/budget/categories/1/goal"
          [ ("formGoalKind", "monthly_funding")
          , ("formGoalTarget", "400.00")
          , ("formGoalYear", "2026") -- stale, left over from the target_by_month save above
          , ("formGoalMonth", "6") -- stale, left over from the target_by_month save above
          , ("returnMonth", "2026-01")
          ]
      liftIO
        ( bodyContains
            "Target month must be set for a target-by-month goal, and absent for any other goal kind."
            response
            `shouldBe` False
        )
      liftIO (bodyContains "400.00" response `shouldBe` True)

    it "POST /budget/fund-underfunded funds every goal-carrying category's shortfall this month" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/groups" [("groupName", "Everyday Expenses"), ("returnMonth", month)]
      _ <- postHtmlForm "/budget/categories" [("newCategoryName", "Groceries"), ("newCategoryGroupId", "1"), ("returnMonth", month)]
      _ <-
        postHtmlForm
          "/budget/categories/1/goal"
          [("formGoalKind", "monthly_funding"), ("formGoalTarget", "400.00"), ("returnMonth", month)]
      response <- postHtmlForm "/budget/fund-underfunded" [("returnMonth", month)]
      liftIO (bodyContains "Funded 1 underfunded goals." response `shouldBe` True)
      liftIO (bodyContains "400.00" response `shouldBe` True)

    it "POST /budget/fund-underfunded is a harmless no-op when nothing carries a goal" $ do
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/fund-underfunded" [("returnMonth", month)]
      liftIO (bodyContains "Funded 0 underfunded goals." response `shouldBe` True)

  describe "Cover Overspent from Ready to Assign (Track G Step G-3)" $ do
    it "is a harmless no-op when nothing is overspent" $ do
      month <- liftIO thisMonth
      response <- postHtmlForm "/budget/cover-overspent" [("returnMonth", month)]
      liftIO (bodyContains "Nothing to cover" response `shouldBe` True)

    it "covers an overspent active category out of a sufficient Ready to Assign, persisting the new assignment" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", month <> "-01"), ("payee", "Salary"), ("amount", "100.00")]
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1")
          , ("date", month <> "-15")
          , ("payee", "Albert Heijn")
          , ("lineCategoryId", "1")
          , ("lineAmount", "40.00")
          ]
      response <- postHtmlForm "/budget/cover-overspent" [("returnMonth", month)]
      liftIO (bodyContains "Covered 1 category from Ready to Assign." response `shouldBe` True)
      liftIO (bodyContains "avail-pill avail-zero" response `shouldBe` True)
      liftIO (bodyContains "Ready to Assign: 60.00" response `shouldBe` True)
      -- a second click is a no-op: the category is no longer overspent
      secondResponse <- postHtmlForm "/budget/cover-overspent" [("returnMonth", month)]
      liftIO (bodyContains "Nothing to cover" secondResponse `shouldBe` True)

    it "leaves an explicit warning when Ready to Assign cannot cover the whole shortfall" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1")
          , ("date", month <> "-15")
          , ("payee", "Albert Heijn")
          , ("lineCategoryId", "1")
          , ("lineAmount", "40.00")
          ]
      response <- postHtmlForm "/budget/cover-overspent" [("returnMonth", month)]
      liftIO (bodyContains "40.00 still needed" response `shouldBe` True)
      liftIO (bodyContains "Ready to Assign was insufficient" response `shouldBe` True)

  describe ".rta-zero calm zero-state (Track UX Step UX-3)" $ do
    it "shows the rta-zero state when every assigned euro adds up to exactly Ready to Assign" $ do
      response <- get "/budget"
      liftIO (bodyContains "class=\"rta-bar rta-zero\"" response `shouldBe` True)
      liftIO (bodyContains "All money assigned" response `shouldBe` True)

    it "shows the rta-positive state once there's unallocated Ready to Assign" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      today <- liftIO thisMonth
      response <- postHtmlForm "/transactions/inflow" [("accountId", "1"), ("date", today <> "-01"), ("payee", "Salary"), ("amount", "100.00")]
      liftIO (bodyContains "Salary" response `shouldBe` True)
      budgetPage <- get "/budget"
      liftIO (bodyContains "class=\"rta-bar rta-positive\"" budgetPage `shouldBe` True)
      liftIO (bodyContains "Copy Last Month" budgetPage `shouldBe` True)
      liftIO (bodyContains "Fund Recurring" budgetPage `shouldBe` True)

  describe "Activity deep-link (Track UX Step UX-4)" $ do
    it "wraps a non-zero Activity figure in a link scoped to that category and month" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1")
          , ("date", month <> "-15")
          , ("payee", "Albert Heijn")
          , ("lineCategoryId", "1")
          , ("lineAmount", "40.00")
          ]
      response <- get "/budget"
      liftIO
        ( bodyContains
            ("class=\"activity-link\" href=\"/transactions?category=1&amp;month=" <> month <> "\"")
            response
            `shouldBe` True
        )

    it "leaves a zero Activity figure as plain text, with no link" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- get "/budget"
      liftIO (bodyContains "class=\"activity-link\"" response `shouldBe` False)

  describe "Contextual overspending nudge & inline Cover drawer on /budget (Track UX Step UX-4)" $ do
    it "shows a Cover drawer beside a negative Available balance, offering Ready to Assign as a source" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1")
          , ("date", month <> "-15")
          , ("payee", "Albert Heijn")
          , ("lineCategoryId", "1")
          , ("lineAmount", "40.00")
          ]
      response <- get "/budget"
      liftIO (bodyContains "avail-pill avail-neg" response `shouldBe` True)
      liftIO (bodyContains "class=\"cover-popover\"" response `shouldBe` True)
      liftIO (bodyContains "Ready to Assign (0.00)" response `shouldBe` True)
      -- UX4-01: this inline /budget trigger is the one place
      -- coverDrawer is still allowed to use hx-post, since
      -- #budget-content (its swap target) actually exists here.
      liftIO (bodyContains "hx-post=\"/budget/move\"" response `shouldBe` True)
      -- MOD4B-01/MOD4B-02: a native popover="auto" with a
      -- deterministic, month-qualified id - never the old
      -- <details class="cover-drawer">.
      liftIO (bodyContains ("popovertarget=\"cover-cat-1-" <> month <> "\"") response `shouldBe` True)
      liftIO (bodyContains ("id=\"cover-cat-1-" <> month <> "\" popover=\"auto\"") response `shouldBe` True)
      liftIO (bodyContains "<details class=\"cover-drawer\"" response `shouldBe` False)

    it "marks a positive Available balance avail-pos and an exactly-zero one avail-zero" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "20.00"), ("assignMonth", month)]
      response <- get "/budget"
      liftIO (bodyContains "avail-pill avail-pos" response `shouldBe` True)
      liftIO (bodyContains "avail-pill avail-zero" response `shouldBe` True)

  describe "Ergonomic Ledger CSS Design Tokens (Track UX Step UX-5)" $
    it "renders all three Available pill states, the ledger-table class, and the sticky rta-bar together" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")] -- avail-pos
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")] -- avail-zero
      _ <- postHtmlForm "/categories" [("categoryName", "Fun"), ("groupId", "1")] -- avail-neg
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "20.00"), ("assignMonth", month)]
      _ <-
        postHtmlForm
          "/transactions/spending"
          [ ("accountId", "1")
          , ("date", month <> "-15")
          , ("payee", "Albert Heijn")
          , ("lineCategoryId", "3")
          , ("lineAmount", "40.00")
          ]
      response <- get "/budget"
      liftIO (bodyContains "avail-pill avail-pos" response `shouldBe` True)
      liftIO (bodyContains "avail-pill avail-zero" response `shouldBe` True)
      liftIO (bodyContains "avail-pill avail-neg" response `shouldBe` True)
      liftIO (bodyContains "<table class=\"ledger-table\">" response `shouldBe` True)
      liftIO (bodyContains "class=\"rta-bar " response `shouldBe` True)

  describe "POST /budget/move (Track UX Step UX-4's move-money loop)" $ do
    it "moves money from Ready to Assign straight into a category" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      response <-
        postHtmlForm "/budget/move" [("moveMonth", month), ("moveFrom", "rta"), ("moveToCategoryId", "1"), ("moveAmount", "20.00")]
      liftIO (bodyContains "Groceries" response `shouldBe` True)
      liftIO (bodyContains "20.00" response `shouldBe` True)

    it "moves money directly from one category into another, leaving Ready to Assign unchanged" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "90.00"), ("assignMonth", month)]
      response <-
        postHtmlForm
          "/budget/move"
          [("moveMonth", month), ("moveFrom", "category:1"), ("moveToCategoryId", "2"), ("moveAmount", "20.00")]
      liftIO (bodyContains "70.00" response `shouldBe` True)
      liftIO (bodyContains "20.00" response `shouldBe` True)

    it "rejects moving a category to itself, with no change" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "50.00"), ("assignMonth", month)]
      response <-
        postHtmlForm
          "/budget/move"
          [("moveMonth", month), ("moveFrom", "category:1"), ("moveToCategoryId", "1"), ("moveAmount", "20.00")]
      liftIO (bodyContains "Choose a different category to move money from." response `shouldBe` True)
      liftIO (bodyContains "50.00" response `shouldBe` True)

    it "redirects (303) to /transactions when moveReturnTo is the allowlisted \"/transactions\"" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      response <-
        postHtmlForm
          "/budget/move"
          [ ("moveMonth", month)
          , ("moveFrom", "rta")
          , ("moveToCategoryId", "1")
          , ("moveAmount", "20.00")
          , ("moveReturnTo", "/transactions")
          ]
      liftIO (simpleStatus response `shouldBe` status303)
      liftIO (lookup hLocation (simpleHeaders response) `shouldBe` Just "/transactions")

    it "re-renders #budget-content in place (never redirecting) when moveReturnTo is anything other than the allowlisted \"/transactions\" (open-redirect guard)" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      response <-
        postHtmlFormHx
          "/budget/move"
          [ ("moveMonth", month)
          , ("moveFrom", "rta")
          , ("moveToCategoryId", "1")
          , ("moveAmount", "20.00")
          , ("moveReturnTo", "https://evil.example")
          ]
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (lookup hLocation (simpleHeaders response) `shouldBe` Nothing)
      liftIO (bodyContains "id=\"budget-content\"" response `shouldBe` True)

  describe "Dutch Spaarpotjes parity banner (Step SET-4 §5.2, AUDIT SET4-03)" $
    it "ignores an archived \"Savings Goals\" group, matching a newer active one with the same name instead" $ do
      _ <- postHtmlForm "/accounts" [("name", "Spaarrekening"), ("accountType", "savings")] -- account 1
      month <- liftIO thisMonth
      _ <- postHtmlForm "/transactions/inflow" [("accountId", "1"), ("date", month <> "-01"), ("payee", "Opening"), ("amount", "500.00")]
      _ <- postHtmlForm "/category-groups" [("name", "Savings Goals")] -- group 1 (will be archived)
      _ <- postHtmlForm "/categories" [("categoryName", "Vakantie"), ("groupId", "1")] -- category 1, never assigned: available stays 0.00
      _ <- postHtmlForm "/budget/categories/1/archive" [("returnMonth", month)] -- zero-balance, so this succeeds
      _ <- postHtmlForm "/budget/groups/1/archive" [("returnMonth", month)] -- now empty of active categories, so this succeeds too
      _ <- postHtmlForm "/category-groups" [("name", "Savings Goals")] -- group 2 (active, same name)
      _ <- postHtmlForm "/categories" [("categoryName", "Vakantie"), ("groupId", "2")] -- category 2
      -- Matches the 500.00 in Spaarrekening exactly -- if the archived
      -- group 1 ever shadowed this active one, its own (empty) category
      -- would read as a 500.00 mismatch instead of an exact match.
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "2"), ("assignAmount", "500.00"), ("assignMonth", month)]
      response <- get "/budget"
      liftIO (bodyContains "Savings accounts match Savings envelopes" response `shouldBe` True)
      liftIO (bodyContains "500.00 more than their envelopes" response `shouldBe` False)

-- | The lowest index at which @needle@ starts in @response@'s decoded
-- body, if it appears at all — used by the group-reorder test above to
-- check which of two group names now renders first, without needing a
-- full HTML parser.
indexOfSubstring :: String -> SResponse -> Maybe Int
indexOfSubstring needle response = TL.pack needle `substringIndex` decodedBody
  where
    decodedBody = TLE.decodeUtf8With TextEncodingError.lenientDecode (simpleBody response)
    substringIndex n h = case TL.breakOn n h of
      (prefix, suffix) | not (TL.null suffix) -> Just (fromIntegral (TL.length prefix))
      _ -> Nothing

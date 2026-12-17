module Api.CategoriesSpec (spec) where

import Api.Setup (bodyContains, bodyContainsCI, expectJsonEnvelope, getAcceptJson, localThisMonth, postHtmlFormHx, withTestApp)
import qualified Data.Text as Text
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Domain.Types (nextYearMonth, yearMonthToText)
import Network.HTTP.Types (status200, status422)
import Network.Wai.Test (SResponse (simpleBody, simpleStatus))
import Test.Hspec
import Test.Hspec.Wai

-- | "YYYY-MM" for right now — see 'Api.BudgetSpec.thisMonth'.
thisMonth :: IO String
thisMonth = Text.unpack . yearMonthToText <$> localThisMonth

-- | "YYYY-MM" for the month after this one — for AUDIT-04's "a category
-- with nothing available now, but money already assigned next month"
-- scenario.
nextMonth :: IO String
nextMonth = Text.unpack . yearMonthToText . nextYearMonth <$> localThisMonth

spec :: Spec
spec = withTestApp $ do
  describe "GET /categories" $ do
    it "shows empty tables as long as there are no category groups" $
      get "/categories" `shouldRespondWith` 200

    it "is a full page linking the vendored static assets" $ do
      response <- get "/categories"
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

    it "renders the persistent #accounts-strip sidebar (AUDIT-45-F3: Api.Categories joined the PageResponse/UVerb pattern)" $ do
      response <- get "/categories"
      liftIO (bodyContains "id=\"accounts-strip\"" response `shouldBe` True)

  describe "content negotiation (AUDIT-45-F3)" $
    it "GET /categories with Accept: application/json returns the PageResponse envelope with groups and categories" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- getAcceptJson "/categories"
      _ <- liftIO (expectJsonEnvelope status200 response)
      liftIO (bodyContains "\"groups\"" response `shouldBe` True)
      liftIO (bodyContains "\"categories\"" response `shouldBe` True)
      liftIO (bodyContains "Everyday Expenses" response `shouldBe` True)
      liftIO (bodyContains "Groceries" response `shouldBe` True)

  describe "fragment vs. full page (S-1 fix)" $ do
    it "a plain (non-HTMX) POST gets a full page back, not a bare fragment" $ do
      response <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

    it "an HTMX POST (HX-Request: true) gets just the #categories-content fragment" $ do
      response <- postHtmlFormHx "/category-groups" [("name", "Everyday Expenses")]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` False)
      liftIO (bodyContains "Everyday Expenses" response `shouldBe` True)

  describe "POST /category-groups" $ do
    it "creates a category group and shows it in the table" $ do
      response <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      liftIO (bodyContains "Everyday Expenses" response `shouldBe` True)

    it "rejects an empty name with an error message, without adding a row" $ do
      response <- postHtmlForm "/category-groups" [("name", "")]
      liftIO (bodyContains "Name must not be empty" response `shouldBe` True)

    it "rejects an empty name with a real 422, not a 200 (AUDIT-45-F3)" $ do
      response <- postHtmlForm "/category-groups" [("name", "")]
      liftIO (simpleStatus response `shouldBe` status422)

  describe "POST /category-groups/:id/archive" $ do
    it "archives the group: the button disappears, the status changes" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Old Group")]
      response <- postHtmlForm "/category-groups/1/archive" []
      liftIO (bodyContains "Archived" response `shouldBe` True)
      liftIO (bodyContains "Archive<" response `shouldBe` False)
      liftIO (bodyContains "Unarchive" response `shouldBe` True)

    it "rejects archiving a group that still has an active category in it" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- postHtmlForm "/category-groups/1/archive" []
      liftIO (bodyContains "still has active categories" response `shouldBe` True)
      liftIO (bodyContains "Archived" response `shouldBe` False)

    it "rejects archiving a group that still has an active category in it with a real 422 (AUDIT-45-F3)" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- postHtmlForm "/category-groups/1/archive" []
      liftIO (simpleStatus response `shouldBe` status422)

  describe "POST /category-groups/:id/unarchive" $
    it "unarchives the group: the status reverts, Archive comes back" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Old Group")]
      _ <- postHtmlForm "/category-groups/1/archive" []
      response <- postHtmlForm "/category-groups/1/unarchive" []
      liftIO (bodyContains "Archived" response `shouldBe` False)
      liftIO (bodyContains "Archive<" response `shouldBe` True)

  describe "POST /categories" $ do
    it "creates a category in an existing group and shows it in the table" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      response <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      liftIO (bodyContains "Groceries" response `shouldBe` True)

    it "escapes a <script>/& payload in a category name instead of rendering it as live HTML (AUDIT-33 XSS regression)" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      response <- postHtmlForm "/categories" [("categoryName", "<script>alert(1)</script> & co"), ("groupId", "1")]
      liftIO (bodyContains "<script>alert(1)</script>" response `shouldBe` False)
      liftIO (bodyContains "&lt;script&gt;alert(1)&lt;/script&gt;" response `shouldBe` True)
      liftIO (bodyContains "&amp; co" response `shouldBe` True)

    it "rejects an unknown group id with an error message, without adding a row" $ do
      response <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "999")]
      liftIO (bodyContains "Unknown category group" response `shouldBe` True)

    it "rejects an unknown group id with a real 422, not a 200 (AUDIT-45-F3)" $ do
      response <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "999")]
      liftIO (simpleStatus response `shouldBe` status422)

    it "rejects an empty name with an error message, without adding a row" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      response <- postHtmlForm "/categories" [("categoryName", ""), ("groupId", "1")]
      liftIO (bodyContains "Name must not be empty" response `shouldBe` True)

    it "rejects a category aimed at an already-archived group" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Old Group")]
      _ <- postHtmlForm "/category-groups/1/archive" []
      response <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      liftIO (bodyContains "archived group" response `shouldBe` True)
      liftIO (bodyContains "Rent" response `shouldBe` False)

  describe "POST /categories/:id/archive" $ do
    it "archives the category: its own button disappears, the status changes" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      beforeResponse <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      -- The category's own group is still active, so its "Archive"
      -- button stays on the page — only the category's button (one of
      -- the two "Archive" buttons at this point) should disappear.
      let buttonsBefore = countOccurrences "Archive<" beforeResponse
      response <- postHtmlForm "/categories/1/archive" []
      liftIO (bodyContains "Archived" response `shouldBe` True)
      liftIO (countOccurrences "Archive<" response `shouldBe` buttonsBefore - 1)

    it "rejects archiving a category that currently carries a non-zero balance" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      month <- liftIO thisMonth
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "25.00"), ("assignMonth", month)]
      response <- postHtmlForm "/categories/1/archive" []
      liftIO (bodyContains "non-zero balance" response `shouldBe` True)
      liftIO (bodyContains "Archived" response `shouldBe` False)

    it "rejects archiving a category with nothing available now but money already assigned next month (AUDIT-04)" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      future <- liftIO nextMonth
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "400.00"), ("assignMonth", future)]
      response <- postHtmlForm "/categories/1/archive" []
      liftIO (bodyContains "non-zero balance" response `shouldBe` True)
      liftIO (bodyContains "Archived" response `shouldBe` False)

    -- AUDIT-34: without this, /recurring would keep counting the rule
    -- below as StatusDue forever, while "Fund All Recurring" silently
    -- skips it (Domain.Recurring.computeFundingPlan already excludes
    -- any rule whose target category is archived).
    it "rejects archiving a category that an active recurring rule still targets" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <-
        postHtmlForm
          "/recurring"
          [("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]
      response <- postHtmlForm "/categories/1/archive" []
      liftIO (bodyContains "recurring rule" response `shouldBe` True)
      liftIO (bodyContains "Archived" response `shouldBe` False)

    it "archives a category once the only recurring rule targeting it is itself archived" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <-
        postHtmlForm
          "/recurring"
          [("name", "Rent"), ("rfCategoryId", "1"), ("rfAmount", "1000.00"), ("rfCadence", "monthly"), ("rfExpectedDay", "1")]
      _ <- postHtmlForm "/recurring/1/archive" []
      response <- postHtmlForm "/categories/1/archive" []
      liftIO (bodyContains "Archived" response `shouldBe` True)

  describe "POST /categories/:id/unarchive" $
    it "unarchives the category: the status reverts, Archive comes back" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      _ <- postHtmlForm "/categories/1/archive" []
      response <- postHtmlForm "/categories/1/unarchive" []
      liftIO (bodyContains "Archived" response `shouldBe` False)

  describe "onboarding" $ do
    it "shows a hint to add the first category group when there are none yet" $ do
      response <- get "/categories"
      liftIO (bodyContains "No category groups yet" response `shouldBe` True)

    it "shows a hint to add the first category once a group exists" $ do
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      response <- get "/categories"
      liftIO (bodyContains "No categories yet" response `shouldBe` True)

countOccurrences :: TL.Text -> SResponse -> Int
countOccurrences needle = fromIntegral . TL.count needle . TLE.decodeUtf8 . simpleBody

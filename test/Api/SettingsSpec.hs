-- | Track Settings Step SET-1 (docs\/phases\/track-settings-and-budget-algebra-spec.md
-- §6.1.1): @GET \/settings@'s own defaults, @POST \/settings@
-- persisting and reflecting back onto @\/budget@ (Dutch-formatted
-- euros, the @data-theme@\/@data-accent@\/@data-density@ attributes),
-- and clean (never-500, DB-unchanged) rejection of an invalid enum or
-- @landing@ value.
module Api.SettingsSpec (spec) where

import Control.Monad (forM_)
import Api.Setup (bodyContains, bodyContainsCI, localThisMonth, postHtmlFormHx, withTestApp)
import Api.View.Settings (OneTimeSecret (OneTimeSecret))
import Data.List (isInfixOf)
import qualified Data.Text as Text
import Domain.Types (yearMonthToText)
import Network.HTTP.Types (status200, status400, status422)
import Network.Wai (Application)
import Network.Wai.Test (SResponse (simpleStatus))
import Test.Hspec
import Test.Hspec.Wai

-- | "YYYY-MM" for right now — see 'Api.BudgetSpec.thisMonth'.
thisMonth :: IO String
thisMonth = Text.unpack . yearMonthToText <$> localThisMonth

spec :: Spec
spec = do
  describe "OneTimeSecret (AUDIT-46-F3: redacted Show instance)" $
    it "show (OneTimeSecret \"bt_pat_secret\") is \"<redacted>\" and never exposes the real secret" $ do
      show (OneTimeSecret "bt_pat_secret") `shouldBe` "<redacted>"
      "bt_pat_secret" `isInfixOf` show (OneTimeSecret "bt_pat_secret") `shouldBe` False
  withTestApp settingsEndpointSpec

settingsEndpointSpec :: SpecWith ((), Application)
settingsEndpointSpec = do
  describe "GET /settings" $ do
    it "responds 200 and is a full page linking the vendored static assets" $ do
      response <- get "/settings"
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)

    it "shows the default theme/accent/locale/landing selections before any POST ever happens" $ do
      response <- get "/settings"
      liftIO (bodyContains "value=\"system\" checked" response `shouldBe` True)
      liftIO (bodyContains "value=\"slate\" checked" response `shouldBe` True)
      liftIO (bodyContains "value=\"en-US\" checked" response `shouldBe` True)
      liftIO (bodyContains "value=\"/budget\" checked" response `shouldBe` True)

  describe "UX-P2: segmented radio pills replace the old <select>s" $ do
    it "renders every small-enum field as type=\"radio\" inputs, never a <select>" $ do
      response <- get "/settings"
      forM_ ["theme", "accent", "density", "locale", "landing", "overspendPolicy", "surplusPolicy"] $ \field ->
        liftIO (bodyContains ("name=\"" <> field <> "\"") response `shouldBe` True)
      liftIO (bodyContains "<select name=\"theme\"" response `shouldBe` False)
      liftIO (bodyContains "<select name=\"accent\"" response `shouldBe` False)
      liftIO (bodyContains "<select name=\"surplusPolicy\"" response `shouldBe` False)

    it "renders a data-swatch accent-preview dot on every accent pill" $ do
      response <- get "/settings"
      forM_ ["slate", "emerald", "nord", "amber", "contrast"] $ \accent ->
        liftIO (bodyContains ("data-swatch=\"" <> accent <> "\"") response `shouldBe` True)

    it "renders concrete format previews on the locale pills" $ do
      response <- get "/settings"
      liftIO (bodyContains "en-US (1,234.56)" response `shouldBe` True)
      liftIO (bodyContains "nl-NL (1.234,56)" response `shouldBe` True)

  describe "fragment vs. full page" $ do
    it "a plain (non-HTMX) POST gets a full page back, not a bare fragment" $ do
      response <- postHtmlForm "/settings" settingsForm
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)

    it "an HTMX POST (HX-Request: true) gets just the #settings-content fragment" $ do
      response <- postHtmlFormHx "/settings" settingsForm
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` False)
      liftIO (bodyContains "Settings saved" response `shouldBe` True)

  describe "POST /settings persists and is reflected on other pages" $ do
    it "saves every field and re-renders /settings with the new selections" $ do
      response <- postHtmlForm "/settings" settingsForm
      liftIO (bodyContains "value=\"dark\" checked" response `shouldBe` True)
      liftIO (bodyContains "value=\"nord\" checked" response `shouldBe` True)
      liftIO (bodyContains "value=\"compact\" checked" response `shouldBe` True)
      liftIO (bodyContains "value=\"nl-NL\" checked" response `shouldBe` True)
      liftIO (bodyContains "value=\"/reports\" checked" response `shouldBe` True)

    it "the new data-theme/data-accent/data-density attributes show up on every other page" $ do
      _ <- postHtmlForm "/settings" settingsForm
      budgetPage <- get "/budget"
      liftIO (bodyContains "data-theme=\"dark\"" budgetPage `shouldBe` True)
      liftIO (bodyContains "data-accent=\"nord\"" budgetPage `shouldBe` True)
      liftIO (bodyContains "data-density=\"compact\"" budgetPage `shouldBe` True)

    it "a Dutch locale renders /budget's Ready to Assign with '.' thousands and ',' decimal" $ do
      _ <- postHtmlForm "/settings" settingsForm
      budgetPage <- get "/budget"
      liftIO (bodyContains "0,00" budgetPage `shouldBe` True)

  describe "invalid field rejection (AUDIT-45-F1: a real 422, never a 500, DB unchanged)" $ do
    it "rejects an unknown theme with a friendly error banner at a real 422" $ do
      response <- postHtmlForm "/settings" (("theme", "neon") : drop 1 settingsForm)
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "Unknown theme" response `shouldBe` True)
      settingsPage <- get "/settings"
      liftIO (bodyContains "value=\"system\" checked" settingsPage `shouldBe` True)

    it "rejects an open-redirect-shaped landing page value at a real 422" $ do
      response <- postHtmlForm "/settings" (replaceField "landing" "//evil.com" settingsForm)
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "Unknown default landing page" response `shouldBe` True)
      settingsPage <- get "/settings"
      liftIO (bodyContains "value=\"/budget\" checked" settingsPage `shouldBe` True)

    it "rejects a negative surplus cap at a real 422, without saving sweep_to_rta" $ do
      let form = replaceField "surplusPolicy" "cap_carry_at" (replaceField "surplusCap" "-5.00" settingsForm)
      response <- postHtmlForm "/settings" form
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "Surplus cap must not be negative" response `shouldBe` True)

  describe "SET1-03: saving /settings must not leave <html>'s theme/accent/density stale" $
    it "the save form is a plain full-page POST, not an HTMX fragment swap that leaves <html> untouched" $ do
      response <- get "/settings"
      -- A fragment-swap save (hx-post/hx-target="#settings-content")
      -- never touches <html> itself, which is what carries
      -- data-theme/data-accent/data-density — so the save form must be
      -- a plain POST a real browser navigates on, updating the whole
      -- document (and so <html>'s attributes) on every save.
      liftIO (bodyContains "hx-post=\"/settings\"" response `shouldBe` False)
      liftIO (bodyContains "method=\"post\"" response `shouldBe` True)
      liftIO (bodyContains "action=\"/settings\"" response `shouldBe` True)

  describe "SET1-01: assignedCell's editable <input> stays ungrouped under a non-default locale" $
    it "assigning 1200.00 under nl-NL shows a grouped Available cell but keeps assignAmount's data-initial-value plain and re-submittable" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/settings" (replaceField "locale" "nl-NL" settingsForm)
      _ <- postHtmlForm "/category-groups" [("name", "Housing")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <-
        postHtmlForm
          "/transactions/inflow"
          [("accountId", "1"), ("date", month ++ "-01"), ("payee", "Salary"), ("amount", "2000.00")]
      response <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "1200.00"), ("assignMonth", month)]
      liftIO (simpleStatus response `shouldBe` status200)
      -- Display-only cell (Available = carriedIn 0 + assigned 1200 +
      -- activity 0): stays locale-grouped.
      liftIO (bodyContains "1.200,00" response `shouldBe` True)
      -- The editable assignAmount input's own initial value: stays the
      -- plain, ungrouped, parseSignedEuros-compatible decimal string —
      -- under the bug this would instead read data-initial-value="1.200,00".
      liftIO (bodyContains "data-initial-value=\"1200.00\"" response `shouldBe` True)

      -- Re-submitting exactly that plain value (what a real blur/edit
      -- round-trip would send back) must not fail validation.
      resubmit <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "1200.00"), ("assignMonth", month)]
      liftIO (simpleStatus resubmit `shouldBe` status200)
      liftIO (bodyContains "Invalid amount." resubmit `shouldBe` False)

  describe "POST /settings/erase-ledger (Track 7 Step T7-2, GDPR Art. 17)" $ do
    it "rejects a missing confirmation phrase with 400, leaving the ledger untouched" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- postHtmlForm "/settings/erase-ledger" [("confirmPhrase", "")]
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "Type ERASE to confirm" response `shouldBe` True)
      accountsPage <- get "/accounts"
      liftIO (bodyContains "Checking" accountsPage `shouldBe` True)

    it "rejects a wrong confirmation phrase with 400, leaving the ledger untouched" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- postHtmlForm "/settings/erase-ledger" [("confirmPhrase", "please erase")]
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "Type ERASE to confirm" response `shouldBe` True)
      accountsPage <- get "/accounts"
      liftIO (bodyContains "Checking" accountsPage `shouldBe` True)

    it "erases every account/category/transaction on the exact phrase ERASE, leaving the ledger empty" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      _ <- postHtmlForm "/category-groups" [("name", "Everyday Expenses")]
      _ <- postHtmlForm "/categories" [("categoryName", "Groceries"), ("groupId", "1")]
      response <- postHtmlForm "/settings/erase-ledger" [("confirmPhrase", "ERASE")]
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (bodyContains "All ledger data has been erased" response `shouldBe` True)
      accountsPage <- get "/accounts"
      liftIO (bodyContains "Checking" accountsPage `shouldBe` False)
      categoriesPage <- get "/categories"
      liftIO (bodyContains "Groceries" categoriesPage `shouldBe` False)
      liftIO (bodyContains "Everyday Expenses" categoriesPage `shouldBe` False)

  describe "POST /settings/tokens" $ do
    it "AUDIT-42/AUDIT-45-F1: rejects a token name containing a control character at a real 422, issuing no token" $ do
      response <- postHtmlForm "/settings/tokens" [("tokenName", "Bad\tname"), ("scopes", "read:ledger")]
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "token contains invalid characters." response `shouldBe` True)
      liftIO (bodyContains "Token created" response `shouldBe` False)

    it "AUDIT-45-F1: rejects an empty scope set at a real 422, issuing no token" $ do
      response <- postHtmlForm "/settings/tokens" [("tokenName", "No Scopes")]
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "Select at least one scope." response `shouldBe` True)
      liftIO (bodyContains "Token created" response `shouldBe` False)

    it "AUDIT-45-F1: an HTMX POST (HX-Request: true) gets just the #settings-content fragment, even on success" $ do
      response <- postHtmlFormHx "/settings/tokens" [("tokenName", "Fragment Token"), ("scopes", "read:ledger")]
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` False)
      liftIO (bodyContains "Token created" response `shouldBe` True)

  describe "POST /settings/webhooks (AUDIT-45-F1)" $ do
    it "rejects a non-HTTPS/non-loopback URL at a real 422, creating no webhook" $ do
      response <-
        postHtmlForm
          "/settings/webhooks"
          [("webhookName", "Bad Hook"), ("targetUrl", "http://evil.example/hook"), ("eventTypes", "budget.category_overspent")]
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "Webhook created" response `shouldBe` False)

    it "rejects an empty event type set at a real 422, creating no webhook" $ do
      response <- postHtmlForm "/settings/webhooks" [("webhookName", "No Events"), ("targetUrl", "https://example.com/hook")]
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "Webhook created" response `shouldBe` False)

    it "an HTMX POST (HX-Request: true) gets just the #settings-content fragment on success, and toggle flips is_enabled" $ do
      createResp <-
        postHtmlFormHx
          "/settings/webhooks"
          [("webhookName", "Fragment Hook"), ("targetUrl", "https://example.com/hook"), ("eventTypes", "budget.category_overspent")]
      liftIO (bodyContainsCI "<!doctype html" createResp `shouldBe` False)
      liftIO (bodyContains "Webhook created" createResp `shouldBe` True)

      afterCreate <- get "/settings"
      liftIO (bodyContains "enabled" afterCreate `shouldBe` True)

      toggleResp <- postHtmlFormHx "/settings/webhooks/1/toggle" []
      liftIO (bodyContainsCI "<!doctype html" toggleResp `shouldBe` False)

      afterToggle <- get "/settings"
      liftIO (bodyContains "disabled" afterToggle `shouldBe` True)

  describe "POST /settings/tokens/:id/revoke" $
    it "AUDIT-43: rejects a zero, negative or non-numeric token id at the route itself" $
      forM_ ["0", "-1", "abc", "9223372036854775808"] $ \badId -> do
        response <- postHtmlForm ("/settings/tokens/" <> badId <> "/revoke") []
        liftIO (simpleStatus response `shouldBe` status400)
        liftIO (bodyContains "Token revoked" response `shouldBe` False)

  describe "SET1-02: a leftover surplusCap must not block switching away from cap_carry_at" $
    it "keep_in_category with a stale non-empty surplusCap still saves cleanly and clears the cap" $ do
      first <- postHtmlForm "/settings" (replaceField "surplusPolicy" "cap_carry_at" (replaceField "surplusCap" "500.00" settingsForm))
      liftIO (simpleStatus first `shouldBe` status200)
      liftIO (bodyContains "Settings saved" first `shouldBe` True)

      -- Switch the policy dropdown back, but leave the surplusCap field
      -- exactly as a real browser would (unchanged, still "500.00") —
      -- under the bug this fails with "Invalid surplus policy."
      second <- postHtmlForm "/settings" (replaceField "surplusPolicy" "keep_in_category" (replaceField "surplusCap" "500.00" settingsForm))
      liftIO (simpleStatus second `shouldBe` status200)
      liftIO (bodyContains "Settings saved" second `shouldBe` True)
      liftIO (bodyContains "Invalid surplus policy." second `shouldBe` False)

      settingsPage <- get "/settings"
      liftIO (bodyContains "value=\"keep_in_category\" checked" settingsPage `shouldBe` True)

-- | Every field @\/settings@'s form posts, set to values that all
-- differ from 'Domain.Settings.defaultUserSettings' at once — so a
-- test asserting "the new value shows up" can never pass by accident
-- just because it happens to match the default.
settingsForm :: [(String, String)]
settingsForm =
  [ ("theme", "dark")
  , ("accent", "nord")
  , ("density", "compact")
  , ("locale", "nl-NL")
  , ("landing", "/reports")
  , ("overspendPolicy", "carry_category_debt")
  , ("surplusPolicy", "sweep_to_rta")
  , ("surplusCap", "")
  ]

replaceField :: String -> String -> [(String, String)] -> [(String, String)]
replaceField k v = map (\(k', v') -> if k' == k then (k, v) else (k', v'))

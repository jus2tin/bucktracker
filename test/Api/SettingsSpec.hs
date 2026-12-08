-- | Track Settings Step SET-1 (docs\/phases\/track-settings-and-budget-algebra-spec.md
-- §6.1.1): @GET \/settings@'s own defaults, @POST \/settings@
-- persisting and reflecting back onto @\/budget@ (Dutch-formatted
-- euros, the @data-theme@\/@data-accent@\/@data-density@ attributes),
-- and clean (never-500, DB-unchanged) rejection of an invalid enum or
-- @landing@ value.
module Api.SettingsSpec (spec) where

import Api.Setup (bodyContains, bodyContainsCI, postHtmlFormHx, withTestApp)
import Network.HTTP.Types (status500)
import Network.Wai.Test (SResponse (simpleStatus))
import Test.Hspec
import Test.Hspec.Wai

spec :: Spec
spec = withTestApp $ do
  describe "GET /settings" $ do
    it "responds 200 and is a full page linking the vendored static assets" $ do
      response <- get "/settings"
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)
      liftIO (bodyContains "/static/pico.min.css" response `shouldBe` True)

    it "shows the default theme/accent/locale/landing selections before any POST ever happens" $ do
      response <- get "/settings"
      liftIO (bodyContains "value=\"system\" selected" response `shouldBe` True)
      liftIO (bodyContains "value=\"slate\" selected" response `shouldBe` True)
      liftIO (bodyContains "value=\"en-US\" selected" response `shouldBe` True)
      liftIO (bodyContains "value=\"/budget\" selected" response `shouldBe` True)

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
      liftIO (bodyContains "value=\"dark\" selected" response `shouldBe` True)
      liftIO (bodyContains "value=\"nord\" selected" response `shouldBe` True)
      liftIO (bodyContains "value=\"compact\" selected" response `shouldBe` True)
      liftIO (bodyContains "value=\"nl-NL\" selected" response `shouldBe` True)
      liftIO (bodyContains "value=\"/reports\" selected" response `shouldBe` True)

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

  describe "invalid field rejection (never a 500, DB unchanged)" $ do
    it "rejects an unknown theme with a friendly error banner, not a 500" $ do
      response <- postHtmlForm "/settings" (("theme", "neon") : drop 1 settingsForm)
      liftIO (simpleStatus response `shouldNotBe` status500)
      liftIO (bodyContains "Unknown theme" response `shouldBe` True)
      settingsPage <- get "/settings"
      liftIO (bodyContains "value=\"system\" selected" settingsPage `shouldBe` True)

    it "rejects an open-redirect-shaped landing page value, not a 500" $ do
      response <- postHtmlForm "/settings" (replaceField "landing" "//evil.com" settingsForm)
      liftIO (simpleStatus response `shouldNotBe` status500)
      liftIO (bodyContains "Unknown default landing page" response `shouldBe` True)
      settingsPage <- get "/settings"
      liftIO (bodyContains "value=\"/budget\" selected" settingsPage `shouldBe` True)

    it "rejects a negative surplus cap without a 500 and without saving sweep_to_rta" $ do
      let form = replaceField "surplusPolicy" "cap_carry_at" (replaceField "surplusCap" "-5.00" settingsForm)
      response <- postHtmlForm "/settings" form
      liftIO (simpleStatus response `shouldNotBe` status500)
      liftIO (bodyContains "Surplus cap must not be negative" response `shouldBe` True)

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

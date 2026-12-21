-- | UX-P1: proves 'Api.View.Common.runView' actually drives a
-- 'Api.View.Common.View' off its ambient 'Api.View.Common.RenderCtx' —
-- 'Api.View.Common.askLocale' changes 'Domain.Settings.formatMoney'’s
-- own grouping\/decimal separators (@en-US@ vs @nl-NL@) and
-- 'Api.View.Common.askCsrf' lands inside a rendered 'Api.Html.csrfForm_'
-- — with neither ever threaded into the probed 'Api.View.Common.View'
-- as an explicit argument.
module Api.View.CommonSpec (spec) where

import Data.Text.Lazy (unpack)
import Lucid (renderText, toHtml)
import Lucid.Base (relaxHtmlT)

import Api.Assets (emptyAssetManifest)
import Api.Middleware (CsrfToken (CsrfToken))
import Api.View.Common
  ( RenderCtx (..)
  , View
  , archiveToggleButton
  , askLocale
  , runView
  )
import Domain.Settings (NumberLocale (LocaleEnUs, LocaleNl), UserSettings (numberLocale), defaultUserSettings, formatMoney)
import Domain.Types (cents)
import Test.Hspec

ctxWithLocale :: NumberLocale -> RenderCtx
ctxWithLocale locale =
  RenderCtx
    { csrf = CsrfToken "unit-test-csrf-token"
    , manifest = emptyAssetManifest
    , settings = defaultUserSettings {numberLocale = locale}
    }

-- | A minimal 'View' whose only input is its ambient 'RenderCtx' —
-- proving 'runView' drives 'formatMoney' purely off 'askLocale',
-- without 'NumberLocale' ever appearing as this probe's own argument.
amountProbe :: View
amountProbe = do
  locale <- askLocale
  relaxHtmlT (toHtml (formatMoney locale (cents 123456)))

render :: RenderCtx -> View -> String
render ctx v = unpack (renderText (runView ctx v))

spec :: Spec
spec = do
  describe "runView / askLocale" $
    it "formats via the ambient NumberLocale, never an explicit argument" $ do
      render (ctxWithLocale LocaleEnUs) amountProbe `shouldBe` "1,234.56"
      render (ctxWithLocale LocaleNl) amountProbe `shouldBe` "1.234,56"

  describe "runView / askCsrf" $
    it "embeds the ambient CsrfToken inside csrfForm_, never an explicit argument" $
      render (ctxWithLocale LocaleEnUs) (archiveToggleButton "/accounts/1" "#accounts-content" False "Archive this?")
        `shouldContain` "value=\"unit-test-csrf-token\""

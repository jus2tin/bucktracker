-- | Track Settings Step SET-1: 'Db.Settings''s own cold-start default
-- and update\/read-back round-trip. AUDIT-36 sealed
-- 'Domain.Settings.CapCarryAt' to a read-only pattern (only
-- 'Domain.Settings.mkSurplusPolicy' can build a capped
-- 'Domain.Settings.SurplusPolicy'), so the negative-cap-via-hand-built-value
-- this module used to defend against at the Db boundary is no longer
-- expressible at all outside "Domain.Settings" — the
-- 'Db.Settings.updateUserSettings' re-validation this module exercised
-- stays in place as defense in depth, but there is no longer a way to
-- construct the malicious input a test here could pass it.
module Db.SettingsSpec (spec) where

import Db.Settings (getUserSettings, updateUserSettings)
import Db.Setup (withTestDbConn)
import Domain.Settings
  ( AccentPalette (AccentNord)
  , DefaultLanding (LandingReports)
  , NumberLocale (LocaleNl)
  , OverspendPolicy (CarryCategoryDebt)
  , SurplusPolicy (SweepToRta)
  , ThemeMode (ThemeDark)
  , UiDensity (DensityCompact)
  , UserSettings (..)
  , defaultUserSettings
  )
import Test.Hspec

-- | A settings value that differs from 'defaultUserSettings' in every
-- field — used to tell "the write actually happened" apart from "the
-- read just always returns the default".
customSettings :: UserSettings
customSettings =
  UserSettings
    { themeMode = ThemeDark
    , accentPalette = AccentNord
    , uiDensity = DensityCompact
    , numberLocale = LocaleNl
    , defaultLanding = LandingReports
    , defaultOverspendPolicy = CarryCategoryDebt
    , defaultSurplusPolicy = SweepToRta
    }

spec :: Spec
spec = around withTestDbConn $ do
  describe "getUserSettings (cold start, TF2-01-style default)" $
    it "returns defaultUserSettings before any row has ever been written" $ \conn -> do
      settings <- getUserSettings conn
      settings `shouldBe` defaultUserSettings

  describe "updateUserSettings / getUserSettings (write, then read back)" $ do
    it "a write is visible on the very next read, unchanged" $ \conn -> do
      result <- updateUserSettings conn customSettings
      result `shouldBe` Right ()
      settings <- getUserSettings conn
      settings `shouldBe` customSettings

    it "a second write overwrites the first rather than inserting a second row" $ \conn -> do
      _ <- updateUserSettings conn customSettings
      _ <- updateUserSettings conn defaultUserSettings { themeMode = ThemeDark }
      settings <- getUserSettings conn
      settings.themeMode `shouldBe` ThemeDark
      settings.accentPalette `shouldBe` defaultUserSettings.accentPalette

-- | Track Settings Step SET-1: 'Db.Settings''s own cold-start default,
-- update\/read-back round-trip, and defensive re-validation of a
-- 'Domain.Settings.SurplusPolicy' built by hand (bypassing
-- 'Domain.Settings.mkSurplusPolicy') rather than through
-- 'Api.Settings.updateSettingsHandler''s own validated path.
module Db.SettingsSpec (spec) where

import Db.Settings (getUserSettings, updateUserSettings)
import Db.Setup (withTestDbConn)
import Domain.Error (DomainError (SurplusCapMustBeNonNegative))
import Domain.Settings
  ( AccentPalette (AccentNord)
  , DefaultLanding (LandingReports)
  , NumberLocale (LocaleNl)
  , OverspendPolicy (CarryCategoryDebt)
  , SurplusPolicy (CapCarryAt, SweepToRta)
  , ThemeMode (ThemeDark)
  , UiDensity (DensityCompact)
  , UserSettings (..)
  , defaultUserSettings
  )
import Domain.Types (cents)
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

  describe "updateUserSettings (defensive re-validation, AUDIT-29-style)" $ do
    it "rejects a hand-built CapCarryAt with a negative cap, without touching the stored row" $ \conn -> do
      let corrupt = customSettings { defaultSurplusPolicy = CapCarryAt (cents (-500)) }
      result <- updateUserSettings conn corrupt
      result `shouldBe` Left SurplusCapMustBeNonNegative
      settings <- getUserSettings conn
      settings `shouldBe` defaultUserSettings

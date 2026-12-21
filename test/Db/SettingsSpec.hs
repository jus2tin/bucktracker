-- | Track Settings Step SET-1: 'Db.Settings'’s own cold-start default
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

import Control.Exception (try)
import Database.SQLite.Simple (execute_, open)
import Db.Error (CorruptDatabaseRow (..))
import Db.Handle (DbConn, wrapDbConn)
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
spec = do
  corruptUserSettingsSpec
  around withTestDbConn settingsRoundTripSpec

settingsRoundTripSpec :: SpecWith DbConn
settingsRoundTripSpec = do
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

-- | AUDIT-46 item 4 (AUDIT-45-F3's own leftover): the real
-- @user_settings@ migration's composite @CHECK@ (a @cap_carry_at@ row
-- must carry a non-negative cap) makes this pairing unreachable through
-- the real schema, same reasoning as "Db.CategorySpec"'s own
-- @corruptCategorySurplusSpec@ — so this builds its own ad-hoc,
-- @CHECK@-free table to simulate a future migration relaxing it, or a
-- maintenance script writing a bad row directly, same trick
-- "Db.TransactionSpec"'s own @corruptRowSpec@ uses.
corruptUserSettingsSpec :: Spec
corruptUserSettingsSpec =
  describe "assembleUserSettings (unreachable-through-the-real-schema surplus pairing)" $
    it "throws CorruptDatabaseRow { table = \"user_settings\" } on (default_surplus_policy = 'cap_carry_at', default_surplus_cap_cents = -1)" $ do
      conn <- open ":memory:"
      execute_
        conn
        "CREATE TABLE user_settings \
        \(id INTEGER PRIMARY KEY, theme_mode TEXT NOT NULL, accent_palette TEXT NOT NULL, ui_density TEXT NOT NULL, \
        \number_locale TEXT NOT NULL, default_landing TEXT NOT NULL, default_overspend_policy TEXT NOT NULL, \
        \default_surplus_policy TEXT NOT NULL, default_surplus_cap_cents INTEGER)"
      execute_
        conn
        "INSERT INTO user_settings (id, theme_mode, accent_palette, ui_density, number_locale, default_landing, \
        \default_overspend_policy, default_surplus_policy, default_surplus_cap_cents) \
        \VALUES (1, 'system', 'slate', 'comfortable', 'en-US', '/budget', 'strict_rta_reset', 'cap_carry_at', -1)"
      result <- try (getUserSettings (wrapDbConn conn)) :: IO (Either CorruptDatabaseRow UserSettings)
      result `shouldSatisfy` isLeftCorruptOn "user_settings"
  where
    isLeftCorruptOn expectedTable (Left err) = err.table == expectedTable
    isLeftCorruptOn _ (Right _)              = False

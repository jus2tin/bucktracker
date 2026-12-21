-- | Track Settings, Step SET-1: the @user_settings@ singleton (migration
-- @0009_user_settings.sql@) — read with a plain in-memory default on a
-- cold start (never a write, matching Track F's own TF2-01 lesson:
-- unlike 'Db.Forecast.ensureBaselineScenario', nothing else references
-- this row by foreign key, so there's nothing a missing row could ever
-- break), and written only by 'updateUserSettings'.
module Db.Settings
  ( getUserSettings
  , getUserSettingsTx
  , updateUserSettings
  ) where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Database.SQLite.Simple ((:.) (..))

import qualified Db.Error as DbErr
import Db.Field ()
import Db.Handle (DbConn)
import Db.Sql (executeWrite, queryRead_, sqlQuery_)
import Db.Tx (ReadTx, withWriteTxE)
import Domain.Error (DomainError)
import Domain.Settings
  ( AccentPalette
  , DefaultLanding
  , NumberLocale
  , OverspendPolicy
  , ThemeMode
  , UiDensity
  , UserSettings (..)
  , defaultUserSettings
  , mkSurplusPolicy
  , surplusPolicyCap
  , surplusPolicyTag
  )
import Domain.Types (cents)

-- | @user_settings@'s own row, pinned at @id = 1@ — see the module
-- header. Reading this is a single, lockless @SELECT@: a plain
-- @GET \/settings@ (or any other page, which also needs this for
-- 'Api.Html.pageShell') never takes SQLite's write lock just to
-- discover there's nothing to seed.
getUserSettings :: DbConn -> IO UserSettings
getUserSettings dbConn = do
  rows <-
    sqlQuery_
      dbConn
      "SELECT theme_mode, accent_palette, ui_density, number_locale, default_landing, \
        \default_overspend_policy, default_surplus_policy, default_surplus_cap_cents \
        \FROM user_settings WHERE id = 1"
  maybe (pure defaultUserSettings) assembleUserSettings (listToMaybe rows)

-- | Like 'getUserSettings', scoped to an open 'Db.Tx.ReadTx' (AUDIT-39)
-- — so a caller folding this into a larger snapshot (e.g.
-- 'Db.Budget.loadBudgetHistorySnapshotTx') never pays for a second,
-- separate pool round-trip just for this one lockless row.
getUserSettingsTx :: ReadTx -> IO UserSettings
getUserSettingsTx tx = do
  rows <-
    queryRead_
      tx
      "SELECT theme_mode, accent_palette, ui_density, number_locale, default_landing, \
        \default_overspend_policy, default_surplus_policy, default_surplus_cap_cents \
        \FROM user_settings WHERE id = 1"
  maybe (pure defaultUserSettings) assembleUserSettings (listToMaybe rows)

-- | Plain row shape of the @user_settings@ table — every column but
-- the surplus tag\/cap pair already round-trips through its own
-- 'Db.Field.TextEnum' instance; the cap pair instead goes through
-- 'Domain.Settings.mkSurplusPolicy' (its tag and payload are coupled, not
-- independently valid), mirroring 'Db.Forecast.assembleAction'.
type RawUserSettingsRow =
  (ThemeMode, AccentPalette, UiDensity, NumberLocale, DefaultLanding)
    :. (OverspendPolicy, Text, Maybe Int64)

-- | Re-validates a @(tag, cap)@ pair migration @0009_user_settings.sql@'s
-- own @CHECK@ should already rule out for a row this application wrote
-- (same reasoning as 'Db.Field.AsTextEnum'’s own defense-in-depth
-- re-validation on the way back out of storage) — only ever throws
-- 'Db.Error.CorruptDatabaseRow' (AUDIT-45: this used to silently fall
-- back to 'defaultUserSettings'’s own surplus policy instead).
assembleUserSettings :: RawUserSettingsRow -> IO UserSettings
assembleUserSettings ((theme, accent, density, locale, landing) :. (overspend, surplusTag, mCapRaw)) = do
  resolvedSurplus <-
    DbErr.requireRight "user_settings" (Just 1) "default_surplus_policy/default_surplus_cap_cents" $
      mkSurplusPolicy surplusTag (cents <$> mCapRaw)
  pure
    UserSettings
      { themeMode = theme
      , accentPalette = accent
      , uiDensity = density
      , numberLocale = locale
      , defaultLanding = landing
      , defaultOverspendPolicy = overspend
      , defaultSurplusPolicy = resolvedSurplus
      }

-- | Upserts the singleton row — 'Either' 'Domain.Error.DomainError' per CLAUDE.md's
-- own write-path convention, even though every field but the surplus
-- cap is already a type-safe enum by the time this is called
-- ('Api.Settings.updateSettingsHandler' resolves every other field via
-- a friendly 'Api.Form.hoistMaybe' first): re-validates the cap
-- defensively, the same stance 'Db.Field.AsTextEnum'\/'Domain.Iban.Iban'’s
-- @FromField@ instance already take on the way back out of storage.
updateUserSettings :: DbConn -> UserSettings -> IO (Either DomainError ())
updateUserSettings conn settings = withWriteTxE conn $ \tx -> do
  validatedSurplus <-
    either throwError pure (mkSurplusPolicy (surplusPolicyTag settings.defaultSurplusPolicy) (surplusPolicyCap settings.defaultSurplusPolicy))
  liftIO $
    executeWrite
      tx
      "INSERT INTO user_settings \
        \(id, theme_mode, accent_palette, ui_density, number_locale, default_landing, \
          \default_overspend_policy, default_surplus_policy, default_surplus_cap_cents) \
        \VALUES (1, ?, ?, ?, ?, ?, ?, ?, ?) \
        \ON CONFLICT(id) DO UPDATE SET \
          \theme_mode = excluded.theme_mode, \
          \accent_palette = excluded.accent_palette, \
          \ui_density = excluded.ui_density, \
          \number_locale = excluded.number_locale, \
          \default_landing = excluded.default_landing, \
          \default_overspend_policy = excluded.default_overspend_policy, \
          \default_surplus_policy = excluded.default_surplus_policy, \
          \default_surplus_cap_cents = excluded.default_surplus_cap_cents"
      ( (settings.themeMode, settings.accentPalette, settings.uiDensity, settings.numberLocale)
          :. (settings.defaultLanding, settings.defaultOverspendPolicy, surplusPolicyTag validatedSurplus, surplusPolicyCap validatedSurplus)
      )

-- Track Settings, Step SET-1: user-controlled presentation/locale
-- settings, plus the default rollover policy choices Step SET-2's
-- parametric rollover algebra will read per category
-- (docs/phases/track-settings-and-budget-algebra-spec.md §2.3).
--
-- Singleton table: `id` is pinned to 1 by its own CHECK, same idea as
-- a one-row config table. No seed row here — unlike
-- forecast_scenarios' baseline (Track F), nothing else references this
-- row by foreign key, so there is nothing a missing row could ever
-- break: Db.Settings.getUserSettings falls back to
-- Domain.Settings.defaultUserSettings in plain Haskell when the table
-- is empty, and only a real `POST /settings` ever writes to it
-- (TF2-01's lesson applied one step further: a normal `GET` here never
-- even needs to check whether a row exists, let alone insert one).
--
-- No `PRAGMA foreign_keys = ON;` here: Db.Pool.openConfigured already
-- sets it on every connection (see 0006_ux_ordering_and_reconciled_at.sql).

CREATE TABLE user_settings (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  theme_mode TEXT NOT NULL CHECK (theme_mode IN ('system', 'light', 'dark')),
  accent_palette TEXT NOT NULL CHECK (accent_palette IN ('slate', 'emerald', 'nord', 'amber', 'contrast')),
  ui_density TEXT NOT NULL CHECK (ui_density IN ('comfortable', 'compact')),
  number_locale TEXT NOT NULL CHECK (number_locale IN ('nl-NL', 'en-US')),
  default_landing TEXT NOT NULL CHECK (default_landing IN ('/budget', '/transactions', '/reports', '/forecast')),
  default_overspend_policy TEXT NOT NULL CHECK (default_overspend_policy IN ('strict_rta_reset', 'carry_category_debt')),
  default_surplus_policy TEXT NOT NULL CHECK (default_surplus_policy IN ('keep_in_category', 'sweep_to_rta', 'cap_carry_at')),
  default_surplus_cap_cents INTEGER,
  CHECK (
    (default_surplus_policy = 'cap_carry_at' AND default_surplus_cap_cents IS NOT NULL AND default_surplus_cap_cents >= 0) OR
    (default_surplus_policy != 'cap_carry_at' AND default_surplus_cap_cents IS NULL)
  )
);

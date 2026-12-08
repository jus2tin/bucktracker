-- Track Settings, Step SET-2: per-category rollover policy overrides
-- (docs/phases/track-settings-and-budget-algebra-spec.md §3).
--
-- All three columns are nullable: NULL means "fall back to
-- Domain.Settings.UserSettings's own default_overspend_policy/
-- default_surplus_policy" (see Domain.Budget.effectivePolicy) — a
-- category only ever carries an override once a user explicitly sets
-- one via /budget's category row actions.
--
-- The surplus_policy/surplus_cap_cents coupling (a cap is set if and
-- only if the tag is 'cap_carry_at') needs a cross-column CHECK, which
-- SQLite's ALTER TABLE ADD COLUMN cannot express directly (a column
-- added this way may only reference itself in its own CHECK) — enforced
-- here as BEFORE INSERT/UPDATE triggers instead, the same pattern
-- migrations/0005_schema_check_constraints.sql already uses for
-- retrofitting a cross-column invariant onto an existing table.
--
-- No `PRAGMA foreign_keys = ON;` here: Db.Pool.openConfigured already
-- sets it on every connection (see 0006_ux_ordering_and_reconciled_at.sql).

ALTER TABLE categories ADD COLUMN overspend_policy TEXT
  CHECK (overspend_policy IS NULL OR overspend_policy IN ('strict_rta_reset', 'carry_category_debt'));

ALTER TABLE categories ADD COLUMN surplus_policy TEXT
  CHECK (surplus_policy IS NULL OR surplus_policy IN ('keep_in_category', 'sweep_to_rta', 'cap_carry_at'));

ALTER TABLE categories ADD COLUMN surplus_cap_cents INTEGER;

CREATE TRIGGER trg_categories_surplus_cap_insert
BEFORE INSERT ON categories
WHEN NOT (
  (NEW.surplus_policy = 'cap_carry_at' AND NEW.surplus_cap_cents IS NOT NULL AND NEW.surplus_cap_cents >= 0)
  OR (COALESCE(NEW.surplus_policy, '') != 'cap_carry_at' AND NEW.surplus_cap_cents IS NULL)
)
BEGIN
    SELECT RAISE(ABORT, 'categories.surplus_cap_cents must be set (>= 0) exactly when surplus_policy = cap_carry_at');
END;

CREATE TRIGGER trg_categories_surplus_cap_update
BEFORE UPDATE ON categories
WHEN NOT (
  (NEW.surplus_policy = 'cap_carry_at' AND NEW.surplus_cap_cents IS NOT NULL AND NEW.surplus_cap_cents >= 0)
  OR (COALESCE(NEW.surplus_policy, '') != 'cap_carry_at' AND NEW.surplus_cap_cents IS NULL)
)
BEGIN
    SELECT RAISE(ABORT, 'categories.surplus_cap_cents must be set (>= 0) exactly when surplus_policy = cap_carry_at');
END;

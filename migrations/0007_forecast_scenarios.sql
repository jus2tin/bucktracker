-- Track F, Step F-1: saved forecast scenarios, their planned events,
-- Track E recurring-rule overrides, and per-account growth/interest
-- rates (docs/phases/track-f-projections-spec.md §4).
--
-- No `PRAGMA foreign_keys = ON;` here: Db.Pool.openConfigured already
-- sets it on every connection (see 0006_ux_ordering_and_reconciled_at.sql).

CREATE TABLE forecast_scenarios (
    id                    INTEGER PRIMARY KEY,
    name                  TEXT NOT NULL UNIQUE,
    is_baseline           INTEGER NOT NULL DEFAULT 0 CHECK (is_baseline IN (0, 1)),
    exclude_discretionary INTEGER NOT NULL DEFAULT 0 CHECK (exclude_discretionary IN (0, 1)),
    created_at            TEXT NOT NULL,
    archived_at           TEXT
);

CREATE TABLE forecast_events (
    id                     INTEGER PRIMARY KEY,
    scenario_id            INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    name                   TEXT NOT NULL CHECK (length(trim(name)) > 0),
    account_id             INTEGER NOT NULL REFERENCES accounts (id),
    kind                   TEXT NOT NULL CHECK (kind IN ('inflow', 'expense', 'transfer')),
    category_id            INTEGER REFERENCES categories (id),
    counterpart_account_id INTEGER REFERENCES accounts (id),
    amount                 INTEGER NOT NULL CHECK (amount > 0),
    cadence                TEXT NOT NULL CHECK (cadence IN ('once', 'monthly', 'quarterly', 'annual')),
    start_date             TEXT NOT NULL,
    end_date               TEXT CHECK (end_date IS NULL OR end_date >= start_date),
    expected_day           INTEGER NOT NULL CHECK (expected_day BETWEEN 1 AND 31),
    CHECK (
        (kind = 'inflow'      AND category_id IS NULL     AND counterpart_account_id IS NULL)
        OR (kind = 'expense'  AND category_id IS NOT NULL AND counterpart_account_id IS NULL)
        OR (kind = 'transfer' AND category_id IS NULL     AND counterpart_account_id IS NOT NULL AND counterpart_account_id != account_id)
    )
);

CREATE INDEX idx_forecast_events_scenario_id ON forecast_events (scenario_id);

CREATE TABLE forecast_rule_overrides (
    scenario_id       INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    recurring_rule_id INTEGER NOT NULL REFERENCES recurring_rules (id) ON DELETE CASCADE,
    is_paused         INTEGER NOT NULL DEFAULT 0 CHECK (is_paused IN (0, 1)),
    override_amount   INTEGER CHECK (override_amount IS NULL OR override_amount > 0),
    PRIMARY KEY (scenario_id, recurring_rule_id)
);

CREATE TABLE forecast_account_rates (
    scenario_id    INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    account_id     INTEGER NOT NULL REFERENCES accounts (id) ON DELETE CASCADE,
    annual_rate_bp INTEGER NOT NULL CHECK (annual_rate_bp BETWEEN -5000 AND 5000),
    PRIMARY KEY (scenario_id, account_id)
);

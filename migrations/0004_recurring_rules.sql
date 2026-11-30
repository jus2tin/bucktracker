-- Phase 2, Track E: recurring obligations & sinking funds.
--
-- Deliberately outside transactions/transaction_lines (DECISIONS.md
-- §10): a recurring_rules row only tells the one-click funding plan
-- how much a category's assignment should be this month — it never
-- becomes a phantom transaction. Numbered 0004 so Track F's
-- 0005_forecast_scenarios.sql (which references recurring_rules) can
-- follow it in sequence.

PRAGMA foreign_keys = ON;

CREATE TABLE recurring_rules (
    id                  INTEGER PRIMARY KEY AUTOINCREMENT,
    name                TEXT NOT NULL CHECK (length(trim(name)) > 0),
    payee_match         TEXT NOT NULL CHECK (length(trim(payee_match)) > 0),
    target_category_id  INTEGER NOT NULL REFERENCES categories(id) ON DELETE RESTRICT,
    amount              INTEGER NOT NULL CHECK (amount > 0),
    cadence             TEXT NOT NULL CHECK (cadence IN ('monthly', 'quarterly', 'annual')),
    expected_day        INTEGER NOT NULL CHECK (expected_day BETWEEN 1 AND 31),
    anchor_month        INTEGER CHECK (
        (cadence = 'monthly' AND anchor_month IS NULL)
        OR (cadence IN ('quarterly', 'annual') AND anchor_month BETWEEN 1 AND 12)
    ),
    is_fixed_obligation INTEGER NOT NULL CHECK (is_fixed_obligation IN (0, 1)),
    archived_at         TEXT
);

CREATE INDEX idx_recurring_rules_active_cat
    ON recurring_rules (archived_at, target_category_id);

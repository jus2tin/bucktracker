-- Track G, Step G-2: persistent payee auto-categorization rules
-- (docs/phases/track-g-daily-driver-polish-spec.md §3.1).
--
-- No `PRAGMA foreign_keys = ON;` here: Db.Pool.openConfigured already
-- sets it on every connection (see 0006_ux_ordering_and_reconciled_at.sql).

CREATE TABLE payee_rules (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  pattern TEXT NOT NULL CHECK (length(trim(pattern)) > 0 AND length(pattern) <= 120),
  match_mode TEXT NOT NULL CHECK (match_mode IN ('contains', 'exact', 'prefix')),
  action_kind TEXT NOT NULL CHECK (action_kind IN ('category', 'inflow', 'transfer')),
  target_category_id INTEGER REFERENCES categories(id) ON DELETE RESTRICT,
  target_account_id INTEGER REFERENCES accounts(id) ON DELETE RESTRICT,
  priority INTEGER NOT NULL DEFAULT 100,
  archived_at TEXT,
  CHECK (
    (action_kind = 'category' AND target_category_id IS NOT NULL AND target_account_id IS NULL) OR
    (action_kind = 'transfer' AND target_account_id IS NOT NULL AND target_category_id IS NULL) OR
    (action_kind = 'inflow'   AND target_category_id IS NULL AND target_account_id IS NULL)
  )
);

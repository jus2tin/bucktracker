-- Track Settings, Step SET-3: category targets/goals
-- (docs/phases/track-settings-and-budget-algebra-spec.md §4).
--
-- One optional goal per category: a 1:1 envelope target, keyed
-- directly on category_id (never its own surrogate id) so a category
-- can carry at most one goal at a time — setting a new one is a plain
-- upsert, never a second row to clean up first. ON DELETE CASCADE
-- mirrors every other per-category child row (e.g.
-- recurring_rules.target_category_id), so deleting a category can
-- never leave an orphaned goal behind (categories are soft-deleted via
-- archived_at in practice, but the FK stays correct either way).
--
-- The (goal_kind, target_year, target_month) coupling mirrors
-- recurring_rules.anchor_month's own (cadence, anchor_month) CHECK
-- (migrations/0004_recurring_rules.sql): target_year/target_month are
-- set if and only if goal_kind = 'target_by_month' — a plain CHECK
-- suffices here (unlike migrations/0010's trigger-based retrofit)
-- because this is a fresh CREATE TABLE, not a column ALTER'd onto an
-- existing one. Matches docs/phases/schema-squash-v1-spec.md's
-- pre-squash shape exactly, so the later v1 squash carries this table
-- over unchanged (just adding STRICT/WITHOUT ROWID).

PRAGMA foreign_keys = ON;

CREATE TABLE category_goals (
    category_id  INTEGER PRIMARY KEY REFERENCES categories(id) ON DELETE CASCADE,
    goal_kind    TEXT    NOT NULL CHECK (goal_kind IN ('monthly_funding', 'target_balance', 'target_by_month')),
    target_cents INTEGER NOT NULL CHECK (target_cents > 0),
    target_year  INTEGER CHECK (target_year IS NULL OR target_year BETWEEN 1900 AND 2200),
    target_month INTEGER CHECK (target_month IS NULL OR target_month BETWEEN 1 AND 12),
    CHECK (
        (goal_kind = 'target_by_month' AND target_year IS NOT NULL AND target_month IS NOT NULL)
        OR (goal_kind != 'target_by_month' AND target_year IS NULL AND target_month IS NULL)
    )
);

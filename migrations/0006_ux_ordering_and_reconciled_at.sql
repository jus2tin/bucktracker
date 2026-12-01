-- Track UX, Step UX-1: category/category-group display ordering and
-- account reconciliation timestamp persistence
-- (docs/phases/phase-02-hardening-and-forecasting.md lines 205-266).
--
-- No `PRAGMA foreign_keys = ON;` here: Db.Pool.openConfigured already
-- sets it on every connection, so repeating it per-migration (as 0001
-- and 0004 did) is a no-op (see 0005_schema_check_constraints.sql).

ALTER TABLE category_groups ADD COLUMN sort_order INTEGER NOT NULL DEFAULT 0;
ALTER TABLE categories ADD COLUMN sort_order INTEGER NOT NULL DEFAULT 0;
ALTER TABLE accounts ADD COLUMN last_reconciled_at TEXT;

-- Backfill: every already-existing row keeps a stable, unique ordering
-- (its own id) from the moment this migration lands, instead of every
-- row colliding at the column's own DEFAULT 0 until the first manual
-- reorder.
UPDATE category_groups SET sort_order = id;
UPDATE categories SET sort_order = id;

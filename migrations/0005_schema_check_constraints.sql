-- Phase 2, Wave 3 (AUDIT-32): schema check-constraint hygiene.
--
-- 0001_initial.sql shipped without a few invariants that the Haskell
-- domain layer already enforces in its smart constructors
-- (Domain.Validation.mkNonEmptyName, Domain.Types.mkYearMonth,
-- Domain.Transaction's transfer-leg construction) but that the schema
-- itself never checked — meaning a bug anywhere else that writes SQL
-- directly (a future migration, a manual fixup, a bypassed code path)
-- could still slip an illegal row past the type system entirely.
--
-- 0001-0004 are already-shipped migrations tracked by filename in
-- schema_migrations, so they're frozen: these invariants have to be
-- added here, after the fact. A CHECK constraint can't be added to an
-- existing SQLite table without a full table rebuild (new table, copy
-- rows, drop, rename), and applyMigration runs each file inside
-- BEGIN IMMEDIATE -- doing that rebuild there risks the FK/cascade
-- behaviour on every table that references these (category_groups,
-- categories, transactions all have dependents). Triggers give the same
-- enforcement without ever touching the existing table definitions.
--
-- No `PRAGMA foreign_keys = ON;` here: Db.Pool.openConfigured already
-- sets it on every connection, so repeating it per-migration (as 0001
-- and 0004 did) is a no-op.

-- accounts.name / category_groups.name / categories.name: non-empty
-- after trimming. Mirrors Domain.Validation's own non-empty-name rule.
CREATE TRIGGER trg_accounts_name_not_empty_insert
BEFORE INSERT ON accounts
WHEN length(trim(NEW.name, char(9, 10, 13, 32))) = 0
BEGIN
    SELECT RAISE(ABORT, 'accounts.name must not be empty or whitespace-only');
END;

CREATE TRIGGER trg_accounts_name_not_empty_update
BEFORE UPDATE ON accounts
WHEN length(trim(NEW.name, char(9, 10, 13, 32))) = 0
BEGIN
    SELECT RAISE(ABORT, 'accounts.name must not be empty or whitespace-only');
END;

CREATE TRIGGER trg_category_groups_name_not_empty_insert
BEFORE INSERT ON category_groups
WHEN length(trim(NEW.name, char(9, 10, 13, 32))) = 0
BEGIN
    SELECT RAISE(ABORT, 'category_groups.name must not be empty or whitespace-only');
END;

CREATE TRIGGER trg_category_groups_name_not_empty_update
BEFORE UPDATE ON category_groups
WHEN length(trim(NEW.name, char(9, 10, 13, 32))) = 0
BEGIN
    SELECT RAISE(ABORT, 'category_groups.name must not be empty or whitespace-only');
END;

CREATE TRIGGER trg_categories_name_not_empty_insert
BEFORE INSERT ON categories
WHEN length(trim(NEW.name, char(9, 10, 13, 32))) = 0
BEGIN
    SELECT RAISE(ABORT, 'categories.name must not be empty or whitespace-only');
END;

CREATE TRIGGER trg_categories_name_not_empty_update
BEFORE UPDATE ON categories
WHEN length(trim(NEW.name, char(9, 10, 13, 32))) = 0
BEGIN
    SELECT RAISE(ABORT, 'categories.name must not be empty or whitespace-only');
END;

-- assignments.year: keep it inside a sane calendar range, matching the
-- bound Domain.Types now enforces on dayToYearMonth (AUDIT-29).
CREATE TRIGGER trg_assignments_year_range_insert
BEFORE INSERT ON assignments
WHEN NEW.year NOT BETWEEN 1900 AND 2200
BEGIN
    SELECT RAISE(ABORT, 'assignments.year must be between 1900 and 2200');
END;

CREATE TRIGGER trg_assignments_year_range_update
BEFORE UPDATE ON assignments
WHEN NEW.year NOT BETWEEN 1900 AND 2200
BEGIN
    SELECT RAISE(ABORT, 'assignments.year must be between 1900 and 2200');
END;

-- transactions: a transfer leg can never point at itself as its own
-- counterpart -- that would net to zero amount against the same
-- account twice rather than moving money between two accounts.
CREATE TRIGGER trg_transactions_no_self_transfer_insert
BEFORE INSERT ON transactions
WHEN NEW.kind = 'transfer' AND NEW.account_id = NEW.counterpart_account_id
BEGIN
    SELECT RAISE(ABORT, 'a transfer cannot have account_id = counterpart_account_id');
END;

CREATE TRIGGER trg_transactions_no_self_transfer_update
BEFORE UPDATE ON transactions
WHEN NEW.kind = 'transfer' AND NEW.account_id = NEW.counterpart_account_id
BEGIN
    SELECT RAISE(ABORT, 'a transfer cannot have account_id = counterpart_account_id');
END;

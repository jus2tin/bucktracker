-- Track 6, Step SET-4: Credit-Card Payment Envelopes (AccountType =
-- CreditCard).
--
-- REQUIRES-FOREIGN-KEYS-OFF
--
-- 0001_initial.sql's own inline CHECK on accounts.type rejects
-- 'credit_card' outright, and SQLite has no ALTER TABLE that can widen
-- an existing CHECK constraint -- the only way is the full
-- create/copy/drop/rename rebuild below (SQLite's own "Making Other
-- Kinds Of Table Schema Changes" procedure). transactions.account_id,
-- transactions.counterpart_account_id, forecast_scenarios'
-- account_id/counterpart_account_id, forecast_events.account_id, and
-- payee_rules.target_account_id all carry a FOREIGN KEY against this
-- table, and SQLite refuses to DROP a table any of those still
-- reference while enforcement is on. Hence the marker comment above:
-- Db.Migrations.applyMigration spots it and runs
-- "PRAGMA foreign_keys = OFF" *before* opening this migration's own
-- transaction (that pragma is a documented no-op once a transaction is
-- already open, unlike "PRAGMA defer_foreign_keys"), then re-enables it
-- and runs "PRAGMA foreign_key_check" straight after COMMIT, failing
-- loudly instead of silently reinstating a corrupt schema.

CREATE TABLE accounts_new (
    id                   INTEGER PRIMARY KEY,
    name                 TEXT NOT NULL,
    type                 TEXT NOT NULL CHECK (type IN ('checking', 'savings', 'cash', 'tracking', 'credit_card')),
    archived_at          TEXT,
    iban                 TEXT,
    last_reconciled_at   TEXT,
    payment_category_id  INTEGER REFERENCES categories (id) ON DELETE RESTRICT,
    CHECK (
        (type = 'credit_card' AND payment_category_id IS NOT NULL)
        OR (type != 'credit_card' AND payment_category_id IS NULL)
    )
);

INSERT INTO accounts_new (id, name, type, archived_at, iban, last_reconciled_at, payment_category_id)
    SELECT id, name, type, archived_at, iban, last_reconciled_at, NULL FROM accounts;

DROP TABLE accounts;
ALTER TABLE accounts_new RENAME TO accounts;

-- A payment category belongs to at most one credit-card account.
CREATE UNIQUE INDEX idx_accounts_payment_category_id ON accounts (payment_category_id)
    WHERE payment_category_id IS NOT NULL;

-- Dropping the old "accounts" table also dropped the triggers that were
-- defined on it (0005_schema_check_constraints.sql) -- recreate them,
-- unchanged, on the rebuilt table.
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

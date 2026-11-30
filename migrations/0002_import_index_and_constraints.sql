-- Phase 2, migration 2 (Track B §3.1, Step 9): a partial unique index
-- so a future CSV/CAMT.053 importer (Track C) can de-duplicate re-imports
-- via import_hash, plus an index supporting the assignments lookups by
-- (year, month) that Domain.Budget does on every /budget render.

CREATE UNIQUE INDEX idx_transactions_account_import_hash
    ON transactions (account_id, import_hash)
    WHERE import_hash IS NOT NULL;

CREATE INDEX idx_assignments_year_month ON assignments (year, month);

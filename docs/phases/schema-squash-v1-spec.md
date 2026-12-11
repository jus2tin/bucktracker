# Engineering Specification — Canonical Squashed SQLite Schema v1 (`migrations/0001_initial.sql`)

- **Date:** 2026-12-02 (Updated 2026-12-11: aligned 1:1 with shipped `0001..0012` & `Domain.Codec.TextEnum` post-Wave 4)
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Execution Gate:** Execute **after** Track UX, Track F (`/forecast`), Track G (`payee_rules` & search), and Settings/Goals (`user_settings`, `category_goals`) land — **immediately before Justin imports his real personal bank ledger** (while user count is zero and dev databases can be wiped cleanly, or migrated losslessly via `--export-archive` / `--import-archive`).
- **Parent Audit:** [`../reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](../reviews/2026-12-02-deep-maintenance-and-vision-audit.md) §3

---

## 1. Rationale: Why Squash Before First Real Ledger?

Across Phases 1–2, SQLite's `ALTER TABLE` limitations forced historical workarounds across `0001`..`0006`:

1. **10 Trigger Workarounds (`0005_schema_check_constraints.sql`):** SQLite cannot `ALTER TABLE ADD CONSTRAINT CHECK (...)`. All 10 `BEFORE INSERT` / `BEFORE UPDATE` triggers in `0005` exist solely to retrofit `CHECK` invariants onto `0001` tables. Folding them into native `CHECK` constraints eliminates per-row trigger execution overhead and keeps every table's invariants visible in one place.
2. **4 Real Schema Defects Fixed in Squash:**
   - **`0004` whitespace & `AUTOINCREMENT` defect:** `0004_recurring_rules.sql` used 1-arg `trim(name)` (which strips only `' '` in SQLite, allowing `"\t\n\r"`!) and `INTEGER PRIMARY KEY AUTOINCREMENT` (creating and updating `sqlite_sequence` on every insert). Every table now uses `INTEGER PRIMARY KEY` and 2-arg `trim(..., char(9, 10, 13, 32))`.
   - **Reversed FK index in `0004`:** `idx_recurring_rules_active_cat ON recurring_rules (archived_at, target_category_id)` placed `archived_at` first, leaving `FOREIGN KEY (target_category_id) REFERENCES categories(id)` unindexed! Reversing to `(target_category_id, archived_at)` serves both `WHERE target_category_id = ? AND archived_at IS NULL` and FK parent checks.
   - **Duplicate IBAN hole (`0003`):** `accounts.iban` had neither a `CHECK` constraint nor a partial `UNIQUE` index (`WHERE iban IS NOT NULL`), allowing two accounts to claim the same IBAN and break statement/transfer auto-matching.
   - **Zero-amount transfers & two-step transfer deletes (`0001`):** `kind = 'transfer'` allowed `amount = 0`, and `transactions.transfer_id` lacked `ON DELETE CASCADE`.
3. **Live `sqlite_master` Parity & Consolidated Inline `CHECK`s:**
   - The current `0001..000N` migrations keep all original `CHECK` constraints, `REFERENCES ... ON DELETE ...` clauses, and partial index `WHERE` filters intact in `sqlite_master` (an earlier GUI export omitted them synthetically).
   - Even so, folding post-hoc `0005` `BEFORE INSERT/UPDATE` triggers into native inline `CHECK`s and auditing every `Domain.*` type and smart constructor 1:1 against the squashed `0001_initial.sql` DDL (verified via `sqlite_master` and negative `INSERT`/`UPDATE` probes) keeps every invariant visible in one place with zero trigger overhead.
4. **`STRICT` + `WITHOUT ROWID` Storage Optimization:**
   - Adding **`STRICT`** to every table enforces integer/text storage classes at the SQLite engine level (impossible to store a float or string in an `INTEGER` cents column).
   - Converting **`assignments`** to `PRIMARY KEY (year, month, category_id) STRICT, WITHOUT ROWID` drops the completely unused `assignments.id` column and collapses **3 B-trees** (`rowid` table + `UNIQUE(category_id, year, month)` + `idx_assignments_year_month`) plus **2 triggers** into **1 clustered B-tree** where an entire month's assignments live contiguously on a single 4 KB leaf page!

---

## 2. Complete Squashed `migrations/0001_initial.sql`

*(Note: `PRAGMA foreign_keys = ON` is intentionally omitted inside SQLite migration files run inside `BEGIN IMMEDIATE` because `Db.Pool.openConfigured` sets `PRAGMA foreign_keys = ON` per connection before any transaction, and SQLite ignores `PRAGMA foreign_keys` inside an active transaction. **Pre-execution audit rule:** Before finalizing the squashed `migrations/0001_initial.sql`, audit every column, `CHECK`, and `FOREIGN KEY` against every shipped `Domain.*` type and smart constructor at squash time — e.g., remove any speculative columns/variants like `valuation`/`memo`/`rename_payee_to` if they are not part of the final shipped domain model, and align column names/enums cleanly.)*

```sql
-- =============================================================================
-- Bucktracker Canonical Baseline Schema (v1 Squashed)
-- All monetary amounts are signed integer minor units (EUR cents).
-- Every table uses SQLite STRICT typing; composite lookup tables use WITHOUT ROWID.
-- =============================================================================

-- -----------------------------------------------------------------------------
-- 1. User & Ledger Policy Settings (Single-Row Singleton: id = 1, matches 0009)
-- -----------------------------------------------------------------------------
CREATE TABLE user_settings (
    id                        INTEGER PRIMARY KEY CHECK (id = 1),
    theme_mode                TEXT    NOT NULL DEFAULT 'system'           CHECK (theme_mode IN ('system', 'light', 'dark')),
    accent_palette            TEXT    NOT NULL DEFAULT 'slate'            CHECK (accent_palette IN ('slate', 'emerald', 'nord', 'amber', 'contrast')),
    ui_density                TEXT    NOT NULL DEFAULT 'comfortable'      CHECK (ui_density IN ('comfortable', 'compact')),
    number_locale             TEXT    NOT NULL DEFAULT 'en-US'            CHECK (number_locale IN ('nl-NL', 'en-US')),
    default_landing           TEXT    NOT NULL DEFAULT '/budget'          CHECK (default_landing IN ('/budget', '/transactions', '/reports', '/forecast')),
    default_overspend_policy  TEXT    NOT NULL DEFAULT 'strict_rta_reset' CHECK (default_overspend_policy IN ('strict_rta_reset', 'carry_category_debt')),
    default_surplus_policy    TEXT    NOT NULL DEFAULT 'keep_in_category' CHECK (default_surplus_policy IN ('keep_in_category', 'sweep_to_rta', 'cap_carry_at')),
    default_surplus_cap_cents INTEGER,
    CHECK (
        (default_surplus_policy = 'cap_carry_at' AND default_surplus_cap_cents IS NOT NULL AND default_surplus_cap_cents >= 0)
        OR (default_surplus_policy != 'cap_carry_at' AND default_surplus_cap_cents IS NULL)
    )
) STRICT;

-- -----------------------------------------------------------------------------
-- 2. Categories & Category Groups (Defined before accounts for CC payment FK)
-- -----------------------------------------------------------------------------
CREATE TABLE category_groups (
    id          INTEGER PRIMARY KEY,
    name        TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    sort_order  INTEGER NOT NULL DEFAULT 0,
    archived_at TEXT
) STRICT;

CREATE TABLE categories (
    id                INTEGER PRIMARY KEY,
    group_id          INTEGER NOT NULL REFERENCES category_groups (id) ON DELETE RESTRICT,
    name              TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    sort_order        INTEGER NOT NULL DEFAULT 0,
    overspend_policy  TEXT             CHECK (overspend_policy IS NULL OR overspend_policy IN ('strict_rta_reset', 'carry_category_debt')),
    surplus_policy    TEXT             CHECK (surplus_policy IS NULL OR surplus_policy IN ('keep_in_category', 'sweep_to_rta', 'cap_carry_at')),
    surplus_cap_cents INTEGER,
    archived_at       TEXT,
    CHECK (
        (surplus_policy = 'cap_carry_at' AND surplus_cap_cents IS NOT NULL AND surplus_cap_cents >= 0)
        OR (COALESCE(surplus_policy, '') != 'cap_carry_at' AND surplus_cap_cents IS NULL)
    )
) STRICT;

CREATE INDEX idx_categories_group_sort ON categories (group_id, sort_order, id);

-- Optional 1:1 envelope target/goal per category
CREATE TABLE category_goals (
    category_id  INTEGER PRIMARY KEY REFERENCES categories (id) ON DELETE CASCADE,
    goal_kind    TEXT    NOT NULL CHECK (goal_kind IN ('monthly_funding', 'target_balance', 'target_by_month')),
    target_cents INTEGER NOT NULL CHECK (target_cents > 0),
    target_year  INTEGER          CHECK (target_year IS NULL OR target_year BETWEEN 1900 AND 2200),
    target_month INTEGER          CHECK (target_month IS NULL OR target_month BETWEEN 1 AND 12),
    CHECK (
        (goal_kind = 'target_by_month' AND target_year IS NOT NULL AND target_month IS NOT NULL)
        OR (goal_kind != 'target_by_month' AND target_year IS NULL AND target_month IS NULL)
    )
) STRICT, WITHOUT ROWID;

-- -----------------------------------------------------------------------------
-- 3. Accounts (Including Credit Card Payment Envelope Link & Unique IBAN)
-- -----------------------------------------------------------------------------
CREATE TABLE accounts (
    id                  INTEGER PRIMARY KEY,
    name                TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    type                TEXT    NOT NULL CHECK (type IN ('checking', 'savings', 'cash', 'credit_card', 'tracking')),
    iban                TEXT             CHECK (iban IS NULL OR (length(iban) BETWEEN 1 AND 34 AND iban = upper(iban))),
    payment_category_id INTEGER          REFERENCES categories (id) ON DELETE RESTRICT,
    last_reconciled_at  TEXT,
    archived_at         TEXT,
    CHECK (
        (type = 'credit_card' AND payment_category_id IS NOT NULL)
        OR (type != 'credit_card' AND payment_category_id IS NULL)
    )
) STRICT;

CREATE UNIQUE INDEX idx_accounts_iban ON accounts (iban) WHERE iban IS NOT NULL;
CREATE UNIQUE INDEX idx_accounts_payment_category ON accounts (payment_category_id) WHERE payment_category_id IS NOT NULL;

-- -----------------------------------------------------------------------------
-- 4. Transfers, Transactions & Split Lines
-- -----------------------------------------------------------------------------
CREATE TABLE transfers (
    id         INTEGER PRIMARY KEY,
    created_at TEXT    NOT NULL
) STRICT;

CREATE TABLE transactions (
    id                     INTEGER PRIMARY KEY,
    account_id             INTEGER NOT NULL REFERENCES accounts (id) ON DELETE RESTRICT,
    date                   TEXT    NOT NULL CHECK (length(date) = 10),
    payee                  TEXT    NOT NULL CHECK (length(payee) <= 160),
    status                 TEXT    NOT NULL CHECK (status IN ('uncleared', 'cleared', 'reconciled')),
    kind                   TEXT    NOT NULL CHECK (kind IN ('categorized', 'inflow', 'transfer')),
    amount                 INTEGER,
    transfer_id            INTEGER          REFERENCES transfers (id) ON DELETE CASCADE,
    counterpart_account_id INTEGER          REFERENCES accounts (id) ON DELETE RESTRICT,
    import_hash            TEXT,
    CHECK (
        (kind = 'categorized' AND amount IS NULL AND transfer_id IS NULL AND counterpart_account_id IS NULL)
        OR (kind = 'inflow' AND amount IS NOT NULL AND transfer_id IS NULL AND counterpart_account_id IS NULL)
        OR (kind = 'transfer' AND amount IS NOT NULL AND amount != 0
            AND transfer_id IS NOT NULL AND counterpart_account_id IS NOT NULL
            AND counterpart_account_id != account_id)
    )
) STRICT;

-- Composite index serves both `WHERE account_id = ?` and `ORDER BY date DESC, id DESC` with zero temp B-tree sort:
CREATE INDEX idx_transactions_account_date ON transactions (account_id, date DESC, id DESC);
CREATE INDEX idx_transactions_date         ON transactions (date DESC, id DESC);
CREATE INDEX idx_transactions_transfer_id  ON transactions (transfer_id) WHERE transfer_id IS NOT NULL;
CREATE UNIQUE INDEX idx_transactions_account_import_hash
    ON transactions (account_id, import_hash) WHERE import_hash IS NOT NULL;

CREATE TABLE transaction_lines (
    id             INTEGER PRIMARY KEY,
    transaction_id INTEGER NOT NULL REFERENCES transactions (id) ON DELETE CASCADE,
    category_id    INTEGER NOT NULL REFERENCES categories (id) ON DELETE RESTRICT,
    amount         INTEGER NOT NULL
) STRICT;

-- Covering index resolves batched `fetchLinesGrouped` purely from the index B-tree:
CREATE INDEX idx_transaction_lines_tx_covering
    ON transaction_lines (transaction_id, id, category_id, amount);
CREATE INDEX idx_transaction_lines_category_id ON transaction_lines (category_id);

-- -----------------------------------------------------------------------------
-- 5. Monthly Envelope Assignments (Clustered WITHOUT ROWID Single B-Tree)
-- -----------------------------------------------------------------------------
CREATE TABLE assignments (
    year        INTEGER NOT NULL CHECK (year BETWEEN 1900 AND 2200),
    month       INTEGER NOT NULL CHECK (month BETWEEN 1 AND 12),
    category_id INTEGER NOT NULL REFERENCES categories (id) ON DELETE RESTRICT,
    amount      INTEGER NOT NULL,
    PRIMARY KEY (year, month, category_id)
) STRICT, WITHOUT ROWID;

CREATE INDEX idx_assignments_category_id ON assignments (category_id);

-- -----------------------------------------------------------------------------
-- 6. Recurring Obligations & Sinking Funds (Track E)
-- -----------------------------------------------------------------------------
CREATE TABLE recurring_rules (
    id                  INTEGER PRIMARY KEY,
    name                TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    payee_match         TEXT    NOT NULL CHECK (length(trim(payee_match, char(9, 10, 13, 32))) > 0 AND length(payee_match) <= 80),
    target_category_id  INTEGER NOT NULL REFERENCES categories (id) ON DELETE RESTRICT,
    amount              INTEGER NOT NULL CHECK (amount > 0),
    cadence             TEXT    NOT NULL CHECK (cadence IN ('monthly', 'quarterly', 'annual')),
    expected_day        INTEGER NOT NULL CHECK (expected_day BETWEEN 1 AND 31),
    anchor_month        INTEGER CHECK (
        (cadence = 'monthly' AND anchor_month IS NULL)
        OR (cadence IN ('quarterly', 'annual') AND anchor_month BETWEEN 1 AND 12)
    ),
    is_fixed_obligation INTEGER NOT NULL CHECK (is_fixed_obligation IN (0, 1)),
    archived_at         TEXT
) STRICT;

-- Leading `target_category_id` serves both FK parent checks and active-rule lookups:
CREATE INDEX idx_recurring_rules_cat_active ON recurring_rules (target_category_id, archived_at);

-- -----------------------------------------------------------------------------
-- 7. Forecast Scenarios & Growth Rates (Track F)
-- -----------------------------------------------------------------------------
CREATE TABLE forecast_scenarios (
    id                    INTEGER PRIMARY KEY,
    name                  TEXT    NOT NULL UNIQUE CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    is_baseline           INTEGER NOT NULL DEFAULT 0 CHECK (is_baseline IN (0, 1)),
    exclude_discretionary INTEGER NOT NULL DEFAULT 0 CHECK (exclude_discretionary IN (0, 1)),
    created_at            TEXT    NOT NULL,
    archived_at           TEXT
) STRICT;

CREATE TABLE forecast_events (
    id                     INTEGER PRIMARY KEY,
    scenario_id            INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    name                   TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    account_id             INTEGER NOT NULL REFERENCES accounts (id) ON DELETE RESTRICT,
    kind                   TEXT    NOT NULL CHECK (kind IN ('inflow', 'expense', 'transfer')),
    category_id            INTEGER          REFERENCES categories (id) ON DELETE RESTRICT,
    counterpart_account_id INTEGER          REFERENCES accounts (id) ON DELETE RESTRICT,
    amount                 INTEGER NOT NULL CHECK (amount > 0),
    cadence                TEXT    NOT NULL CHECK (cadence IN ('once', 'monthly', 'quarterly', 'annual')),
    start_date             TEXT    NOT NULL CHECK (length(start_date) = 10),
    end_date               TEXT             CHECK (end_date IS NULL OR (length(end_date) = 10 AND end_date >= start_date)),
    expected_day           INTEGER NOT NULL CHECK (expected_day BETWEEN 1 AND 31),
    CHECK (
        (kind = 'inflow'   AND category_id IS NULL     AND counterpart_account_id IS NULL)
        OR (kind = 'expense'  AND category_id IS NOT NULL AND counterpart_account_id IS NULL)
        OR (kind = 'transfer' AND category_id IS NULL     AND counterpart_account_id IS NOT NULL AND counterpart_account_id != account_id)
    )
) STRICT;

CREATE INDEX idx_forecast_events_scenario_id ON forecast_events (scenario_id);
CREATE INDEX idx_forecast_events_account_id  ON forecast_events (account_id);
CREATE INDEX idx_forecast_events_category_id ON forecast_events (category_id) WHERE category_id IS NOT NULL;
CREATE INDEX idx_forecast_events_counterpart ON forecast_events (counterpart_account_id) WHERE counterpart_account_id IS NOT NULL;

CREATE TABLE forecast_rule_overrides (
    scenario_id       INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    recurring_rule_id INTEGER NOT NULL REFERENCES recurring_rules (id) ON DELETE CASCADE,
    is_paused         INTEGER NOT NULL DEFAULT 0 CHECK (is_paused IN (0, 1)),
    override_amount   INTEGER          CHECK (override_amount IS NULL OR override_amount > 0),
    PRIMARY KEY (scenario_id, recurring_rule_id),
    CHECK (
        (is_paused = 1 AND override_amount IS NULL)
        OR (is_paused = 0 AND override_amount IS NOT NULL AND override_amount > 0)
    )
) STRICT, WITHOUT ROWID;

CREATE INDEX idx_forecast_overrides_rule_id ON forecast_rule_overrides (recurring_rule_id);

CREATE TABLE forecast_account_rates (
    scenario_id    INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    account_id     INTEGER NOT NULL REFERENCES accounts (id) ON DELETE CASCADE,
    annual_rate_bp INTEGER NOT NULL CHECK (annual_rate_bp BETWEEN -5000 AND 5000),
    PRIMARY KEY (scenario_id, account_id)
) STRICT, WITHOUT ROWID;

CREATE INDEX idx_forecast_rates_account_id ON forecast_account_rates (account_id);

-- -----------------------------------------------------------------------------
-- 8. Payee Auto-Categorization Rules (Track G)
-- -----------------------------------------------------------------------------
CREATE TABLE payee_rules (
    id                 INTEGER PRIMARY KEY,
    pattern            TEXT    NOT NULL CHECK (length(trim(pattern, char(9, 10, 13, 32))) > 0 AND length(pattern) <= 120),
    match_mode         TEXT    NOT NULL CHECK (match_mode IN ('contains', 'exact', 'prefix')),
    action_kind        TEXT    NOT NULL CHECK (action_kind IN ('category', 'inflow', 'transfer')),
    target_category_id INTEGER          REFERENCES categories (id) ON DELETE RESTRICT,
    target_account_id  INTEGER          REFERENCES accounts (id) ON DELETE RESTRICT,
    priority           INTEGER NOT NULL DEFAULT 100,
    archived_at        TEXT,
    CHECK (
        (action_kind = 'category' AND target_category_id IS NOT NULL AND target_account_id IS NULL)
        OR (action_kind = 'transfer' AND target_account_id IS NOT NULL AND target_category_id IS NULL)
        OR (action_kind = 'inflow'   AND target_category_id IS NULL AND target_account_id IS NULL)
    )
) STRICT;

CREATE INDEX idx_payee_rules_active_priority ON payee_rules (archived_at, priority, id);
CREATE INDEX idx_payee_rules_category_id     ON payee_rules (target_category_id) WHERE target_category_id IS NOT NULL;
CREATE INDEX idx_payee_rules_account_id      ON payee_rules (target_account_id)  WHERE target_account_id IS NOT NULL;
```

*(Note: `api_tokens` and `webhooks` are deliberately deferred to Track 9's `migrations/0002_api_tokens_and_webhooks.sql` so `0001_initial.sql` contains zero dead/unused tables.)*

---

## 3. Required Haskell & Pool Adjustments When Executing Squash

1. **`src/Db/Migrations.hs` (`ensureMigrationsTable`):**
   ```sql
   CREATE TABLE IF NOT EXISTS schema_migrations (
       filename   TEXT PRIMARY KEY CHECK (length(filename) > 0),
       applied_at TEXT NOT NULL
   ) STRICT, WITHOUT ROWID;
   ```
   Also add a startup guard: if `schema_migrations` contains legacy pre-squash filenames (`0002_import_index_and_constraints.sql`..`0012_credit_card_accounts.sql`), fail startup with an actionable message instructing the operator either to export/import via `--export-archive` / `--import-archive` or reset a scratch dev DB (`--reset-db --yes-i-am-sure`).
   *(Keep `applyMigration`'s `REQUIRES-FOREIGN-KEYS-OFF` `finally` logic intact for future post-v1 table rebuild migrations, tested via a synthetic temp-dir migration in `test/Db/MigrationsSpec.hs`!)*
2. **`src/Db/Assignment.hs` (`setAssignment` upsert conflict target):**
   Update `ON CONFLICT (category_id, year, month) DO UPDATE SET amount = excluded.amount` to match the clustered `WITHOUT ROWID` primary key order:
   ```sql
   INSERT INTO assignments (year, month, category_id, amount)
   VALUES (?, ?, ?, ?)
   ON CONFLICT (year, month, category_id) DO UPDATE SET amount = excluded.amount
   ```
3. **`src/Db/Transaction/Edit.hs` (`deleteRowsFor`):**
   Because `transactions.transfer_id REFERENCES transfers(id) ON DELETE CASCADE`, deleting a transfer simplifies to `DELETE FROM transfers WHERE id = ?` (cascading to both `transactions` legs and any `transaction_lines`).
4. **`src/Db/Pool.hs` (`openConfigured` & `closePool`):**
   - Add `execute_ conn "PRAGMA cache_size = -16000"` (`16 MiB` page cache per connection) inside `openConfigured`.
   - Add `execute_ conn "PRAGMA optimize"` before `PRAGMA wal_checkpoint(TRUNCATE)` in `closePool` so SQLite maintains accurate `sqlite_stat1` index selectivity histograms.
5. **CLI Dev Convenience (`src/Cli.hs`, `app/Main.hs`):**
   - Add explicit `bucktracker-exe --reset-db --yes-i-am-sure` (creates a verified backup in `backups/pre-reset-*.db` first if the file exists, removes `.db` / `.db-wal` / `.db-shm`, and runs `--init-db`).
6. **Test Alignment Notes:**
   - `test/Db/ForecastSpec.hs` (`corruptForecastRowSpec`, `AUDIT-36`): Because the squashed `forecast_rule_overrides` now enforces `(is_paused = 1 AND override_amount IS NULL) OR (is_paused = 0 AND override_amount IS NOT NULL AND override_amount > 0)` natively at the SQLite layer, test `CorruptForecastRow` via a throwaway un-`CHECK`-ed table (mirroring `Db.TransactionSpec.corruptRowSpec`), while adding a negative `INSERT` probe in `test/Db/MigrationsSpec.hs` proving SQLite now rejects `(is_paused = 0, override_amount = NULL)` directly!
   - `test/Db/PoolSpec.hs` & `test/Db/MigrationsSpec.hs`: Where tests previously referenced `0002`..`0012` from `migrations/` to test pending upgrades or `REQUIRES-FOREIGN-KEYS-OFF`, use synthetic temp-directory migration fixtures (`withSystemTempDirectory`) so `migrations/` stays strictly `[0001_initial.sql]`.

---

## 4. Acceptance Criteria

- [ ] `migrations/` contains solely `0001_initial.sql`; every table carries `STRICT` and composite lookup tables carry `WITHOUT ROWID`.
- [ ] Every `Domain.*` type and smart constructor invariant is mapped 1:1 to SQLite `CHECK` constraints, `REFERENCES ... ON DELETE ...` foreign keys, or consolidated `BEFORE INSERT`/`BEFORE UPDATE` triggers in `0001_initial.sql`.
- [ ] Every FK column on every child table has an explicit `ON DELETE` clause AND a leading-column index so SQLite never full-scans child tables on parent deletes/updates.
- [ ] `test/Db/MigrationsSpec.hs` verifies all inline `CHECK` constraints (whitespace-only `\t\n ` names rejected, `year` bounds `1900..2200`, `month BETWEEN 1 AND 12`, `accounts.type` & `transactions.status`/`kind`/tagged-union mutual exclusivity, zero/self transfers rejected, duplicate non-null `iban` rejected, `STRICT` rejects text/float in `amount` columns).
- [ ] `EXPLAIN QUERY PLAN` spec confirms zero `USE TEMP B-TREE FOR ORDER BY` on account/date register queries and index-only covering scan on `transaction_lines`.

### 4.1 Mandatory Domain-to-DDL Audit & Active-Constraint Verification (`test/Db/MigrationsSpec.hs`)

When executing the v1 squash, Claude must explicitly verify (with Red-Green + mutation proof):
1. **`sqlite_master` & `PRAGMA foreign_key_list` Structural Assertions (Fresh DB via `createPool`):**
   - Assert every user table exists with `STRICT`, composite lookup tables carry `WITHOUT ROWID`, and `PRAGMA foreign_keys` is `1`.
   - Assert `PRAGMA foreign_key_list(<table>)` is non-empty with the expected parent tables and `ON DELETE` actions across **all** child tables (`categories`, `transactions`, `transaction_lines` with `CASCADE`, `assignments`, `recurring_rules`, `forecast_events`, `forecast_rule_overrides`, `forecast_account_rates`, `payee_rules`, plus `category_goals` and `accounts.payment_category_id`).
2. **Negative `INSERT`/`UPDATE` Constraint Probes (`test/Db/MigrationsSpec.hs`):**
   - Execute failing raw SQL probes (confirming SQLite rejects every case rather than relying on Haskell checks alone):
     - `accounts`: invalid `type`, whitespace-only `\t\n ` `name`, duplicate non-null `iban`.
     - `transactions`: invalid `status`, invalid `kind`, invalid tagged-union combinations (`categorized` with non-null `amount`/`transfer_id`/`counterpart_account_id`; `inflow` with null `amount`; `transfer` with `amount = 0` or `counterpart_account_id = account_id` or null `transfer_id`), and nonexistent `account_id`/`counterpart_account_id` FK rejection.
     - `transaction_lines`: nonexistent `transaction_id`/`category_id` FK rejection, plus `DELETE FROM transactions` verifying `ON DELETE CASCADE` removes child `transaction_lines`.
     - `assignments`: `month = 0` / `month = 13`, `year = 1899` / `2201`, and nonexistent `category_id` FK rejection.
     - `recurring_rules`, `forecast_*`, `payee_rules`, `user_settings`: invalid enums, bounds, cross-column `CHECK`s, and FK violations rejected cleanly.

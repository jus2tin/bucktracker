# Engineering Specification — Lossless Portable Ledger Archive, Schema-Independent Migration & GDPR Compliance (`/export`)

- **Date:** 2026-12-02
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Supersedes / Expands:** [`track-g-daily-driver-polish-spec.md`](track-g-daily-driver-polish-spec.md) §5.2 (`/export`) and [`track-i-postgres-multiuser-saas-spec.md`](track-i-postgres-multiuser-saas-spec.md) §5.3 (GDPR portability & erasure).
- **Parent Audit:** [`../reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](../reviews/2026-12-02-deep-maintenance-and-vision-audit.md) §14

> **Note for Claude:** Do NOT execute this spec while finishing Track UX on `feat/track-ux-step4`.

---

## 1. Strategic Purpose (3 Wins from 1 Feature)

1. **Personal Data Sovereignty & Zero Lock-In:** Export 100% of your financial life at any time as human-readable CSVs, a canonical versioned JSON document, or a verified SQLite `.db` snapshot.
2. **Lossless SQL Schema Squash & Backend Migration (`SQLite <-> PostgreSQL`):** Because the JSON archive serializes **domain entities** rather than raw SQLite B-tree pages, you can run `bucktracker-exe --export-archive ledger.json`, wipe/squash SQLite migrations (or switch to PostgreSQL in Track I), and run `bucktracker-exe --import-archive ledger.json` with zero data loss and full smart-constructor + Invariant 1–5 verification!
3. **Full GDPR Compliance (Art. 17 Right to Erasure & Art. 20 Right to Data Portability):** Structured, machine-readable export + forensic-clean deletion (`VACUUM` / page scrubbing so deleted payees/IBANs never linger in SQLite freelist pages).

---

## 2. Canonical JSON Archive Format (`BucktrackerArchiveV1`)

Defined in `src/Domain/Archive.hs` via `autodocodec` (`HasCodec`, zero TemplateHaskell):

```haskell
{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}
module Domain.Archive
  ( ArchiveEnvelope (..)
  , LedgerArchiveV1 (..)
  , validateAndVerifyArchive
  ) where

data ArchiveEnvelope = ArchiveEnvelope
  { format        :: Text           -- ^ Always "bucktracker.ledger.archive"
  , schemaVersion :: Int            -- ^ 1
  , exportedAt    :: UTCTime
  , payloadSha256 :: Text           -- ^ Hex SHA-256 over canonical UTF-8 payload JSON
  , ledger        :: LedgerArchiveV1
  } deriving stock (Eq, Show)

data LedgerArchiveV1 = LedgerArchiveV1
  { settings          :: Maybe UserSettings
  , accounts          :: [Account]
  , categoryGroups    :: [CategoryGroup]
  , categories        :: [Category]
  , categoryGoals     :: [(CategoryId, CategoryGoal)]
  , assignments       :: [Assignment]
  , transactions      :: [Transaction]       -- ^ Transfers paired by shared TransferId
  , recurringRules    :: [RecurringRule]
  , payeeRules        :: [PayeeRule]
  , forecastScenarios :: [ForecastScenario]
  } deriving stock (Eq, Show)
```

### Pure Pre-Commit Verification (`validateAndVerifyArchive :: LedgerArchiveV1 -> Either (NonEmpty ArchiveError) VerifiedArchive`)
Before *any* database row is touched on import/restore, `Domain.Archive` verifies purely in memory (`Validation (NonEmpty ArchiveError)`):
1. All entity IDs (`AccountId`, `CategoryGroupId`, `CategoryId`, `TransactionId`, `TransferId`, `RecurringRuleId`) are strictly positive and unique within their table.
2. Every foreign key (`cat.groupId`, `tx.accountId`, `line.categoryId`, `assignment.categoryId`, `rule.categoryId`) resolves to an existing entity in the archive.
3. No `Categorized` transaction targets a `Tracking` account; no `Transfer` connects an `OnBudget` account with a `Tracking` account; every `TransferId` has **exactly 2 legs** on distinct accounts whose amounts sum to `zeroCents` (Invariant 2).
4. Folding `Domain.Budget.rolloverMonths` over the archive satisfies **`budgetBalancesAccounts` (Invariant 1)** at every historical month!

---

## 3. Export & Import Interfaces (Web UI + CLI)

### 3.1 Web Routes (`/export` & `/settings/data`, Linked from `Tools` Menu)
1. **`GET /export`** — Data Portability & Backup Center UI.
2. **`GET /export/archive.json`** — Streams `ArchiveEnvelope` (`Content-Disposition: attachment; filename="bucktracker-archive-YYYY-MM-DD.json"`) read from a single `withReadTx` snapshot.
3. **`GET /export/transactions.csv` & `GET /export/budget.csv`** — UTF-8 CSV downloads via `cassava`:
   - **Mandatory CSV Formula-Injection Guard (`sanitizeCsvCell`):** Any text cell (`accountName`, `groupName`, `categoryName`, `payee`, `memo`, `iban`) whose first character is `=`, `+`, `-`, `@`, `\t`, or `\r` is prefixed with `'` before CSV encoding so opening a bank-imported merchant string like `=HYPERLINK(...)` in Excel/LibreOffice/Numbers can never execute formulas!
4. **`GET /export/snapshot.db`** *(Local SQLite mode only)* — Runs `Db.Backup.backupTo` into an isolated `withSystemTempDirectory` file, verifies `PRAGMA integrity_check(10)`, streams bytes as `application/vnd.sqlite3`, and unlinks the temp file on completion.
5. **`POST /export/restore-json`** *(Requires explicit confirmation phrase `"RESTORE"` + CSRF; automatically creates a verified `backups/pre-restore-*.db` snapshot first!)* — Parses `ArchiveEnvelope`, verifies `payloadSha256` and `validateAndVerifyArchive`, and atomically replaces ledger tables inside `BEGIN IMMEDIATE` (preserving explicit entity IDs so bookmarks/history stay 1:1).

### 3.2 CLI Subcommands (`app/Main.hs` via `optparse-applicative`)
- `bucktracker-exe export-archive --output <path.json>` (opens read-only via `openExistingForMaintenance`).
- `bucktracker-exe import-archive --input <path.json> [--into-empty | --replace-with-backup]`:
  - `--into-empty` requires a brand-new or empty database (ideal right after a SQL migration squash!).
  - `--replace-with-backup` takes a verified `pre-import-*.db` backup before replacing rows atomically.

---

## 4. Forensic-Clean GDPR Erasure (`POST /settings/erase-ledger` & `erase-ledger` CLI)

- **Why plain `DELETE FROM ...` is insufficient on SQLite:** Standard SQLite `DELETE` moves B-tree pages onto the internal freelist without zeroing page bytes, leaving historical payees, IBANs, and euro amounts recoverable via hex inspection of `bucktracker.db` or `.db-wal`!
- **Exact Erasure Sequence (`Db.Maintenance.eraseAllLedgerData`):**
  1. Execute `PRAGMA secure_delete = ON;` on the connection.
  2. Inside `BEGIN IMMEDIATE`, `DELETE` all tenant/ledger tables (`api_tokens`, `webhooks`, `forecast_scenarios`, `payee_rules`, `recurring_rules`, `assignments`, `transaction_lines`, `transactions`, `transfers`, `category_goals`, `categories`, `category_groups`, `accounts`, `user_settings`).
  3. Outside the transaction, execute `VACUUM;` followed by `PRAGMA wal_checkpoint(TRUNCATE);` — rewriting the SQLite file cleanly from scratch with **zero residual freelist or WAL bytes**!
  4. *(In multi-user Postgres Track I, `DELETE FROM users WHERE id = ?` cascades via `ON DELETE CASCADE` across `ledgers` and `sessions`, emitting a zero-PII `INFO account_deleted` audit log.)*

---

## 5. Acceptance Criteria

- [ ] **QuickCheck Round-Trip Property (`ARCH-1`):** For any generated `MultiMonthWorld`, `exportArchive -> encodeJSON -> decodeJSON -> validateAndVerifyArchive` succeeds and reproduces the exact accounts, categories, assignments, transactions, and monthly `Ready to Assign` / `Available` balances bit-for-bit!
- [ ] **CSV Formula Injection Spec:** Exporting payees starting with `=`, `+`, `-`, `@`, `\t`, `\r` prefixes `'` while negative numeric euro amounts (`-42.50`) remain unprefixed numbers.
- [ ] **Forensic SQLite Erasure Spec:** Create an account with sentinel IBAN `NL99TEST0123456789` and payee `SECRET_MERCHANT_XYZ`, run `eraseAllLedgerData`, read raw bytes of both `test.db` and `test.db-wal`, and assert `BS.isInfixOf "SECRET_MERCHANT_XYZ" rawBytes == False` and `BS.isInfixOf "NL99TEST" rawBytes == False`!

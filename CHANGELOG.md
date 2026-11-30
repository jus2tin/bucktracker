# Changelog for `bucktracker`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## [Unreleased]

### Added
- **Zero-JS Net-Worth & Monthly Spending Reports (`Track D`, `Domain.Report`, `Api.Svg`, `Api.Reports`):**
  - Pure integer reporting engine (`src/Domain/Report.hs`) with largest-remainder `BasisPoints` allocation, `buildNetWorthSeries` (Historical Truth preservation including archived accounts), `buildSpendingBreakdown` (refund-netted on-budget categories and groups), and `buildCashFlowSeries` (`excludeOpening` toggle), backed by QuickCheck coverage of invariants `R-1`..`R-5`.
  - Reusable pure-`Integer` Lucid SVG combinators (`src/Api/Svg.hs`) with zero new Cabal dependencies and strict CSP compliance (zero inline `style="..."` attributes).
  - Mounted `GET /reports` (`src/Api/Reports.hs`, `"Reports"` nav link, `Api.Money.basisPointsToPercentText`, and `.kpi-*`/`.chart-*` CSS classes in `static/app.css`) executing within a single `withConn` + `withReadSnapshot` for KPI cards, Net-Worth SVG chart, Account Snapshot table, Monthly Spending bar/breakdown, and Cash-Flow table.
- **ABN AMRO Bank Statement Importer (`Track C`, `Domain.Import.*`, `Db.Import`, `Api.Import`, `migrations/0003_account_iban.sql`):**
  - Pure `CAMT.053` (ISO 20022 XML via `xml-conduit`) and ABN AMRO `.TAB`/`.TXT` (UTF-8 + Windows-1252 fallback, running-balance integrity check) parsers with window-invariant SHA-256 `ImportHash` formulas (`camt053:v1:`, `camt053-fallback:v1:`, `abntab:v1:`) that keep identical same-day purchases distinct while deduplicating overlapping 18-month exports.
  - Optional normalized `accounts.iban` linking on `/accounts` (`0003_account_iban.sql`, `setAccountIban`) for statement-account mismatch guards and automatic internal-transfer counterparty matching.
  - Stateless two-step `/import` workflow (`GET /import`, `POST /import/preview`, `POST /import/commit` via `wai-extra`, plus `"Import"` nav link and CSP-safe `importPreview` `applyToSamePayee` fill-down in `static/app.js`), duplicate classification (`ExactDuplicate` / `PossibleDuplicate` / `NewEntry`), and single-transaction atomic `commitImportBatch` (`AUDIT-09`..`AUDIT-15` hardened: target-side transfer leg hashing, scoped `attachImportHash`, idempotent duplicate skipping, archived-entity guards, and `[1900, 2200]` date bounds).
  - Multipart `_csrf` validation in `Api.Middleware.checkFinalCsrf` (via independent `replayBody` + `try @SomeException`) and explicit `2 MiB` `/import/commit` + `10 MiB` `/import/preview` body-size caps.

### Changed
- **UI & UX polish across tables, forms, and dark mode (`Api.*`, `static/app.css`, `static/app.js`):** Added `<meta name="color-scheme" content="light dark">` and accessible dark/light-calibrated `.banner` alerts (`role="alert"` / `role="status"`), horizontal `ul.month-nav` bars, right-aligned `tabular-nums` numeric headers, keyboard-scrollable `.table-wrapper` regions, compact `.entry-toolbar` drawer buttons with `<kbd>` hints, compact `.btn-sm` / `.btn-danger` row actions, unframed `Edit >` disclosure buttons matching `Clear` / `Delete` height and focus rings, full-width `:has()` sub-row transaction edit panels (`tr.tx-edit-row`), and per-line signed euro amounts on multi-line splits.

## [0.1.0.0] - 2026-11-30

### Added
- **Zero-based / envelope budgeting domain (`Domain.*`):** Integer-cent `Cents` (`Int64`), sealed `Account` (`Checking`, `Savings`, `Cash`, `Tracking`), `CategoryGroup`/`Category`, and `YearMonth` smart constructors, closed `Categorization` sum type (`Categorized (NonEmpty TransactionLine)`, `Inflow`, `TransferLeg`), `clearedBalance` reconciliation, and multi-month YNAB rollover (`rolloverCategoryMonth`, `rolloverMonths`) verified by QuickCheck conservation laws.
- **SQLite persistence, WAL concurrency & verified backups (`Db.*` & `migrations/0001..0002`):** Auto-applied UTF-8 `.sql` migrations via Cabal `data-files` (including partial unique `(account_id, import_hash)` and `assignments(year, month)` indexes), single-stripe `resource-pool` management (`Db.Pool`: `busy_timeout = 5000` first, `journal_mode = WAL`, `wal_checkpoint(TRUNCATE)` on `bracket` shutdown), `Db.Tx` (`withImmediateTransaction` `BEGIN IMMEDIATE` write serialization and `withReadSnapshot` consistent multi-SELECT WAL snapshots), single-`withConn` HTTP handlers across `Api.*`, batched `O(1)`-round-trip `transaction_lines` loading (`fetchLinesGrouped`), explicit `FromRow`/`ToField` instances, and hardened online backups (`Db.Backup`: `.tmp`-staged 100-page chunking with `PRAGMA integrity_check(10)`, `hasPendingUpgrade` automatic pre-migration snapshots, `POST /accounts/backup` UI trigger, and `--backup [DEST]` / `--integrity-check` CLI flags).
- **Zero-build Frontend & UX Foundation (`/static/*`, Pico CSS, HTMX, Alpine.js CSP):**
  - Locally vendored, offline-ready `pico.min.css` (v2.1.1), `app.css`, `htmx.min.js` (2.0.3), `alpine-csp.min.js` (`@alpinejs/csp` 3.17.5), and `app.js` served at `/static/*` with zero Node/npm build pipeline and zero inline `<style>` tags (`htmx-config` `includeIndicatorStyles: false`).
  - Inline click-to-edit **`Assigned`** cells on `/budget` (`Enter`/`change` to save via HTMX, `Escape` to cancel), supporting negative assignments to return rolled-over funds to Ready to Assign, grouped under `CategoryGroup` headers with `Carried In` visibility.
  - Arbitrary-length (`1..N`) dynamic **split transaction editor** with live integer-cent `Unallocated` calculation, category refunds/credits via negative split lines, and `<details>` entry drawers with global keyboard shortcuts (`n`, `i`, `t`, `Escape`).
  - Two-step **account reconciliation** (`Clear`/`Unclear` register toggle + statement balance reconciliation on `/accounts` with live `Cleared − Statement = Difference` preview, including negative/liability balances).
  - Full **transaction delete & edit** workflows (`deleteTransaction`, `updateInflow`, `updateSpending`, `updateTransfer`), atomically replacing/deleting paired transfer legs while locking `Reconciled` transactions against modification.
  - **Month navigation & account filtering:** `?month=YYYY-MM` Prev/Next navigation on `/budget` and `/transactions` defaulting to the system's local timezone (`getZonedTime`), plus `Account` register column and `?account=<id>` filtering linked from `/accounts`.
  - **Two-way guarded archiving & onboarding:** `Unarchive` actions and `hx-confirm` prompts across accounts, category groups, and categories; zero-balance / no-active-children archive preconditions; server-side guards blocking new creates/assignments on archived entities; and first-run onboarding banners.
- **Localhost security & CSRF middleware (`Api.Middleware`, `Api.Html.csrfForm_`):** Strict `Host` allowlist (`localhost`/`127.0.0.1`), stateless 256-bit per-boot CSRF protection (`bt_csrf` `HttpOnly; SameSite=Strict` cookie + `Sec-Fetch-Site`/`Origin` checks + constant-time `X-CSRF-Token` HTMX header or `_csrf` progressive-enhancement form verification), streaming 64 KB request body limit (`413 Payload Too Large`), and strict `Content-Security-Policy` (`default-src 'none'; script-src 'self'; style-src 'self'; ...`), `X-Content-Type-Options`, `Referrer-Policy`, and `X-Frame-Options` headers on all responses.

### Fixed
- Bound Warp server strictly to loopback (`127.0.0.1`) rather than all interfaces (`0.0.0.0`).
- Enforced on-budget-only rule for `Categorized` spending in both `Db.Transaction.insertSpending` and `Domain.Budget.categoryActivity` to preserve Invariant 1.
- Fixed HTMX full-page double-nesting on `/budget` and `/transactions` via `Api.Html.pageOrFragment` (`HX-Request` detection) with progressive HTML `<form method="post" action="...">` fallbacks everywhere.
- Extracted shared overflow-safe `Api.Money` codec (`±€100B` bound, `,`/`.` decimal separators, `Integer`-backed `centsToEuroText` fixing `Int64` `minBound` formatting).
- Hardened post-Track-A domain, concurrency, and edit invariants (`AUDIT-01`..`AUDIT-08`): bounded `YearMonth` and ISO dates to `[1900, 2200]`, enforced sibling-leg `Reconciled` locks and per-account status preservation on transfers, preserved `txImportHash` on same-account edits, rejected cross-kind mutations (`TransactionKindMismatch`) and archived reassignments on edits, made `reconcileAccountIfMatches` atomic in a single transaction, and trimmed/length-bounded names (`<= 80`) and payees (`<= 160`) with control-character rejection.
- Eliminated leaked SQLite connection pools and temp `.db`/`.db-wal`/`.db-shm` directories in `test/Api/Setup.hs` via nested `bracket` (`closePool` before `removePathForcibly`), validated `BUCKTRACKER_PORT` (`1..65535`) and non-empty `BUCKTRACKER_DB_PATH` in `Config.hs`, capped split lines (`<= 50` in `Api.Transactions`, `<= 10,000` in `Domain.Types.splitEvenly`), and enforced zero-warning `--ghc-options="-Werror"` builds + HLint + CLI smoke checks in GitHub Actions CI.

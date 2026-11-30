# Handoff: Phase 2 — Track B (Concurrency, Security, Backups & `-Werror` CI — `v0.1.0` Release Gate)

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect), documenting & auditing Claude's Track B implementation (`GEMINI.md` workflow)
- **Phase Plan & Spec:** [`docs/phases/phase-02-hardening-and-forecasting.md`](../phases/phase-02-hardening-and-forecasting.md) (Track B: Steps 7–9, 11–12) & [`docs/phases/track-b-spec.md`](../phases/track-b-spec.md)
- **Target Branch / Commits:**
  - `6a02c8e` (`c90b7cf`, already on `main`): Step 8 core SQLite WAL concurrency & single-checkout handlers
  - `feat/phase2-track-b-step2-security-middleware` (`52dc4d6`, `d7ac10d`, `7ac07aa`, `effb6f5`): Steps 7, 9, 11, 12 + `AUDIT-09..10`

## Summary of Completed Steps

- [x] **Step 8 — SQLite WAL Concurrency, `Db.Tx` Locking & Batched Reads** (`c90b7cf` / `6a02c8e`, `effb6f5`):
  - Fixed per-connection `openConfigured` pragma ordering (`PRAGMA busy_timeout = 5000` first, inside `bracketOnError`), configured a single-stripe 4-connection pool (`Db.Pool`), moved `journal_mode = WAL` + `wal_autocheckpoint = 1000` to one-time startup, added `PRAGMA wal_checkpoint(TRUNCATE)` on `closePool`, and wrapped `app/Main.hs` in `bracket`.
  - Added `Db.Tx.withImmediateTransaction` (`BEGIN IMMEDIATE`) and `Db.Tx.withReadSnapshot` (`BEGIN DEFERRED`), moved account precondition lookups inside `withImmediateTransaction` (`insertSpending`, `insertTransfer`, and `IO`-based `precheck` in `withReplaceable` for `updateSpending`/`updateTransfer`), collapsed every `Api.*` handler to one `withConn` per HTTP request, matched `"categorized"` explicitly in `assembleTransaction` (exporting `CorruptRow`), and batched `transaction_lines` loading via `fetchLinesGrouped` (`Data.Map.Strict`, `O(1)` round trips).
- [x] **Step 7 — Localhost Security Middleware & Stateless 256-Bit CSRF** (`52dc4d6`, `d7ac10d`):
  - Added `src/Api/Middleware.hs` wired directly inside `Api.application`: strict `Content-Security-Policy` (`default-src 'none'; script-src 'self'; style-src 'self'; ...`) + `nosniff`/`Referrer-Policy`/`X-Frame-Options` headers on all responses, strict `Host` allowlist (`localhost`/`127.0.0.1`, port-checked, `403` on missing/forged), pre-body `Sec-Fetch-Site`/`Origin`/`bt_csrf` cookie gate (`lookupCookies` multi-cookie aware, constant-time `constTimeEq`), streaming `64 KB` body cap (`10 MB` reserved for `/import/preview`, via `getRequestBodyChunk`/`setRequestBodyChunks`), and `X-CSRF-Token` (`static/app.js` `htmx:configRequest`) or `_csrf` (`Api.Html.csrfForm_` across all 18+ mutating forms) verification.
  - Resolved post-Batch-1 audit tickets `AUDIT-09` (`input:not([type="hidden"]), select` shortcut auto-focus selector in `static/app.js`) and `AUDIT-10` (multi-cookie lookup, immediate `X-CSRF-Token` rejection, HLint `maybe` cleanup).
- [x] **Step 9 — Config, Split & Schema Index Guardrails** (`9ae5492`, `7ac07aa`):
  - Added `validatePort` (`1..65535`) and `validateDbPath` (non-empty/non-whitespace) in `src/Config.hs` (`test/ConfigSpec.hs`), capped `NewSpendingForm` at `<= 50` split lines, bounded `Domain.Types.splitEvenly` at `<= 10,000`, and added `migrations/0002_import_index_and_constraints.sql` (`idx_transactions_account_import_hash` partial unique index + `idx_assignments_year_month`).
- [x] **Step 11 — Hardened Online Backups, Pre-Migration Safety Net & CLI/UI Triggers** (`7ac07aa`, `effb6f5`):
  - Rewrote `src/Db/Backup.hs`: case-insensitive `equalFilePath` self-overwrite guard, `.tmp` staging, 100-page chunked stepping with `10 ms` writer yield and `ErrorBusy`/`ErrorLocked` retry, `PRAGMA integrity_check(10)` verification before `renameFile`, collision-safe `-NN`-suffixed `createTimestampedBackup`, and lexicographic `pruneBackups`.
  - Wired `Db.Migrations.hasPendingUpgrade` pre-migration auto-backups (`pre-migration-*.db`, keep 10, aborting upgrade on `PreMigrationBackupFailed` while creating zero backups on fresh DBs), CLI `--integrity-check` and `--backup [DEST]` flags in `app/Main.hs`, and `POST /accounts/backup` ("Create Backup" button) on `/accounts`.
- [x] **Step 12 — Test Harness Cleanup, Zero-Warning `-Werror` Build & CI Activation** (`52dc4d6`, `effb6f5`):
  - Refactored `test/Api/Setup.hs` (`withRawTestApp` + `withTestApp` using `around` + nested `bracket` closing the SQLite pool before `removePathForcibly` on Windows, plus shared UTF-8 `bodyContains`/`bodyContainsCI` helpers), expanded `Domain.Gen` boundary frequencies (`0`, `±1` cent, 28–31 real month lengths), pruned unused packages in `package.yaml` (`aeson`, `transformers`, `servant`, `warp` in library; `time` in exe), resolved all `-Worphans` warnings, and enabled `--ghc-options="-Werror"` + unconditional CLI `--integrity-check`/`--backup` smoke checks in `.github/workflows/ci.yml`.

## Verification Performed

- `stack clean && stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"`: **268 examples, 0 failures, 0 warnings**.
- Adversarial Architect audits completed across all three Track B batches (`AUDIT-09`, `AUDIT-10`, and Windows `equalFilePath` check all resolved prior to release gate).

## Architectural Notes & Tradeoffs

- **Pre-migration auto-backup trigger (`hasPendingUpgrade`):** Because `PRAGMA journal_mode = WAL` writes a 4 KB header on brand-new DBs before `runMigrations` runs, `Db.Pool.createPool` gates automatic `pre-migration-*.db` snapshots on `schema_migrations` already containing `>= 1` applied migration *and* `>= 1` unapplied `.sql` file existing — protecting every real upgrade while creating zero empty backups on first boot or in tests.
- **Collision-safe backup filenames (`-00`, `-01`, …):** `uniqueBackupPath` always appends a zero-padded `-NN` counter rather than omitting the suffix on the first snapshot of a second, because ASCII `.` (`0x2E`) sorts after `-` (`0x2D`) — keeping lexicographic `sortOn Down` identical to chronological creation order during `pruneBackups`.
- **Zero production test backdoors:** `src/Api/Middleware.hs` enforces strict `Host` and CSRF checks unconditionally (`Nothing` `Host` -> `403`); `test/Api/Setup.hs` separates `withRawTestApp` (unwrapped, for `Api.SecuritySpec`) from `withTestApp` (attaching default local browser headers in test code only).

## Exit Gate & Next Track

- **Release Gate Ready:** Upon Product Owner sign-off, merge `feat/phase2-track-b-step2-security-middleware` (`--no-ff`) into `main`, tag **`v0.1.0`**, and push to `origin`.
- **Next Up:** **Track C — ABN AMRO (`CAMT.053` & `.TAB`) Bank Statement Import** ([`docs/phases/track-c-abn-amro-import-spec.md`](../phases/track-c-abn-amro-import-spec.md), synthetic golden fixtures ready in `test/fixtures/abn-amro/`).

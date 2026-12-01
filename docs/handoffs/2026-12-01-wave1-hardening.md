# Handoff: Wave 1 Hardening (`AUDIT-20`–`AUDIT-25`)

- **Date:** 2026-12-01
- **Author:** Carbon / Gemini (Architect)
- **Source Queue:** [`2026-11-30-hardening-and-decomposition-queue.md`](../reviews/2026-11-30-hardening-and-decomposition-queue.md) (`F-01`, `F-03`–`F-07`, `F-11`, `F-15`, `D-2A`, `D-3B`, `D-5A`, `D-7A`)
- **Branch:** `refactor/wave1-hardening` → merged cleanly into `main` via `--no-ff`
- **Commits:**
  - `a98ce4d` — `AUDIT-20`: Bounded `Integer` parsing (`Domain.Parse`) & consolidated money codecs (`Domain.Money`)
  - `f842944` — `AUDIT-21`: `safe-exceptions` (`tryAny`), protected `COMMIT` in `Db.Tx`, `withImmediateTransactionE`, and `ReadTx`/`WriteTx` capability tokens
  - `7d4debc` — `AUDIT-22`: Decomposed `Db.Transaction.{Row,Query,Write,Edit}`, `withReplaceable` rollback fix, `UnknownAccountId`, and transactional archive/assignment guards
  - `db48794` — `AUDIT-23`: Eliminate silent row drops & `DomainError` swallowing in `POST /import/commit`
  - `dcc02ec` — `AUDIT-24`: `Vault`-cached single-parse multipart bodies, `tryAny` in `Api.Import`, RFC 6265 `Web.Cookie.parseCookies`, zero-alloc `constTimeEq`, and Warp `setOnExceptionResponse` generic `500` sanitization
  - `4cc752b` — `AUDIT-25`: `Db.Pool.openExistingForMaintenance`, UUID v4 `.tmp` backup staging, `isSelfOverwrite` directory check, and `appBackupLock` UI serialization
  - `10ce552` — Adversarial audit follow-ups: `--init-db` CLI flag, `/import/commit` `Vault`-cached file-part rejection, in-tx `insertInflow`/`updateInflow`/`insertSpendingE`/`updateSpending` active entity checks, `insertTransferWithHashesInTx` pure guards, and `deleteTransaction` redundant `DELETE` cleanup

---

## Summary of Completed Deliverables

- **Overflow-Safe Parsing & Unified Money Codec (`AUDIT-20`):**
  - Added `src/Domain/Parse.hs` (`parseBoundedInteger`, `parseStrictInt`, `parseStrictInt64`, `parseIsoDashedDate`) capping digit length prior to `TextRead.decimal @Integer` to reject `20+`-digit `Int`/`Int64` wraparound.
  - Added `src/Domain/Money.hs` consolidating `parseSignedEuros`, `parseNonZeroSignedEuros`, `parsePositiveEuros`, `centsToEuroText`, and `basisPointsToPercentText`, re-exported by `Api.Money`, and deleted all duplicate decimal/date parsers across `Domain.Import` and `Api.*`.
- **Exception Safety & Transaction Capability Tokens (`AUDIT-21`):**
  - Added `safe-exceptions` (`tryAny`) across `Db.*` and `Api.Middleware` (zero bare `try @SomeException` remaining).
  - Updated `Db.Tx` so `COMMIT` executes inside `onException ... (ignoringSync (execute_ conn "ROLLBACK"))`, added `withImmediateTransactionE` (automatic SQLite `ROLLBACK` on `Left e`), and added opaque `ReadTx`/`WriteTx` capability tokens (`withReadTx`, `withWriteTx`, `withWriteTxE`).
- **`Db.Transaction` Decomposition & Atomic In-Tx Guards (`AUDIT-22`):**
  - Split the 810-LOC `Db.Transaction` into `Db.Transaction.{Row,Query,Write,Edit}` (all under ~250 LOC, zero duplicated 10-column `SELECT` lists) behind the `Db.Transaction` facade.
  - Rewrote `withReplaceable` over `withImmediateTransactionE` so `Left` from `replaceWith` or `precheck` automatically rolls back `deleteRowsFor`.
  - Replaced the `UnknownAccount` IO exception (`500`) with `DomainError` constructors (`UnknownAccountId`, `ArchivedAccount`, `ArchivedCategory`).
  - Made `Db.Category.insertCategory`, `Db.Account.archiveAccountIfClean`, `Db.Category.archiveCategoryGroupIfEmpty`, `Db.Assignment.setAssignmentIfActive`, `insertInflow`/`insertInflowInTx`/`updateInflow`, `insertSpendingE`/`updateSpending` (active account + active category checks preserving `AUDIT-03.3` on unchanged lines), and `insertTransferWithHashesInTx` (distinct accounts + positive amount) enforce invariants atomically inside `BEGIN IMMEDIATE`.
- **Fail-Loud Statement Import (`AUDIT-23`):**
  - `resolveCommitRow` now surfaces per-row validation failures (`Either (Int, Text) (Maybe CommitRowInput)`) and `handleCommit` aborts with HTTP `400` and a row-numbered error banner before any database write.
  - `Db.Import.commitImportBatch` runs under `withImmediateTransactionE`, calls `insertInflowInTx`/`insertSpendingInTx`/`insertTransferWithHashesInTx`, and rolls back the full batch on any `DomainError`.
- **HTTP Multipart, Cookie & Warp Hardening (`AUDIT-24`):**
  - Added `vault` and `cookie` (`lts-24.68`): `AppEnv`/`SecurityConfig` carries a pure `Vault.Key` allocated at startup in `app/Main.hs` so CSRF middleware parses multipart bodies once via `tryAny` and caches them in `Request` `vault`.
  - `Api.Import` reads from `vault` (wrapping fallback parses in `tryAny` for `X-CSRF-Token` requests, returning `400` on malformed bodies) and `handleCommit` explicitly rejects any file part (`400`) even when served from `vault`'s middleware parse cache.
  - Switched cookie parsing to `Web.Cookie.parseCookies`, replaced `constTimeEq`'s list allocation with a strict index loop, and added Warp `setOnExceptionResponse genericErrorResponse`.
- **Safe CLI Maintenance & Concurrent Backups (`AUDIT-25`):**
  - Added `Db.Pool.openExistingForMaintenance` (checks `doesFileExist`, sets `busy_timeout = 5000` and `query_only = ON` when read-only, never creates files, switches WAL, checkpoints, or migrates) for `--integrity-check` and `--backup [DEST]`, plus `--init-db` for explicit fresh DB creation & migration (`app/Main.hs`) and CI smoke checks (`.github/workflows/ci.yml`).
  - Fixed `isSelfOverwrite` directory creation before self-overwrite checks, switched backup `.tmp` staging to UUID v4 paths, and added `appBackupLock :: MVar ()` to serialize `POST /accounts/backup`.

---

## Verification & Adversarial Audit Verdict

- **Test Suite (`10ce552`):** **451 examples, 0 failures, zero warnings** under `stack test --fast --ghc-options="-Werror"` (verified via clean rebuild of library, executable, and test suite).
- **Carbon Audit Verdict:** **PASS (`a98ce4d`..`10ce552`).** All six Wave 1 tickets (`AUDIT-20`..`AUDIT-25`) passed adversarial review after Claude's follow-up commit `10ce552` closed the `--init-db` CI gap, `/import/commit` cached file-upload bypass, and remaining in-tx checks.

---

## Deferred & Next Up

- **Combined with `AUDIT-34`:** `Db.Category.archiveCategoryIfZero` (`AUDIT-22` item 4) was intentionally deferred to land once alongside `AUDIT-34`'s active-recurring-rule check.
- **Next Up — Session 3 / Wave 2 (`AUDIT-26`–`AUDIT-28`):**
  - `Api.Error`, `Api.Form`, `Api.View.Common`, `Db.Budget.loadBudgetHistory`, `Api.Transactions` decomposition & `ExceptT` flattening, and Lucid `Api.View.*` partials across remaining handlers.

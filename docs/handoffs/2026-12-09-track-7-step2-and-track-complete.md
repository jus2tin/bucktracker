# Handoff: Track 7 Complete (`T7-1` + `T7-2`) — Lossless Portable Archive, Web Portability & GDPR Erasure

- **Date:** 2026-12-09
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Phase Plan:** [`../phases/gdpr-portable-bundle-spec.md`](../phases/gdpr-portable-bundle-spec.md)
- **Adversarial Reviews:**
  - `T7-1`: `44c2451` + `cc00e4a` ([`2026-12-08-track-7-step1-adversarial-review.md`](../reviews/2026-12-08-track-7-step1-adversarial-review.md), `T71-01`..`03` closed) → merged into `main`
  - `T7-2`: `5479d2b` + `ba53c94` ([`2026-12-09-track-7-step2-adversarial-review.md`](../reviews/2026-12-09-track-7-step2-adversarial-review.md), `T72-01`..`02` closed) → merged into `main`

## Summary of Completed Steps

- [x] **Step `T7-1` — Pure Archive, Forensic Erasure & CLI (`1,203` tests):** `Domain.Archive` (`ArchiveEnvelope` + SHA-256 `payloadSha256`, `LedgerArchiveV1`, hand-written smart-constructor `aeson` codecs, `validateAndVerifyArchive` with exact `rolloverMonthsWithDeltas` conservation check), `Db.Archive`, `Db.Maintenance.eraseAllLedgerData` (`PRAGMA secure_delete = ON`, `accounts`-before-`categories` delete order, `VACUUM`, `wal_checkpoint(TRUNCATE)`), and CLI `--export-archive` / `--import-archive` / `--erase-ledger --confirm-erase`.
- [x] **Step `T7-2` — Web Portability Bundle, Restore & GDPR Erasure UI (`1,228` tests):**
  - `GET /export/archive.json`, `GET /export/transactions.csv`, `GET /export/budget.csv` (`Domain.Export.buildBudgetCsvRows` folded via `rolloverMonthsWith` + `effectivePolicy` with `sanitizeCsvCell`), and `GET /export/snapshot.db` (`application/vnd.sqlite3` staged via `Db.Backup.backupToConn` into `withSystemTempDirectory` and read strictly with `BS.readFile` per `T72-01`).
  - `POST /export/restore-json` (`VaultMultipart 1 10`, `10 MiB` body cap in `Api.Middleware`, CSRF-protected, exact `"RESTORE"` confirmation phrase, real `400` on invalid input before touching SQLite, running `ReplaceWithBackup`) and `POST /settings/erase-ledger` (Danger Zone requiring exact `"ERASE"` phrase with real `400` rejection and `eraseAllLedgerDataConn`).
  - Preserved `.hlint.yaml` `Db.Handle` boundary via `DbConn` wrappers (`exportLedgerArchiveConn`, `restoreLedgerArchiveConn`, `backupToConn`, `eraseAllLedgerDataConn`) and `HasDbPath` on `AppEnv`/`ConnEnv`; added `temporary` to library deps (zero other new deps).

## Verification Performed

- `stack test --fast`: **1,228 examples, 0 failures** (`0` warnings under `-Werror` via `stack.yaml`).
- `stack bench --no-run-benchmarks --fast`: compiles clean.
- `hlint src/ app/ test/`: **No hints**.
- Empirical Red-Green & Mutation Spot-Checks executed on phrase-check `400` enforcement, `T72-02` no-op restore stub (caught loudly by `"After Export"` rollback assertion), and queryable SQLite snapshot verification.

## Next Step Ready

- **`AUDIT-37` (Hardening Wave 4 PR 2 — [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md)):** Replaces unlawful `Torsor YearMonth Months` with `[1900, 2200]`-bounded `addMonthsChecked` / `addMonthsClamped` (dropping `torsor` if unused) and adds test-only `quickcheck-classes-base` closing every missing typeclass/field/form law test.

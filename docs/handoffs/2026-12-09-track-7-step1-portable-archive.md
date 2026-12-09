# Handoff: Track 7 Step `T7-1` — Lossless Portable Ledger Archive, GDPR Forensic Erasure & CLI

- **Date:** 2026-12-09
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Phase Plan:** [`../phases/gdpr-portable-bundle-spec.md`](../phases/gdpr-portable-bundle-spec.md) (§§1–4)
- **Adversarial Review:** [`../reviews/2026-12-08-track-7-step1-adversarial-review.md`](../reviews/2026-12-08-track-7-step1-adversarial-review.md) (`44c2451` → `cc00e4a`, `T71-01`..`03` verified **PASS**)

## Summary of Completed Work

- [x] **Pure Portable Archive & Verification (`src/Domain/Archive.hs`, `src/Domain/Budget.hs`, `src/Domain/Projection.hs`):**
  - Implemented `ArchiveEnvelope` (`format = "bucktracker.ledger.archive"`, `schemaVersion = 1`, `exportedAt`, SHA-256 `payloadSha256`) and `LedgerArchiveV1` with hand-written `aeson` smart-constructor codecs (`nonEmptyName`, `mkIban`, `validatePayee`, non-zero `TransferLeg`; zero new Hackage dependencies) and `ForecastScenario.archivedAt` round-trip preservation (`T71-03`).
  - Implemented pure `validateAndVerifyArchive` verifying unique positive IDs, all foreign keys, mutual transfer `counterAccountId`/zero-sum/budget-status pairs, credit-card payment-category coupling, duplicate `(categoryId, month)` assignments / `(accountId, importHash)` transactions / multiple baseline scenarios (`T71-03`), and the Step `SET-4` generalized conservation law via `Domain.Budget.rolloverMonthsWithDeltas` (`T71-02`).
- [x] **Atomic Export, Restore & Forensic GDPR Erasure (`src/Db/Archive.hs`, `src/Db/Maintenance.hs`, `src/Db/Forecast.hs`):**
  - `exportLedgerArchive` captures all 10 tables in one `withReadTx` snapshot.
  - `restoreLedgerArchive` verifies SHA-256 + `validateAndVerifyArchive`, runs `IntoEmpty` emptiness check + explicit-ID FK-ordered inserts atomically inside one `withImmediateTransactionE` (`T71-03`), and supports `ReplaceWithBackup` (verified `pre-restore-*.db` backup + wipe + insert).
  - `eraseAllLedgerData` executes `PRAGMA secure_delete = ON`, deletes `accounts` before `categories`/`category_groups` (`T71-01`), then runs `VACUUM` + `PRAGMA wal_checkpoint(TRUNCATE)`.
- [x] **Maintenance CLI Commands (`src/Cli.hs`, `app/Main.hs`):**
  - Added `--export-archive <PATH>`, `--import-archive <PATH> (--into-empty | --replace-with-backup)`, and `--erase-ledger --confirm-erase` via `openExistingForMaintenance` without starting Warp.

## Verification Performed

- `stack test --fast --ghc-options="-Werror"`: **1,203 examples, 0 failures** (`0` warnings) after `cc00e4a` (including `ARCH-1` QuickCheck round-trip, negative/tamper tests, `CreditCard` erase/restore FK tests, and forensic on-disk sentinel byte-scrubbing test).
- `hlint src/ app/ test/`: **No hints**.
- `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`: compiles clean.
- Empirical Red-Green & Mutation Spot-Checks executed on `T71-01` (`SQLITE_CONSTRAINT_FOREIGNKEY`), `T71-02` (`ArchiveConservationLawViolated` + `scanl1` mutation spot-check), `T71-03` (all 6 new assertions), and forensic erasure (`secure_delete` + `VACUUM` removal caught by sentinel byte test).

## Next Step Ready

- **`AUDIT-36` (Hardening Wave 4 PR 1 — [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md)):** Immediately closes `PRAGMA foreign_keys = OFF` on CLI maintenance connections (`MaintenanceMode`), adds `RoleAnnotations` on `IdMap`/`IdSet`, flips `GHC2024` + 4 GHC 9.10 warnings (with `.hlint.yaml` synced in lockstep), seals small boundary bugs, and prunes dead code/deps ahead of Track 7 Step `T7-2` web routes.

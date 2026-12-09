# Handoff: Hardening Wave 4 — `AUDIT-36` (CLI FK Safety, `GHC2024`, Boundary Fixes & Pruning)

- **Date:** 2026-12-09
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Specification:** [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md) (§2 `AUDIT-36`)
- **Parent Audit:** [`../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md`](../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md)
- **Merged Commit:** `655a1b7` on `chore/audit-36-safety-ghc2024-and-pruning` → merged into `main`

## Summary of Completed Work

- [x] **CLI Foreign-Key Safety (`src/Db/Pool.hs`, `app/Main.hs`, `test/Db/PoolSpec.hs`):** Replaced bare `Bool` on `openExistingForMaintenance` with `MaintenanceMode` (`MaintenanceReadOnly | MaintenanceReadWrite`) and unconditionally enabled `PRAGMA foreign_keys = ON` and `PRAGMA temp_store = MEMORY` after `PRAGMA busy_timeout = 5000` (with `PRAGMA query_only = ON` on `MaintenanceReadOnly`).
- [x] **Type-Level & Domain Sealing (`src/Domain/Id.hs`, `src/Domain/Settings.hs`):** Added `type role IdMap nominal representational` and `type role IdSet nominal` blocking cross-entity `coerce`, and sealed `SurplusPolicy`'s `CapCarryAtRaw` behind a read-only `pattern CapCarryAt` with `{-# COMPLETE #-}`.
- [x] **Five Surgical Correctness Fixes (`src/Config.hs`, `src/Cli.hs`, `src/Domain/Goal.hs`, `src/Domain/Transaction.hs`, `src/Db/Forecast.hs`):**
  - Replaced `envparse` / `Text.Read.readEither` with `System.Environment.lookupEnv` + `Domain.Parse.parseStrictInt` (`parsePort`, `parseSqlTraceMs`), rejecting hex (`"0x1F90"`), parens (`"(8080)"`), and $2^{64}$ wraparound (`"18446744073709559696"`).
  - Replaced `ceilDivInt64` `(a + b - 1) \`div\` b` with overflow-free `quotRem`.
  - Rejected `fromTxId == toTxId` in `mkTransferPair` (`TransferRequiresDistinctTransactionIds`).
  - Threw `CorruptForecastRow` loudly in `Db.Forecast` instead of silently dropping invalid override/rate rows.
- [x] **`GHC2024`, GHC 9.10 Warnings, `.hlint.yaml` Sync & Dead-Code Pruning (`package.yaml`, `stack.yaml`, `.hlint.yaml`):**
  - Upgraded `language: GHC2021` → `GHC2024`, dropped redundant `DataKinds`, `LambdaCase`, and unused `FunctionalDependencies` (mirrored in `.hlint.yaml`), added `-Wincomplete-record-selectors`, `-Wambiguous-fields`, `-Woperator-whitespace`, and `-Wredundant-bang-patterns`, cleaned redundant field `!` markers in `Domain.Budget` and `Domain.Account` (keeping `!` on `{-# UNPACK #-} !Cents` in `Domain.Report`), dropped `envparse` and `transformers`, added `ghc-options: { "$locals": -Werror }` in `stack.yaml`, and deleted `HasId`, `Balance`/`Torsor Balance Cents`, `ArchiveTargetNotEmpty`, and `src/Api/Money.hs`.
  - *(Accepted deviation)*: Kept `{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}` in `test/Domain/{AccountSpec,ReportSpec}.hs` because GHC 9.10.3 flags `{-# HLINT ignore ... #-}` under `-Werror`; both pragmas will disappear naturally in `AUDIT-37` (`quickcheck-classes-base`).

## Verification Performed

- `stack test --fast --ghc-options="-Werror"`: **1,211 examples, 0 failures** (`0` warnings) at `655a1b7`.
- `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`: compiles clean.
- `hlint src/ app/ test/`: **No hints** (verified against synced `-XGHC2024` `.hlint.yaml`).
- Empirical Red-Green verified on all 6 safety/boundary fixes + mutation spot-check on `ceilDivInt64` near `maxBound` (caught loudly and reverted cleanly).

## Next Step Ready

- **Track 7 Step `T7-2` (`docs/phases/gdpr-portable-bundle-spec.md` §§3.1, 4):** Web `/export/{archive.json,transactions.csv,budget.csv,snapshot.db}`, `POST /export/restore-json` (`"RESTORE"` + verified backup), and `POST /settings/erase-ledger` built directly on `GHC2024` and `Domain.Money` / `Domain.Archive` / `Domain.Export` with zero new dependencies.

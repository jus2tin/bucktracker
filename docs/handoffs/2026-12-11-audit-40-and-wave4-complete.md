# Handoff: Hardening Wave 4 Complete (`AUDIT-36`–`AUDIT-40`)

- **Date:** 2026-12-11
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Specification:** [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md)
- **Parent Audit:** [`../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md`](../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md)
- **Final Merged Commit (`AUDIT-40`):** `60edb63` on `refactor/audit-40-fields-archive-split-and-apperror` → merged into `main`

## Summary of `AUDIT-40` & Full Wave 4 Outcomes

- [x] **`AUDIT-36` (`655a1b7`, `1,211` tests):** `MaintenanceMode` + `PRAGMA foreign_keys = ON` on CLI maintenance connections, `nominal` `RoleAnnotations` on `IdMap`/`IdSet`, `GHC2024` + 4 GHC 9.10 warnings + `.hlint.yaml` sync, dropped `envparse`/`transformers`, strict `parseStrictInt` `Config`/`Cli`, overflow-free `quotRem` `ceilDivInt64`, distinct-tx-ID `mkTransferPair`, sealed `CapCarryAt`, loud `CorruptForecastRow`, and dead-code pruning (`HasId`, `Balance`, `ArchiveTargetNotEmpty`, `Api.Money`).
- [x] **`AUDIT-37` (`2b4ee7a`, `1,299` tests):** Removed unlawful `Torsor YearMonth Months` + dropped `torsor`, added `Integer`-widened `addMonthsChecked`/`addMonthsClamped` & clamped `nextYearMonth`/`prevYearMonth`, and added test-only `quickcheck-classes-base` (`Test.Laws`) closing all `Eq`/`Ord`/`Semigroup`/`Monoid`/SQLite/`FromForm` law gaps.
- [x] **`AUDIT-38` (`c749a11`, `1,350` tests):** `Domain.Codec` (`TextEnum` 0-arity CAF + `textEnumLaws` injectivity check across all 12 enums, `AsTextEnum`, `AsPositiveId` across all 9 IDs), $O(N \log N)$ first-key-wins `resolveCommitBatch`, pure `Domain.Import.classifyImportedRows`, `parseScaledDecimal2`, pure form parsers, `IdSet` hot paths, `Generic` `FromForm`, and UTF-8 `test/Main.hs`.
- [x] **`AUDIT-39` (`4fef388`, `1,352` tests):** Completed `ReadTx`/`WriteTx` across `Db.*`, 4-query bulk `listForecastScenariosTx`, atomic `/budget` batch `WriteTx` actions (`applyCopyPreviousMonth`/`applyCoverOverspent`/`applyFundUnderfunded` + WAL contention test), 1-snapshot page renders with $O(1)$ `IdMap` lookups, in-tx unknown-vs-archived error parity, and simplified `HasAppEnv` + `ConnEnv` embedding `AppEnv`.
- [x] **`AUDIT-40` (`60edb63`, `1,371` tests):**
  - Replaced all 7 positional `>3`-arg `unsafeReconstruct*` functions with named `*Fields` records under module-local `DuplicateRecordFields`/`NoFieldSelectors`, and delegated `Db.Archive.insertVerifiedLedger` to shared `*WithId` `WriteTx` helpers in `Db.{Account,Category,Transaction.Write,Recurring,PayeeRule,Forecast}`.
  - Split `Domain.Archive` into `Archive.hs` (36 LOC facade), `Types.hs` (61 LOC), `Codec.hs` (749 LOC — cohesive, flagged for future split if archive grows), and `Verify.hs` (369 LOC) over zero-dep `Domain.Validation.Validation`.
  - Added zero-dep pointwise `Semigroup`/`Monoid` on `IdMap id v` + local `MonoidalMap k v` (verified with `quickcheck-classes-base` `semigroupLaws`/`monoidLaws` in `test/Domain/IdSpec.hs`).
  - Introduced structured `AppError = ErrForm Text | ErrDomain DomainError` (`ActionM = ExceptT AppError ConnM`), simplified `dbE`, and moved page-specific wording overrides to `onOutcome` boundaries via `appErrorText`.

## Verification Performed

- `stack test --fast`: **1,371 examples, 0 failures** (`0` warnings under `-Werror` via `stack.yaml`).
- `hlint src/ app/ test/`: **No hints**.
- `stack bench --no-run-benchmarks --fast`: compiles clean.
- Mutation spot-check on `Validation`'s `Failure <*> Failure` (short-circuiting broke 3 tests in `ValidationSpec` loudly, reverted cleanly).

## Next Track Ready

- **Track 8 — Canonical SQLite v1 Schema Squash ([`../phases/schema-squash-v1-spec.md`](../phases/schema-squash-v1-spec.md)):** Fold `0001..0012` into one `STRICT`, `WITHOUT ROWID`, native-`CHECK` `migrations/0001_initial.sql` (aligning every `CHECK (... IN (...))` 1:1 with `Domain.Codec.TextEnum`!) right before importing real personal financial data.

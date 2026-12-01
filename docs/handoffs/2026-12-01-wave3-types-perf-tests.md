# Handoff: Wave 3 Type Safety, Algorithmic Efficiency, Schema Triggers & Test Hardening (`AUDIT-29`–`AUDIT-35`)

- **Date:** 2026-12-01
- **Author:** Carbon / Gemini (Architect)
- **Source Queues:** [`2026-11-30-hardening-and-decomposition-queue.md`](../reviews/2026-11-30-hardening-and-decomposition-queue.md) (`AUDIT-29`–`AUDIT-33`) & [`2026-11-30-post-track-e-audit.md`](../reviews/2026-11-30-post-track-e-audit.md) (`AUDIT-34`–`AUDIT-35`)
- **Branch:** `refactor/wave3-types-perf-tests` → merged cleanly into `main` via `--no-ff`
- **Commits:**
  - `a48aa06` — `AUDIT-29`: Sealed `RecurringSchedule`, `PositiveCents`, `DayOfMonth`, `MonthOfYear`, `Iban`, `NonEmptyName`, bounded `dayToYearMonth`, and `RecurringRuleDraft`
  - `45b7a09` — `AUDIT-30`: Total `Camt053` `CreditDebit` / multi-`<NtryDtls>` / `mkIban` normalization / `partitionEithers`, plus `Domain.Report` `Map.!` removal, `OpeningBalancePolicy`, and `clampToInt64`
  - `4c71a3b` — `AUDIT-31`: Indexed `Domain.Budget.rolloverMonths`, `buildAccountSnapshots` + delta-indexed `buildNetWorthSeries`, scoped `fetchLinesGrouped` (`cons` + `NE.reverse`), and single-row `Db.Recurring.isActiveCategory`
  - `8343d90` — `AUDIT-32`: `migrations/0005_schema_check_constraints.sql` trigger-based constraints (`INSERT`/`UPDATE`) & `Db.MigrationsSpec`
  - `702cb17` — `AUDIT-33`: `async` + `temporary` test deps, `withSystemTempDirectory` isolation, `lenientDecode`, importer QuickCheck properties, 4-writer WAL concurrency + integrity test, and XSS escaping coverage
  - `f299779` — `AUDIT-34`: Blocked archiving categories with active recurring rules, guarded `Db.Recurring.unarchiveRecurringRule` inside `withImmediateTransactionE`, and synced `evaluateRecurringMonth` against archived target categories
  - `60bfda5` — `AUDIT-35`: `mkRecurringRule`/`validateRecurringInputs` unit tests, true same-category two-rule pooling test, `mode=all`/archived-target/quarterly-annual API tests, and `isPaidInMonth` `not (Text.null needle)` guard
  - `e9dc06a` — Wave 3 audit follow-up: `Domain.Report.buildAccountSnapshots` lockstep `sweepBalances` for gap months, atomic `Db.Budget.archiveCategoryIfClean` uniting `CategoryHasNonZeroBalance` + `CategoryHasActiveRecurringRules` in `withImmediateTransactionE`, `0005` `trim(NEW.name, char(9, 10, 13, 32))`, and `PoolSpec` `.sql` filter

---

## Summary of Completed Deliverables

- **Sealed Domain Types (`AUDIT-29`):**
  - Added smart-constructed `PositiveCents`, `DayOfMonth`, `MonthOfYear`, and `Iban` (`mkIban`, `normalizeIbanText`, `ibanToText`) in `src/Domain/Types.hs`, `NonEmptyName` in `src/Domain/Validation.hs`, and `[1900, 2200]` clamping in `dayToYearMonth`.
  - Replaced `RecurringRule`'s `rrCadence` + `rrAnchorMonth` with algebraic `RecurringSchedule` (`ScheduleMonthly | ScheduleQuarterly MonthOfYear | ScheduleAnnual MonthOfYear`), sealed `amount` (`PositiveCents`) and `expectedDay` (`DayOfMonth`), added `RecurringRuleDraft`, wired `Db.Field` `FromField`/`ToField` `Iban`, added `RawRecurringRuleRow`/`assembleRecurringRule`, and typed `Db.Account.setAccountIban :: Maybe Iban`.
- **Camt053 & Reporting Totality (`AUDIT-30`):**
  - Sealed `<CdtDbtInd>` into `CreditDebit` (`Credit | Debit`, rejecting invalid values with `MalformedXml`), collected `<TxDtls>` across all `<NtryDtls>` siblings, normalized `counterpartyIban` via `mkIban`/`ibanToText`, and separated primary vs. fallback rows via `partitionEithers`.
  - Eliminated all `Map.!` calls from `Domain.Report.allocateBasisPoints`, added `OpeningBalancePolicy` (`IncludeOpeningBalances | ExcludeOpeningBalances`) to `buildCashFlowSeries`, and guarded `ratioBasisPoints` with `clampToInt64`. Removed the temporary `Domain.Report` allowlist from `.hlint.yaml`.
- **Algorithmic & Query Efficiency (`AUDIT-31` + `e9dc06a`):**
  - Pre-indexed `assignments`/`txs`/on-budget accounts in `Domain.Budget.rolloverMonths`.
  - Added `Domain.Report.buildAccountSnapshots` (`sweepBalances` over per-account ascending deltas, supporting non-consecutive gap months accurately) feeding both `buildNetWorthSeries` and `Api.View.Reports.accountSnapshotTable`.
  - Scoped `Db.Transaction.Row.fetchLinesGrouped` to `Db.Transaction.Query`'s predicate (`cons` + `NonEmpty.reverse` in $O(k)$) and replaced full-table `Db.Recurring.isActiveCategory` with a single-row `SELECT archived_at FROM categories WHERE id = ?`.
- **SQLite Schema Check Constraints (`AUDIT-32` + `e9dc06a`):**
  - Shipped `migrations/0005_schema_check_constraints.sql` enforcing non-empty trimmed names (`trim(NEW.name, char(9, 10, 13, 32))`) on `accounts`/`category_groups`/`categories`, `assignments.year BETWEEN 1900 AND 2200`, and no self-transfers via `BEFORE INSERT`/`BEFORE UPDATE` triggers (zero no-op `PRAGMA foreign_keys`).
- **Test Harness Hardening & Track E Lifecycle (`AUDIT-33`–`AUDIT-35` + `e9dc06a`):**
  - Added `async` and `temporary` to test dependencies (`package.yaml` / `bucktracker.cabal`), isolated temp DBs with `withSystemTempDirectory` in `Db.PoolSpec` and `Api.Setup`, added dynamic `.sql` migration counts, `lenientDecode`, importer QuickCheck properties, 4-writer WAL contention + `PRAGMA integrity_check`, and XSS escaping tests.
  - Added `Db.Budget.archiveCategoryIfClean` (one `withImmediateTransactionE` enforcing both `CategoryHasNonZeroBalance` across `fromNowOn` months and `CategoryHasActiveRecurringRules`), guarded `Db.Recurring.unarchiveRecurringRule` with `ArchivedTargetCategory` (`400` in `Api.Recurring`), excluded archived-target rules from `evaluateRecurringMonth`, guarded blank needles in `isPaidInMonth`, and closed all Track E test gaps (`520` total examples).

---

## Verification & Adversarial Audit Verdict

- **Test Suite (`e9dc06a`):** **520 examples, 0 failures, zero warnings** under `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"`.
- **HLint (`hlint src/ app/ test/`, after removing `Domain.Report` allowlist in `.hlint.yaml`):** **No hints.**
- **Carbon Audit Verdict:** **PASS (`a48aa06`..`e9dc06a`).** Initial Wave 3 review flagged gap-month drops in `buildAccountSnapshots` and the residual unlocked read in `Api.Categories.archiveCategoryHandler`; commit `e9dc06a` resolved both cleanly.

---

## Notes & Next Up

- **`NonEmptyName` & `editRuleForm` Sub-Row Decisions (Approved):** `Domain.Validation.NonEmptyName` was added for new fields without churning existing `.name` call sites; `AUDIT-35`'s cosmetic `editRuleForm` `:has()` sub-row change was evaluated and skipped against pinned `RecurringSpec` assertions.
- **Next Up — Storage Decoupling Level 1 (`DECOUPLE-01`–`DECOUPLE-03`):**
  - Seal `Connection` / `Pool Connection` behind `Db.Handle` (`DbPool`, `DbConn`), extract remaining `withReadSnapshot` blocks into `Db.*`, replace `appDbPath`/`appBackupLock` on `AppEnv` with `appCreateBackup`, remove all SQLite imports from `src/Api/**`, and lock the boundary in `.hlint.yaml` right before Track F (`/forecast`, `0006_forecast_scenarios.sql`). Spec: [`storage-decoupling-level1-spec.md`](../phases/storage-decoupling-level1-spec.md).

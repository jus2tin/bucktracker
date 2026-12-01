# Handoff: Wave 2 API Decomposition, Lucid View Partials & HLint Gate (`AUDIT-26`–`AUDIT-28`)

- **Date:** 2026-12-01
- **Author:** Carbon / Gemini (Architect)
- **Source Queue:** [`2026-11-30-hardening-and-decomposition-queue.md`](../reviews/2026-11-30-hardening-and-decomposition-queue.md) (`F-01`, `F-02`, `F-10`, `F-12`, `F-14`, `F-15`, `D-1A`, `D-2A`)
- **Branch:** `refactor/wave2-decomposition` → merged cleanly into `main` via `--no-ff`
- **Commits:**
  - `42bcc2b` — `AUDIT-26`: Shared `Api.Error`, `Api.Form`, `Api.View.Common`, and `Db.Budget.loadBudgetHistory`
  - `0dddce3` — Added `.hlint.yaml` aligned with `package.yaml` `default-extensions` (notably `-XOverloadedRecordDot`, eliminating 465 false-positive `Redundant id` warnings)
  - `39a5812` — `AUDIT-26` HLint cleanup: resolved all 313 remaining real HLint findings → `0`
  - `c7ff612` — `AUDIT-27`: Decomposed `Api.Transactions` into `Api.View.Transactions` + `Api.View.Transactions.Forms`, flattened CPS → `ExceptT`, typed `Capture "id" TransactionId`
  - `51ac37e` — `AUDIT-28`: Extracted remaining `Api.View.{Accounts,Budget,Categories,Import,Recurring,Reports}`, wired `loadBudgetHistory` into `Api.Budget` and `Api.Recurring`, flattened handlers, typed `Capture "id"` across routes, and fixed `editRuleForm` archived-target category retention + negative `?funded=` guard (+2 `RecurringSpec` tests)

---

## Summary of Completed Deliverables

- **Shared API & Read-Snapshot Helpers (`AUDIT-26`):**
  - Added `src/Api/Error.hs` (`domainErrorText`: single exhaustive mapping of every `DomainError` constructor with no `_ ->` catch-all, enforced by `-Werror`).
  - Added `src/Api/Form.hs` (`hoistMaybe`, `hoistEither`, `ensure`, plus `FromHttpApiData`/`ToHttpApiData` instances for `AccountId`, `CategoryGroupId`, `CategoryId`, `TransactionId`, `RecurringRuleId`, and `YearMonth` using `Domain.Parse.parseStrictInt64` and `Domain.Types.parseYearMonth`).
  - Added `src/Api/View/Common.hs` (`monthNav`, `monthNavWithSuffix`, `kpiCard`, `archiveToggleButton`, `tableWrapper`, `*IdText`, and $O(\log N)$ `Map`-backed `accountNameMap`/`categoryNameMap`/`groupNameMap`/`lookupNameOrDash`).
  - Added `src/Db/Budget.hs` (`loadBudgetHistory` inside one `withReadSnapshot`).
- **Repository-Wide HLint Policy (`.hlint.yaml` & `39a5812`):**
  - Configured `.hlint.yaml` 1:1 with `package.yaml` `default-extensions` (`GHC2021` + `OverloadedRecordDot`, etc.), repo-wide bans on `TemplateHaskell`/`Debug.Trace`/`System.IO.Unsafe`/`unsafePerformIO`/`undefined`, `Data.Text.Read.{decimal,signed}` restricted to `Domain.Parse`, and partial-function bans across `src/` and `app/`.
  - Temporarily allowlisted `Domain.Report` for `Data.Map.Strict.!` (`# TODO(AUDIT-30)`) so CI stays green until `AUDIT-30` fixes `allocateBasisPoints`.
- **Transactions Decomposition & Flat `ExceptT` (`AUDIT-27`):**
  - Moved register rendering into `src/Api/View/Transactions.hs` and all 6 create/edit forms + pickers into `src/Api/View/Transactions/Forms.hs`.
  - Replaced `Capture "id" Int64` with `TransactionId` and replaced 6–10-level CPS callback pyramids with flat `ExceptT Text IO` validators + `runTransactionMutation`.
- **Remaining `Api.View.*` Extraction, Flattened Handlers & Recurring Fixes (`AUDIT-28`):**
  - Extracted Lucid rendering into `src/Api/View/{Accounts,Budget,Categories,Import,Recurring,Reports}.hs` (zero inline Lucid rendering remains in `src/Api/{Accounts,Budget,Categories,Import,Recurring,Reports,Transactions}.hs`).
  - Wired `Db.Budget.loadBudgetHistory` into `Api.Budget` and `Api.Recurring`.
  - Flattened `Api.Import.handlePreview`/`handleCommit`, `Api.Budget.assignHandler`, `Api.Accounts.reconcileAccountHandler`, and `Api.Categories.createCategoryHandler` into flat `ExceptT` flows; surfaced `NameTooLong`/`InvalidCharacters` on `/accounts` and `/categories` and `commitImportBatch` rollbacks (`400`) via `domainErrorText` while preserving test-pinned `accountErrorText`/`categoryErrorText`/`reconciledErrorText` wording and `Import.handleCommit`'s `invalidSubmission` `200` contract.
  - Switched all `Capture "id"` parameters across `Api.Accounts`, `Api.Categories`, and `Api.Recurring` to typed domain IDs.
  - Fixed `Api.View.Recurring.editRuleForm` (`categoryChoicesFor`/`categoryOptionSelected`) to keep an archived target category selected as `(archived)`, and fixed `Api.View.Recurring.fundedBanner` to ignore negative `?funded=` query params (`+2` tests in `test/Api/RecurringSpec.hs`).

---

## Verification & Adversarial Audit Verdict

- **Test Suite (`51ac37e`):** **453 examples, 0 failures, zero warnings** under `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"`.
- **HLint (`hlint src/ app/ test/`):** **No hints** (with temporary `Domain.Report` allowlist on `Data.Map.Strict.!` pending `AUDIT-30`).
- **Carbon Audit Verdict:** **PASS (`42bcc2b`..`51ac37e`).**

---

## Notes, Split Candidates & Next Up

- **`Api.Categories.hasNonZeroBalanceFromNowOn`:** Intentionally kept on its own 4-table `withReadSnapshot` rather than `loadBudgetHistory`, because Wave 3 (`AUDIT-34`) replaces it with an atomic `BEGIN IMMEDIATE` `Db.Category.archiveCategoryIfZero`.
- **Soft LOC Guideline Follow-Ups (Per Comment-Discipline Policy):** After genuine view extraction, `Api.Transactions` (`399` LOC), `Api.Import` (`389` LOC), and `Api.Recurring` (`248` LOC) sit above the soft ~200–220 LOC heuristic while retaining valuable rationale/invariant Haddocks; flagged as optional future form-validation splits rather than trimming useful comments.
- **Partial `Api.View.Common` Reuse (Low Priority):** Some views (`Api.View.Budget`, `Categories`, `Import`, `Recurring`, `Reports`) still retain local `table-wrapper`, `idText`, or `O(N)` `*NameFor` helpers, and `Api.View.Transactions` builds `accountNameMap`/`categoryNameMap` per row. Non-blocking; easy cleanup in future tracks.
- **Next Up — Session 4 / Wave 3 (`AUDIT-29`–`AUDIT-35`):**
  - Smart domain `newtype`s & `RecurringSchedule` / `RecurringRuleDraft` (`AUDIT-29`), `Camt053` / `Report` totality & removal of `Domain.Report` from `.hlint.yaml`'s `Map.!` allowlist (`AUDIT-30`), $O(T \log T)$ budget/report folds & scoped `fetchLinesGrouped` (`AUDIT-31`), `migrations/0005_schema_check_constraints.sql` (`AUDIT-32`), `async` + `temporary` WAL concurrency / PBT / XSS tests (`AUDIT-33`), and `AUDIT-34`–`AUDIT-35` Track E lifecycle/test follow-ups.

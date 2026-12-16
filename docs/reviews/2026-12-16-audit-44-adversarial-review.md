# Adversarial Review — `AUDIT-44` (`App.LedgerService`, 1-Snapshot Writes & Four-Surface Parity)

- **Reviewed Commits:** `2859135` + follow-up `437e448` on `refactor/audit-44-ledger-service-and-surface-parity`
- **Spec Reference:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-44`) + build-warning cleanup (`-split-sections`)
- **Date:** 2026-12-16
- **Auditor:** Carbon (Architect)
- **Verdict:** **PASS** (`AUDIT-44-F1` resolved and verified in `437e448`; `1,717` passing tests, `-Werror`, `0` HLint hints)

---

## Executive Summary

Commit `2859135` cleanly consolidates every ledger mutation and shared query (`recordInflow`, `recordSpending`, `recordTransfer`, `editInflow`, `editSpending`, `editTransfer`, `deleteTransaction`, `commitImportBatchWithWebhooks`, `syncExternalImport`, `moveBudgetMoney`, `coverOverspent`, `queryRegister`, `simulateForecastWithSettings`) behind `src/App/LedgerService.hs` and `src/Domain/EnvelopeEvents.hs`.

- `git grep` confirms **zero** remaining direct `Db.insert*`/`Db.update*`/`Db.deleteTransaction`/`Db.moveAssignment`/`Db.applyCoverOverspent`/`Db.commitImportBatch`/`projectScenario`/`dispatchWebhookEvent` calls in `src/Api/**`.
- `Db.SqlTraceSpec` empirically verifies `Text.count "FROM assignments" trace == 1` across 7 live HTTP mutating endpoints (including quick-add and `/import/commit`).
- `Api.V1Spec` verifies `BearerAuth`, per-operation `security`, all 7 query parameters + `{month}` path parameters, `requestBody` schemas, codec round-trip decoding of every documented example, signed `amountCents` documentation, and zero dangling `$ref`s.
- `Api.ParitySpec` covers four/five-surface write & webhook parity, `EnvelopeLowEvent` boundaries (`lowEnvelopeThreshold` overflow-free `divMod 5` + QuickCheck property in `Domain.EnvelopeEventsSpec`), rollover-aware before/after diffing, and `MoveSource` grammar without tautological assertions.
- `Infra.Webhook` emits zero `stdout`/`stderr` output, so running `withWebhookWorker` inside `--mcp --allow-writes` cannot corrupt stdio JSON-RPC framing.
- `-split-sections` is cleanly removed from `flag(release)` in both `package.yaml` and `bucktracker.cabal`.

However, adversarial inspection uncovered **one real functional bug** when an edit moves a spending transaction backward out of the latest month in the ledger while the user is viewing an earlier month (`AUDIT-44-F1`).

---

## Findings

### `AUDIT-44-F1` (Medium — Resolved in `437e448`): Under-Extended `budgetsAfter` Horizon on Backward-Date `editSpending` Causes Spurious `EnvelopeLowEvent` and Missed `CategoryOverspentEvent`

- **Locations:**
  - `src/App/LedgerService.hs:309-319` (`spendingOutcome`)
  - `src/Domain/EnvelopeEvents.hs:72-95` (`envelopeEvents`)
- **Failure Mechanics:**
  1. `editSpending` calls `spendingOutcome env splitLines tx LedgerChange { added = [tx], removed = [old] }`.
  2. `spendingOutcome` loads `snapshot <- loadBudgetHistorySnapshot env.conn env.viewedMonth`, which folds `budgetsAfter` only through `monthsThrough env.viewedMonth assignments txsAfter` (`max env.viewedMonth` and months present in `txsAfter` / `assignments`).
  3. Suppose `old.date` lies in a later month `M_old > env.viewedMonth` (e.g., `2026-04` while viewing `2026-03`) and `old` was the **only** activity in `M_old`. When the user edits `old` to move its date back into `2026-03`, `M_old` disappears from `txsAfter`, so **`M_old` is absent from `budgetsAfter`**.
  4. `Domain.EnvelopeEvents.envelopeEvents` builds `touched` from `change.added ++ change.removed`, which **includes `M_old`**. `budgetsBefore` is folded through `Map.lookupMax touched = M_old` (seeing the real pre-edit rolled-over balance in `M_old`), while `budgetFor M_old budgetsAfter` hits the `Nothing` fallback (`MonthlyBudget M_old [] zeroCents`), silently treating `M_old`'s post-edit balance as **`0`**!
  5. **Concrete Failure A (False Positive `EnvelopeLowEvent`):** Seed `Groceries` with a `€50.00` goal (`threshold = €10.00`), `€15.00` assigned in `2026-03`, and a `-€1.00` expense in `2026-04` (so `2026-04` balance is `€14.00 >= €10.00`). While viewing `2026-03`, edit that expense's date from `2026-04` to `2026-03`. After the edit, `2026-04` still holds `€14.00` (healthy), yet `balanceBefore 2026-04 = €14.00 >= €10.00` and `balanceAfter 2026-04 = €0.00 < €10.00`, firing a bogus **`EnvelopeLowEvent 2026-04 "Groceries" (Cents 0) (Cents 1000)`**.
  6. **Concrete Failure B (False Negative `CategoryOverspentEvent`):** Under `CarryCategoryDebt`, seed `Groceries` with `-€20.00` in `2026-03` and a `+€25.00` refund in `2026-04` (`+€5.00` in `2026-04`). While viewing `2026-03`, edit that refund to `Leisure` in `2026-03`. `2026-04` Groceries drops from `+€5.00` to `-€20.00`, yet `budgetFor 2026-04 budgetsAfter` returns `[]` and silently drops `CategoryOverspentEvent`.
- **Required Fix:**
  1. In `src/App/LedgerService.hs` (`spendingOutcome`), fold the single post-commit snapshot through `horizonYm = foldl' max env.viewedMonth (map (dayToYearMonth . (.date)) change.removed)` so `snapshot.budgets` covers both `env.viewedMonth` and every month in `touched` (still strictly **1** `loadBudgetHistorySnapshot` call).
  2. In `src/Domain/EnvelopeEvents.hs` (`envelopeEvents`), guard `budgetsAfter` against any pure caller passing an under-extended budget list: if `Map.lookupMax touched` exceeds the last month in `budgetsAfter` (or `budgetsAfter` is empty), refold `budgetsAfter` through `lastMonth` via `budgetHistory`; otherwise reuse `budgetsAfter` directly with zero extra work.
- **Acceptance Criteria:**
  - [x] **Red-Green Test (`test/Api/ParitySpec.hs`):** Verified Red failure (`[EnvelopeLowEvent ... (Cents 0) (Cents 1000)]`) before fix and Green (`[]`) after in `437e448`.
  - [x] **Pure / Negative Test (`test/Domain/EnvelopeEventsSpec.hs` & `test/Api/ParitySpec.hs`):** Verified Red failure (`[]`) before fix and Green (`[CategoryOverspentEvent 2026-04 "Groceries" (Cents 2000) (Cents 0)]`) across all 3 budget horizons (`April`, `March`, `empty`) in `437e448`.
  - [x] `Db.SqlTraceSpec` continues to verify `Text.count "FROM assignments" trace == 1` on `/transactions/1/edit-spending`.
  - [x] `stack test --fast --ghc-options="-Werror"` (`1,717` examples, `0` failures) and `hlint src/ app/ test/` (`0` hints) pass clean.
  - [x] Bonus: `test/Domain/EnvelopeEventsSpec.hs` now compares `toInteger balance * 5 < toInteger targetCents`.

---

## Non-Blocking Observations (Tracked for Future PRs)

1. **`editInflow` / `editSpending` pre-read outside transaction (`src/App/LedgerService.hs:165, 175`):** `old <- Db.getTransaction` runs in a separate read before `Db.updateInflow`/`Db.updateSpending`'s `BEGIN IMMEDIATE` transaction (mild TOCTOU if two concurrent writers edit the same `txId`). Low risk in single-user local SQLite; natural cleanup during `AUDIT-47` (`WriteTx` lockdown) by having `updateInflow`/`updateSpending` return `(old, new)` from inside the same write transaction.
2. **QuickCheck overflow hardening (`test/Domain/EnvelopeEventsSpec.hs:16`):** `(balance * 5 < targetCents)` works today because `genPositiveCents` generates bounded amounts, but comparing as `Integer` (`toInteger balance * 5 < toInteger targetCents`) future-proofs the property against `Int64` multiplication overflow if `genPositiveCents` ever widens.
3. **Spec differences approved:** Using lightweight `LedgerEnv` instead of `AppEnv` (so `--mcp` doesn't need web-only `CsrfToken`/`AssetManifest`) and omitting unused snapshots from `recordTransfer`/`deleteTransaction`/`moveBudgetMoney` are cleaner than the draft signature and align fully with the single-snapshot principle.

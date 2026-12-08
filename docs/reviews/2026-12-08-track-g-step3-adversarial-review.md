# Track G Step G-3 Adversarial Security & Correctness Audit

- **Date:** 2026-12-08
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `cec119e` (`feat(budget): Track G Step G-3 — quick-budget actions on /budget`) on branch `feat/track-g-step3-quick-budget`
- **Specification:** [`docs/phases/track-g-daily-driver-polish-spec.md`](../phases/track-g-daily-driver-polish-spec.md) (§4, §6.1.3)
- **Verdict:** **PASS (`cec119e`)** — cleared for merge to `main` with zero blocking findings (`955` passing tests under `-Werror`, `0` HLint hints, `stack bench --no-run-benchmarks` green, and mutation spot-check verified).

---

## 1. Verified Strengths & Invariant Audit

1. **Pure Domain Planning (`src/Domain/Budget.hs:396-468`):**
   - `CopyAssignmentMode` (`FillEmptyOnly | OverwriteAllActive`) unifies `copyAssignmentsFromPreviousMonth` on one shared comprehension without duplicating `FillEmptyOnly` logic.
   - `coverOverspentPlan` filters to active categories (`Set.member cm.categoryId activeIds`), processes overspent categories deterministically (`sortOn (.categoryId)`), bounds allocations strictly by `max zeroCents mb.readyToAssign`, and returns explicit `CoverOverspentPlan { assignments, uncovered }` without ever inventing money or violating Invariant 1 (`budgetBalancesAccounts`).
2. **Atomic Persistence, Single Checkout & HTMX UI (`src/Api/Budget.hs:345-394`, `src/Api/View/Budget.hs:95-153`):**
   - `coverOverspentHandler` runs inside `runConnMutation` (single `withConnEnv` checkout) using one `Db.loadBudgetHistory` snapshot followed by `Db.setAssignmentsBatchIfActive` (`withImmediateTransactionE`), preserving `?month=` via `returnMonth` and swapping `#budget-content` (`morph:outerHTML`).
   - `copyPreviousOverwriteForm` gates destructive overwrites behind `hxConfirm_`, while `coverOverspentForm` surfaces insufficient Ready-to-Assign shortfalls via `coverOverspentMessage`.
3. **QuickCheck Lawfulness, Tautology Gate & Mutation Proof (`test/Domain/BudgetSpec.hs`, `test/Api/BudgetSpec.hs`, `test/Api/SecuritySpec.hs`):**
   - No new hand-written lawful type-class instances were introduced (`CopyAssignmentMode` and `CoverOverspentPlan` use standard derived instances only).
   - Verified `OverwriteAllActive` idempotence and Invariant 1 preservation, `coverOverspentPlan` RTA-bound/Invariant 1/shortfall elimination QuickCheck laws, archived-category exclusion, live HTTP persistence (`POST /budget/cover-overspent` + `copyMode=overwrite`), no-op and partial-RTA warning paths, and CSRF `403` enforcement (`955 examples, 0 failures`, `0` HLint hints).
   - Verified post-implementation mutation spot-check (`archived` guard removal in `coverOverspentPlan` broke `BudgetSpec` loudly before revert).

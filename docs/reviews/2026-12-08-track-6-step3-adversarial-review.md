# Track 6 Step `SET-3` Adversarial Security & Correctness Audit

- **Date:** 2026-12-08
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `7dc9c21` (`feat(budget): Track 6 Step SET-3 — category targets/goals`) on branch `feat/track-6-step3-category-goals`
- **Resolution Commit:** `274e0b4` (`fix(budget): SET3-01 — categoryGoalHandler no longer reads stale target year/month for non-target_by_month goals`)
- **Specification:** [`docs/phases/track-settings-and-budget-algebra-spec.md`](../phases/track-settings-and-budget-algebra-spec.md) (§4, §6.1.3)
- **Verdict:** **PASS — RESOLVED IN `274e0b4`** (cleared for merge to `main`; `SET3-01` verified with Red-Green proof, mutation spot-check, `1,149` passing tests under `-Werror`, `0` HLint hints, and `stack bench --no-run-benchmarks` green).

---

## 1. Verified Strengths & Tautological/Lawfulness Audit

1. **Pure Goal Engine & Schema Integrity (`migrations/0011_category_goals.sql`, `src/Domain/Goal.hs`, `src/Db/Goal.hs`):**
   - `migrations/0011_category_goals.sql` enforces `category_id PRIMARY KEY REFERENCES categories(id) ON DELETE CASCADE`, `target_cents > 0`, `[1900..2200]` / `[1..12]`, and the coupled `(goal_kind = 'target_by_month')` `CHECK` matching `schema-squash-v1-spec.md`. *(Tiny cleanup optional later: `PRAGMA foreign_keys = ON` inside `0011` is redundant with `Db.Pool.openConfigured` and ignored inside `BEGIN IMMEDIATE`.)*
   - `goalUnderfunded` implements all three §4 formulas cleanly (`ceilDivCents` avoids downward rounding loss; `k = max 0 delta + 1` prevents `<= 0` division on past-due `TargetByMonthGoal`), and `fundUnderfundedGoals` composes via `max goalNeed recurringNeed` (join-semilattice) skipping archived categories/rules.
   - `Db.Goal.setCategoryGoal` enforces `requireActiveCategory` atomically inside `withImmediateTransactionE` (no `SQLError` `500` on archived/missing categories), and `Db.Field.GoalKind` includes `TextEnum` QuickCheck round-trip coverage.
2. **UI & Tests (`test/Domain/GoalSpec.hs`, `test/Db/GoalSpec.hs`, `test/Api/BudgetSpec.hs`, `test/Api/SecuritySpec.hs`):**
   - `GOAL-1` QuickCheck laws (idempotence, zeroes underfunded, archived exclusion, Invariant 1 preservation), `0011` `CHECK` constraint rejections, `"Goal"` popover + pill + `"Fund Underfunded"`, CSRF `403` coverage, and the `max` -> `<>` mutation spot-check are all non-tautological (`1,148` tests passing, `0` HLint hints).

---

## 2. Adversarial Audit Findings (`SET3-01`)

### `SET3-01` [HIGH] `categoryGoalHandler` Reads `formGoalYear` / `formGoalMonth` Even When `kind /= TargetByMonth`

- **Locations:**
  - `src/Api/Budget.hs:460-467` (`categoryGoalHandler`)
  - `src/Api/Budget.hs:192-194` (`CategoryGoalForm` Haddock) & `src/Api/View/Budget.hs:509-513` (`goalToggle` Haddock)
- **Failure Mechanic:**
  1. Both `CategoryGoalForm`'s Haddock (`src/Api/Budget.hs:192-194`) and `goalToggle`'s Haddock (`src/Api/View/Budget.hs:509-513`) explicitly state: *"`formGoalYear`/`formGoalMonth` are only read back when `formGoalKind` is exactly `\"target_by_month\"`."*
  2. In `categoryGoalHandler` (`src/Api/Budget.hs:463-465`), however, `mYear` and `mMonth` are parsed unconditionally for every `kind`, and passed directly to `mkCategoryGoal kind amt mYear mMonth`.
  3. Once a user saves a `"target_by_month"` goal (which pre-fills `formGoalYear` and `formGoalMonth` inputs inside the popover), switching the dropdown to `"monthly_funding"` or `"target_balance"` without manually clearing those two fields sends non-`Nothing` year/month values, causing `mkCategoryGoal` (`src/Domain/Goal.hs:105-106`) to reject the save with `Left InvalidGoalTargetMonth` (`"Target month must be between 1 and 12."` / `"Target year/month is only valid for Target by month."`).
- **Acceptance Criteria:**
  - [x] In `categoryGoalHandler` (`src/Api/Budget.hs:460-467`), parse `form.formGoalYear` / `form.formGoalMonth` **only** when `kind == TargetByMonth`, passing `(Nothing, Nothing)` to `mkCategoryGoal` for `MonthlyFunding` and `TargetBalance` (matching `parseSurplusOverride`'s `SET1-02` pattern right above it).
  - [x] Add a Red-Green regression test in `test/Api/BudgetSpec.hs` that first saves a `target_by_month` goal and then switches it to `monthly_funding` (or `target_balance`) while submitting stale non-empty `formGoalYear` / `formGoalMonth` fields, verifying the update succeeds and clears/updates the goal.
  - [x] Run a temporary mutation spot-check on `SET3-01` (re-drop the `TargetByMonth` guard), confirm `stack test` fails loudly, revert cleanly, and verify `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, and `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"` all pass cleanly.
- **Status:** Resolved (`274e0b4`).

# Track 6 Step `SET-2` Adversarial Security & Correctness Audit

- **Date:** 2026-12-08
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `3dbc311` (`feat(budget): Track 6 Step SET-2 — parametric rollover algebra`) on branch `feat/track-6-step2-rollover-algebra`
- **Specification:** [`docs/phases/track-settings-and-budget-algebra-spec.md`](../phases/track-settings-and-budget-algebra-spec.md) (§3, §6.1.2)
- **Verdict:** **PASS (`3dbc311`)** — cleared for merge to `main` with zero blocking findings (`1,100` passing tests under `-Werror`, `0` HLint hints, `stack bench --no-run-benchmarks` green, and mutation spot-check verified).

---

## 1. Verified Strengths & Invariant Audit

1. **Migration & Database Integrity (`migrations/0010_category_rollover_policies.sql`, `src/Db/Category.hs`, `src/Db/Budget.hs`):**
   - Adds nullable `overspend_policy`, `surplus_policy`, and `surplus_cap_cents` columns to `categories` with enum `CHECK` constraints plus `BEFORE INSERT`/`BEFORE UPDATE` triggers enforcing the `(surplus_policy = 'cap_carry_at') <-> (surplus_cap_cents >= 0)` coupling cleanly around SQLite `ALTER TABLE ADD COLUMN`.
   - `Db.Budget.loadBudgetHistoryTx` and `archiveCategoryIfClean` resolve `UserSettings` + category overrides inside their existing single `ReadTx`/`WriteTx` snapshots (`Track B §1.4` intact), so archiving checks also respect active `CarryCategoryDebt` / `SweepToRta` / `CapCarryAt` policies.
2. **Jordan-Split Algebra & Shared Code Path (`src/Domain/Settings.hs`, `src/Domain/Category.hs`, `src/Domain/Budget.hs`):**
   - `rolloverCategoryMonthWith` computes `jordanSplit (available cm)` and applies `(carryPlus, carryMinus)` with defensive `max zeroCents cap`, preserving `r.carry <> r.rtaAdjustment == available cm` identically across all policy combinations.
   - `rolloverMonths` and `rolloverCategoryMonth` delegate directly to `rolloverMonthsWith` / `rolloverCategoryMonthWith` via `defaultCategoryRolloverPolicy` (zero duplicated fold logic).
   - `carriedDebtTotal` sums negative `carriedIn` balances (`mconcat [min zeroCents cm.carriedIn | cm <- mb.categoryMonths]`) cleanly for the `.rta-bar` warning pill.
3. **API Validation & CSP-Clean UI (`src/Api/Budget.hs:370-405`, `src/Api/View/Budget.hs:96-146,425-467`):**
   - `parseSurplusOverride` applies `SET1-02`'s lesson directly (`surplusCap` parsed only when `policySurplus == "cap_carry_at"`), preventing stale cap strings from blocking switches back to `"keep_in_category"` or `"sweep_to_rta"`.
   - Category policy popover uses native `popover="auto"` (`id="policy-cat-<id>"`) + `hxPostForm_` (`morph:outerHTML`) preserving `returnMonth`, and `.rta-bar` renders `carriedDebtBanner` (`<p class="banner warning">`) with `formatMoney locale`.
4. **QuickCheck `ALG-1`, Tautology Gate & Mutation Proof (`test/Domain/BudgetSpec.hs`, `test/Db/CategorySpec.hs`, `test/Api/BudgetSpec.hs`):**
   - Verified `ALG-1` multi-month `budgetBalancesAccounts` under mixed per-category `(OverspendPolicy, SurplusPolicy)` policies, `Rollover.carry <> rtaAdjustment == available`, concrete "Red Arrow Right" vs `StrictRtaReset` vs `SweepToRta` vs `CapCarryAt` cases, `carriedDebtTotal`, HTTP persistence + amber pill rendering, and mutation spot-check (`1,100` passing tests, `0` HLint hints).

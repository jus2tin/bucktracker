# Post-Track-E Adversarial Security & Correctness Audit

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `311b299` (`feat(recurring): Track E recurring obligations & sinking funds`)
- **Specification:** [`docs/phases/track-e-recurring-spec.md`](../phases/track-e-recurring-spec.md)
- **Verdict:** **PASS WITH FOLLOW-UP TICKETS** — **0 blocking, security, or ledger-corrupting defects**. Track E is cleared on `main`; net-new tickets `AUDIT-34` and `AUDIT-35` join the post-Track-E queue alongside previously logged `AUDIT-17`, `AUDIT-20`, `AUDIT-28`, `AUDIT-29`, and `AUDIT-31`.

---

## 1. Verified Strengths & Architectural Controls

1. **100% Pure Integer Arithmetic (`Domain.Recurring`):**
   - Zero `Double`/`Float` anywhere in Track E.
   - `monthlyAccrualForMonth` uses `Domain.Types.splitEvenly` across each `n`-month billing cycle ending on the due month (`cycleSlice`), putting remainder cents on the earliest slices so every run of `cadencePeriodMonths` consecutive months sums to exact `rrAmount r` (`E-1`).
   - `baselineMonthlyAmount` widens `centsValue` to `Integer` (`12 * sumMonthly + 4 * sumQuarterly + sumAnnual`) and performs a single pooled ceiling division `(weightedSum + 11) \`quot\` 12`, avoiding per-rule rounding drift and downward rounding of Track F's emergency-runway denominator.
2. **Clean Ledger Separation (`DECISIONS.md` §10):**
   - `migrations/0004_recurring_rules.sql` keeps `recurring_rules` strictly outside `transactions` and `transaction_lines`; zero synthetic/phantom ledger rows are ever inserted.
   - `Db.Recurring.applyFundingPlan` runs inside a single `withImmediateTransaction` and writes only standard `assignments` rows via `Db.Assignment.setAssignment`, never lowering existing higher assignments (`existing < req`) and returning `0` on idempotent re-clicks.
3. **Consistent Snapshot Reads & HTTP Hardening (`Api.Recurring`):**
   - `renderPage` borrows one `Connection` via `withConn` and loads `accounts`, `categories`, `assignments`, `txs`, and `rules` inside a single `withReadSnapshot`.
   - Every mutating `<form>` uses `Api.Html.csrfForm_` (256-bit CSRF defense), returns `303 See Other` PRG redirects to fixed internal paths (`/recurring` or `/recurring?month=...&funded=...`) with zero open-redirect or header-injection vectors, and renders validation/`DomainError`/missing-id failures as `400` or `404` HTML pages via `errorBanner` (never a bare `500`).
   - Strict CSP compliance: zero inline `style=` attributes or inline `<script>` tags; status badges use Pico CSS tokens and `color-mix(in oklab, ...)` in `static/app.css` (`.badge-status`, `.badge-paid`, `.badge-funded`, `.badge-due`).
4. **Database Schema Defense in Depth (`migrations/0004_recurring_rules.sql`):**
   - `CHECK` constraints enforce `length(trim(name)) > 0`, `length(trim(payee_match)) > 0`, `amount > 0`, `cadence IN ('monthly', 'quarterly', 'annual')`, `expected_day BETWEEN 1 AND 31`, cadence-coupled `anchor_month` (`NULL` iff monthly; `1..12` otherwise), `is_fixed_obligation IN (0, 1)`, and `REFERENCES categories(id) ON DELETE RESTRICT`.

---

## 2. Spec Clarification Validated (Invariant E-3)

Claude flagged a mathematical edge case in the original phrasing of Invariant E-3 in `docs/phases/track-e-recurring-spec.md` §6.1 ("Adding any active fixed rule with `amount > 0` strictly increases `fixedObligationMonthlyBaseline`"):

- Under pooled ceiling division `ceil((12 * sumMonthly + 4 * sumQuarterly + sumAnnual) / 12)`, adding a small annual or quarterly rule to an already-rounded-up pool can leave the integer ceiling unchanged (e.g., an existing `€0.01` annual rule gives `ceil(1 / 12) = €0.01`; adding a second `€0.01` annual rule gives `ceil(2 / 12) = €0.01`).
- **Audit Resolution:** Claude's implementation and QuickCheck assertions in `test/Domain/RecurringSpec.hs:111-131` are mathematically exact:
  1. `fixedObligationMonthlyBaseline [] == zeroCents`.
  2. Adding any active fixed rule is **non-decreasing** (`>=`).
  3. Once at least one active fixed rule with `amount > 0` exists, `fixedObligationMonthlyBaseline` is **strictly positive** (`> zeroCents`).
  4. Archiving a rule removes its contribution completely.
- [`docs/phases/track-e-recurring-spec.md`](../phases/track-e-recurring-spec.md) §6.1 has been amended to match this provable invariant.

---

## 3. Cross-Reference to Pre-Queued Post-Track-E Tickets (No Duplication)

The following Track E observations are already tracked in the approved post-Track-E remediation queues and are cross-referenced here rather than duplicated:

- **`AUDIT-17` [CRITICAL — Domain Encapsulation & `OverloadedRecordDot`]:** [`2026-11-30-domain-encapsulation-and-optics-audit.md`](2026-11-30-domain-encapsulation-and-optics-audit.md) — `src/Domain/Recurring.hs` exports all 10 raw `rr*` record selectors alongside `RecurringRule` (and `src/Api/Recurring.hs:49` imports `RecurringRule (..)`), allowing unvalidated record-update syntax `r { rrAmount = cents (-500), rrExpectedDay = 99 }`. Remediated by sealing `RecurringRule` behind read-only `GHC.Records.HasField` instances + `OverloadedRecordDot` / `NoFieldSelectors` and migrating `RecurringRuleView` / `RecurringMonthSummary` to unprefixed fields under `DuplicateRecordFields, NoFieldSelectors`.
- **`AUDIT-20` [HIGH — Overflow-Safe Parsing]:** [`2026-11-30-hardening-and-decomposition-queue.md`](2026-11-30-hardening-and-decomposition-queue.md) — `src/Api/Recurring.hs:259-267` (`parseInt64Text`, `parseIntText`) use unbounded `Data.Text.Read.decimal` into `Int64`/`Int`, wrapping modulo $2^{64}$ on `>= 20`-digit inputs (`rfExpectedDay`, `rfAnchorMonth`, `rfCategoryId`).
- **`AUDIT-28` [HIGH — View Decomposition & Form Fixes]:** [`2026-11-30-hardening-and-decomposition-queue.md`](2026-11-30-hardening-and-decomposition-queue.md) — (a) `src/Api/Recurring.hs:426` (`editRuleForm`) filters the category `<select>` to `activeCategories`, dropping an archived target category when editing another field; (b) `src/Api/Recurring.hs:298-302` (`fundedBanner`) renders `"OK: All recurring categories already funded..."` on negative `?funded=` query params; (c) extracts Lucid markup from the 499-LOC `Api.Recurring` into `src/Api/View/Recurring.hs`, switches `Capture "id" Int64` to `RecurringRuleId`, and consolidates `domainErrorText` into `Api.Error`.
- **`AUDIT-29` [MEDIUM — Algebraic Domain Types]:** [`2026-11-30-hardening-and-decomposition-queue.md`](2026-11-30-hardening-and-decomposition-queue.md) — Replaces `rrCadence` + `rrAnchorMonth` with `RecurringSchedule`, introduces `PositiveCents`, `DayOfMonth`, `MonthOfYear`, and `RecurringRuleDraft` to eliminate `fromMaybe 1` (`src/Domain/Recurring.hs:199-200`), `maybe "?"` (`src/Api/Recurring.hs:482`), and 8-tuple / 9-argument positional plumbing.
- **`AUDIT-31` [MEDIUM — Query Efficiency]:** [`2026-11-30-hardening-and-decomposition-queue.md`](2026-11-30-hardening-and-decomposition-queue.md) — `src/Db/Recurring.hs:137-140` (`isActiveCategory`) loads the full `categories` table instead of a single-row `SELECT archived_at FROM categories WHERE id = ?`.

---

## 4. Net-New Track E Follow-Up Tickets (`AUDIT-34`..`AUDIT-35`)

### `AUDIT-34` [MEDIUM] Archived Target Category Lifecycle Drift Between `/categories` and `/recurring`

- **Locations:**
  - `src/Api/Categories.hs:147-161` (`archiveCategoryHandler`)
  - `src/Db/Recurring.hs:149-151` (`unarchiveRecurringRule`)
  - `src/Domain/Recurring.hs:289-328, 338-353` (`evaluateRecurringMonth` vs `computeFundingPlan`)
- **Failure Mechanic:**
  1. `computeFundingPlan` (`Domain/Recurring.hs:342-352`) correctly excludes rules whose target category is archived (`Set.member (rrCategoryId r) activeCatIds`).
  2. However, `Api.Categories.archiveCategoryHandler` only checks `hasNonZeroBalanceFromNowOn` — it allows archiving a category while active `recurring_rules` still point to it.
  3. Similarly, `Db.Recurring.unarchiveRecurringRule` executes `UPDATE recurring_rules SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL` without checking `isActiveCategory` (or running inside `withImmediateTransactionE`).
  4. Meanwhile, `evaluateRecurringMonth` (`Domain/Recurring.hs:301-328`) evaluates all active rules regardless of whether their target category is archived.
  5. **User-visible contradiction:** If a rule's target category is archived (or the rule is unarchived onto an archived category), `/recurring` counts the rule in `rmsRemainingUnfunded` and displays a red `Due` badge, yet clicking **Fund All Recurring** skips it (`applyFundingPlan` returns `0`) and shows `"OK: All recurring categories already funded"` directly above the non-zero `Remaining Unfunded` KPI card.
- **Acceptance Criteria:**
  - [x] Block archiving a `Category` while any active (unarchived) `recurring_rule` references `target_category_id` (inside `Db.Category.archiveCategoryIfZero` in `AUDIT-22` / `Api.Categories.archiveCategoryHandler`, mirroring active-child `CategoryGroup` protection) with a clear error banner.
  - [x] Guard `Db.Recurring.unarchiveRecurringRule` inside `withImmediateTransactionE` (`AUDIT-21`) to check `isActiveCategory` and return `Left ArchivedTargetCategory` when the rule's target category is archived or missing; handle it as `400` `errorBanner` in `Api.Recurring.unarchiveRecurringHandler`.
  - [x] Ensure `evaluateRecurringMonth` and `computeFundingPlan` cannot diverge on archived target categories (either enforce via the lifecycle guards above plus defense-in-depth status/warning handling if an archived-category rule ever exists in storage).
  - [x] Add regression tests in `test/Db/RecurringSpec.hs` and `test/Api/CategoriesSpec.hs` / `test/Api/RecurringSpec.hs`.
- **Status:** Resolved (`f299779`, tightened in `e9dc06a` via atomic `Db.Budget.archiveCategoryIfClean` uniting `CategoryHasNonZeroBalance` + `CategoryHasActiveRecurringRules` in one `withImmediateTransactionE`).

---

### `AUDIT-35` [LOW] Track E Test Blind Spots & Defense-in-Depth Polish

- **Locations:**
  - `test/Domain/RecurringSpec.hs:33-41, 199-212`
  - `test/Api/RecurringSpec.hs`
  - `src/Domain/Recurring.hs:272-276` (`isPaidInMonth`)
  - `src/Api/Recurring.hs:415-417` (`ruleActions` inline edit panel)
- **Findings:**
  1. **Direct smart-constructor validation untested in `Domain.RecurringSpec`:** `genActiveRule` and every unit test in `test/Domain/RecurringSpec.hs` call `unsafeReconstructRecurringRule`; `mkRecurringRule` and `validateRecurringInputs` rejection paths (`EmptyName`, `InvalidCharacters`, `NameTooLong`, `RecurringAmountMustBePositive`, `InvalidExpectedDay`, `InvalidAnchorMonth`) have no dedicated pure unit tests.
  2. **Mislabelled same-category partial funding test:** `test/Domain/RecurringSpec.hs:199-212` (`"partial multi-rule funding"`) places `rule1` in `cat1` and `rule2` in `cat2`, so it never exercises `evaluateRecurringMonth`'s same-category pooling (`Map.fromListWith (<>)`) when two rules share one `CategoryId` and `cmAssigned` covers only one of them (both must show `StatusDue` unless `StatusPaid`!).
  3. **API handler coverage gaps in `test/Api/RecurringSpec.hs`:** Missing tests for (a) `POST /recurring/fund` with `mode=all` funding both fixed and discretionary rules while preserving `budgetBalancesAccounts` / expected `Ready to Assign` math, (b) `400` rejection when `POST /recurring` targets an archived category, and (c) non-monthly (`quarterly`/`annual`) rule creation + missing/invalid `rfAnchorMonth` `400` response.
  4. **Defense-in-depth & UI polish:**
     - In `Domain.Recurring.isPaidInMonth` (`:272-276`), guard `not (Text.null needle)` explicitly so even an `unsafeReconstructRecurringRule` fixture with blank `payeeMatch` never matches every transaction in the month (`Text.isInfixOf "" _ == True`).
     - During `AUDIT-28` (`Api.View.Recurring`), consider rendering the 9-field `editRuleForm` in a full-width sub-row (`tr.tx-edit-row` `:has()` pattern from `v0.1.1`) rather than inside the narrow trailing `Actions` `<td>` cell.
- **Acceptance Criteria:**
  - [x] Add `mkRecurringRule` / `validateRecurringInputs` validation unit tests and a true same-category two-rule `evaluateRecurringMonth` pooling test in `test/Domain/RecurringSpec.hs`.
  - [x] Add `mode=all`, archived-category `400`, and quarterly/annual `rfAnchorMonth` tests in `test/Api/RecurringSpec.hs`.
  - [x] Guard `not (Text.null needle)` in `Domain.Recurring.isPaidInMonth`.
  - [x] Evaluate moving `editRuleForm` into a full-width `:has()` sub-row during `AUDIT-28`.
- **Status:** Resolved (`60bfda5`; `editRuleForm` sub-row evaluated and skipped as cosmetic against pinned HTML assertions).

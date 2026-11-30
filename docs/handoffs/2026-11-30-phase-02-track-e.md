# Handoff: Phase 2 — Track E (Recurring Obligations & Sinking Funds)

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect)
- **Phase Plan & Spec:** [`phase-02-hardening-and-forecasting.md`](../phases/phase-02-hardening-and-forecasting.md), [`track-e-recurring-spec.md`](../phases/track-e-recurring-spec.md)
- **Audit Report:** [`2026-11-30-post-track-e-audit.md`](../reviews/2026-11-30-post-track-e-audit.md)
- **Commit on `main`:**
  - `311b299` — `feat(recurring): Track E recurring obligations & sinking funds`

---

## Summary of Completed Deliverables

- **Schema Migration (`migrations/0004_recurring_rules.sql`):**
  - Added `recurring_rules` table (`target_category_id REFERENCES categories(id) ON DELETE RESTRICT`, `CHECK` constraints on trimmed `name`/`payee_match`, `amount > 0`, `cadence`, `expected_day BETWEEN 1 AND 31`, cadence-coupled `anchor_month`, and `is_fixed_obligation IN (0, 1)`) plus `idx_recurring_rules_active_cat`.
  - Updated pre-existing hardcoded migration-count assertions (`3 -> 4`) in `test/Db/MigrationsSpec.hs` and `test/Db/PoolSpec.hs`.
- **Pure Recurring Engine (`src/Domain/Recurring.hs`, `src/Domain/Types.hs`, `src/Domain/Error.hs`, `src/Domain.hs`, `test/Domain/RecurringSpec.hs`):**
  - Added `RecurringRuleId`, `RecurringCadence` (`cadenceToText`/`cadenceFromText`), and `DomainError` constructors (`RecurringAmountMustBePositive`, `InvalidExpectedDay`, `InvalidAnchorMonth`, `ArchivedTargetCategory`).
  - Implemented `RecurringRule` smart constructor (`mkRecurringRule` / `validateRecurringInputs` / `unsafeReconstructRecurringRule`), `clampDayInMonth`, `cadencePeriodMonths`, `isDueInMonth`, cycle-exact `monthlyAccrualForMonth` backed by `Domain.Types.splitEvenly`, pooled `Integer`-widened ceiling baselines (`baselineMonthlyAmount`, `fixedObligationMonthlyBaseline`, `discretionaryMonthlyBaseline`), `evaluateRecurringMonth` (outflow-only case-insensitive `StatusPaid` matching and category-pooled `StatusFunded`/`StatusDue`), and idempotent `computeFundingPlan` (`FundFixedOnly` / `FundAll`).
  - QuickCheck coverage of invariants `E-1`..`E-5` plus unit tests for `StatusPaid` outflow-only matching and multi-rule evaluation.
- **Persistence Layer (`src/Db/Recurring.hs`, `src/Db/Field.hs`, `test/Db/RecurringSpec.hs`):**
  - Added `FromField`/`ToField` orphan instances for `RecurringRuleId` and `RecurringCadence` in `Db.Field`.
  - Implemented `listRecurringRules`, `getRecurringRule`, `insertRecurringRule`, `updateRecurringRule` (both checking `isActiveCategory` inside `withImmediateTransaction`), idempotent `archiveRecurringRule` / `unarchiveRecurringRule`, and atomic `applyFundingPlan` (writing ordinary `Db.Assignment.setAssignment` rows only — zero synthetic transactions per `DECISIONS.md` §10).
- **Routes, Handlers & Styling (`src/Api/Recurring.hs`, `src/Api.hs`, `src/Api/Html.hs`, `static/app.css`, `test/Api/RecurringSpec.hs`):**
  - Mounted `RecurringApi` (`GET /recurring`, `POST /recurring`, `POST /recurring/:id/edit`, `POST /recurring/:id/archive`, `POST /recurring/:id/unarchive`, `POST /recurring/fund`) and added `"Recurring"` to `Api.Html.page`'s `<nav>`.
  - Uses single-checkout `withConn` + `withReadSnapshot` on GET/error renders, `303 See Other` PRG redirects on successful mutations, and `400`/`404` HTML `errorBanner` responses (never bare `500`), with `csrfForm_` CSRF enforcement and pure CSS token status badges (`.badge-status`, `.badge-paid`, `.badge-funded`, `.badge-due`, `.rule-payee-subtitle`) in `static/app.css`.

---

## Verification & Adversarial Audit Verdict

- **Developer Test Run:** **409 examples, 0 failures, 0 warnings** under `-Wall -Werror`, zero `Double`/`Float`, zero inline `style=` or inline JS, and zero new Cabal dependencies beyond `containers` in `bucktracker-test` (`package.yaml` / `bucktracker.cabal`). *(Note: Claude invoked the freshly built test binary directly because a stray `bucktracker-exe.exe` PID 27404 from an earlier session locked the install-copy target during `stack test`; verified no `bucktracker-exe` process remains running as of handoff.)*
- **Carbon Audit Verdict:** **PASS WITH FOLLOW-UP TICKETS (0 blocking, security, or ledger-corrupting issues).**
  - Endorsed Claude's mathematical refinement of **Invariant E-3** (pooled ceiling division is non-decreasing `>=` on rule addition and strictly positive `> zeroCents` once at least one active fixed rule exists; [`track-e-recurring-spec.md`](../phases/track-e-recurring-spec.md) §6.1 updated).
  - Cross-referenced existing post-Track-E tickets touching `Recurring` (`AUDIT-17`, `AUDIT-20`, `AUDIT-28`, `AUDIT-29`, `AUDIT-31`) and logged two net-new follow-up tickets in [`2026-11-30-post-track-e-audit.md`](../reviews/2026-11-30-post-track-e-audit.md):
    - `AUDIT-34` [MEDIUM]: Archived target category lifecycle drift (`archiveCategoryHandler` / `unarchiveRecurringRule` / `evaluateRecurringMonth`).
    - `AUDIT-35` [LOW]: Test blind spots (`mkRecurringRule` rejection cases, true same-category `evaluateRecurringMonth` pooling, `mode=all` / archived-target / quarterly-annual API tests) & `isPaidInMonth` non-empty `needle` guard.

---

## Exit Gate & Next Up

- Track E exit gate is complete (`311b299` on `main`, spec checklist `Step E-1`..`E-4` closed, docs synced).
- **Next Up (Queued Order):**
  1. Domain Encapsulation & `OverloadedRecordDot` (`AUDIT-16`..`AUDIT-19`, [`2026-11-30-domain-encapsulation-and-optics-audit.md`](../reviews/2026-11-30-domain-encapsulation-and-optics-audit.md)).
  2. 3-Wave Hardening, Module Decomposition & Type-Safety Queue (`AUDIT-20`..`AUDIT-33`, [`2026-11-30-hardening-and-decomposition-queue.md`](../reviews/2026-11-30-hardening-and-decomposition-queue.md)) plus Track E follow-ups (`AUDIT-34`..`AUDIT-35`).
  3. **Track F — Future Projections, Cash-Flow Runway & Saved Scenarios (`/forecast`)** ([`track-f-projections-spec.md`](../phases/track-f-projections-spec.md)).

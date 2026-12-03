# Handoff: Track UX Redesign (`Steps UX-1`..`UX-6`)

- **Date:** 2026-12-03
- **Branches Merged (`--no-ff` → `main`):** `feat/track-ux-step1`, `feat/track-ux-step2`, `fix/ux2-pico-and-cache`, `feat/track-ux-step3`, `feat/track-ux-step4`, `feat/track-ux-step5`
- **Final Implementation Commit:** `88d4e9f`
- **Specification:** [`docs/phases/phase-02-hardening-and-forecasting.md`](../phases/phase-02-hardening-and-forecasting.md) (`Track UX`)
- **Owner Summary:** Code by Claude; Spec, Adversarial Audits & Doc Sync by Carbon (Gemini); Release Sign-Off by Justin (PO).

---

## 1. What Shipped Across Track UX (`UX-1`..`UX-6`)

1. **Step UX-1 — Schema Ordering, Rename & Reconciliation Metadata (`0006_ux_ordering_and_reconciled_at.sql`):**
   - Added `sort_order` to `category_groups` and `categories` and nullable `accounts.last_reconciled_at`, exposed via read-only `HasField` instances (`sortOrder`, `lastReconciledAt`) and `ReorderDirection (MoveUp | MoveDown)`.
   - Added `Db.Category.renameCategoryGroup` / `renameCategory` and atomic active-sibling swaps (`reorderCategoryGroup` / `reorderCategory`), stamped `last_reconciled_at` atomically inside `Db.Transaction.Edit.reconcileAccountIfMatches`, and added `Db.Transaction.loadAccountsStripSnapshot`.
2. **Step UX-2 — Consolidated Navigation, Persistent Accounts Strip & Global `+ Transaction` Modal:**
   - Collapsed top navigation in `Api.Html.pageShell` to a single `<nav>` (`Budget`, `Transactions`, `Reports`, semantic `<details class="nav-more">` `Tools` menu, `+ Transaction` button) with active-route highlighting (`aria-current="page"`).
   - Rendered persistent `<aside id="accounts-strip">` with OOB HTMX updates across balance-mutating routes, inline reconcile drawers, `GET /transactions/quick-add`, `<dialog id="global-tx-dialog">`, and the `n` keyboard shortcut.
3. **Step UX-3 — Inline `/budget` Category Management & Payday Allocation Loop:**
   - Added pure `Domain.Budget.copyAssignmentsFromPreviousMonth`, atomic `Db.Assignment.setAssignmentsBatchIfActive`, 10 budget-scoped group/category management routes on `Api.Budget` (preserving `?month=` via `returnMonth`), `<details class="manage-categories-drawer">`, sticky `.rta-bar`, and `paydayCtaIfPositive` (`"Allocate now →"`) on inflows and imports.
4. **Step UX-4 — Daily Check-In Triage, Activity Deep-Links & Contextual Overspending / Move-Money Loop:**
   - Added clickable `/budget` Activity deep-links (`/transactions?category=<id>&month=YYYY-MM`), `/transactions` `?category=` and `?status=` filters (`TransactionFilters`, preserved across `monthNavWithSuffix` and `HX-Current-URL`), generalized `activeFiltersBanner`, and `.triage-bar` (`triage-uncleared`, `triage-overspent`, `triage-rta`).
   - Added pure `Domain.Budget.planMoveMoney` (`MoveSource`, `MoveRequiresDistinctCategories`), atomic `Db.Assignment.moveAssignment`, single-checkout `POST /budget/move` (allowlisted `moveReturnTo == Just "/transactions"` `303` redirect), inline `/budget` HTMX `Cover` drawer, and plain progressive-enhancement `overspendingNudgeBanner` on spending mutations and non-duplicate import commits (`UX4-01`..`UX4-05`).
5. **Step UX-5 & Folded Pre-Audit Fixes (`UX4-03`, `UX4-05`, `UX4-06`):**
   - Added `:root` CSS design tokens, `tabular-nums`, `.avail-pill.{avail-pos,avail-zero,avail-neg}`, `table.ledger-table` sticky headers & row density, sticky `.rta-bar`, progressive disclosure `tr .row-actions`, `.triage-bar`/`.triage-pill`, `.banner.warning`, `.account-chip`, and `.nav-more > ul` styling in `static/app.css`.
   - Updated `Api.View.Transactions.Forms.accountChoices` to sort active `Checking` accounts first on create forms, and wired CSP-safe `Alpine.data('payeeCategoryMemory', ...)` (`bt:lastCategoryByPayee` in `localStorage`, strictly ephemeral UI convenience) onto `newSpendingForm`.
   - Folded `UX4-03` (single `Db.loadBudgetHistory` snapshot per request in `Api.Import` and `Api.Transactions` via `OutcomeCta`), `UX4-05` (`activeFiltersBanner` preserving `?month=`), and `UX4-06` (`Db.Assignment.requireActiveCategory` deduplication + `DuplicateRecordFields`).

---

## 2. Verification

- `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"` → **632 examples, 0 failures, 0 compiler warnings** (per Step UX-5 commit `88d4e9f`).
- `hlint src/ app/ test/` → **No hints** (per Step UX-5 commit `88d4e9f`).
- Strict CSP audit in `test/Api/SecuritySpec.hs` verified zero inline `style="..."`, zero `on*=`, zero bare `<script>`, and zero interpolated `x-data="{..."` across `/budget`, `/transactions`, `/accounts`, and `/transactions/quick-add`.

---

## 3. Next Up (Locked Execution Order)

1. **Codebase Modernization (`MOD-1`..`MOD-4`):** [`docs/phases/codebase-modernization-spec.md`](../phases/codebase-modernization-spec.md).
2. **Profiling & 10-Year Stress Benchmarks:** [`docs/phases/profiling-and-benchmarks-spec.md`](../phases/profiling-and-benchmarks-spec.md).
3. **Track F (`/forecast`)** → **Track G** → **Settings, Rollover Algebra & Goals** → **GDPR Archive** → **Canonical SQLite v1 Schema Squash**.

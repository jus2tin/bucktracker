# In-Flight Pre-Audit — Track UX Step UX-4 (`feat/track-ux-step4`, Uncommitted Working Tree)

- **Date:** 2026-12-02
- **Author:** Carbon / Gemini (Architect)
- **Target:** Uncommitted working-tree diff on `feat/track-ux-step4` (14 files, `+815 / -76` lines, paused mid-execution)
- **Mode:** Strictly read-only inspection (`git --no-optional-locks diff`)

> **Note for Claude:** This pre-audit was authored by Carbon while your session was paused between credit windows. Your working tree was left 100% untouched. Once you finish your in-progress `test/Api/{Transactions,Import}Spec.hs` work on `feat/track-ux-step4`, fold `UX4-01`–`UX4-06` below in before committing Step UX-4 (or immediately as a `fix(ux4):` follow-up commit).

---

## Summary

The pure domain and database pieces of Step UX-4 (`Domain.Budget.MoveSource` / `planMoveMoney`, `Domain.Error.MoveRequiresDistinctCategories`, `Db.Assignment.moveAssignment`, and their QuickCheck + SQLite rollback specs in `Domain.BudgetSpec` and `Db.AssignmentSpec`) are clean, total, and preserve Invariant 1 (`budgetBalancesAccounts`).

However, the **cross-page HTMX wiring for `coverDrawer` / `POST /budget/move`** contains a **High-severity live-browser DOM corruption & dead-button bug** (`UX4-01`) that unit tests checking `status303` in isolation will miss, plus a pool-checkout violation (`UX4-02`) and several redundant full-history snapshot reads (`UX4-03`).

---

## Findings & Actionable Fixes

### `UX4-01` [HIGH — Live-Browser HTMX Bug] Cross-Page `coverDrawer` Double-Nests Full Document on `/transactions`, Fails with `htmx:targetError` on `/import` & `#quick-add-panel`, and Swaps `#budget-content` into `/transactions` on Validation Error

- **Locations:**
  - `src/Api/View/Budget.hs:340-357` (`coverDrawer`)
  - `src/Api/Budget.hs:373-389` (`moveMoneyHandler`)
  - `src/Api/Transactions.hs:506-537` (`renderSpendingOutcome`, `overspendingNudgeFor`)
  - `src/Api/Import.hs:388-404` (`overspendingNudgeForTouched`)
- **Failure Mechanics (4 distinct broken paths in a live browser):**
  1. **Full-page double-nesting on `/transactions` (HTMX success path):**
     - `overspendingNudgeFor` (`Api/Transactions.hs:534`) renders `coverDrawer` with `returnTo = "/transactions"`, which sets `hx-post="/budget/move" hx-target="#transactions-content" hx-swap="outerHTML"` (`Api/View/Budget.hs:345, 355`).
     - `moveMoneyHandler` (`Api/Budget.hs:379`) responds with HTTP `303 See Other` (`Location: /transactions`).
     - Browser XHR inside HTMX transparently follows the `303` to `GET /transactions`. Because `GET /transactions` (`Api/Transactions.hs:321-333`) always calls `renderFragment Nothing ym filters Nothing`, it returns a **full `<!doctype html>` page** (`<head>`, `<nav>`, `#accounts-strip`, `<main>`), which HTMX swaps **into `#transactions-content`**, nesting a duplicate header, nav, and strip inside `<main>` (the exact `S-1` bug class).
  2. **Dead "Move" button (`htmx:targetError`) on `/import`:**
     - `Api/Import.hs:403` calls `overspendingNudgeBanner (appCsrfToken env) ym "" ...` with `returnTo = ""`.
     - `coverDrawer` therefore emits `hx-post="/budget/move" hx-target="#budget-content"` on the `/import` page, where `#budget-content` **does not exist in the DOM** — clicking "Move" after an import commit throws `htmx:targetError` and updates nothing on screen.
  3. **Dead "Move" button (`htmx:targetError`) inside global `+ Transaction` modal (`#quick-add-panel`):**
     - `renderSpendingOutcome` (`Api/Transactions.hs:508`) renders `nudge` inside `#quick-add-panel` when the user submits from the global `+ Transaction` `<dialog>` on `/reports`, `/accounts`, or `/recurring`. Because `overspendingNudgeFor` hardcodes `returnTo = "/transactions"`, `hx-target="#transactions-content"` fails whenever the underlying page is not `/transactions` (and even on `/transactions`, leaves the modal open while mutating behind it).
  4. **Page replacement on validation error & lost query context:**
     - If `validateMoveForm` or `Db.moveAssignment` returns `Left` when submitted via HTMX from `/transactions`, `runMove` (`Api/Budget.hs:383, 387`) renders `#budget-content` (`200 OK`), so HTMX replaces `#transactions-content` with the **Budget table** while the browser URL remains `/transactions`!
     - Redirecting to bare `"/transactions"` also drops active `?month=YYYY-MM&account=...&category=...&status=...` filters.
- **Clean Fix:**
  - Keep HTMX in-place swap (`hxPost_ "/budget/move"`, `hxTarget_ "#budget-content"`, `hxSwap_ "outerHTML"`) **exclusively** when `Text.null returnTo` (the `/budget` inline table drawer).
  - When `not (Text.null returnTo)` (`/transactions`, `#quick-add-panel`, `/import`), omit `hxPost_`/`hxTarget_`/`hxSwap_` on `coverDrawer`'s `csrfForm_` so it submits as a standard `<form method="post" action="/budget/move">`, **or** emit `HX-Redirect: <allowlistedUrl>` when `hx == Just "true"`.
  - Expand `moveMoneyHandler`'s allowlist (`isAllowedReturnTo`) to accept `/transactions` (optionally preserving `?month=YYYY-MM&...` query string parsed/rebuilt safely from known params, never open-redirecting arbitrary hosts/schemes: require `Text.isPrefixOf "/transactions"` or `== "/import"` or `Text.isPrefixOf "/budget"`, and reject `"//"`), and on validation error when `returnTo` is set, either redirect back or render a full `pageWithStrip` error page (`hx = Nothing`) rather than a bare `#budget-content` fragment.

### `UX4-02` [MEDIUM — Pool Discipline] `moveMoneyHandler` Checks Out Two Pool Connections on Success

- **Location:** `src/Api/Budget.hs:376, 380`
- **Failure Mechanics:** `outcome <- withConnEnv (runMove ym)` checks out connection #1, releases it, and `Right () -> withConnEnv (renderFragment hx ym Nothing Nothing)` checks out connection #2 — violating Track B §1.4 ("one pool checkout per HTTP request") and risking pool starvation if 4 concurrent requests wait inside `withConnEnv`.
- **Acceptance Criteria:**
  - [ ] Perform both `Db.moveAssignment` and the non-redirect `renderFragment` inside **one** `withConnEnv` block (`Either ServerError (Html ())` returned to `AppM`, throwing `redirectTo` outside `withConnEnv` when redirecting).

### `UX4-03` [MEDIUM — Redundant Full-History Queries] Up to 4 Separate SQLite Snapshots in One `/transactions` Request

- **Locations:** `src/Api/Transactions.hs:506, 522, 562-564` & `src/Api/Import.hs:316, 327, 388-390`
- **Failure Mechanics:**
  - Every `GET /transactions` now executes **3 separate `BEGIN DEFERRED` snapshot transactions**: `loadTransactionsPage` (loads accounts, categories, month txs), `loadAccountsStripSnapshot` (loads accounts + **all** historical txs), and `loadBudgetHistory` (loads accounts, groups, categories, **all** historical assignments, and **all** historical txs).
  - On `POST /transactions/spending`, `overspendingNudgeFor` runs `loadBudgetHistory` **again** (`Api/Transactions.hs:522`) right before `renderFragmentWithCta` runs `loadBudgetHistory` (`:564`) — loading the entire ledger history from SQLite **3 times** in a single POST!
  - Similarly, `Api/Import.hs:327, 388-390` calls `loadBudgetHistory` once for `paydayCtaFor` and once *per touched month* in `overspendingNudgeForTouched` even though `loadBudgetHistory conn maxYm` already computes `budgets :: [MonthlyBudget]` for **every** month `<= maxYm` in one call!
- **Acceptance Criteria:**
  - [ ] In `Api.Import`, call `Db.loadBudgetHistory conn maxTouchedOrInflowYm` **once** after `commitImportBatch` and derive both `paydayCtaIfPositive` and every month's `overspendingNudgeBanner` purely from that single `[MonthlyBudget]` list.
  - [ ] In `Api.Transactions`, compute the overspending nudge inside `renderFragmentWithCta` (or pass the already-loaded `(categories, budgets)` snapshot) so `POST /transactions/spending` never calls `loadBudgetHistory` twice.

### `UX4-04` [LOW — Spec & Step UX-5 Alignment] Missing State Modifier Classes on `.avail-pill` and `.triage-pill`

- **Locations:**
  - `src/Api/View/Budget.hs:306-312` (`availableCell`)
  - `src/Api/View/Transactions.hs:145-160` (`triageBar` / `triagePill`)
- **Failure Mechanics:**
  - Step UX-4 (`phase-02-hardening-and-forecasting.md:415-418`) specifies `class="triage-pill triage-uncleared"`, `triage-pill triage-overspent`, and `triage-pill triage-rta`, whereas `triagePill` (`Api/View/Transactions.hs:160`) emits only `class="triage-pill"`.
  - Step UX-5 (`phase-02-hardening-and-forecasting.md:493-495, 554`) styles and tests `.avail-pill.avail-pos`, `.avail-pill.avail-zero`, and `.avail-pill.avail-neg`, whereas `availableCell` (`Api/View/Budget.hs:310`) currently emits bare `class="avail-pill"` for both positive and zero balances.
- **Acceptance Criteria:**
  - [ ] Emit `avail-pill avail-pos` (`avail > zeroCents`), `avail-pill avail-zero` (`avail == zeroCents`), and `avail-pill avail-neg` (`avail < zeroCents`) in `availableCell`.
  - [ ] Add `triage-uncleared`, `triage-overspent`, and `triage-rta` modifier classes to `triagePill`.

### `UX4-05` [LOW — UX Polish] `[Clear filters]` Link on `/transactions` Drops Viewed `?month=`

- **Location:** `src/Api/View/Transactions.hs:131-133` (`activeFiltersBanner`)
- **Failure Mechanics:** `a_ [href_ "/transactions"] "[Clear filters]"` resets a user browsing `?month=2026-09&category=3` all the way back to today's month instead of `/transactions?month=2026-09`.
- **Acceptance Criteria:**
  - [ ] Pass `ym :: YearMonth` to `activeFiltersBanner` and link `[Clear filters]` to `"/transactions?month=" <> yearMonthToText ym`.

### `UX4-06` [LOW — Boilerplate & `DuplicateRecordFields`] Three Identical `checkActive` Copies in `Db.Assignment`

- **Location:** `src/Db/Assignment.hs:57-61, 78-82, 115-119` & `:105-110`
- **Failure Mechanics:** `SELECT archived_at FROM categories WHERE id = ?` is now copy-pasted 3 times in the same 134-line module, and `moveAssignment` had to construct `MonthlyBudget`/`CategoryMonth` positionally with a 6-line apology comment because `{-# LANGUAGE DuplicateRecordFields #-}` wasn't enabled at the top of `Db.Assignment`.
- **Acceptance Criteria:**
  - [ ] Extract a single module-private `requireActiveCategory :: Connection -> CategoryId -> ExceptT DomainError IO ()` in `Db.Assignment` (used by `setAssignmentIfActive`, `setAssignmentsBatchIfActive`, and `moveAssignment`).

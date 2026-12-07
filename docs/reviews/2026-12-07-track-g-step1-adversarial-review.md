# Track G Step G-1 Adversarial Security & Correctness Audit

- **Date:** 2026-12-07
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `fd3f452` (`feat(transactions): Track G Step G-1 — transaction search, filtering & context preservation`) on branch `feat/track-g-step1-transaction-search`
- **Resolution Commit:** `f80d266` (`fix(transactions): TG1-01 — stop forcing cross-month search to one month`)
- **Specification:** [`docs/phases/track-g-daily-driver-polish-spec.md`](../phases/track-g-daily-driver-polish-spec.md) (§2, §6.1.1)
- **Verdict:** **PASS — RESOLVED IN `f80d266`** (cleared for merge to `main`; `TG1-01` and `TG1-02` verified with Red-Green proof, mutation spot-check, `875` passing tests under `-Werror`, `0` HLint hints, and `stack bench --no-run-benchmarks` green).

---

## 1. Verified Strengths, Tautological/Lawfulness Audit & Scope Sign-Off

1. **Pure Single-Snapshot Design (`src/Domain/Transaction/Filter.hs`, `src/Api/Transactions.hs`):**
   - `Domain.Transaction.Filter` cleanly encapsulates `StatusFilter`, `TransactionFilter`, `FilteredPage`, `matchesFilter`, `hasCrossMonthFacet`, and clamped `paginateMatches` (`pageSize` ∈ `[1,200]`, `totalPages >= 1`) without SQL duplication or `Prelude.read`.
   - `renderFragmentWithCta` (`src/Api/Transactions.hs:688-690`) keeps a single `Db.loadBudgetHistory` snapshot per request, parses `?min=`/`?max=` strictly (`>= zeroCents`), and selects `siblingCtx = maybe allTxs (const transactionsInMonth) filters.monthScope` so `isLockedTransaction` (`AUDIT-02.4`) catches reconciled transfer siblings across months during global searches.
2. **XSS / Percent-Encoding Safety (`src/Api/View/Transactions.hs:88-114`):**
   - `encodeQueryValue` uses `Network.HTTP.Types.URI.urlEncode True` on `queryText`, `minCents`, and `maxCents` before concatenating into `href_` links, preventing `&`/`#`/space parameter injection.
3. **Documented Scope Decision Accepted:**
   - Claude's note regarding §2.2's optional non-JS hidden fallback fields on plain-POST mutation forms is **accepted**: keeping `HX-Current-URL` as the single context-preservation carrier matches existing `/transactions` architecture without bloating every entry/edit form, and absent `HX-Current-URL` safely defaults to today's unfiltered month.
4. **Tests (`test/Domain/TransactionFilterSpec.hs`, `test/Api/TransactionsSpec.hs`, `test/Api/SecuritySpec.hs`):**
   - Pure domain unit + QuickCheck partition/clamping/case-insensitivity tests and live HTTP/CSP checks are non-tautological (`868 examples, 0 failures`, `0` HLint hints, `stack bench --no-run-benchmarks` green), with one QuickCheck/codec gap on `StatusFilter` and two critical UI/HTTP wiring gaps below.

---

## 2. Adversarial Audit Findings (`TG1-01`..`TG1-02`)

### `TG1-01` [HIGH] Search Toolbar Hidden `month` Input & Pagination `month=` Link Make Cross-Month UI Search Unreachable

- **Locations:**
  - `src/Api/View/Transactions.hs:186-190` (`searchFilterToolbar`)
  - `src/Api/View/Transactions.hs:248-262` (`paginationLinks`)
  - `src/Api/Transactions.hs:273-277` (`resolveMonthScope`)
- **Failure Mechanic:**
  1. `resolveMonthScope` (`src/Api/Transactions.hs:273-277`) only searches across all history (`monthScope = Nothing`) when `monthParam` is absent or invalid — any valid `?month=YYYY-MM` forces single-month scoping even when `q`, `from`, `to`, `min`, or `max` is set.
  2. However, `searchFilterToolbar` (`src/Api/View/Transactions.hs:189`) unconditionally emits `<input type="hidden" name="month" value="<viewedYm>">`. Submitting *any* search query from the `/transactions` search form therefore sends `?month=2026-12&q=...`, locking the search to a single month and **never triggering global cross-month search from the UI**.
  3. Similarly, `paginationLinks` (`src/Api/View/Transactions.hs:260`) unconditionally prefixes every `Previous`/`Next` link with `"/transactions?month=" <> yearMonthToText ym <> filterQuerySuffix filters <> "&page=..."`. On a multi-month global search (`/transactions?q=albert`), clicking `Next` navigates to `/transactions?month=2026-12&q=albert&page=2`, silently collapsing page 2 into a single-month scope (and potentially dropping all page-2 matches).
- **Acceptance Criteria:**
  - [x] Remove the unconditional hidden `month` input from `searchFilterToolbar` (`src/Api/View/Transactions.hs:189`) so submitting the search/date/amount toolbar runs a global cross-month search when cross-month facets are active, while `monthNavWithSuffix` continues to navigate explicitly scoped months (with `buildTransactionFilter` / `resolveMonthScope` preserving `month=` only when `monthScope == Just _`). If preserving an explicit `?month=` filter is desired for account/category/status-only narrowing inside `searchFilterToolbar`, only emit `<input type="hidden" name="month" ...>` when `isJust filters.monthScope` AND no cross-month search should be blocked — or omit it from `searchFilterToolbar` cleanly so cross-month search always works from the UI (simpler and unambiguous).
  - [x] Update `paginationLinks` (`src/Api/View/Transactions.hs:248-262`) so `?month=<scopeYm>` is included **only** when `filters.monthScope == Just scopeYm`, and **omitted** (`"/transactions?" <> dropLeadingAmp (filterQuerySuffix filters) <> "&page=..."`, or clean query builder) when `filters.monthScope == Nothing` (global search).
- **Status:** Resolved (`f80d266`).

---

### `TG1-02` [MEDIUM] Missing Regression Coverage for UI Global-Search/Pagination Links, Date/Amount HTTP Filtering, Delete Context Preservation & `StatusFilter` Codec Round-Trip

- **Locations:**
  - `test/Api/TransactionsSpec.hs`
  - `test/Domain/TransactionFilterSpec.hs`
- **Failure Mechanic:**
  1. `TG1-01` slipped through because `TransactionsSpec.hs` only tested hand-crafted `GET /transactions?q=albert` rather than inspecting `searchFilterToolbar`'s HTML inputs or following a `paginationLinks` `href` on a global search (`100+` rows or explicit small-page check via `paginateMatches`/rendered HTML).
  2. There is no HTTP-level `TransactionsSpec` check exercising `?min=`/`?max=` + `?from=`/`?to=` end-to-end, nor a `delete` mutation with `HX-Current-URL` carrying `?q=`.
  3. `statusFilterFromText` / `statusFilterToText` (`src/Domain/Transaction/Filter.hs:59-72`) is a custom text codec pair with no explicit round-trip property in `test/Domain/TransactionFilterSpec.hs` (asserting `statusFilterFromText (statusFilterToText s) == s` for all 4 constructors and unknown text -> `AnyStatus`).
- **Acceptance Criteria:**
  - [x] Add Red-Green regression tests proving:
    - `searchFilterToolbar` on `GET /transactions` does not force a hidden `name="month"` that blocks global cross-month searches;
    - global search pagination (`GET /transactions?q=...` with >100 matching rows or direct view/HTML assertion) renders `Next`/`Previous` `href` links **without** `month=`, while month-scoped `GET /transactions?month=2026-11` pagination preserves `month=2026-11`.
  - [x] Add HTTP tests in `test/Api/TransactionsSpec.hs` for `?from=`/`?to=`/`?min=`/`?max=` filtering and `POST /transactions/:id/delete` with `HX-Request: true` + `HX-Current-URL` preserving `?q=`.
  - [x] Add a `statusFilterFromText . statusFilterToText` round-trip + fallback assertion in `test/Domain/TransactionFilterSpec.hs`.
  - [x] Run a temporary mutation spot-check on the `TG1-01` fix, verify `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, and `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"` all pass cleanly.
- **Status:** Resolved (`f80d266`).

# Phase 2 Plan — Frontend & UX Foundation, Hardening, Bank Import & Forecasting

- **Date:** 2026-11-27
- **Author:** Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Prerequisite Review:** [`docs/reviews/2026-11-27-mvp-adversarial-review.md`](../reviews/2026-11-27-mvp-adversarial-review.md)
- **Architectural Decisions:** [`DECISIONS.md` §§8–13](../../DECISIONS.md)

> **Note on Phase Naming:** Earlier sections of [`DECISIONS.md`](../../DECISIONS.md) referred to the three internal layers of the initial build (`Domain`, `Db`, `Api`) as "Phase 1/2/3". At the product level, that initial MVP candidate was **Product Phase 1**. This document defines **Product Phase 2+**, organized into sequential tracks of concrete, commit-sized steps:
> - **Track A (Steps 1–6 — ✅ Complete):** Frontend & UX Foundation (Servant `/static/*`, Pico CSS, Alpine.js micro-interactions, inline `/budget` editing) + MVP showstopper remediation + post-Track-A `AUDIT-01..08` hardening (`c599309`, `9ae5492`).
> - **Track B (Steps 7–9, 11–12 — ✅ Complete):** Security middleware, SQLite WAL concurrency, online backups, and zero-warning `-Werror` CI — **`v0.1.0` sign-off gate** (spec: [`track-b-spec.md`](track-b-spec.md), handoff: [`../handoffs/2026-11-30-phase-02-track-b.md`](../handoffs/2026-11-30-phase-02-track-b.md)).
> - **Track C (Step 10 — ✅ Complete):** ABN AMRO `CAMT.053` / `.TAB` bank statement import (`79c8bc9`, `d005635`, spec: [`track-c-abn-amro-import-spec.md`](track-c-abn-amro-import-spec.md), handoff: [`../handoffs/2026-11-30-phase-02-track-c.md`](../handoffs/2026-11-30-phase-02-track-c.md)).
> - **Track D (Steps 13–17 + R-1..R-4 — ✅ Complete):** Zero-JS Net-Worth & Monthly Spending Reports (`/reports`, spec: [`track-d-reporting-spec.md`](track-d-reporting-spec.md), handoff: [`../handoffs/2026-11-30-phase-02-track-d.md`](../handoffs/2026-11-30-phase-02-track-d.md)).
> - **Track E (Steps E-1..E-4 — ✅ Complete):** Recurring Obligations & Sinking Funds (`/recurring`, `311b299`, spec: [`track-e-recurring-spec.md`](track-e-recurring-spec.md), handoff: [`../handoffs/2026-11-30-phase-02-track-e.md`](../handoffs/2026-11-30-phase-02-track-e.md)).
> - **Track UX (Steps UX-1..UX-5 — Planned, immediately before Track F):** UX Cohesion, Ergonomics & Happy-Flow Polish (consolidated nav + `Tools` disclosure, persistent Accounts Strip + inline Reconcile, global `+ Transaction` `<dialog>`/`n`, inline `/budget` category management, Payday Allocation & Daily Check-In/Overspending loops, `migrations/0006_ux_ordering_and_reconciled_at.sql` — below).
> - **Track F (Planned):** Future Projections, Cash-Flow Runway & Saved Scenarios (`/forecast`, `migrations/0007_forecast_scenarios.sql`, spec: [`track-f-projections-spec.md`](track-f-projections-spec.md)).

> **Amendment (2026-11-27, Product Owner decision, following Developer feedback on this plan):** The original Track B bundled three differently-sized efforts into one review/merge unit — security & CSRF middleware, SQLite concurrency fixes, and a full CAMT.053/CSV bank-import feature (XML parsing, deterministic dedup hashing, a whole import preview UI). The PO agreed these shouldn't land together and split bank import into its own **Track C**, renumbering the former Track C (Scheduled Transactions & Forecasting) to **Track D**. Step numbers themselves are unchanged — Step 10 is still "Step 10", just filed under the new Track C heading instead of Track B. The PO also confirmed explicitly: **`v0.1.0` is tagged at the end of the (now security/concurrency/CI-only) Track B, not at Track A alone** — even though Track A's own exit gate already produces a fully usable daily driver, hardening is treated as part of the release gate, not an optional follow-up. Track C (bank import) does not block the `v0.1.0` tag and may land before or after it.

---

## Execution Rules for the Developer (Claude)

1. **One step (or tightly coupled pair) per PR/commit batch.** Keep diffs small and reviewable.
2. **Code-Only File-Ownership Firewall (`CLAUDE.md` / `GEMINI.md`):** Touch **only** `src/**`, `app/**`, `migrations/*.sql`, `test/**/*.hs`, `static/**`, `package.yaml`, and `stack.yaml`. Do **not** edit Markdown docs (`ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, `docs/**`) — Carbon updates all documentation and handoffs after your commits.
3. **Zero-build-step & strict JS boundary (`DECISIONS.md` §12):** No Node, npm, or bundlers. Static assets live in `static/` via Cabal `data-files`. Alpine.js is **strictly** for ephemeral local UI state (never persistent state, never dynamic string interpolation in `x-*` attributes, never `Float`/`Double` currency math — integer cents only even in JS previews!).
4. **Total functions & single-pass test runs:** Maintain zero partial functions (`head`, `read`, `fromJust`, `error`) and verify each step with a single `stack test --fast --test-arguments="--format=progress"`.

---

## Track A — Frontend & UX Foundation + MVP Blocker Remediation

**Goal:** Establish the zero-build static asset pipeline (`Pico CSS` + `HTMX` + `Alpine.js`) at the very start so every subsequent fix and workflow (inline budget editing, dynamic N-way split editor, live reconciliation math, modals/shortcuts, transaction CRUD, month navigation) is built once on clean semantic HTML rather than rewritten twice.

### Step 1 — Servant Static-Asset Route (`/static/*`) & Vendored Frontend Libraries (`DECISIONS.md` §12, `H-5`) ✅ Done
- [x] **Vendor assets in `static/`:** Add pinned, minified, zero-build files to `static/`:
  - `static/pico.min.css` (Pico CSS **v2.1.1** semantic stylesheet — typography, tables, forms, `<dialog>`, responsive `.container`, automatic light/dark mode).
  - `static/htmx.min.js` (HTMX **2.0.3** — replaces the `unpkg.com` CDN `<script>` tag so Bucktracker works **100% offline**).
  - `static/alpine-csp.min.js` (Alpine.js **`@alpinejs/csp` 3.17.5** — the CSP-safe build per `DECISIONS.md` §12).
  - `static/app.js` — present but deliberately a placeholder for now; the integer-cent preview helpers and Alpine component definitions land in Steps 3–4.
- [x] **Wire Cabal `data-files` & `AppEnv`:** `static/*.css`/`static/*.js` added to `data-files:` in `package.yaml`; `appStaticDir :: FilePath` added to `AppEnv` (`src/Api/Monad.hs`), resolved via `Paths_bucktracker.getDataDir` in both `app/Main.hs` and `test/Api/Setup.hs`.
- [x] **Mount `"static" :> Raw` in `src/Api.hs`:** Served via `serveDirectoryWebApp`. (The `<script defer src="/static/...">` tags themselves are **not** added yet — pages still load HTMX from the CDN; wiring `Api.Html.page` to the new assets is Step 2's job, see `ARCHITECTURE.md` "Static assets".)
- [x] **Tests & Docs:** `test/Api/StaticSpec.hs` (new) verifies `GET /static/pico.min.css`, `/static/htmx.min.js`, `/static/alpine-csp.min.js`, and `/static/app.js` return `200` with the right content-type family, and that an unknown asset 404s. `ARCHITECTURE.md` documents `/static/*` (new "Static assets" section + a "Where do I change X?" row).

### Step 2 — Semantic Pico CSS Layout, HTMX Fragment Fix & Progressive Form Fallbacks (`S-1`, `H-5`) ✅ Done
- [x] **Adopt semantic Pico markup (`src/Api/Html.hs`):**
  - `page` now links `/static/pico.min.css`, `/static/htmx.min.js`, `/static/alpine-csp.min.js`, and `/static/app.js` (all `defer_ ""`), replacing the old inline CSS boilerplate with minimal overrides (`.error`, `.success`, `.amount` for right-aligned numeric columns).
  - `body_` is now `<header class="container"><nav>...</nav></header><main class="container">...</main>`.
  - Added `hxGet_`, `hxConfirm_`, `hxTrigger_`, `xData_`, `xShow_`, `xText_`, `xOn_` (unused for now — land with Steps 3-4/6).
- [x] **Fixed the HTMX full-page double-nesting bug (`S-1`):** `Api.Transactions`/`Api.Budget` no longer wrap every response in `page` unconditionally. A single new `Api.Html.pageOrFragment` (named to avoid colliding with `Servant.respond`) decides fragment vs. full page from the `HX-Request` header, and every one of the four pages' mutating handlers goes through it now (not just the two that had the bug).
- [x] **Progressive enhancement on all forms:** every `<form>` across all four pages now has `method_ "post"`/`action_ "<route>"` alongside its `hx-*` attributes; every previously-bare `hx-post` button (archive, clear) is now wrapped in its own single-button `<form>` too, so it still does something when HTMX hasn't loaded. Every mutating route gained `Header "HX-Request" Text` as its first handler argument.
- [x] **Tests:** `Api.Setup.postHtmlFormHx` (new) sends `HX-Request: true`; each `Api.*Spec` now asserts a plain POST gets a full page (`<!doctype html>`/`<nav>`) while an HTMX POST gets a bare fragment, and that `GET` responses link the `/static/*` assets. 109 examples, 0 failures.

### Step 3 — Shared Overflow-Safe `Api.Money` Codec & Inline Cell Editing on `/budget` (`S-2`, `S-4` partial) ✅ Done
- [x] **Extracted `src/Api/Money.hs`:** `parseSignedEuros` (optional leading `-`, `.`/`,` decimal, bounded to ±€100,000,000,000 so `whole * 100 + frac` can't overflow `Int64`), `parseNonZeroSignedEuros`, `parsePositiveEuros` (strictly `> zeroCents`), and `centsToEuroText` (via `Integer`, so `cents minBound` formats cleanly). `Api.Transactions` (inflow/transfer/split amounts) and `Api.Budget` (assigned amount) now use it; `Api.Accounts`'s reconcile field deliberately stays on its own local non-negative-including-zero parser until Step 4 (see `ARCHITECTURE.md`'s "Where do I change X?").
- [x] **Inline Cell Editing on `/budget`:** the detached top-of-page form is gone; each row's **Assigned** cell is a click-to-edit control backed by an Alpine `inlineAssign` component (`static/app.js`, registered via `Alpine.data` — the CSP build needs the component script loaded *before* Alpine's own script tag, and every `x-on` handler to call `()` explicitly rather than a bare reference; both were real bugs caught live in a browser, not just in `stack test`). Enter or a real `change` submits via HTMX; Escape restores the display value with no server round-trip. Supports negative amounts (`-50.00`) to move rolled-over funds back to Ready to Assign — verified live end-to-end (typed `-15.00`, watched Ready to Assign and Available update correctly). Without JS it's still a plain `<form>`; Enter-to-submit works via implicit form submission.
- [x] **Budget table clarity:** added the **Carried In** column; categories are now grouped under their `CategoryGroup` as a heading row instead of a repeated flat column; an archived category whose Carried In/Assigned/Activity/Available are all `0.00` is hidden (still included in `rolloverMonths` so Invariant 1 holds over the full ledger regardless of what's on screen).
- [x] **Tests:** `test/Api/MoneySpec.hs` (21 cases: signed, comma decimal, zero rejection, `Int64` overflow/bound rejection, `minBound` formatting, a round-trip property) + new `Api.BudgetSpec` cases (negative assignment, Carried In column, hide/show archived zero-vs-nonzero balance). 134 examples, 0 failures.

### Step 4 — Alpine.js Micro-Interactions: Dynamic Splits, Live Reconciliation & Shortcuts (`DECISIONS.md` §12, `S-2`) ✅ Done
- [x] **Dynamic N-way Split Editor + Live Unallocated Cents (`src/Api/Transactions.hs`, `static/app.js`):**
  - `NewSpendingForm` dropped `deriving (FromForm)` for a hand-written instance: `lineCategoryId`/`lineAmount` repeat once per line and are collected via `Web.FormUrlEncoded.lookupAll`, zipped back into pairs by position (`parseSplitLines`), so `1..N` lines reach `Db.insertSpending`'s existing `NonEmpty TransactionLine` with no artificial cap. Refunds/credits use signed line amounts (`Api.Money.parseNonZeroSignedEuros`), not a mode toggle — the existing `negateCents` convention turns a typed negative into a stored credit for free.
  - Added the Alpine `splitEditor` component: "+ Add split line"/"Remove" clone/remove a plain `.split-line` DOM node (deliberately not `x-for`/`<template>`, to avoid depending on more elaborate templating support from the CSP build); live-calculates `Receipt Total − Sum(Split Lines) = Unallocated Remaining` in integer cents, with a ✓ once it's exactly zero. (Scope note: the preview is plain text, not red/amber-highlighted as the plan originally sketched — color-coding would need a conditional `x-bind:class`, and simple correctness took priority given the CSP build's already-demonstrated quirks.)
  - `NewInflowForm`'s amount is signed too now (`parseNonZeroSignedEuros`) — closes S-2.4 (an opening-balance correction can be negative); a transfer's amount stays strictly positive.
- [x] **Live Reconciliation Difference on `/accounts` (`src/Api/Accounts.hs`, `static/app.js`):**
  - `reconcileAccountHandler` now uses `parseSignedEuros` (was a local non-negative-only parser) — an overdrawn checking or negative-balance liability account can reconcile.
  - Added the Alpine `reconcileCalc` component: reads the account's `clearedBalance` off a `data-cleared-cents` attribute the server renders, and shows `Cleared (€X) − Statement (€Y) = Difference (€Z)` live as the user types, before clicking "Reconcile".
- [x] **Lightweight `<details>` Drawers & Keyboard Shortcuts (`src/Api/Transactions.hs`, `static/app.js`):** the Inflow/Expense/Transfer forms are each wrapped in a plain `<details>`/`<summary>` (the plan's own simpler alternative to a `<dialog>` modal — no JS needed for open/close, no focus-trap to get wrong). A document-level `keydown` listener (plain JS, not an Alpine component) opens the matching drawer on `n`/`i`/`t` and focuses its first field, ignoring the key while focus is already in a form field or a modifier is held; `Escape` closes whichever drawer is open, from anywhere on the page.
- [x] **Tests:** `Api.TransactionsSpec` — 2-line and 5-line dynamic splits, a negative-line-amount refund, a rejected zero-amount line, a negative and a rejected zero-amount inflow. `Api.AccountsSpec` — negative (overdrawn) statement reconciliation. 140 examples, 0 failures.
- **Also fixed along the way:** `/static/*` was served with `serveDirectoryWebApp`'s default one-year `Cache-Control: max-age` — fine for content-hashed CDN assets, wrong for unhashed files that change on every step. A stale cached `app.js` surviving a rebuild is exactly what live-browser verification caught here; switched to `serveDirectoryWith` with `ssMaxAge = NoMaxAge` (`src/Api.hs`, see `ARCHITECTURE.md` "Static assets"). Also: `inlineAssign`'s `submitEdit` now guards against a double POST (Enter can trigger both its own handler and a subsequent `change` event); the client-side `parseEuroCents` preview now rejects a partially-numeric string (`"12abc"`) instead of silently accepting `Number.parseInt`'s partial parse.

### Step 5 — Transaction Delete/Edit, Month Navigation & Register Completeness (`S-3`, `S-4`) ✅ Done
- [x] **Transaction Delete & Edit (`src/Domain/Error.hs`, `src/Db/Transaction.hs`, `src/Api/Transactions.hs`):**
  - Added `CannotModifyReconciledTransaction` to `DomainError`.
  - `deleteTransaction` and the new `updateInflow`/`updateSpending`/`updateTransfer` all go through a shared `withReplaceable`: block if `Reconciled`, otherwise delete the old row(s) (both legs + the shared `transfers` row, for a transfer) and — for an edit — insert the new ones, in one SQL transaction. An edit is delete-then-reinsert through the same raw row-insert helpers (`insertInflow`/`insertSpendingRows`/`insertTransferRows`) a fresh create uses, each `update*` repeating its matching `insert*`'s own validation first (on-budget-only, distinct accounts, matching budget status) — never a bespoke `UPDATE` re-deriving those invariants separately. `ON DELETE CASCADE` on `transaction_lines` relies on the same `PRAGMA foreign_keys = ON` every connection already sets (`Db.Pool`), not new wiring.
  - Exposed an "Edit" `<details>` drawer per row (pre-filled, reusing the create-form renderers and the Step 4 split editor) and a "Delete" button with `hx-confirm`; both hidden once a transaction is `Reconciled`.
  - **Tests:** `test/Db/TransactionSpec.hs` (delete of a plain transaction and of both transfer legs, blocked-on-Reconciled for both delete and each `update*`, each `update*`'s own validation re-checked); `test/Api/TransactionsSpec.hs` (delete/edit through the HTTP layer for all three kinds).
- [x] **Month Navigation & Local Timezone (`src/Api/Monad.hs`, `src/Api/Budget.hs`, `src/Api/Transactions.hs`):**
  - `Api.Monad.localToday` (via `getZonedTime`, not `getCurrentTime`/`utctDay`) is the one shared local-date source; both pages' date inputs now pre-fill with it.
  - `Api.Monad.resolveViewedMonth` + `Domain.Types.yearMonthToText`/`parseYearMonth` (the canonical `"YYYY-MM"` text form) are shared by both pages' `?month=YYYY-MM` + `<- Prev | YYYY-MM | Next ->` navigation (a plain `<ul>`, not a `<nav>` — see ARCHITECTURE.md). Budget's inline-assign form carries the viewed month in a hidden `assignMonth` field so assigning while browsing a past/future month assigns into *that* month.
  - **Scope note — two sub-items not done:** "preserve user inputs on validation error" and "a `successBanner` when a created transaction falls outside the viewed month" were both dropped to keep this already-large step shippable; see ARCHITECTURE.md "Month navigation, local dates, and the account filter" for the related, intentional simplification that every mutating action on `/transactions` re-renders the *default* view (today's month, no filter) rather than threading the viewed month/filter through all six of that page's forms. None of this is a correctness issue — a failed form always still shows the error message, just with its own fields reset — but it's real, deferred UX polish, not an oversight.
  - **Tests:** `test/Domain/TypesSpec.hs` (`yearMonthToText`/`parseYearMonth` round-trip property + unit cases); `test/Api/BudgetSpec.hs` and `test/Api/TransactionsSpec.hs` (month nav links, viewing/rolling into a month, falling back on a missing/invalid `?month=`).
- [x] **Register Account Column & Per-Account Filter (`src/Api/Transactions.hs`, `src/Api/Accounts.hs`):**
  - Added the missing **Account** column to `transactionsTable`; `?account=<id>` filters the register (riding along on the Prev/Next links so it survives month navigation) with an `accountFilterBanner` ("Showing: X [show all accounts]"); account names on `/accounts` now link to `/transactions?account=<id>`.
  - **Tests:** `test/Api/TransactionsSpec.hs` (filtering, the Account column, the Accounts-page link).

### Step 6 — Two-Way Archiving, Server-Side Entity Guards & Track A Sign-Off (`H-1`, `H-2`, `L-1`, `L-2`) ✅ Done
- [x] Added idempotent `archive*` (`WHERE id = ? AND archived_at IS NULL`), `unarchiveAccount`, `unarchiveCategoryGroup`, and `unarchiveCategory` in `Db.Account` / `Db.Category`, plus `hx-confirm` on every `Archive` button and `Unarchive` controls on `/accounts` and `/categories` (`DECISIONS.md` §11, commit `c599309`).
- [x] Enforced server-side guards: rejected new transactions/assignments on archived accounts/categories (and cross-archive reassignment on edits via `movesOntoArchived*`), rejected creating categories in archived groups (`ArchivedCategoryGroup`), blocked archiving accounts with non-zero balance or unreconciled rows and categories with non-zero balance in any month `>= today` (`AUDIT-04`), filtered `Tracking` accounts out of the Spending form's account picker, hid `reconcileForm` on archived accounts, and added first-run onboarding banners.
- [x] Resolved all post-Track-A audit tickets (`AUDIT-01`..`AUDIT-08`, commit `9ae5492`; 222 passing tests) and synced `ARCHITECTURE.md`, `DECISIONS.md`, `package.yaml` (`github: "jus2tin/bucktracker"`), and `CHANGELOG.md`.
- [x] **Track A Exit Gate:** Recorded in [`docs/handoffs/2026-11-27-phase-02-track-a.md`](../handoffs/2026-11-27-phase-02-track-a.md). Bucktracker is now a complete, polished, offline-capable daily money tracker.

---

## Track B — Security, Concurrency, Backups & CI

**Goal:** Harden localhost security and SQLite concurrency, deliver automatic/manual backups, and lock everything behind `-Werror` CI. **This track's exit gate is the `v0.1.0` release tag** (see the 2026-11-27 amendment above) — Track C (bank import, below) is split out and does not block it.

### Step 7 — Localhost Security Middleware: CSRF, DNS Rebinding, Body Limits & Strict CSP (`H-4`, `H-5`, `track-b-spec.md` §2 — **Batch 1**) ✅ Done (`52dc4d6`, `d7ac10d`)
- [x] Created `src/Api/Middleware.hs` and wrapped `Api.application` (`http-types` added to `library.dependencies` in `package.yaml`; `appPort` & `appCsrfToken` added to `AppEnv`):
  1. **`Host` allowlist (DNS-rebinding defense):** Accepts only `localhost`, `localhost:<port>`, `127.0.0.1`, or `127.0.0.1:<port>` (`403 Forbidden` otherwise, including `Nothing`).
  2. **Same-origin + Stateless CSRF defense:** On unsafe methods, enforces `Sec-Fetch-Site` / `Origin` checks plus constant-time `bt_csrf` (`HttpOnly; SameSite=Strict`, multi-cookie aware via `lookupCookies`) verification paired with either `X-CSRF-Token` (set via `htmx:configRequest` in `static/app.js` from `<meta name="csrf-token">`) or hidden `_csrf` form field (`csrfForm_` across all mutating `Api.*` forms).
  3. **Streaming request body size cap:** Enforces 64 KB on standard routes via `getRequestBodyChunk`/`setRequestBodyChunks` (10 MB reserved on `/import/preview` for Track C; `413 Payload Too Large` otherwise).
  4. **Security headers:** `Content-Security-Policy: default-src 'none'; script-src 'self'; style-src 'self'; img-src 'self' data:; font-src 'self'; connect-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'`, `X-Frame-Options: DENY`, `X-Content-Type-Options: nosniff`, `Referrer-Policy: no-referrer`.
- [x] **Test Harness & Security Suite:** Refactored `test/Api/Setup.hs` (`withRawTestApp` + `withTestApp` using `around` + `bracket` `closePool` and temp-dir cleanup), resolved `AUDIT-09` & `AUDIT-10` (`d7ac10d`), and added `test/Api/SecuritySpec.hs`.

### Step 8 — SQLite WAL Concurrency, Single-Checkout Snapshots & Batched Reads (`H-6`, `M-2`, `M-5`) ✅ Done (`c90b7cf`, `effb6f5`)
- [x] Fixed `src/Db/Pool.hs` & `app/Main.hs` (`c90b7cf`): `PRAGMA busy_timeout = 5000` **first** in `openConfigured` (wrapped in `bracketOnError`), single-stripe `setNumStripes (Just 1)` pool (`maxResources = 4`), one-time `PRAGMA journal_mode = WAL` + `wal_autocheckpoint = 1000` in `createPool`, `PRAGMA wal_checkpoint(TRUNCATE)` in `closePool`, and `bracket (createPool ...) closePool` in `Main.hs`.
- [x] Added `src/Db/Tx.hs` (`withImmediateTransaction` `BEGIN IMMEDIATE` + `withReadSnapshot` `BEGIN DEFERRED`, masked against async exceptions) across all write paths (`insertSpending`, `insertTransfer`, `withReplaceable`, `setTransactionCleared`, `reconcileAccountIfMatches`, `applyMigration`), tested in `Db.PoolSpec` and `Db.TxSpec`.
- [x] Collapsed every `src/Api/*` handler (`Transactions`, `Budget`, `Categories`, `Accounts`) to **one `withConn` checkout per HTTP request** with `Db.Tx.withReadSnapshot` for consistent multi-table reads, and switched `localToday` / `resolveViewedMonth` to `IO`.
- [x] Exported `CorruptRow`, matched `"categorized"` explicitly in `assembleTransaction`, folded `requireAccount` inside `withImmediateTransaction` (including `IO` `precheck` in `withReplaceable`), and batched `transaction_lines` loading via `fetchLinesGrouped` (`effb6f5`).

### Step 9 — Domain, Validation, Config & Schema Guardrails (`M-1`, `M-3`, `M-4`, `M-5`, `L-3`) ✅ Done (`9ae5492`, `7ac07aa`)
- [x] Bounded `splitEvenly` (`<= 10,000`), capped `NewSpendingForm` split lines (`<= 50`), and validated `BUCKTRACKER_PORT` (`1..65535`) + non-empty `BUCKTRACKER_DB_PATH` in `Config.hs` (`ConfigSpec.hs`), building on `9ae5492`'s `TransferAmountMustBePositive`, `[1900, 2200]` year bounds, and trimmed/bounded names & payees.
- [x] Added `migrations/0002_import_index_and_constraints.sql` (`idx_transactions_account_import_hash` partial unique index + `idx_assignments_year_month`).

### Step 11 — Harden & Wire Online Backups (`H-3`, `DECISIONS.md` §7) ✅ Done (`7ac07aa`, `effb6f5`)
- [x] Refactored `src/Db/Backup.hs` to step in bounded `100`-page chunks with `10 ms` yield and `ErrorBusy`/`ErrorLocked` retry, reject self-overwrites (`equalFilePath` case-insensitive on Windows), create parent directories, stage in `<destPath>.tmp`, verify `PRAGMA integrity_check(10)`, atomically `renameFile`, and prune older timestamped snapshots (`-NN` zero-padded collision suffix).
- [x] Wired `hasPendingUpgrade`-gated automatic pre-migration backups (`pre-migration-*.db`, keep 10) in `Db.Pool.createPool`, CLI `--integrity-check` & `--backup [DEST]` flags in `app/Main.hs`, and `POST /accounts/backup` ("Create Backup" button) on `/accounts`.

### Step 12 — Test Suite Cleanup, Zero-Warning Build & GitHub Actions CI (`M-6`, `L-4`, `L-5`) ✅ Done (`52dc4d6`, `effb6f5`)
- [x] Cleaned up leaked pools and temp `.db`/`.db-wal`/`.db-shm` directories in `test/Api/Setup.hs` (`around` + nested `bracket`), centralized UTF-8 `bodyContains`/`bodyContainsCI` helpers, verified non-mutation on rejected POSTs, and expanded `Domain.Gen` boundary cases (`zeroCents`, `±1` cent, 28–31 month lengths).
- [x] Pruned unused dependencies in `package.yaml`, resolved all `-Worphans` warnings, verified `stack test --fast --ghc-options="-Werror"` passes from `stack clean` with **0 warnings** (268 examples, 0 failures), and enabled `--ghc-options="-Werror"` + CLI smoke tests in `.github/workflows/ci.yml`.
- [x] **Track B Exit Gate:** Recorded in [`docs/handoffs/2026-11-30-phase-02-track-b.md`](../handoffs/2026-11-30-phase-02-track-b.md) — ready to merge and tag **`v0.1.0`**!

---

## Track C — ABN AMRO Bank Statement Import (`/import`)

**Goal:** Eliminate manual data-entry drudgery via ABN AMRO (`CAMT.053` & `.TAB`/`.TXT`) bank statement import, with window-invariant SHA-256 deduplication so re-importing overlapping 18-month exports is always safe (`79c8bc9`, `d005635`).

### Step 10 — Bank Statement Import (`CAMT.053` & `.TAB`/`.TXT`) with `ImportHash` Deduplication ([`track-c-abn-amro-import-spec.md`](track-c-abn-amro-import-spec.md), `DECISIONS.md` §12)
- [x] **Pure Import Engine (`src/Domain/Import.hs`, `Domain/Import/Camt053.hs`, `Domain/Import/AbnTab.hs`):**
  - Implemented `ParsedStatement` / `ImportedRow`, namespace-agnostic `CAMT.053` XML parsing (`xml-conduit`), `.TAB`/`.TXT` parsing (UTF-8 + Windows-1252 fallback + `startBal <> amt == endBal`), `[1900, 2200]` year bounds, and window-invariant SHA-256 `ImportHash` (`camt053:v1:`, `camt053-fallback:v1:`, `abntab:v1:` via `cryptohash-sha256`).
- [x] **Database Deduplication & Atomic Batch Commit (`src/Db/Import.hs`, `Db/Transaction.hs`, `Db/Account.hs`, `migrations/0003_account_iban.sql`):**
  - Added `accounts.iban`, `Db.Import.classifyDuplicates` (`ExactDuplicate`, `PossibleDuplicate`, `NewEntry`), single-transaction `Db.Import.commitImportBatch` (idempotent duplicate skipping), target-side `insertTransferWithHashes`, and scoped `attachImportHash`.
- [x] **Import Preview & Categorization UI (`src/Api/Import.hs`, `Api/Middleware.hs`, `static/app.js`):**
  - Mounted `GET /import`, `POST /import/preview`, and `POST /import/commit` (`wai-extra`), multipart CSRF verification + `2 MiB` `/import/commit` cap, `"Import"` nav link, `/accounts` IBAN UI, and CSP-safe `importPreview` (`applyToSamePayee`).
- [x] **Tests & Audit Closure:** `test/Domain/ImportSpec.hs`, `test/Db/ImportSpec.hs`, `test/Api/ImportSpec.hs` covering all 8 golden-fixture cases plus `AUDIT-09`..`AUDIT-15` regression tests (336 examples, 0 failures, 0 warnings).
- [x] **Track C Exit Gate:** Recorded in [`docs/handoffs/2026-11-30-phase-02-track-c.md`](../handoffs/2026-11-30-phase-02-track-c.md).

---

## Track D — Reporting & Historical Analytics (`/reports`) — ✅ COMPLETE

> **Implemented (`8395816`, housekeeping `e7fb4ca`):** Track D is complete, audited clean, and documented in [`../handoffs/2026-11-30-phase-02-track-d.md`](../handoffs/2026-11-30-phase-02-track-d.md).
>
> **Track Split Note (2026-11-30):** Reporting (`/reports`, [`track-d-reporting-spec.md`](track-d-reporting-spec.md)) is Track D, Recurring Obligations (`/recurring`, [`track-e-recurring-spec.md`](track-e-recurring-spec.md)) is Track E, and Future Projections & Saved Scenarios (`/forecast`, [`track-f-projections-spec.md`](track-f-projections-spec.md)) is **Track F** — separating `/reports` and `/recurring` cleanly ahead of `/forecast` so projections reuse `Api.Svg`, `BasisPoints`, and Track E's `RecurringRule`s directly.

*(Original early draft below retained for historical reference; `/forecast` execution now lives in Track F.)*

### Scheduled Transactions & Cash-Flow Projections (Early Draft, Superseded by Track F)

**Goal:** Deliver recurring bills/income and future cash-flow/envelope simulation on `/forecast` while keeping `/budget` and `transactions` 100% strictly historical/present-tense.

### Architectural Rulings on `DECISIONS.md` §10's Open Questions

1. **Recurrence Rule Representation:** Closed, total sum type (`Once | Weekly | EveryNDays PositiveInt | EveryNMonths PositiveInt`, clamping anchor day-of-month via `fromGregorian` so Jan 31 → Feb 28/29 → Mar 31) rather than RFC 5545 `RRULE` strings.
2. **Lifecycle State:** `ScheduledItem` carries `siPaused :: Bool`, `siArchivedAt :: Maybe UTCTime`, optional `siEndDate :: Maybe Day`, and `siLastConfirmedDay :: Maybe Day` (preventing double-counting of occurrences already posted to the real ledger).
3. **Projection Horizon:** Default **6 months** on `/forecast`, with `?months=3|6|12` selector (capped at `24` months server-side).

### Step 13 — Pure `Domain.Schedule` & `Domain.Projection` Engine (`test/Domain/ProjectionSpec.hs`)
- [ ] Implement `src/Domain/Schedule.hs` (`ScheduledItem`, `ScheduledAction`, `RecurrenceRule`, smart constructors, total `occurrencesInRange`) and `src/Domain/Projection.hs` (pure simulation expanding active schedules into synthetic future events and folding `Domain.Budget.rolloverMonths` forward into `ProjectedWorld`, with projected account runway and category shortfall warnings).
- [ ] **QuickCheck properties (`test/Domain/ProjectionSpec.hs`):** Projected Invariant 1 holds at every simulated month; empty schedule list equals pure carry rollover; day-31 monthly clamping never drifts or crashes.

### Step 14 — Persistence Layer for Scheduled Items (`migrations/0003_scheduled_items.sql`, `src/Db/ScheduledItem.hs`)
- [ ] Create `scheduled_items` and `scheduled_item_lines` with strict `CHECK` constraints, plus CRUD, pause/archive, and atomic `confirmScheduledOccurrence` (inserting the real `Transaction` and advancing `last_confirmed_date` inside one `BEGIN IMMEDIATE` transaction).

### Step 15 — Scheduled Items Management UI & "Post to Ledger" Workflow (`src/Api/Schedules.hs`)
- [ ] Build `/schedules` (with Pico `<dialog>` forms + Alpine dynamic split support reused from Step 4!) for creating, pausing, archiving, and one-click **"Post to Ledger"** confirmation of due items.

### Step 16 — `/forecast` Cash-Flow & Envelope Projection Page (`src/Api/Forecast.hs`)
- [ ] Mount `/forecast` (`?months=3|6|12`) displaying account cash-flow runway & lowest-balance overdraft alerts, month-by-month projected category `Available` balances (highlighting upcoming negative shortfalls), and net-worth/savings trajectory — while verifying `/budget` remains strictly real cash only.

### Step 17 — `v0.2.0` Documentation Sync, Handoff & Architect Review #2
- [ ] Confirm `stack test --ghc-options=-Werror` is green; Carbon syncs `ARCHITECTURE.md`, `CHANGELOG.md` (`0.2.0.0`), `docs/handoffs/YYYY-MM-DD-phase-02-track-d.md`, and runs Architect Milestone Review #2 for `v0.2.0` sign-off.

---

## Track E — Recurring Obligations & Sinking Funds (`/recurring`, `DECISIONS.md` §13) — ✅ COMPLETE

> **Implemented (`311b299`):** Track E is complete, audited in [`../reviews/2026-11-30-post-track-e-audit.md`](../reviews/2026-11-30-post-track-e-audit.md) (`0` blocking issues; follow-ups `AUDIT-34`..`AUDIT-35`), and documented in [`../handoffs/2026-11-30-phase-02-track-e.md`](../handoffs/2026-11-30-phase-02-track-e.md) and [`track-e-recurring-spec.md`](track-e-recurring-spec.md).

### Core Scope Shipped
1. **Natural Category Placement + Orthogonal `is_fixed_obligation` Flag:** Every `recurring_rule` (`amount`, `cadence`: `Monthly | Quarterly | Annual`, `expected_day`, `target_category_id`) lands in its natural budget envelope (e.g., *Netflix*/*Crunchyroll* in *Entertainment*, *Basic-Fit* in *Sport*) so subscriptions compete directly with one-off purchases in that category, while `is_fixed_obligation :: Bool` distinguishes mandatory baseline bills (rent/mortgage, health insurance, utilities, internet, municipal/vehicle taxes) from discretionary subscriptions.
2. **Dedicated `/recurring` View & Monthly Baseline Summary:** Displays all recurring rules with derived monthly status (`Paid` / `Funded` / `Due`, matched via outflow-only payee matching and category assignments) and reports the **monthly mandatory fixed-obligation baseline** (including cycle-exact `splitEvenly` quarterly/annual sinking-fund accruals and pooled ceiling baselines) separately from **discretionary recurring subscriptions**.
3. **One-Click "Fund Recurring" Action:** Atomically and idempotently tops up each active recurring rule's target category `Assignment` for the active month (aggregating multiple rules targeting the same category) without manual data entry across 10+ rows (`applyFundingPlan`).

---

## Track F — Future Projections, Cash-Flow Runway & Saved Scenarios (`/forecast`, `DECISIONS.md` §10)

**Status:** Turnkey engineering specification ready in [`docs/phases/track-f-projections-spec.md`](track-f-projections-spec.md) (executes **immediately after Track UX**; depends on Track D's `Api.Svg`/`BasisPoints`, Track E's `RecurringRule`s, and Track UX's consolidated `<nav>` / persistent Accounts Strip).

### Core Scope Locked In
1. **Reuses Track E + Planned Events:** Automatically pulls Track E's `recurring_rules` as the recurring outflow backbone and adds expected recurring income, transfers, one-off planned events (`forecast_events`), per-rule overrides (`forecast_rule_overrides`), and optional per-account annual growth/interest rates (`forecast_account_rates` in `BasisPoints`).
2. **Dual-Mode Horizon & Zero-JS Continuation Chart:** Supports **Monthly Runway** (`3m | 6m | 12m | 24m`, default `6m`) for envelope rollover & overdraft/shortfall warnings, plus **Multi-Year Net-Worth** (`5y | 10y | 20y`, up to `240` months of pure `Integer`-safe compounding), plotted seamlessly from historical actuals into a dashed projection line via `Api.Svg`.
3. **Saved Named Scenarios & Emergency Runway:** Persists named scenarios in `migrations/0007_forecast_scenarios.sql` (`"Baseline"`, cloneable into `"Buy a Car"`, `"Job Change"`, etc., with side-by-side comparison and a one-click *"Exclude discretionary subscriptions"* toggle), plus an integer-tenths Emergency Runway KPI (`liquidOnBudgetCash ÷ fixedObligationMonthlyBaseline`).
- [ ] **Step F-1:** Pure `src/Domain/Projection.hs` + QuickCheck invariants `F-1`..`F-6` (`test/Domain/ProjectionSpec.hs`).
- [ ] **Step F-2:** `migrations/0007_forecast_scenarios.sql` + `src/Db/Forecast.hs` (`test/Db/ForecastSpec.hs`).
- [ ] **Step F-3:** `src/Api/Forecast.hs` (`/forecast` + scenario CRUD + continuation SVG + `test/Api/ForecastSpec.hs`).
- [ ] **Step F-4:** Architect audit & docs sync (`ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, `docs/onboarding/README.md`, `docs/handoffs/`).

---

## Track UX — UX Cohesion, Ergonomics & Happy-Flow Polish (Queued Immediately Before Track F)

- **Date:** 2026-12-01
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Execute **strictly after Storage Decoupling Level 1 (`DECOUPLE-01`–`03`) and the Option B `Has*` `ReaderT`/`ExceptT` refactor** complete on `main`, and **immediately before Track F (`/forecast`)**, so Track F inherits the consolidated `<nav>` and persistent Accounts Strip on first land.
- **Migration:** `migrations/0006_ux_ordering_and_reconciled_at.sql` (shifts Track F to `0007_forecast_scenarios.sql` and Track G to `0008_payee_rules.sql`).
- **Related Decisions:** [`DECISIONS.md` §§3–5, §11–12, §16](../../DECISIONS.md), [`storage-decoupling-level1-spec.md`](storage-decoupling-level1-spec.md).

### Goal & Architectural Guardrails

Transform Bucktracker from a collection of standalone CRUD tables into a cohesive, ritual-driven personal finance app built around two primary daily loops — **Payday Allocation** and **Daily Transaction Check-In** — without breaking our zero-build frontend stack or any domain invariant:

1. **Zero-SQLite Handler Boundary (Level 1 + Option B):** All handlers/views run via `Db.Handle` (`DbConn` / `DbPool`) and `Has*` `ReaderT`/`ExceptT` helpers — zero `Database.SQLite.*` imports in `src/Api/**` or `src/Domain/**`, and zero `Double`/`Float` currency math anywhere.
2. **Strict CSP (`style-src 'self'; script-src 'self'`):** Zero inline `style="..."` attributes, zero `<style>` elements, zero `on*=` attributes, and zero inline `x-data="{ ... }"` object literals or dynamic attribute string interpolation in Alpine.js (`@alpinejs/csp` reads `data-*` attributes and named `Alpine.data` factories registered in `static/app.js`).
3. **Invariant 5 Preservation on Triage Pills:** Committed rows in `transactions` never contain uncategorized expenses (`Categorized (NonEmpty TransactionLine)` is enforced by types and schema). Therefore `/transactions` triage pills surface real committed actionable states (`"N uncleared"`, `"N overspent"`, `"€X Ready to Assign"`), leaving `"N uncategorized"` strictly for un-committed `/import/preview` rows or any future staging table.
4. **Backward Route & Progressive-Enhancement Compatibility:** Keep `/categories`, `/accounts`, `/recurring`, and `/import` routes operational (no breaking 404s for existing bookmarks or test suites), and ensure every new form uses `Api.Html.csrfForm_` with `method="post"` + `action="..."` alongside HTMX attributes.

---

### Step UX-1 — Schema (`0006`), Category Ordering/Rename & `last_reconciled_at` Persistence — ✅ COMPLETE (`36d15c6`, `a36d862`)

**Locations:** `migrations/0006_ux_ordering_and_reconciled_at.sql`, `src/Domain/Account.hs`, `src/Domain/Category.hs`, `src/Db/Account.hs`, `src/Db/Category.hs`, `src/Db/Transaction/Edit.hs`, `test/Db/{Migrations,Category,Transaction}Spec.hs`

1. **Migration (`migrations/0006_ux_ordering_and_reconciled_at.sql`):**
   - Omit any no-op `PRAGMA foreign_keys = ON;` (`Db.Pool.openConfigured` sets it per connection).
   - Add explicit ordering and reconciliation timestamp columns without touching shipped `0001`–`0005`:
     ```sql
     ALTER TABLE category_groups ADD COLUMN sort_order INTEGER NOT NULL DEFAULT 0;
     ALTER TABLE categories ADD COLUMN sort_order INTEGER NOT NULL DEFAULT 0;
     ALTER TABLE accounts ADD COLUMN last_reconciled_at TEXT;

     UPDATE category_groups SET sort_order = id;
     UPDATE categories SET sort_order = id;
     ```
2. **Domain Types (Read-Only `HasField` Encapsulation Preserved):**
   - `Domain.Account`: add `_accLastReconciledAt :: Maybe UTCTime` + `instance HasField "lastReconciledAt" Account (Maybe UTCTime)`. Update `mkAccount` (`Nothing`) and `unsafeReconstructAccount`.
   - `Domain.Category`: add `_cgSortOrder :: Int` on `CategoryGroup` and `_catSortOrder :: Int` on `Category`, plus read-only `HasField "sortOrder"` instances (`mkCategoryGroup` / `mkCategory` take `0` or explicit order; `unsafeReconstruct*` updated with `sortOrder`). Export `data ReorderDirection = MoveUp | MoveDown deriving stock (Eq, Show)`.
   - `Domain.Error`: if adding a dedicated move-money error in Step UX-4 (`MoveRequiresDistinctCategories`), keep `Api.Error.domainErrorText` exhaustive.
3. **Database Layer (`Db.*` over `DbConn`):**
   - **`Db.Category`:**
     - Order queries by `ORDER BY sort_order, id` (`listCategoryGroups`, `listCategories`, `listCategoriesInGroup`).
     - In `insertCategoryGroup` / `insertCategory`, compute `COALESCE(MAX(sort_order), 0) + 1` inside `withImmediateTransactionE` (scoped to `group_id = ?` for categories) so newly added items append cleanly at the bottom.
     - Add `renameCategoryGroup :: DbConn -> CategoryGroupId -> Text -> IO (Either DomainError ())` and `renameCategory :: DbConn -> CategoryId -> Text -> IO (Either DomainError ())` validated via `nonEmptyName`.
     - Add `reorderCategoryGroup :: DbConn -> CategoryGroupId -> ReorderDirection -> IO ()` and `reorderCategory :: DbConn -> CategoryId -> ReorderDirection -> IO ()` inside `withImmediateTransaction`: look up the target row and its nearest *active* (`archived_at IS NULL`) sibling in `MoveUp`/`MoveDown` order (`sort_order, id`), and atomically swap their `sort_order` values (`UX1-01` — skipping archived siblings in one click, and leaving reorders on archived/unknown/boundary rows as idempotent no-ops).
   - **`Db.Transaction.Edit.reconcileAccountIfMatches`:**
     - Inside its existing `BEGIN IMMEDIATE` transaction (`Right` match path), update `UPDATE accounts SET last_reconciled_at = ? WHERE id = ?` with `getCurrentTime` atomically alongside marking `Cleared -> Reconciled`. Leave `last_reconciled_at` untouched on balance mismatch.
   - **`Db.Transaction.loadAccountsStripSnapshot :: DbConn -> IO [AccountStripItem]`** *(placed in `Db.Transaction` rather than `Db.Account` to avoid a `Db.Account` ↔ `Db.Transaction.Write` import cycle, using module-local `DuplicateRecordFields`/`NoFieldSelectors` for the plain `AccountStripItem` DTO)*:
     - Runs inside one `withReadSnapshot` returning non-archived (and active-relevant) account summaries:
       ```haskell
       data AccountStripItem = AccountStripItem
         { account        :: Account
         , balance        :: Cents
         , clearedBalance :: Cents
         , unclearedCount :: Int
         } deriving stock (Eq, Show)
       ```
       ordered with active `OnBudget` accounts (`Checking`, `Savings`, `Cash`) before active `Tracking` accounts, followed by archived only if non-zero (matching `Domain.Account`).
4. **Tests:**
   - `Db.MigrationsSpec`: verify `0006` backfills `sort_order = id` and defaults `last_reconciled_at` to `NULL`.
   - `Db.CategorySpec`: verify `renameCategory*` validation (`EmptyName`, `NameTooLong`, `InvalidCharacters`), `reorderCategoryGroup`/`reorderCategory` swap order, and no-op bounds at first (`MoveUp`) and last (`MoveDown`).
   - `Db.TransactionSpec`: verify `reconcileAccountIfMatches` stamps `last_reconciled_at` on match and leaves it `Nothing`/unchanged on mismatch.

---

### Step UX-2 — Consolidated Navigation, Persistent Accounts Strip & Global `+ Transaction` Modal — ✅ COMPLETE (`e8f4b0e`, `6006caa`)

**Locations:** `src/Api/Html.hs`, `src/Api/View/Common.hs`, `src/Api/Transactions.hs`, `src/Api/View/Transactions/Forms.hs`, `src/Api/Accounts.hs`, `src/Api/Budget.hs`, `src/Api/Reports.hs`, `src/Api/Recurring.hs`, `src/Api/Import.hs`, `static/app.js`, `test/Api/{Accounts,Transactions,Budget,Security}Spec.hs`

1. **Consolidated `<nav>` (`src/Api/Html.hs`):**
   - Collapse the 7 flat top-level nav links down to core daily workflows + a semantic `<details class="nav-more">` disclosure menu:
     ```html
     <header class="container">
       <nav>
         <ul><li><strong>Bucktracker</strong></li></ul>
         <ul>
           <li><a href="/budget">Budget</a></li>
           <li><a href="/transactions">Transactions</a></li>
           <li><a href="/reports">Reports</a></li>
           <!-- Track F later adds: <li><a href="/forecast">Forecast</a></li> -->
           <li>
             <details class="nav-more">
               <summary>Tools</summary>
               <ul>
                 <li><a href="/recurring">Recurring</a></li>
                 <li><a href="/import">Import</a></li>
                 <li><a href="/accounts">Accounts &amp; Backups</a></li>
               </ul>
             </details>
           </li>
           <li>
             <button type="button" id="global-add-tx-btn" class="nav-add-tx" data-quick-add-url="/transactions/quick-add">+ Transaction <kbd>n</kbd></button>
           </li>
         </ul>
       </nav>
       <!-- Persistent Accounts Strip (<aside>, NEVER a second <nav>!) -->
     </header>
     ```
   - *(Test note: keep **only one `<nav>`** in `page` so existing fragment-vs-page `Api.*Spec` checks asserting absence of `<nav>` on HTMX fragments remain valid!)*
2. **Persistent Accounts Summary Strip (`Api.Html`, `Api.View.Common`):**
   - Introduce `accountsStripAside :: Bool -> CsrfToken -> [AccountStripItem] -> Html ()` and `accountsStripAsideWithBanner :: Bool -> CsrfToken -> Maybe Text -> Maybe Text -> [AccountStripItem] -> Html ()` (`UX2-01` — renders strip reconcile banners *inside* `<aside id="accounts-strip">` for a single-root HTMX swap, plus shared `reconcileForm` moved from `Api.View.Accounts` into `Api.View.Common`; when `isOob = True`, attach `hxSwapOob_ "outerHTML"` on `<aside id="accounts-strip" ...>`).
   - Provide `pageWithStrip :: CsrfToken -> Text -> [AccountStripItem] -> Html () -> Html ()` and `pageOrFragmentWithStrip :: CsrfToken -> Maybe Text -> Text -> [AccountStripItem] -> Html () -> Html ()` (emitting `<aside id="accounts-strip" ...>` inside `pageWithStrip` on full page loads, and appending the OOB `accountsStripAside True` sibling fragment on HTMX balance-mutating responses from `/accounts/*`, `/transactions/*`, `/import/commit`).
   - Each non-archived account chip in `#accounts-strip`:
     - Groups visually under `On-Budget` (`Checking`/`Savings`/`Cash`) and `Tracking` (`Tracking`).
     - Shows `<a class="strip-acc-link" href="/transactions?account=<id>">` with account name + `<span class="amount">€X</span>`.
     - Shows compact status metadata: `Reconciled YYYY-MM-DD` (if `lastReconciledAt = Just t`), `Never reconciled`, plus `N uncleared` badge if `unclearedCount > 0`.
     - Embeds an inline progressive-disclosure reconcile drawer:
       ```html
       <details class="strip-reconcile-drawer">
         <summary role="button" class="secondary outline btn-sm">Reconcile</summary>
         <!-- Reuses Api.View.Accounts.reconcileForm (csrfForm_ + Alpine reconcileCalc + data-cleared-cents) -->
       </details>
       ```
       Note: `POST /accounts/:id/reconcile` accepts an optional hidden `returnTo` or uses `HX-Target` / OOB strip update so reconciling from the strip updates `#accounts-strip` cleanly.
3. **Global `+ Transaction` Quick-Add Route & `<dialog>` (`Api.Transactions`, `Api.Html`, `static/app.js`):**
   - Mount `"transactions" :> "quick-add" :> Get '[HTML] (Html ())` in `Api.Transactions`: renders a compact `#quick-add-panel` fragment containing the Expense (`newSpendingForm`, pre-opened with `open_ ""`), Inflow (`newInflowForm`), and Transfer (`newTransferForm`) forms using distinct `quick-add-{expense,inflow,transfer}-details` IDs and `name="quick-add-drawer"` (`UX2-02` — avoiding duplicate DOM IDs when opened on `/transactions`, and ensuring `htmx:afterSwap` focus lands on a visible field) with `hx-target` set cleanly (submitting from `#quick-add-panel` re-renders `#quick-add-panel` + OOB `#accounts-strip` via hidden `quickAddSource="quick-add"` without breaking `#transactions-content` swaps when that element isn't in the DOM).
   - Render empty `<dialog id="global-tx-dialog" class="quick-tx-dialog" aria-labelledby="quick-tx-title">` inside `Api.Html.page`:
     - Header `<header>` with `<strong id="quick-tx-title">New Transaction</strong>` and `<button type="button" class="close-dialog" data-close-dialog="global-tx-dialog" aria-label="Close">✕</button>`.
     - `<div id="global-tx-body"></div>`.
   - In `static/app.js`:
     - Clicking `#global-add-tx-btn` fetches `btn.dataset.quickAddUrl` via `htmx.ajax('GET', url, '#global-tx-body')`, shows `#global-tx-dialog` (`dialog.showModal()`), and focuses the first field once swapped (`htmx:afterSwap`).
     - Document `keydown` `n`: outside `INPUT`/`TEXTAREA`/`SELECT`/`[contenteditable]` and with no modifier keys, if `#new-expense-details` exists on `/transactions` open that drawer as today; otherwise click `#global-add-tx-btn`.
     - Clicking `[data-close-dialog]` closes its matching `<dialog>`. (Pico handles `Escape` natively on `showModal()`.)
4. **Tests:**
   - Assert `#accounts-strip` renders on `/budget`, `/transactions`, `/reports`, `/accounts`, and `/recurring`, grouped into On-Budget vs Tracking, with `/transactions?account=<id>` links and `Never reconciled` / `Reconciled YYYY-MM-DD` metadata.
   - Assert `<nav>` shows `Budget`, `Transactions`, `Reports`, `<details class="nav-more">` (`Tools`), and `#global-add-tx-btn`.
   - Assert `GET /transactions/quick-add` returns `200` with `csrfForm_` forms and zero `<nav>` elements.
   - Assert mutating `/transactions/spending` updates `#accounts-strip` via `hx-swap-oob="outerHTML"`.

---

### Step UX-3 — Fold Category Management into `/budget` & Payday Allocation Happy Flow — ✅ COMPLETE (`5701163`)

**Locations:** `src/Domain/Budget.hs`, `src/Db/Assignment.hs`, `src/Api/Budget.hs`, `src/Api/View/Budget.hs`, `src/Api/Transactions.hs`, `src/Api/Import.hs`, `test/Domain/BudgetSpec.hs`, `test/Db/AssignmentSpec.hs`, `test/Api/{Budget,Transactions,Import}Spec.hs`

1. **Inline Category Management Directly Inside `/budget` (`Api.Budget`, `Api.View.Budget`):**
   - Add budget-scoped category/group management routes on `BudgetApi` (all returning updated `#budget-content` + OOB `#accounts-strip` via `pageOrFragment` and preserving `?month=` via hidden `returnMonth` input!):
     - `"budget" :> "groups" :> ReqBody '[FormUrlEncoded] NewCategoryGroupForm :> Post '[HTML] (Html ())`
     - `"budget" :> "groups" :> Capture "id" CategoryGroupId :> "rename" :> ReqBody '[FormUrlEncoded] RenameForm :> Post '[HTML] (Html ())`
     - `"budget" :> "groups" :> Capture "id" CategoryGroupId :> "reorder" :> ReqBody '[FormUrlEncoded] ReorderForm :> Post '[HTML] (Html ())`
     - `"budget" :> "groups" :> Capture "id" CategoryGroupId :> "archive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())`
     - `"budget" :> "groups" :> Capture "id" CategoryGroupId :> "unarchive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())`
     - `"budget" :> "categories" :> ReqBody '[FormUrlEncoded] NewBudgetCategoryForm :> Post '[HTML] (Html ())`
     - `"budget" :> "categories" :> Capture "id" CategoryId :> "rename" :> ReqBody '[FormUrlEncoded] RenameForm :> Post '[HTML] (Html ())`
     - `"budget" :> "categories" :> Capture "id" CategoryId :> "reorder" :> ReqBody '[FormUrlEncoded] ReorderForm :> Post '[HTML] (Html ())`
     - `"budget" :> "categories" :> Capture "id" CategoryId :> "archive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())`
     - `"budget" :> "categories" :> Capture "id" CategoryId :> "unarchive" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())`
   - Keep `src/Api/Categories.hs` (`/categories`, `/category-groups*`) mounted for compatibility so existing specs/bookmarks still pass.
   - **UI (`Api.View.Budget`):**
     - Add `<details class="manage-categories-drawer">` above/beside the budget table (`"Manage categories"`): expands `+ Add group`, `+ Add category`, and an `"Archived groups & categories"` list with `Unarchive` `csrfForm_` buttons.
     - On each group header row and each category row, render compact progressive-disclosure controls (`.row-actions`): inline Rename `<details>` (`csrfForm_` + text input + `Save`), `↑` / `↓` reorder `csrfForm_`s (`MoveUp` / `MoveDown`), and `Archive` `csrfForm_` (`hx-confirm`, wired to `Db.Category.archiveCategoryGroupIfEmpty` / `Db.Budget.archiveCategoryIfClean`).
     - Notice: `Db.Budget.loadBudgetHistory` already sorts categories/groups by `sort_order, id` once Step UX-1 lands, so reordered groups and categories appear immediately in the new order on `/budget`.
2. **Payday Allocation Loop (`Domain.Budget`, `Db.Assignment`, `Api.Budget`, `Api.Transactions`, `Api.Import`):**
   - **Pure helper (`src/Domain/Budget.hs`):**
     - Add:
       ```haskell
       copyAssignmentsFromPreviousMonth
         :: YearMonth -> [Category] -> [Assignment] -> Map CategoryId Cents
       ```
       Behavior: filters `categories` to active (non-archived) categories whose current assignment in `ym` is `zeroCents`, looks up their `prevYearMonth ym` assignment, and keeps strictly positive (`> zeroCents`) amounts (skipping negative returns so prior returns are never blindly re-subtracted).
   - **Atomic batch write (`src/Db/Assignment.hs`):**
     - Add:
       ```haskell
       setAssignmentsBatchIfActive
         :: DbConn -> YearMonth -> [(CategoryId, Cents)] -> IO (Either DomainError Int)
       ```
       Runs inside a single `withImmediateTransactionE`: verifies every target `CategoryId` exists and is not archived (`ArchivedCategory`), upserts each `(cid, ym, amt)` row, and returns the count of updated rows (rolling back the entire batch on any `Left`).
   - **Budget Page Routes & Sticky `.rta-bar` (`Api.Budget`, `Api.View.Budget`):**
     - Mount:
       - `Header "HX-Request" Text :> "budget" :> "copy-previous" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())`
       - `Header "HX-Request" Text :> "budget" :> "fund-recurring" :> ReqBody '[FormUrlEncoded] MonthContextForm :> Post '[HTML] (Html ())` (delegates to `Db.Recurring.applyFundingPlan conn ym FundAll` and surfaces `"Funded N recurring categories."` via `successBanner`).
     - Replace `.rta-banner` with sticky `<section class="rta-bar ...">`:
       - `rta > zeroCents`: class `rta-positive`, displays `"Ready to Assign: €X"`, plus `Copy Last Month` and `Fund Recurring` `csrfForm_` buttons.
       - `rta == zeroCents`: class `rta-zero`, displays `"All money assigned — Ready to Assign: €0.00 ✓"` (calm zero-state), still keeping secondary action buttons muted/accessible if recurring or empty rows remain.
       - `rta < zeroCents`: class `rta-overassigned`, displays `"Overassigned by €|X| — reduce category assignments"` alongside `errorBanner`-compatible visual contrast.
   - **Inflow CTA Banner (`Api.Transactions`, `Api.Import`):**
     - After `createInflowHandler` succeeds (or after `Api.Import.handleCommit` commits at least 1 row including a `CommitInflow` / `CommitCategory` inflow impact), query `Db.Budget.loadBudgetHistory conn ym` (for the inflow's `dayToYearMonth day` or viewed month), look up `viewedBudget.readyToAssign`, and if `rta > zeroCents`, render a `div.banner.action` (`role="status"`):
       `<strong>Payday check:</strong> €X Ready to Assign — <a href="/budget?month=YYYY-MM">Allocate now →</a>`.
3. **Tests:**
   - `Domain.BudgetSpec`: QuickCheck property that `copyAssignmentsFromPreviousMonth` is idempotent (`f` applied twice changes nothing on the second pass), never outputs archived categories or negative assignments, and resulting assignments satisfy `budgetBalancesAccounts`.
   - `Db.AssignmentSpec`: `setAssignmentsBatchIfActive` rolls back the entire batch if one `CategoryId` is archived.
   - `Api.BudgetSpec`: inline group/category create, rename, up/down reorder, archive, `POST /budget/copy-previous`, `POST /budget/fund-recurring`, and `.rta-zero` calm zero-state rendering.
   - `Api.TransactionsSpec` & `Api.ImportSpec`: creating/importing an inflow renders `"Allocate now →"` pointing to `/budget?month=YYYY-MM` when `RTA > 0`.

---

### Step UX-4 — Daily Check-In Triage, Deep-Link Activity & Contextual Overspending / Move-Money Loop — ✅ COMPLETE (`396231c`, `af7af67`)

**Locations:** `src/Domain/Error.hs`, `src/Domain/Budget.hs`, `src/Db/Assignment.hs`, `src/Api/Error.hs`, `src/Api/Budget.hs`, `src/Api/View/Budget.hs`, `src/Api/Transactions.hs`, `src/Api/View/Transactions.hs`, `src/Api/Import.hs`, `src/Api/View/Import.hs`, `test/{Domain/Budget,Db/Assignment,Api/Budget,Api/Transactions,Api/Import}Spec.hs`

1. **Clickable `/budget` Activity Deep-Links (`Api.View.Budget`):**
   - In `categoryMonthRow`, when `cm.activity /= zeroCents`, wrap `centsToEuroText cm.activity` in:
     ```haskell
     a_ [class_ "activity-link", href_ ("/transactions?category=" <> categoryIdText cm.categoryId <> "&month=" <> yearMonthToText ym)]
        (toHtml (centsToEuroText cm.activity))
     ```
     When `cm.activity == zeroCents`, keep plain text (`0.00`).
2. **`/transactions` Triage Bar & Scoped Filters (`Api.Transactions`, `Api.View.Transactions`):**
   - Extend `TransactionsApi` `GET /transactions`:
     ```haskell
     "transactions"
       :> QueryParam "month" Text
       :> QueryParam "account" Text
       :> QueryParam "category" CategoryId
       :> QueryParam "status" Text
       :> Get '[HTML] (Html ())
     ```
   - Parse `statusParam :: Maybe Text` totally (`parseStatusFilter :: Text -> Maybe TransactionStatus` supporting `"uncleared"`, `"cleared"`, `"reconciled"` — unrecognized values ignored safely).
   - Filter rendered rows in `renderFragment` by `accountFilter`, `categoryFilter` (matching any `Categorized` line targeting that `CategoryId`), and `statusFilter`, while **keeping `allTxsInMonth` intact** for `isLockedTransaction` (preserving `AUDIT-02.4`) and **triage count computation**.
   - Preserve active `&account=`, `&category=`, and `&status=` query params across `monthNavWithSuffix`, and replace/generalize `accountFilterBanner` with `activeFiltersBanner` (`Showing: ... [Clear filters]`).
   - Render `.triage-bar` near the top of `#transactions-content` strictly when actionable counts `> 0`:
     - Count `unclearedCount = length [tx | tx <- transactionsInMonth, tx.status == Uncleared]`: if `> 0`, emit `<a class="triage-pill triage-uncleared" href="/transactions?status=uncleared&month=YYYY-MM">N uncleared</a>`.
     - Load month's `MonthlyBudget` (via `Db.Budget.loadBudgetHistory conn ym`):
       - Count active categories in `viewedBudget.categoryMonths` with `available cm < zeroCents`: if `> 0`, emit `<a class="triage-pill triage-overspent" href="/budget?month=YYYY-MM">N overspent</a>`.
       - If `viewedBudget.readyToAssign > zeroCents`: emit `<a class="triage-pill triage-rta" href="/budget?month=YYYY-MM">€X Ready to Assign</a>`.
3. **Pure Move-Money Math & Atomic `POST /budget/move` (`Domain.Budget`, `Db.Assignment`, `Api.Budget`):**
   - **`Domain.Error` & `Api.Error`:** Add `MoveRequiresDistinctCategories` (`"Choose a different category to move money from."`).
   - **`src/Domain/Budget.hs`:**
     ```haskell
     data MoveSource
       = MoveFromReadyToAssign
       | MoveFromCategory CategoryId
       deriving stock (Eq, Show)

     planMoveMoney
       :: MoveSource -> CategoryId -> PositiveCents -> MonthlyBudget
       -> Either DomainError [(CategoryId, Cents)]
     ```
     - Rejects `MoveFromCategory srcCid` when `srcCid == targetCid` with `Left MoveRequiresDistinctCategories`.
     - Reads current `assigned` in `mb` (`zeroCents` if no assignment row exists yet):
       - `MoveFromReadyToAssign`: returns `Right [(targetCid, targetAssigned <> amt)]` (reducing `Ready to Assign` by `amt`).
       - `MoveFromCategory srcCid`: returns `Right [(srcCid, srcAssigned <> negateCents amt), (targetCid, targetAssigned <> amt)]` (moving `amt` directly from `src` to `target` without changing `Ready to Assign`!).
   - **`src/Db/Assignment.hs`:**
     ```haskell
     moveAssignment
       :: DbConn -> YearMonth -> MoveSource -> CategoryId -> PositiveCents
       -> IO (Either DomainError ())
     ```
     Inside one `withImmediateTransactionE`: checks target category exists & is active (and `srcCid` if `MoveFromCategory`), ensures `srcCid /= targetCid`, reads current assignments for `(ym, [src, target])`, computes new `assigned` values, and persists both atomically.
   - **`src/Api/Budget.hs`:**
     - Mount `Header "HX-Request" Text :> "budget" :> "move" :> ReqBody '[FormUrlEncoded] MoveMoneyForm :> Post '[HTML] (Html ())`:
       - `MoveMoneyForm`: `moveMonth :: Text`, `moveFrom :: Text` (`"rta"` or `"category:<id>"`), `moveToCategoryId :: Text`, `moveAmount :: Text`, `moveReturnTo :: Maybe Text`.
       - Allowlist `moveReturnTo`: only `"/transactions"` triggers a redirect/re-render back to `/transactions`; otherwise render `#budget-content` (+ OOB `#accounts-strip`) cleanly via `pageOrFragment`.
4. **Contextual Overspending Nudge (`Api.Transactions`, `Api.Import`, `Api.View.Budget`):**
   - After `createSpendingHandler`, `editSpendingHandler`, or `Api.Import.handleCommit` writes categorized lines, evaluate `loadBudgetHistory conn affectedYm` for the affected month(s)/categories:
     - Collect active touched categories where `available cm < zeroCents`, sorted by `abs (available cm)` descending.
     - Render `overspendingNudgeBanner :: CsrfToken -> YearMonth -> Text -> [Category] -> MonthlyBudget -> [(Category, Cents)] -> Html ()` inside `div.banner.warning` (`role="status"`):
       - Text: `"Groceries is overspent by €15.00"`
       - Inline `<details class="cover-drawer"><summary role="button" class="outline btn-sm">Cover from another category →</summary> ... </details>` containing a `csrfForm_` posting to `POST /budget/move` with hidden `moveToCategoryId`, `moveMonth`, `moveReturnTo`, pre-filled `moveAmount = abs(shortfall)`, and `<select name="moveFrom">` listing `"Ready to Assign (€...)"` plus every active category with `available cm > zeroCents` (`"Dining Out (€120.00 available)"`).
   - Also render a compact `Cover` `<details class="cover-drawer">` trigger directly beside negative `.avail-pill.avail-neg` cells on `/budget`.
5. **Tests:**
   - `Domain.BudgetSpec`: QuickCheck properties for `planMoveMoney` — always preserves `budgetBalancesAccounts`, total assigned delta equals `0` for `MoveFromCategory` and `+amt` for `MoveFromReadyToAssign`, rejects `src == target`.
   - `Db.AssignmentSpec`: `moveAssignment` moves funds atomically and rolls back completely if either source or target category is archived.
   - `Api.BudgetSpec`: clickable Activity link (`href="/transactions?category=..."`), `POST /budget/move` from both `"rta"` and `"category:<id>"`, inline `Cover` popover on overspent category.
   - `Api.TransactionsSpec` & `Api.ImportSpec`: `?category=`, `?status=uncleared`, `.triage-bar` counts, overspending warning banner + inline `POST /budget/move` cover flow.

---

### Step UX-5 — Ergonomic Ledger CSS Design Tokens & CSP-Safe Smart Form Defaults — ✅ COMPLETE (`88d4e9f`)

**Locations:** `static/app.css`, `static/app.js`, `src/Api/View/Transactions/Forms.hs`, `test/Api/{Budget,Transactions,Security}Spec.hs`

1. **Exact CSS Design Tokens & Layout Rules (`static/app.css`, Zero Inline Styles):**
   - Preserve all existing Pico CSS token overrides, `.banner`, `.month-nav`, `.amount`, and `.edit-toggle` rules; layer the following cleanly:
     ```css
     :root {
       --bt-row-pad-y: 0.4rem;
       --bt-sticky-bg: var(--pico-background-color);
       --bt-avail-pos: var(--pico-ins-color);
       --bt-avail-pos-bg: color-mix(in oklab, var(--pico-ins-color) 16%, transparent);
       --bt-avail-zero: var(--pico-muted-color);
       --bt-avail-zero-bg: color-mix(in oklab, var(--pico-muted-color) 14%, transparent);
       --bt-avail-neg: var(--pico-del-color);
       --bt-avail-neg-bg: color-mix(in oklab, var(--pico-del-color) 18%, transparent);
       --bt-warn-color: light-dark(#9a5b00, #f0b44c);
     }
     ```
   - **Numeric precision:** apply `font-variant-numeric: tabular-nums` on `.amount`, `.avail-pill`, `.triage-pill`, `.strip-acc-balance`, and `.rta-bar`.
   - **Semantic Available Pills (Exclusive to `/budget`'s `Available` column):**
     ```css
     .avail-pill {
       display: inline-block;
       padding: 0.12rem 0.55rem;
       border-radius: 999px;
       font-size: 0.85rem;
       font-weight: 600;
       font-variant-numeric: tabular-nums;
     }
     .avail-pos  { color: var(--bt-avail-pos);  background-color: var(--bt-avail-pos-bg); }
     .avail-zero { color: var(--bt-avail-zero); background-color: var(--bt-avail-zero-bg); }
     .avail-neg  { color: var(--bt-avail-neg);  background-color: var(--bt-avail-neg-bg); }
     ```
   - **Tighter Ledger Row Density & Sticky Headers / Sticky RTA Bar:**
     ```css
     table.ledger-table th,
     table.ledger-table td {
       padding-block: var(--bt-row-pad-y);
     }
     table.ledger-table thead th {
       position: sticky;
       top: 0;
       z-index: 2;
       background-color: var(--bt-sticky-bg);
     }
     .rta-bar {
       position: sticky;
       top: 0;
       z-index: 3;
       display: flex;
       flex-wrap: wrap;
       align-items: center;
       justify-content: space-between;
       gap: 0.75rem;
       padding: 0.65rem 1rem;
       margin-block-end: var(--pico-spacing);
       background-color: var(--pico-card-background-color);
       border: 1px solid var(--pico-muted-border-color);
       border-radius: var(--pico-border-radius);
       font-variant-numeric: tabular-nums;
     }
     ```
   - **Progressive Disclosure of Secondary Row Actions (Accessible on Keyboard & Touch):**
     ```css
     tr .row-actions {
       opacity: 0.25;
       transition: opacity 120ms ease;
     }
     tr:hover .row-actions,
     tr:focus-within .row-actions,
     tr:has(details[open]) .row-actions {
       opacity: 1;
     }
     @media (hover: none) {
       tr .row-actions { opacity: 1; }
     }
     ```
   - **Navigation, Accounts Strip, Triage Bar & Action/Warning Banners:**
     - `.accounts-strip`: compact wrapped flex strip (`.account-chip`, `.strip-acc-meta`, `.strip-reconcile-drawer`), `.nav-more > ul` dropdown panel styled with `background: var(--pico-card-background-color); border: 1px solid var(--pico-muted-border-color);`, `.triage-bar` + `.triage-pill`, `.banner.warning` (`border-inline-start-color: var(--bt-warn-color)`), `.banner.action` (`border-inline-start-color: var(--pico-primary)`), and `dialog.quick-tx-dialog`.
2. **Smart Form Defaults (`Api.View.Transactions.Forms`, `static/app.js`):**
   - **Primary `Checking` Account First (`Api.View.Transactions.Forms.accountChoices`):**
     - When `selected == Nothing` (create forms), sort active `Checking` accounts ahead of `Savings` / `Cash` / `Tracking` (preserving relative `id` order within each tier) so the user's primary checking account is auto-selected by default. Edit forms (`selected = Just aid`) stay pinned to `aid`.
     - Date inputs continue defaulting to `localToday`.
   - **Client-Side Payee → Last-Used Category Memory (`static/app.js`, Strictly CSP-Safe & Non-Authoritative):**
     - Add `data-payee-memory="true"` attribute and `xData_ "payeeCategoryMemory()"` (or bind via `init()` on `[data-payee-memory="true"]`) on `newSpendingForm`.
     - Implement `Alpine.data('payeeCategoryMemory', () => ({ ... }))`:
       - Storage key `'bt:lastCategoryByPayee'`, wrapped in `try { ... } catch { return {}; }` (graceful fallback when `localStorage` is disabled/full).
       - On form `submit`: save normalized `payee.trim().toLowerCase()` → first active `select[name="lineCategoryId"].value` (skipping blank payees and `data-archived-extra` options), keeping at most 200 entries.
       - On `input[name="spendingPayee"]` `change`/`blur`: if the user has not manually modified `select[name="lineCategoryId"]` on the current form yet (`categoryTouched === false`), look up the normalized payee in `localStorage`; if a matching non-archived `<option value="...">` exists in `lineCategoryId`, pre-select it.
     - Explicitly document in code comments: `localStorage` is **strictly ephemeral UI convenience** (until Track G's persistent SQLite `payee_rules` lands in `0008`); server validation remains sole source of truth.
3. **Tests & Verification:**
   - Assert `/budget` renders `.avail-pill.avail-pos`, `.avail-pill.avail-zero`, `.avail-pill.avail-neg` on `Available` cells and `table.ledger-table` + `.rta-bar` classes.
   - Assert primary `Checking` account appears as the first `<option>` in create forms even if a `Savings` account has a lower `AccountId`.
   - Assert strict CSP compliance across `/budget`, `/transactions`, `/accounts`, `/transactions/quick-add`: zero `style="`, zero `on*=`, zero inline `<script>` tags, zero interpolated `x-data="{..."` literals.
   - Full suite + HLint exit criteria: `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"` and `hlint src/ app/ test/` with 0 hints and 0 warnings.

---

### Track UX Implementation Checklist

- [x] **Step UX-1:** `migrations/0006_ux_ordering_and_reconciled_at.sql`, `Domain.Account.lastReconciledAt`, `Domain.Category.sortOrder` / `ReorderDirection`, `Db.Category` rename/reorder, `reconcileAccountIfMatches` timestamp stamp, and `Db.Account.loadAccountsStripSnapshot`.
- [x] **Step UX-2:** Consolidated `<nav>` + `Tools` disclosure in `Api.Html`, persistent `<aside id="accounts-strip">` with OOB HTMX updates and inline Reconcile drawer, `GET /transactions/quick-add`, global `<dialog id="global-tx-dialog">`, and `n` keyboard shortcut.
- [x] **Step UX-3:** Inline category/group management on `/budget` (`POST /budget/groups*`, `/budget/categories*`), Payday Allocation Inflow CTA banner (`Allocate now →`), `copyAssignmentsFromPreviousMonth` + `setAssignmentsBatchIfActive`, `POST /budget/copy-previous`, `POST /budget/fund-recurring`, and sticky `.rta-bar` calm zero-state.
- [x] **Step UX-4:** Clickable `/budget` Activity links, `/transactions` `?category=`/`?status=` filters + `.triage-bar` (`uncleared`/`overspent`/`Ready to Assign`), pure `planMoveMoney` + atomic `POST /budget/move`, and contextual overspending nudge + inline `Cover` drawer.
- [x] **Step UX-5:** Exact CSS design tokens/pills/sticky headers/progressive row disclosure in `static/app.css`, primary `Checking` default order, and CSP-safe `payeeCategoryMemory` (`localStorage`) in `static/app.js` + full test coverage.
- [x] **Step UX-6 (Architect Gate):** Adversarial audit, `ARCHITECTURE.md` / `DECISIONS.md` / `CHANGELOG.md` / `docs/onboarding/README.md` sync, handoff log, and `main` merge ahead of Track F (`/forecast`).

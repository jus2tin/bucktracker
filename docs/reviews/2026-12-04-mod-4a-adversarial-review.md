# Sub-Wave MOD-4a Adversarial Security & Correctness Audit

- **Date:** 2026-12-04
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `454d984` (`feat(mod-4a): Idiomorph morph swaps, content-hashed static assets & UX bugfixes`) on branch `feat/mod-4a-idiomorph-assets-and-fixes`
- **Resolution Commit:** `201eaaf` (`fix(mod-4a): resolve MOD4A-01..MOD4A-04 adversarial review findings`)
- **Specification:** [`docs/phases/mod-4-frontend-pipeline-and-ux-spec.md`](../phases/mod-4-frontend-pipeline-and-ux-spec.md) §2 (Sub-Wave `MOD-4a`)
- **Verdict:** **PASS — RESOLVED IN `201eaaf`** (cleared for merge to `main`; all `MOD4A-01`..`MOD4A-04` findings verified fixed with `692` passing tests under `-Werror` and `0` HLint hints).

---

## 1. Verified Strengths & Approved Deviations

1. **Content-Hashed `AssetManifest` & Threading (`src/Api/Assets.hs`, `src/Api/Monad.hs`, `app/Main.hs`, `src/Api/Html.hs`):**
   - `AssetManifest` is cleanly opaque (`emptyAssetManifest`, `loadAssetManifest`, `assetUrl`), wraps `listDirectory` and `BS.readFile` in `tryAny`, skips subdirectories, produces deterministic 8-hex SHA-256 `?v=` URLs, and degrades safely to bare paths.
   - Threaded via `HasAssetManifest` on `AppEnv` / `ConnEnv` into `Api.Html.pageShell` and computed once at startup in `app/Main.hs` (verified `AppEnv` field order exact).
2. **`gzip` Compression & `Idiomorph` Vendoring (`src/Api.hs`, `static/idiomorph-ext.min.js`, `bucktracker.cabal`):**
   - `gzip defaultGzipSettings` is nested *inside* `securityMiddleware` (`src/Api.hs:89`), ensuring `Content-Security-Policy`, `X-Content-Type-Options`, `Referrer-Policy`, and `X-Frame-Options` always appear on compressed responses.
   - `static/idiomorph-ext.min.js` (`0.8.0`) is listed in `bucktracker.cabal` `data-files` and `Api.Html.pageShell` loads it in order with `hx-ext="morph"` on `<body>` and `morph:outerHTML` on page-container swaps.
   - **Approved Deviations:** Using `cryptohash-sha256` (`Crypto.Hash.SHA256`, already in `package.yaml` instead of `crypton`) and `Network.Wai.Middleware.Gzip.defaultGzipSettings` (instead of deprecated `def`) honors zero new Cabal deps and `-Werror`; pinned `idiomorph-ext.min.js` (`0.8.0`) uses no `eval` and only hits its `Function(...)` helper for object-syntax morph config strings (never reached by literal `morph:outerHTML`).
3. **CSS Fixes, Dialog & Drawer Scoping, and Test Additions (`static/app.css`, `static/app.js`, `test/Api/*Spec.hs`):**
   - All 4 remaining CSS rules (`.cover-drawer`, `.status-badge` + `.status-{uncleared,cleared,reconciled}`, `.import-row-duplicate`, `.activity-link`) are present and strict-CSP compliant.
   - `Escape` scoping (`static/app.js:452-458`), `openEntryDrawer` `CSS.escape(details.name)` scoping (`static/app.js:382-386`), `#global-tx-dialog` `htmx:afterSwap` open + `closedby="any"` + backdrop close (`static/app.js:404-440`, `src/Api/Html.hs:185`), and `AssetsSpec`/`StaticSpec`/`SecuritySpec` additions are clean.

---

## 2. Adversarial Audit Findings (`MOD4A-01`..`MOD4A-04`)

### `MOD4A-01` [HIGH] `Idiomorph` Preserves Alpine `inlineAssign` Across Morphs, Freezing `displayValue` at Pre-Mutation State

- **Locations:**
  - `static/app.js:98-140` (`inlineAssign`)
  - `src/Api/View/Budget.hs:403-413` (`assignedCell`)
- **Failure Mechanic:**
  1. Under `hx-swap="morph:outerHTML"`, `Idiomorph` patches the existing `<form x-data="inlineAssign()" data-initial-value="...">` element in place instead of replacing it, updating `data-initial-value` and `<span x-text="displayValue">`'s text node without tearing down or re-initializing the Alpine component (`init()` only runs once on initial page load).
  2. Consequently, after **any** mutation on `/budget` (`POST /budget/assign`, `Copy Last Month`, `Fund Recurring`, or `Cover` — e.g. assigning `50.00` where it was `0.00`):
     - `this.displayValue` remains stuck at `"0.00"` in Alpine state (`x-text="displayValue"` overwrites the morphed `<span>` back to `"0.00"` on Alpine's next effect flush, or clicking the cell pre-fills `"0.00"` instead of `"50.00"`).
     - Even worse, attempting to change `"50.00"` back to `"0.00"` hits `this.value.trim() === this.displayValue.trim()` (`"0.00" === "0.00"`), silently skipping `requestSubmit()` so the user cannot reset a morphed cell back to its pre-mutation value without a full page reload.
- **Acceptance Criteria:**
  - [x] Observe `data-initial-value` attribute mutations on `this.$el` inside `inlineAssign` (`static/app.js:98-140`) via `MutationObserver` (created in `init()`, disconnected in `destroy()`), syncing `this.displayValue = this.$el.dataset.initialValue` (and `this.value = this.displayValue` whenever `!this.editing`).
  - [x] Verify that after `POST /budget/assign`, `Copy Last Month`, `Fund Recurring`, or `Cover` morphs `#budget-content`, the cell displays the updated euro figure, pre-fills the updated figure on next click, and allows reverting back to the old figure.
- **Status:** Resolved (`201eaaf`).

---

### `MOD4A-02` [HIGH] `Idiomorph` Preserves Alpine `reconcileCalc` Across OOB Strip Morphs, Leaving `clearedCents` Stale

- **Locations:**
  - `static/app.js:239-260` (`reconcileCalc`)
  - `src/Api/View/Common.hs:198, 274` (`accountsStripAsideWithBanner`, `reconcileForm`)
- **Failure Mechanic:**
  1. `reconcileCalc.init()` (`static/app.js:244`) caches `this.clearedCents = Number.parseInt(this.$el.dataset.clearedCents, 10) || 0;` once on initial mount.
  2. When `#accounts-strip` updates via `hx-swap-oob="morph:outerHTML"` (e.g., clearing/unclearing a transaction on `/transactions`, adding/editing a transaction, or reconciling an account on `/accounts`), `Idiomorph` updates `data-cleared-cents` on the existing `<form x-data="reconcileCalc()">` element without re-running `init()`.
  3. Typing a statement balance in the inline reconcile drawer computes `Cleared - Statement = Difference` against the stale pre-morph `clearedCents` instead of the current `data-cleared-cents`.
- **Acceptance Criteria:**
  - [x] Read `const clearedCents = Number.parseInt(this.$el.dataset.clearedCents, 10) || 0;` directly inside `recalc()` in `static/app.js` instead of caching `this.clearedCents` once in `init()`.
- **Status:** Resolved (`201eaaf`).

---

### `MOD4A-03` [LOW] `staticCacheMiddleware` Emits `immutable` Cache Header on `404` Responses With `?v=`

- **Locations:**
  - `src/Api/Middleware.hs:387-395` (`staticCacheMiddleware`)
  - `test/Api/StaticSpec.hs:39-53`
- **Finding:**
  `staticCacheMiddleware` inspects only `queryString req` and adds `Cache-Control: public, max-age=31536000, immutable` unconditionally, even if the underlying static app returned `404` (e.g. `/static/missing.js?v=deadbeef`). Cache-immutable headers should only apply to successful (`2xx`) responses (`statusIsSuccessful (responseStatus resp)`), falling back to `no-cache` on non-`2xx` responses.
- **Acceptance Criteria:**
  - [x] Gate `immutable` in `src/Api/Middleware.hs:387-395` on `hasVersionQuery && statusIsSuccessful (responseStatus resp)` (`no-cache` otherwise).
  - [x] Add a `404` `/static/does-not-exist.js?v=deadbeef` assertion in `test/Api/StaticSpec.hs` verifying `Cache-Control: no-cache` (never `immutable`).
- **Status:** Resolved (`201eaaf`).

---

### `MOD4A-04` [LOW] `moveRow` Comment Typo in `static/app.js`

- **Location:** `static/app.js:150`
- **Finding:** `moveRow`'s comment reads `"dispatched by the Enter-key's own keydown.enter.prevent"` whereas `src/Api/View/Budget.hs:427-428` dispatches `moveRow` from `keydown.arrow-down.prevent` and `keydown.arrow-up.prevent` (while `keydown.enter.prevent` dispatches `submitEdit()`).
- **Acceptance Criteria:**
  - [x] Update the comment at `static/app.js:150` to reference `keydown.arrow-down.prevent` / `keydown.arrow-up.prevent`.
- **Status:** Resolved (`201eaaf`).

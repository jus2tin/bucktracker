# Engineering Specification — Wave `MOD-4` Frontend Pipeline, `Idiomorph`, Native Popovers & `⌘K` Command Palette

- **Date:** 2026-12-04
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Baseline:** `main` at `c092cee` (`681` passing tests, `0` warnings under `-Werror`, `0` HLint hints)
- **Parent Spec:** [`codebase-modernization-spec.md`](codebase-modernization-spec.md) §5 (`Wave MOD-4`)

> **Execution Structure:** Split Wave `MOD-4` into two clean, separately audited sub-waves:
> - **`MOD-4a`** (`feat/mod-4a-idiomorph-assets-and-fixes`): Zero new Cabal or Node dependencies — live JS/CSS bug fixes, vendored `Idiomorph` DOM morphing, `AssetManifest` content-hashed static URLs + `immutable` caching, and `gzip` compression.
> - **`MOD-4b`** (`feat/mod-4b-frontend-pipeline-popovers-cmdk`): `esbuild` + `lightningcss` TypeScript/CSS pipeline, native HTML `popover="auto"` action menus, and global `⌘K` / `Ctrl+K` command palette.

---

## 1. Delta from Parent Spec §5 (Already Shipped in Step UX-5)

Several CSS items listed in [`codebase-modernization-spec.md`](codebase-modernization-spec.md) §5.1 already landed in `static/app.css` during Track UX Step UX-5. **Do not duplicate or overwrite these:**

- `.banner.warning` (`static/app.css:69`)
- Sticky `.rta-bar` (`static/app.css:116-136`)
- `.triage-bar` and `.triage-pill` (`static/app.css:162+`)
- `.avail-pill`, `.avail-pos`, `.avail-zero`, `.avail-neg` (`static/app.css:269+`)
- `table.ledger-table` row padding and sticky `thead th` (`static/app.css:299-305`)

Only the **4 remaining missing CSS rules** (§2.1) need to be added in `MOD-4a`.

---

## 2. Sub-Wave `MOD-4a` — Live JS/CSS Fixes, `Idiomorph`, `AssetManifest` & `gzip`

### 2.1 Remaining 4 Missing CSS Rules (`static/app.css`)

Add styling for the 4 existing HTML classes/elements that currently have no dedicated rules in `static/app.css`:

1. **`.cover-drawer`** (`Api.View.Nudge.coverDrawer`): compact disclosure styling inside budget/nudge cells so summary/form layout stays tight and does not inflate numeric columns (until converted to native `popover="auto"` in `MOD-4b`).
2. **`.status-badge` & `.status-uncleared` / `.status-cleared` / `.status-reconciled`** (`Api.View.Transactions.statusBadge`): inline pill/badge treatment matching `.badge-status` tokens (`Pico CSS` / `color-mix(in oklab, ...)`), visually distinguishing uncleared, cleared, and reconciled transactions without color alone.
3. **`.import-row-duplicate`** (`Api.View.Import.previewTable`): `opacity: 0.58;` so already-imported duplicate rows visually recede below actionable rows.
4. **`.activity-link`** (`Api.View.Budget`): subtle underline-on-hover / tabular numeric styling for clickable non-zero Activity deep-links to `/transactions?category=...&month=...`.

### 2.2 Fix All 4 `static/app.js` Interaction Bugs

1. **Scoped `Escape` Listener (`static/app.js:394-398`):**
   - Replace `document.querySelectorAll('details[open]')` with:
     ```js
     document.querySelectorAll(
       'details.entry-drawer[open], details.edit-toggle[open], details.rename-toggle[open], details.cover-drawer[open], details.strip-reconcile-drawer[open], details.nav-more[open]'
     )
     ```
   - Never collapse `/reports` `<details open>` spending breakdown sections on `Escape`.
2. **`inlineAssign` Fixes & Spreadsheet Keyboard Progression (`static/app.js:98-136`, `src/Api/View/Budget.hs:421-424`):**
   - In `src/Api/View/Budget.hs:421-424`:
     - Change `xOn_ "keydown.enter" "submitEdit()"` to `xOn_ "keydown.enter.prevent" "submitEdit()"`, preventing implicit form double-submit.
     - Replace `xOn_ "change" "submitEdit()"` with `xOn_ "blur" "handleBlur()"` plus `xOn_ "keydown.arrow-down.prevent" "moveRow(1)"` and `xOn_ "keydown.arrow-up.prevent" "moveRow(-1)"` (or handle `ArrowDown`/`ArrowUp` cleanly inside an Alpine method on `inlineAssign`).
   - In `static/app.js` (`inlineAssign`):
     - In `submitEdit()`: if `!this.editing` return; set `this.editing = false`; if `this.value.trim() === this.displayValue.trim()` **skip** `this.$refs.form.requestSubmit()` (0 POSTs when unchanged).
     - Add `handleBlur()`: calls `this.submitEdit()` (so blurring an unchanged cell cleanly cancels without a network round trip, and blurring an edited cell saves once).
     - Support `ArrowDown` / `ArrowUp` (and optional `Enter` focus advance when unchanged or post-swap) across `.inline-assign-input` cells in `#budget-content` so keyboard users can step row-to-row smoothly.
3. **Scoped `openEntryDrawer` (`static/app.js:345-352`):**
   - Query `details.entry-drawer[open]` scoped by `[name="${CSS.escape(details.name)}"]` whenever `details.name` is non-empty, avoiding cross-group interference if multiple drawer groups coexist (e.g. main toolbar vs. quick-add modal).
4. **`#global-tx-dialog` Race-Free Open & Light-Dismiss (`static/app.js:362-387`, `src/Api/Html.hs:170-179`):**
   - Remove immediate `dialog.showModal()` from the `#global-add-tx-btn` click handler (`static/app.js:368`); instead call `if (!dialog.open) dialog.showModal()` inside the `#global-tx-body` `htmx:afterSwap` listener right before focusing the first field, eliminating empty/stale dialog flash.
   - Add `closedby="any"` (`makeAttribute "closedby" "any"`) on `globalTxDialog` in `src/Api/Html.hs:172`, plus a fallback backdrop click listener on `#global-tx-dialog` (`if (event.target === dialog) dialog.close()`) for browsers without `closedby` support.

### 2.3 HTMX `Idiomorph` DOM Morphing

1. **Vendor `static/idiomorph-ext.min.js`:**
   - Download/vendor the official pinned `idiomorph` HTMX extension (`idiomorph-ext.min.js`, strict-CSP safe — zero `eval` / `Function` / inline `<style>`).
   - Load it in `Api.Html.pageShell` (`src/Api/Html.hs:78+`) right after `htmx.min.js`:
     ```haskell
     script_ [defer_ "", src_ (assetUrl manifest "/static/idiomorph-ext.min.js")] ("" :: Text)
     ```
2. **Enable Morph Extension & Update Page Container Swaps:**
   - Add `makeAttribute "hx-ext" "morph"` on `body_` in `Api.Html.pageShell`.
   - Switch `hxPostForm_` (`src/Api/Html.hs:237-239`) and explicit page-container `hxSwap_ "outerHTML"` attributes (`#budget-content`, `#transactions-content`, `#accounts-content`, `#categories-content`, plus `#accounts-strip` OOB where appropriate) to `morph:outerHTML`.
   - Keep `static/app.js` `htmx:afterSwap` / `quick-add` dialog behavior verified under morph swaps, and update any test assertions in `test/Api/*Spec.hs` that match literal `hx-swap="outerHTML"` if affected.

### 2.4 Content-Hashed `AssetManifest`, Immutable Static Caching & `gzip` Compression

1. **New Module `src/Api/Assets.hs`:**
   - Define an opaque `AssetManifest` (wrapping `Map Text Text` mapping logical path e.g. `"/static/app.css"` -> `"/static/app.css?v=a1b2c3d4"`).
   - Export:
     - `AssetManifest`
     - `emptyAssetManifest :: AssetManifest`
     - `loadAssetManifest :: FilePath -> IO AssetManifest` — hashes every regular file in `staticDir` using `Crypto.Hash.hashWith SHA256` (`crypton`) + `Data.ByteString.Base16.encode` (`base16-bytestring`, both already in `package.yaml`), taking the first 8 lowercase hex characters (`?v=<8hex>`). Missing files or non-regular entries are safely skipped (falling back to bare path).
     - `assetUrl :: AssetManifest -> Text -> Text` — looks up logical path (e.g. `"/static/app.css"`), returning the `?v=<8hex>` URL or the bare path unchanged when absent.
2. **Thread `AssetManifest` Through `AppEnv` / `ConnEnv` (`src/Api/Monad.hs`, `app/Main.hs`, `src/Api/Html.hs`, `test/Api/Setup.hs`):**
   - Add `appAssetManifest :: AssetManifest` to `AppEnv` and `connAssetManifest :: AssetManifest` to `ConnEnv`, plus `class HasAssetManifest env` and `askAssetManifest` in `src/Api/Monad.hs`.
   - In `app/Main.hs` (`runServer`), call `manifest <- loadAssetManifest staticDir` once at startup and pass it into `AppEnv`.
   - Update `Api.Html.pageShell` (and callers via `AppM` / `ConnM` / `page` / `pageWithStrip` / `pageOrFragment` / `pageOrFragmentWithStrip`) to emit `assetUrl manifest "/static/..."` for every `<link rel="stylesheet">` and `<script defer src="...">`.
   - In `test/Api/Setup.hs`, initialize `appAssetManifest = emptyAssetManifest` (or `loadAssetManifest`) so existing API specs stay fast and deterministic.
3. **Immutable Cache Headers (`src/Api/Middleware.hs`, `src/Api.hs`):**
   - Replace `staticNoCacheMiddleware` with `staticCacheMiddleware`:
     - Inspect `Network.Wai.queryString req`: if `"v"` is present with a non-empty `Just bs` (`not (BS.null bs)`), prepend `("Cache-Control", "public, max-age=31536000, immutable")`.
     - Otherwise (bare `/static/app.js` without `?v=`), prepend `("Cache-Control", "no-cache")`.
4. **Response Compression (`src/Api.hs`):**
   - Wrap the application with `Network.Wai.Middleware.Gzip.gzip def` (`wai-extra`, already in `package.yaml`).
   - **Security Header Ordering Invariant:** Place `gzip def` *inside* `securityHeadersMiddleware` (or verify `securityHeadersMiddleware` wraps `gzip def`), so `Content-Security-Policy`, `X-Content-Type-Options`, `Referrer-Policy`, and `X-Frame-Options` are always present on compressed responses (`SecuritySpec` must pass unchanged).

### 2.5 `MOD-4a` Acceptance Criteria

- [ ] `static/app.css` includes `.cover-drawer`, `.status-badge` (`.status-{uncleared,cleared,reconciled}`), `.import-row-duplicate`, and `.activity-link`.
- [ ] All 4 `static/app.js` interaction bugs fixed (`Escape` scoping, `inlineAssign` `.prevent` + no-op skip + `handleBlur` + `ArrowUp`/`ArrowDown`, `openEntryDrawer` name-scoping, `#global-tx-dialog` `htmx:afterSwap` open + `closedby="any"` + backdrop close).
- [ ] `static/idiomorph-ext.min.js` vendored; `<body hx-ext="morph">` and `morph:outerHTML` wired on page containers.
- [ ] `src/Api/Assets.hs` computes 8-hex SHA-256 `?v=` URLs once at boot; `staticCacheMiddleware` emits `immutable` for `?v=` and `no-cache` without; `gzip def` active with all security headers preserved.
- [ ] New tests cover `loadAssetManifest`/`assetUrl`, `staticCacheMiddleware` (`?v=` vs. bare), `gzip` + security headers, and strict CSP across rendered pages (`stack test --fast --ghc-options="-Werror"` and `hlint src/ app/ test/` pass with `0` warnings / `0` hints).

---

## 3. Sub-Wave `MOD-4b` — `esbuild` + `lightningcss` Pipeline, Native `popover`s & `⌘K` Command Palette

### 3.1 TypeScript + Modular CSS Build Pipeline (`frontend/` → `static/app.min.{js,css}`)

1. **Project Manifest (`package.json`, `tsconfig.json`):**
   - Add `package.json` at repo root with `"private": true`, `devDependencies`: `"typescript"`, `"esbuild"`, `"lightningcss-cli"` (or `esbuild` CSS minification if `lightningcss-cli` is skipped, though `lightningcss-cli` is preferred per parent spec), and scripts:
     - `"typecheck": "tsc --noEmit"`
     - `"build:js": "esbuild frontend/ts/main.ts --bundle --minify --format=iife --target=es2022 --outfile=static/app.min.js"`
     - `"build:css": "lightningcss --bundle --minify --targets '>= 0.5%' frontend/css/main.css -o static/app.min.css"`
     - `"build": "npm run typecheck && npm run build:js && npm run build:css && node frontend/stamp.mjs"` (`esbuild` strips types without type-checking, so `"build"` must gate on `tsc --noEmit` before emitting or stamping `static/frontend.sha256` per item 4 below)
   - Add `tsconfig.json` with `"strict": true`, `"noImplicitAny": true`, `"noEmit": true`, `"target": "ES2022"`, `"moduleResolution": "Bundler"`.
2. **Modular Sources (`frontend/ts/*`, `frontend/css/*`):**
   - Split `static/app.js` cleanly into typed modules under `frontend/ts/`:
     - `money.ts` (`parseEuroCents`, `formatEuroCents`)
     - `inline-assign.ts` (`inlineAssign` Alpine factory + row progression)
     - `split-editor.ts` (`splitEditor` Alpine factory)
     - `reconcile.ts` (`reconcileCalc` Alpine factory)
     - `payee-memory.ts` (`payeeCategoryMemory` Alpine factory)
     - `import-preview.ts` (`importPreview` Alpine factory)
     - `shortcuts.ts` (scoped `Escape`, `n`/`i`/`t` drawer shortcuts, `#global-tx-dialog` handlers)
     - `command-palette.ts` (`⌘K` / `Ctrl+K` palette controller — §3.3)
     - `main.ts` (imports + `htmx:configRequest` CSRF header listener + `alpine:init` registrations)
   - Split `static/app.css` cleanly into modular partials under `frontend/css/`:
     - `tokens.css`, `layout.css`, `budget.css`, `transactions.css`, `charts.css`, `themes.css`, `main.css` (`@import` entry point).
3. **Zero-Friction Haskell Build & Commit Policy (`codebase-modernization-spec.md` §7.1):**
   - Commit compiled `static/app.min.js` and `static/app.min.css` directly into git!
   - Update `Api.Html.pageShell` to load `/static/app.min.css` and `/static/app.min.js` (keeping `static/app.css` and `static/app.js` removed or retained cleanly with `AssetManifest` picking `app.min.{css,js}` — do not serve duplicate unminified files).
   - `stack build`, `stack test`, and `.github/workflows/ci.yml` Haskell jobs must continue to work with **zero** Node dependency at runtime or test time.
   - Add an optional `frontend-check` job in `.github/workflows/ci.yml` (Carbon syncs or reviews) if desired, or verify `npm run typecheck && npm run build` locally before commit.
4. **Node-Free `stack test` Bundle Staleness Gate (`static/frontend.sha256`):**
   - `npm run build` (via `frontend/stamp.mjs`) computes a canonical SHA-256 digest and writes the lowercase hex string (plus trailing `\n`) to `static/frontend.sha256` (committed alongside `static/app.min.js` and `static/app.min.css`).
   - **Canonical Hash Input:** Collect `package.json`, `package-lock.json` (if present), and all files under `frontend/ts/**/*.ts` and `frontend/css/**/*.css` (plus `frontend/stamp.mjs` if included in the script). Normalize every relative path to **POSIX forward slashes (`/`)** regardless of OS, sort paths lexicographically (ASCII byte order), normalize `\r\n` → `\n` on text contents, and feed each entry into SHA-256 with unambiguous length framing:
     ```
     posixPath <> "\0" <> decimalByteLength <> "\0" <> normalizedBytes <> "\0"
     ```
     Including `package.json` and `package-lock.json` ensures `esbuild`/`lightningcss` upgrades or build-flag edits automatically invalidate the stamp too.
   - **Pure Haskell Verification (`test/Api/AssetsSpec.hs`):** Add an Hspec check (using `cryptohash-sha256` + `base16-bytestring`, zero Node required) that recomputes the exact same canonical SHA-256 and asserts equality with `static/frontend.sha256` (and checks that `static/app.min.js` / `static/app.min.css` exist and are non-empty). Any stale edit to `frontend/` or `package*.json` without `npm run build` fails `stack test` immediately with a clear `"Frontend bundle is stale — run npm run build"` failure message.
5. **Strict CSP Invariant:**
   - Compiled `static/app.min.js` and `static/app.min.css` must contain **zero** `eval`, `new Function`, inline `<style>`, or inline `style=` manipulation (`script-src 'self'; style-src 'self'`).

### 3.2 Native HTML `popover="auto"` Action Disclosures

Convert in-cell table/strip disclosures from `<details>` to native HTML `popover="auto"` so opening an action panel never shifts column widths and light-dismiss / `Escape` work natively without JS:

1. **`.cover-drawer`** (`src/Api/View/Nudge.hs`):
   - Replace `<details class="cover-drawer"><summary>Cover</summary>...</details>` with:
     - `<button type="button" class="secondary outline btn-sm" popovertarget="cover-cat-<id>">Cover</button>`
     - `<div id="cover-cat-<id>" popover="auto" class="cover-popover">...</div>`
2. **`.rename-toggle`** (`src/Api/View/Budget.hs` — group & category rename):
   - Replace `<details class="rename-toggle"><summary>Rename</summary>...</details>` with `<button type="button" ... popovertarget="rename-group-<id>">` / `popovertarget="rename-cat-<id>"` + `<div id="..." popover="auto" class="rename-popover">...</div>`.
3. **`.strip-reconcile-drawer`** (`src/Api/View/Common.hs` — Accounts Strip inline reconcile):
   - Replace `<details class="strip-reconcile-drawer"><summary>Reconcile</summary>...</details>` with `<button type="button" ... popovertarget="strip-reconcile-<id>">` + `<div id="strip-reconcile-<id>" popover="auto" class="strip-reconcile-popover">...</div>`.
4. Update CSS in `frontend/css/` (`[popover]` reset/positioning/surface styling) and `Escape` selector list in `frontend/ts/shortcuts.ts` (native `popover="auto"` handles `Escape` itself). Update any `<details class="...` assertions in `test/Api/*Spec.hs`.

### 3.3 Global `⌘K` / `Ctrl+K` Command Palette

1. **HTML Shell (`src/Api/Html.hs`):**
   - Render a subtle nav trigger button (e.g. `<button type="button" id="cmd-palette-btn" class="secondary outline btn-sm" aria-label="Command palette">Search <kbd>⌘K</kbd></button>`) and `<dialog id="cmd-palette" class="cmd-palette" closedby="any" aria-labelledby="cmd-palette-title">` in `pageShell`:
     - `<article>` containing `<header>` with search `<input type="search" id="cmd-palette-input" placeholder="Jump to page, account, or action..." autocomplete="off">` + `<ul id="cmd-palette-results" role="listbox"></ul>`.
2. **TypeScript Controller (`frontend/ts/command-palette.ts`):**
   - Bind `Cmd+K` / `Ctrl+K` (global `keydown`, `event.preventDefault()`) and `#cmd-palette-btn` click to open `#cmd-palette` (`showModal()`), clear & focus `#cmd-palette-input`.
   - Build an in-memory index from:
     - **Routes:** `Budget` (`/budget`), `Transactions` (`/transactions`), `Reports` (`/reports`), `Recurring` (`/recurring`), `Import` (`/import`), `Accounts & Backups` (`/accounts`).
     - **Accounts:** read `[data-account-name]` / links from `#accounts-strip` on the current page (links straight to `/transactions?account=<id>`).
     - **Quick Actions:** `New Expense`, `New Inflow`, `New Transfer` (triggers `#global-add-tx-btn` or `/transactions` entry drawer), plus `Copy Last Month` / `Fund Recurring` when their buttons/forms exist in the DOM.
   - Render filtered results safely using `document.createElement` + `textContent` (**never** `innerHTML`), supporting `ArrowDown` / `ArrowUp` active highlight, `Enter` to activate, and `Escape` / backdrop click to close.

### 3.4 `MOD-4b` Acceptance Criteria

- [ ] `npm run typecheck` (`tsc --noEmit`) and `npm run build` succeed cleanly; `static/app.min.js`, `static/app.min.css`, and `static/frontend.sha256` are committed and served via `AssetManifest`.
- [ ] Pure Haskell staleness check in `test/Api/AssetsSpec.hs` verifies `static/frontend.sha256` matches the canonical SHA-256 of `package.json`, `package-lock.json`, and `frontend/{ts,css}/**` (POSIX `/` paths, `\r\n` → `\n`, length-framed with `\0`).
- [ ] `.cover-drawer`, `.rename-toggle`, and `.strip-reconcile-drawer` use native `popover="auto"` with unique deterministic IDs.
- [ ] `#cmd-palette` (`⌘K` / `Ctrl+K`) opens, filters routes/accounts/actions using safe DOM construction (`textContent`), and navigates/executes cleanly via keyboard.
- [ ] `stack test --fast --ghc-options="-Werror"` and `hlint src/ app/ test/` pass with `0` warnings / `0` hints (including strict-CSP checks across all routes).

### 3.5 Spec-First Concrete Assertions & Mutation Spot-Check (`MOD-4b`)

Claude must implement tests covering these exact concrete positive and negative assertions (rather than superficial `200`/`isRight` checks) and follow the Red-Green + mutation spot-check protocol in `CLAUDE.md`:

1. **Canonical Frontend Hash & Staleness Gate (`test/Api/AssetsSpec.hs`):**
   - *Positive:* Recomputing the canonical SHA-256 (`posixPath <> "\0" <> decimalByteLength <> "\0" <> lfNormalizedBytes <> "\0"`) over `package.json`, `package-lock.json`, and `frontend/{ts,css}/**` matches `static/frontend.sha256`, and both `static/app.min.js` and `static/app.min.css` exist and are non-empty.
   - *Negative / Cross-OS Normalization:* Pure unit assertions verify (a) Windows `\` paths normalize identically to POSIX `/`, (b) `\r\n` hashes identically to `\n`, and (c) `\0` length-framing prevents boundary collisions (e.g. `("a", "bc")` vs. `("ab", "c")`).
   - *Negative / Stale Stamp:* Running the staleness verifier against a temporary directory whose source file changed after stamping fails with a `Left` containing `"run npm run build"`.
2. **Native `popover="auto"` Disclosures (`test/Api/BudgetSpec.hs`, `test/Api/TransactionsSpec.hs`, `test/Api/AccountsSpec.hs`):**
   - *Positive:* `/budget` renders `popovertarget="rename-group-<id>"` + `id="rename-group-<id>" popover="auto"`, `popovertarget="rename-cat-<id>"` + `id="rename-cat-<id>" popover="auto"`, and `popovertarget="strip-reconcile-<id>"` + `id="strip-reconcile-<id>" popover="auto"`; overspent nudges render `popovertarget="cover-cat-<id>"` + `id="cover-cat-<id>" popover="auto"`.
   - *Negative:* Legacy `<details class="cover-drawer"`, `<details class="rename-toggle"`, and `<details class="strip-reconcile-drawer"` no longer appear on `/budget`, `/transactions`, or `#accounts-strip`.
3. **Global `⌘K` Command Palette & Strict CSP (`test/Api/SecuritySpec.hs`, `test/Api/StaticSpec.hs`):**
   - *Positive:* Full-page `GET /budget` contains `id="cmd-palette"`, `closedby="any"`, `id="cmd-palette-input"`, `id="cmd-palette-results"`, `id="cmd-palette-btn"`, and `<script>` / `<link>` tags pointing to `/static/app.min.js` and `/static/app.min.css`.
   - *Negative:* HTMX fragment responses (`HX-Request: true` on `/budget` or `/transactions`) do **not** contain a second `id="cmd-palette"` or `<nav>`; `static/app.min.js` contains zero `eval(` / `new Function` / `innerHTML`; and all routes still pass `assertCspClean`.
4. **Required Post-Implementation Mutation Spot-Check:**
   - Before declaring `MOD-4b` complete, temporarily append a comment to a `frontend/ts/*.ts` file without running `npm run build`, run `stack test` to confirm the `static/frontend.sha256` staleness test fails loudly, revert the temporary edit, and include the check in your status update.

---

## 4. Branching & Review Gate

1. Implement **`MOD-4a`** on `feat/mod-4a-idiomorph-assets-and-fixes` → Carbon adversarial audit + merge to `main`.
2. Implement **`MOD-4b`** on `feat/mod-4b-frontend-pipeline-popovers-cmdk` → Carbon adversarial audit + merge to `main`.

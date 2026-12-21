# Post-Wave-5 Desktop UX & Toolbar Polish Spec (`UX-P1` & `UX-P2`)

- **Author:** Carbon (Architect)
- **Date:** 2026-12-18
- **Status:** Complete (`UX-P1` merged `3c9b832`, `UX-P2` merged `8b7f0d2`; `1,829` passing tests, `0` HLint hints)
- **Zero New Dependencies:** Uses existing `lucid` (`HtmlT`), `mtl` (`Reader`, `asks`, `runReader`), and the existing `frontend/` `lightningcss` build (`npm run build`). Zero new JavaScript.

---

## Design Goal

Preserve Bucktracker's calm, minimal, fast semantic-HTML Pico CSS aesthetic while eliminating full-width mobile-style vertical stacking on desktop screens, tightening the view-layer signature ergonomics (`RenderCtx`), and preventing empty-state dead-ends when creating transactions on a fresh ledger.

---

## PR 1 (`UX-P1`) — Lean `HtmlT (Reader RenderCtx) ()` View Seam

- **Branch:** `refactor/ux-p1-render-ctx-view-seam`
- **Scope:** Pure structural refactor — **zero visual or HTML output changes**.
- **Exact Types (`src/Api/View/Common.hs`):**
  ```haskell
  -- | Ambient per-request rendering context (zero drift: locale is always
  -- read via 'renderLocale', never stored as a separate duplicate field).
  data RenderCtx = RenderCtx
    { csrf     :: CsrfToken
    , manifest :: AssetManifest
    , settings :: UserSettings
    }

  type View = HtmlT (Reader RenderCtx) ()

  runView :: RenderCtx -> View -> Html ()
  runView ctx v = runReader (renderTextT ... ) -- i.e. commuteHtmlT / hoist:
  -- Specifically, using Lucid.Base.commuteHtmlT or:
  --   runView :: RenderCtx -> View -> Html ()
  --   runView ctx = runReader . commuteHtmlT
  -- (or `hoistHtmlT` / `generalize` — whichever Lucid 2.11 exports cleanly without extra deps;
  --  if Lucid's `commuteHtmlT` returns `m (Html a)`, then `runView ctx v = runReader (commuteHtmlT v) ctx`!)

  renderLocale :: Reader RenderCtx NumberLocale
  -- or helper inside View:
  askCsrf     :: HtmlT (Reader RenderCtx) CsrfToken
  askSettings :: HtmlT (Reader RenderCtx) UserSettings
  askLocale   :: HtmlT (Reader RenderCtx) NumberLocale
  askManifest :: HtmlT (Reader RenderCtx) AssetManifest
  ```
- **What Moves to `View` vs. What Stays Pure `Html ()`:**
  - **Move to `View` (or accept `RenderCtx` cleanly at the page/shell seam):**
    - `Api.View.Common`: `pageWithStrip`, `pageOrFragmentWithStrip`, `accountsStripAside`, `accountsStripAsideWithBanner`, `reconcileForm`, `archiveToggleButton` (reads `csrf` / `manifest` / `settings` / `locale` from `RenderCtx` instead of threading 3–4 positional arguments through every handler and sub-component).
    - `Api.View.Nudge.renderPostWriteNudge` (reads `csrf` and `locale` from `RenderCtx`).
    - Page-level `Api.View.*` entrypoints where `csrf`, `locale`, or `settings` were previously threaded into every helper (`TransactionsPageView`, `SettingsPageView`, `ReportsPageView`, `ForecastPageView`, `Accounts`, `Budget`, `Categories`, `Recurring`, `Import`, `Export`), constructing `RenderCtx` once per handler from `AppEnv` + `UserSettings` and running `runView ctx` at the handler/response boundary (`PageResponse` still renders `Html ()`).
  - **Keep pure `Html ()` / plain functions:**
    - Leaf formatters and context-free widgets (`Domain.Settings.formatMoney`, `monthNav`, `monthNavWithSuffix`, `kpiCard`, `tableWrapper`, `Api.Svg.*`). Lift them into `View` via `Lucid.Base.relaxHtmlT` where needed (zero boilerplate).
- **Spec-First Concrete Assertions & Acceptance Criteria (`UX-P1`):**
  - [ ] `RenderCtx` has **exact** fields `{ csrf :: CsrfToken, manifest :: AssetManifest, settings :: UserSettings }` (no duplicate `locale` field).
  - [ ] Add a focused unit test (`test/Api/View/CommonSpec.hs` or in an existing view spec) verifying `runView` renders `askLocale`-formatted amounts using `settings.numberLocale` (`en-US` vs. `nl-NL`) and embeds `csrf` in `csrfForm_` without passing either as explicit arguments.
  - [ ] Full existing test suite (`1,817+` examples) passes unchanged with `stack test --fast --ghc-options="-Werror"` and `hlint src/ app/ test/` (`0` hints), proving zero HTML/behavior regressions.

---

## PR 2 (`UX-P2`) — Desktop UX, Segmented Pills, Compact Toolbars & Empty-Account Guard

- **Branch:** `feat/ux-p2-desktop-ux-and-toolbar-polish`
- **Depends On:** `UX-P1` merged to `main`.

### 1. Compact 1-Row `/transactions` Filter Toolbar (`src/Api/View/Transactions.hs`, `frontend/css/transactions.css`)
- **Primary row (`.filter-toolbar-primary`):** Arrange `[ Search payee ] [ All accounts ▾ ] [ All categories ▾ ] [ Any status ▾ ] [ Search ]` on one horizontal flex/grid row on desktop (`>= 640px`), wrapping cleanly on mobile.
- **Secondary row (`<details class="filter-more">`):** Tuck `From`, `To`, `Min €`, `Max €` inside `<details class="filter-more">` with `<summary>More filters</summary>` inside the same `<form method="get" action="/transactions">`.
  - **Auto-open rule:** Render the `open` attribute on `<details class="filter-more">` whenever any secondary facet (`filters.dateFrom`, `filters.dateTo`, `filters.minCents`, `filters.maxCents`) is `Just _`, so users always see active date/amount filters without an extra click.
  - Preserve every existing `name="..."` (`q`, `account`, `category`, `status`, `from`, `to`, `min`, `max`) and zero hidden `month` field (`TG1-01`).
- **Spacing:** Add clean vertical separation (`margin-block-end: var(--pico-spacing)`) between `.filter-toolbar` and `.entry-toolbar`.

### 2. Empty-Account & Empty-Category Guard on Transaction Creation (`src/Api/View/Transactions.hs`, `src/Api/View/Transactions/Forms.hs`)
- **Zero active accounts (`null activeAccounts`):**
  - On `/transactions` (replacing `.entry-toolbar`'s 3 drawers) AND in `quickAddPanel` (`GET /transactions/quick-add`), do **not** render unsubmittable forms with empty `<select name="accountId">`.
  - Render a clear inline callout (`<div class="onboarding-banner" data-empty-guard="no-accounts">`) stating that at least one active account is needed before recording transactions, with a button/link `<a href="/accounts" role="button" class="outline btn-sm">Create an account</a>`.
- **Spending form guard (when active accounts exist, e.g. only `Tracking` accounts or zero active categories):**
  - Inside `newSpendingForm`, if there are zero active **on-budget** accounts (`null onBudgetAccounts`), render an inline callout (`data-empty-guard="no-on-budget-accounts"`) linking to `/accounts`.
  - Otherwise, if there are zero active categories (`null activeCategories`), render an inline callout (`data-empty-guard="no-categories"`) linking to `/categories`.
- **Transfer form guard:** If fewer than 2 active accounts exist (`length activeAccounts < 2`), render an inline callout (`data-empty-guard="need-two-accounts"`) inside the Transfer drawer explaining that transfers require at least two active accounts (linking to `/accounts`), rather than rendering two identical 1-option `<select>`s that always fail with `TransferRequiresDistinctAccounts`.

### 3. `/settings` Segmented Radio Pills & Desktop Form Ergonomics (`src/Api/View/Settings.hs`, `frontend/css/layout.css`, `frontend/css/themes.css`)
- **Segmented radio pills on `/settings`:** Replace `selectField` and `surplusPolicyFields`'s `<select>` with a pure-HTML/CSS `segmentedRadioField` rendering `<div class="segmented-pills" role="radiogroup">` containing `<label class="segmented-pill"><input type="radio" name="..." value="..." [checked]><span>...</span></label>` for all 7 small-enum controls:
  - `theme` (`System`, `Light`, `Dark`)
  - `accent` (`Slate`, `Emerald`, `Indigo`, `Amber`, `Contrast`) — each pill includes `<span class="accent-swatch" data-swatch="<value>" aria-hidden="true"></span>` styled via CSS tokens so the user previews each palette color before clicking Save.
  - `density` (`Comfortable`, `Compact`)
  - `locale` (`en-US (1,234.56)`, `nl-NL (1.234,56)`)
  - `landing` (`Budget`, `Transactions`, `Reports`, `Forecast`)
  - `overspendPolicy` (`Strict RTA reset`, `Carry category debt`)
  - `surplusPolicy` (`Keep in category`, `Sweep to RTA`, `Cap carry at amount`)
  - **Crucial invariant:** Every `<input type="radio">` keeps the **exact** existing `name="..."` and `value="..."` strings expected by `Api.Settings.SettingsForm` (`theme`, `accent`, `density`, `locale`, `landing`, `overspendPolicy`, `surplusPolicy`), and uses `checked_ ""` on the currently persisted value. Zero JavaScript required.
- **Desktop form ergonomics across pages (`/settings`, `/accounts`, `/categories`, `/recurring`, `/forecast`, `/import`):**
  - Wrap major settings/create forms in clean `.form-card` / `.form-section` containers with a comfortable desktop max-width (`max-inline-size: 46rem` on single-column settings/danger-zone forms, `.form-grid` on multi-field create forms) and `button[type="submit"] { inline-size: auto; }` at `@media (min-width: 640px)` (keeping full-width tap targets on `< 640px` mobile screens).

### 4. `/reports` Opening-Balance Toggle Button (`src/Api/View/Reports.hs`, `frontend/css/layout.css`)
- In `reportsNav`, render the opening-balance toggle link as a matching outline toggle button:
  - `<a href="..." role="button" class="outline btn-sm" aria-pressed="true|false">` (where `aria-pressed="true"` when `excludeOpening` is `True`, `"false"` otherwise), placed cleanly in a `.reports-toolbar` flex row alongside the `[ <- Prev | YYYY-MM | Next -> ]` and `[ 6 mo | 12 mo | 24 mo ]` controls.

### 5. Frontend Build & Staleness Gate
- Run `npm run build` in `frontend/` to regenerate `static/app.min.css` and `static/frontend.sha256` (and `npm run typecheck` to confirm TS untouched/clean).

---

## Spec-First Concrete Assertions & Acceptance Criteria (`UX-P2`)

- [ ] **`test/Api/TransactionsSpec.hs`:**
  - On a fresh DB with zero accounts: `GET /transactions` and `GET /transactions/quick-add` render `data-empty-guard="no-accounts"` with an `/accounts` link and do **not** render `name="accountId"` create `<select>`s.
  - With 1 active checking account and 0 categories: `GET /transactions` renders `data-empty-guard="no-categories"` inside the Expense drawer and `data-empty-guard="need-two-accounts"` inside the Transfer drawer, while the Inflow drawer remains usable.
  - `GET /transactions` renders `.filter-toolbar-primary` and `<details class="filter-more">` **without** `open`; `GET /transactions?min=10` renders `<details class="filter-more" open>` (auto-opened when a secondary facet is active).
- [ ] **`test/Api/SettingsSpec.hs`:**
  - `GET /settings` renders `type="radio"` inputs for `theme`, `accent`, `density`, `locale`, `landing`, `overspendPolicy`, `surplusPolicy` with `checked` on the persisted values, `data-swatch="emerald"` (etc.) on accent pills, and `POST /settings` persists changes identically to before (positive + negative `422` tests remain green).
- [ ] **`test/Api/ReportsSpec.hs`:**
  - `GET /reports` renders the opening-balance toggle with `role="button"` and `aria-pressed="false"`; `GET /reports?excludeOpening=1` renders `aria-pressed="true"`.
- [ ] **`test/Api/AssetsSpec.hs`:** `static/frontend.sha256` matches freshly built `static/app.min.css` and `static/app.min.js`.
- [ ] **Full Gate:** `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, `npm run typecheck` — all green with zero hints/warnings.

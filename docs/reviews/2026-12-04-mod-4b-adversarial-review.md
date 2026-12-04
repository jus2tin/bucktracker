# Sub-Wave MOD-4b Adversarial Security & Correctness Audit

- **Date:** 2026-12-04
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `592f73a` (`feat(mod-4b): TS/CSS build pipeline, native popovers, command palette`) on branch `feat/mod-4b-frontend-pipeline-popovers-cmdk`
- **Resolution Commit:** `797a4a0` (`fix(mod-4b): distinct per-month popover ids, complete sec3.5 assertions`)
- **Specification:** [`docs/phases/mod-4-frontend-pipeline-and-ux-spec.md`](../phases/mod-4-frontend-pipeline-and-ux-spec.md) §3 (Sub-Wave `MOD-4b`)
- **Verdict:** **PASS — RESOLVED IN `797a4a0`** (cleared for merge to `main`; both `MOD4B-01` and `MOD4B-02` verified with Red-Green proof, `703` passing tests under `-Werror`, and `0` HLint hints).

---

## 1. Verified Strengths & Empirical Testing Gate

1. **Type-Checked Frontend Build & Node-Free Staleness Gate (`package.json`, `frontend/stamp.mjs`, `test/Api/AssetsSpec.hs`):**
   - `package.json` `"build"` gates on `npm run typecheck` (`tsc --noEmit`) before running `esbuild`, `lightningcss`, and `frontend/stamp.mjs`.
   - `test/Api/AssetsSpec.hs:108-153` mirrors `frontend/stamp.mjs` 1:1 (sorted POSIX `/` relative paths, `\r\n` → `\n` normalization, `\0` length-framing over `package.json`, `frontend/stamp.mjs`, `package-lock.json`, and `frontend/{ts,css}/**`), caught an actual stale-bundle bug during development, and passed its post-implementation mutation spot-check.
2. **Strict CSP & Safe DOM Construction (`static/app.min.js`, `frontend/ts/command-palette.ts`, `frontend/ts/shortcuts.ts`):**
   - Verified `static/app.min.js` (`10,038` bytes) contains zero `eval(`, zero `new Function`, and zero `innerHTML`.
   - `frontend/ts/command-palette.ts` builds all result rows using `document.createElement` + `textContent` and `mousedown` activation.
   - `frontend/ts/shortcuts.ts:147` drops `.cover-drawer`/`.rename-toggle`/`.strip-reconcile-drawer` from the manual `Escape` handler so native `popover="auto"` handles light-dismiss and `Escape` cleanly without fighting `<details>`.
3. **Clean `.stack-work/install` Purging & Tautological-Test Audit:**
   - Stale `.stack-work/install` leftovers of the deleted `static/app.js` were purged, and `StaticSpec` / `SecuritySpec` now assert directly against `/static/app.min.js` and `/static/app.min.css`.
   - New tests in `AssetsSpec`, `StaticSpec`, and `SecuritySpec` verify real filesystem digests, real HTTP `Cache-Control` / `404` behavior, and live bundle freshness (no mocked behavior or superficial `200`-only assertions).

---

## 2. Adversarial Audit Findings (`MOD4B-01`..`MOD4B-02`)

### `MOD4B-01` [MEDIUM] Duplicate Popover `id` on Multi-Month Overspent Imports

- **Locations:**
  - `src/Api/View/Nudge.hs:105-117` (`coverDrawer`)
  - `src/Api/Import.hs:327` (`nudgeBannerForTouchedMonth`)
- **Failure Mechanic:**
  1. `coverDrawer` (`src/Api/View/Nudge.hs:117`) sets `popoverId = "cover-cat-" <> categoryIdText targetCid` without `ym`.
  2. When `POST /import/commit` spans two months that both overspend the same category (e.g. `Groceries` in `2026-10` and `2026-11`), `Api.Import.commitSteps` renders two `overspendingNudgeBanner` blocks in the same DOM — both containing `<div id="cover-cat-1" popover="auto">` with different `moveMonth` and `moveAmount` values.
  3. Clicking the second month's **Cover from another category** button (`popovertarget="cover-cat-1"`) resolves `getElementById("cover-cat-1")` to the *first* month's popover, submitting the wrong `moveMonth` and shortfall.
- **Acceptance Criteria:**
  - [x] Include `ym` in `coverDrawer`'s `popoverId`: `popoverId = "cover-cat-" <> categoryIdText targetCid <> "-" <> yearMonthToText ym` (`src/Api/View/Nudge.hs:117`).
  - [x] Add a test (e.g. in `test/Api/ImportSpec.hs` or a `NudgeSpec` / `BudgetSpec` case) confirming distinct `cover-cat-<id>-<YYYY-MM>` popover IDs when two months overspend the same category.
- **Status:** Resolved (`797a4a0`).

---

### `MOD4B-02` [MEDIUM] Complete §3.5 Spec-First Concrete Positive & Negative Assertions

- **Locations:**
  - `test/Api/AssetsSpec.hs`
  - `test/Api/BudgetSpec.hs` / `test/Api/TransactionsSpec.hs`
  - `test/Api/SecuritySpec.hs` / `test/Api/StaticSpec.hs`
- **Finding:**
  Commit `592f73a` shipped the core `static/frontend.sha256` gate and updated the three `cover-popover` assertions, but missed several explicit §3.5 assertions from [`docs/phases/mod-4-frontend-pipeline-and-ux-spec.md`](../phases/mod-4-frontend-pipeline-and-ux-spec.md#L179-L195) that lock down cross-OS framing, `popover="auto"` hooks, and `#cmd-palette` invariants.
- **Acceptance Criteria:**
  - [x] **`test/Api/AssetsSpec.hs`:** Add pure unit assertions verifying `toPosixPath` (`\` → `/`), `normalizeNewlines` (`\r\n` → `\n`), `\0` framing collision safety (different `("a", "bc")` vs. `("ab", "c")` digests), and a negative temp-dir stale-stamp failure check returning `"run npm run build"`.
  - [x] **`test/Api/BudgetSpec.hs` / `test/Api/TransactionsSpec.hs`:** Assert rendered `popovertarget="rename-group-<id>"` + `id="rename-group-<id>" popover="auto"`, `rename-cat-<id>`, `strip-reconcile-<id>`, and `cover-cat-<id>-<ym>`, plus negative assertions that legacy `<details class="cover-drawer"`, `<details class="rename-toggle"`, and `<details class="strip-reconcile-drawer"` do not appear.
  - [x] **`test/Api/SecuritySpec.hs` / `test/Api/StaticSpec.hs`:** Assert full-page `GET /budget` renders `id="cmd-palette"`, `closedby="any"`, `id="cmd-palette-input"`, `id="cmd-palette-results"`, `id="cmd-palette-btn"`, and `/static/app.min.js` + `/static/app.min.css`; assert HTMX fragment responses (`HX-Request: true`) do **not** emit a second `id="cmd-palette"`; and assert `static/app.min.js` contains zero `eval(`, `new Function`, or `innerHTML`.
- **Status:** Resolved (`797a4a0`).

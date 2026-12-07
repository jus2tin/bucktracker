# Track F Step F-2 Adversarial Security & Correctness Audit

- **Date:** 2026-12-07
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `e2423a4` (`feat(forecast): Track F Step F-2 — /forecast API, SVG chart, and UI`) on branch `feat/track-f-step2-api-svg-and-ui`
- **Resolution Commit:** `7d69b4d` (`fix(forecast): address TF2-01..TF2-04 from Step F-2 adversarial review`)
- **Specification:** [`docs/phases/track-f-projections-spec.md`](../phases/track-f-projections-spec.md) (§2, §5, §6.1.3, §6.1.5, §7)
- **Verdict:** **PASS — RESOLVED IN `7d69b4d`** (cleared for merge to `main`; all `TF2-01`..`TF2-04` criteria verified with Red-Green proof, dual mutation spot-checks, `848` passing tests under `-Werror`, `0` HLint hints, and `stack bench --no-run-benchmarks` green).

---

## 1. Verified Strengths & Tautological/Lawfulness Audit

1. **SVG Continuation Chart & XSS/CSP Safety (`src/Api/Svg.hs`, `src/Api/View/Forecast.hs`, `frontend/css/forecast.css`):**
   - `continuationChart` (`src/Api/Svg.hs`) emits pure `Integer` SVG coordinates with `<title>`, `<desc>`, `aria-labelledby`, and zero inline `style=` / `onclick=` attributes.
   - All scenario names, event names, account names, category names, and error messages are escaped through `Lucid.toHtml`, and `/forecast` is verified under `SecuritySpec.hs`'s strict-CSP suite.
2. **Scoped Deletion & Single-Pool-Checkout Plumbing (`src/Api/Forecast.hs`):**
   - Route captures validate `ScenarioId` and `ForecastEventId`, `deleteEventHandler` passes both `sid` and `eid` to `Db.deleteForecastEvent`, and `rateForm` / `ruleOverrideForm` preserve `ctxScenario` / `ctxCompare` / `ctxHorizon` via `ctxHidden` across `hxPostForm_` (`morph:outerHTML`) swaps.
   - `parsePercentToBasisPoints` (`src/Domain/Money.hs:88-110`) bounds `wholePart` via `parseStrictInt64 0 1000000`, avoiding `Int64` multiplication overflow on oversized inputs.
3. **No New Non-Derived Type Class Instances:**
   - Step F-2 introduces only `deriving stock (Generic)` and `deriving anyclass (FromForm)` on form DTOs in `src/Api/Forecast.hs` (plus standard `ForecastRoutes` generics) — no new hand-written lawful instances requiring `QuickCheck` law blocks beyond testing `parsePercentToBasisPoints` (`TF2-04`).
4. **Test Quality & Remaining Gaps (`test/Api/ForecastSpec.hs`):**
   - Existing tests hit the real Servant/WAI app + SQLite DB cleanly without mocks or tautological assertions, and the §6.1.5 `.chart-line-projected` mutation spot-check was executed cleanly (`822 examples, 0 failures`, `0` HLint hints, `stack bench --no-run-benchmarks` green).
   - However, several §6.1.3 positive/negative assertions are missing, and 6 test titles claim HTTP `400` while the implementation returns HTTP `200` (`TF2-03`, `TF2-04`).

---

## 2. Adversarial Audit Findings (`TF2-01`..`TF2-04`)

### `TF2-01` [HIGH] Read-Only `GET /forecast` Acquires a `BEGIN IMMEDIATE` Write Lock on Every Request

- **Locations:**
  - `src/Api/Forecast.hs:189-195` (`renderPage`)
- **Failure Mechanic:**
  1. `renderPage` unconditionally runs `baseId <- db Db.ensureBaselineScenario` **before** `snap <- db (`Db.loadForecastSnapshot` dayToYearMonth today)` on every `GET /forecast` and every post-mutation re-render.
  2. `Db.Forecast.ensureBaselineScenario` executes inside a write transaction (`withImmediateTransaction`), violating both Track B's single-snapshot read discipline on `GET` handlers (`src/Api/Forecast.hs:175-177`) and causing unnecessary SQLite writer serialization/lock contention on every read-only page view once Baseline already exists.
- **Acceptance Criteria:**
  - [x] Load `snap <- db (`Db.loadForecastSnapshot` dayToYearMonth today)` first in `renderPage`.
  - [x] Only invoke `Db.ensureBaselineScenario` (and reload `loadForecastSnapshot`) on cold start when `find (.isBaseline) snap.scenarios` is `Nothing`.
  - [x] Keep normal `GET /forecast` requests strictly single-transaction read-only (`loadForecastSnapshot` only).
- **Status:** Resolved (`7d69b4d`).

---

### `TF2-02` [HIGH] Disconnected Chart Join Vertex, Self-Comparison Allowed, and Overdraft Banner Inside `.kpi-grid`

- **Locations:**
  - `src/Api/View/Forecast.hs:263-284` (`chartSection`)
  - `src/Api/Forecast.hs:204-208` (`renderPage` — `mCompareWorld`)
  - `src/Api/View/Forecast.hs:213-233` (`kpiCards` / `lowestBalanceCard`)
- **Failure Mechanic:**
  1. **Detached continuation line (`src/Api/View/Forecast.hs:279-283`):** `actualPts` places the final actual month (`today`'s posted balance) at `x = joinIndex * xStep` (`joinIndex = max 0 (nActual - 1)`), and `projPts` places `projMonths !! 0` (`today`'s month *after* remaining future bills/events/interest) at the **exact same `x = joinIndex * xStep`**. Whenever the current month has any remaining future activity or growth, `(last actualMonths).netWorth /= (head projMonths).netWorth`, producing a disconnected vertical step rather than a continuous joined polyline from the last actual point (`docs/phases/track-f-projections-spec.md` §5.4).
  2. **Self-comparison accepted (`src/Api/Forecast.hs:204-208`):** Although `scenarioToolbar` hides `view.viewed.id` from `<select name="compare">`, `mCompareWorld` does not guard `cid /= viewed.id`. Visiting `/forecast?scenario=1&compare=1` renders a duplicate `.chart-line-compare` overlay and `vs comparison: +0.00 EUR`.
  3. **Grid-breaking overdraft banner (`src/Api/View/Forecast.hs:213-233`):** `lowestBalanceCard` appends `when overdrawn (errorBanner (Just "Projected to go into overdraft."))` *inside* `div_ [class_ "kpi-grid"]`, adding a 5th child to the 4-card CSS grid whenever an account goes negative instead of rendering the alert outside `.kpi-grid`.
- **Acceptance Criteria:**
  - [x] In `chartSection`, when `actualMonths` is non-empty, anchor `projPts` and `comparePts` with the shared last-actual vertex `(fromIntegral joinIndex * xStep, yFor (last actualMonths).netWorth)` and plot projected months starting at `joinIndex + 1 + i` (keeping `totalSteps = max 1 (joinIndex + length projMonths)`), so `.chart-line-actual`, `.chart-line-projected`, and `.chart-line-compare` meet seamlessly at the exact same `(x, y)` coordinate.
  - [x] Guard `cid /= viewed.id` when building `mCompareWorld` in `src/Api/Forecast.hs:204-208` so `?scenario=1&compare=1` suppresses comparison (`compareId = Nothing`, `compareWorld = Nothing`, `diff = Nothing`).
  - [x] Move the `"Projected to go into overdraft."` `errorBanner` out of `div_ [class_ "kpi-grid"]` (e.g. rendered right before or right after `kpiCards` inside `forecastContent`).
- **Status:** Resolved (`7d69b4d`).

---

### `TF2-03` [MEDIUM] HTTP `400` vs `200` Status Mismatch Between Haddock/Tests and `renderOutcome`

- **Locations:**
  - `src/Api/Forecast.hs:10-13` (module Haddock) and `:275-298` (`renderOutcome`, `createScenarioHandler`)
  - `test/Api/ForecastSpec.hs:65,72,97,116,165,202` (test descriptions)
- **Failure Mechanic:**
  1. `src/Api/Forecast.hs:11-12` and six specs in `test/Api/ForecastSpec.hs` state that validation/domain failures return `"a real 400"` / `"with a 400 error banner"`.
  2. In reality, `renderOutcome` and `createScenarioHandler` return HTTP `200 OK` with `errorBanner` inside `#forecast-content` (and none of the negative specs assert `simpleStatus`!). Returning `200` for HTMX validation errors matches `Api.Budget` so HTMX's default swap behavior actually swaps the `errorBanner` into `#forecast-content` without `hx-on` workarounds, whereas claiming `400` in Haddocks and test titles creates misleading documentation and unverified expectations.
- **Acceptance Criteria:**
  - [x] Align `src/Api/Forecast.hs` module Haddock and `test/Api/ForecastSpec.hs` test descriptions to accurately state HTTP `200` with `errorBanner` (`class="banner error"`, never `500`), matching `Api.Budget`'s HTMX fragment error convention (note the intentional HTMX `200`+`errorBanner` convention in Haddock).
  - [x] Assert `simpleStatus response `shouldBe` status200` AND `bodyContains "banner error" response `shouldBe` True` on negative `POST` specs (keeping CSRF rejection at `status403`).
- **Status:** Resolved (`7d69b4d`).

---

### `TF2-04` [MEDIUM] Missing §6.1.3 Spec-First Assertions and `parsePercentToBasisPoints` Tests

- **Locations:**
  - `test/Api/ForecastSpec.hs`
  - `test/Domain/MoneySpec.hs` (or existing money parser spec module covering `Domain.Money`)
  - [`docs/phases/track-f-projections-spec.md`](../phases/track-f-projections-spec.md) §6.1.3
- **Failure Mechanic:**
  1. Several concrete positive and negative cases required upfront by `docs/phases/track-f-projections-spec.md` §6.1.3 are missing from `test/Api/ForecastSpec.hs`:
     - `.chart-line-actual` check on `GET /forecast`.
     - Comparison flow: cloning/creating a second scenario and hitting `GET /forecast?scenario=1&compare=2` asserts `.chart-line-compare` and `vs comparison:`; `GET /forecast?scenario=1&compare=1` asserts no `.chart-line-compare`.
     - HTMX scenario clone: `POST /forecast/scenarios` with `cloneFromId` via `postHtmlFormHx` verifies `200`, cloned event/rate preservation, and fragment isolation (no `<!doctype html`, `<nav`, `#cmd-palette`).
     - Multi-year horizon rendering (`GET /forecast?horizon=5y` renders yearly snapshots cleanly).
     - Negative error-banner + unchanged-DB assertions for: `0.00` / `-5.00` event amount, `55.00%` (`5500 bp`) out-of-bounds account growth rate, and cross-budget `PlannedTransfer` (on-budget account to tracking account).
     - CSRF `403` enforcement explicitly on `POST /forecast/scenarios` (spec §6.1.3) in addition to `toggle-discretionary`.
  2. `Domain.Money.parsePercentToBasisPoints` (`src/Domain/Money.hs:88-110`) was added in `e2423a4` and has no dedicated unit / QuickCheck property coverage (negative percentages like `"-2.5"`, comma decimal `"4,50"`, oversized digits, >2 decimal digits rejected, and `parsePercentToBasisPoints . basisPointsToPercentText` round-trip over bounded `BasisPoints`).
- **Acceptance Criteria:**
  - [x] Add all missing §6.1.3 positive/negative/CSRF tests listed above to `test/Api/ForecastSpec.hs`, including follow-up state checks confirming rejected mutations leave DB state unchanged.
  - [x] Add unit + QuickCheck round-trip tests for `Domain.Money.parsePercentToBasisPoints` (checking valid dot/comma/negative inputs, rejection of `>2` decimal places / malformed / huge digit strings, and round-trip with `basisPointsToPercentText`).
  - [x] Confirm `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, and `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"` all pass with `0` warnings/hints.
- **Status:** Resolved (`7d69b4d`).

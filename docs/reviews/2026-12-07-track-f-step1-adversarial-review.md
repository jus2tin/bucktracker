# Track F Step F-1 Adversarial Security & Correctness Audit

- **Date:** 2026-12-07
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `0955390` (`feat(forecast): Track F Step F-1 — domain projection math and scenario persistence`) on branch `feat/track-f-step1-domain-and-db`
- **Resolution Commit:** `09a7674` (`fix(forecast): address TF1-01..TF1-04 from Step F-1 adversarial review`)
- **Specification:** [`docs/phases/track-f-projections-spec.md`](../phases/track-f-projections-spec.md) (§3, §4, §6, §6.1, §7)
- **Verdict:** **PASS — RESOLVED IN `09a7674`** (cleared for merge to `main`; all `TF1-01`..`TF1-04` criteria verified with Red-Green proof, mutation spot-check, `804` passing tests under `-Werror`, and `0` HLint hints).

---

## 1. Verified Strengths & Tautological/Lawfulness Audit

1. **Invariant Encapsulation & Pure Math (`src/Domain/Projection.hs`):**
   - `ForecastEvent` and `AccountGrowthRate` are sealed behind smart constructors (`mkForecastEvent`, `mkAccountGrowthRate`) and read-only `HasField` instances (`DuplicateRecordFields, NoFieldSelectors`), preventing unvalidated record updates.
   - `applyMonthlyGrowth` widens to unbounded `Integer` (`(absProd + 60000) \`quot\` 120000` with `signum b * signum r`) and `emergencyRunwayTenths` checks `fixedBaseline <= zeroCents` safely.
   - Reuses `Domain.Recurring.clampDayInMonth`, `Domain.Budget.rolloverMonths`, and `Domain.Percentage.BasisPoints` without duplication.
2. **Schema & Persistence (`migrations/0007_forecast_scenarios.sql`, `src/Db/Forecast.hs`):**
   - Migration `0007` enforces `UNIQUE` scenario names, `amount > 0`, `expected_day BETWEEN 1 AND 31`, `end_date >= start_date`, `annual_rate_bp BETWEEN -5000 AND 5000`, action-kind column invariants, `ON DELETE CASCADE`, and `idx_forecast_events_scenario_id`.
   - `ensureBaselineScenario` is idempotent and `cloneScenario` copies scenario rows, events, rule overrides, and account rates atomically inside `withImmediateTransactionE`.
3. **QuickCheck Lawfulness & Non-Tautological Tests (`test/Domain/ProjectionSpec.hs`, `test/Db/ForecastSpec.hs`, `QueryPlanSpec.hs`, `IdSpec`, `FormSpec`, `FieldSpec`):**
   - QuickCheck invariants `F-1`..`F-6`, §6.1.1/§6.1.2 positive/negative cases, `idx_forecast_events_scenario_id` (`QueryPlanSpec`), and QuickCheck law/round-trip properties for `ScenarioId`, `ForecastEventId`, and `ForecastCadence` are all present and non-tautological (`795` total tests, `0` HLint hints).

---

## 2. Adversarial Audit Findings (`TF1-01`..`TF1-04`)

### `TF1-01` [MEDIUM] Missing `isPaidInMonth` Check in Current-Month Cut-Off Double-Counts Early-Paid Recurring Bills

- **Locations:**
  - `src/Domain/Projection.hs:507-513` (`ruleOccurrences` inside `syntheticBudgetTxs`)
  - [`docs/phases/track-f-projections-spec.md`](../phases/track-f-projections-spec.md) §3.3.4
- **Failure Mechanic:**
  1. Spec §3.3.4 requires the current calendar month cut-off to combine the `> today` date check **with** Track E's `Paid` match check (`Domain.Recurring.isPaidInMonth r m txs`).
  2. `ruleOccurrences` (`src/Domain/Projection.hs:507-513`) only checks `cutoffOk today m (clampDayInMonth m (dayOfMonthToInt r.expectedDay))` (`> today`).
  3. If a recurring bill (e.g., Rent due on the 25th) was already paid early on the 8th, and `today` is the 10th, `25 > 10` is `True`, so `projectScenario` injects a second synthetic expense into the current month on top of the real posted transaction in `txs` — double-counting the bill and fabricating a false category shortfall.
- **Acceptance Criteria:**
  - [x] Thread `txs` into `ruleOccurrences` (`syntheticBudgetTxs`) and skip `r` when `m == dayToYearMonth today && isPaidInMonth r m txs` (reusing `Domain.Recurring.isPaidInMonth`).
  - [x] Add a Red-Green regression test in `test/Domain/ProjectionSpec.hs` proving an active rule due on day `25` that already has a matching outflow transaction on day `8` (`today = day 10`) is **not** double-counted in the current month, while still firing in future months.
- **Status:** Resolved (`09a7674`).

---

### `TF1-02` [MEDIUM] `Db.Forecast.loadForecastSnapshot` Omits `[Assignment]` Needed by `projectScenario`

- **Locations:**
  - `src/Db/Forecast.hs:405-414` (`loadForecastSnapshot`)
  - `src/Db/Assignment.hs:6-13` (`listAllAssignments`)
- **Failure Mechanic:**
  1. `Domain.Projection.projectScenario` requires `[Assignment]` alongside `[Account]`, `[Category]`, `[Transaction]`, `[RecurringRule]`, and `ForecastScenario`.
  2. `loadForecastSnapshot` (`src/Db/Forecast.hs:405-414`) loads `loadBudgetHistoryTx`, `listRecurringRulesTx`, and `scenarios` inside `withReadTx`, **omitting `[Assignment]`** from both the read snapshot and the 7-tuple return type.
  3. Any Step F-2 handler calling `loadForecastSnapshot` would otherwise have to make a *second* DB checkout (`Db.listAllAssignments`), violating the single-snapshot-per-request invariant (`Track B §1.4`).
- **Acceptance Criteria:**
  - [x] Export a `ReadTx`-taking `listAllAssignmentsTx :: ReadTx -> IO [Assignment]` from `src/Db/Assignment.hs` (delegating from `listAllAssignments` via `withReadTx`), and load `assignments <- listAllAssignmentsTx tx` inside `Db.Forecast.loadForecastSnapshot`'s single `withReadTx` block.
  - [x] Replace `loadForecastSnapshot`'s 8-component tuple with a clean `ForecastSnapshot` record (`DuplicateRecordFields, NoFieldSelectors`) exported from `Db.Forecast`.
- **Status:** Resolved (`09a7674`).

---

### `TF1-03` [MEDIUM] Unchecked Foreign Keys (`SQLError` `500`s) & Unscoped `deleteForecastEvent`

- **Locations:**
  - `src/Db/Forecast.hs:232-299` (`insertForecastEvent`, `deleteForecastEvent`, `upsertAccountRate`, `upsertRuleOverride`)
- **Failure Mechanic:**
  1. `insertForecastEvent` checks `acc`/`mCounterpart`/`category`, **but never checks `scenario_id` exists (and is unarchived)** — an invalid `ScenarioId` triggers SQLite's `FOREIGN KEY constraint failed` `SQLError` (an unhandled `500` in Step F-2 instead of `400`/`404`).
  2. `upsertAccountRate` (`:268-277`) and `upsertRuleOverride` (`:285-295`) likewise ignore `scenario_id` / `account_id` / `recurring_rule_id` existence and emit raw `SQLError`s on unknown IDs.
  3. `deleteForecastEvent dbConn eid` (`:260-261`) executes `DELETE FROM forecast_events WHERE id = ?` without scoping by `ScenarioId` — allowing a `POST /forecast/scenarios/:sid/events/:eventId/delete` route to delete an event belonging to a *different* scenario (including Baseline!).
- **Acceptance Criteria:**
  - [x] Guard `insertForecastEvent`, `upsertAccountRate`, and `upsertRuleOverride` inside `withImmediateTransactionE` against missing/archived parent IDs (returning `Either DomainError`, never an uncaught `SQLError` — e.g. `UnknownScenarioId` / `UnknownAccountId` / `UnknownRecurringRuleId` or `Maybe`).
  - [x] Scope `deleteForecastEvent` by `ScenarioId`: `deleteForecastEvent :: DbConn -> ScenarioId -> ForecastEventId -> IO ()` with `WHERE id = ? AND scenario_id = ?`.
  - [x] Add negative tests in `test/Db/ForecastSpec.hs` covering unknown `ScenarioId` / `AccountId` / `RecurringRuleId` (no `SQLError`) and cross-scenario `deleteForecastEvent` isolation.
- **Status:** Resolved (`09a7674`).

---

### `TF1-04` [LOW] Boundary-Month Day-Level `[startDate, endDate]` Precision in `eventOccursInMonth`

- **Locations:**
  - `src/Domain/Projection.hs:465-477` (`eventOccursInMonth`)
- **Finding:**
  `inRange` (`:477`) checks only month granularity (`startMonth <= m && m <= endMonth`). If a `ForecastMonthly`/`ForecastQuarterly`/`ForecastAnnual` event has `startDate = 2026-01-20` and `expectedDay = 5` (or `endDate = 2026-06-10` and `expectedDay = 15`), `eventOccursInMonth` fires on `2026-01-05` (`< startDate`) and `2026-06-15` (`> endDate`).
- **Acceptance Criteria:**
  - [x] Enforce day-level `[startDate, endDate]` bounds for repeating cadences (`fireDate >= ev.startDate && maybe True (fireDate <=) ev.endDate`) and add a boundary unit test in `test/Domain/ProjectionSpec.hs`.
- **Status:** Resolved (`09a7674`).

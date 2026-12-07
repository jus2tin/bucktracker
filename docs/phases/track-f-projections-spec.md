# Track F Engineering Specification — Future Projections, Cash-Flow Runway & Saved Scenarios (`/forecast`)

- **Date:** 2026-12-07 *(modernized for post-`MOD-1`..`MOD-4` `main` at `6ce1190`, `719` tests)*
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Prerequisites (Already Shipped on `main`):**
  - Track D (`/reports`): `Domain.Percentage.BasisPoints`, `NetWorthPoint`, `Api.Svg` zero-JS inline `<svg>` helpers.
  - Track E (`/recurring`): `Domain.Recurring` (`RecurringRule`, `clampDayInMonth`, `fixedObligationMonthlyBaseline`), `is_fixed_obligation`.
  - Track UX, Codebase Modernization (`MOD-1`..`MOD-4`), and Profiling & Benchmarks (`6ce1190`): `Domain.Id` (`HasId`, `IdMap`), `Domain.Algebra` (`PositiveCents`, `Torsor`), `ReadTx`/`WriteTx`/`Db.Handle.DbConn`, `ConnM`/`ActionM`, `NamedRoutes`, `DuplicateRecordFields` + `NoFieldSelectors` + `HasField`, `Api.View.*` + `pageOrFragmentWithStrip` + `morph:outerHTML`, `esbuild`/`lightningcss` + `static/frontend.sha256`, `QueryPlanSpec`.
- **Related Decisions:** [`DECISIONS.md` §§3–5, §10, §12–13](../../DECISIONS.md), [`docs/phases/phase-02-hardening-and-forecasting.md`](phase-02-hardening-and-forecasting.md)

---

## 1. Architectural Principles & Ledger Isolation (`DECISIONS.md` §10)

1. **Real ledger stays 100% historical/present-tense:** `/forecast` is a **pure simulation view**, never a ledger write. No future or hypothetical row is ever inserted into `transactions`, `transaction_lines`, or `assignments`. `/budget` and `/transactions` never display projected numbers.
2. **Reuse Track E as the recurring outflow backbone:** Track F never asks the user to re-enter recurring bills. Every active `RecurringRule` from Track E flows automatically into every forecast scenario, augmented by:
   - **Named `ForecastScenario`s** persisted in SQLite (`"Baseline"`, plus cloned/custom `"Buy a Car"`, `"Job Change"`, etc.),
   - **Scenario events (`ForecastEvent`)** for expected recurring income (salary, freelance, side income), recurring savings/investment transfers, and one-off or temporary planned inflows/expenses,
   - **Scenario rule overrides (`ForecastRuleOverride`)** to pause or re-price specific `RecurringRule`s within a scenario (plus an `exclude_discretionary` one-click toggle using Track E's `is_fixed_obligation` flag), and
   - **Optional per-account annual growth/interest rates (`AccountGrowthRate`)** in integer basis points (`BasisPoints`) for Savings, Investment/Tracking assets, or Debt/Loan interest.
3. **100% integer math — zero `Double`/`Float`:** Money stays in `Cents` (`Int64`), rates/shares stay in `BasisPoints` (`10000 bp = 100.00%`), and intermediate products widen to `Integer` so multi-decade projections can never overflow `Int64`.
4. **Zero-JS charting & strict CSP (`style-src 'self'; script-src 'self'`):** Reuses `Api.Svg` presentation attributes + modular CSS classes in `frontend/css/` (compiled into `static/app.min.css` via `npm run build`, updating `static/frontend.sha256`) — zero inline `<style>`, zero `style="..."`, zero third-party JS charting libraries.
5. **Post-`MOD-1`..`MOD-4` Codebase Conventions (Mandatory):**
   - Place `ScenarioId` and `ForecastEventId` in `Domain.Id` (with `HasId`, `FromHttpApiData`/`ToHttpApiData` in `Api.Form`, and `StandaloneDeriving`/`DerivingVia` `FromField`/`ToField` in `Db.Field`).
   - Reuse `Domain.Percentage.BasisPoints`, `Domain.Types.PositiveCents`, `Domain.Types.DayOfMonth`, and `Domain.Recurring.clampDayInMonth` — never re-implement them.
   - Enable `DuplicateRecordFields, NoFieldSelectors` with clean unprefixed field names (`name`, `accountId`, `amount`, `startDate`, `netWorth`, etc. — no `fe*`/`fs*`/`pm*`/`pw*`/`sd*`/`agr*` prefix soup); seal invariant-bearing types (`ForecastEvent`, `AccountGrowthRate`) behind smart constructors (`mkForecastEvent`, `mkAccountGrowthRate`) and read-only `HasField` instances (`GEMINI.md` policy).
   - Keep `Db.Forecast` behind `DbConn` + `ReadTx`/`WriteTx`/`withWriteTxE` (`loadForecastSnapshot` in one read snapshot), and register `idx_forecast_events_scenario_id` in `test/Db/QueryPlanSpec.hs`.
   - Implement `Api.Forecast` via `NamedRoutes ForecastRoutes` + `ConnM`/`ActionM`, extract Lucid rendering to `src/Api/View/Forecast.hs` (`ForecastPageView`, `RecordWildCards`), use `pageOrFragmentWithStrip` + `hxPostForm_` (`morph:outerHTML`), and add `"Forecast"` (`/forecast`) to `Api.Html` `<nav>` and `frontend/ts/command-palette.ts`.

---

## 2. Dual-Mode Horizon & Resolution

Track F serves two complementary questions via a single `?horizon=` query parameter on `GET /forecast`:

| Mode | Query Values | Default | Server Cap | Primary Output |
|---|---|---|---|---|
| **Monthly Runway** | `3m`, `6m`, `12m`, `24m` | **`6m`** | `24` months | Month-by-month projected account balances, projected `MonthlyBudget` envelope rollover (`carriedIn`, `assigned`, `activity`, `available`), overdraft warnings, and category shortfall alerts. |
| **Multi-Year Net-Worth** | `5y`, `10y`, `20y` (`60`, `120`, `240` months) | — | `240` months | Monthly integer compounding folded over 5–20 years, collapsed into year-by-year net-worth & liquid-cash milestones + continuous SVG trajectory (`Actual` solid → `Projected` dashed). |

*(Any unrecognized `?horizon=` value falls back safely to `MonthlyRunway 6` — total parsing, matching `Api.Budget`/`Api.Transactions`.)*

---

## 3. Pure Domain Model & Integer Math (`src/Domain/Projection.hs`)

`Domain.Projection` imports neither `Db.*` nor `Api.*`. It consumes real ledger state (`[Account]`, `[Category]`, `[Assignment]`, `[Transaction]`), Track E's `[RecurringRule]`, and the selected `ForecastScenario` to compute `ProjectedWorld`.

### 3.1 Core Types (`DuplicateRecordFields`, `NoFieldSelectors`, Read-Only `HasField`)

> **Note:** `ScenarioId` and `ForecastEventId` live in `Domain.Id` (re-exported by `Domain.Types` and `Domain.Projection`). Invariant-guarded `ForecastEvent` and `AccountGrowthRate` use `_`-prefixed unexported fields + smart constructors (`mkForecastEvent`, `mkAccountGrowthRate`, `unsafeReconstruct*`) + read-only `HasField` instances; pure view/output records (`ForecastScenario`, `ProjectedMonth`, `ProjectedWorld`, `ScenarioDiff`) use unprefixed fields under `DuplicateRecordFields, NoFieldSelectors` (`id` on `ForecastScenario` is fine with `NoFieldSelectors` + `OverloadedRecordDot`).

```haskell
-- In Domain.Id:
newtype ScenarioId = ScenarioId Int64
  deriving stock (Eq, Ord, Show)

newtype ForecastEventId = ForecastEventId Int64
  deriving stock (Eq, Ord, Show)

data ForecastHorizon
  = MonthlyRunway Int      -- ^ 1..24 months (UI offers 3, 6, 12, 24)
  | MultiYearNetWorth Int  -- ^ 1..20 years  (12..240 months, UI offers 5, 10, 20)
  deriving stock (Eq, Show)

horizonMonths :: ForecastHorizon -> Int
horizonMonths (MonthlyRunway m)     = max 1 (min 24 m)
horizonMonths (MultiYearNetWorth y) = max 1 (min 20 y) * 12

data ForecastCadence
  = ForecastOnce
  | ForecastMonthly
  | ForecastQuarterly
  | ForecastAnnual
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data ForecastAction
  = PlannedInflow
  | PlannedExpense CategoryId      -- ^ Requires an OnBudget target account
  | PlannedTransfer AccountId      -- ^ Counterpart account; requires matching budget status & /= accountId
  deriving stock (Eq, Show)

-- Sealed via mkForecastEvent / HasField (unprefixed dot access: ev.id, ev.amount, ev.expectedDay, ...):
data ForecastEvent = ForecastEvent
  { _id          :: ForecastEventId
  , _scenarioId  :: ScenarioId
  , _name        :: NonEmptyName
  , _accountId   :: AccountId
  , _action      :: ForecastAction
  , _amount      :: PositiveCents
  , _cadence     :: ForecastCadence
  , _startDate   :: Day
  , _endDate     :: Maybe Day      -- ^ Inclusive upper bound (>= _startDate when present; ignored for ForecastOnce)
  , _expectedDay :: DayOfMonth
  } deriving stock (Eq, Show)

data ForecastRuleOverride
  = PauseRule
  | OverrideAmount PositiveCents
  deriving stock (Eq, Show)

-- Sealed via mkAccountGrowthRate / HasField (agr.accountId, agr.annualRateBp ∈ [-5000, 5000]):
data AccountGrowthRate = AccountGrowthRate
  { _accountId    :: AccountId
  , _annualRateBp :: BasisPoints
  } deriving stock (Eq, Show)

data ForecastScenario = ForecastScenario
  { id                  :: ScenarioId
  , name                :: Text
  , isBaseline          :: Bool
  , excludeDiscretionary :: Bool   -- ^ When True, pauses Track E rules where not rule.isFixedObligation
  , events              :: [ForecastEvent]
  , ruleOverrides       :: Map RecurringRuleId ForecastRuleOverride
  , accountRates        :: Map AccountId BasisPoints
  } deriving stock (Eq, Show)
```

### 3.2 Projection Output & Scenario Comparison

```haskell
data ProjectedMonth = ProjectedMonth
  { month             :: YearMonth
  , accountBalances   :: Map AccountId Cents
  , onBudgetCash      :: Cents
  , trackingAssets    :: Cents
  , trackingDebts     :: Cents
  , netWorth          :: Cents
  , interestEarned    :: Cents            -- ^ Total integer compounding delta applied this month
  , budget            :: MonthlyBudget    -- ^ Reuses Domain.Budget.rolloverCategoryMonth
  , overdraftAccounts :: [AccountId]      -- ^ Accounts whose ending balance < zeroCents
  , shortfallCats     :: [CategoryId]     -- ^ Categories that went < zeroCents before rollover reset
  } deriving stock (Eq, Show)

data ProjectedWorld = ProjectedWorld
  { startMonth           :: YearMonth
  , months               :: [ProjectedMonth]
  , lowestAccountBalance :: Maybe (AccountId, YearMonth, Cents)
  , emergencyRunwayTenths :: Maybe Int    -- ^ e.g. Just 43 == "4.3 months"; Nothing if baseline <= 0
  , endNetWorth          :: Cents
  , overdraftMonths      :: Int
  , categoryShortfalls   :: Int
  } deriving stock (Eq, Show)

data ScenarioDiff = ScenarioDiff
  { endNetWorthDelta      :: Cents        -- ^ compareWorld.endNetWorth - baseWorld.endNetWorth
  , lowestBalanceDelta    :: Maybe Cents
  , runwayTenthsDelta     :: Maybe Int
  , monthlyNetWorthDeltas :: [(YearMonth, Cents)]
  } deriving stock (Eq, Show)
```

### 3.3 Exact Pure Math Rules

1. **Monthly Integer Compounding (`applyMonthlyGrowth`):**
   - For account ending pre-interest balance `B :: Cents` and annual rate `r :: BasisPoints` (`r ∈ [-5000, 5000]`):
     $$\text{monthlyDelta} = \text{roundHalfAwayFromZero}\!\left(\frac{\text{toInteger}(B) \times \text{toInteger}(r)}{120000}\right)$$
   - Implemented in exact `Integer` arithmetic (`(absProd + 60000) \`quot\` 120000` with `signum(B) * signum(r)`) before converting back to `Cents`.
   - Applies to both positive balances (investment/savings yield) and negative balances (loan interest increasing debt magnitude when `B < 0` and `r > 0`).
   - When `r == 0`, `monthlyDelta == zeroCents` identically.
2. **Emergency Runway (`emergencyRunwayTenths`):**
   - `liquidOnBudgetCash = max zeroCents (sum [accountBalance a txs | a <- accounts, not (isArchived a), isOnBudget a])`.
   - `fixedBaseline = fixedObligationMonthlyBaseline rules` (Track E's sum of monthly amounts + `1/3` quarterly + `1/12` annual integer accruals where `is_fixed_obligation == True` and not paused by override).
   - If `fixedBaseline <= zeroCents`, return `Nothing` (never divide by zero!).
   - Otherwise `Just (fromIntegral ((toInteger (centsValue liquidOnBudgetCash) * 10) \`quot\` toInteger (centsValue fixedBaseline)))` — e.g. `43` formats deterministically as `"4.3 months"`.
3. **Day-31 Clamping (`Domain.Recurring.clampDayInMonth`):**
   - Reuse `Domain.Recurring.clampDayInMonth :: YearMonth -> DayOfMonth -> Day` (already tested for leap years and 28/29/30/31-day months — do not duplicate it).
4. **In-Flight Month Cut-Off (`projectFromDay :: Day`):**
   - For the **current calendar month**, only scheduled/forecast events whose clamped date is **`> today`** (strictly in the remaining days of the current month) are synthesized, preventing double-counting of bills/paychecks that already posted on or before `today` (plus Track E's `Paid` match check for the current month!).
   - For future months (`m > dayToYearMonth today`), all active events/rules falling in `m` are synthesized and folded forward via `Domain.Budget.rolloverCategoryMonth` / `rolloverMonths`.
5. **Tracking Transfer Rule (`PlannedTransfer`):**
   - Matches Track D (`track-d-reporting-spec.md` §2.3) and `DECISIONS.md` §3: `PlannedTransfer` preserves `sameBudgetStatus` between `ev.accountId` and counterpart `AccountId`. To model regular contributions from On-Budget Checking into a Tracking Brokerage/Investment account, emit a `PlannedExpense` (e.g. category `"Investments"`) on Checking alongside a paired `PlannedInflow` on Brokerage (or offer a single convenience form action in `Api.Forecast` that creates both paired `ForecastEvent`s!).

---

## 4. Database Schema (`migrations/0007_forecast_scenarios.sql`)

*(Numbered after Track E's `0004_recurring_rules.sql`, `AUDIT-32`'s `0005_schema_check_constraints.sql`, and Track UX's `0006_ux_ordering_and_reconciled_at.sql`; `Db.Pool.openConfigured` already sets `PRAGMA foreign_keys = ON` per connection, so avoid a no-op `PRAGMA` inside transactional `.sql` files.)*

```sql
CREATE TABLE forecast_scenarios (
    id                    INTEGER PRIMARY KEY,
    name                  TEXT NOT NULL UNIQUE,
    is_baseline           INTEGER NOT NULL DEFAULT 0 CHECK (is_baseline IN (0, 1)),
    exclude_discretionary INTEGER NOT NULL DEFAULT 0 CHECK (exclude_discretionary IN (0, 1)),
    created_at            TEXT NOT NULL,
    archived_at           TEXT
);

CREATE TABLE forecast_events (
    id                     INTEGER PRIMARY KEY,
    scenario_id            INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    name                   TEXT NOT NULL,
    account_id             INTEGER NOT NULL REFERENCES accounts (id),
    kind                   TEXT NOT NULL CHECK (kind IN ('inflow', 'expense', 'transfer')),
    category_id            INTEGER REFERENCES categories (id),
    counterpart_account_id INTEGER REFERENCES accounts (id),
    amount                 INTEGER NOT NULL CHECK (amount > 0),
    cadence                TEXT NOT NULL CHECK (cadence IN ('once', 'monthly', 'quarterly', 'annual')),
    start_date             TEXT NOT NULL,
    end_date               TEXT,
    expected_day           INTEGER NOT NULL CHECK (expected_day BETWEEN 1 AND 31),
    CHECK (
        (kind = 'inflow'   AND category_id IS NULL     AND counterpart_account_id IS NULL)
        OR (kind = 'expense'  AND category_id IS NOT NULL AND counterpart_account_id IS NULL)
        OR (kind = 'transfer' AND category_id IS NULL     AND counterpart_account_id IS NOT NULL AND counterpart_account_id != account_id)
    )
);

CREATE INDEX idx_forecast_events_scenario_id ON forecast_events (scenario_id);

CREATE TABLE forecast_rule_overrides (
    scenario_id       INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    recurring_rule_id INTEGER NOT NULL REFERENCES recurring_rules (id) ON DELETE CASCADE,
    is_paused         INTEGER NOT NULL DEFAULT 0 CHECK (is_paused IN (0, 1)),
    override_amount   INTEGER CHECK (override_amount IS NULL OR override_amount > 0),
    PRIMARY KEY (scenario_id, recurring_rule_id)
);

CREATE TABLE forecast_account_rates (
    scenario_id    INTEGER NOT NULL REFERENCES forecast_scenarios (id) ON DELETE CASCADE,
    account_id     INTEGER NOT NULL REFERENCES accounts (id) ON DELETE CASCADE,
    annual_rate_bp INTEGER NOT NULL CHECK (annual_rate_bp BETWEEN -5000 AND 5000),
    PRIMARY KEY (scenario_id, account_id)
);
```

- **Default `"Baseline"` Scenario:** Seeded automatically inside `Db.Forecast.ensureBaselineScenario` (idempotent `INSERT OR IGNORE` with `is_baseline = 1`) on first `/forecast` load so a fresh database always works immediately. The baseline scenario cannot be deleted (`is_baseline == 1` blocked server-side); cloning a scenario copies its events, rule overrides, and account growth rates atomically inside one `withImmediateTransaction`.

---

## 5. `/forecast` UI, Zero-JS SVG Chart & Routes (`src/Api/Forecast.hs`, `src/Api/View/Forecast.hs`)

1. **Navigation (`src/Api/Html.hs` & `frontend/ts/command-palette.ts`):** Add `"Forecast"` (`/forecast`) to the top `<nav>` bar in `pageShell` (`topNavLink`) and `ROUTES` in `frontend/ts/command-palette.ts`.
2. **Routes (`NamedRoutes ForecastRoutes` mounted at `"forecast" :> NamedRoutes ForecastRoutes`):**
   - `GET /forecast` (`?scenario=<id>&compare=<id>&horizon=3m|6m|12m|24m|5y|10y|20y`)
   - `POST /forecast/scenarios` — create blank or clone existing scenario (`cloneFromId`)
   - `POST /forecast/scenarios/:id/toggle-discretionary` — flip `exclude_discretionary`
   - `POST /forecast/scenarios/:id/delete` — delete non-baseline scenario
   - `POST /forecast/scenarios/:id/events` — add planned inflow, expense, or transfer event
   - `POST /forecast/scenarios/:id/events/:eventId/delete` — remove planned event
   - `POST /forecast/scenarios/:id/rates` — upsert per-account expected annual growth/interest rate (`%` input converted cleanly via integer parsing to `BasisPoints`, e.g. `"4.50"` → `450 bp`)
   - `POST /forecast/scenarios/:id/rule-overrides` — pause/resume or override amount for a Track E `RecurringRule` inside this scenario
3. **Middleware, Morphing & Atomicity:**
   - Every mutating `<form>` uses `Api.Html.hxPostForm_` (or `csrfForm_` with `hx-target="#forecast-content"` and `hx-swap="morph:outerHTML"`) with `pageOrFragmentWithStrip` progressive-enhancement fallback and `#accounts-strip` preservation.
   - `GET /forecast` and every post-mutation re-render execute inside a single `withConnEnv` / `Db.Forecast.loadForecastSnapshot` (`withReadTx`) across accounts, categories, assignments, transactions, recurring rules, and forecast scenario tables.
4. **Visuals on `/forecast`:**
   - **Scenario & Horizon Toolbar:** Scenario `<select>` switcher + optional `"Compare with"` `<select>` + horizon pills (`3m | 6m | 12m | 24m | 5y | 10y | 20y`) + `"Exclude discretionary subscriptions"` toggle + `"Clone scenario"` form.
   - **KPI Cards:**
     1. **Emergency Runway:** e.g. `4.3 months` (liquid on-budget cash ÷ Track E fixed-obligation baseline).
     2. **Lowest Projected Balance:** amount, account name, and month (`.banner.error` alert if `< €0`).
     3. **End-of-Horizon Net Worth:** projected net worth at horizon end (plus delta vs. Baseline when comparing).
     4. **Overdraft / Shortfall Warnings:** explicit count & list of any accounts `< €0` or categories with projected negative `available`.
   - **Zero-JS Continuation SVG Chart (`Api.Svg`):**
     - Left segment: trailing 6–12 months of historical `NetWorthPoint`s rendered as a solid line (`.chart-line-actual`).
     - Right segment: projected `pw.months` net-worth trajectory joined seamlessly at the current month, rendered as a dashed line (`.chart-line-projected`, `stroke-dasharray: 6 4`).
     - Optional comparison scenario rendered as a second dashed accent line (`.chart-line-compare`) when `?compare=` is selected.
     - Accessible `<title>` + `<desc>` + full copyable table directly below (monthly breakdown in `MonthlyRunway` mode; yearly snapshots in `MultiYearNetWorth` mode).

---

## 6. QuickCheck Invariants (`test/Domain/ProjectionSpec.hs`)

1. **Invariant F-1 (Zero-Rate Ledger Conservation):** With `scenario.accountRates = empty`, every projected month `pm` satisfies `pm.netWorth == sum pm.accountBalances` and `pm.interestEarned == zeroCents`.
2. **Invariant F-2 (Zero-Event Pure Carry):** With zero `RecurringRule`s, zero `ForecastEvent`s, and `0 bp` rates, `pm.budget` matches `Domain.Budget.rolloverMonths` with zero future activity.
3. **Invariant F-3 (Transfer Neutrality):** Adding any valid `PlannedTransfer` preserves `pm.netWorth` across every projected month (at `0 bp` or equal rates on both accounts).
4. **Invariant F-4 (Day-31 Clamping Total & Drift-Free):** For any `expectedDay ∈ [1..31]` across 240 consecutive months (including leap years), `clampDayInMonth` always produces a valid `Day` in the target month and never throws.
5. **Invariant F-5 (240-Month Compounding Overflow & Monotonicity Safety):** Over 240 months with bounded `Cents` and `agr.annualRateBp ∈ [0, 5000]` on non-negative balances (and no outflows), `pm.netWorth` is monotonically non-decreasing and never wraps negative from `Int64` overflow.
6. **Invariant F-6 (Emergency Runway Zero-Baseline Safety):** When `fixedObligationMonthlyBaseline <= 0`, `emergencyRunwayTenths == Nothing` (total, never division-by-zero).

### 6.1 Spec-First Concrete Assertions & Mutation Spot-Check (`GEMINI.md` §6)

Claude must implement tests covering these concrete positive, negative, and boundary cases (and include Red-Green failing output + a post-implementation mutation spot-check per `CLAUDE.md`):

1. **Pure Domain (`test/Domain/ProjectionSpec.hs`):**
   - *Positive Compounding:* `applyMonthlyGrowth` on `€10,000.00` (`1,000,000` cents) at `1200 bp` (`12.00%/yr`) returns `+€100.00` (`10,000` cents) and preserves sign on negative debt balances (`-€10,000.00` at `1200 bp` → `-€100.00`).
   - *Negative Smart Constructors & Boundaries:* `mkAccountGrowthRate` rejects `-5001 bp` and `+5001 bp` (`Left`); `mkForecastEvent` rejects `0` or negative cents, blank/control-char names, `endDate < startDate`, `PlannedTransfer` onto self (`counterpart == accountId`) or opposite budget status, and `PlannedExpense` onto a `Tracking` account.
   - *In-Flight Month Cut-Off:* With `today = 2026-12-10`, a `ForecastEvent` on day `5` of `2026-12` is **excluded** from `2026-12` projections, while day `15` is **included**.
2. **Persistence (`test/Db/ForecastSpec.hs` & `test/Db/QueryPlanSpec.hs`):**
   - *Positive:* `ensureBaselineScenario` is idempotent (calling twice leaves exactly 1 `is_baseline = 1` `"Baseline"` row); `cloneScenario` copies events, rule overrides, and account growth rates inside one `withWriteTx` and preserves independent edits afterward.
   - *Negative:* Deleting the baseline scenario fails (`Left CannotDeleteBaselineScenario`); inserting a duplicate scenario name fails (`Left DuplicateScenarioName`); adding a `PlannedExpense` onto an archived category or archived account fails (`Left ArchivedCategory` / `Left ArchivedAccount`) and rolls back cleanly; `QueryPlanSpec` asserts `idx_forecast_events_scenario_id` (`no SCAN forecast_events`).
3. **HTTP / UI / Security (`test/Api/ForecastSpec.hs` & `test/Api/SecuritySpec.hs`):**
   - *Positive:* `GET /forecast` seeds Baseline and returns `200` with `<svg`, `.chart-line-actual`, `.chart-line-projected`, `"Emergency Runway"`, and passes `assertCspClean`; `?compare=<id>` renders `.chart-line-compare`; `POST /forecast/scenarios` clones a scenario and returns `200` `#forecast-content` fragment for `HX-Request: true` (without duplicating `<nav>` or `#cmd-palette`).
   - *Negative / CSRF / Error Handling:* `POST /forecast/scenarios` without `_csrf`/`X-CSRF-Token` returns `403`; deleting Baseline, submitting `0.00` / `-5.00` event amount, `55.00%` (`5500 bp`) rate, or cross-budget transfer renders `400` `errorBanner` (never `500`) and leaves DB state unchanged.
4. **QuickCheck Lawfulness for New Non-Derived Instances (`CLAUDE.md`):**
   - Test `IdKey` (`toIntId . fromIntId == id`), `FromHttpApiData`/`ToHttpApiData` (`parseUrlPiece . toUrlPiece == Right`), and `FromField`/`ToField` / `TextEnum` round-trips for `ScenarioId`, `ForecastEventId`, and `ForecastCadence` (plus negative parse rejection).
5. **Required Mutation Spot-Checks:**
   - **Step F-1:** Temporarily break `idx_forecast_events_scenario_id` (or the `Today` cut-off comparison `>` → `>=`), confirm `stack test` fails loudly, and revert cleanly.
   - **Step F-2:** Temporarily remove a `.chart-line-projected` or CSRF check, confirm `stack test` fails loudly, and revert cleanly (and run `npm run build` so `static/frontend.sha256` stays valid).

---

## 7. Implementation Checklist (Two Atomic PR Steps)

- [x] **Step F-1 — Pure Domain + SQLite Persistence (`feat/track-f-step1-domain-and-db`):**
  - Add `ScenarioId` and `ForecastEventId` to `src/Domain/Id.hs` (re-exported in `Domain.Types`, `FromField`/`ToField` in `Db.Field`, `FromHttpApiData`/`ToHttpApiData` in `Api.Form`).
  - Implement `src/Domain/Projection.hs` + `test/Domain/ProjectionSpec.hs` (smart constructors + `HasField`, integer compounding, day-31 clamping via `Domain.Recurring.clampDayInMonth`, runway metric, `projectScenario`, `compareScenarios`, QuickCheck `F-1`..`F-6`, and §6.1.1 assertions).
  - Add `migrations/0007_forecast_scenarios.sql`, `src/Db/Forecast.hs` (`ReadTx`/`WriteTx`/`withWriteTxE`, single-snapshot `loadForecastSnapshot`), `test/Db/ForecastSpec.hs`, and `idx_forecast_events_scenario_id` in `test/Db/QueryPlanSpec.hs` (§6.1.2 assertions).
- [x] **Step F-2 — Routes, SVG Continuation Chart, Frontend & UI (`feat/track-f-step2-api-svg-and-ui`):**
  - Add `src/Api/Forecast.hs` (`NamedRoutes ForecastRoutes`, `ConnM`/`ActionM`), `src/Api/View/Forecast.hs` (`ForecastPageView`, `RecordWildCards`, `hxPostForm_`, `morph:outerHTML`), and continuation chart combinator in `src/Api/Svg.hs`.
  - Mount `ForecastApi` in `src/Api.hs`, add `"Forecast"` (`/forecast`) to `src/Api/Html.hs` `<nav>` and `frontend/ts/command-palette.ts`, add `.chart-line-*` styles in `frontend/css/` and rebuild via `npm run build` (`static/app.min.{js,css}` + `static/frontend.sha256`).
  - Add `test/Api/ForecastSpec.hs` + `/forecast` to `test/Api/SecuritySpec.hs` strict-CSP list (§6.1.3 assertions), run `stack test --fast --ghc-options="-Werror"` and `hlint src/ app/ test/`.

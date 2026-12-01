# Track F Engineering Specification — Future Projections, Cash-Flow Runway & Saved Scenarios (`/forecast`)

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Prerequisites:**
  - Track D (`/reports` — [`track-d-reporting-spec.md`](track-d-reporting-spec.md)): `Domain.Report.BasisPoints`, `NetWorthPoint`, `Api.Svg` zero-JS inline `<svg>` helpers.
  - Track E (`/recurring` — [`track-e-recurring-spec.md`](track-e-recurring-spec.md)): `Domain.Recurring.RecurringRule`, `is_fixed_obligation`, monthly fixed-obligation baseline & sinking-fund accruals.
  - Wave 3 (`AUDIT-29`–`AUDIT-35`, notably trigger-based `0005_schema_check_constraints.sql`), **Storage Decoupling Level 1** ([`storage-decoupling-level1-spec.md`](storage-decoupling-level1-spec.md)), Option B `Has*` `ReaderT`/`ExceptT` cleanup, and **Track UX** (`0006_ux_ordering_and_reconciled_at.sql`, [`phase-02-hardening-and-forecasting.md`](phase-02-hardening-and-forecasting.md)) so `Api.Forecast` is built directly against the opaque `Db.Handle` boundary, consolidated `<nav>`, and persistent Accounts Strip with zero `Database.SQLite.*` imports.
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
4. **Zero-JS charting & strict CSP (`style-src 'self'; script-src 'self'`):** Reuses `Api.Svg` presentation attributes + CSS classes in `/static/app.css` — zero inline `<style>`, zero `style="..."`, zero third-party JS charting libraries.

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

### 3.1 Core Types

```haskell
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
  | PlannedTransfer AccountId      -- ^ Counterpart account; requires matching budget status & /= feAccount
  deriving stock (Eq, Show)

data ForecastEvent = ForecastEvent
  { feId          :: ForecastEventId
  , feScenarioId  :: ScenarioId
  , feName        :: Text
  , feAccount     :: AccountId
  , feAction      :: ForecastAction
  , feAmount      :: Cents         -- ^ Strictly > 0 (sign derived from feAction)
  , feCadence     :: ForecastCadence
  , feStartDate   :: Day
  , feEndDate     :: Maybe Day     -- ^ Inclusive upper bound; ignored for ForecastOnce
  , feExpectedDay :: Int           -- ^ 1..31, clamped per month via fromGregorian
  } deriving stock (Eq, Show)

data ForecastRuleOverride
  = PauseRule
  | OverrideAmount Cents           -- ^ Strictly > 0
  deriving stock (Eq, Show)

data AccountGrowthRate = AccountGrowthRate
  { agrAccountId    :: AccountId
  , agrAnnualRateBp :: BasisPoints -- ^ Bounded [-5000, 5000] (-50.00% .. +50.00%/yr)
  } deriving stock (Eq, Show)

data ForecastScenario = ForecastScenario
  { fsId                  :: ScenarioId
  , fsName                :: Text
  , fsIsBaseline          :: Bool
  , fsExcludeDiscretionary :: Bool -- ^ When True, pauses Track E rules where is_fixed_obligation == False
  , fsEvents              :: [ForecastEvent]
  , fsRuleOverrides       :: Map RecurringRuleId ForecastRuleOverride
  , fsAccountRates        :: Map AccountId BasisPoints
  } deriving stock (Eq, Show)
```

### 3.2 Projection Output & Scenario Comparison

```haskell
data ProjectedMonth = ProjectedMonth
  { pmMonth             :: YearMonth
  , pmAccountBalances   :: Map AccountId Cents
  , pmOnBudgetCash      :: Cents
  , pmTrackingAssets    :: Cents
  , pmTrackingDebts     :: Cents
  , pmNetWorth          :: Cents
  , pmInterestEarned    :: Cents            -- ^ Total integer compounding delta applied this month
  , pmBudget            :: MonthlyBudget    -- ^ Reuses Domain.Budget.rolloverCategoryMonth
  , pmOverdraftAccounts :: [AccountId]      -- ^ Accounts whose ending balance < zeroCents
  , pmShortfallCats     :: [CategoryId]     -- ^ Categories that went < zeroCents before rollover reset
  } deriving stock (Eq, Show)

data ProjectedWorld = ProjectedWorld
  { pwStartMonth           :: YearMonth
  , pwMonths               :: [ProjectedMonth]
  , pwLowestAccountBalance :: Maybe (AccountId, YearMonth, Cents)
  , pwEmergencyRunwayTenths :: Maybe Int    -- ^ e.g. Just 43 == "4.3 months"; Nothing if baseline <= 0
  , pwEndNetWorth          :: Cents
  , pwOverdraftMonths      :: Int
  , pwCategoryShortfalls   :: Int
  } deriving stock (Eq, Show)

data ScenarioDiff = ScenarioDiff
  { sdEndNetWorthDelta      :: Cents        -- ^ compareWorld.pwEndNetWorth - baseWorld.pwEndNetWorth
  , sdLowestBalanceDelta    :: Maybe Cents
  , sdRunwayTenthsDelta     :: Maybe Int
  , sdMonthlyNetWorthDeltas :: [(YearMonth, Cents)]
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
3. **Day-31 Clamping (`clampDayInMonth`):**
   - Given `YearMonth (y, m)` and `expectedDay :: Int` (`1..31`), compute `fromGregorian (fromIntegral y) m (min expectedDay (gregorianMonthLength (fromIntegral y) m))` — e.g. `31` → Jan 31, Feb 28/29, Mar 31 without calendar drift or exceptions.
4. **In-Flight Month Cut-Off (`projectFromDay :: Day`):**
   - For the **current calendar month**, only scheduled/forecast events whose clamped date is **`> today`** (strictly in the remaining days of the current month) are synthesized, preventing double-counting of bills/paychecks that already posted on or before `today` (plus Track E's `Paid` match check for the current month!).
   - For future months (`m > dayToYearMonth today`), all active events/rules falling in `m` are synthesized and folded forward via `Domain.Budget.rolloverCategoryMonth` / `rolloverMonths`.
5. **Tracking Transfer Rule (`PlannedTransfer`):**
   - Matches Track D (`track-d-reporting-spec.md` §2.3) and `DECISIONS.md` §3: `PlannedTransfer` preserves `sameBudgetStatus` between `feAccount` and counterpart `AccountId`. To model regular contributions from On-Budget Checking into a Tracking Brokerage/Investment account, emit a `PlannedExpense` (e.g. category `"Investments"`) on Checking alongside a paired `PlannedInflow` on Brokerage (or offer a single convenience form action in `Api.Forecast` that creates both paired `ForecastEvent`s!).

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

## 5. `/forecast` UI, Zero-JS SVG Chart & Routes (`src/Api/Forecast.hs`)

1. **Navigation (`src/Api/Html.hs`):** Add `"Forecast"` (`/forecast`) to the top `<nav>` bar in `page`.
2. **Routes:**
   - `GET /forecast` (`?scenario=<id>&compare=<id>&horizon=3m|6m|12m|24m|5y|10y|20y`)
   - `POST /forecast/scenarios` — create blank or clone existing scenario (`cloneFromId`)
   - `POST /forecast/scenarios/:id/toggle-discretionary` — flip `exclude_discretionary`
   - `POST /forecast/scenarios/:id/delete` — delete non-baseline scenario
   - `POST /forecast/scenarios/:id/events` — add planned inflow, expense, or transfer event
   - `POST /forecast/scenarios/:id/events/:eventId/delete` — remove planned event
   - `POST /forecast/scenarios/:id/rates` — upsert per-account expected annual growth/interest rate (`%` input converted cleanly via integer parsing to `BasisPoints`, e.g. `"4.50"` → `450 bp`)
   - `POST /forecast/scenarios/:id/rule-overrides` — pause/resume or override amount for a Track E `RecurringRule` inside this scenario
3. **Middleware & Atomicity:**
   - Every mutating `<form>` uses `Api.Html.csrfForm_` + HTMX targeting `#forecast-content` (`hx-swap="outerHTML"`) with `pageOrFragment` progressive-enhancement fallback.
   - `GET /forecast` uses one `withConn` + `withReadSnapshot` across accounts, categories, assignments, transactions, recurring rules, and forecast scenario tables.
4. **Visuals on `/forecast`:**
   - **Scenario & Horizon Toolbar:** Scenario `<select>` switcher + optional `"Compare with"` `<select>` + horizon pills (`3m | 6m | 12m | 24m | 5y | 10y | 20y`) + `"Exclude discretionary subscriptions"` toggle + `"Clone scenario"` form.
   - **KPI Cards:**
     1. **Emergency Runway:** e.g. `4.3 months` (liquid on-budget cash ÷ Track E fixed-obligation baseline).
     2. **Lowest Projected Balance:** amount, account name, and month (`.banner.error` alert if `< €0`).
     3. **End-of-Horizon Net Worth:** projected net worth at horizon end (plus delta vs. Baseline when comparing).
     4. **Overdraft / Shortfall Warnings:** explicit count & list of any accounts `< €0` or categories with projected negative `available`.
   - **Zero-JS Continuation SVG Chart (`Api.Svg`):**
     - Left segment: trailing 6–12 months of historical `NetWorthPoint`s rendered as a solid line (`.chart-line-actual`).
     - Right segment: projected `pwMonths` net-worth trajectory joined seamlessly at the current month, rendered as a dashed line (`.chart-line-projected`, `stroke-dasharray: 6 4`).
     - Optional comparison scenario rendered as a second dashed accent line (`.chart-line-compare`) when `?compare=` is selected.
     - Accessible `<title>` + `<desc>` + full copyable table directly below (monthly breakdown in `MonthlyRunway` mode; yearly snapshots in `MultiYearNetWorth` mode).

---

## 6. QuickCheck Invariants (`test/Domain/ProjectionSpec.hs`)

1. **Invariant F-1 (Zero-Rate Ledger Conservation):** With `fsAccountRates = empty`, every projected month satisfies `pmNetWorth == sum pmAccountBalances` and `pmInterestEarned == zeroCents`.
2. **Invariant F-2 (Zero-Event Pure Carry):** With zero `RecurringRule`s, zero `ForecastEvent`s, and `0 bp` rates, `pmBudget` matches `Domain.Budget.rolloverMonths` with zero future activity.
3. **Invariant F-3 (Transfer Neutrality):** Adding any valid `PlannedTransfer` preserves `pmNetWorth` across every projected month (at `0 bp` or equal rates on both accounts).
4. **Invariant F-4 (Day-31 Clamping Total & Drift-Free):** For any `expectedDay ∈ [1..31]` across 240 consecutive months (including leap years), `clampDayInMonth` always produces a valid `Day` in the target month and never throws.
5. **Invariant F-5 (240-Month Compounding Overflow & Monotonicity Safety):** Over 240 months with bounded `Cents` and `agrAnnualRateBp ∈ [0, 5000]` on non-negative balances (and no outflows), `pmNetWorth` is monotonically non-decreasing and never wraps negative from `Int64` overflow.
6. **Invariant F-6 (Emergency Runway Zero-Baseline Safety):** When `fixedObligationMonthlyBaseline <= 0`, `pwEmergencyRunwayTenths == Nothing` (total, never division-by-zero).

---

## 7. Implementation Checklist

- [ ] **Step F-1 — Pure `src/Domain/Projection.hs` + `test/Domain/ProjectionSpec.hs`:** Implement scenario/event/rate/diff types, integer compounding, day-31 clamping, runway metric, `projectScenario`, `compareScenarios`, and QuickCheck invariants `F-1`..`F-6`. Zero `IO`, zero `Double`/`Float`.
- [ ] **Step F-2 — Migration & Persistence (`migrations/0007_forecast_scenarios.sql`, `src/Db/Forecast.hs`, `test/Db/ForecastSpec.hs`):** Schema constraints, `ensureBaselineScenario`, scenario cloning inside `withImmediateTransaction`, CRUD for events/overrides/rates, and cascade/constraint tests.
- [ ] **Step F-3 — Routes, SVG Continuation Chart & UI (`src/Api/Forecast.hs`, `src/Api.hs`, `src/Api/Html.hs`, `static/app.css`, `test/Api/ForecastSpec.hs`):** Dual-mode `/forecast` (`3m..24m` + `5y..20y`), comparison mode, Track E discretionary toggle, strict CSP SVG chart, and full `hspec-wai` + CSRF tests.
- [ ] **Step F-4 — Audit & Docs Sync:** Run `stack test --fast --ghc-options="-Werror"` and `hlint src app test`; Carbon audits and syncs `ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, `docs/onboarding/README.md`, and `docs/handoffs/YYYY-MM-DD-phase-02-track-f.md`.

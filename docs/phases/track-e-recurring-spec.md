# Track E Engineering Specification — Recurring Obligations & Sinking Funds (`/recurring`)

- **Date:** 2026-11-30
- **Status:** **Complete** (Implemented in `311b299`; Audited in [`2026-11-30-post-track-e-audit.md`](../reviews/2026-11-30-post-track-e-audit.md))
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Prerequisites:**
  - Track D (`8395816` — `Domain.Report`, `Api.Svg`, `Api.Money.basisPointsToPercentText`)
- **Downstream Consumer:**
  - Track F ([`track-f-projections-spec.md`](track-f-projections-spec.md) — consumes `RecurringRule`, `RecurringRuleId`, `rrIsFixedObligation`, `fixedObligationMonthlyBaseline`, `clampDayInMonth`, and `migrations/0004_recurring_rules.sql`)
- **Related Decisions:** [`DECISIONS.md` §§3–5, §7–8, §10–13](../../DECISIONS.md), [`docs/phases/phase-02-hardening-and-forecasting.md`](phase-02-hardening-and-forecasting.md)

---

## 1. Architectural Principles & Core Design

1. **Orthogonal schedule vs. natural envelope placement:**
   Bucktracker decouples *how often and how mandatory a recurring charge is* (`recurring_rules`) from *which area of life the money is spent on* (`categories`). Every `RecurringRule` points to a natural topical budget category (e.g., *Netflix* → **Entertainment**, *Basic-Fit* → **Sport**, *Rent* / *Vattenfall* → **Housing / Utilities**, *Zorgverzekering* → **Health**), while carrying an explicit `is_fixed_obligation :: Bool` flag distinguishing non-negotiable baseline survival bills (`True`) from discretionary cancellable subscriptions (`False`).
2. **Real ledger stays clean (`DECISIONS.md` §10):**
   `recurring_rules` lives strictly outside `transactions` and `transaction_lines`. No phantom or pre-filled future transactions are ever inserted into the ledger. One-click **Fund Recurring** writes only ordinary `assignments` rows through `Db.Assignment.setAssignment` inside a single `withImmediateTransaction` — zero special cases in `Domain.Budget`'s 5 invariants.
3. **100% integer arithmetic — zero `Double`/`Float`, zero new Cabal deps:**
   All money math stays in `Cents` (`Int64`) with widening to `Integer` for weighted pro-rata sums, and remainder-safe `Domain.Types.splitEvenly` for per-cycle sinking-fund accruals.
4. **Strict CSP & Progressive Enhancement:**
   Zero inline `<style>`, zero `style="..."`, zero inline JS; every mutating form uses `Api.Html.csrfForm_` with `303 See Other` PRG redirects (or HTMX `pageOrFragment`). Semantic status badge classes live in `/static/app.css`.

---

## 2. Database Migration (`migrations/0004_recurring_rules.sql`)

```sql
PRAGMA foreign_keys = ON;

CREATE TABLE recurring_rules (
    id                  INTEGER PRIMARY KEY AUTOINCREMENT,
    name                TEXT NOT NULL CHECK (length(trim(name)) > 0),
    payee_match         TEXT NOT NULL CHECK (length(trim(payee_match)) > 0),
    target_category_id  INTEGER NOT NULL REFERENCES categories(id) ON DELETE RESTRICT,
    amount              INTEGER NOT NULL CHECK (amount > 0),
    cadence             TEXT NOT NULL CHECK (cadence IN ('monthly', 'quarterly', 'annual')),
    expected_day        INTEGER NOT NULL CHECK (expected_day BETWEEN 1 AND 31),
    anchor_month        INTEGER CHECK (
        (cadence = 'monthly' AND anchor_month IS NULL)
        OR (cadence IN ('quarterly', 'annual') AND anchor_month BETWEEN 1 AND 12)
    ),
    is_fixed_obligation INTEGER NOT NULL CHECK (is_fixed_obligation IN (0, 1)),
    archived_at         TEXT
);

CREATE INDEX idx_recurring_rules_active_cat
    ON recurring_rules (archived_at, target_category_id);
```

- **Notes:**
  - `migrations/0004_recurring_rules.sql` must be numbered `0004` so `AUDIT-32`'s `0005_schema_check_constraints.sql` and Track F's `0006_forecast_scenarios.sql` (`FOREIGN KEY (recurring_rule_id) REFERENCES recurring_rules (id)`) follow cleanly in sequence.
  - `ON DELETE RESTRICT` matches Bucktracker's two-way soft-archive rule (`DECISIONS.md` §7): rules are archived/unarchived via `archived_at`, never hard-deleted.

---

## 3. Domain Model & Pure Math

### 3.1 `src/Domain/Types.hs` Additions

Add and export (and re-export via `src/Domain.hs`):

```haskell
newtype RecurringRuleId = RecurringRuleId Int64
  deriving stock (Eq, Ord, Show)

data RecurringCadence
  = CadenceMonthly
  | CadenceQuarterly
  | CadenceAnnual
  deriving stock (Eq, Ord, Show, Enum, Bounded)

cadenceToText :: RecurringCadence -> Text
cadenceToText CadenceMonthly   = "monthly"
cadenceToText CadenceQuarterly = "quarterly"
cadenceToText CadenceAnnual    = "annual"

cadenceFromText :: Text -> Maybe RecurringCadence
cadenceFromText "monthly"   = Just CadenceMonthly
cadenceFromText "quarterly" = Just CadenceQuarterly
cadenceFromText "annual"    = Just CadenceAnnual
cadenceFromText _           = Nothing
```

### 3.2 `src/Domain/Error.hs` Additions

Add structural constructors:

```haskell
  | RecurringAmountMustBePositive
  | InvalidExpectedDay Int
  | InvalidAnchorMonth (Maybe Int)
  | ArchivedTargetCategory
```

### 3.3 `src/Domain/Recurring.hs` (Pure Module — Zero `IO`, Zero `Db`, Zero `Api`)

Export `Domain.Recurring` from `src/Domain.hs` as well.

#### Types & Smart Constructor (`DECISIONS.md` §8 M-10)

```haskell
data RecurringRule = RecurringRule
  { rrId                :: RecurringRuleId
  , rrName              :: Text
  , rrPayeeMatch        :: Text
  , rrCategoryId        :: CategoryId
  , rrAmount            :: Cents             -- ^ Strictly > zeroCents
  , rrCadence           :: RecurringCadence
  , rrExpectedDay       :: Int               -- ^ 1..31
  , rrAnchorMonth       :: Maybe Int         -- ^ Nothing for Monthly; Just 1..12 for Quarterly/Annual
  , rrIsFixedObligation :: Bool
  , rrArchivedAt        :: Maybe UTCTime
  } deriving stock (Eq, Show)

-- | Validates raw form/service inputs before creating or updating a rule.
-- Trims name and payeeMatch via 'nonEmptyName'.
validateRecurringInputs
  :: Text            -- ^ name
  -> Text            -- ^ payee_match
  -> Cents           -- ^ amount (> 0)
  -> RecurringCadence
  -> Int             -- ^ expected_day (1..31)
  -> Maybe Int       -- ^ anchor_month (Nothing iff Monthly; Just 1..12 otherwise)
  -> Either DomainError (Text, Text)
validateRecurringInputs rawName rawPayee amt cadence day mAnchor = do
  validName <- nonEmptyName "recurring rule" rawName
  validPayee <- nonEmptyName "payee match" rawPayee
  when (amt <= zeroCents) (Left RecurringAmountMustBePositive)
  when (day < 1 || day > 31) (Left (InvalidExpectedDay day))
  case (cadence, mAnchor) of
    (CadenceMonthly, Nothing) -> pure ()
    (CadenceQuarterly, Just m) | m >= 1 && m <= 12 -> pure ()
    (CadenceAnnual, Just m)    | m >= 1 && m <= 12 -> pure ()
    _ -> Left (InvalidAnchorMonth mAnchor)
  pure (validName, validPayee)

mkRecurringRule
  :: RecurringRuleId
  -> Text
  -> Text
  -> CategoryId
  -> Cents
  -> RecurringCadence
  -> Int
  -> Maybe Int
  -> Bool
  -> Either DomainError RecurringRule

unsafeReconstructRecurringRule
  :: RecurringRuleId
  -> Text
  -> Text
  -> CategoryId
  -> Cents
  -> RecurringCadence
  -> Int
  -> Maybe Int
  -> Bool
  -> Maybe UTCTime
  -> RecurringRule

isArchivedRecurringRule :: RecurringRule -> Bool
isArchivedRecurringRule = isJust . rrArchivedAt
```

#### Date Clamping, Due Months & Cycle-Exact Sinking-Fund Accruals

```haskell
-- | Clamps an expected day (1..31) to the target calendar month length
-- (e.g. day 31 -> Jan 31, Feb 28/29, Mar 31). Also reused by Track F.
clampDayInMonth :: YearMonth -> Int -> Day
clampDayInMonth ym expectedDay =
  let y = fromIntegral (ymYear ym)
      m = ymMonth ym
      clamped = min (max 1 expectedDay) (gregorianMonthLength y m)
  in fromGregorian y m clamped

-- | Number of months per billing cycle (1, 3, or 12).
cadencePeriodMonths :: RecurringCadence -> Int
cadencePeriodMonths CadenceMonthly   = 1
cadencePeriodMonths CadenceQuarterly = 3
cadencePeriodMonths CadenceAnnual    = 12

-- | Whether a rule's bill falls due in @ym@.
isDueInMonth :: RecurringRule -> YearMonth -> Bool
isDueInMonth r ym = case (rrCadence r, rrAnchorMonth r) of
  (CadenceMonthly, _)       -> True
  (CadenceQuarterly, Just a) -> (ymMonth ym - a) `mod` 3 == 0
  (CadenceAnnual, Just a)    -> ymMonth ym == a
  _                          -> False

-- | Exact remainder-safe sinking-fund accrual for @ym@.
-- Uses 'Domain.Types.splitEvenly' over the n-month billing cycle ending on
-- the due month so remainder cents accrue early in the cycle and EVERY
-- n consecutive months sum to exact 'rrAmount r' (never 1-2 cents short!).
monthlyAccrualForMonth :: RecurringRule -> YearMonth -> Cents
monthlyAccrualForMonth r _
  | isArchivedRecurringRule r = zeroCents
monthlyAccrualForMonth r ym = case rrCadence r of
  CadenceMonthly   -> rrAmount r
  CadenceQuarterly -> cycleSlice 3 (fromMaybe 1 (rrAnchorMonth r))
  CadenceAnnual    -> cycleSlice 12 (fromMaybe 1 (rrAnchorMonth r))
  where
    cycleSlice n anchor =
      let idx = (ymMonth ym - anchor - 1) `mod` n
          parts = NE.toList (splitEvenly (rrAmount r) n)
      in fromMaybe zeroCents (listToMaybe (drop idx parts))
```

*(Trace check for `CadenceQuarterly`, `anchor = 1`, due Jan/Apr/Jul/Oct: after Jan is paid, Feb has `idx = (2 - 1 - 1) mod 3 = 0`, Mar has `idx = 1`, Apr has `idx = 2`; `splitEvenly (€100.00) 3` yields `[€33.34, €33.33, €33.33]` so Feb+Mar+Apr = exact `€100.00` by the due month.)*

#### Month-Independent Baseline Totals (Consumed by Track F)

```haskell
-- | Sum of normalized monthly rates across all ACTIVE rules matching @predicate@.
-- Exact ceiling integer division: @ceil((12 * sumMonthly + 4 * sumQuarterly + sumAnnual) / 12)@.
-- Ceiling avoids rounding a fractional obligation downward (important for
-- Track F's emergency runway denominator), and dividing once across the pooled
-- integer total avoids N-rule per-item rounding drift.
baselineMonthlyAmount :: (RecurringRule -> Bool) -> [RecurringRule] -> Cents
baselineMonthlyAmount predFn rules =
  let activeMatching = [r | r <- rules, not (isArchivedRecurringRule r), predFn r]
      weightedSum :: Integer
      weightedSum = sum
        [ toInteger (centsValue (rrAmount r)) * weight (rrCadence r)
        | r <- activeMatching
        ]
      weight CadenceMonthly   = 12
      weight CadenceQuarterly = 4
      weight CadenceAnnual    = 1
  in cents (fromIntegral ((weightedSum + 11) `quot` 12))

fixedObligationMonthlyBaseline :: [RecurringRule] -> Cents
fixedObligationMonthlyBaseline = baselineMonthlyAmount rrIsFixedObligation

discretionaryMonthlyBaseline :: [RecurringRule] -> Cents
discretionaryMonthlyBaseline = baselineMonthlyAmount (not . rrIsFixedObligation)
```

#### Monthly Status Evaluation & One-Click Funding Plan

```haskell
data RecurringStatus
  = StatusPaid     -- ^ Matching outflow already posted in target category during @ym@
  | StatusFunded   -- ^ Category cmAssigned >= sum of accruals targeting that category in @ym@
  | StatusDue      -- ^ Unpaid and category cmAssigned < category accrual requirement
  deriving stock (Eq, Ord, Show)

data RecurringRuleView = RecurringRuleView
  { rrvRule           :: RecurringRule
  , rrvMonthlyAccrual :: Cents
  , rrvDueDate        :: Maybe Day        -- ^ 'Just (clampDayInMonth ym day)' iff 'isDueInMonth'
  , rrvStatus         :: RecurringStatus
  } deriving stock (Eq, Show)

data RecurringMonthSummary = RecurringMonthSummary
  { rmsMonth                 :: YearMonth
  , rmsFixedBaseline         :: Cents     -- ^ fixedObligationMonthlyBaseline (normalized)
  , rmsDiscretionaryBaseline :: Cents     -- ^ discretionaryMonthlyBaseline (normalized)
  , rmsCombinedBaseline      :: Cents     -- ^ fixed + discretionary (or sum of accruals)
  , rmsTotalAccrualThisMonth :: Cents     -- ^ Exact sum of 'monthlyAccrualForMonth' in @ym@
  , rmsRemainingUnfunded     :: Cents     -- ^ Sum over categories of max 0 (reqAccrual - cmAssigned)
  , rmsFixedRules            :: [RecurringRuleView]
  , rmsDiscretionaryRules    :: [RecurringRuleView]
  } deriving stock (Eq, Show)

data FundMode
  = FundFixedOnly
  | FundAll
  deriving stock (Eq, Show)
```

Exact rules for `evaluateRecurringMonth` and `computeFundingPlan`:

1. **`StatusPaid` deterministic matching (zero extra columns on `transactions`):**
   A rule `r` is `StatusPaid` in `ym` if there exists any `Transaction` `tx` with `dayToYearMonth (txDate tx) == ym` containing at least one `Categorized` `TransactionLine` `tl` with:
   - `tlCategory tl == rrCategoryId r`, AND
   - `tlAmount tl < zeroCents` (strictly an outflow — refunds must never count as paying the bill!), AND
   - `Text.toCaseFold (rrPayeeMatch r)` is an infix (`Text.isInfixOf`) of `Text.toCaseFold (txPayee tx)` (after `not (Text.null (rrPayeeMatch r))`, guaranteed by `validateRecurringInputs`).
2. **`StatusFunded` vs `StatusDue` (multi-rule category aggregation):**
   For each `CategoryId`, compute:
   - `categoryRequired ym cid = sum [monthlyAccrualForMonth r ym | r <- activeRules, rrCategoryId r == cid]`
   - Look up `cmAssigned` for `(cid, ym)` from `MonthlyBudget` (default `zeroCents`).
   - An unpaid active rule in `cid` is `StatusFunded` iff `cmAssigned >= categoryRequired ym cid`; otherwise `StatusDue`.
   - `rmsRemainingUnfunded = sum [cents (max 0 (centsValue req - centsValue assigned)) | (cid, req) <- Map.toList categoryRequiredMap, let assigned = Map.findWithDefault zeroCents cid assignedMap]` (note: when `categoryRequired == zeroCents`, term is `0`).
3. **`computeFundingPlan :: YearMonth -> FundMode -> [RecurringRule] -> [Category] -> [Assignment] -> Map CategoryId Cents`:**
   - Filter `activeCatIds = Set.fromList [catId c | c <- cats, not (isArchivedCategory c)]`.
   - Filter rules matching `not (isArchivedRecurringRule r)`, `Set.member (rrCategoryId r) activeCatIds`, and `case mode of FundFixedOnly -> rrIsFixedObligation r; FundAll -> True`.
   - Group by `rrCategoryId r`, summing `monthlyAccrualForMonth r ym` into `requiredByCat :: Map CategoryId Cents`.
   - Look up current `assigned` in `ym` from `[Assignment]` (`existingAssigned :: Map CategoryId Cents`).
   - Emit `Map CategoryId Cents` mapping `cid -> req` **only for entries where `existing < req`**.
   - **Properties guaranteed by construction:**
     - Never lowers an existing higher assignment (`existing > req` is untouched!).
     - Idempotent: calling `computeFundingPlan` after applying its output returns `Map.empty`.
     - Handles multiple rules targeting the same category automatically by summing accruals per `CategoryId`.

---

## 4. Persistence Layer (`src/Db/Field.hs`, `src/Db/Recurring.hs`)

### 4.1 `src/Db/Field.hs`

Add `ToField`/`FromField` orphan instances (next to `AccountType`/`TransactionStatus`):

- `RecurringRuleId` (wraps `Int64`)
- `RecurringCadence` (`SQLText . cadenceToText` / `parseTextField "RecurringCadence" cadenceFromText`)

### 4.2 `src/Db/Recurring.hs`

Export:

```haskell
listRecurringRules   :: Connection -> IO [RecurringRule]
getRecurringRule     :: Connection -> RecurringRuleId -> IO (Maybe RecurringRule)
insertRecurringRule  :: Connection -> Text -> Text -> CategoryId -> Cents -> RecurringCadence -> Int -> Maybe Int -> Bool -> IO (Either DomainError RecurringRule)
updateRecurringRule  :: Connection -> RecurringRuleId -> Text -> Text -> CategoryId -> Cents -> RecurringCadence -> Int -> Maybe Int -> Bool -> IO (Either DomainError (Maybe RecurringRule))
archiveRecurringRule :: Connection -> RecurringRuleId -> IO ()
unarchiveRecurringRule :: Connection -> RecurringRuleId -> IO ()
applyFundingPlan     :: Connection -> YearMonth -> FundMode -> IO Int
```

Implementation requirements:

1. `FromRow RecurringRule`: `unsafeReconstructRecurringRule <$> field <*> field <*> field <*> field <*> field <*> field <*> field <*> field <*> field <*> field` (where `is_fixed_obligation` `INTEGER` maps via SQLite `Bool` `FromField`/`ToField` `0`/`1`, matching `Account` / `Domain.Account`).
2. **Archived-category guard:** Both `insertRecurringRule` and `updateRecurringRule` validate inputs via `validateRecurringInputs`, then look up the target `Category` (via `listCategories` or `SELECT id, group_id, name, archived_at FROM categories WHERE id = ?`) inside `withImmediateTransaction conn` (for `updateRecurringRule` and `applyFundingPlan`, avoiding TOCTOU races). If target category is missing or `isArchivedCategory`, return `Left ArchivedTargetCategory`.
3. `updateRecurringRule`: updates all mutable rule fields (`name`, `payee_match`, `target_category_id`, `amount`, `cadence`, `expected_day`, `anchor_month`, `is_fixed_obligation`) `WHERE id = ?`; returns `Right Nothing` if `changes conn == 0` (matching `Db.Account`/`Db.Transaction` 404 pattern).
4. `archiveRecurringRule` / `unarchiveRecurringRule`: idempotent `AND archived_at IS NULL` / `AND archived_at IS NOT NULL`, matching `Db.Category.archiveCategory` (`getCurrentTime`).
5. **`applyFundingPlan conn ym mode`:**
   - Wraps the entire read-compute-write in `withImmediateTransaction conn`.
   - Reads `listRecurringRules conn`, `Db.Category.listCategories conn`, `Db.Assignment.listAssignmentsForMonth conn ym`.
   - Computes `plan = computeFundingPlan ym mode rules cats assigns`.
   - Calls `Db.Assignment.setAssignment conn cid ym reqAmt` for every `(cid, reqAmt)` in `Map.toList plan`.
   - Returns `Map.size plan` (count of categories updated — `0` on an idempotent second click).

---

## 5. HTTP Routes, Handlers & UI (`src/Api/Recurring.hs`, `src/Api.hs`, `src/Api/Html.hs`, `static/app.css`)

### 5.1 Routes & Navigation

1. Add `<li><a href="/recurring">Recurring</a></li>` in [`src/Api/Html.hs`](../../src/Api/Html.hs) `page` `<nav>` (between `"Budget"` and `"Reports"` or `"Transactions"` and `"Import"` — keep nav crisp on one line).
2. Wire `RecurringApi` into `RootApi` / `server` in [`src/Api.hs`](../../src/Api.hs):

```haskell
type RecurringApi =
  "recurring"
    :> QueryParam "month" Text
    :> QueryParam "funded" Int
    :> Get '[HTML] (Html ())
    :<|> "recurring" :> ReqBody '[FormUrlEncoded] RecurringRuleForm :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" Int64 :> "edit" :> ReqBody '[FormUrlEncoded] RecurringRuleForm :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" Int64 :> "archive" :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" Int64 :> "unarchive" :> Post '[HTML] (Html ())
    :<|> "recurring" :> "fund" :> ReqBody '[FormUrlEncoded] FundRecurringForm :> Post '[HTML] (Html ())
```

### 5.2 Forms & Parsing Rules

- `RecurringRuleForm`:
  - `rfName :: Text`
  - `rfPayeeMatch :: Maybe Text` — if absent or whitespace-only after strip, default to `rfName` before validation so users don't have to re-type simple names like `"Netflix"`.
  - `rfCategoryId :: Int64` — must be an active (unarchived) category.
  - `rfAmount :: Text` — parsed via `Api.Money.parsePositiveEuros`.
  - `rfCadence :: Text` — parsed via `cadenceFromText` (`"monthly" | "quarterly" | "annual"`).
  - `rfExpectedDay :: Int` — bounded `[1..31]`.
  - `rfAnchorMonth :: Maybe Text` — if `cadence == CadenceMonthly`, normalize to `Nothing`; for `Quarterly`/`Annual`, parse `1..12` decimal (defaulting or returning clear 400 validation error if missing/invalid).
  - `rfIsFixed :: Maybe Text` — checkbox present (`Just _`) → `True`, absent (`Nothing`) → `False`! *(Remember standard HTML checkbox `FromForm` semantics: unchecked checkboxes submit no key, so `Maybe Text` avoids `400` parse failure on unchecked!)*
- `FundRecurringForm`:
  - `frfMonth :: Text` (`YYYY-MM`, validated with `parseYearMonth` — fallback `400` if invalid)
  - `frfMode :: Text` (`"fixed"` → `FundFixedOnly`, `"all"` → `FundAll`, anything else → `400`).

### 5.3 Handlers & Views

1. **`GET /recurring?month=YYYY-MM&funded=N`:**
   - Parses optional `month` via `parseYearMonth`, defaulting to `dayToYearMonth <$> localToday` (note: match `Api.Budget` — if malformed query param, fall back to current month).
   - Inside **one `withConn` + `withReadSnapshot`**, loads `listRecurringRules`, `listCategories`, `listCategoryGroups`, `listAllAssignments`, `listAllTransactions`.
   - Computes `mb = budgetFor ym allCats allAssigns allTxs` (via `Domain.Budget.monthsThrough` / `rolloverMonths` + `budgetFor`) and `rms = evaluateRecurringMonth ym rules mb allTxs`.
   - Renders:
     - **Month switcher** (`<- Prev | YYYY-MM | Next ->`, matching `/budget` and `/reports`).
     - Optional `successBanner` when `funded` query param is `Just n` (`"Funded N categories for YYYY-MM"` when `n > 0`, or `"All recurring categories already funded for YYYY-MM"` when `n == 0`).
     - **4 KPI Summary Cards** (`.kpi-grid` / `.kpi-card`):
       1. *Fixed Obligations / mo* (`rmsFixedBaseline`)
       2. *Discretionary / mo* (`rmsDiscretionaryBaseline`)
       3. *Combined Recurring / mo* (`rmsFixedBaseline <> rmsDiscretionaryBaseline`)
       4. *Remaining Unfunded (YYYY-MM)* (`rmsRemainingUnfunded`)
     - **One-Click Funding Toolbar:** two separate `csrfForm_` POST forms to `/recurring/fund` (`mode = "fixed"` → `"Fund Fixed Obligations"`, `mode = "all"` → `"Fund All Recurring"`), both carrying hidden `month`.
     - **Add Recurring Rule Form** (`csrfForm_` POST `/recurring`), active category `<select>` only (never showing archived categories!).
     - **Two Active Rule Tables** (*Fixed Obligations* and *Discretionary Subscriptions*), each row showing:
       - `Name` (and subtle `payee_match` subtitle if different from `Name`), `Category`, `Cadence` (`Monthly · day 1`, `Quarterly · Apr, Jul...`, `Annual · Dec 15`), `Cycle Amount`, `Monthly Accrual`, `Status` badge (`.badge-paid`, `.badge-funded`, `.badge-due`), and Actions (`<details><summary role="button" class="outline secondary">Edit</summary>...` + Archive `csrfForm_`).
     - **Archived Rules Section** (collapsible `<details>` when non-empty) with Unarchive `csrfForm_` buttons.
2. **PRG Redirects & Errors:**
   - All valid `POST` mutations redirect (`err303` with `Location: /recurring?month=...` — and `&funded=N` after `/recurring/fund`).
   - Invalid form input, `DomainError`, or missing rule id returns `err400` / `err404` rendered via `errorBanner` inside `page` (never `500`, matching `Api.Accounts` / `Api.Categories`).

### 5.4 `static/app.css` Additions

Add pure CSS token badge classes (no inline `style=` anywhere):

```css
.badge-status {
  display: inline-block;
  padding: 0.15rem 0.5rem;
  border-radius: var(--pico-border-radius);
  font-size: 0.78rem;
  font-weight: 600;
}
.badge-paid {
  background-color: color-mix(in oklab, var(--pico-ins-color) 18%, transparent);
  color: var(--pico-ins-color);
}
.badge-funded {
  background-color: color-mix(in oklab, var(--pico-primary) 18%, transparent);
  color: var(--pico-primary);
}
.badge-due {
  background-color: color-mix(in oklab, var(--pico-del-color) 18%, transparent);
  color: var(--pico-del-color);
}
```

---

## 6. QuickCheck Properties & Test Plan

### 6.1 `test/Domain/RecurringSpec.hs` (Invariants `E-1`..`E-5`)

1. **Invariant E-1 (Cycle Conservation):** For any active `RecurringRule` with `rrAmount > 0` and any starting `YearMonth`, summing `monthlyAccrualForMonth r` across `cadencePeriodMonths (rrCadence r)` consecutive months equals **exact `rrAmount r`**.
2. **Invariant E-2 (`clampDayInMonth` Totality & Bounds):** For every `YearMonth` (`1900..2200`, including leap and non-leap Februaries) and `day ∈ [1..31]`, `clampDayInMonth ym day` produces a `Day` whose `(y, m, d)` matches `(ymYear ym, ymMonth ym, _)` with `1 <= d <= 31` and never throws.
3. **Invariant E-3 (Baseline Monotonicity & Non-Negativity):** Adding any active fixed rule with `amount > 0` is **non-decreasing** (`>=`) for `fixedObligationMonthlyBaseline` (under pooled ceiling division, adding a small annual/quarterly rule to an already-rounded-up baseline can preserve the ceiling); once at least one active fixed rule exists, `fixedObligationMonthlyBaseline` is **strictly positive** (`> zeroCents`); archiving a rule removes its contribution; `fixedObligationMonthlyBaseline [] == zeroCents`.
4. **Invariant E-4 (`computeFundingPlan` Idempotency):** Applying `computeFundingPlan ym mode rules cats assigns` to overwrite those categories' `Assignment` amounts in `ym` causes a subsequent `computeFundingPlan` call to return `Map.empty`.
5. **Invariant E-5 (Non-Reduction & Multi-Rule Aggregation):** When existing `cmAssigned > sum(accruals for category)`, that `CategoryId` is absent from `computeFundingPlan`'s result (existing discretionary buffer is never lowered). When two rules target the same category, `computeFundingPlan` requests the exact sum of both accruals. Also explicitly unit-test `StatusPaid` case-insensitive `payee_match` matching, outflow-only requirement (refunds never mark `StatusPaid`), and multi-rule partial funding.

### 6.2 `test/Db/RecurringSpec.hs`

- Verify migration `0004_recurring_rules.sql` CHECK constraints reject `amount <= 0`, `expected_day ∉ [1..31]`, invalid `cadence`, or `CadenceMonthly` with non-null `anchor_month`.
- Verify `insertRecurringRule` / `updateRecurringRule` reject archived categories (`Left ArchivedTargetCategory`).
- Verify `archiveRecurringRule` / `unarchiveRecurringRule` idempotency and two-way restoration.
- Verify `applyFundingPlan` atomicity and idempotency (`FundFixedOnly` vs `FundAll`, multi-rule same category, second call returns `0`).

### 6.3 `test/Api/RecurringSpec.hs`

- `GET /recurring` renders KPI cards, empty state, and populated fixed/discretionary tables; nav bar contains `/recurring`.
- Full POST roundtrip: create fixed + discretionary rules → edit → archive → unarchive.
- CSRF enforcement (`POST` without `_csrf` returns `403`).
- `POST /recurring/fund` (`mode=fixed` vs `mode=all`): verifies `budgetBalancesAccounts` invariant remains true, idempotent second click does not alter `Ready to Assign`, and `GET /budget` reflects the newly funded category amounts.
- Strict CSP check: response HTML from `GET /recurring` contains **zero `style=`** occurrences (`not ("style=" \`Text.isInfixOf\` body)`).

---

## 7. Implementation Checklist (Claude)

- [x] **Step E-1 — Migration & Domain Types (`migrations/0004_recurring_rules.sql`, `src/Domain/Types.hs`, `src/Domain/Error.hs`, `src/Domain/Recurring.hs`, `src/Domain.hs`, `test/Domain/RecurringSpec.hs`):**
  - Implement schema migration `0004`, ID/cadence/error types, smart-constructor-guarded `RecurringRule`, `clampDayInMonth`, `monthlyAccrualForMonth`, `fixedObligationMonthlyBaseline`, `evaluateRecurringMonth`, `computeFundingPlan`, and QuickCheck invariants `E-1`..`E-5`.
- [x] **Step E-2 — Persistence (`src/Db/Field.hs`, `src/Db/Recurring.hs`, `test/Db/RecurringSpec.hs`):**
  - Add `FromField`/`ToField` instances, CRUD + archive/unarchive, `ArchivedTargetCategory` guard, and atomic `applyFundingPlan`.
- [x] **Step E-3 — Routes, Handlers & CSS (`src/Api/Recurring.hs`, `src/Api.hs`, `src/Api/Html.hs`, `static/app.css`, `test/Api/RecurringSpec.hs`):**
  - Wire `/recurring`, KPI cards, one-click `Fund Fixed Obligations` / `Fund All Recurring`, add/edit/archive/unarchive forms, `"Recurring"` nav link, `.badge-*` CSS classes, and full API/CSP/CSRF tests.
- [x] **Step E-4 — Verify Clean Build:**
  - Run `stack test --fast --ghc-options="-Werror"` (and `hlint` if installed) and confirm zero warnings / zero failures before handing back to Carbon for post-commit audit and documentation sync.

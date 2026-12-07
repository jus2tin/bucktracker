# Track G Engineering Specification — Daily-Driver Product & UX Polish (`/transactions`, `/import`, `/budget`, `/export`)

- **Date:** 2026-12-01 (Refined 2026-12-07 for post-Track F implementation)
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Execute **immediately after Track F (`/forecast`)** completes, and **before Storage Decoupling Level 2 (`DECOUPLE-04`–`08`)**, so `LedgerStore` captures the complete daily-driver feature surface (`PayeeRule`, search filters, quick-budget actions, exports) in a single pass.
- **Migration:** `migrations/0008_payee_rules.sql` (follows Track UX's `0006_ux_ordering_and_reconciled_at.sql` and Track F's `0007_forecast_scenarios.sql`).
- **Related Decisions:** [`DECISIONS.md` §§3–5, §12, §14, §16–§17](../../DECISIONS.md), [`ARCHITECTURE.md`](../../ARCHITECTURE.md)

---

## 1. Track Goal & Scope Boundaries

Track G closes the remaining daily-driver workflow gaps once forecasting is shipped:

1. **Multi-facet transaction search & context preservation (`Step G-1`):** Filter across months/accounts/categories/payees/status/amounts with pagination, and stop resetting `/transactions` back to today's unfiltered month on edits/clears/deletes.
2. **Persistent payee auto-categorization rules (`Step G-2`):** Learn simple payee pattern → category (or internal transfer) rules so recurring merchants pre-fill across future bank imports automatically.
3. **One-click budget helpers (`Step G-3`):** *"Copy Last Month's Variable Assignments"* and *"Cover Overspent Categories from Ready to Assign"* on `/budget`, complementing Track E's recurring sinking-fund funding.
4. **Broader bank imports & user-facing ledger export (`Step G-4`):** Generic configurable CSV + YNAB CSV import, Rabobank/ING/Bunq `CAMT.053` golden fixtures, and safe CSV/JSON export at `/export`.

**Hard invariants:**
- No floating-point currency math anywhere (`Cents` / `Int64` only).
- Built on Level 1's `Db.Handle` boundary (zero `Database.SQLite.*` imports in `Api.*` or `Domain.*`).
- Zero new JS build tools or inline scripts/styles (`CSP` strict `'self'`).

---

## 2. Step G-1 — Transaction Search, Filtering & Context Preservation (`/transactions`)

### 2.1 Pure Filter & Pagination Types (`src/Domain/Transaction/Filter.hs`)

```haskell
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

data StatusFilter = AnyStatus | OnlyUncleared | OnlyCleared | OnlyReconciled
  deriving stock (Eq, Show)

data TransactionFilter = TransactionFilter
  { queryText  :: Maybe Text        -- ^ Case-insensitive substring on trimmed payee (Nothing when blank)
  , accountId  :: Maybe AccountId
  , categoryId :: Maybe CategoryId  -- ^ Matches any Categorized line with this CategoryId
  , status     :: StatusFilter
  , dateFrom   :: Maybe Day         -- ^ Inclusive lower bound
  , dateTo     :: Maybe Day         -- ^ Inclusive upper bound
  , minCents   :: Maybe Cents       -- ^ Inclusive lower bound on ABS magnitude: abs (centsValue (transactionAmount tx)) >= minCents
  , maxCents   :: Maybe Cents       -- ^ Inclusive upper bound on ABS magnitude: abs (centsValue (transactionAmount tx)) <= maxCents
  , monthScope :: Maybe YearMonth   -- ^ Explicit ?month= filter when scoping to one month; Nothing when searching across all history
  , page       :: Int               -- ^ 1-indexed, clamped >= 1
  , pageSize   :: Int               -- ^ Clamped [1..200] (default 100)
  }
  deriving stock (Eq, Show)

data FilteredPage a = FilteredPage
  { items        :: [a]
  , totalMatches :: Int
  , currentPage  :: Int             -- ^ Clamped into [1..totalPages]
  , totalPages   :: Int             -- ^ At least 1 (even when totalMatches == 0)
  }
  deriving stock (Eq, Show)
```

- **Exact `minCents`/`maxCents` & query-parsing semantics:**
  - `minCents`/`maxCents` compare against `abs (transactionAmount tx)` (`Non-negative Cents`, `>= zeroCents`). Reject negative bounds cleanly (`Nothing` / ignored filter on query params) so `-50.00` typed into `?min=` never matches unexpectedly; parse via `Api.Money.parseSignedEuros` guarded with `>= zeroCents` (ignoring blank/garbage query params just like `parseAccountFilterText`).
  - **Month-scope vs. global search rule (`?month=` + global facets):**
    - On a bare `/transactions` visit (no `month`, no `q`, no `from`/`to`, no `min`/`max`, no `category`, no `status`, no `account`), default `monthScope = Just currentMonth` (`resolveViewedMonth`).
    - Whenever **any cross-month facet is active** (`queryText`, `dateFrom`, `dateTo`, `minCents`, `maxCents`) **and** `month` was not explicitly supplied (or empty `month=`), set `monthScope = Nothing` so search runs across **all history**; when `?month=YYYY-MM` *is* explicitly passed, keep `monthScope = Just ym` so month-scoped queries stay scoped.
    - When `monthScope == Just ym`, pass `allTxsInMonth` (`txsInYearMonth ym allTxs`) as the sibling lookup context for `isLockedTransaction`; when `monthScope == Nothing` (global search), pass `allTxs` (or the relevant month/global set) so `isLockedTransaction` (`AUDIT-02.4`) always sees transfer siblings accurately.
- **Single-Snapshot Evaluation (`Api.Transactions`):**
  - `Api.Transactions.renderFragmentWithCta` already performs **one** `Db.Budget.loadBudgetHistory` snapshot read per request (required for `#accounts-strip`, `triageBar`, and `OutcomeCta`). Step G-1 replaces the narrow `TransactionFilters`/`filterTransactions` on `renderFragmentWithCta` with pure `Domain.Transaction.Filter.matchesFilter` + `paginateMatches` (ordering `transactions` deterministically newest-first or date/id descending — pick one canonical order and preserve it across pagination slices — over that single in-memory snapshot, with zero extra DB checkout and zero SQL-vs-Haskell filter drift).
  - *Note:* If benchmarked later on `50k` rows (`bench/`), `Db.Transaction.Query` can optionally push indexed predicates down inside `withReadSnapshot`; for Step G-1, pure `Domain.Transaction.Filter` over `loadBudgetHistory`'s `allTxs` preserves single-snapshot parity and eliminates SQL/Haskell semantic drift.

### 2.2 Context Preservation Across Mutations & Filter Bar (`Api.Transactions`, `Api.View.Transactions`)

- **Extend `Api.Transactions.viewedContextFromCurrentUrl` (`HX-Current-URL`):** parse **all** Step G-1 filter/pagination parameters (`month`, `account`, `category`, `status`, `q`, `from`, `to`, `min`, `max`, `page`) so every HTMX mutation (`inflow`, `spending`, `transfer`, `clear`, `delete`, `edit-*`) re-renders `#transactions-content` preserving the exact active search query, filters, and page (`totalMatches` updated live after create/delete/edit).
- **Non-JS progressive enhancement fallback:** also render a shared `filterContextHidden :: TransactionFilter -> Html ()` partial (via `Api.Transactions.Form`'s `DuplicateRecordFields` or optional hidden context fields) or preserve query params so non-JS form POSTs (`postHtmlForm` in tests) with filter state keep context cleanly when present, while missing `HX-Current-URL` + absent hidden fields still safely default to today's month.
- **Search & filter toolbar (`Api.View.Transactions`):** add a `GET /transactions` filter `<form>` (search box `name="q"`, account `<select>`, category `<select>`, status `<select>`, `dateFrom`/`dateTo`, `min`/`max`, clear button `[Clear filters]`) plus pagination links (`Previous` / `Next` / page indicator `"Page X of Y (N matches)"`) preserving all active query params (`filterQuerySuffix`) — pure HTML links/GET form, zero inline JS/styles, strict CSP clean.
- **QuickCheck Properties (`G-1` — `test/Domain/TransactionFilterSpec.hs`):**
  - Pagination slices (`page = 1 .. totalPages`) strictly partition `filter (matchesFilter flt) allTxs` without duplicates or gaps, and `length page.items <= flt.pageSize`.
  - `matchesFilter` case-insensitive payee search (`queryText`) yields identical results for `Text.toLower q` and `Text.toUpper q`, and blank/whitespace `queryText` matches identically to `Nothing`.
  - Clamping invariant: `page < 1` and `page > totalPages` always clamp cleanly into `[1..totalPages]` (`totalPages >= 1`) without indexing exceptions.

---

## 3. Step G-2 — Payee Auto-Categorization Rules (`migrations/0008_payee_rules.sql`, `/import`)

### 3.1 Schema (`migrations/0008_payee_rules.sql`)

```sql
CREATE TABLE payee_rules (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  pattern TEXT NOT NULL CHECK (length(trim(pattern)) > 0 AND length(pattern) <= 120),
  match_mode TEXT NOT NULL CHECK (match_mode IN ('contains', 'exact', 'prefix')),
  action_kind TEXT NOT NULL CHECK (action_kind IN ('category', 'inflow', 'transfer')),
  target_category_id INTEGER REFERENCES categories(id) ON DELETE RESTRICT,
  target_account_id INTEGER REFERENCES accounts(id) ON DELETE RESTRICT,
  priority INTEGER NOT NULL DEFAULT 100,
  archived_at TEXT,
  CHECK (
    (action_kind = 'category' AND target_category_id IS NOT NULL AND target_account_id IS NULL) OR
    (action_kind = 'transfer' AND target_account_id IS NOT NULL AND target_category_id IS NULL) OR
    (action_kind = 'inflow'   AND target_category_id IS NULL AND target_account_id IS NULL)
  )
);
```

### 3.2 Pure Matching Engine (`src/Domain/Import/Rules.hs`)

- Seal `PayeeRule` (`PayeeRuleId`, `PayeeMatchMode = MatchContains | MatchExact | MatchPrefix`, `PayeeRuleAction`) with `NoFieldSelectors` + read-only `HasField` instances (`OverloadedRecordDot`).
- Deterministic priority: skip archived rules (and skip rules targeting an archived category/account), evaluate active rules ordered by `(priority ASC, specificity DESC, id ASC)` where `MatchExact > MatchPrefix > MatchContains`, returning the first match.
- On `POST /import/preview`: apply matched rules only as **default pre-selections** (never overriding IBAN internal-transfer matches unless configured, and always editable by the user before commit).
- On `POST /import/commit`: support an optional per-row *"Save rule for payee"* checkbox (`saveRule`) creating/upserting rules atomically inside `commitImportBatch` (using `withImmediateTransactionE`).
- Expose rule list + archive/unarchive/delete management on `/import` (or `/import/rules` tab/section).
- **QuickCheck Properties (`G-2`):**
  - Rule matching is deterministic and never selects an archived rule or archived target entity.

---

## 4. Step G-3 — Quick-Budget Actions (`/budget`)

### 4.1 Pure Planning Helpers (`src/Domain/Budget.hs`)

1. **`copyAssignmentsFromPreviousMonth` (`OverwriteAllActive` extension):**
   - `FillEmptyOnly` mode (`copyAssignmentsFromPreviousMonth` + `POST /budget/copy-previous` + `setAssignmentsBatchIfActive`) already ships in **Track UX (`Step UX-3`)**. Step G-3 adds explicit `OverwriteAllActive` confirmation mode (`hx-confirm`) if needed, without duplicating `FillEmptyOnly`.
2. **`coverOverspentPlan :: MonthlyBudget -> Map CategoryId Cents`:**
   - Finds active categories in `ym` with `available cm < zeroCents` whose shortfall can be covered cleanly; computes updated `assigned = cm.assigned <> negateCents (available cm)` (bounded by positive/available RTA or applied explicitly with RTA warning banner — never silently inventing money).
   - Preserves **Invariant 1** (`budgetBalancesAccounts`) by construction because both actions write standard `assignments` rows only.

### 4.2 Atomic Persistence & UI (`Db.Assignment`, `Api.Budget`)

- Apply multi-category assignment updates inside one `withImmediateTransactionE` (`setAssignmentsBatchIfActive`), rolling back cleanly on any `ArchivedCategory`.
- Mount `POST /budget/copy-previous` and `POST /budget/cover-overspent` behind `csrfForm_` + HTMX `#budget-content` fragment swaps.
- **QuickCheck Properties (`G-3`):**
  - Running `coverOverspentPlan` leaves every covered category with `available >= zeroCents` and preserves `budgetBalancesAccounts`.
  - Applying `copyAssignmentsFromPreviousMonth` twice is idempotent (`f . f == f`).

---

## 5. Step G-4 — Broader Bank Imports & Safe Ledger Export (`/import`, `/export`)

### 5.1 Generic Configurable CSV & YNAB CSV Importer (`src/Domain/Import/Csv.hs`)

- Pure RFC 4180 CSV parser (quoted fields, escaped `""`, UTF-8 + CP1252 fallback, `,` or `;` delimiter, `.` or `,` decimals, ISO/EU `DD-MM-YYYY` / `YYYY-MM-DD` dates, signed or separate Credit/Debit columns).
- Built-in column-mapping presets (`Generic CSV` with user-picked column indices from preview headers, plus `YNAB Register CSV` preset) producing the exact same `ParsedStatement` / `ImportedRow` types and deterministic SHA-256 `ImportHash` (`csv:v1:...` / `ynab:v1:...`).
- Add synthetic, anonymized EU bank golden fixtures under `test/fixtures/eu-banks/` (Carbon-owned: Rabobank/ING/Bunq `CAMT.053` edge cases — e.g., `<NtryDtls>` batch vs single, `<RltdPties>` variations, `<DtTm>` timestamps) and test them in `test/Domain/ImportSpec.hs`.

### 5.2 User-Facing Ledger Export (`/export`)

- Mount `GET /export` (download center + format choices) plus:
  - `GET /export/ledger.csv` (`Content-Type: text/csv; charset=utf-8`, `Content-Disposition: attachment; filename="bucktracker-ledger.csv"`) — flattened denormalized rows (date, account, status, kind, category, payee, amount_eur, transfer_id, import_hash).
  - `GET /export/ledger.json` (`Content-Type: application/json; charset=utf-8`, `Content-Disposition: attachment`) — versioned schema (`exportVersion: 1`) containing accounts, category groups/categories, assignments, transactions, recurring rules, payee rules, and forecast scenarios.
- **Security invariant — CSV Formula Injection Defense:** Prefix any exported text cell starting with `=`, `+`, `-`, `@`, `\t`, or `\r` (except numeric euro columns) with a leading single quote (`'`) before CSV-quoting, preventing Excel/LibreOffice formula execution! Add explicit regression tests in `test/Api/ExportSpec.hs`.

---

## 6. Acceptance Criteria & Spec-First Concrete Assertions (`GEMINI.md` §6)

- [x] `/transactions` supports global payee/category/account/status/date/amount filtering + pagination and preserves filter context across every mutation.
- [ ] `migrations/0008_payee_rules.sql` applies cleanly; `/import/preview` applies deterministic active payee rules without overriding archived/IBAN safety checks.
- [ ] `/budget` one-click Copy Previous & Cover Overspent run inside `withImmediateTransactionE` and uphold Invariant 1 under QuickCheck.
- [ ] Configurable CSV & YNAB CSV imports produce `ParsedStatement` cleanly; `/export/ledger.csv` neutralizes formula-injection cells (`=CMD|...`); `/export/ledger.json` validates against round-trip structure tests.
- [ ] Zero SQLite imports in `Api.*` / `Domain.*`, zero `-Werror` warnings, and zero HLint warnings.

### 6.1 Concrete Pre-Committed Assertions & Mutation Spot-Checks (Mandatory per Step)

Claude must capture Red-Green proof (`stack test` failing *before* implementation) and run at least one temporary post-implementation mutation spot-check confirming `stack test` fails loudly on each step (`CLAUDE.md`):

1. **Step G-1 — Transaction Search, Pagination & Context Preservation (`test/Domain/TransactionFilterSpec.hs`, `test/Api/TransactionsSpec.hs`, `test/Api/SecuritySpec.hs`):**
   - *Pure Domain (`Domain.Transaction.Filter`):*
     - Case-insensitive substring: `queryText = Just "ALDI"` matches payee `"Aldi Markt 12"` and rejects `"Lidl"`.
     - Global vs. month scope: with `monthScope = Nothing` and `queryText = Just "Rent"`, matches transactions in both `2026-01` and `2026-11`; with `monthScope = Just 2026-11`, returns only `2026-11`.
     - Inclusive bounds: `dateFrom = Just 2026-11-10`, `dateTo = Just 2026-11-20` includes `2026-11-10` and `2026-11-20` and excludes `2026-11-09` and `2026-11-21`.
     - Magnitude bounds: `minCents = Just 5000` (`€50.00`), `maxCents = Just 10000` (`€100.00`) matches an expense of `-€75.00` (`abs == 7500`) and rejects `-€49.99` and `+€100.01`.
     - Clamping & empty edge: `paginateMatches 0 100 []` returns `FilteredPage { items = [], totalMatches = 0, currentPage = 1, totalPages = 1 }`; `page = 99` on `5` items with `pageSize = 2` returns `currentPage = 3, totalPages = 3` and item `5`.
   - *HTTP / Context Preservation / CSP (`Api.TransactionsSpec`, `Api.SecuritySpec`):*
     - Multi-month search via `GET /transactions?q=albert` returns matching payees from past and current months (`200`), shows match count, and asserts `assertCspClean`.
     - Toggle-clear / delete / edit via `POST` with `HX-Request: true` and `HX-Current-URL: http://localhost:8080/transactions?q=albert&status=uncleared&page=1` re-renders `#transactions-content` preserving `value="albert"` (or active filter state) and showing updated filtered rows instead of snapping back to an unfiltered month.
     - Invalid query values (e.g. `?min=-50&from=not-a-date&page=-3&status=bogus`) degrade gracefully to `200` without `500` or crashing pagination.
     - QuickCheck lawfulness: if `StatusFilter` adds any hand-written `FromHttpApiData`/`ToHttpApiData` or `TextEnum` instance, include its QuickCheck round-trip property.
   - *Mutation spot-check:* Temporarily invert `dateFrom` comparison (`>=` to `>`) or strip `q` from `viewedContextFromCurrentUrl`, confirm `stack test` fails loudly, and revert cleanly.

2. **Step G-2 — Payee Auto-Categorization Rules (`test/Domain/PayeeRuleSpec.hs`, `test/Db/PayeeRuleSpec.hs`, `test/Api/ImportSpec.hs`):**
   - *Positive:* Matching precedence (`MatchExact > MatchPrefix > MatchContains` tie-broken by `priority ASC, id ASC`); `/import/preview` pre-selects the matched category without clobbering an IBAN-matched internal transfer; checking `saveRule` on `/import/commit` inserts `payee_rules` atomically inside the same `withImmediateTransactionE` and pre-fills the next preview.
   - *Negative & Lawfulness:* Archived rule and archived target category/account rules are skipped; blank/`> 120` char patterns and cross-type invalid rows fail cleanly (`Left`, no `SQLError` `500`); QuickCheck round-trip/law tests for `PayeeRuleId` (`IdKey`, `FromHttpApiData`, `FromField`) and `PayeeMatchMode` (`AsTextEnum`/`FromField`).
   - *Mutation spot-check:* Remove archived-rule skip or flip precedence tie-breaker, confirm `stack test` fails loudly, and revert cleanly.

3. **Step G-3 — Quick-Budget Actions (`test/Domain/BudgetSpec.hs`, `test/Api/BudgetSpec.hs`):**
   - *Positive & QuickCheck:* `coverOverspentPlan` eliminates negative `available` across active overspent categories without touching archived categories or breaking Invariant 1 (`budgetBalancesAccounts`); `POST /budget/cover-overspent` returns `200` `#budget-content` fragment and persists updated assignments cleanly.
   - *Negative:* When `Ready to Assign` is insufficient (or zero), `coverOverspentPlan` either bounds/surfaces explicit RTA warning banner rather than silently hiding negative RTA; unauthorized/no-CSRF `POST /budget/cover-overspent` returns `403`.
   - *Mutation spot-check:* Drop archived-category guard in `coverOverspentPlan`, confirm `stack test` fails loudly, and revert cleanly.

4. **Step G-4 — Generic/YNAB CSV Import, EU Bank Fixtures & Formula-Safe Export (`test/Domain/ImportSpec.hs`, `test/Api/ExportSpec.hs`, `test/Api/SecuritySpec.hs`):**
   - *Positive:* `test/fixtures/eu-banks/` synthetic `CAMT.053` and `.csv` fixtures (`ing_nl_sample.csv`, `rabobank_sample.camt053.xml`, `ynab_register_sample.csv`) parse cleanly with expected deterministic `ImportHash`es; `GET /export/ledger.csv` and `GET /export/ledger.json` return `200` with exact `Content-Type`/`Content-Disposition` headers and `exportVersion: 1` round-trip data.
   - *Negative / Security:* Exported payees beginning with `=CMD|'/C calc'!A0`, `+1+1`, `-2+3`, `@SUM(1,1)`, `\t`, `\r` are escaped with a leading `'`; `GET /export` passes strict CSP.
   - *Mutation spot-check:* Temporarily omit `@` or `=` from formula-injection prefix escaping, confirm `ExportSpec` fails loudly, and revert cleanly.

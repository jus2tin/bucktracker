# Track G Engineering Specification — Daily-Driver Product & UX Polish (`/transactions`, `/import`, `/budget`, `/export`)

- **Date:** 2026-12-01
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Execute **immediately after Track F (`/forecast`)** completes, and **before Storage Decoupling Level 2 (`DECOUPLE-04`–`08`)**, so `LedgerStore` captures the complete daily-driver feature surface (`PayeeRule`, search filters, quick-budget actions, exports) in a single pass.
- **Migration:** `migrations/0008_payee_rules.sql` (follows Track UX's `0006_ux_ordering_and_reconciled_at.sql` and Track F's `0007_forecast_scenarios.sql`).
- **Related Decisions:** [`DECISIONS.md` §§3–5, §12, §14](../../DECISIONS.md), [`ARCHITECTURE.md`](../../ARCHITECTURE.md)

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

### 2.1 Pure Filter Types (`src/Domain/Transaction/Filter.hs` or `src/Domain/Transaction.hs`)

```haskell
data StatusFilter = AnyStatus | OnlyUncleared | OnlyCleared | OnlyReconciled
  deriving stock (Eq, Show)

data TransactionFilter = TransactionFilter
  { queryText   :: Maybe Text        -- ^ Case-insensitive substring on payee
  , accountId   :: Maybe AccountId
  , categoryId  :: Maybe CategoryId  -- ^ Matches any Categorized line with this CategoryId
  , status      :: StatusFilter
  , dateFrom    :: Maybe Day         -- ^ Inclusive lower bound
  , dateTo      :: Maybe Day         -- ^ Inclusive upper bound
  , minCents    :: Maybe Cents       -- ^ Filter by signed/absolute cents (explicit semantics)
  , maxCents    :: Maybe Cents
  , monthScope  :: Maybe YearMonth   -- ^ When Nothing & other filters active, searches across all history
  , page        :: Int               -- ^ 1-indexed, clamped >= 1
  , pageSize    :: Int               -- ^ Clamped 1..200 (default 100)
  }
```

- Track UX (`Step UX-4`) already adds single-month `?category=` and `?status=` query parameters on `/transactions`; Step G-1 generalizes filtering across full history (`queryText`, date bounds, amount ranges, pagination) and preserves filter context across all create/edit/clear/delete mutations.
- Keep `matchesFilter :: TransactionFilter -> Transaction -> Bool` pure in `Domain` so unit/QuickCheck tests verify filtering semantics independently of SQLite, while `Db.Transaction.Query.searchTransactionsPage` pushes indexed SQL predicates (`account_id`, `date`, `status`, `LIMIT`/`OFFSET`) down cleanly inside `withReadSnapshot`.
- Preserve `Transfer` pairing invariants: filtering never mutates rows, and paginated responses still show total match count (`totalMatches`).

### 2.2 Context Preservation Across Mutations (`Api.Transactions`, `Api.View.Transactions`)

- Thread active view state (`month`, `account`, `q`, `category`, `status`, `page`) via hidden inputs (`Api.Html.csrfForm_` / form partials) or query parameters on `/transactions` create/edit/clear/delete submissions.
- After any mutation succeeds (or fails with a validation banner), re-render `#transactions-content` using the **submitted view filter context** instead of snapping back to `localToday` + unfiltered register (resolves the known v0.1 rough edge documented in `ARCHITECTURE.md`).
- **QuickCheck Properties (`G-1`):**
  - Pagination slices partition `filter matchesFilter allTxs` without duplicates or gaps.
  - Case-insensitive payee query never depends on query casing.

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

## 6. Acceptance Criteria

- [ ] `/transactions` supports global payee/category/account/status/date/amount filtering + pagination and preserves filter context across every mutation.
- [ ] `migrations/0008_payee_rules.sql` applies cleanly; `/import/preview` applies deterministic active payee rules without overriding archived/IBAN safety checks.
- [ ] `/budget` one-click Copy Previous & Cover Overspent run inside `withImmediateTransactionE` and uphold Invariant 1 under QuickCheck.
- [ ] Configurable CSV & YNAB CSV imports produce `ParsedStatement` cleanly; `/export/ledger.csv` neutralizes formula-injection cells (`=CMD|...`); `/export/ledger.json` validates against round-trip structure tests.
- [ ] Zero SQLite imports in `Api.*` / `Domain.*`, zero `-Werror` warnings, and zero HLint warnings.

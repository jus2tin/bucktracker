# Engineering Specification — Storage Decoupling Level 2 (`LedgerStore` Handle for Postgres & Multi-User)

- **Date:** 2026-12-01
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Prerequisite Gate:** Execute **strictly after Track F (`/forecast`) and Track G (Daily-Driver Polish)** and **all prior queued work** (`Wave 2`, `Wave 3`, `AUDIT-34`–`AUDIT-35`, and [`storage-decoupling-level1-spec.md`](storage-decoupling-level1-spec.md)) are merged cleanly on `main` (so `LedgerStore` models `ForecastStore`, `PayeeRuleStore`, search, and export on the first pass).
- **Follow-Up Tracks:** [`track-h-e2e-a11y-ops-spec.md`](track-h-e2e-a11y-ops-spec.md) → [`track-i-postgres-multiuser-saas-spec.md`](track-i-postgres-multiuser-saas-spec.md).
- **Related Decisions:** [`DECISIONS.md` §§14–15](../../DECISIONS.md), [`GEMINI.md`](../../GEMINI.md) (`OverloadedRecordDot`, zero TemplateHaskell, no unnecessary ORM bloat)

---

## 1. Strategic Architecture: Why Record-of-Functions (`LedgerStore`) Beats Both Typeclasses and ORMs

To make Bucktracker ready for **PostgreSQL** and **multi-user** isolation without poisoning `Domain.*` or rewriting HTTP handlers:

1. **No cross-SQL ORM (`persistent`, `beam`, `selda`):**
   - SQLite triggers (`0005_schema_check_constraints.sql`), `PRAGMA integrity_check`, SQLite online backup API (`direct-sqlite`), `lastInsertRowId` vs Postgres `RETURNING id`, `BEGIN IMMEDIATE` vs Postgres `SERIALIZABLE`/`READ COMMITTED` + advisory/row locks, and migration DDL differ fundamentally.
   - Pushing both backends through one shared Haskell EDSL ends up fighting the lowest common denominator. Instead, each backend owns idiomatic hand-written SQL + its own numbered migration directory (`migrations/sqlite/` and future `migrations/postgres/`).
2. **Plain Record-of-Functions (`LedgerStore`), not `mtl` Repository Typeclasses:**
   - Avoid a tower of `MonadAccounts`, `MonadTransactions`, `MonadBudget`, `MonadRecurring`, `MonadForecast` classes and `UndecidableInstances`.
   - Use Haskell's **Handle pattern** (`src/Store/Ledger.hs`) with `{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}` and `OverloadedRecordDot` (consistent with `GEMINI.md`), zero extra dependencies and zero TemplateHaskell.
3. **One `LedgerStore` = One User/Ledger Scope (Built-In Multi-User Seam):**
   - `AppEnv` stops holding a global database pool directly; instead it holds a request-scoped resolver:
     ```haskell
     appResolveStore :: Request -> IO (Maybe LedgerStore) -- or ReaderT / auth middleware
     ```
   - In **local single-user SQLite mode**, `appResolveStore` simply returns the single boot-time `LedgerStore` backed by the local SQLite pool (`const (pure (Just localStore))`).
   - In **future multi-user Postgres mode**, the auth middleware resolves the authenticated `(UserId, LedgerId)` (e.g. from session cookie / JWT) and constructs a lightweight `LedgerStore` closing over `(pgPool, userId, ledgerId)` — **every `WHERE ledger_id = ?` and tenant isolation check lives cleanly inside `Db.Postgres`, and every `Api.*` handler remains 100% single-ledger and unmodified!**

---

## 2. Target Module Layout

```text
src/
  Domain/          -- 100% pure, zero IO, zero storage awareness (unchanged)
  Store/
    Ledger.hs      -- Pure interface types: LedgerStore + sub-stores + MaintenanceOps
  Db/
    Sqlite/        -- Renamed/grouped SQLite implementation constructing LedgerStore
      Pool.hs
      Tx.hs
      Migrations.hs
      Backup.hs
      Field.hs
      ...
    Postgres/      -- (Future Milestone) Explicit-SQL PostgreSQL backend via hasql (plus optional .sql query data-files)
migrations/
  sqlite/          -- Existing 0001..0007 SQLite migrations (incl. Track F & G)
  postgres/        -- (Future Milestone) Postgres-native DDL (BIGINT GENERATED ALWAYS AS IDENTITY, TIMESTAMPTZ, composite FKs / RLS)
```

---

## 3. `LedgerStore` & Sub-Store Contracts (`src/Store/Ledger.hs`)

Every module in `src/Store/Ledger.hs` imports **only** `Domain.*`, `Data.Text`, `Data.Time`, `Data.List.NonEmpty`, etc. — **never** `Database.SQLite.*` or `Database.PostgreSQL.*`.

```haskell
{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}
module Store.Ledger
  ( LedgerStore (..)
  , AccountStore (..)
  , CategoryStore (..)
  , TransactionStore (..)
  , BudgetStore (..)
  , ImportStore (..)
  , RecurringStore (..)
  , ForecastStore (..)
  , MaintenanceOps (..)
  ) where
```

### 3.1 Critical Transactional Boundary Rule
**Never expose `beginTx` / `commitTx` to `Api.*`!**
Multi-step atomic operations MUST remain single methods on the sub-store so SQLite implements them with `withImmediateTransactionE` (`BEGIN IMMEDIATE`) and Postgres implements them with `SERIALIZABLE` / `SELECT ... FOR UPDATE` inside the backend:

- **Accounts (`AccountStore`):**
  - `loadSnapshot :: IO ([Account], [Transaction])`
  - `list :: IO [Account]`
  - `create :: Text -> AccountType -> Text -> IO (Either DomainError Account)`
  - `archiveIfClean :: AccountId -> IO (Either DomainError ())`
  - `unarchive :: AccountId -> IO ()`
  - `setIban :: AccountId -> Text -> IO (Either DomainError ())`
  - `reconcileIfMatches :: AccountId -> Cents -> IO (Either Cents Int)`
- **Categories (`CategoryStore`):**
  - `loadSnapshot :: YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget])`
  - `list :: IO [Category]`
  - `listGroups :: IO [CategoryGroup]`
  - `createGroup :: Text -> IO (Either DomainError CategoryGroup)`
  - `archiveGroupIfEmpty :: CategoryGroupId -> IO (Either DomainError ())`
  - `unarchiveGroup :: CategoryGroupId -> IO ()`
  - `createCategory :: CategoryGroupId -> Text -> IO (Either DomainError Category)`
  - `archiveIfZero :: CategoryId -> IO (Either DomainError ())` *(from `AUDIT-34`)*
  - `unarchiveCategory :: CategoryId -> IO ()`
- **Transactions (`TransactionStore`):**
  - `loadPage :: YearMonth -> IO ([Transaction], [Account], [Category])`
  - `searchPage :: TransactionFilter -> IO ([Transaction], Int, [Account], [Category])` *(Track G)*
  - `get :: TransactionId -> IO (Maybe Transaction)`
  - `insertInflow :: AccountId -> Day -> Text -> TransactionStatus -> Cents -> Maybe ImportHash -> IO (Either DomainError Transaction)`
  - `insertSpending :: AccountId -> Day -> Text -> TransactionStatus -> NonEmpty TransactionLine -> Maybe ImportHash -> IO (Either DomainError Transaction)`
  - `insertTransfer :: (AccountId, AccountId) -> Day -> TransactionStatus -> Cents -> IO (Either DomainError (Transaction, Transaction))`
  - `updateInflow :: TransactionId -> AccountId -> Day -> Text -> Cents -> IO (Either DomainError (Maybe Transaction))`
  - `updateSpending :: TransactionId -> AccountId -> Day -> Text -> NonEmpty TransactionLine -> IO (Either DomainError (Maybe Transaction))`
  - `updateTransfer :: TransactionId -> (AccountId, AccountId) -> Day -> Cents -> IO (Either DomainError (Maybe (Transaction, Transaction)))`
  - `toggleCleared :: TransactionId -> IO (Either DomainError ())`
  - `delete :: TransactionId -> IO (Either DomainError ())`
- **Budget & Reports (`BudgetStore`):**
  - `loadBudgetHistory :: YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction])`
  - `loadReportsSnapshot :: IO ([Account], [CategoryGroup], [Category], [Transaction])`
  - `setAssignmentIfActive :: CategoryId -> YearMonth -> Cents -> IO (Either DomainError ())`
  - `setAssignmentsBatchIfActive :: YearMonth -> [(CategoryId, Cents)] -> IO (Either DomainError ())` *(Track G)*
- **Import & Payee Rules (`ImportStore`):**
  - `loadContext :: IO ([Account], [Category], [PayeeRule])`
  - `classifyDuplicates :: AccountId -> [ImportedRow] -> IO [DuplicateMatch]`
  - `commitBatch :: AccountId -> [CommitRowInput] -> IO (Either DomainError (Int, Int))`
  - Payee rule CRUD (`listRules`, `createRule`, `archiveRule`, `unarchiveRule`) *(Track G)*
- **Recurring (`RecurringStore`):**
  - `loadSnapshot :: YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction], [RecurringRule])`
  - `get :: RecurringRuleId -> IO (Maybe RecurringRule)`
  - `create :: RecurringRuleDraft -> IO (Either DomainError RecurringRule)`
  - `update :: RecurringRuleId -> RecurringRuleDraft -> IO (Either DomainError (Maybe RecurringRule))`
  - `archive :: RecurringRuleId -> IO ()`
  - `unarchive :: RecurringRuleId -> IO ()`
  - `applyFundingPlan :: YearMonth -> FundingMode -> IO (Either DomainError Int)`
- **Forecast (`ForecastStore`):**
  - Mirrors Track F (`loadForecastSnapshot`, scenario/event/override/growth CRUD) as cohesive atomic methods.

### 3.2 Separating Local Maintenance Operations (`MaintenanceOps`)
Local single-user SQLite maintenance does not apply to a hosted multi-user Postgres web request:

```haskell
data MaintenanceOps = MaintenanceOps
  { createBackup   :: IO (Either Text FilePath)
  , checkIntegrity :: IO (Either Text ())
  }
```

- `AppEnv` holds `appMaintenance :: Maybe MaintenanceOps` (`Just` for local SQLite, `Nothing` for multi-user/in-memory).
- CLI maintenance commands (`--init-db`, `--integrity-check`, `--backup [DEST]`) stay in SQLite-specific setup in `app/Main.hs` / `Db.Sqlite.Cli`.

---

## 4. Multi-User & Postgres Readiness Checklist (Future Follow-On After Level 2)

Once `LedgerStore` is in place, adding a PostgreSQL backend and multi-user accounts becomes cleanly modular:

1. **Multi-User Schema (`migrations/postgres/0001_initial.sql`):** Add `users`, `ledgers`, `sessions` (or OAuth/OIDC subject), and `ledger_id NOT NULL REFERENCES ledgers(id)` across `accounts`, `category_groups`, `categories`, `transactions`, `assignments`, `recurring_rules`, and `forecast_scenarios` (with composite foreign keys `(ledger_id, account_id)` so cross-tenant foreign keys are impossible at the database level!).
2. **Backend Choice:** **`hasql`** (`hasql-pool`, `hasql-transaction`, explicit raw SQL with binary-protocol type/nullability safety — per `DECISIONS.md` §15) inside `src/Db/Postgres/*` constructing a tenant-scoped `LedgerStore` per authenticated request, optionally storing larger PostgreSQL queries in readable `.sql` files loaded via Cabal `data-files` (`Paths_bucktracker`).
3. **Auth Middleware (`src/Api/Auth.hs`):** Runs inside `Api.Middleware` / Servant auth combinators only when multi-user mode is configured (`appAuthMode`); single-user local mode skips login and injects the default local `LedgerStore`.
4. **Fast Pure-Memory Test Mode (`test/Store/Memory.hs`):** Implement an optional `TVar LedgerState`-backed `LedgerStore` implementing all sub-stores purely in RAM, enabling sub-second `Api.*Spec` runs *plus* a shared contract spec suite (`storeContractSpec :: IO LedgerStore -> Spec`) executed against both `MemoryStore` and `SqliteStore` (and later `PostgresStore`) to guarantee identical domain semantics across backends.

---

## 5. Atomic Ticket Queue (`DECOUPLE-04`–`DECOUPLE-08`)

- **`DECOUPLE-04` (`src/Store/Ledger.hs`):** Define `LedgerStore`, the 7 sub-store records, and `MaintenanceOps` with Haddock contracts documenting atomicity guarantees.
- **`DECOUPLE-05` (`Db.Sqlite` Store Adapter):** Group/re-export existing SQLite modules under `Db.Sqlite.*` (preserving SQL migrations via `migrations/sqlite/*.sql` or an explicit adapter layer first) and implement `mkSqliteLedgerStore :: DbPool -> LedgerStore` and `mkSqliteMaintenance :: DbPool -> FilePath -> IO MaintenanceOps`.
- **`DECOUPLE-06` (`Api.Monad` & `Api.*` Migration to `LedgerStore`):** Replace `appPool :: DbPool` and `withConn` on `AppEnv` with `appResolveStore` (`askStore :: AppM LedgerStore`) and `appMaintenance :: Maybe MaintenanceOps`. Update every `Api.*` handler to call `store.accounts.*`, `store.transactions.*`, `store.budget.*`, etc. Zero `Db.*` imports remain anywhere in `src/Api/**`.
- **`DECOUPLE-07` (`app/Main.hs` Config & Startup Seam):** Move SQLite startup/CLI flags cleanly behind a small `StorageBackend` bootstrap so `Api.application` depends solely on `AppEnv` (`Store.Ledger`), zero `Db.*` types.
- **`DECOUPLE-08` (Backend Contract Spec + `.hlint.yaml` Hardening):** Restrict `Db.*` imports in `.hlint.yaml` strictly to `Db.*`, `Main`, and `test/**` (`Api.*` cannot import `Db.*` at all), and extract a backend-agnostic `ledgerContractSpec` verifying transaction/rollback/archive/import invariants against the `LedgerStore` interface.

---

## 6. Acceptance Criteria

- [ ] Zero `Db.*` imports anywhere inside `src/Api/**` or `src/Domain/**`.
- [ ] Zero `Database.SQLite.*` imports anywhere outside `src/Db/**` and SQLite-specific test specs/setup.
- [ ] `LedgerStore` compiles with `-Wall -Wmissing-export-lists -Werror` and zero HLint warnings (`DuplicateRecordFields`, `NoFieldSelectors`, `OverloadedRecordDot`, zero TemplateHaskell).
- [ ] All existing `hspec` + `QuickCheck` tests pass unchanged against `mkSqliteLedgerStore`.

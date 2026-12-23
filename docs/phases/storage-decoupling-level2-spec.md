# Engineering Specification — Track 10: Storage Decoupling Level 2 (`Store.Ledger.LedgerStore`)

- **Originally Drafted:** 2026-12-01 · **Refreshed for Post-Wave-5 / `libs/sqlite-tx-cap` Codebase:** 2026-12-23
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Prerequisites Met:** Tracks 6–9, Hardening Wave 5 (`AUDIT-41`–`AUDIT-48`), Desktop UX Polish (`UX-P1`–`UX-P2`), Haddock `-Winvalid-haddock` Gate, and `libs/sqlite-tx-cap/` local library extraction (`33bf48d`, `1,837` passing tests).
- **Follow-Up Tracks:** [`track-h-e2e-a11y-ops-spec.md`](track-h-e2e-a11y-ops-spec.md) → [`track-i-postgres-multiuser-saas-spec.md`](track-i-postgres-multiuser-saas-spec.md).
- **Related Decisions:** [`DECISIONS.md` §§14–15](../../DECISIONS.md), [`GEMINI.md`](../../GEMINI.md) (`OverloadedRecordDot`, `DuplicateRecordFields`, `NoFieldSelectors`, zero TemplateHaskell, zero new dependencies).

---

## 1. Strategic Architecture: Record-of-Functions (`LedgerStore`)

To make Bucktracker ready for **PostgreSQL (`hasql`)** and **multi-user** tenant isolation without poisoning `Domain.*` or rewriting HTTP/MCP handlers:

1. **No cross-SQL ORM (`persistent`, `beam`, `selda`):** Each backend owns idiomatic hand-written SQL and its own migration set (`migrations/` for SQLite via `libs/sqlite-tx-cap/`, future `migrations/postgres/` for `hasql`).
2. **Plain Record-of-Functions (`Store.Ledger.LedgerStore`):** Zero `mtl` repository typeclass towers and zero `UndecidableInstances`. Uses GHC 2024's global `DuplicateRecordFields`, `NoFieldSelectors`, and `OverloadedRecordDot`.
3. **One `LedgerStore` = One Ledger Scope:**
   - In local single-user SQLite mode, `mkSqliteLedgerStore :: DbPool -> LedgerStore` (and `mkSqliteLedgerStoreConn :: DbConn -> LedgerStore` for single-checkout request/test scoping) backs every method with `libs/sqlite-tx-cap/`'s `ReadTx`/`WriteTx` transactions.
   - In future multi-user Postgres mode, auth middleware constructs a tenant-scoped `LedgerStore` closing over `(pgPool, userId, ledgerId)` — every `WHERE ledger_id = ?` lives inside `Db.Postgres`, leaving `App.LedgerService` and `Api.*` 100% single-ledger and unmodified.
4. **Never expose `beginTx`/`commitTx` or `ReadTx`/`WriteTx` to `Api.*`/`App.*`:** Multi-step atomic operations remain single methods on the sub-store (e.g. `archiveIfClean`, `applyCoverOverspent`, `commitBatchWithStatus`, `updateInflow` returning `(old, new)`).
5. **Keep existing `src/Db/*.hs` and `migrations/*.sql` paths intact:** Do not mass-rename 30+ `Db.*` files and test specs; place the SQLite store adapter cleanly in `src/Db/Sqlite/Store.hs` wrapping the existing `Db.*` repositories directly.

---

## 2. Two-PR Execution Plan

### PR 1 (`T10-1`: `DECOUPLE-04` + `DECOUPLE-05`) — `Store.Ledger` Interface, `Db.Sqlite.Store` Adapter & Contract Spec
- **Branch:** `refactor/track-10-step1-ledger-store-interface`
- **Scope (Zero Churn to `Api.*` / `App.*` Yet):**
  1. **`src/Store/Ledger.hs`:** Define `LedgerStore`, its cohesive sub-stores (`AccountStore`, `CategoryStore`, `TransactionStore`, `BudgetStore`, `GoalStore`, `ImportStore`, `RecurringStore`, `ForecastStore`, `SettingsStore`, `ApiTokenStore`, `WebhookStore`, `ArchiveStore`, `ExportStore`), and `MaintenanceOps` (with `createBackup`, `checkIntegrity`, `eraseAllLedgerData`, `snapshotToFile`).
     - **Strict import rule:** `src/Store/Ledger.hs` may import **only** `Domain.*` and `base`/`containers`/`text`/`time` — **never** `Db.*` or `Database.SQLite.*`.
     - **Snapshot DTOs:** Any pure snapshot DTOs currently defined in `Db.*` (`BudgetHistorySnapshot`, `BudgetPageSnapshot`, `ForecastSnapshot`, `ExportSnapshot`, `AccountStripItem`) either already live in `Domain.*` or are moved to `Store.Ledger` (re-exported from `Db.*` so existing callers don't break in PR 1).
     - **Method coverage:** Every operation currently called by `App.LedgerService`, `Api.*`, `Api.Mcp`, `Api.V1`, `Api.Auth.Token`, and `Infra.Webhook` must be represented on its corresponding sub-store with exact post-Wave-5 types (e.g. `updateInflow`/`updateSpending` returning `IO (Either DomainError (Maybe (Transaction, Transaction)))`, `commitBatchWithStatus`, `loadCategoriesPageSnapshot`, `loadReportsPageSnapshot`, `loadSettingsPageSnapshot`, `loadPreviewPageSnapshot`, `loadCommitPageSnapshot`, `loadQuickAddSnapshot`, `insertApiToken`, `authenticateToken`, `toggleWebhookEnabled`, `listEnabledWebhooksForEvent`, `exportLedgerArchive`, `restoreLedgerArchive`).
  2. **`src/Db/Sqlite/Store.hs`:** Implement:
     - `mkSqliteLedgerStoreConn :: DbConn -> LedgerStore` (delegates each method to the matching `Db.*` function on that checked-out `DbConn`, preserving single-checkout request semantics)
     - `mkSqliteLedgerStore :: DbPool -> LedgerStore` (checks out a `DbConn` per call via `withDbConn` for `DbPool`-holding callers like `--mcp` and `Infra.Webhook`)
     - `mkSqliteMaintenance :: DbPool -> FilePath -> IO MaintenanceOps`
  3. **`test/Store/LedgerContractSpec.hs`:** Write a backend-agnostic `ledgerContractSpec :: IO LedgerStore -> Spec` executed against `mkSqliteLedgerStore` (using a migrated temp SQLite pool per test), verifying through `LedgerStore` alone (zero `Db.*` query calls in the assertions):
     - Account create / IBAN duplicate rejection / reconcile / archive-if-clean guard;
     - Category group + category create (`GroupRole`) / archive-if-clean guard;
     - Inflow, spending (with split lines), transfer, atomic `updateSpending` returning `(old, new)`, and delete;
     - Budget assignment, `moveAssignment`, `applyCoverOverspent`, and `GoalStore` upsert/delete;
     - `SettingsStore` update/read, `ApiTokenStore` create/authenticate/revoke, `WebhookStore` create/toggle/list-enabled/delete;
     - `ArchiveStore` lossless `exportArchive >>= restoreArchive IntoEmpty`.
- **Gate (`T10-1`):** `stack test --fast --ghc-options="-Werror"` (all `1,829+` Bucktracker + `8` `sqlite-tx-cap` + new `LedgerContractSpec` tests), `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`, `stack haddock --no-haddock-deps --fast`, and `hlint src/ app/ test/ libs/sqlite-tx-cap/src/` (`0` hints).

---

### PR 2 (`T10-2`: `DECOUPLE-06` + `DECOUPLE-07` + `DECOUPLE-08`) — Migrate `App.LedgerService`, `Api.*`, `Infra.Webhook` & `Main` onto `LedgerStore` + `.hlint.yaml` Lockdown
- **Branch:** `refactor/track-10-step2-migrate-api-to-ledger-store`
- **Depends On:** `T10-1` merged to `main`.
- **Scope:**
  1. **`App.LedgerService`:** Replace `conn :: DbConn` on `LedgerEnv` with `store :: LedgerStore` (zero `Db.*` imports in `src/App/**`).
  2. **`Infra.Webhook`:** Parameterize the webhook worker over `WebhookEventType -> IO [Webhook]` (supplied from `store.webhooks.listEnabledForEvent`) instead of `DbPool` (zero `Db.*` imports in `src/Infra/**`).
  3. **`Api.Monad` & `Api.*`:** Replace `appPool :: DbPool` / `ConnEnv { connDb :: DbConn }` with `appWithStore :: (LedgerStore -> IO a) -> IO a` (in SQLite mode: `withDbConn pool (action . mkSqliteLedgerStoreConn)` — preserving exact 1-checkout-per-request behavior and `SqlTraceSpec` counts!) + `appMaintenance :: Maybe MaintenanceOps`, and migrate every `src/Api/**/*.hs` module (`Accounts`, `Budget`, `Categories`, `Transactions`, `Reports`, `Recurring`, `Forecast`, `Import`, `Export`, `Settings`, `V1`, `Mcp`, `Auth.Token`) off `Db.*` onto `LedgerStore`.
  4. **`app/Main.hs`:** Construct SQLite `DbPool` + `mkSqliteLedgerStore` + `mkSqliteMaintenance` at startup and pass only `Store.Ledger` handles into `Api.application`, `Api.Mcp`, and `Infra.Webhook`.
  5. **Merge-Gate `.hlint.yaml` Lockdown (Carbon):** Restrict all `Db.*` imports in `.hlint.yaml` strictly to `Db.*`, `Main`, `Bench*`, and `test/**` — **zero `Db.*` imports permitted in `src/Api/**`, `src/App/**`, `src/Infra/**`, or `src/Store/**`!**
- **Gate (`T10-2`):** Full test suite (`1,837+` tests including `SqlTraceSpec` single-snapshot counts and `LedgerStateMachineSpec`), `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`, `stack haddock --no-haddock-deps --fast`, and `hlint src/ app/ test/ libs/sqlite-tx-cap/src/` (`0` hints).

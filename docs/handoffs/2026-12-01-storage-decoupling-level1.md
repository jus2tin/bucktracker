# Handoff: Storage Decoupling Level 1 (`DECOUPLE-01`–`DECOUPLE-03`)

- **Date:** 2026-12-01
- **Branch:** `refactor/storage-decoupling-level1` → merged `--no-ff` to `main`
- **Implementation Commits:** `80f6bff` (Level 1 boundary extraction), `6ee49f4` (adversarial audit fixes)
- **Specification:** [`docs/phases/storage-decoupling-level1-spec.md`](../phases/storage-decoupling-level1-spec.md)
- **Owner Summary:** Code by Claude; Spec, Adversarial Audit, `.hlint.yaml` Lockdown & Doc Sync by Carbon (Gemini); Release Sign-Off by Justin (PO).

---

## 1. What Shipped

1. **`src/Db/Handle.hs` (`DECOUPLE-01`):**
   - Introduced opaque `DbPool` and `DbConn` handles plus `wrapDbPool`, `wrapDbConn`, `unwrapDbConn`, and `withDbConn :: DbPool -> (DbConn -> IO a) -> IO a`.
   - Updated every exported repository function across `Db.{Account,Assignment,Budget,Category,Import,Recurring,Transaction}` to take `DbConn`.
   - Kept `Db.Transaction.{Row,Query,Write,Edit}` as `Connection`-typed internal submodules behind the `Db.Transaction` `DbConn` facade.
2. **Read-Snapshot Consolidation in `Db.*` (`DECOUPLE-01`):**
   - Moved every remaining handler-level `Db.Tx.withReadSnapshot` block into cohesive `Db.*` snapshot loaders:
     - `Db.Transaction.loadAccountsSnapshot` *(placed in `Db.Transaction` rather than `Db.Account` to avoid a `Db.Account` ↔ `Db.Transaction.Write` import cycle)*
     - `Db.Transaction.loadTransactionsPage`
     - `Db.Category.loadCategoriesSnapshot`
     - `Db.Budget.loadReportsSnapshot` (joining existing `Db.Budget.loadBudgetHistory`)
     - `Db.Recurring.loadRecurringSnapshot`
     - `Db.Import.loadImportContext` and `Db.Import.preparePreview`
3. **SQLite-Free `Api.*` & Encapsulated Backup Action (`DECOUPLE-02`):**
   - Eliminated all `Database.SQLite.Simple`, `Database.SQLite3`, and `Db.Tx` imports from `src/Api/**`, `src/Domain/**`, and `app/Main.hs`.
   - Replaced `appPool :: Pool Connection` with `DbPool` and replaced `appDbPath` / `appBackupLock` on `AppEnv` (`src/Api/Monad.hs`) with `appCreateBackup :: Maybe (IO (Either Text FilePath))`, wired once at startup via `Db.Backup.mkSerializedBackupAction`.
   - Updated `Api.View.Accounts` to hide `"Create Backup"` when `appCreateBackup` is `Nothing` (`createBackupHandler` no-ops gracefully).
4. **Automated `.hlint.yaml` Boundary Lockdown (`DECOUPLE-03`):**
   - Restricted `[Database.SQLite.Simple, Database.SQLite3]`, `Db.Tx`, and `[Db.Handle.unwrapDbConn, Db.Handle.wrapDbConn]` exclusively to `"Db.*"`, explicit `Db.Transaction.{Row,Query,Write,Edit}` submodules, and test specs (`within:` rules in `.hlint.yaml`). No `Main` exemption was required because `app/Main.hs` imports zero SQLite modules.

---

## 2. Adversarial Audit Findings Caught & Resolved (`6ee49f4`)

Before merging `refactor/storage-decoupling-level1`, Carbon's post-commit audit of `80f6bff` flagged two issues that Claude resolved cleanly in `6ee49f4`:

1. **Nested pool-checkout deadlock in `Api.Accounts.createBackupHandler`:** `mkSerializedBackupAction` borrows its own connection from `DbPool` internally, and `createBackupHandler` initially ran it *inside* `withConn` — which would hold 2 slots of the 4-connection pool simultaneously and deadlock under 4 concurrent requests. Fixed by executing `result <- liftIO (sequence maybeCreateBackup)` strictly *before* borrowing the rendering connection via `withConn`.
2. **Multi-read snapshot consistency in `Db.Import.preparePreview`:** Unified `classifyDuplicates` and `listCategories` inside one `withReadSnapshot` so preview generation reads a single consistent point-in-time WAL snapshot.

---

## 3. Verification

- `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"` → **520 examples, 0 failures, 0 compiler warnings**.
- `hlint src/ app/ test/` (after `.hlint.yaml` SQLite/`Db.Tx`/`Db.Handle` lockdown) → **No hints** (exit code `0`).
- `git grep -nE "Database\.SQLite|Db\.Tx|unwrapDbConn|wrapDbConn" src/ app/` → matches restricted exclusively to `src/Db/**`.

---

## 4. Next Up (Locked Execution Order)

1. **MTL `Has*` `ReaderT` / `ExceptT` Refactor (Option B):** [`docs/phases/mtl-has-reader-pattern-spec.md`](../phases/mtl-has-reader-pattern-spec.md) (`HasCsrfToken`, `HasCreateBackup`, `HasDbConn`, `ConnEnv`/`ConnM`/`ActionM`, `runConnMutation`, shared `Api.Form.hoistDb`).
2. **Track UX (`Steps UX-1`..`UX-5`):** [`docs/phases/phase-02-hardening-and-forecasting.md`](../phases/phase-02-hardening-and-forecasting.md) (consolidated nav, Accounts Strip, global `+ Transaction`, inline `/budget` categories, Payday Allocation & Daily Check-In happy flows).
3. **Track F (`/forecast`):** [`docs/phases/track-f-projections-spec.md`](../phases/track-f-projections-spec.md).

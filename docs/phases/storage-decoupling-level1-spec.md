# Engineering Specification — Storage Decoupling Level 1 (Hermetic `Db` Boundary)

- **Date:** 2026-12-01
- **Status:** ✅ **Complete** (implemented in commits `80f6bff` & `6ee49f4`; `.hlint.yaml` boundary lockdown & release gate merged 2026-12-01; see [`2026-12-01-storage-decoupling-level1.md`](../handoffs/2026-12-01-storage-decoupling-level1.md))
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Execute **strictly after Wave 3 (`AUDIT-29`–`AUDIT-35`)** completes and **before Option B ([`mtl-has-reader-pattern-spec.md`](mtl-has-reader-pattern-spec.md)), Track UX, and Track F (`/forecast`)** so subsequent UI tracks build on the SQLite-free `DbConn` API boundary.
- **Follow-Up Specification:** [`storage-decoupling-level2-spec.md`](storage-decoupling-level2-spec.md) (executes after Track F to introduce the swappable `LedgerStore` handle for Postgres & multi-user).

---

## 1. Goal & Why Level 1 Comes Before Track F

Right now `src/Domain/**` and `src/Api/View/**` have zero SQLite dependencies, **but `src/Api/*` still leaks SQLite internals in three ways**:

1. Every handler module (`Api.Accounts`, `Api.Budget`, `Api.Categories`, `Api.Import`, `Api.Recurring`, `Api.Reports`, `Api.Transactions`) imports `Database.SQLite.Simple (Connection)` directly and orchestrates `Db.Tx.withReadSnapshot` manually.
2. `Api.Monad.AppEnv` exposes `appPool :: Pool Connection`, `appDbPath :: FilePath`, and `appBackupLock :: MVar ()` so `Api.Accounts` can run `Db.Backup.createTimestampedBackup` directly against the local SQLite file path.
3. Because `Api.*` touches raw `Connection`, writing a new feature (like Track F) or enforcing import boundaries automatically with HLint is harder than it should be.

**Level 1 solves this cleanly without introducing abstraction boilerplate ahead of Track F:**
- Zero `Database.SQLite.Simple` or `Database.SQLite3` imports anywhere outside `src/Db/**` and tests.
- Every multi-query read snapshot moves into cohesive `Db.*` snapshot loaders (generalizing `Db.Budget.loadBudgetHistory` from `AUDIT-26`).
- `.hlint.yaml` locks the module boundary down automatically in CI.

---

## 2. Target Boundary Design (`Db.Handle`)

### 2.1 Opaque Pool & Connection Handles (`src/Db/Handle.hs`)

Introduce a lightweight module `src/Db/Handle.hs` (re-exported cleanly by `Db.Pool` / `Db.Tx` where useful) hiding `Connection` and `Pool Connection` from `Api.*`:

```haskell
module Db.Handle
  ( DbPool
  , DbConn
  , wrapDbPool       -- Db.* internal / app/Main.hs & test setup
  , wrapDbConn       -- Db.* internal
  , unwrapDbConn     -- Db.* internal ONLY (never imported by Api.*)
  , withDbConn       -- DbPool -> (DbConn -> IO a) -> IO a
  ) where
```

> **Note:** `Db.Handle` replaces raw `Connection` at the `Api.*` boundary, while inside `src/Db/*` repositories unwrap `DbConn` (or accept `Connection` internally behind `Db.*` facades) until Level 2 replaces `DbConn` altogether with `LedgerStore`.

### 2.2 Snapshot Loaders for Every Page (`Db.*`)

Every multi-table `withReadSnapshot` block currently living in `src/Api/*` moves into its owning `Db.*` repository module so `Api.*` never coordinates transactions:

| Handler (`src/Api/*`) | Current `withReadSnapshot` Reads | New `Db.*` Snapshot Function |
|---|---|---|
| `Api.Budget` | Already migrated (`AUDIT-26`) | `Db.Budget.loadBudgetHistory` |
| `Api.Accounts` | `listAccounts`, `listAllTransactions` | `Db.Transaction.loadAccountsSnapshot :: DbConn -> IO ([Account], [Transaction])` *(placed in `Db.Transaction` to avoid a `Db.Account` ↔ `Db.Transaction.Write` import cycle)* |
| `Api.Categories` | `listCategoryGroups`, `listCategories` | `Db.Category.loadCategoriesSnapshot :: DbConn -> IO ([CategoryGroup], [Category])` *(category-archive balance checks already moved into `Db.Budget.archiveCategoryIfClean`)* |
| `Api.Transactions` | `listTransactionsInMonth`, `listAccounts`, `listCategories` | `Db.Transaction.loadTransactionsPage :: DbConn -> YearMonth -> IO ([Transaction], [Account], [Category])` |
| `Api.Reports` | `listAccounts`, `listCategoryGroups`, `listCategories`, `listAllTransactions` | `Db.Budget.loadReportsSnapshot :: DbConn -> IO ([Account], [CategoryGroup], [Category], [Transaction])` *(or in `Db.Account` / `Db.Report`)* |
| `Api.Import` | `listAccounts`, `listCategories` / `listTransactionsForAccount` | `Db.Import.loadImportContext` + `Db.Import.preparePreview` |
| `Api.Recurring` | `loadBudgetHistory`, `listRecurringRules` | `Db.Recurring.loadRecurringSnapshot :: DbConn -> YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction], [RecurringRule])` |

### 2.3 Backup Encapsulation on `AppEnv` (`src/Api/Monad.hs`, `app/Main.hs`, `src/Api/Accounts.hs`)

Instead of leaking SQLite filesystem mechanics (`appDbPath`, `appBackupLock`) into `AppEnv`:

1. Replace `appDbPath :: FilePath` and `appBackupLock :: MVar ()` on `AppEnv` with:
   ```haskell
   , appCreateBackup :: Maybe (IO (Either BackupError FilePath))
     -- ^ Wired once at startup in app/Main.hs (holding the backup MVar
     -- internally and running on the configured SQLite DB). Nothing when
     -- running against a backend without file-level local backups.
   ```
2. Update `Api.Accounts`:
   - `createBackupHandler` simply runs `askCreateBackup >>= ...` without touching `appDbPath`, `withMVar`, or `Db.Backup.createTimestampedBackup`.
   - `Api.View.Accounts` hides the `"Create Backup"` control when `appCreateBackup` is `Nothing` (no-op or `404`/`400` if posted directly).
3. Update `test/Api/Setup.hs` and `app/Main.hs` to construct the backup action cleanly via a small helper in `Db.Backup` (`mkSerializedBackupAction :: DbPool -> FilePath -> IO (IO (Either BackupError FilePath))`).

### 2.4 Automated HLint Enforcement (`.hlint.yaml`, Carbon-owned)

Once `DECOUPLE-01`–`DECOUPLE-03` land, Carbon updates `.hlint.yaml` (`within:` includes explicit `Db.Transaction.{Row,Query,Write,Edit}` submodules alongside `"Db.*"`, and no `Main` exception was needed because `app/Main.hs` imports zero SQLite modules):

```yaml
- modules:
    - {name: [Database.SQLite.Simple, Database.SQLite3], within: ["Db.*", Db.Transaction.Row, Db.Transaction.Query, Db.Transaction.Write, Db.Transaction.Edit, Db.Setup, "*Spec", "*.*Spec", "*.*.*Spec"], message: "Keep SQLite imports strictly inside Db.* (Storage Decoupling Level 1)."}
    - {name: Db.Tx, within: ["Db.*", Db.Transaction.Row, Db.Transaction.Query, Db.Transaction.Write, Db.Transaction.Edit, Db.TxSpec], message: "Keep transaction coordination strictly inside Db.* (Storage Decoupling Level 1)."}
- functions:
    - {name: [Db.Handle.unwrapDbConn, Db.Handle.wrapDbConn], within: ["Db.*", Db.Transaction.Row, Db.Transaction.Query, Db.Transaction.Write, Db.Transaction.Edit], message: "Never unwrap or construct raw DbConn outside Db.* (Storage Decoupling Level 1)."}
```

---

## 3. Atomic Ticket Queue (`DECOUPLE-01`–`DECOUPLE-03`)

- **`DECOUPLE-01` (`Db.Handle` & `Db.*` Snapshot Loaders):** Add `src/Db/Handle.hs` (`DbPool`, `DbConn`), update `Db.*` public entry points (or add typed wrappers in `Db.*`) to accept `DbConn` cleanly, and extract `loadAccountsSnapshot`, `loadCategoriesSnapshot`, `loadTransactionsPage`, `loadReportsSnapshot`, `loadImportContext`, and `loadRecurringSnapshot` wrapped in `withReadSnapshot`.
- **`DECOUPLE-02` (SQLite-Free `Api.*` Handlers & Backup Action on `AppEnv`):** Remove every `Database.SQLite.Simple` and `Db.Tx` import from `src/Api/**`, replace `appPool` with `DbPool`, replace `appDbPath`/`appBackupLock` with `appCreateBackup :: Maybe (IO (Either Text FilePath))` (returning a user-safe message or `BackupError`), and wire `app/Main.hs` + `test/Api/Setup.hs`.
- **`DECOUPLE-03` (Verification & `.hlint.yaml` Lockdown):** Confirm zero SQLite/`Db.Tx`/`unwrapDbConn` references in `src/Api` and `src/Domain`; Carbon adds the `.hlint.yaml` module/function rules and verifies `hlint src/ app/ test/` + `stack test --fast --ghc-options="-Werror"`.

---

## 4. Acceptance Criteria

- [x] Zero `Database.SQLite.*` imports anywhere in `src/Api/**` or `src/Domain/**`.
- [x] Zero `Db.Tx.withReadSnapshot` or `withImmediateTransaction*` calls anywhere in `src/Api/**`.
- [x] `AppEnv` contains zero SQLite file paths (`appDbPath`) or lock primitives (`appBackupLock`).
- [x] All existing `hspec` + `QuickCheck` tests pass with zero warnings (`-Werror`) and zero HLint hints.

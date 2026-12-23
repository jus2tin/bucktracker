# Local Library Extraction Spec — `libs/sqlite-tx-cap/`

- **Author:** Carbon (Architect)
- **Date:** 2026-12-23
- **Status:** Complete (merged `ab2fbea` + `7f4f611`; `1,829` Bucktracker + `8` `sqlite-tx-cap` tests passing, `0` HLint hints)
- **Branch:** `refactor/extract-sqlite-tx-cap-local-lib`
- **Zero New Hackage Dependencies:** Uses only packages already in `stack.yaml`'s `lts-24.68` snapshot and already depended on by `bucktracker`.

---

## Goal & Architectural Guarantee

Extract Bucktracker's domain-agnostic SQLite infrastructure into a standalone local Cabal/Stack package under `libs/sqlite-tx-cap/` (`packages: [".", "libs/sqlite-tx-cap"]` in `stack.yaml`). Because `sqlite-tx-cap` has **zero dependency on `bucktracker`**, GHC enforces at compile time that the SQLite capability-token, tracing, pool, migration, backup, and corrupt-row layers can never couple to `Domain.*`, `Api.*`, or `App.*` — and makes the package directly reusable in future Haskell projects.

---

## Package Layout (`libs/sqlite-tx-cap/`)

```text
libs/sqlite-tx-cap/
  package.yaml
  sqlite-tx-cap.cabal            -- generated via hpack / stack
  src/
    Database/SQLite/TxCap.hs            -- clean top-level re-export facade
    Database/SQLite/TxCap/Error.hs      -- CorruptDatabaseRow, requireRight, requireJust
    Database/SQLite/TxCap/Handle.hs     -- opaque DbPool, DbConn, wrapDbPool, wrapDbConn, tracedDbConn, unwrapDbConn, withDbConn, dbConnSqlTraceMs
    Database/SQLite/TxCap/Exec.hs       -- sqlQuery, sqlQuery_, sqlExecute, sqlExecute_, sqlExecuteMany, sqlLastInsertRowId, sqlChanges, traceSlowQuery
    Database/SQLite/TxCap/Tx.hs         -- opaque ReadTx, WriteTx, readTxConn, writeTxConn, withReadTx, withWriteTx, withWriteTxE, writeAsRead, withImmediateTransaction, withImmediateTransactionE, withReadSnapshot
    Database/SQLite/TxCap/Sql.hs        -- queryRead, queryRead_, queryScalarRead, queryExistsRead, executeWrite, executeWrite_, executeWriteMany, lastInsertRowIdWrite, changesWrite, archiveByIdWrite, unarchiveByIdWrite, queryScalar, queryExists, archiveById, unarchiveById
    Database/SQLite/TxCap/Backup.hs     -- BackupError, checkIntegrity, backupTo, createTimestampedBackup, pruneBackups, mkSerializedBackupAction, onlineStepPages, offlineStepPages, onlineYieldMicros, offlineYieldMicros
    Database/SQLite/TxCap/Migrations.hs -- MigrationError, runMigrationsFrom, hasPendingUpgradeIn, fkRebuildMarker
    Database/SQLite/TxCap/Pool.hs       -- PoolConfig, defaultPoolConfigFor, createPoolWith, withConnection, closePool, PreMigrationBackupFailed, MaintenanceMode, MaintenanceOpenError, openExistingForMaintenance, withReadTx, withWriteTx, withWriteTxE, writeAsRead
  test/
    Spec.hs                             -- standalone library unit tests (compile & run independently via `stack test sqlite-tx-cap`)
```

### Compiler & Extension Alignment (`libs/sqlite-tx-cap/package.yaml`)
- Match Bucktracker's `language: GHC2024`, `default-extensions`, and `ghc-options` (including `-Wall`, `-Wunused-packages`, `-haddock`, `-Winvalid-haddock`).
- Dependencies strictly limited to the minimal subset already in `lts-24.68`:
  - `base`, `bytestring`, `containers`, `direct-sqlite`, `directory`, `filepath`, `mtl`, `resource-pool`, `safe-exceptions`, `sqlite-simple`, `text`, `time`, `uuid`.
  - Test suite (`sqlite-tx-cap-test`): `base`, `directory`, `filepath`, `hspec`, `mtl`, `sqlite-simple`, `sqlite-tx-cap`, `temporary`, `text`.

---

## Clean Decoupling of the 3 Bucktracker-Specific Seams

1. **Eventlog Spans (`Database.SQLite.TxCap.Tx`):**
   - Replace `Infra.Trace.withSpanIO` with a local 6-line `withSpanIO` helper using `Debug.Trace.traceEventIO` + `Control.Exception.Safe.bracket_` (exact same `"START sql:read-tx"` / `"STOP sql:read-tx"` and `"START sql:write-tx"` / `"STOP sql:write-tx"` eventlog markers, zero runtime overhead without `+RTS -l`).
2. **Migrations Directory (`Database.SQLite.TxCap.Migrations`):**
   - Parameterize `runMigrationsFrom :: FilePath -> DbConn -> IO ()` and `hasPendingUpgradeIn :: FilePath -> DbConn -> IO Bool` over `migrationsDir :: FilePath` (no `Paths_bucktracker` import!).
   - Bucktracker's thin `src/Db/Migrations.hs` supplies `getDataDir </> "migrations"` and re-exports `MigrationError`, `runMigrations`, `runMigrationsFrom`, `hasPendingUpgrade`, `hasPendingUpgradeIn`, `fkRebuildMarker`.
3. **Pool Configuration (`Database.SQLite.TxCap.Pool`):**
   - Define `data PoolConfig = PoolConfig { dbPath :: FilePath, migrationsDir :: FilePath, sqlTraceMs :: Maybe Int, logPrefix :: Text, maxConnections :: Int, preMigrationBackupKeep :: Int }` with `defaultPoolConfigFor :: FilePath -> FilePath -> PoolConfig` (`sqlTraceMs = Nothing`, `logPrefix = "sqlite-tx-cap"`, `maxConnections = 4`, `preMigrationBackupKeep = 10`) and `createPoolWith :: PoolConfig -> IO (Pool Connection)`.
   - Bucktracker's thin `src/Db/Pool.hs` builds `PoolConfig` with `getDataDir </> "migrations"` and `logPrefix = "bucktracker"` (preserving the exact `"bucktracker: SQL trace enabled (statements >= Nms)"` log line!) and re-exports `withReadTx`, `withWriteTx`, `withWriteTxE`, `writeAsRead`, `closePool`, `openExistingForMaintenance`, `MaintenanceMode`, `MaintenanceOpenError`, `PreMigrationBackupFailed`.

---

## Zero-Churn Facades in Bucktracker (`src/Db/*.hs`)

- Keep Bucktracker's `src/Db/{Error,Handle,Exec,Tx,Backup,Migrations,Pool}.hs` as thin re-export / config facades over `Database.SQLite.TxCap.*`, and keep `src/Db/Sql.hs` re-exporting `Database.SQLite.TxCap.Sql` + `Database.SQLite.TxCap.Exec` alongside Bucktracker's domain-specific `isActiveCategory` / `isActiveCategoryTx` / `requireActiveCategory` / `requireActiveCategoryTx`.
- Because all existing module paths and exported symbols in `Db.*` stay identical, **zero callers in `Db.*`, `Api.*`, `App.*`, `bench/**`, or `test/**` need invasive churn**, and every existing `.hlint.yaml` rule stays intact!
- **Note on `Database.SQLite.TxCap.Sql` vs `Db.Tx`:** `Database.SQLite.TxCap.Backup`, `Database.SQLite.TxCap.Migrations`, and `Database.SQLite.TxCap.Pool` import `Database.SQLite.TxCap.Exec` directly (not `Db.Sql`).

---

## Spec-First Concrete Assertions & Acceptance Criteria

- [ ] **Standalone build & test:** `stack test sqlite-tx-cap --fast --ghc-options="-Werror"` passes independently with its own `libs/sqlite-tx-cap/test/Spec.hs` covering:
  1. `withWriteTx` commit + `writeAsRead` intra-tx read + `withReadTx` observation on a file-backed pool;
  2. `withWriteTxE` rollback on `Left` and `withImmediateTransaction` rollback on `COMMIT`-time deferred FK violation;
  3. `CorruptDatabaseRow` (`requireRight` / `requireJust` throwing exact `{ table, rowId, detail }`);
  4. `runMigrationsFrom` applying numbered `.sql` files + `REQUIRES-FOREIGN-KEYS-OFF` `finally` re-enabling `PRAGMA foreign_keys = ON` even on error;
  5. `backupTo` + `checkIntegrity` producing a verified copy on a real file-backed DB.
- [ ] **Full workspace gate:**
  - `stack test --fast --ghc-options="-Werror"` passes all `1,829+` Bucktracker tests + all new `sqlite-tx-cap` tests with `-haddock -Winvalid-haddock` under `-Werror`.
  - `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"` builds clean.
  - `stack haddock --no-haddock-deps --fast` builds clean for both packages.
  - `hlint src/ app/ test/` passes with `0` hints (flag in report any `.hlint.yaml` `within:` additions Carbon should make to lint `libs/sqlite-tx-cap/` too).

# Bucktracker — Daily-Driver Operator's Runbook

This runbook covers day-to-day operation of a local Bucktracker instance: where your ledger lives on disk, how SQLite WAL sidecar files behave, how to back up and restore safely without corrupting data, how to verify database and accounting integrity, and how to test or reset safely.

---

## 1. Starting the App & Locating Your Data

### Default Database Locations
When `BUCKTRACKER_DB_PATH` is not set, Bucktracker resolves the platform XDG data directory via `System.Directory.getXdgDirectory XdgData "bucktracker"` (`src/Config.hs`):

| Platform | Default Database Path | Default Backup Directory |
|---|---|---|
| **Windows** | `%APPDATA%\bucktracker\bucktracker.db`<br>*(typically `C:\Users\<You>\AppData\Roaming\bucktracker\bucktracker.db`)* | `%APPDATA%\bucktracker\backups\` |
| **Linux** | `${XDG_DATA_HOME:-~/.local/share}/bucktracker/bucktracker.db` | `${XDG_DATA_HOME:-~/.local/share}/bucktracker/backups/` |
| **macOS** | `~/Library/Application Support/bucktracker/bucktracker.db` | `~/Library/Application Support/bucktracker/backups/` |

### Environment Variables
- `BUCKTRACKER_PORT` — Loopback HTTP port on `127.0.0.1` (`1–65535`, default: `8080`). The server binds strictly to `127.0.0.1` and is never exposed on LAN interfaces.
- `BUCKTRACKER_DB_PATH` — Explicit non-empty path to the SQLite `.db` file. Parent directories are created automatically on first run.

### Building a Release Binary (`flag(release)`)
- **Fast local TDD:** `stack test --fast` builds at `-O0` for fast incremental compilation.
- **Standard build:** `stack build` uses Stack's default `-O1`.
- **Production / stripped `-O2` release binary:** Pass `--flag bucktracker:release` (`stack build --flag bucktracker:release --ghc-options="-Werror"` or `stack install --flag bucktracker:release`) to enable `-O2`, `-split-sections`, and `-optl-s`. Benchmarks (`stack bench --flag bucktracker:release`) measure both the library and `bucktracker-bench` at `-O2`.

### Crucial Rule: Understand SQLite WAL Sidecar Files
Bucktracker runs SQLite in **Write-Ahead Logging (`WAL`)** mode. While the server is running (or after an unclean kill), three files exist side by side:
1. `bucktracker.db` — Main database pages
2. `bucktracker.db-wal` — Uncheckpointed committed transactions!
3. `bucktracker.db-shm` — Shared-memory WAL index

> **WARNING — Never copy, move, or delete `bucktracker.db` by itself while `bucktracker.db-wal` exists!**
> Recent transactions live in `.db-wal` until SQLite checkpoints them into `.db`. Copying `.db` alone while the app is open produces an incomplete or corrupt snapshot, and replacing `.db` while leaving an old `.db-wal` behind **will corrupt the database**. Always use the Online Backup workflow (§2) or stop the server completely first.

---

## 2. Backup & Restore Workflow

### 2.1 Taking a Safe Backup

#### Option A — Online Backup While Running (Recommended)
Uses SQLite's online backup API (`src/Db/Backup.hs`), staging in a UUID-named `<dest>.<uuid>.tmp` file in 100-page chunks (with 10 ms yields and `SQLITE_BUSY` retries), verifying `PRAGMA integrity_check(10)` on the copy, and atomically renaming it into place with zero `-wal` sidecar needed:
- **Automatic pre-migration backups (`Db.Pool.createPool`):** Whenever an already-initialized database has pending `.sql` migrations (`Db.Migrations.hasPendingUpgrade`), Bucktracker automatically writes `<dbDir>/backups/pre-migration-YYYYMMDD-HHMMSS-NN.db` (retaining the newest `10`) *before* applying any migration, aborting startup if the backup fails.
- **Web UI:** Click **Create Backup** on `/accounts` (`POST /accounts/backup`) → writes `<dbDir>/backups/bucktracker-YYYYMMDD-HHMMSS-NN.db` (retaining the newest `20`), serialized via `appBackupLock`, and verifies `PRAGMA integrity_check` automatically.
- **CLI:**
  *(Both `--backup` and `--integrity-check` open existing databases via `Db.Pool.openExistingForMaintenance`, exiting non-zero on missing files without creating an empty database, running pending migrations, or changing WAL mode. Use `--init-db` first if you need to create and migrate a fresh database file without starting Warp.)*
  ```powershell
  # Optional: create & migrate an empty DB without starting the server
  stack exec bucktracker-exe -- --init-db

  # Writes <dbDir>/backups/manual-YYYYMMDD-HHMMSS-NN.db (retains newest 20)
  stack exec bucktracker-exe -- --backup

  # Or write to a specific external/cloud-synced folder (e.g. OneDrive / USB)
  stack exec bucktracker-exe -- --backup "D:\Backups\bucktracker-2026-11-30.db"

  # Lossless schema-independent JSON archive export & restore (Track 7)
  stack exec bucktracker-exe -- --export-archive "D:\Backups\ledger.json"
  stack exec bucktracker-exe -- --import-archive "D:\Backups\ledger.json" --into-empty
  stack exec bucktracker-exe -- --import-archive "D:\Backups\ledger.json" --replace-with-backup

  # Forensic GDPR erasure (PRAGMA secure_delete + VACUUM + WAL truncate)
  stack exec bucktracker-exe -- --erase-ledger --confirm-erase

  # Disposable dev DB reset (backs up to backups/pre-reset-*.db first if present)
  stack exec bucktracker-exe -- --reset-db --yes-i-am-sure
  ```
- **SQLite CLI alternative (on any SQLite ≥ 3.27):**
  ```powershell
  sqlite3 "$env:APPDATA\bucktracker\bucktracker.db" "VACUUM INTO 'D:/Backups/bucktracker-manual.db';"
  ```

#### Option B — Offline File Copy (Server Stopped)
1. Stop `bucktracker-exe` (`Ctrl+C`) so SQLite folds `.db-wal` cleanly into `.db`.
2. Verify `bucktracker.db-wal` is either absent or `0` bytes (if non-empty, copy **all three** `.db`, `.db-wal`, and `.db-shm` together, or fold first with `sqlite3 bucktracker.db "PRAGMA wal_checkpoint(TRUNCATE);"`).
3. Copy `bucktracker.db` to your backup destination.

### 2.2 Restoring from a Backup (Step-by-Step)

1. **Stop the Bucktracker server completely** (`Ctrl+C` and confirm no `bucktracker-exe` process is running).
2. **Verify the backup file *before* restoring it:**
   ```powershell
   sqlite3 "D:\Backups\bucktracker-2026-11-27.db" "PRAGMA integrity_check; PRAGMA foreign_key_check;"
   ```
   Confirm `integrity_check` prints `ok` and `foreign_key_check` prints zero rows.
3. **Quarantine (do not immediately delete) the current live files** — including both WAL sidecars:
   ```powershell
   $dir = "$env:APPDATA\bucktracker"
   $stamp = Get-Date -Format "yyyyMMdd-HHmmss"
   if (Test-Path "$dir\bucktracker.db")     { Move-Item "$dir\bucktracker.db"     "$dir\bucktracker.pre-restore-$stamp.db" }
   if (Test-Path "$dir\bucktracker.db-wal") { Move-Item "$dir\bucktracker.db-wal" "$dir\bucktracker.pre-restore-$stamp.db-wal" }
   if (Test-Path "$dir\bucktracker.db-shm") { Move-Item "$dir\bucktracker.db-shm" "$dir\bucktracker.pre-restore-$stamp.db-shm" }
   ```
4. **Copy the verified backup into place:**
   ```powershell
   Copy-Item "D:\Backups\bucktracker-2026-11-27.db" "$dir\bucktracker.db"
   ```
5. **Start Bucktracker** (`stack run`). Any newer `.sql` migrations added since the backup was taken will apply automatically on startup.

---

## 3. Database & Financial Integrity Checks

### 3.1 Physical & Referential Integrity
Run via CLI (opens strictly read-only via `openExistingForMaintenance`, `PRAGMA query_only = ON`, exits non-zero if missing):
```powershell
stack exec bucktracker-exe -- --integrity-check
```
Or directly via `sqlite3`:
```sql
PRAGMA integrity_check;     -- Expected: ok
PRAGMA foreign_key_check;   -- Expected: (empty output)
```

### 3.2 Domain Invariant Sanity Queries (Read-Only SQL)
You can independently audit Bucktracker's core financial invariants directly in `sqlite3` at any time:

```sql
-- 1. Invariant 2: Every transfer must have exactly 2 legs summing to 0 cents
SELECT transfer_id, COUNT(*) AS legs, SUM(amount) AS net_cents
FROM transactions
WHERE kind = 'transfer'
GROUP BY transfer_id
HAVING legs <> 2 OR net_cents <> 0;
-- Expected: 0 rows

-- 2. Invariant 5: Every categorized transaction must have >= 1 split line
SELECT t.id, t.date, t.payee
FROM transactions t
LEFT JOIN transaction_lines tl ON tl.transaction_id = t.id
WHERE t.kind = 'categorized'
GROUP BY t.id
HAVING COUNT(tl.id) = 0;
-- Expected: 0 rows

-- 3. No categorized spending on Tracking accounts
SELECT t.id, a.name
FROM transactions t
JOIN accounts a ON a.id = t.account_id
WHERE t.kind = 'categorized' AND a.type = 'tracking';
-- Expected: 0 rows

-- 4. No transfer mixing On-Budget and Tracking accounts
SELECT t.transfer_id
FROM transactions t
JOIN accounts a1 ON a1.id = t.account_id
JOIN accounts a2 ON a2.id = t.counterpart_account_id
WHERE t.kind = 'transfer'
  AND (a1.type = 'tracking') <> (a2.type = 'tracking');
-- Expected: 0 rows
```

---

## 4. Safe Scratch Testing, Seeding & Resetting

### Running an Isolated Scratch / Demo Ledger (Never Touch Real Data!)
When manually testing UI changes, bank statement imports, or migrations, **always** point `BUCKTRACKER_DB_PATH` (and a separate port if your real instance is running) at a scratch path outside `%APPDATA%\bucktracker`:

```powershell
# PowerShell: spin up a disposable demo instance on port 8081
$env:BUCKTRACKER_PORT = "8081"
$env:BUCKTRACKER_DB_PATH = "$env:TEMP\bucktracker-demo.db"
stack run
```
*(Remember `.gitignore` ignores `*.db`, `*.db-wal`, and `*.db-shm`, though keeping scratch DBs in `$env:TEMP` avoids cluttering the repository working tree.)*

### Cleanly Resetting a Database from Scratch
Bucktracker requires no manual seed script — `Db.Migrations.runMigrations` builds the complete schema automatically whenever the database file does not exist:
1. Stop the server (`Ctrl+C`).
2. Back up first if the file holds anything you might ever want again (§2.1).
3. Delete **all three** files (`bucktracker.db`, `bucktracker.db-wal`, `bucktracker.db-shm`).
4. Start `stack run` — a fresh database is created and migrated automatically.

---

## 5. Performance Profiling & SQLite Query-Plan Diagnostics

*(Full benchmark & `-eventlog` specification lives in [`phases/profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md).)*

### 5.1 Isolated GHC Cost-Centre & Heap Profiling (Without Invalidating `--fast` Dev Cache)
Always pass `--work-dir .stack-work-prof` when building with `--profile` so you never trigger a full rebuild of your normal `.stack-work` dev cache:
```powershell
stack build --work-dir .stack-work-prof --profile
stack exec --work-dir .stack-work-prof bucktracker-exe -- +RTS -p -hc -s -RTS
```
- Inspect `bucktracker-exe.prof` for top CPU/allocation cost centres, and convert `.hp` / `.eventlog` (`+RTS -l-agu`) via `eventlog2html` or **ThreadScope**.

### 5.2 Inspecting SQLite Index Usage (`EXPLAIN QUERY PLAN`)
To verify that register, import-dedup, and split-line queries hit covering/composite indexes with zero `SCAN` or `USE TEMP B-TREE FOR ORDER BY`:
```powershell
sqlite3 "$env:APPDATA\bucktracker\bucktracker.db" "EXPLAIN QUERY PLAN SELECT id, account_id, date FROM transactions WHERE account_id = 1 ORDER BY date DESC, id DESC;"
```
- Automated regression checks for all 6 hot-path queries live in `test/Db/QueryPlanSpec.hs` (run automatically on every `stack test`).

### 5.3 Opt-In Slow-Query Tracing (`BUCKTRACKER_SQL_TRACE_MS`)
To log slow SQL statement templates to `stderr` in local development (defaults to unset/off with zero overhead; **never** logs bind parameter values or PII):
```powershell
$env:BUCKTRACKER_SQL_TRACE_MS = "5"
stack run
```

### 5.4 Running the 10-Year Synthetic Benchmarks (`stack bench`)
`bucktracker-bench` (`bench/Main.hs`) prints Unicode units (`μs`) via `tasty-bench`. On Windows, ensure your console codepage/output encoding is UTF-8 first so Stack's output relay never crashes on `μ`:
```powershell
chcp 65001
[Console]::OutputEncoding = [System.Text.Encoding]::UTF8
stack bench
```
*(To capture a GHC eventlog from the server executable: `stack exec bucktracker-exe -- +RTS -l -RTS` writes `bucktracker-exe.eventlog` with `Infra.Trace.withSpanIO` DB markers for ThreadScope / `eventlog2html`.)*

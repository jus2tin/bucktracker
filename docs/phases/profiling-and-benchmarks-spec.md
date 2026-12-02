# Engineering Specification — GHC Profiling, SQLite Query-Plan Gates & 10-Year Synthetic Stress Benchmarks

- **Date:** 2026-12-02
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Execute alongside or immediately after [`codebase-modernization-spec.md`](codebase-modernization-spec.md) (`MOD-1` & `MOD-2`) to measure before/after memory and latency gains quantitatively.
- **Parent Audit:** [`../reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](../reviews/2026-12-02-deep-maintenance-and-vision-audit.md) §2

> **Note for Claude:** Do NOT touch `package.yaml` or `src/` while finishing Track UX on `feat/track-ux-step4`.

---

## 1. Goals

Give Bucktracker permanent, low-friction observability into **CPU time, GHC heap allocations, retainer/thunk leaks, Warp thread contention, and SQLite query plans** so performance regressions are caught deterministically at `50,000+` transactions long before real-world usage slows down.

---

## 2. GHC RTS, Eventlog & Cost-Centre Instrumentation

### 2.1 Zero-Overhead Always-On Eventlog & RTS Stats (`package.yaml`)
Update `bucktracker-exe` `ghc-options` for production/profiling readiness:
```yaml
executables:
  bucktracker-exe:
    main:                Main.hs
    source-dirs:         app
    ghc-options:
    - -threaded
    - -rtsopts
    - -eventlog
    - '"-with-rtsopts=-N -T -A32m -qn4"'
```
- **`-T`:** Enables `GHC.Stats.getRTSStats` (~0% runtime overhead!), allowing an internal `/debug/metrics` or CLI `--stats` report to read live `gcdetails_allocated_bytes`, `max_live_bytes`, and max GC pause nanoseconds directly in Haskell!
- **`-eventlog`:** Zero overhead unless `+RTS -l` is passed at launch; produces `bucktracker-exe.eventlog` inspectable in **ThreadScope** and **`eventlog2html`**.
- **`-A32m -qn4`:** Raises nursery size from 1 MB to 32 MB so folding 50,000 transactions allocates inside L3 cache without triggering dozens of minor GCs per HTTP request.

### 2.2 Domain & DB Eventlog Phase Markers (`src/Infra/Trace.hs`)
Wrap `Debug.Trace.traceEventIO` in a tiny sanctioned module `src/Infra/Trace.hs` *(whitelisted in `.hlint.yaml` `within: [Infra.Trace]`)*:
```haskell
module Infra.Trace (withSpanIO) where

import Control.Exception.Safe (bracket_)
import Debug.Trace (traceEventIO)
import Data.Text (Text)
import qualified Data.Text as Text

withSpanIO :: Text -> IO a -> IO a
withSpanIO label =
  bracket_
    (traceEventIO ("START " <> Text.unpack label))
    (traceEventIO ("STOP "  <> Text.unpack label))
```
Instrument:
1. `Db.Tx.withReadTx` / `withWriteTx` / `withWriteTxE` (`"sql:read-tx"`, `"sql:write-tx"`)
2. `Db.Snapshot.loadBudgetHistory` (`"snapshot:budget-history"`)
3. `Db.Import.commitImportBatch` (`"import:commit-batch"`)

### 2.3 Developer Heap-Profiling Recipe (Documented in `docs/RUNBOOK.md`)
```powershell
# Build with cost-centres enabled in an isolated work-dir so --fast dev cache stays warm:
stack build --work-dir .stack-work-prof --profile

# Run stress benchmark or live server generating time/allocation + biography heap profile:
stack exec --work-dir .stack-work-prof bucktracker-bench -- +RTS -p -hc -l-agu -RTS

# Render interactive HTML flamegraphs & heap bands (via eventlog2html):
eventlog2html bucktracker-bench.eventlog
```

---

## 3. SQLite Query-Plan Gate & Slow-Query Tracer

### 3.1 Automated `EXPLAIN QUERY PLAN` Regression Spec (`test/Db/QueryPlanSpec.hs`)
Create an Hspec suite running `EXPLAIN QUERY PLAN <sql>` on an initialized SQLite database and asserting on the `detail :: Text` rows:
1. **`listTransactionsForAccount`** (`WHERE account_id = ? ORDER BY date DESC, id DESC`): asserts `SEARCH transactions USING INDEX idx_transactions_account_date` and **asserts absence** of `"USE TEMP B-TREE"` and `"SCAN"`.
2. **`listTransactionsInMonth`** (`WHERE date >= ? AND date < ? ORDER BY date DESC, id DESC`): asserts `SEARCH transactions USING INDEX idx_transactions_date` and **zero** `"USE TEMP B-TREE"`.
3. **`fetchLinesGrouped`** (`SELECT transaction_id, category_id, amount FROM transaction_lines WHERE transaction_id IN (...) ORDER BY transaction_id, id`): asserts **`USING COVERING INDEX idx_transaction_lines_tx_covering`** (zero heap table lookups!).
4. **`transactionExistsWithHash`**: asserts `USING COVERING INDEX idx_transactions_account_import_hash`.
5. **`hasActiveRecurringRules`**: asserts `USING COVERING INDEX idx_recurring_rules_cat_active`.
6. **`listAssignmentsForMonth`**: asserts `SEARCH assignments USING PRIMARY KEY (year=? AND month=?)` (single clustered `WITHOUT ROWID` range scan!).

### 3.2 Opt-In Statement Timing Hook (`BUCKTRACKER_SQL_TRACE_MS`)
In `Config.hs` & `Db.Pool.openConfigured`:
- Support optional `BUCKTRACKER_SQL_TRACE_MS` (e.g. `5` ms threshold, `Nothing` by default).
- When set in local dev, attach `Database.SQLite.Simple.setTrace` (or timing wrapper inside `Db.Sql` query helpers using `GHC.Clock.getMonotonicTimeNSec`) logging statement templates (never PII bind parameters!) whenever execution exceeds the threshold.

---

## 4. Synthetic 10-Year Benchmark Suite (`bench/Main.hs` via `tasty-bench`)

### 4.1 Deterministic Synthetic Ledger Generator (`bench/BenchWorld.hs`)
Generate reproducible (`mkStdGen 42`, zero QuickCheck randomness jitter) multi-year ledgers at three scales:
- **Small (1 year):** 6 accounts, 8 groups, 30 categories, 360 assignments, **2,000 transactions** (~2,600 lines).
- **Medium (5 years):** 8 accounts, 10 groups, 40 categories, 2,400 assignments, **15,000 transactions** (~20,000 lines).
- **Large (10 years):** 12 accounts, 12 groups, 50 categories, 6,000 assignments, **50,000 transactions** (~68,000 lines).

### 4.2 Benchmark Targets & Performance Budgets (`package.yaml` `benchmarks:`)
Add `bucktracker-bench` (`tasty-bench`, zero TH, depends only on `base` + `bucktracker` + `tasty-bench` + `temporary`):
1. **Pure Domain Benchmarks (In-Memory `[Transaction]`):**
   - `Domain.Budget.rolloverMonths` (1y / 5y / 10y): target **< 8 ms** and **< 12 MiB** allocated at 50,000 transactions.
   - `Domain.Report.buildNetWorthSeries` + `buildSpendingBreakdown` + `buildCashFlowSeries` (10y): target **< 6 ms** at 50,000 transactions.
   - `Domain.Import.Camt053.parseCamt053` & `AbnTab.parseAbnTab` (500-entry synthetic statement): target **< 4 ms**.
2. **End-to-End SQLite WAL Snapshot Benchmarks (Temp File DB):**
   - `GET /budget` snapshot + Lucid HTML render at 50,000 transactions:
     - Uncached full fold: **< 25 ms** (and **< 3 ms** with SQL monthly pre-aggregation!).
     - `PRAGMA data_version` generation-cache hit: **< 0.5 ms**!
   - `POST /import/commit` (500-row batch commit): target **< 15 ms** (down from ~80+ ms with 2,500 unbatched statements).
   - `Db.Import.classifyDuplicates` (500 rows against 50,000 existing rows): target **< 5 ms**.

---

## 5. Acceptance Criteria

- [ ] `stack bench` compiles cleanly under `-Werror` and runs all 1y/5y/10y pure + SQLite benchmarks in `< 20 seconds`.
- [ ] `test/Db/QueryPlanSpec.hs` runs automatically in `stack test` (< 10 ms) and fails CI if any index regression introduces `USE TEMP B-TREE` or unintended `SCAN`.
- [ ] `bucktracker-exe` builds with `-eventlog` and `-T` enabled, documented in `docs/RUNBOOK.md`.

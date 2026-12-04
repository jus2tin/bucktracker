# Engineering Specification — GHC Profiling, SQLite Query-Plan Gates & 10-Year Synthetic Stress Benchmarks

- **Date:** 2026-12-04
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Baseline:** `main` at `fbf1606` (`703` passing tests, `0` warnings under `-Werror`, `0` HLint hints)
- **Parent Audit:** [`../reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](../reviews/2026-12-02-deep-maintenance-and-vision-audit.md) §2

> **Note for Claude:** Execute on branch `feat/profiling-and-benchmarks` from `main` (`fbf1606`). `.hlint.yaml` already whitelists `Debug.Trace` `within: [Infra.Trace]`.

---

## 1. Goals

Give Bucktracker permanent, low-friction observability into **CPU time, GHC heap allocations, retainer/thunk leaks, Warp thread contention, and SQLite query plans** so performance regressions are caught deterministically at `50,000+` transactions long before real-world usage slows down.

---

## 2. GHC RTS, Eventlog & Cost-Centre Instrumentation

### 2.1 Zero-Overhead Always-On Eventlog & RTS Stats (`package.yaml`)
`bucktracker-exe` in `package.yaml` already sets `-threaded`, `-rtsopts`, and `"-with-rtsopts=-N -T -A32m -qn4"`. Add `-eventlog`:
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
2. `Db.Budget.loadBudgetHistory` (`"snapshot:budget-history"`)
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
Create an Hspec suite running `EXPLAIN QUERY PLAN <sql>` on an initialized SQLite database (matching the current `migrations/0001..0006` schema — composite covering/`WITHOUT ROWID` upgrades wait for `schema-squash-v1-spec.md`) and asserting on the `detail :: Text` rows:
1. **`listTransactionsForAccount`** (`WHERE account_id = ? ORDER BY date DESC, id DESC`): asserts `USING INDEX idx_transactions_account_id` and **asserts absence** of `"SCAN transactions"`.
2. **`listTransactionsInMonth`** (`WHERE date >= ? AND date < ? ORDER BY date DESC, id DESC`): asserts `USING INDEX idx_transactions_date` and **asserts absence** of `"SCAN transactions"` and `"USE TEMP B-TREE"`.
3. **`fetchLinesGrouped`** (`SELECT transaction_id, category_id, amount FROM transaction_lines WHERE transaction_id IN (...) ORDER BY transaction_id, id`): asserts `USING INDEX idx_transaction_lines_transaction_id` and **asserts absence** of `"SCAN transaction_lines"`.
4. **`transactionExistsWithHash`**: asserts `USING` + `idx_transactions_account_import_hash` and **asserts absence** of `"SCAN transactions"`.
5. **`hasActiveRecurringRules`**: asserts `USING` + `idx_recurring_rules_active_cat` and **asserts absence** of `"SCAN recurring_rules"`.
6. **`listAssignmentsForMonth`**: asserts `USING INDEX idx_assignments_year_month` and **asserts absence** of `"SCAN assignments"`.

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
Add a `benchmarks: bucktracker-bench:` section in `package.yaml` (`main: Main.hs`, `source-dirs: bench`, `ghc-options: [-threaded, -rtsopts, '"-with-rtsopts=-N -T -A32m -qn4"']`, `dependencies: [bucktracker, tasty-bench, deepseq, random, temporary, sqlite-simple, time, containers, bytestring, lucid, wai, wai-extra, http-types, vault]` — zero new library or executable dependencies!):
1. **Pure Domain Benchmarks (In-Memory `[Transaction]`):**
   - `Domain.Budget.rolloverMonths` (1y / 5y / 10y): target **< 8 ms** and **< 12 MiB** allocated at 50,000 transactions.
   - `Domain.Report.buildNetWorthSeries` + `buildSpendingBreakdown` + `buildCashFlowSeries` (10y): target **< 6 ms** at 50,000 transactions.
   - `Domain.Import.Camt053.parseCamt053` & `AbnTab.parseAbnTab` (500-entry synthetic statement): target **< 4 ms**.
2. **End-to-End SQLite WAL Snapshot + HTTP/Lucid/`gzip` Benchmarks (Temp File DB):**
   - `Db.Budget.loadBudgetHistory` + Lucid `budgetContent` render at 50,000 transactions (measured and reported as current baseline).
   - **End-to-End WAI `Api.application` (`GET /budget` & `GET /reports` with `Accept-Encoding: gzip` at 15k/50k transactions):** times full SQLite query plans, category/recurring evaluation, Lucid HTML serialization, and `gzip` compression, forcing the complete compressed response body (`LBS.length` via `nfIO`) and reporting payload byte sizes alongside latency.
   - `Db.Import.commitImportBatch` (500-row batch commit): target **< 25 ms**.
   - `Db.Import.classifyDuplicates` (500 rows against 50,000 existing rows): target **< 10 ms**.

### 4.3 Benchmark Honesty & Anti-Gaming Guardrails
1. **Pinned Realistic Scale:** Always benchmark against the fixed 1y (`2k`), 5y (`15k`), and 10y (`50k` transactions, 30–50 categories + recurring rules) datasets in `BenchWorld.hs` — never 10-row toy SQLite DBs where $O(n^2)$ queries hide.
2. **Full-Stack HTTP + Lucid + `gzip` Coverage:** Never benchmark pure domain folds alone; keep the end-to-end `Api.application` (`GET /budget` / `GET /reports`, `Accept-Encoding: gzip`) benchmarks in `bench/Main.hs` so SQLite plans, Lucid rendering, and `gzip` payload size stay covered.
3. **Prevent Dead-Code Elimination & CAF Memoization:** Force every benchmark result with `nf` / `nfIO` (evaluating `NFData` or strict `Int64`/`BS.ByteString` byte lengths — never bare `whnf` on lazy lists or unrendered `Html ()` thunks) and pass inputs as arguments (`nf f input`, never closed-over top-level CAFs).
4. **Optimization PR Gate (`GEMINI.md` §6 / `CLAUDE.md`):** Any optimization PR is rejected unless both `stack test --fast --ghc-options="-Werror"` passes (all sealed smart-constructor invariants and exact integer-cent math preserved) and `stack bench` demonstrates a statistically significant improvement (no trading correctness or clarity for ~2% noise).
5. **No Cargo-Cult Pragmas (`-ddump-simpl` / `+RTS -T` Allocated Bytes):** Every new performance pragma (`INLINE`, `INLINABLE`, `SPECIALIZE`, `UNPACK`) must be justified with either `-ddump-simpl` (GHC Core showing the intended unboxing/specialization/inlining) or concrete `tasty-bench` allocation metrics (`+RTS -T` allocated bytes, not wall-clock nanoseconds alone). Any pragma that does not measurably cut heap allocations or runtime on the benchmark must be rejected/removed.

---

## 5. Acceptance Criteria

- [ ] `stack bench` compiles cleanly under `-Werror` and runs all 1y/5y/10y pure + SQLite benchmarks in `< 20 seconds`.
- [ ] `test/Db/QueryPlanSpec.hs` runs automatically in `stack test` (< 10 ms) and fails if any index regression introduces `USE TEMP B-TREE` or unintended `SCAN`.
- [ ] `bucktracker-exe` builds with `-eventlog` and `-T` enabled (`docs/RUNBOOK.md` synced by Carbon post-merge).
- [ ] `BUCKTRACKER_SQL_TRACE_MS` validated via `Config.validateSqlTraceMs` (optional `Maybe Int`, `Nothing` by default) and wired into `Db.Pool` without logging PII bind parameters.

### 5.1 Spec-First Concrete Assertions & Mutation Spot-Check (`GEMINI.md` §6)

Claude must implement tests covering these exact positive and negative cases and follow the Red-Green + mutation spot-check protocol in `CLAUDE.md`:

1. **`test/Db/QueryPlanSpec.hs`:**
   - *Positive:* All 6 core queries above report their expected `USING INDEX ...` / `USING ...` plan details without `SCAN <table>` (and without `USE TEMP B-TREE` on `listTransactionsInMonth`).
   - *Negative (Non-Vacuous Self-Check):* Running the same `EXPLAIN QUERY PLAN` helper on an intentionally unindexed filter (e.g. `SELECT id FROM transactions WHERE payee = ?`) reports `SCAN transactions`, proving the helper detects full-table scans rather than passing trivially.
2. **`Config.validateSqlTraceMs` (`test/ConfigSpec.hs` or `test/Db/PoolSpec.hs`):**
   - *Positive:* `validateSqlTraceMs "5" == Right 5`, `validateSqlTraceMs "1" == Right 1`.
   - *Negative:* `validateSqlTraceMs "0"`, `validateSqlTraceMs "-5"`, and `validateSqlTraceMs "abc"` all return `Left ...`.
3. **`Infra.Trace.withSpanIO`:**
   - *Positive & Negative:* Preserves exact return value under normal execution (`withSpanIO "test:span" (pure (42 :: Int))` returns `42`) and rethrows synchronous exceptions cleanly (`bracket_`).
4. **Required Post-Implementation Mutation Spot-Check:**
   - Temporarily mutate one of the tested SQL queries in `QueryPlanSpec` (or drop/bypass an index in a scratch run, e.g. filtering `transactions` on `payee`), run `stack test` to confirm `QueryPlanSpec` fails loudly, revert cleanly, and report the result.

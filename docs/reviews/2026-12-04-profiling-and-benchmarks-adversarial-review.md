# Profiling & 10-Year Benchmarks Adversarial Security & Correctness Audit

- **Date:** 2026-12-04
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `5c1c0d5` (`feat(profiling): GHC eventlog/RTS stats, SQL query-plan gate & 10y synthetic bench suite`) on branch `feat/profiling-and-benchmarks`
- **Resolution Commit:** `1f62e1d` (`fix(bench): PROF-01..03 benchmark-integrity fixes from the adversarial review`)
- **Specification:** [`docs/phases/profiling-and-benchmarks-spec.md`](../phases/profiling-and-benchmarks-spec.md)
- **Verdict:** **PASS — RESOLVED IN `1f62e1d`** (cleared for merge to `main`; all `PROF-01`..`PROF-03` criteria verified, `719` passing tests under `-Werror`, `0` HLint hints, and `14/14` honest baseline benchmarks captured).

---

## 1. Verified Strengths & Tautological-Test Audit

1. **Eventlog Span Markers & Sanctioned `Debug.Trace` Boundary (`src/Infra/Trace.hs`, `src/Db/Tx.hs`, `src/Db/Budget.hs`, `src/Db/Import.hs`):**
   - `Infra.Trace.withSpanIO` wraps `Control.Exception.Safe.bracket_` cleanly (`START` / `STOP` `traceEventIO`), has zero overhead unless `+RTS -l` is enabled, is whitelisted strictly `within: [Infra.Trace]` in `.hlint.yaml`, and is verified for return-value preservation, single execution, and exception propagation in `test/Infra/TraceSpec.hs`.
2. **Opt-In PII-Free Slow-Query Tracer (`src/Config.hs`, `src/Db/Pool.hs`, `src/Db/Handle.hs`, `src/Db/Sql.hs`):**
   - `BUCKTRACKER_SQL_TRACE_MS` defaults to `Nothing` (zero timing calls when unset), validates strictly positive integer milliseconds (`Config.validateSqlTraceMs`, positive/negative boundary tests in `test/ConfigSpec.hs`), and `Db.Sql.traceSlowQuery` logs only static `fromQuery sql` templates to `stderr` — never runtime bind parameters (`params`).
3. **Non-Vacuous `EXPLAIN QUERY PLAN` Regression Gate (`test/Db/QueryPlanSpec.hs`):**
   - Asserts `USING INDEX` / `USING COVERING INDEX` and absence of `SCAN <table>` across all 6 core hot-path queries against real `migrations/0001..0006` indexes, includes the mandatory negative unindexed `transactions.payee` `SCAN transactions` self-check, and passed its post-implementation mutation spot-check.
4. **Deterministic Multi-Scale Synthetic Harness (`bench/BenchWorld.hs`, `bench/Main.hs`):**
   - Uses deterministic `mkStdGen 42` across isolated 1y (`2k`), 5y (`15k`), and 10y (`50k` transactions) temp-file SQLite pools, sets UTF-8 stdout/stderr for Windows `tasty-bench` output, verifies dry-run HTTP `200` + `gzip` byte sizes, and checks actual `countAllTransactions` row counts.

---

## 2. Adversarial Audit Findings (`PROF-01`..`PROF-03`)

### `PROF-01` [HIGH] Shared-Thunk Bug Evaluates `parseCamt053` / `parseAbnTab` Only Once, Skipping Parser Timing

- **Locations:**
  - `bench/Main.hs:157-158` (`runBenchmarks`)
- **Failure Mechanic:**
  1. Lines `157-158` read:
     ```haskell
     , bench "parseCamt053 (500 entries)" (nf digestParsed (parseCamt053 camt053Fixture))
     , bench "parseAbnTab (500 entries)" (nf digestParsed (parseAbnTab abnTabFixture))
     ```
  2. In `tasty-bench`, `nf f x` evaluates `f x` on each iteration by applying `f` to a shared `x`. Here `x` is `(parseCamt053 camt053Fixture)` / `(parseAbnTab abnTabFixture)` — so GHC/the RTS evaluates the parser **once** on iteration 1 and shares that `Either` thunk across every remaining iteration, timing only `digestParsed` (`sum . map ...`) rather than XML/TAB parsing!
- **Acceptance Criteria:**
  - [x] Change `bench/Main.hs:157-158` to `nf (digestParsed . parseCamt053) camt053Fixture` and `nf (digestParsed . parseAbnTab) abnTabFixture` so every iteration parses from the `LBS.ByteString` fixture.
- **Status:** Resolved (`1f62e1d`).

---

### `PROF-02` [HIGH] `commitImportBatch` Benchmark Skips All Writes After Iteration 1 & Mutates `largePool`

- **Locations:**
  - `bench/Main.hs:167-172, 275-276` (`runBenchmarks`, `digestCommit`)
- **Failure Mechanic:**
  1. `commitImportBatch (500 rows)` runs repeatedly against `largePool` using fixed `importRows` (fixed `importHash` values). Iteration #1 inserts 500 rows and returns `Right (500, 0)`; **every subsequent measured iteration** hits `ExactDuplicate` and skips all 500 rows (`Right (0, 500)`, performing zero `INSERT`s).
  2. `digestCommit = either (const (-1)) (uncurry (+))` returns `500` for both `(500, 0)` and `(0, 500)`, hiding the fact that `commitImportBatch` stopped inserting after iteration 1.
  3. Meanwhile, those 500 newly committed rows mutate `largePool` in-place *before* `classifyDuplicates` (`:171`) and `http (gzip)` (`:176-178`) execute on that same pool.
- **Acceptance Criteria:**
  - [x] Run `commitImportBatch` against a dedicated isolated `Large` pool (`commitPool`) so `largePool` remains strictly immutable at 50,000 rows for `classifyDuplicates` and `http (gzip)`.
  - [x] Give each measured iteration unique `ImportHash` values (e.g., via an `IORef Int` counter suffixing `row.importHash`), and verify/force `imported == length importRows` (returning `imported` or calling `error` if `imported /= length importRows` or `Left`) so `commitImportBatch` genuinely writes 500 new rows on every iteration.
- **Status:** Resolved (`1f62e1d`).

---

### `PROF-03` [MEDIUM] Global `RelStDev 0.30` Weakens Pure `domain` Benchmark Precision

- **Location:** `bench/Main.hs:148-180`
- **Finding:**
  Applying `map (localOption (RelStDev 0.30))` at the top level loosens even the fast, deterministic `"domain"` benchmarks (`rolloverMonths`, `reports`, `parseCamt053`, `parseAbnTab`) to a 30% relative standard deviation target, where real 10–25% regressions or improvements would disappear into noise.
- **Acceptance Criteria:**
  - [x] Scope `localOption (RelStDev 0.30)` strictly to the noisy `"db"` and `"http (gzip)"` `bgroup`s, keeping `tasty-bench`'s default `RelStDev 0.05` on `"domain"`.
  - [x] Re-run `stack bench` (with UTF-8 console encoding) and include the full untouched baseline output (`domain`, `db`, `http (gzip)`, `+RTS -T` allocations, and `gzip` byte sizes) in the commit/status update so Carbon can log it on `main`.
- **Status:** Resolved (`1f62e1d`, paired with `mkTimeout 15s` on `"domain"` to bound GC-pause jitter on `rolloverMonths/10y`).

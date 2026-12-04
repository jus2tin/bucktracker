# Bucktracker — Current Status & Next Step

- **Updated:** 2026-12-04
- **Full Roadmap:** [`docs/ROADMAP.md`](ROADMAP.md)

## Where We Are Right Now

- **`main`:** Track UX (`Steps UX-1`..`UX-6`) and **Codebase Modernization (`MOD-1`..`MOD-4`)** shipped (`703` passing tests, `0` warnings under `-Werror`, `0` HLint hints).
- **Next Up:** **Profiling & 10-Year Stress Benchmarks** (`-eventlog`, `tasty-bench` `50k`-tx suite, `EXPLAIN QUERY PLAN` spec, `BUCKTRACKER_SQL_TRACE_MS` — [`profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md)).

## Immediate Next Steps (In Order)

1. **Profiling & Benchmarks:** `-eventlog`, `tasty-bench` 10-year (`50k` txs) suite, `EXPLAIN QUERY PLAN` gate ([`profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md)).
2. **Track F (`/forecast`)** → **Track G (`payee_rules`, search, EU imports)** → **Settings, Rollover Algebra & Goals** → **GDPR Archive (`--export-archive`)**.
3. **SQLite v1 Schema Squash** ([`schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md)) — right before importing your real personal ledger.
4. **JSON + `/api/v1` Plugin API + `--mcp`** → **Level 2 `LedgerStore` / Track H / Track I**.

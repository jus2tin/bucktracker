# Bucktracker — Current Status & Next Step

- **Updated:** 2026-12-02
- **Full Roadmap:** [`docs/ROADMAP.md`](ROADMAP.md)

## Where We Are Right Now

- **`main` (`4c5b0ee`):** Track UX **Steps UX-1..UX-3** shipped (`594` passing tests, `0` warnings, `0` HLint hints).
- **In-Flight (`feat/track-ux-step4`):** Claude is mid-flight on **Step UX-4** (triage bar, Activity deep-links, `POST /budget/move` + overspending nudge).
  - Pre-audit ready for Claude: [`docs/reviews/2026-12-02-ux4-inflight-pre-audit.md`](reviews/2026-12-02-ux4-inflight-pre-audit.md) (`UX4-01`..`UX4-06`).

## Immediate Next Steps (In Order)

1. **Finish Track UX:** Claude completes `Step UX-4` + `UX4-01`..`06` fixes + `Step UX-5` (CSS/JS polish) → merge `feat/track-ux-step4` to `main`.
2. **Codebase Modernization (`MOD-1`..`MOD-4`):** GHC 9.10 extensions, algebraic `Domain`, `ReadTx`/`WriteTx` `Db` fix, `esbuild` + TypeScript + `Idiomorph` + `⌘K` ([`codebase-modernization-spec.md`](phases/codebase-modernization-spec.md)).
3. **Profiling & Benchmarks:** `-eventlog`, `tasty-bench` 10-year (`50k` txs) suite, `EXPLAIN QUERY PLAN` gate ([`profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md)).
4. **Track F (`/forecast`)** → **Track G (`payee_rules`, search, EU imports)** → **Settings, Rollover Algebra & Goals** → **GDPR Archive (`--export-archive`)**.
5. **SQLite v1 Schema Squash** ([`schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md)) — right before importing your real personal ledger.
6. **JSON + `/api/v1` Plugin API + `--mcp`** → **Level 2 `LedgerStore` / Track H / Track I**.

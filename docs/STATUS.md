# Bucktracker — Current Status & Next Step

- **Updated:** 2026-12-03
- **Full Roadmap:** [`docs/ROADMAP.md`](ROADMAP.md)

## Where We Are Right Now

- **`main`:** Track UX **Steps UX-1..UX-4** shipped (`628` passing tests, `0` warnings, `0` HLint hints).
- **Next Up (`Step UX-5`):** CSS design tokens/pills/sticky headers/progressive row disclosure in `static/app.css`, primary `Checking` default order, and CSP-safe `payeeCategoryMemory` in `static/app.js`.

## Immediate Next Steps (In Order)

1. **Finish Track UX:** Claude implements `Step UX-5` (CSS/JS polish & smart form defaults) → **Step UX-6** (Architect Gate: adversarial audit, full doc sync, and `main` merge).
2. **Codebase Modernization (`MOD-1`..`MOD-4`):** GHC 9.10 extensions, algebraic `Domain`, `ReadTx`/`WriteTx` `Db` fix, `esbuild` + TypeScript + `Idiomorph` + `⌘K` ([`codebase-modernization-spec.md`](phases/codebase-modernization-spec.md)).
3. **Profiling & Benchmarks:** `-eventlog`, `tasty-bench` 10-year (`50k` txs) suite, `EXPLAIN QUERY PLAN` gate ([`profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md)).
4. **Track F (`/forecast`)** → **Track G (`payee_rules`, search, EU imports)** → **Settings, Rollover Algebra & Goals** → **GDPR Archive (`--export-archive`)**.
5. **SQLite v1 Schema Squash** ([`schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md)) — right before importing your real personal ledger.
6. **JSON + `/api/v1` Plugin API + `--mcp`** → **Level 2 `LedgerStore` / Track H / Track I**.

# Bucktracker — Current Status & Next Step

- **Updated:** 2026-12-04
- **Full Roadmap:** [`docs/ROADMAP.md`](ROADMAP.md)

## Where We Are Right Now

- **`main`:** Track UX (`Steps UX-1`..`UX-6`) and **Codebase Modernization Waves `MOD-1`, `MOD-2` (`MOD2-01`..`04`), `MOD-3a`, & `MOD-3b`** shipped (`681` passing tests, `0` warnings under `-Werror`, `0` HLint hints).
- **Next Up (`MOD-4`):** `esbuild` + `lightningcss` TypeScript/CSS asset pipeline, HTMX `Idiomorph` DOM morphing, native HTML `popover` action menus, global `⌘K` command palette, content-hashed asset URLs, and `gzip` middleware ([`codebase-modernization-spec.md`](phases/codebase-modernization-spec.md)).

## Immediate Next Steps (In Order)

1. **Codebase Modernization (`MOD-4`):** `esbuild` + TypeScript + `Idiomorph` + native `popover`s + `⌘K` palette ([`codebase-modernization-spec.md`](phases/codebase-modernization-spec.md) §5).
2. **Profiling & Benchmarks:** `-eventlog`, `tasty-bench` 10-year (`50k` txs) suite, `EXPLAIN QUERY PLAN` gate ([`profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md)).
3. **Track F (`/forecast`)** → **Track G (`payee_rules`, search, EU imports)** → **Settings, Rollover Algebra & Goals** → **GDPR Archive (`--export-archive`)**.
4. **SQLite v1 Schema Squash** ([`schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md)) — right before importing your real personal ledger.
5. **JSON + `/api/v1` Plugin API + `--mcp`** → **Level 2 `LedgerStore` / Track H / Track I**.

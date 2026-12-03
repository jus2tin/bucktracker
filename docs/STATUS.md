# Bucktracker — Current Status & Next Step

- **Updated:** 2026-12-03
- **Full Roadmap:** [`docs/ROADMAP.md`](ROADMAP.md)

## Where We Are Right Now

- **`main`:** Track UX (`Steps UX-1`..`UX-6`) and **Codebase Modernization Wave `MOD-1`** shipped (`663` passing tests, `0` warnings under `-Werror`, `0` HLint hints).
- **Next Up (`MOD-2`):** Two-tier `ReadTx`/`WriteTx` `Db` enforcement (closing the `CorruptRow` race), shared `Db.Sql` + `StandaloneDeriving` `Db.Field`, batch SQL (`executeMany`), and `optparse-applicative` CLI ([`codebase-modernization-spec.md`](phases/codebase-modernization-spec.md)).

## Immediate Next Steps (In Order)

1. **Codebase Modernization (`MOD-2`..`MOD-4`):** Two-tier `ReadTx`/`WriteTx` `Db` (`MOD-2`) → Servant `NamedRoutes` & typed `Api.Import` (`MOD-3`) → `esbuild` + TypeScript + `Idiomorph` + `⌘K` (`MOD-4`) ([`codebase-modernization-spec.md`](phases/codebase-modernization-spec.md)).
2. **Profiling & Benchmarks:** `-eventlog`, `tasty-bench` 10-year (`50k` txs) suite, `EXPLAIN QUERY PLAN` gate ([`profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md)).
3. **Track F (`/forecast`)** → **Track G (`payee_rules`, search, EU imports)** → **Settings, Rollover Algebra & Goals** → **GDPR Archive (`--export-archive`)**.
4. **SQLite v1 Schema Squash** ([`schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md)) — right before importing your real personal ledger.
5. **JSON + `/api/v1` Plugin API + `--mcp`** → **Level 2 `LedgerStore` / Track H / Track I**.

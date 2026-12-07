# Bucktracker — Current Status & Next Step

- **Updated:** 2026-12-07
- **Full Roadmap:** [`docs/ROADMAP.md`](ROADMAP.md)

## Where We Are Right Now

- **`main`:** Track UX (`Steps UX-1`..`UX-6`), **Codebase Modernization (`MOD-1`..`MOD-4`)**, **Profiling & 10-Year Stress Benchmarks**, **Retrospective QuickCheck Lawfulness + CI Hardening**, and **Track F Step F-1** (`Domain.Projection`, `0007_forecast_scenarios`, `Db.Forecast`) shipped (`804` passing tests, `0` warnings under `-Werror`, `0` HLint hints, `14/14` untouched baseline benchmarks logged in [`2026-12-04-profiling-and-benchmarks-baseline.md`](handoffs/2026-12-04-profiling-and-benchmarks-baseline.md)).
- **Next Up:** **Track F Step F-2 — `/forecast` Routes, SVG Continuation Chart & UI** (`Api.Forecast`, `Api.View.Forecast`, `Api.Svg`, `Api.Html` nav, `frontend/css/` + `command-palette.ts` + `npm run build` — [`track-f-projections-spec.md`](phases/track-f-projections-spec.md)).

## Immediate Next Steps (In Order)

1. **Track F Step F-2 (`/forecast` API + UI):** `NamedRoutes ForecastRoutes`, `ForecastPageView`, `Api.Svg` solid→dashed continuation chart, CSS + `⌘K` route, `Api.ForecastSpec` + `SecuritySpec` ([`track-f-projections-spec.md`](phases/track-f-projections-spec.md) §5, §6.1, §7).
2. **Track G (`payee_rules`, search, EU imports)** → **Settings, Rollover Algebra & Goals** → **GDPR Archive (`--export-archive`)**.
3. **SQLite v1 Schema Squash** ([`schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md)) — right before importing your real personal ledger.
4. **JSON + `/api/v1` Plugin API + `--mcp`** → **Level 2 `LedgerStore` / Track H / Track I**.

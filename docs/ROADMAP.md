# Bucktracker — Master Execution Roadmap & Track Queue

- **Last Updated:** 2026-12-08
- **Governance Index:** [`docs/README.md`](README.md)
- **Deep-Dive Architecture & Product Vision:** [`reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](reviews/2026-12-02-deep-maintenance-and-vision-audit.md)

This document is the single source of truth for **what is active right now, what runs next, and how tracks depend on each other**.

---

## Execution Dependency Graph

```mermaid
flowchart TD
    UX["1. Track UX Complete (Steps UX-1..UX-6)"]
    MOD["2. Codebase Modernization & UX Pipeline (MOD-1..MOD-4: GHC 9.10, ReadTx/WriteTx, Idiomorph, esbuild, ⌘K)"]
    PROF["3. Profiling & 10-Year Stress Benchmarks (tasty-bench, -eventlog, QueryPlanSpec)"]
    TF["4. Track F: Projections & Saved Scenarios (/forecast)"]
    TG["5. Track G: Search, Payee Rules & Dutch Bank CSV/CAMT Pack"]
    SET["6. Settings, Rollover Algebra, Category Goals & Credit-Card Envelopes (/settings)"]
    GDPR["7. Lossless Portable Ledger Archive & GDPR Erase (/export, --export-archive)"]
    SQUASH["8. Canonical SQLite v1 Schema Squash (Single STRICT / WITHOUT ROWID 0001_initial.sql)"]
    API["9. Content-Negotiated JSON + /api/v1 Plugin API + Webhooks + --mcp"]
    L2["10. Storage Decoupling Level 2 (LedgerStore) -> Track H (Playwright/Docker) -> Track I (Postgres/Multi-User)"]

    UX --> MOD
    MOD --> PROF
    MOD --> TF
    TF --> TG
    TG --> SET
    SET --> GDPR
    GDPR --> SQUASH
    SQUASH --> API
    API --> L2
```

---

## Ordered Track Queue

| # | Track / Milestone | Status | Primary Spec / Ticket Sheet | Key Outcomes |
|---:|---|---|---|---|
| **1** | **Track UX (`Steps UX-1`..`UX-6`)** | ✅ **Complete** | [`phases/phase-02-hardening-and-forecasting.md`](phases/phase-02-hardening-and-forecasting.md)<br>+ [`handoffs/2026-12-03-track-ux-redesign.md`](handoffs/2026-12-03-track-ux-redesign.md) | Consolidated `<nav>`, persistent `#accounts-strip`, global `+ Transaction` modal, inline `/budget` category CRUD, Payday/Overspending loops, triage bar, CSS design tokens/pills, Checking-first defaults, and CSP-safe `payeeCategoryMemory` (`632` passing tests). |
| **2** | **Codebase Modernization (`MOD-1`..`MOD-4`)** | ✅ **Complete** | [`phases/codebase-modernization-spec.md`](phases/codebase-modernization-spec.md)<br>+ [`phases/mod-4-frontend-pipeline-and-ux-spec.md`](phases/mod-4-frontend-pipeline-and-ux-spec.md) | GHC 9.10 extensions, algebraic `Domain` (`jordanSplit`, packed `YearMonth`, `IdMap`), two-tier `ReadTx`/`WriteTx` `Db` (`CorruptRow` fix), typed `Api.Import` + `NamedRoutes`, `Idiomorph` + `AssetManifest` + `gzip`, `esbuild`+`lightningcss` TS/CSS pipeline + `frontend.sha256` gate, native `popover="auto"`, & `⌘K` palette (`703` passing tests). |
| **3** | **Profiling & Stress Benchmarks** | ✅ **Complete** | [`phases/profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md)<br>+ [`handoffs/2026-12-04-profiling-and-benchmarks-baseline.md`](handoffs/2026-12-04-profiling-and-benchmarks-baseline.md) | `-eventlog` + `-A32m`, `Infra.Trace`, `BUCKTRACKER_SQL_TRACE_MS`, `QueryPlanSpec` (`6` queries + `SCAN` negative check), `tasty-bench` 1y/5y/10y (`50k` txs) + `http (gzip)` untouched baseline (`719` passing tests, `14/14` bench). |
| **4** | **Track F — Future Projections (`/forecast`)** | ✅ **Complete** (`Steps F-1` & `F-2` ✅) | [`phases/track-f-projections-spec.md`](phases/track-f-projections-spec.md) | `3m..24m` runway + `5y..20y` net-worth compounding, named scenarios, emergency runway KPI, continuation SVG chart (`848` passing tests). |
| **5** | **Track G — Search, Payee Rules & EU Imports** | ✅ **Complete** (`Steps G-1..G-4` ✅) | [`phases/track-g-daily-driver-polish-spec.md`](phases/track-g-daily-driver-polish-spec.md) | Multi-facet `/transactions` search + pagination, `payee_rules` auto-categorization, quick-budget helpers, ING/Rabobank/Bunq/YNAB CSV & CAMT.053 pack, formula-safe `/export` (`1,010` passing tests). |
| **6** | **User Settings, Rollover Algebra & Goals** | ✅ **Complete** (`Steps SET-1..SET-4` ✅) | [`phases/track-settings-and-budget-algebra-spec.md`](phases/track-settings-and-budget-algebra-spec.md) | Theme/accent/density/`nl-NL` settings (`/settings`), configurable rollover (`StrictRtaReset` vs. `CarryCategoryDebt` vs. `SweepToRta`/`CapCarryAt`), Category Goals, Credit-Card payment envelopes, *Spaarpotjes* parity (`1,175` passing tests). |
| **7** | **Portable Ledger Archive & GDPR** | 🟡 **Next Up** | [`phases/gdpr-portable-bundle-spec.md`](phases/gdpr-portable-bundle-spec.md) | Lossless `BucktrackerArchiveV1` JSON export/restore (`export-archive`/`import-archive`), formula-safe CSVs, `VACUUM` GDPR hard erase. |
| **8** | **Canonical SQLite v1 Schema Squash** | 🎯 **Real-Data Gate** | [`phases/schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md) | Fold `0001..000N` into one `STRICT`, `WITHOUT ROWID`, native-`CHECK` `0001_initial.sql` right before importing real personal finances. |
| **9** | **JSON Content-Negotiation, Plugin API & `--mcp`** | ⏳ Queued | [`phases/track-api-json-plugins-spec.md`](phases/track-api-json-plugins-spec.md) | `PageResponse a` (`HTML` + `JSON`, `422` `UVerb`), `/api/v1/*` + OpenAPI 3.1, scoped `bt_pat_` tokens, HMAC webhooks, `bucktracker-exe --mcp`. |
| **10** | **Level 2 `LedgerStore` → Track H → Track I** | 🔮 Horizon | [`phases/storage-decoupling-level2-spec.md`](phases/storage-decoupling-level2-spec.md)<br>[`phases/track-h-e2e-a11y-ops-spec.md`](phases/track-h-e2e-a11y-ops-spec.md)<br>[`phases/track-i-postgres-multiuser-saas-spec.md`](phases/track-i-postgres-multiuser-saas-spec.md) | Pure `LedgerStore` handle, Playwright E2E, zero-PII JSON logger, Docker + Caddy Stage 1, and optional `hasql` PostgreSQL + OIDC multi-user SaaS. |

---

## Completed Milestones (`main`)

- **Phase 1 (`v0.1.0-rc`)** — Domain, SQLite, Servant/Lucid/HTMX MVP
- **Track A & `v0.1.1` Polish** — Offline vendored Pico CSS / HTMX / Alpine CSP, inline `/budget` assign, dynamic splits, live reconcile, two-way guarded archiving
- **Track B (`v0.1.0`)** — CSRF/CSP/`Host` security middleware, SQLite WAL single-checkout snapshots, chunked verified online backups, `-Werror` + HLint CI
- **Track C** — ABN AMRO `CAMT.053` & `.TAB` bank import with window-invariant `ImportHash` dedup & IBAN matching
- **Track D** — Zero-JS inline SVG Net-Worth, Spending & Cash-Flow `/reports`
- **Track E** — Recurring obligations, sinking-fund accruals & one-click *"Fund Recurring"* (`/recurring`)
- **Hardening Waves 1–3 (`AUDIT-16`..`AUDIT-35`), Storage Decoupling Level 1 & MTL `Has*` Pattern** — `OverloadedRecordDot` encapsulation, overflow-safe parsers, `safe-exceptions`, `Api.View.*` split, opaque `Db.Handle`, `ConnM`/`ActionM`
- **Track UX (`Steps UX-1`..`UX-6`)** — `sort_order` & `last_reconciled_at`, consolidated `<nav>`, persistent `#accounts-strip`, global `+ Transaction` modal, inline `/budget` category CRUD, Payday/Overspending loops, daily check-in triage bar, clickable Activity deep-links, pure `planMoveMoney` + atomic `POST /budget/move`, CSS design tokens/pills/sticky headers/progressive disclosure, Checking-first defaults, and CSP-safe `payeeCategoryMemory` (`632` passing tests)
- **Codebase Modernization (`MOD-1`..`MOD-4`)** — GHC 9.10 extensions, algebraic `Domain` (`IdMap`, `YearMonth`, `jordanSplit`), two-tier `ReadTx`/`WriteTx` `Db` (`CorruptRow` fix, `Db.Sql`, `Cli`), typed `Api.Import` (`VaultMultipart`) + `NamedRoutes` + `*PageView`, `Idiomorph` morphing, `AssetManifest` + `gzip`, `esbuild`/`lightningcss` TS/CSS pipeline + `static/frontend.sha256` staleness gate, native `popover="auto"` menus, and `⌘K` command palette (`703` passing tests)
- **Profiling & 10-Year Stress Benchmarks** — `-eventlog`, `Infra.Trace.withSpanIO`, `BUCKTRACKER_SQL_TRACE_MS`, `QueryPlanSpec`, and deterministic `1y`/`5y`/`10y` (`50k` txs) `tasty-bench` + `http (gzip)` untouched baseline (`719` passing tests, `14/14` benchmarks in `153.15s`)
- **Track F — Future Projections (`/forecast`)** — Pure `Domain.Projection` scenario engine, `migrations/0007_forecast_scenarios.sql` + `Db.Forecast` (`ForecastSnapshot`, atomic clone), `Api.Forecast` (`NamedRoutes`), `Api.View.Forecast` + `Api.Svg.continuationChart`, and `parsePercentToBasisPoints` (`848` passing tests, `0` HLint hints)
- **Track G — Search, Payee Rules & EU Imports/Export** — Pure `Domain.Transaction.Filter` global `/transactions` search + pagination (`TG1-01`), `migrations/0008_payee_rules.sql` + `Domain.Import.Rules` + `Db.PayeeRule` (`TG2-01`..`02`), `CopyAssignmentMode`/`coverOverspentPlan` on `/budget`, `Domain.Import.Csv` (Generic EU & YNAB presets, `TG4-01`..`02`), and formula-safe `/export/ledger.{csv,json}` (`1,010` passing tests, `0` HLint hints)
- **Track 6 — User Settings, Rollover Algebra, Category Goals & Credit-Card Envelopes (`Steps SET-1`..`SET-4`)** — Singleton `user_settings` + `nl-NL` / `en-US` formatting + themes (`/settings`, `0009`), Jordan-split parametric rollover (`0010`, `ALG-1`), category targets / goals + *"Fund Underfunded"* (`0011`, `GOAL-1`), `CreditCard` payment envelopes + generalized conservation law inside `rolloverMonthsWith` (`0012`, `SET4-01`..`03`), and Dutch *Spaarpotjes* parity (`1,175` passing tests, `0` HLint hints)

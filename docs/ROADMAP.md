# Bucktracker — Master Execution Roadmap & Track Queue

- **Last Updated:** 2026-12-15
- **Governance Index:** [`docs/README.md`](README.md)
- **Deep-Dive Architecture & Product Vision:** [`reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](reviews/2026-12-02-deep-maintenance-and-vision-audit.md)
- **Whole-Repo Invariant, Algebra & Ecosystem Audit:** [`reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md`](reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md)

This document is the single source of truth for **what is active right now, what runs next, and how tracks depend on each other**.

---

## Execution Dependency Graph

```mermaid
flowchart TD
    SET["6. Track 6 Complete: Settings, Rollover Algebra, Goals & Credit-Card Envelopes (1,175 tests)"]
    T71["7a. Track 7 Step T7-1 Complete: Pure Domain.Archive, Db.Archive, GDPR Erase & CLI (1,203 tests)"]
    A36["7b. AUDIT-36 (PR 1 — Complete): CLI FK Safety, GHC2024 Baseline, Boundary Fixes & Dead-Code Pruning (1,211 tests)"]
    T72["7c. Track 7 Step T7-2 Complete: Web /export Bundle/Restore & /settings/erase-ledger UI (1,228 tests)"]
    A37["8a. AUDIT-37 (PR 2 — Complete): Bounded YearMonth Shifts & quickcheck-classes-base Law Suite (1,299 tests)"]
    A38["8b. AUDIT-38 (PR 3 — Complete): Domain.Codec (TextEnum CAF + AsPositiveId), Pure Extractions & O(N log N) Import (1,350 tests)"]
    A39["8c. AUDIT-39 (PR 4 — Complete): ReadTx/WriteTx Completion, Forecast 4-Query Load, Atomic /budget Batches & 1-Snapshot Renders (1,352 tests)"]
    A40["8d. AUDIT-40 (PR 5 — Wave 4 Complete): Named *Fields, Archive Split, Monoids/Validation & AppError (1,371 tests)"]
    SQUASH["9. Track 8 Complete (Real-Data Gate Passed): Canonical SQLite v1 Schema Squash (1,407 tests)"]
    API["10. Track 9 Complete (API-1..API-4, 1,528 tests): PageResponse, /api/v1/*, Signed Webhooks & --mcp"]
    L2["11. Track 10: Storage Decoupling Level 2 (LedgerStore) -> Track H (Playwright/Docker) -> Track I (Postgres/Multi-User)"]

    SET --> T71
    T71 --> A36
    A36 --> T72
    T72 --> A37
    A37 --> A38
    A38 --> A39
    A39 --> A40
    A40 --> SQUASH
    SQUASH --> API
    API --> L2
```

---

## Ordered Track Queue

| # | Track / Milestone | Status | Primary Spec / Ticket Sheet | Dependencies & Key Outcomes |
|---:|---|---|---|---|
| **1–5** | **Tracks UX, MOD-1..4, Profiling, F & G** | ✅ **Complete** | See [Completed Milestones](#completed-milestones-main) | Consolidated UX, GHC 9.10 modernization, 50k-tx `tasty-bench` gate, `/forecast` projections, global `/transactions` search, `payee_rules`, EU/YNAB CSVs (`1,010` tests). |
| **6** | **User Settings, Rollover Algebra & Goals** | ✅ **Complete** (`Steps SET-1..SET-4` ✅) | [`phases/track-settings-and-budget-algebra-spec.md`](phases/track-settings-and-budget-algebra-spec.md) | Theme/accent/density/`nl-NL` settings (`/settings`), configurable rollover (`StrictRtaReset` vs. `CarryCategoryDebt` vs. `SweepToRta`/`CapCarryAt`), Category Goals, Credit-Card payment envelopes, *Spaarpotjes* parity (`1,175` passing tests). |
| **7a** | **Track 7 Step `T7-1` — Portable Archive, GDPR Erase & CLI** | ✅ **Complete** (`1,203` tests) | [`phases/gdpr-portable-bundle-spec.md`](phases/gdpr-portable-bundle-spec.md)<br>+ [`handoffs/2026-12-09-track-7-step1-portable-archive.md`](handoffs/2026-12-09-track-7-step1-portable-archive.md) | **Unblocked:** `AUDIT-36`. Pure `Domain.Archive` (`LedgerArchiveV1`, SHA-256 checksum, `validateAndVerifyArchive`), `Db.Archive`, `Db.Maintenance.eraseAllLedgerData`, CLI `--export-archive`/`--import-archive`/`--erase-ledger` (`T71-01`..`03` verified). |
| **7b** | **`AUDIT-36` (PR 1) — CLI FK Safety, `GHC2024` & Pruning** | ✅ **Complete** (`1,211` tests) | [`phases/hardening-wave-4-audit-36-40-spec.md`](phases/hardening-wave-4-audit-36-40-spec.md) (`AUDIT-36`)<br>+ [`handoffs/2026-12-09-audit-36-safety-ghc2024-and-pruning.md`](handoffs/2026-12-09-audit-36-safety-ghc2024-and-pruning.md) | **Unblocked:** `T7-2`. `MaintenanceMode` + `PRAGMA foreign_keys = ON`, `RoleAnnotations` on `IdMap`/`IdSet`, `GHC2024` + 4 GHC 9.10 warnings + `.hlint.yaml` sync, dropped `transformers`/`envparse`, sealed `SurplusPolicy`/`mkTransferPair`/`ceilDivInt64`/`Config`/`Db.Forecast`, pruned `HasId`/`Balance`/`Api.Money`/`ArchiveTargetNotEmpty`. |
| **7c** | **Track 7 Step `T7-2` — Web Portability & GDPR Erase UI** | ✅ **Complete** (`1,228` tests) | [`phases/gdpr-portable-bundle-spec.md`](phases/gdpr-portable-bundle-spec.md)<br>+ [`handoffs/2026-12-09-track-7-step2-and-track-complete.md`](handoffs/2026-12-09-track-7-step2-and-track-complete.md) | **Unblocked:** `AUDIT-37`. `GET /export/{archive.json,transactions.csv,budget.csv,snapshot.db}`, `POST /export/restore-json` (`"RESTORE"` + verified backup), `POST /settings/erase-ledger` (`"ERASE"`) (`T72-01`..`02` verified). |
| **8a** | **`AUDIT-37` (PR 2) — Calendar Invariant & Lawfulness Suite** | ✅ **Complete** (`1,299` tests) | [`phases/hardening-wave-4-audit-36-40-spec.md`](phases/hardening-wave-4-audit-36-40-spec.md) (`AUDIT-37`)<br>+ [`handoffs/2026-12-09-audit-37-calendar-bounds-and-qc-laws.md`](handoffs/2026-12-09-audit-37-calendar-bounds-and-qc-laws.md) | **Unblocked:** `AUDIT-38`. Replaced unlawful `Torsor YearMonth Months` with `Integer`-widened `addMonthsChecked`/`addMonthsClamped`, dropped `torsor`, added test-only `quickcheck-classes-base` (`Test.Laws`) closing all typeclass/field/form law gaps. |
| **8b** | **`AUDIT-38` (PR 3) — `Domain.Codec`, Pure Extractions & $O(N \log N)$ Import** | ✅ **Complete** (`1,350` tests) | [`phases/hardening-wave-4-audit-36-40-spec.md`](phases/hardening-wave-4-audit-36-40-spec.md) (`AUDIT-38`)<br>+ [`handoffs/2026-12-10-audit-38-codecs-pure-extractions-and-import-batch.md`](handoffs/2026-12-10-audit-38-codecs-pure-extractions-and-import-batch.md) | **Unblocked:** `AUDIT-39`, Track 8, Track 9. 0-arity `textEnumInverseMap` CAF + injectivity law + `AsPositiveId`, first-key-wins $O(N \log N)$ `resolveCommitBatch`, pure `Domain.Import.classifyImportedRows`, pure form parsers, `parseScaledDecimal2`, `IdSet` hot paths, `Generic` `FromForm`, Windows UTF-8 test runner. |
| **8c** | **`AUDIT-39` (PR 4) — `ReadTx`/`WriteTx` Completion & Atomic Snapshots** | ✅ **Complete** (`1,352` tests) | [`phases/hardening-wave-4-audit-36-40-spec.md`](phases/hardening-wave-4-audit-36-40-spec.md) (`AUDIT-39`)<br>+ [`handoffs/2026-12-10-audit-39-tx-unification-and-atomic-snapshots.md`](handoffs/2026-12-10-audit-39-tx-unification-and-atomic-snapshots.md) | **Unblocked:** `AUDIT-40`, Track 8, Track 10. Completed `*Tx` across `Db.*`, 4-query bulk `listForecastScenariosTx`, atomic `applyCoverOverspent`/`applyCopyPreviousMonth`/`applyFundUnderfunded`, 1-snapshot page loads + unknown-vs-archived parity + `HasAppEnv` / `MonadReader ConnEnv`. |
| **8d** | **`AUDIT-40` (PR 5) — Named `*Fields`, Archive Split & `AppError`** | ✅ **Complete** (`1,371` tests) | [`phases/hardening-wave-4-audit-36-40-spec.md`](phases/hardening-wave-4-audit-36-40-spec.md) (`AUDIT-40`)<br>+ [`handoffs/2026-12-11-audit-40-and-wave4-complete.md`](handoffs/2026-12-11-audit-40-and-wave4-complete.md) | **Unblocked:** Track 8, Track 9, Track 10. Named `*Fields` records, shared `*WithId` `WriteTx` inserts in `Db.Archive`, `Domain.Archive.{Types,Codec,Verify}` split, zero-dep `Monoid (IdMap id v)`/`MonoidalMap`/`Validation`, structured `AppError` in `ActionM`. |
| **9** | **Track 8 — Canonical SQLite v1 Schema Squash** | ✅ **Complete** (`1,407` tests — 🎯 Real-Data Gate Passed) | [`phases/schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md)<br>+ [`handoffs/2026-12-14-track-8-schema-squash-v1.md`](handoffs/2026-12-14-track-8-schema-squash-v1.md) | **Unblocked:** Track 9 & Real Personal Ledger Import. Folded `0001..0012` into one `STRICT`, `WITHOUT ROWID`, native-`CHECK` `0001_initial.sql` verified 1:1 against `TextEnum`, zero `USE TEMP B-TREE`, exact-filename `LegacyPreSquashDatabase` guard (`T8-01`), `PRAGMA cache_size`/`optimize`, `--reset-db --yes-i-am-sure`. |
| **10** | **Track 9 — JSON Content-Negotiation, Plugin API, Webhooks & `--mcp`** | ✅ **Complete** (`API-1`..`API-4` ✅ `1,528` tests) | [`phases/track-api-json-plugins-spec.md`](phases/track-api-json-plugins-spec.md)<br>+ [`handoffs/2026-12-15-track-9-step3-and-track-complete.md`](handoffs/2026-12-15-track-9-step3-and-track-complete.md) | **Unblocked:** Track 10 (`LedgerStore`). Shipped `/api/v1/*` + OpenAPI 3.1 + `bt_pat_` PATs (`API-2`), `PageResponse a` `ToHtml`+`ToJSON` + `422` `UVerb` (`API-1`), `bucktracker-exe --mcp` (`API-4`), and HMAC-SHA256 signed webhooks + SSRF/redirect guards + `/settings/webhooks` (`API-3`). |
| **11** | **Track 10 — Level 2 `LedgerStore` → Track H → Track I** | 🔮 Horizon | [`phases/storage-decoupling-level2-spec.md`](phases/storage-decoupling-level2-spec.md)<br>[`phases/track-h-e2e-a11y-ops-spec.md`](phases/track-h-e2e-a11y-ops-spec.md)<br>[`phases/track-i-postgres-multiuser-saas-spec.md`](phases/track-i-postgres-multiuser-saas-spec.md) | **Blocked by:** Track 9 & `AUDIT-39` (atomic `Db.*` methods). Pure `LedgerStore` handle, Playwright E2E, zero-PII JSON logger, Docker + Caddy Stage 1, and optional `hasql` PostgreSQL + OIDC multi-user SaaS. |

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
- **Track 7 Step `T7-1` — Portable Ledger Archive, GDPR Forensic Erasure & CLI** — Pure `Domain.Archive` (`LedgerArchiveV1`, SHA-256, `validateAndVerifyArchive`, exact `rolloverMonthsWithDeltas` conservation check), `Db.Archive` (`exportLedgerArchive`/`restoreLedgerArchive`), `Db.Maintenance.eraseAllLedgerData` (`PRAGMA secure_delete = ON` + `VACUUM`), and CLI `--export-archive`/`--import-archive`/`--erase-ledger` (`T71-01`..`03` verified, `1,203` passing tests, `0` HLint hints)
- **Hardening Wave 4 — `AUDIT-36` (PR 1)** — `MaintenanceMode` + `PRAGMA foreign_keys = ON` on CLI maintenance connections, `nominal` `RoleAnnotations` on `IdMap`/`IdSet`, `GHC2024` + 4 GHC 9.10 warnings + `.hlint.yaml` sync, dropped `envparse`/`transformers`, strict `parseStrictInt` `Config`/`Cli`, overflow-free `quotRem` `ceilDivInt64`, distinct-tx-ID `mkTransferPair`, sealed `CapCarryAt`, loud `CorruptForecastRow`, and dead-code pruning (`1,211` passing tests, `0` HLint hints)
- **Track 7 Step `T7-2` (Track 7 Complete) — Web Portability Bundle & GDPR Erasure UI** — `GET /export/{archive.json,transactions.csv,budget.csv,snapshot.db}` (`BS.readFile` strict handle closure, `T72-01`), `POST /export/restore-json` (`10 MiB` cap, `"RESTORE"` phrase, `400` on invalid input), `POST /settings/erase-ledger` (`"ERASE"` phrase, `400` on invalid input), `DbConn` wrappers + `HasDbPath` (`T72-01`..`02` verified, `1,228` passing tests, `0` HLint hints)
- **Hardening Wave 4 — `AUDIT-37` (PR 2)** — Removed unlawful `Torsor YearMonth Months` + dropped `torsor`, added `Integer`-widened `addMonthsChecked`/`addMonthsClamped` & clamped `nextYearMonth`/`prevYearMonth`, and added test-only `quickcheck-classes-base` (`Test.Laws`) closing every `Eq`/`Ord`/`Semigroup`/`Monoid`/SQLite/`FromForm` law gap (`1,299` passing tests, `0` HLint hints)
- **Hardening Wave 4 — `AUDIT-38` (PR 3)** — `Domain.Codec` (`TextEnum` 0-arity CAF + `textEnumLaws` injectivity check across all 12 enums, `AsTextEnum`, `AsPositiveId` across all 9 IDs), first-key-wins $O(N \log N)$ `resolveCommitBatch`, pure `Domain.Import.classifyImportedRows`, `parseScaledDecimal2`, pure form parsers, `IdSet` hot paths, `Generic` `FromForm`, and UTF-8 `test/Main.hs` (`1,350` passing tests, `0` HLint hints, `14/14` benchmarks green)
- **Hardening Wave 4 — `AUDIT-39` (PR 4)** — Completed `ReadTx`/`WriteTx` across `Db.*`, 4-query bulk `listForecastScenariosTx`, atomic `/budget` batch `WriteTx` actions (`applyCopyPreviousMonth`/`applyCoverOverspent`/`applyFundUnderfunded` + WAL contention test), 1-snapshot page renders with $O(1)$ `IdMap` lookups, in-tx unknown-vs-archived error parity (`UnknownCategory*`/`MovesOntoArchived*`), and simplified `HasAppEnv` + `ConnEnv` embedding `AppEnv` (`1,352` passing tests, `0` HLint hints)
- **Hardening Wave 4 — `AUDIT-40` (PR 5 — Wave 4 Complete)** — Named `*Fields` reconstruction records across all 7 sealed entities, `Db.Archive` `*WithId` `WriteTx` insert delegation, `Domain.Archive.{Types,Codec,Verify}` split, zero-dep `Validation` + pointwise `IdMap`/`MonoidalMap` (`quickcheck-classes-base` laws), and structured `ActionM = ExceptT AppError ConnM` (`1,371` passing tests, `0` HLint hints)
- **Track 8 — Canonical SQLite v1 Schema Squash (`migrations/0001_initial.sql`)** — Squashed `0001..0012` into one `STRICT` / `WITHOUT ROWID` / native-`CHECK` baseline schema aligned 1:1 with `Domain.Codec.TextEnum`, exact-filename `LegacyPreSquashDatabase` guard (`T8-01`), `PRAGMA cache_size = -16000` + `PRAGMA optimize`, `--reset-db --yes-i-am-sure`, and covering-index `QueryPlanSpec` (`1,407` passing tests, `0` HLint hints — 🎯 Real-Data Gate Passed)
- **Track 9 — Content-Negotiated JSON, `/api/v1/*` Plugin API, Signed Webhooks & `--mcp` (`Steps API-1`..`API-4`)** — `migrations/0002_api_tokens_and_webhooks.sql`, scoped `bt_pat_` Bearer PATs + `/settings/tokens`, zero-TH `autodocodec` + `autodocodec-openapi3` `/api/v1/*` & `/api/v1/openapi.json` (`API-2`), `PageResponse a` (`ToHtml` via `relaxHtmlT` + `ToJSON` omitting `csrf`, zero `OVERLAPPING`, `API1-01`..`02`) + `422` `UVerb` & HTMX `responseHandling` (`API-1`), zero-dep `bucktracker-exe --mcp` stdio JSON-RPC server (`API-4`), and HMAC-SHA256 signed webhooks with SSRF/redirect guards (`redirectCount = 0`, `API3-01`..`03`), bounded `TBQueue` + `withAsync` worker, and `/settings/webhooks` (`API-3`) (`1,528` passing tests, `0` HLint hints)

---

## Post-Track-9 Ergonomics & Type-Level Pass (Resolved 2026-12-15)

- ~~**Promote `DuplicateRecordFields` + `NoFieldSelectors` to `package.yaml` `default-extensions` (and `.hlint.yaml`)**~~ ✅ *(Completed `a5acd2f`: 24 module-local pragma headers deleted, mirrored in `.hlint.yaml`.)*
- ~~**Rent-Tested `TypeFamilies` Design Pass:**~~ ✅ *(Resolved 2026-12-15, `DECISIONS.md` §17.6):*
  1. **HKD (`type family Field phase a`):** Skipped — `*Form` / `*Draft` / `*Fields` / `Api.V1.Dto` shapes diverge across layers; failed the Rent Test.
  2. **`AccountKind` Invariant (`0d1d72a`, `1,535` tests):** Solved with a plain ADT (`AccountKind = CheckingAccount | SavingsAccount | CashAccount | TrackingAccount | CreditCardAccount CategoryId`) + `mkAccountKind` instead of `TypeFamilies` / `SomeAccount` existentials — making `CreditCard` ↔ `paymentCategoryId` coupling unrepresentable at compile time with zero existential wrapping tax.

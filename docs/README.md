# Bucktracker — Project Governance & Collaboration Paper Trail

This directory maintains the durable project management, architectural review, and phase-planning paper trail for **Bucktracker**.

> **Quick Jump — Active Execution Queue:** Open **[`ROADMAP.md`](ROADMAP.md)** for the ordered track queue and dependency graph.

## Team Roles & Workflow

Bucktracker is built through a structured three-role collaboration loop:

| Role | Actor | Responsibility & File Ownership |
|---|---|---|
| **Product Owner** | Justin | Sets product vision, scope boundaries, user-experience priorities, and final milestone sign-off. |
| **Architect** | Carbon / Gemini ([`GEMINI.md`](../GEMINI.md)) | Owns **all** Markdown specs (`docs/**`), adversarial audits, `ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, `README.md`, `.github/workflows/*`, `.hlint.yaml`, and synthetic fixtures (`test/fixtures/**`). Never edits `.hs`, `.js`, `.css`, or build manifests. |
| **Developer** | Claude ([`CLAUDE.md`](../CLAUDE.md)) | Owns **exclusively** executable code (`src/**`, `app/**`, `migrations/*.sql`, `static/**`, `frontend/**`), tests/benchmarks (`test/**/*.hs`, `bench/**/*.hs`), and manifests (`package.yaml`, `stack.yaml`). Never edits Markdown docs unless explicitly prompted. |

### The Milestone Loop

```text
  1. Spec        Architect + PO lock down engineering spec (docs/phases/) & fixtures (test/fixtures/)
       │
       ▼
  2. Build       Developer implements code + tests (stack test --fast) in atomic commits
       │
       ▼
  3. Audit       Architect runs adversarial review (docs/reviews/) -> Developer resolves AUDIT tickets
       │
       ▼
  4. Docs/Gate   Architect updates ARCHITECTURE.md, DECISIONS.md, CHANGELOG.md & docs/handoffs/
       │
       ▼
  5. Sign-Off    PO decides Go / No-Go and advances to the next Track (docs/ROADMAP.md)
```

---

## Documentation Map: Living Docs vs. Paper Trail

### Living Canonical Specifications (Repository Root & `docs/`)
- **[`README.md`](../README.md)** — Quickstart, configuration, and entry-point navigation.
- **[`docs/ROADMAP.md`](ROADMAP.md)** — Ordered track execution queue & dependency DAG.
- **[`CLAUDE.md`](../CLAUDE.md)** & **[`GEMINI.md`](../GEMINI.md)** — Developer & Architect engineering charters and file-ownership firewall.
- **[`ARCHITECTURE.md`](../ARCHITECTURE.md)** — The "Owner's Manual" describing how the system works *right now* and *"Where do I change X?"*.
- **[`DECISIONS.md`](../DECISIONS.md)** — Durable Architectural Decision Records (ADRs) explaining *why* core domain and technical choices were made.
- **[`CHANGELOG.md`](../CHANGELOG.md)** — User-visible changes per version.
- **[`docs/onboarding/README.md`](onboarding/README.md)** — New-developer welcome guide with worked examples and a first-week exploration plan.
- **[`docs/RUNBOOK.md`](RUNBOOK.md)** — Daily-driver operator's guide (SQLite WAL rules, online backup & restore, `PRAGMA integrity_check`, SQL invariant queries, profiling & scratch testing).

---

### Active & Queued Engineering Specifications (`docs/phases/`)

| Order | Spec | Scope Summary |
|---:|---|---|
| **1 (In-Flight)** | [`phases/phase-02-hardening-and-forecasting.md`](phases/phase-02-hardening-and-forecasting.md) | Master Phase 2+ plan; **Track UX (`Steps UX-4` & `UX-5`)** currently active on `feat/track-ux-step4`. |
| **2** | [`phases/codebase-modernization-spec.md`](phases/codebase-modernization-spec.md) | GHC 9.10 extensions (`BlockArguments`, `LambdaCase`, `StandaloneDeriving`, `RecordWildCards`), algebraic `Domain` (`jordanSplit`, packed `YearMonth`, `IdMap`), two-tier `ReadTx`/`WriteTx` `Db`, typed `Api.Import`, `esbuild`+TS, `Idiomorph`, `popover`s & `⌘K`. |
| **3** | [`phases/profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md) | `-eventlog` + `-A32m`, `tasty-bench` (1y/5y/10y `50k` txs), automated `EXPLAIN QUERY PLAN` spec, `BUCKTRACKER_SQL_TRACE_MS`. |
| **4** | [`phases/track-f-projections-spec.md`](phases/track-f-projections-spec.md) | Track F Future Projections, Cash-Flow Runway & Saved Scenarios (`/forecast`, `3m..24m` + `5y..20y`, integer compounding & SVG continuation chart). |
| **5** | [`phases/track-g-daily-driver-polish-spec.md`](phases/track-g-daily-driver-polish-spec.md) | Track G Multi-facet `/transactions` search, `payee_rules` auto-categorization, bulk cover-overspent, Dutch/EU CSV & CAMT.053 imports. |
| **6** | [`phases/track-settings-and-budget-algebra-spec.md`](phases/track-settings-and-budget-algebra-spec.md) | User Settings (`/settings`), Parametric Rollover Algebra (`StrictRtaReset`, `CarryCategoryDebt`, `SweepToRta`/`CapCarryAt`), Category Goals & Credit-Card payment envelopes. |
| **7** | [`phases/gdpr-portable-bundle-spec.md`](phases/gdpr-portable-bundle-spec.md) | Lossless `BucktrackerArchiveV1` JSON export/restore (`--export-archive`/`--import-archive`), formula-safe CSVs & forensic `VACUUM` GDPR erasure. |
| **8** | [`phases/schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md) | Canonical Squashed SQLite v1 Schema (`migrations/0001_initial.sql`: `STRICT`, `WITHOUT ROWID`, native `CHECK`s — executed right before importing real personal ledger). |
| **9** | [`phases/track-api-json-plugins-spec.md`](phases/track-api-json-plugins-spec.md) | Content-Negotiated `HTML`+`JSON` (`PageResponse a` + `422` `UVerb`), `/api/v1/*` + OpenAPI 3.1, scoped `bt_pat_` tokens, HMAC webhooks & `bucktracker-exe --mcp`. |
| **10** | [`phases/storage-decoupling-level2-spec.md`](phases/storage-decoupling-level2-spec.md) | `Store.Ledger.LedgerStore` Handle pattern isolating SQLite cleanly ahead of PostgreSQL. |
| **11** | [`phases/track-h-e2e-a11y-ops-spec.md`](phases/track-h-e2e-a11y-ops-spec.md) | Track H Playwright E2E, a11y/focus polish, zero-PII JSON `Logger`, `SIGTERM`/`/healthz` & Docker + Caddy Stage 1. |
| **12** | [`phases/track-i-postgres-multiuser-saas-spec.md`](phases/track-i-postgres-multiuser-saas-spec.md) | Track I PostgreSQL (`hasql`), composite-FK tenant isolation, Google OIDC + Argon2id auth, quotas & Stage 3 SaaS Compose. |

### Completed Historical Specs (`docs/phases/`, Retained for Link Integrity)
- [`phases/track-b-spec.md`](phases/track-b-spec.md) — Track B Security middleware, SQLite WAL concurrency, online backups & CI (`v0.1.0` ✅)
- [`phases/ui-polish-v011-spec.md`](phases/ui-polish-v011-spec.md) — `v0.1.1` UI & UX Polish (`✅`)
- [`phases/track-c-abn-amro-import-spec.md`](phases/track-c-abn-amro-import-spec.md) — Track C ABN AMRO `CAMT.053` & `.TAB` Importer (`✅`)
- [`phases/track-d-reporting-spec.md`](phases/track-d-reporting-spec.md) — Track D Zero-JS SVG Net-Worth & Monthly Spending `/reports` (`✅`)
- [`phases/track-e-recurring-spec.md`](phases/track-e-recurring-spec.md) — Track E Recurring Obligations & Sinking Funds `/recurring` (`✅`)
- [`phases/storage-decoupling-level1-spec.md`](phases/storage-decoupling-level1-spec.md) — Storage Decoupling Level 1 (`Db.Handle`, snapshot loaders, `.hlint.yaml` lockdown `✅`)
- [`phases/mtl-has-reader-pattern-spec.md`](phases/mtl-has-reader-pattern-spec.md) — MTL `Has*` `ReaderT` / `ExceptT` Pattern (`ConnM`/`ActionM`, `db`/`dbE` `✅`)

---

### Adversarial Reviews & Deep-Dive Audits (`docs/reviews/`, Immutable Snapshots)
- [`reviews/2026-11-27-mvp-adversarial-review.md`](reviews/2026-11-27-mvp-adversarial-review.md) — Phase 1 MVP audit
- [`reviews/2026-11-27-post-track-a-audit.md`](reviews/2026-11-27-post-track-a-audit.md) — Post-Track-A security & edge-case audit (`AUDIT-01`..`08` ✅)
- [`reviews/2026-11-30-post-track-c-audit.md`](reviews/2026-11-30-post-track-c-audit.md) — Post-Track-C ABN AMRO importer audit (`AUDIT-09`..`15` ✅)
- [`reviews/2026-11-30-domain-encapsulation-and-optics-audit.md`](reviews/2026-11-30-domain-encapsulation-and-optics-audit.md) — Domain Encapsulation & `OverloadedRecordDot` Audit (`AUDIT-16`..`19` ✅)
- [`reviews/2026-11-30-deep-codebase-inspection.md`](reviews/2026-11-30-deep-codebase-inspection.md) — Deep Codebase Inspection (`F-01`..`F-16`)
- [`reviews/2026-11-30-hardening-and-decomposition-queue.md`](reviews/2026-11-30-hardening-and-decomposition-queue.md) — 3-Wave Hardening & Decomposition Queue (`AUDIT-20`..`33` ✅)
- [`reviews/2026-11-30-post-track-e-audit.md`](reviews/2026-11-30-post-track-e-audit.md) — Post-Track-E audit (`AUDIT-34`..`35` ✅)
- [`reviews/2026-12-02-ux4-inflight-pre-audit.md`](reviews/2026-12-02-ux4-inflight-pre-audit.md) — In-flight pre-audit of paused `feat/track-ux-step4` (`UX4-01`..`UX4-06`)
- [`reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](reviews/2026-12-02-deep-maintenance-and-vision-audit.md) — Comprehensive Codebase, GHC, Algebra, Profiling, Frontend & Product Vision Audit

### Milestone Handoffs (`docs/handoffs/`, Template: [`TEMPLATE.md`](handoffs/TEMPLATE.md))
- [`handoffs/2026-11-27-phase-02-track-a.md`](handoffs/2026-11-27-phase-02-track-a.md) — Track A exit gate
- [`handoffs/2026-11-30-phase-02-track-b.md`](handoffs/2026-11-30-phase-02-track-b.md) — Track B exit gate (`v0.1.0`)
- [`handoffs/2026-11-30-phase-02-track-c.md`](handoffs/2026-11-30-phase-02-track-c.md) — Track C exit gate
- [`handoffs/2026-11-30-phase-02-track-d.md`](handoffs/2026-11-30-phase-02-track-d.md) — Track D exit gate
- [`handoffs/2026-11-30-phase-02-track-e.md`](handoffs/2026-11-30-phase-02-track-e.md) — Track E exit gate
- [`handoffs/2026-12-01-wave1-hardening.md`](handoffs/2026-12-01-wave1-hardening.md) — Wave 1 hardening (`AUDIT-20`..`25`)
- [`handoffs/2026-12-01-wave2-decomposition.md`](handoffs/2026-12-01-wave2-decomposition.md) — Wave 2 decomposition (`AUDIT-26`..`28`)
- [`handoffs/2026-12-01-wave3-types-perf-tests.md`](handoffs/2026-12-01-wave3-types-perf-tests.md) — Wave 3 types/perf/tests (`AUDIT-29`..`35`)
- [`handoffs/2026-12-01-storage-decoupling-level1.md`](handoffs/2026-12-01-storage-decoupling-level1.md) — Storage Decoupling Level 1 (`DECOUPLE-01`..`03`)
- [`handoffs/2026-12-01-mtl-has-reader-pattern.md`](handoffs/2026-12-01-mtl-has-reader-pattern.md) — MTL `Has*` `ReaderT` / `ExceptT` (`MTL-01`..`03`)

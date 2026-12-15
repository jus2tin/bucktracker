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
| **11 (Next Up)** | [`phases/hardening-wave-5-audit-41-48-spec.md`](phases/hardening-wave-5-audit-41-48-spec.md) | **Hardening Wave 5 (`AUDIT-41`–`AUDIT-48`)** — Post-Track-9 architectural hardening: `/forecast` rollover-policy parity, archive verifier closure, crash-proof `--mcp`/`/api/v1`, QuickCheck law closure, `App.LedgerService` unification, `CorruptDatabaseRow`, view poka-yoke, `ReadTx`/`WriteTx` lockdown, sealed IDs/`PayeeText`/`BoundedDay`, and stateful SQLite fuzzing. |
| **12** | [`phases/storage-decoupling-level2-spec.md`](phases/storage-decoupling-level2-spec.md) | `Store.Ledger.LedgerStore` Handle pattern isolating SQLite cleanly ahead of PostgreSQL. |
| **13** | [`phases/track-h-e2e-a11y-ops-spec.md`](phases/track-h-e2e-a11y-ops-spec.md) | Track H Playwright E2E, a11y/focus polish, zero-PII JSON `Logger`, `SIGTERM`/`/healthz` & Docker + Caddy Stage 1. |
| **14** | [`phases/track-i-postgres-multiuser-saas-spec.md`](phases/track-i-postgres-multiuser-saas-spec.md) | Track I PostgreSQL (`hasql`), composite-FK tenant isolation, Google OIDC + Argon2id auth, quotas & Stage 3 SaaS Compose. |

### Completed Historical Specs (`docs/phases/`, Retained for Link Integrity)
- [`phases/track-b-spec.md`](phases/track-b-spec.md) — Track B Security middleware, SQLite WAL concurrency, online backups & CI (`v0.1.0` ✅)
- [`phases/ui-polish-v011-spec.md`](phases/ui-polish-v011-spec.md) — `v0.1.1` UI & UX Polish (`✅`)
- [`phases/track-c-abn-amro-import-spec.md`](phases/track-c-abn-amro-import-spec.md) — Track C ABN AMRO `CAMT.053` & `.TAB` Importer (`✅`)
- [`phases/track-d-reporting-spec.md`](phases/track-d-reporting-spec.md) — Track D Zero-JS SVG Net-Worth & Monthly Spending `/reports` (`✅`)
- [`phases/track-e-recurring-spec.md`](phases/track-e-recurring-spec.md) — Track E Recurring Obligations & Sinking Funds `/recurring` (`✅`)
- [`phases/storage-decoupling-level1-spec.md`](phases/storage-decoupling-level1-spec.md) — Storage Decoupling Level 1 (`Db.Handle`, snapshot loaders, `.hlint.yaml` lockdown `✅`)
- [`phases/mtl-has-reader-pattern-spec.md`](phases/mtl-has-reader-pattern-spec.md) — MTL `Has*` `ReaderT` / `ExceptT` Pattern (`ConnM`/`ActionM`, `db`/`dbE` `✅`)
- [`phases/phase-02-hardening-and-forecasting.md`](phases/phase-02-hardening-and-forecasting.md) — Track UX (`Steps UX-1`..`UX-6` `✅`)
- [`phases/codebase-modernization-spec.md`](phases/codebase-modernization-spec.md) & [`phases/mod-4-frontend-pipeline-and-ux-spec.md`](phases/mod-4-frontend-pipeline-and-ux-spec.md) — Codebase Modernization (`MOD-1`..`MOD-4` `✅`)
- [`phases/profiling-and-benchmarks-spec.md`](phases/profiling-and-benchmarks-spec.md) — Profiling, `QueryPlanSpec` & 50k-tx `tasty-bench` baseline (`✅`)
- [`phases/track-f-projections-spec.md`](phases/track-f-projections-spec.md) — Track F Future Projections & Saved Scenarios (`/forecast` `✅`)
- [`phases/track-g-daily-driver-polish-spec.md`](phases/track-g-daily-driver-polish-spec.md) — Track G Search, `payee_rules`, Quick-Budget & EU CSV/Export (`✅`)
- [`phases/track-settings-and-budget-algebra-spec.md`](phases/track-settings-and-budget-algebra-spec.md) — Track 6 User Settings, Rollover Algebra, Goals & Credit-Card Envelopes (`✅`)
- [`phases/gdpr-portable-bundle-spec.md`](phases/gdpr-portable-bundle-spec.md) — Track 7 Lossless Portable Ledger Archive, Web Portability & GDPR Erasure (`T7-1` + `T7-2` `✅`)
- [`phases/hardening-wave-4-audit-36-40-spec.md`](phases/hardening-wave-4-audit-36-40-spec.md) — Hardening Wave 4 (`AUDIT-36`–`AUDIT-40` `✅`)
- [`phases/schema-squash-v1-spec.md`](phases/schema-squash-v1-spec.md) — Track 8 Canonical Squashed SQLite v1 Schema (`migrations/0001_initial.sql` `✅`)
- [`phases/track-api-json-plugins-spec.md`](phases/track-api-json-plugins-spec.md) — Track 9 JSON Content-Negotiation, `/api/v1/*`, Signed Webhooks & `--mcp` (`API-1`..`API-4` `✅`)

---

### Adversarial Reviews & Deep-Dive Audits (`docs/reviews/`, Immutable Snapshots)
- [`reviews/2026-11-27-mvp-adversarial-review.md`](reviews/2026-11-27-mvp-adversarial-review.md) — Phase 1 MVP audit
- [`reviews/2026-11-27-post-track-a-audit.md`](reviews/2026-11-27-post-track-a-audit.md) — Post-Track-A security & edge-case audit (`AUDIT-01`..`08` ✅)
- [`reviews/2026-11-30-post-track-c-audit.md`](reviews/2026-11-30-post-track-c-audit.md) — Post-Track-C ABN AMRO importer audit (`AUDIT-09`..`15` ✅)
- [`reviews/2026-11-30-domain-encapsulation-and-optics-audit.md`](reviews/2026-11-30-domain-encapsulation-and-optics-audit.md) — Domain Encapsulation & `OverloadedRecordDot` Audit (`AUDIT-16`..`19` ✅)
- [`reviews/2026-11-30-deep-codebase-inspection.md`](reviews/2026-11-30-deep-codebase-inspection.md) — Deep Codebase Inspection (`F-01`..`F-16`)
- [`reviews/2026-11-30-hardening-and-decomposition-queue.md`](reviews/2026-11-30-hardening-and-decomposition-queue.md) — 3-Wave Hardening & Decomposition Queue (`AUDIT-20`..`33` ✅)
- [`reviews/2026-11-30-post-track-e-audit.md`](reviews/2026-11-30-post-track-e-audit.md) — Post-Track-E audit (`AUDIT-34`..`35` ✅)
- [`reviews/2026-12-02-ux4-inflight-pre-audit.md`](reviews/2026-12-02-ux4-inflight-pre-audit.md) — In-flight pre-audit of paused `feat/track-ux-step4` (`UX4-01`..`UX4-06` ✅)
- [`reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](reviews/2026-12-02-deep-maintenance-and-vision-audit.md) — Comprehensive Codebase, GHC, Algebra, Profiling, Frontend & Product Vision Audit
- [`reviews/2026-12-08-track-7-step1-adversarial-review.md`](reviews/2026-12-08-track-7-step1-adversarial-review.md) — Track 7 Step `T7-1` adversarial review (`T71-01`..`03` ✅)
- [`reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md`](reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md) — Whole-Repo Invariant, Algebra & Ecosystem Audit (`AUDIT-36`..`40`)
- [`reviews/2026-12-09-track-7-step2-adversarial-review.md`](reviews/2026-12-09-track-7-step2-adversarial-review.md) — Track 7 Step `T7-2` adversarial review (`T72-01`..`02` ✅)
- [`reviews/2026-12-11-track-8-schema-squash-adversarial-review.md`](reviews/2026-12-11-track-8-schema-squash-adversarial-review.md) — Track 8 schema squash adversarial review (`T8-01` ✅)
- [`audits/post-track-9-architectural-review.md`](audits/post-track-9-architectural-review.md) — Post-Track-9 Principal-Level Architectural Hardening Review (`AUDIT-41`–`AUDIT-48`)
- [`reviews/2026-12-15-audit-41-adversarial-review.md`](reviews/2026-12-15-audit-41-adversarial-review.md) — Hardening Wave 5 `AUDIT-41` adversarial review (`✅ PASS`)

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
- [`handoffs/2026-12-08-track-6-step4-and-track-complete.md`](handoffs/2026-12-08-track-6-step4-and-track-complete.md) — Track 6 exit gate (`SET-1`..`SET-4`, `1,175` tests)
- [`handoffs/2026-12-09-track-7-step1-portable-archive.md`](handoffs/2026-12-09-track-7-step1-portable-archive.md) — Track 7 Step `T7-1` exit gate (`T71-01`..`03`, `1,203` tests)
- [`handoffs/2026-12-09-audit-36-safety-ghc2024-and-pruning.md`](handoffs/2026-12-09-audit-36-safety-ghc2024-and-pruning.md) — Hardening Wave 4 `AUDIT-36` exit gate (`1,211` tests)
- [`handoffs/2026-12-09-track-7-step2-and-track-complete.md`](handoffs/2026-12-09-track-7-step2-and-track-complete.md) — Track 7 Complete exit gate (`T7-1` + `T7-2`, `1,228` tests)
- [`handoffs/2026-12-09-audit-37-calendar-bounds-and-qc-laws.md`](handoffs/2026-12-09-audit-37-calendar-bounds-and-qc-laws.md) — Hardening Wave 4 `AUDIT-37` exit gate (`1,299` tests)
- [`handoffs/2026-12-10-audit-38-codecs-pure-extractions-and-import-batch.md`](handoffs/2026-12-10-audit-38-codecs-pure-extractions-and-import-batch.md) — Hardening Wave 4 `AUDIT-38` exit gate (`1,350` tests)
- [`handoffs/2026-12-10-audit-39-tx-unification-and-atomic-snapshots.md`](handoffs/2026-12-10-audit-39-tx-unification-and-atomic-snapshots.md) — Hardening Wave 4 `AUDIT-39` exit gate (`1,352` tests)
- [`handoffs/2026-12-11-audit-40-and-wave4-complete.md`](handoffs/2026-12-11-audit-40-and-wave4-complete.md) — Hardening Wave 4 Complete (`AUDIT-36`–`40`, `1,371` tests)
- [`handoffs/2026-12-14-track-8-schema-squash-v1.md`](handoffs/2026-12-14-track-8-schema-squash-v1.md) — Track 8 Canonical SQLite v1 Schema Squash (`T8-01`, `1,407` tests)
- [`handoffs/2026-12-14-track-9-step2-plugin-api-v1.md`](handoffs/2026-12-14-track-9-step2-plugin-api-v1.md) — Track 9 Step `API-2` `/api/v1/*` Plugin REST Surface (`1,440` tests)
- [`handoffs/2026-12-15-audit-41-forecast-policy-and-archive-verify.md`](handoffs/2026-12-15-audit-41-forecast-policy-and-archive-verify.md) — Hardening Wave 5 `AUDIT-41` exit gate (`1,547` tests)

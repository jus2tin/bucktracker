# Bucktracker — Project Governance & Collaboration Paper Trail

This directory maintains the durable project management, architectural review, and phase-planning paper trail for **Bucktracker**.

## Team Roles & Workflow

Bucktracker is built through a structured three-role collaboration loop:

| Role | Actor | Responsibility & File Ownership |
|---|---|---|
| **Product Owner** | Justin | Sets product vision, scope boundaries, user-experience priorities, and final milestone sign-off. |
| **Architect** | Carbon / Gemini ([`GEMINI.md`](../GEMINI.md)) | Owns **all** Markdown specs (`docs/**`), adversarial audits, `ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, `README.md`, `.github/workflows/*`, and synthetic fixtures (`test/fixtures/*`). Never edits `.hs`, `.js`, `.css`, or build manifests. |
| **Developer** | Claude ([`CLAUDE.md`](../CLAUDE.md)) | Owns **exclusively** executable code (`src/**`, `app/**`, `migrations/*.sql`, `static/**`), tests (`test/**/*.hs`), and manifests (`package.yaml`, `stack.yaml`). Never edits Markdown docs unless explicitly prompted. |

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
  5. Sign-Off    PO decides Go / No-Go and advances to the next Track
```

---

## Documentation Map: Living Docs vs. Paper Trail

To keep root documentation crisp while preserving a full historical audit trail, documents are separated by lifecycle:

### Living Canonical Specifications (Repository Root)
- **[`README.md`](../README.md)** — Quickstart, configuration, and entry-point navigation.
- **[`CLAUDE.md`](../CLAUDE.md)** — Engineering standards, compiler discipline, domain rules summary, and collaboration rules (auto-loaded by Claude Code).
- **[`ARCHITECTURE.md`](../ARCHITECTURE.md)** — The "Owner's Manual" describing how the system works *right now* and where to change things. Updated in the same commit whenever routes, tables, or domain rules change.
- **[`DECISIONS.md`](../DECISIONS.md)** — Durable Architectural Decision Records (ADRs) explaining *why* core domain and technical choices were made.
- **[`CHANGELOG.md`](../CHANGELOG.md)** — User-visible changes per tagged version.

### Chronological Paper Trail & Operational Guides (`docs/`)
- **[`docs/onboarding/README.md`](onboarding/README.md)** — New-developer welcome guide: the codebase's architecture, reasoning, and conventions walked through with worked examples, plus a concrete first-week reading/exploration plan.
- **[`docs/RUNBOOK.md`](RUNBOOK.md)** — Daily-driver operator's guide (SQLite DB + WAL sidecar rules, online backup & step-by-step restore, `PRAGMA integrity_check` & SQL invariant queries, isolated scratch DB testing).
- **`docs/reviews/`** — Point-in-time adversarial and architectural audits by the Architect (`YYYY-MM-DD-<milestone>-review.md`, immutable snapshots):
  - [`reviews/2026-11-27-mvp-adversarial-review.md`](reviews/2026-11-27-mvp-adversarial-review.md) — Phase 1 MVP audit
  - [`reviews/2026-11-27-post-track-a-audit.md`](reviews/2026-11-27-post-track-a-audit.md) — Post-Track-A security & edge-case audit (`AUDIT-01`..`AUDIT-08`, all resolved in `c599309` & `9ae5492`)
  - [`reviews/2026-11-30-post-track-c-audit.md`](reviews/2026-11-30-post-track-c-audit.md) — Post-Track-C ABN AMRO importer audit (`AUDIT-09`..`AUDIT-15`, all resolved in `d005635`)
  - [`reviews/2026-11-30-domain-encapsulation-and-optics-audit.md`](reviews/2026-11-30-domain-encapsulation-and-optics-audit.md) — Repo-wide Domain Encapsulation & `OverloadedRecordDot` Audit (`AUDIT-16`..`AUDIT-19`, all resolved in `21e1ec4`, `2db309f`, `94e8d31`, `c3e671a`)
  - [`reviews/2026-11-30-deep-codebase-inspection.md`](reviews/2026-11-30-deep-codebase-inspection.md) — Net-new Deep Codebase Inspection & Improvement Options (`F-01`..`F-16`, module decomposition, `ExceptT` flattening, Lucid partials, security/DB hardening, and `D-1`..`D-7` Hackage dependency trade-offs)
  - [`reviews/2026-11-30-hardening-and-decomposition-queue.md`](reviews/2026-11-30-hardening-and-decomposition-queue.md) — Approved 3-Wave Hardening, Decomposition & Type-Safety Queue (`AUDIT-20`..`AUDIT-33`, queued after Track E & `AUDIT-16`..`19`; **All 3 Waves (`AUDIT-20`..`AUDIT-33`) complete (`10ce552`, `51ac37e`, `e9dc06a`)**)
  - [`reviews/2026-11-30-post-track-e-audit.md`](reviews/2026-11-30-post-track-e-audit.md) — Post-Track-E recurring obligations & sinking funds audit (`311b299`; follow-ups `AUDIT-34`..`AUDIT-35` resolved in `f299779`, `60bfda5`, `e9dc06a`)
- **`docs/phases/`** — Actionable implementation plans & turnkey engineering specs:
  - [`phases/phase-02-hardening-and-forecasting.md`](phases/phase-02-hardening-and-forecasting.md) — Master Phase 2+ roadmap & checklist (Tracks A–F + **Track UX**, queued right before Track F)
  - [`phases/track-b-spec.md`](phases/track-b-spec.md) — Track B Engineering Spec (SQLite WAL concurrency, CSRF/CSP middleware, online backups, CI)
  - [`phases/ui-polish-v011-spec.md`](phases/ui-polish-v011-spec.md) — `v0.1.1` UI & UX Polish Spec (horizontal month nav, dark-mode banners, compact row actions, full-width `:has()` edit sub-row, per-line split amounts)
  - [`phases/track-c-abn-amro-import-spec.md`](phases/track-c-abn-amro-import-spec.md) — Track C ABN AMRO Importer Spec (`CAMT.053` + `.TAB`, window-invariant `ImportHash` + `test/fixtures/abn-amro/`)
  - [`phases/track-d-reporting-spec.md`](phases/track-d-reporting-spec.md) — Track D Reporting Spec (Zero-JS inline SVG Net-Worth & Monthly Spending `/reports`)
  - [`phases/track-e-recurring-spec.md`](phases/track-e-recurring-spec.md) — Track E Recurring Obligations & Sinking Funds Spec (`/recurring`, `0004_recurring_rules.sql`, cycle-exact accruals, `is_fixed_obligation` baselines, and one-click *"Fund Recurring"*; ✅ complete)
  - [`phases/storage-decoupling-level1-spec.md`](phases/storage-decoupling-level1-spec.md) — Storage Decoupling Level 1 Spec (opaque `Db.Handle`, `Db.*` snapshot loaders, zero SQLite imports in `Api.*`, `.hlint.yaml` lockdown; ✅ complete in `80f6bff` & `6ee49f4`)
  - [`phases/mtl-has-reader-pattern-spec.md`](phases/mtl-has-reader-pattern-spec.md) — MTL `Has*` `ReaderT` / `ExceptT` Spec (Option B: `HasCsrfToken`/`HasCreateBackup`/`HasDbConn`, `ConnEnv`/`ConnM`/`ActionM`, `db`/`dbE`, `runConnMutation`, shared `Api.Form.hoistDb`; ✅ complete in `46ba92f`)
  - [`phases/track-f-projections-spec.md`](phases/track-f-projections-spec.md) — Track F Future Projections, Cash-Flow Runway & Saved Scenarios Spec (`/forecast`, `3m..24m` + `5y..20y`, integer compounding, saved scenarios & SVG continuation chart)
  - [`phases/track-g-daily-driver-polish-spec.md`](phases/track-g-daily-driver-polish-spec.md) — Track G Daily-Driver Product & UX Polish Spec (global `/transactions` search + context preservation, `0008_payee_rules.sql` auto-categorization, cover-overspent bulk actions, generic/YNAB CSV + `/export`)
  - [`phases/storage-decoupling-level2-spec.md`](phases/storage-decoupling-level2-spec.md) — Storage Decoupling Level 2 Spec (`Store.Ledger.LedgerStore` Handle pattern, SQLite backend isolation & contract tests preparing Postgres + multi-user; queued after Track G)
  - [`phases/track-h-e2e-a11y-ops-spec.md`](phases/track-h-e2e-a11y-ops-spec.md) — Track H Browser E2E, Accessibility, Structured Logging & Container Ops Spec (Playwright in CI, focus/`aria-live` polish, zero-PII JSON `Logger`, `SIGTERM`/`/healthz`/Docker + Caddy Stage 1)
  - [`phases/track-i-postgres-multiuser-saas-spec.md`](phases/track-i-postgres-multiuser-saas-spec.md) — Track I PostgreSQL (`hasql`), Multi-User Auth & Public SaaS Spec (`hasql` backend, composite-FK tenant isolation, Google OIDC + Argon2id auth, email handle, quotas, GDPR & Stage 3 Compose)
- **`docs/handoffs/`** — Milestone completion notes and release gate logs (`YYYY-MM-DD-<slug>.md`), using [`TEMPLATE.md`](handoffs/TEMPLATE.md):
  - [`handoffs/2026-11-27-phase-02-track-a.md`](handoffs/2026-11-27-phase-02-track-a.md) — Track A exit-gate handoff
  - [`handoffs/2026-11-30-phase-02-track-b.md`](handoffs/2026-11-30-phase-02-track-b.md) — Track B exit-gate handoff (`v0.1.0` release gate)
  - [`handoffs/2026-11-30-phase-02-track-c.md`](handoffs/2026-11-30-phase-02-track-c.md) — Track C exit-gate handoff (ABN AMRO `CAMT.053` & `.TAB` importer + `AUDIT-09`..`AUDIT-15`)
  - [`handoffs/2026-11-30-phase-02-track-d.md`](handoffs/2026-11-30-phase-02-track-d.md) — Track D exit-gate handoff (Zero-JS Net-Worth & Monthly Spending `/reports`)
  - [`handoffs/2026-11-30-phase-02-track-e.md`](handoffs/2026-11-30-phase-02-track-e.md) — Track E exit-gate handoff (Recurring Obligations & Sinking Funds `/recurring`)
  - [`handoffs/2026-12-01-wave1-hardening.md`](handoffs/2026-12-01-wave1-hardening.md) — Wave 1 hardening exit-gate handoff (`AUDIT-20`..`AUDIT-25`, overflow/exception/WAL/multipart/maintenance safety)
  - [`handoffs/2026-12-01-wave2-decomposition.md`](handoffs/2026-12-01-wave2-decomposition.md) — Wave 2 decomposition & HLint gate exit-gate handoff (`AUDIT-26`..`AUDIT-28`, `Api.View.*` partials, `ExceptT` flattening, `.hlint.yaml`)
  - [`handoffs/2026-12-01-wave3-types-perf-tests.md`](handoffs/2026-12-01-wave3-types-perf-tests.md) — Wave 3 type safety, performance, schema triggers & test hardening exit-gate handoff (`AUDIT-29`..`AUDIT-35`, `0005_schema_check_constraints.sql`)
  - [`handoffs/2026-12-01-storage-decoupling-level1.md`](handoffs/2026-12-01-storage-decoupling-level1.md) — Storage Decoupling Level 1 exit-gate handoff (`DECOUPLE-01`..`03`, opaque `Db.Handle`, snapshot loaders, `.hlint.yaml` boundary lockdown)
  - [`handoffs/2026-12-01-mtl-has-reader-pattern.md`](handoffs/2026-12-01-mtl-has-reader-pattern.md) — MTL `Has*` `ReaderT` / `ExceptT` exit-gate handoff (Option B, `MTL-01`..`03`, `ConnEnv`/`ConnM`/`ActionM`, `db`/`dbE`, `runConnMutation`, `532` tests)

---

## Phase Numbering Clarification

During the initial MVP build, [`DECISIONS.md`](../DECISIONS.md) used "Phase 1 / 2 / 3" internally to refer to the three horizontal code layers of v0.1 (`Domain` → `Db` → `Api`). From the product level onward, **Product Phases** track end-to-end milestones:

| Product Phase | Target Version | Scope Summary | Plan / Review Artifacts |
|---|---|---|---|
| **Phase 1 (MVP Candidate)** | `v0.1.0-rc` | Initial vertical build: `Domain` (1A), `Db` (1B), and `Api`/HTMX UI (1C) for Accounts, Categories, Transactions, Splits, Reconciliation, and Budget Rollover. | Review: [`reviews/2026-11-27-mvp-adversarial-review.md`](reviews/2026-11-27-mvp-adversarial-review.md) |
| **Phase 2+ (UX, Hardening, Import, Reporting, Forecasting & Daily-Driver Polish)** | `v0.1.0` → `v0.4.0` | **Track A:** Frontend & UX Foundation (`/static/*`, Pico CSS, Alpine.js micro-interactions, inline `/budget` editing, CRUD/month/archive fixes — ✅ complete).<br>**Track B:** Security middleware, SQLite WAL concurrency, online backups, zero-warning `-Werror` CI (`v0.1.0` sign-off gate — ✅ complete).<br>**Track C:** ABN AMRO (`CAMT.053` & `.TAB`) bank statement import (`79c8bc9`, `d005635` — ✅ complete).<br>**Track D:** Zero-JS Net-Worth & Monthly Spending `/reports` (`8395816` — ✅ complete).<br>**Track E:** Recurring obligations & sinking funds (`/recurring`, `is_fixed_obligation` baseline, cycle-exact accruals, one-click *"Fund Recurring"* — `311b299` — ✅ complete).<br>**Track UX (Before Track F):** UX Cohesion, Ergonomics & Happy-Flow Polish (consolidated nav + persistent Accounts Strip, inline `/budget` category management, global `+ Transaction`, Payday Allocation & Daily Check-In/Overspending loops, `0006_ux_ordering_and_reconciled_at.sql`).<br>**Track F:** Future projections, cash-flow runway & saved scenarios (`/forecast`, `3m..24m` + `5y..20y`, integer growth rates, emergency runway & SVG continuation chart, `0007_forecast_scenarios.sql`).<br>**Track G:** Daily-driver polish (multi-facet search & filter preservation, `0008_payee_rules.sql`, bulk cover-overspent helper, generic/YNAB CSV & safe `/export`). | Master Plan: [`phases/phase-02-hardening-and-forecasting.md`](phases/phase-02-hardening-and-forecasting.md), [`phases/track-g-daily-driver-polish-spec.md`](phases/track-g-daily-driver-polish-spec.md) |
| **Phase 3 (Storage Decoupling, Ops & Multi-User SaaS)** | `v0.5.0` → `v1.0.0` | **Storage Decoupling Level 2:** `Store.Ledger.LedgerStore` Handle pattern isolating SQLite cleanly before Postgres.<br>**Track H:** Playwright E2E smoke suite, HTMX a11y/PWA, zero-PII JSON logging, `SIGTERM`/`/healthz`, Ubuntu + Docker/Caddy Stage 1.<br>**Track I:** Explicit-SQL PostgreSQL (`hasql`), composite-FK tenant isolation, Google OIDC + Argon2id auth, transactional email, quotas, GDPR & Stage 3 SaaS Compose. | Specs: [`phases/storage-decoupling-level2-spec.md`](phases/storage-decoupling-level2-spec.md), [`phases/track-h-e2e-a11y-ops-spec.md`](phases/track-h-e2e-a11y-ops-spec.md), [`phases/track-i-postgres-multiuser-saas-spec.md`](phases/track-i-postgres-multiuser-saas-spec.md) |

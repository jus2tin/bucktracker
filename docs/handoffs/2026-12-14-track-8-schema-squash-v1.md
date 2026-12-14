# Handoff: Track 8 Complete — Canonical Squashed SQLite Schema v1 (`migrations/0001_initial.sql`)

- **Date:** 2026-12-14
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Specification:** [`../phases/schema-squash-v1-spec.md`](../phases/schema-squash-v1-spec.md)
- **Adversarial Review:** [`../reviews/2026-12-11-track-8-schema-squash-adversarial-review.md`](../reviews/2026-12-11-track-8-schema-squash-adversarial-review.md) (`bb083c3` → `317cc1f`, `T8-01` verified **PASS**)
- **Merged Commits:** `bb083c3` + `317cc1f` on `feat/track-8-schema-squash-v1` → merged into `main`

## Summary of Completed Work

- [x] **Canonical `migrations/0001_initial.sql` (Deleted `0002..0012`):** Every table carries `STRICT`; `assignments` (clustered on `PRIMARY KEY (year, month, category_id)`), `category_goals`, `forecast_rule_overrides`, `forecast_account_rates`, and `schema_migrations` carry `WITHOUT ROWID`; all `0005`/`0010` triggers folded into native inline `CHECK`s aligned 1:1 with `Domain.Codec.TextEnum`; zero `AUTOINCREMENT`; 2-arg `trim(..., char(9, 10, 13, 32))`; every FK column has an explicit `ON DELETE` clause and leading-column index; `transactions.transfer_id` carries `ON DELETE CASCADE`.
- [x] **Haskell & Pool Updates (`src/Db/{Migrations,Assignment,Transaction/Edit,Pool}.hs`, `src/Cli.hs`, `app/Main.hs`):**
  - `Db.Migrations`: `STRICT, WITHOUT ROWID` `schema_migrations`, exact-filename `LegacyPreSquashDatabase` startup guard (`legacyPreSquashFilenames`, `T8-01`) so future Track 9 `0002_*.sql` migrations never collide, and preserved `REQUIRES-FOREIGN-KEYS-OFF` `finally` support.
  - `Db.Assignment`: `ON CONFLICT (year, month, category_id)` matching the clustered PK.
  - `Db.Transaction.Edit`: transfer deletion simplified to `DELETE FROM transfers WHERE id = ?` via `ON DELETE CASCADE`.
  - `Db.Pool`: `PRAGMA cache_size = -16000` in `openConfigured` and `PRAGMA optimize` before `PRAGMA wal_checkpoint(TRUNCATE)` in `closePool`.
  - `Cli` / `app/Main.hs`: `--reset-db --yes-i-am-sure` (creates verified `backups/pre-reset-*.db` first if present, deletes `.db`/`-wal`/`-shm`, and re-initializes cleanly).
- [x] **Test & Query-Plan Verification (`test/Db/{MigrationsSpec,QueryPlanSpec,ForecastSpec,PoolSpec}.hs`, `test/CliSpec.hs`):** `sqlite_master` `" STRICT"` / `WITHOUT ROWID` checks (mutation spot-checked), `PRAGMA foreign_key_list` across all child tables, negative constraint probes on every table, `0002_api_tokens_and_webhooks.sql` non-legacy regression test (`T8-01`), and `EXPLAIN QUERY PLAN` verifying zero `USE TEMP B-TREE` and covering-index scans.

## Verification Performed

- `stack test --fast`: **1,407 examples, 0 failures** (`0` warnings under `-Werror` via `stack.yaml`).
- `hlint src/ app/ test/`: **No hints**.
- `stack bench --no-run-benchmarks --fast`: compiles clean.

## Next Milestone Ready

- **🎯 Real Personal Ledger Import:** Bucktracker's canonical SQLite v1 schema is frozen and verified; safe to import real personal financial data.
- **Track 9 — Content-Negotiated JSON, `/api/v1` Plugin API & `--mcp` ([`../phases/track-api-json-plugins-spec.md`](../phases/track-api-json-plugins-spec.md)):** Builds `PageResponse a` (`HTML` + `JSON`, `422` `UVerb` over `AppError`), `migrations/0002_api_tokens_and_webhooks.sql`, scoped `bt_pat_` tokens, OpenAPI 3.1, HMAC webhooks, and `bucktracker-exe --mcp`.

# Adversarial Review — Track 8 (Canonical SQLite v1 Schema Squash)

- **Date:** 2026-12-11
- **Reviewer:** Carbon / Gemini (Architect)
- **Reviewed Commit:** `bb083c3` on branch `feat/track-8-schema-squash-v1`
- **Spec Baseline:** [`../phases/schema-squash-v1-spec.md`](../phases/schema-squash-v1-spec.md)
- **Verdict:** **PASS** — `T8-01` verified resolved in `317cc1f` (`1,407` tests, `0` HLint hints; original `bb083c3` was `CHANGES REQUESTED`)

---

## Executive Summary

[`migrations/0001_initial.sql`](../../migrations/0001_initial.sql), [`src/Db/Assignment.hs`](../../src/Db/Assignment.hs), [`src/Db/Transaction/Edit.hs`](../../src/Db/Transaction/Edit.hs), [`src/Db/Pool.hs`](../../src/Db/Pool.hs), [`src/Cli.hs`](../../src/Cli.hs), [`app/Main.hs`](../../app/Main.hs), and the rewritten [`test/Db/MigrationsSpec.hs`](../../test/Db/MigrationsSpec.hs) / [`test/Db/QueryPlanSpec.hs`](../../test/Db/QueryPlanSpec.hs) are spotless (`1,406` passing tests, `0` HLint hints, zero `USE TEMP B-TREE`, covering-index scans verified, and the `" STRICT"` mutation spot-check caught a real `"RESTRICT"` substring bug in the test itself).

However, **one high-severity time-bomb bug (`T8-01`)** in [`src/Db/Migrations.hs`](../../src/Db/Migrations.hs) will break every future post-v1 migration starting with Track 9 (`0002_api_tokens_and_webhooks.sql`) and must be fixed before merging.

---

## Findings Queue

### `T8-01` [HIGH] — `rejectLegacyPreSquashDatabase` Matches Numeric Prefixes `"0002"`..`"0012"`, Blocking All Future Post-v1 Migrations

**Location:** [`src/Db/Migrations.hs#L107-L115`](../../src/Db/Migrations.hs#L107-L115)

**Failure Mechanics:**
```haskell
legacyPreSquashPrefixes :: [FilePath]
legacyPreSquashPrefixes = ["0002", "0003", "0004", "0005", "0006", "0007", "0008", "0009", "0010", "0011", "0012"]

rejectLegacyPreSquashDatabase :: Set.Set FilePath -> IO ()
rejectLegacyPreSquashDatabase applied =
  unless (null legacyApplied) (throwIO (LegacyPreSquashDatabase legacyApplied))
  where
    legacyApplied = sort [f | f <- Set.toList applied, any (`isPrefixOf` f) legacyPreSquashPrefixes]
```
The moment **Track 9** ships `migrations/0002_api_tokens_and_webhooks.sql` (or any future post-v1 migration `0002_*.sql`..`0012_*.sql`):
1. First startup applies `0001_initial.sql` and `0002_api_tokens_and_webhooks.sql` and records both in `schema_migrations`.
2. **Second startup** calls `rejectLegacyPreSquashDatabase`, matches `"0002" \`isPrefixOf\` "0002_api_tokens_and_webhooks.sql"`, and **crashes startup with `LegacyPreSquashDatabase ["0002_api_tokens_and_webhooks.sql"]`** on every valid Track 9 database!

**Fix & Acceptance Criteria:**
- [x] Replace `legacyPreSquashPrefixes` with the exact `Set.Set FilePath` of the 11 deleted pre-squash migration filenames. *(Resolved in `317cc1f`)*
- [x] Add a positive regression test in [`test/Db/MigrationsSpec.hs`](../../test/Db/MigrationsSpec.hs) asserting that a post-v1 migration filename like `"0002_api_tokens_and_webhooks.sql"` already recorded in `schema_migrations` does **not** throw `LegacyPreSquashDatabase` on subsequent `runMigrations` calls. *(Resolved in `317cc1f`)*

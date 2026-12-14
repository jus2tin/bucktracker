# Handoff: Track 9 Step `API-2` — Scoped `/api/v1/*` Plugin REST Surface, OpenAPI 3.1 & `/settings/tokens`

- **Date:** 2026-12-14
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Specification:** [`../phases/track-api-json-plugins-spec.md`](../phases/track-api-json-plugins-spec.md) (§1, §3)
- **Merged Commit:** `f9c5aa7` on `feat/track-9-step2-plugin-api-v1` → merged into `main`

## Summary of Completed Work

- [x] **Migration & GDPR Cleanup (`migrations/0002_api_tokens_and_webhooks.sql`, `src/Db/Maintenance.hs`):** Added `STRICT` `api_tokens` and `webhooks` tables aligned with Track 8's canonical v1 DDL, plus `DELETE FROM api_tokens` / `webhooks` in `Db.Maintenance.eraseAllLedgerData`.
- [x] **Scoped Bearer PAT Auth (`src/Domain/ApiToken.hs`, `src/Db/ApiToken.hs`, `src/Api/Auth/Token.hs`, `src/Api/Middleware.hs`):**
  - Implemented `TokenScope` (`TextEnum` verified via `textEnumLaws`), sealed `ApiToken`, SHA-256 `hashToken`, `generateRawToken` (`"bt_pat_"` + 256-bit CSPRNG hex), and `Db.ApiToken` storing only `token_sha256` with `last_used_at` stamping and idempotent revoke.
  - `requireScope` strictly enforces valid non-revoked Bearer tokens on all `/api/v1/*` endpoints (except loopback `GET /api/v1/openapi.json`), returning structured JSON `401`/`403` errors; `Api.Middleware` lets Bearer `/api/v1/*` mutations bypass browser CSRF while retaining `Host` allowlist, security headers, and body caps (`2 MiB` on `/api/v1/import/sync`), and skips `Set-Cookie: bt_csrf` on `/api/v1/*`.
- [x] **Curated `/api/v1/*` Surface & `/settings/tokens` (`src/Api/V1.hs`, `src/Api/V1/Dto.hs`, `src/Api/Settings.hs`, `src/Api/View/Settings.hs`):**
  - Added zero-TH `autodocodec` + `autodocodec-openapi3` + `openapi3` driving both JSON codecs and `GET /api/v1/openapi.json`.
  - Implemented `GET /api/v1/accounts`, `GET /api/v1/budget/:month`, `GET /api/v1/transactions`, `POST /api/v1/transactions` (`uncleared`/`cleared` only + `idempotencyKey` replay via `api:v1:<sha256>`), `POST /api/v1/import/sync` (`apiSyncHash` + `payee_rules` committing `Uncleared`), `POST /api/v1/budget/:month/move`, `GET /api/v1/reports/summary`, and `/settings/tokens` (display-once raw secret + CSRF-protected revoke).

## Verification Performed

- `stack test --fast`: **1,440 examples, 0 failures** (`0` warnings under `-Werror` via `stack.yaml`), including `test/Api/V1Spec.hs`, `Api.SecuritySpec` `/settings/tokens`, `Domain.CodecSpec` `TokenScope`, and `Db.MigrationsSpec` `0002` `CHECK` probes.
- `hlint src/ app/ test/`: **No hints**.
- `stack bench --no-run-benchmarks --fast`: compiles clean.
- Empirical Red-Green (`requireScope` missing-Authorization `401` catch) + mutation spot-check (disabling `idempotencyKey` lookup failed replay test loudly with `UNIQUE constraint failed`, reverted cleanly).

## Next Track 9 Steps

- **Step `API-1`:** `PageResponse a` (`HTML` + `JSON` content negotiation) + honest `422` `UVerb` validation errors over `AppError` (also fold in minor polish: blank `idempotencyKey: ""` → `Nothing` and active-account filter on `Api.V1.resolveAccount`).
- **Step `API-3`:** Outbound HMAC-SHA256 signed webhooks (`TBQueue` + background `Async` worker).
- **Step `API-4`:** Built-in local AI copilot MCP server (`bucktracker-exe --mcp`).

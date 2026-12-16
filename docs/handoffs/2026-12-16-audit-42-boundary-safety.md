# Milestone Handoff — Hardening Wave 5 `AUDIT-42` (PR 2): Crash-Proof Boundaries (`--mcp`, `/api/v1`, IBAN, Maintenance, Webhooks, Middleware & CLI Config)

- **Date:** 2026-12-16
- **Spec:** [`../phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-42`)
- **Review:** [`../reviews/2026-12-16-audit-42-adversarial-review.md`](../reviews/2026-12-16-audit-42-adversarial-review.md) (`✅ PASS`, 0 blocking findings)
- **Merged Commit:** `ddbbad5` via `--no-ff` merge onto `main`
- **Test Gate:** `1,618` tests passing (`+71`, `-Werror`), `0` HLint hints, zero new dependencies

## Summary of Changes

1. **Crash-Proof `--mcp` & Unified Input Validation (`Api.{Mcp,V1,Settings,Error}`, `Domain.{Validation,Transaction.Filter}`):**
   - Wrapped `Api.Mcp.dispatchToolCall` in `Control.Exception.Safe.tryAny` returning generic JSON-RPC `-32603` on unexpected exceptions.
   - Enforced `validatePayee`, `validateDayBounds` (`[1900, 2200]`), and non-zero amount checks across `/api/v1/transactions`, `/api/v1/import/sync` (all-or-nothing batch `422`), and MCP `record_quick_expense`.
   - Unified `Api.Settings.createTokenHandler` onto `Domain.Validation.nonEmptyName "token"`.
   - Extracted `resolveMonthScope`, `normalizeQueryText`, and `validateFilterRanges` into `Domain.Transaction.Filter` and shared them across HTML `/transactions`, `/api/v1/transactions`, and MCP `query_transactions`.
2. **Strict IBAN & Duplicate-IBAN Domain Error (`Domain.{Iban,Types,Account,Error}`, `Db.Account`, `Api.Accounts`):**
   - Extracted leaf module `src/Domain/Iban.hs` (re-exported by `Domain.Types`) so `Domain.Error` carries `DuplicateIban Iban` alongside `InvalidIban` and `DateOutOfRange Day`.
   - Added `Domain.Account.parseOptionalIban` (blank → `Right Nothing`, invalid → `Left InvalidIban`) and `WriteTx`-scoped `Db.Account.requireIbanUnused` in `insertAccount` and `setAccountIban`.
3. **Middleware `/api/v1/*` CSRF & `Bearer` Casing (`Api.Middleware`, `Api.Auth.Token`):**
   - Exempted `isApiV1Path` unconditionally from cookie-CSRF (preserving body-size limiting/replay) so unauthenticated `POST /api/v1/*` returns `401` JSON + `WWW-Authenticate: Bearer`; matched `"bearer "` case-insensitively.
4. **GDPR Maintenance `PRAGMA` Isolation & Webhook Retry/Drain (`Db.{Maintenance,Archive}`, `Api.Settings`, `app/Main.hs`, `Infra.Webhook`):**
   - Bracketed `PRAGMA secure_delete = ON` with `finally (PRAGMA secure_delete = OFF)` and added `WalCheckpointBusy` when `PRAGMA wal_checkpoint(TRUNCATE)` reports `busy /= 0` (`503` UI / exit `1` CLI / continued on `ReplaceWithBackup`).
   - Made `Infra.Webhook.deliverToWebhook` fail fast on permanent `3xx`/`4xx` (retrying only transport errors, `408`, `429`, and `5xx`) and replaced abrupt `withAsync` cancellation with `withDrainingWorker` (`2s` STM `registerDelay` grace window).
5. **Pure `Config.parseEnvConfig` & `Cli.resolveConfig` (`Config`, `Cli`, `app/Main.hs`):**
   - Replaced `Config.loadConfig` with pure `parseEnvConfig` + `readConfigEnv` + `Cli.resolveConfig`, validating `BUCKTRACKER_PORT` only for `Serve` and letting CLI overrides beat invalid ambient env vars.

## Next Step
- **`AUDIT-43` (Wave 5 · Tier 1 · PR 3):** Lawfulness closure (`ApiTokenId`, `WebhookId`, `StatusFilter`, `Validation`, `Api.V1.Dto`), upgraded `Domain.Gen` (active `CreditCard`s, unique `TransferId`s, `shrink`), partial/`TypeFamilies`/`Num Months` purge, `.hlint.yaml` tightening, hot-path `O(P*T)` view & `Text` CSV fixes, universal `Db.Sql` tracing, and `bench/Main.hs` expansion on branch `chore/audit-43-laws-generators-hlint-and-perf`.

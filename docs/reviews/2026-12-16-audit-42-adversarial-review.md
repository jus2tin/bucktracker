# Adversarial Review — Hardening Wave 5 `AUDIT-42` (PR 2): Crash-Proof Boundaries (`--mcp`, `/api/v1`, IBAN, Maintenance, Webhooks, Middleware & CLI Config)

- **Date:** 2026-12-16
- **Reviewed Commit:** `ddbbad5` (`fix/audit-42-boundary-safety-mcp-v1-webhooks`)
- **Spec:** [`../phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-42`)
- **Verdict:** ✅ **PASS — 0 Blocking Findings** (`1,618` passing tests, `-Werror`, `0` HLint hints, zero new dependencies)

---

## Audit Summary

Inspected the full 35-file diff (`+990 / -287`) of `ddbbad5` across `Domain`, `Db`, `Infra`, `Api`, `Config`/`Cli`, `app/Main.hs`, and `test/`.

### 1. Crash-Proof `--mcp` & Input Validation
- **`Api.Mcp.dispatchMethod`:** Wraps `dispatchToolCall` in `Control.Exception.Safe.tryAny` (never swallowing `SomeAsyncException`), translating unexpected runtime exceptions into a generic JSON-RPC `-32603` `"Internal error"` without leaking SQL or bind values. Verified with a real `DROP TABLE category_goals` `SQLError` test confirming `-32603`, preserved request `id`, and continued serving of the next `ping` call.
- **`/api/v1` & `--mcp` validation:** `validatePayee`, `validateDayBounds` (`[1900, 2200]`), and non-zero amount checks are enforced across `Api.V1.{createTransactionHandler,importSyncHandler}` and `Api.Mcp.toolRecordQuickExpense`. `importSyncHandler` validates every row up front (`zipWithM validateRow [1 ..]`) so one bad row atomically rejects the batch with `422` naming the row, while preserving raw `dto.payee` in `apiSyncHash` so historical dedup hashes do not shift.
- **`Api.Settings.createTokenHandler`:** Unified onto `Domain.Validation.nonEmptyName "token"` (rejecting control characters).
- **Cross-month search parity:** Extracted `resolveMonthScope`, `normalizeQueryText`, and `validateFilterRanges` into `Domain.Transaction.Filter` and shared them across `/transactions`, `/api/v1/transactions`, and MCP `query_transactions`.

### 2. Strict IBAN Validation & Duplicate-IBAN Error
- Extracted `Iban` into leaf module `Domain.Iban` (re-exported by `Domain.Types`) to avoid an import cycle with `Domain.Error.DuplicateIban`.
- `Domain.Account.parseOptionalIban` cleanly separates blank/whitespace (`Right Nothing`) from invalid non-blank input (`Left InvalidIban`).
- `Db.Account.requireIbanUnused` executes inside `WriteTx` using `SELECT 1 FROM accounts WHERE iban = ? AND id IS NOT ? LIMIT 1` *before* `ensureCreditCardPaymentCategory`, preventing orphaned payment categories on duplicate IBANs, catching archived-account collisions (matching `idx_accounts_iban`), and permitting self-updates.

### 3. Middleware `/api/v1/*` CSRF & `Bearer` Scheme Casing
- `Api.Middleware.csrfAndBodyLimitMiddleware` unconditionally exempts `isApiV1Path (pathInfo req)` from cookie-CSRF while preserving body-size limiting and one-shot replay (`readBodyThen`). Unauthenticated `POST /api/v1/*` requests now receive `401 Unauthorized` JSON with `WWW-Authenticate: Bearer` (`Api.Auth.Token.unauthorized`) instead of `403` CSRF.
- `Api.Auth.Token.extractBearerToken` matches `"bearer "` case-insensitively (RFC 7235 §2.1).

### 4. GDPR `PRAGMA` Isolation & Webhook Retry/Drain
- `Db.Maintenance.eraseAllLedgerData` brackets `PRAGMA secure_delete = ON` with `finally (execute_ conn "PRAGMA secure_delete = OFF")` and inspects `PRAGMA wal_checkpoint(TRUNCATE)`'s `(busy, logPages, checkpointed)` row, throwing `WalCheckpointBusy` if `busy /= 0` (`503` in `Api.Settings`, exit `1` in `app/Main.hs`, deliberately caught and continued in `Db.Archive.restoreLedgerArchive`'s `ReplaceWithBackup` so an already-backed-up restore is never stranded half-erased).
- `Infra.Webhook.deliverToWebhook` retries only transport exceptions, `408`, `429`, and `5xx`, failing fast after 1 attempt on permanent `3xx`/`4xx` responses.
- `Infra.Webhook.withDrainingWorker` uses an STM `TVar Bool` shutdown flag (`readTBQueue` preferred over `shutdown` via `orElse`) and an STM `registerDelay` grace timer (`2s`) inside `finally`, ensuring mask-safe graceful draining without hanging shutdown on stuck targets.

### 5. Pure `Config.parseEnvConfig` & `Cli.resolveConfig`
- Decoupled env reading (`readConfigEnv` via Windows-case-insensitive `lookupEnv`) from pure parsing (`parseEnvConfig :: [(String, String)] -> Either ConfigError PartialConfig`) and CLI precedence (`Cli.resolveConfig`). Non-`Serve` actions (`--mcp`, `--backup`, `--integrity-check`, `--export-archive`, `--erase-ledger`, etc.) and overridden flags never fail on an invalid `BUCKTRACKER_PORT`.

### 6. Empirical Testing & Lawfulness Audit (`GEMINI.md` §6)
- **Red-Green Proof:** Verified `50` failing tests against stubs before applying fixes (`SQLError`, `UNIQUE constraint failed`, `403` vs `401`, `secure_delete = 1`, `4` attempts vs `1`).
- **Mutation Spot-Check:** Verified 3 independent mutations (duplicate-IBAN check, `4xx` retry, MCP `tryAny`) produced `10` failures before reverting cleanly.
- **No Tautological Tests:** All new tests assert real persisted DB state (`rowCount == 0`, `listAccounts == []`, `PRAGMA secure_delete == 0`, `COUNT(*) == 1`), exact HTTP status/headers, real concurrent WAL blocking (`withBlockedCheckpoint`), and real STM worker draining.
- **QuickCheck Lawfulness:** No new non-derived lawful typeclass instances introduced (`Iban` moved verbatim from `Domain.Types` to `Domain.Iban`).

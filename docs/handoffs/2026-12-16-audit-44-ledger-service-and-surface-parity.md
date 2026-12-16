# Handoff — Hardening Wave 5 `AUDIT-44` (`App.LedgerService`, 1-Snapshot Writes & Four-Surface Parity)

- **Date:** 2026-12-16
- **Branch:** `refactor/audit-44-ledger-service-and-surface-parity` (commits `2859135` + `437e448`)
- **Spec:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-44`)
- **Adversarial Review:** [`docs/reviews/2026-12-16-audit-44-adversarial-review.md`](../reviews/2026-12-16-audit-44-adversarial-review.md) — **PASS** (`AUDIT-44-F1` caught & resolved in `437e448`)
- **Verification Gate:** `stack test --fast --ghc-options="-Werror"` (`1,717` examples, `0` failures, up from `1,668`), `hlint src/ app/ test/` (`0` hints), `bucktracker-bench` builds clean, `--mcp` read-only & `--allow-writes` smoke-tested.

---

## Summary of Changes

1. **Unified `src/App/LedgerService.hs` & Pure `src/Domain/EnvelopeEvents.hs`:**
   - Routed every ledger write (`recordInflow`, `recordSpending`, `recordTransfer`, `editInflow`, `editSpending`, `editTransfer`, `deleteTransaction`, `commitImportBatchWithWebhooks`, `syncExternalImport`, `moveBudgetMoney`, `coverOverspent`) and shared query (`registerPage`, `queryRegister`, `simulateForecastWithSettings`) through `App.LedgerService` using lightweight `LedgerEnv { conn, dispatcher, viewedMonth }`.
   - Enforced the **single-snapshot guarantee** (`Db.SqlTraceSpec` asserts `Text.count "FROM assignments" trace == 1` across 7 live HTTP mutating endpoints, including quick-add and `/import/commit`). Commands that emit no events (`recordTransfer`, `editTransfer`, `deleteTransaction`, `moveBudgetMoney`, `coverOverspent`) load zero snapshots inside `LedgerService`.
   - Implemented pure, rollover-aware `Domain.EnvelopeEvents.envelopeEvents` + overflow-free `lowEnvelopeThreshold` (`divMod 5` with `Integer` QuickCheck property in `test/Domain/EnvelopeEventsSpec.hs`):
     - Fires `CategoryOverspentEvent` / `EnvelopeLowEvent` (`< 20%` of goal target crossing downward, non-negative, never both for one envelope) **only when a write makes an envelope worse** (payee fixes and refunds stay silent).
     - Refolds pre-change balances lazily from `txsAfter` minus `LedgerChange`; `spendingOutcome` folds through `max viewedMonth` and all removed months, and `envelopeEvents` guards against under-extended `budgetsAfter` (`AUDIT-44-F1`).
     - Re-sends `InflowReceivedEvent` on `editInflow` only when amount, date, or account changed.
     - Multi-account `syncExternalImport` commits account-by-account and announces events for any already-committed accounts even if a subsequent account fails with `422`.
2. **Four-Surface Wire Parity & Complete OpenAPI 3.0 Spec (`Api.{V1,V1.Dto,Mcp,Budget,Transactions,Import}`):**
   - Wired `withWebhookWorker` into `app/Main.hs` for `--mcp --allow-writes` (draining queued deliveries cleanly on stdin EOF; `Infra.Webhook` emits zero stdout/stderr output).
   - Shared `Domain.Budget.{parseMoveSource,parseMoveSourceOrId}` (`"rta"` | `"category:<id>"`; `/api/v1` and `--mcp` preserve backward-compatible bare category IDs), `Domain.Budget.{rolloverPolicyIn,budgetHistory,overspentAmong}`, and `Api.V1.Dto.toTransactionsPageDto`.
   - Completed `Api.V1.openApiDocument`: `components.securitySchemes.BearerAuth` (`http` / `bearer`), per-operation `security`, all 7 `/transactions` query params + `{month}` path params, required `requestBody` schemas with `HasCodec` descriptions documenting signed `amountCents` semantics, and codec-verified examples (`test/Api/V1Spec.hs`).
   - Added `withRawTestAppAndSpy` / `spyWebhookDispatcher` / `withTracedTestApp` in `test/Api/Setup.hs` and end-to-end parity suite `test/Api/ParitySpec.hs`.
3. **Release-Flag Build Warning Fix (`package.yaml`, `bucktracker.cabal`):**
   - Removed deprecated `-split-sections` from `flag(release)` `ghc-options`, clearing Cabal's `[option-split-section]` configure warning.

---

## Documentation & Next Steps

- Synced `ARCHITECTURE.md`, `CHANGELOG.md`, `docs/RUNBOOK.md`, `docs/ROADMAP.md`, and `docs/onboarding/README.md`.
- Also bundled in this release commit: foreground Lighthouse baseline ([`docs/audits/2026-12-16-lighthouse-budget-baseline.md`](../audits/2026-12-16-lighthouse-budget-baseline.md), Performance `100` / A11y `96` / BP `100`), review backlog triage (quick wins folded into `AUDIT-45`–`AUDIT-48`, deferred items + empty-account UX polish logged in `docs/ROADMAP.md`).
- **Next Up:** **`AUDIT-45`** (Wave 5 · Tier 2 · PR 5 — Unified `Db.Error.CorruptDatabaseRow` & Total HTTP Error-Status Mapping) on `refactor/audit-45-db-corruption-and-http-errors`.

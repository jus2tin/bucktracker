# Milestone Handoff — Hardening Wave 5 `AUDIT-41` (PR 1): `/forecast` Rollover-Policy Parity & Complete Archive Verification Gate

- **Date:** 2026-12-15
- **Spec:** [`../phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-41`)
- **Review:** [`../reviews/2026-12-15-audit-41-adversarial-review.md`](../reviews/2026-12-15-audit-41-adversarial-review.md) (`✅ PASS`, 0 blocking findings)
- **Merged Commit:** `da16328` via `--no-ff` merge onto `main`
- **Test Gate:** `1,547` tests passing (`+12`, `-Werror`), `0` HLint hints

## Summary of Changes

1. **`/forecast` & MCP `simulate_forecast` Rollover-Policy Parity (`Domain.Projection`, `Api.Forecast`, `Api.Mcp`):**
   - Updated `Domain.Projection.projectScenario` to accept `policyFor :: CategoryId -> CategoryRolloverPolicy` and fold via `Domain.Budget.rolloverMonthsWith` instead of legacy `rolloverMonths`.
   - Wired `policyFor` from `effectivePolicy snap.settings` in `Api.Forecast.renderPage` and `Api.Mcp.toolSimulateForecast`, and removed the redundant `Db.getUserSettings` query in `Api.Forecast.renderPage`.
   - Verified with Red-Green (`rolloverPolicyDriftSpec`), post-implementation mutation spot-check, and generalized QuickCheck `F-2` over arbitrary `(UserSettings, [Category])` overrides.
2. **Closed All 7 Archive Verifier Holes (`Domain.Archive.Verify`, `Domain.ArchiveSpec`):**
   - Added accumulating checks in `validateAndVerifyArchive` for `ForecastEvent` `endDate < startDate`, self/mismatched-budget-status `PlannedTransfer`, `PlannedExpense` on `Tracking` accounts, non-positive `TransferId`, `[1900, 2200]` `Day` bounds, duplicate normalized IBANs, and duplicate forecast scenario names.
   - Upgraded `Domain.ArchiveSpec.genForecastEvent` to construct strictly valid events via `mkForecastEvent`.
3. **SQLite `ARCH-1` Round-Trip Gate & Export Ordering Fix (`Db.Archive`, `test/Db/ArchiveSpec.hs`):**
   - Added a `maxSuccess = 30` QuickCheck `ioProperty` restoring `genLedger` into a migrated SQLite database and asserting exact re-export equality, `PRAGMA integrity_check`, and `PRAGMA foreign_key_check`.
   - Fixed `Db.Archive.exportLedgerArchive` to re-sort `transactions` and `forecastScenarios` by `.id` for deterministic archive round-trips without changing display query ordering.

## Next Step
- **`AUDIT-42` (Wave 5 · Tier 1 · PR 2):** Crash-proof `--mcp`, `/api/v1`, IBAN, GDPR maintenance, webhook `4xx`/drain, `/api/v1` CSRF `401` vs. `403`, cross-month search parity, and pure `Config.parseEnvConfig` on branch `fix/audit-42-boundary-safety-mcp-v1-webhooks`.

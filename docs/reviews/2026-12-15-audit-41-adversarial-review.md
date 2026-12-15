# Adversarial Review — Hardening Wave 5 `AUDIT-41` (PR 1)

- **Date:** 2026-12-15
- **Reviewer:** Architect
- **Target Branch / Commit:** `fix/audit-41-forecast-policy-and-archive-verify` (`da16328`)
- **Spec:** [`../phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-41`)
- **Verdict:** ✅ **PASS — Ready for Merge Gate (0 blocking findings, 2 minor non-blocking notes)**

---

## 1. Verification Summary

| Criterion (`AUDIT-41`) | Status | Evidence |
|---|---|---|
| `Domain.Projection.projectScenario` accepts `policyFor :: CategoryId -> CategoryRolloverPolicy` and folds via `rolloverMonthsWith` | ✅ Pass | `src/Domain/Projection.hs:612-652`; wired in `src/Api/Forecast.hs:219-221` and `src/Api/Mcp.hs:462-464`. |
| Redundant `Db.getUserSettings` removed from `Api.Forecast.renderPage` | ✅ Pass | `src/Api/Forecast.hs:205-215` reads `snap.settings` directly from `Db.loadForecastSnapshot`. |
| All 7 Archive verifier holes closed (`endDate < startDate`, self/cross-status `PlannedTransfer`, `PlannedExpense` on `Tracking`, `TransferId <= 0`, `[1900, 2200]` `Day` bounds, duplicate IBAN & scenario name) | ✅ Pass | `src/Domain/Archive/Verify.hs:74-105, 176-181, 307-404`; all composed cleanly via `Validation`'s accumulating `Applicative`. |
| `Domain.ArchiveSpec.genForecastEvent` builds strictly valid events via `mkForecastEvent` | ✅ Pass | `test/Domain/ArchiveSpec.hs:155-185`. |
| `ARCH-1` SQLite `restoreLedgerArchive` QuickCheck `ioProperty` (`maxSuccess = 30`) + `integrity_check` + `foreign_key_check` | ✅ Pass | `test/Db/ArchiveSpec.hs:172-210`; empirically caught and fixed non-deterministic `transactions` / `forecastScenarios` export ordering in `src/Db/Archive.hs:105, 108` without altering display queries. |
| Red-Green & post-implementation mutation spot-check | ✅ Pass | `rolloverPolicyDriftSpec` (`test/Domain/ProjectionSpec.hs:103-144`) failed pre-fix (`Cents 0` vs `Cents (-5000)`), passed post-fix, and regressed on mutation; 9/10 new archive negative tests failed pre-fix; `1,547` tests passing (`-Werror`), `0` HLint hints. |

---

## 2. Non-Blocking Observations (Tracked for Follow-Up PRs)

1. **Broad `isLeft` Predicates in `archiveHolesSpec` (`test/Domain/ArchiveSpec.hs:360-440` — Minor):**
   - The 10 new negative tests assert `validateAndVerifyArchive ledger \`shouldSatisfy\` isLeft` rather than asserting the specific new `ArchiveError` constructor (`ArchiveForecastEventEndBeforeStart`, `ArchiveNonPositiveTransferId`, `ArchiveDateOutOfRange`, `ArchiveDuplicateIban`, `ArchiveDuplicateScenarioName`). Notably, test `(5)`'s negative `AccountId (-1)` case (`accounts = []`) passes via `ArchiveUnknownReference` rather than `ArchiveNonPositiveId`.
   - *Action:* Non-blocking because Red-Green proved 9/10 guards newly fired; optionally tighten to exact constructor checks during `AUDIT-43` (test hardening).
2. **Repeated `policyFor` Lookup Closure (`src/Api/Forecast.hs:219`, `src/Api/Mcp.hs:462`, `src/Domain/Archive/Verify.hs:486` — Nit):**
   - Four call sites build `categoriesById` + `maybe defaultCategoryRolloverPolicy (effectivePolicy settings) (Map.lookup cid categoriesById)`.
   - *Action:* Consolidate into one shared `Domain.Budget.policyLookup :: UserSettings -> [Category] -> (CategoryId -> CategoryRolloverPolicy)` helper during `AUDIT-44` (`App.LedgerService`).

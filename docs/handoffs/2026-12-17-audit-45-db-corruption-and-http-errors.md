# Handoff — Hardening Wave 5 `AUDIT-45` (`Db.Error.CorruptDatabaseRow` & Total HTTP Error-Status Mapping)

- **Date:** 2026-12-17
- **Branch:** `refactor/audit-45-db-corruption-and-http-errors` (commits `c0c4596` + `7c6999e`)
- **Spec:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-45`)
- **Adversarial Review:** [`docs/reviews/2026-12-17-audit-45-adversarial-review.md`](../reviews/2026-12-17-audit-45-adversarial-review.md) — **PASS** (`AUDIT-45-F1`/`F2`/`F3` caught & resolved in `7c6999e`)
- **Verification Gate:** `stack test --fast --ghc-options="-Werror"` (`1,735` examples, `0` failures, up from `1,717`), `hlint src/ app/ test/` (`0` hints), `bucktracker-bench` builds and runs clean.

---

## Summary of Changes

1. **Unified `src/Db/Error.hs` (`CorruptDatabaseRow`) & Zero Orphan `FromRow`s in `Db.*`:**
   - Consolidated every module-local corrupt-row exception (`CorruptRow`, `CorruptForecastRow`, `CorruptForecastEventRow`, `CorruptCategoryGoalRow`, `CorruptPayeeRuleRow`, `CorruptRecurringRuleRow`) and silent fallback (`Db.Category.resolveSurplusOverride` including `(NULL, non-NULL)` per `AUDIT-45-F2`, `Db.Settings.assembleUserSettings`, `Db.ApiToken.assembleApiToken`, `Db.Webhook.assembleWebhook`) onto one exported `Db.Error.CorruptDatabaseRow { table, rowId, detail }`.
   - Upgraded `Domain.ApiToken.scopesFromText` and `Domain.Webhook.webhookEventTypesFromText` to return `Either Text (Set ...)` instead of silently dropping unknown CSV entries, and fixed `Db.Field.monthField` distinguishing `InvalidYear` vs `InvalidMonth`.
   - Removed the last 3 `{-# OPTIONS_GHC -Wno-orphans #-}` pragmas in `src/Db/{Account,Category,Assignment}.hs` using private `Raw*Row` structs.
   - Fixed `Db.Sql.requireActiveCategory` and `Db.Assignment.requireActiveCategory{,Tx}` to distinguish `UnknownCategoryId` vs `ArchivedCategory` in one `SELECT archived_at IS NULL`; flattened `Db.Transaction.Edit.reconcileAccountIfMatches` to `IO (Either DomainError ())` via `ReconcileBalanceMismatch Cents Cents` and added an `ArchivedAccount` guard.
2. **Accurate Positive-Amount Error & Total HTTP Error-Status Mapping (Zero `200` Error Responses):**
   - Changed `Domain.Algebra.mkPositiveCents :: Cents -> Maybe PositiveCents` (breaking the `Domain.Algebra ↔ Domain.Error` cycle for `ReconcileBalanceMismatch`) and replaced `RecurringAmountMustBePositive` with `AmountMustBePositive`.
   - Added total, wildcard-free `Api.Error.domainErrorStatus :: DomainError -> (ErrorStatus, Text)` (`404`/`409`/`422`) wired into `Api.Auth.Token.hoistDomainError` for `/api/v1/*`.
   - Upgraded `Api.Categories` to `PageResponse`/`RenderHtmlPage`/`UVerb` `200`/`422` (gaining the persistent `#accounts-strip` sidebar and `Accept: application/json` support via `CategoryGroupDto`/`CategoryDto`/`CategoriesResponseDto`).
   - Added shared `Api.Monad.{htmlStatus,RestoreFailureStatus,restoreFailureStatusCode}` (`400`/`422`/`503`) and migrated `Api.Forecast`, `Api.Settings` (`POST /settings`, `/settings/tokens`, `/settings/webhooks`, `/settings/erase-ledger`, plus `HX-Request` headers, single-checkout `createWebhookHandler` per `AUDIT-45-F1`, and atomic `Db.Webhook.toggleWebhookEnabled`), `Api.Import`, and `Api.Export` so **zero** routes return HTTP `200` on validation or domain errors.

---

## Documentation & Governance Sync

- Updated `CLAUDE.md` (with PO approval): added the explicit ban on HTTP `200` error responses, documented `src/App/` (`App.LedgerService`), `Db.Exec`/`Db.Error.CorruptDatabaseRow`/private `Raw*Row`, fixed `ScenarioId`, updated `Config` env vars, and codified the opt-in Rent Test for `TypeFamilies` & separate gate for `UndecidableInstances`.
- Updated `.hlint.yaml` (split `TypeFamilies` and `UndecidableInstances` messages to reflect the opt-in Rent Test while keeping `within: []`), `DECISIONS.md` (§18.4), `ARCHITECTURE.md`, `CHANGELOG.md`, `docs/ROADMAP.md`, and `docs/phases/hardening-wave-5-audit-41-48-spec.md` (queued the 4 remaining corrupt-row table unit assertions in `AUDIT-46` item 4).
- **Next Up:** **`AUDIT-46`** (Wave 5 · Tier 2 · PR 6 — View Poka-Yoke, Pure `PostWriteNudge`, Explicit `GroupRole` Migration `0003`, Full `NumberLocale` & Lighthouse A11y `96 -> 100`) on `refactor/audit-46-view-poka-yoke-and-locale`.

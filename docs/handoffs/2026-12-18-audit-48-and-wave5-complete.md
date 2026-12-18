# Handoff Note — `AUDIT-48` & Hardening Wave 5 Complete

- **Date:** 2026-12-18
- **Commits Merged to `main`:** `487264d..03b0ab9` + `ca39294`, `90ba81a`, `7d9b1ea` (merged `--no-ff` from `refactor/audit-48-sealed-domain-and-stateful-fuzzing`, branch deleted)
- **Spec:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-48` — **Exit Gate Passed**)
- **Adversarial Review:** [`docs/reviews/2026-12-18-audit-48-adversarial-review.md`](../reviews/2026-12-18-audit-48-adversarial-review.md) (**PASS** — `AUDIT-48-F1`..`F3` verified)

---

## What Shipped in `AUDIT-48`

1. **All 11 Entity IDs & `TransferLeg` Sealed:**
   - Removed raw ID constructors `(..)` and `unsafeIdFromInt64` from `Domain.Id` and `Domain.Types`; `Db.Field.FromField` now validates positive keys through `mkPositiveId`.
   - Collapsed all 10 view `*IdText` helpers into `Api.View.Common.idKeyText` and replaced `Api.View.Settings.scopeLabel` with `textEnumToText`.
   - Sealed `Categorization`'s `TransferLeg` behind a unidirectional read-only `pattern TransferLeg` (`{-# COMPLETE Categorized, Inflow, TransferLeg #-}`).
2. **Sealed Domain Scalars, Webhook SSRF Hardening & Cleanups:**
   - Introduced sealed `PayeeText`, `BoundedDay`, `Sha256Hex`, `WebhookUrl`, `PayeePattern`, `mkApiToken`, `mkWebhook`, `ObligationKind`, and `DayOfMonth`-typed `clampDayInMonth`.
   - Added `mkTransferPair` date-bounds validation and `App.LedgerService` command-seam `mkBoundedDay`/`mkPayeeText` re-validation (`test/App/LedgerServiceSpec.hs`), and moved legacy policy-oblivious rollover wrappers out of `Domain.Budget` production exports.
   - Hardened `Domain.Webhook.mkWebhookUrl` to terminate authority parsing at `/`, `?`, or `#` and reject HTTPS `localhost`, IPv4 loopback/`0.0.0.0/8`/RFC 1918/metadata, and bracketed IPv6 literals (`[::1]`, `[::ffff:127.0.0.1]`, `[::ffff:169.254.169.254]`, `AUDIT-48-F1`).
3. **`Domain.Internal.Reconstruct` & Permanent `.hlint.yaml` Wave 5 Firewalls:**
   - Consolidated all 9 `*Fields` records and `unsafeReconstruct*`/`unsafeMkTransferLeg` into [`src/Domain/Internal/Reconstruct.hs`](../../src/Domain/Internal/Reconstruct.hs), and consolidated `Prelude.error` out of `*Spec.hs` into `Db.Setup`.
   - Permanently locked `Domain.Internal.Reconstruct`, `Domain.Id.unsafeSyntheticId`, all 10 `unsafe*Ctor` trampolines, and `Prelude.error`/`Prelude.!!` (dropping `*Spec` exemptions) in [`.hlint.yaml`](../../.hlint.yaml).
4. **Stateful QuickCheck SQLite Command-Sequence Fuzzer & `bench/` Repair:**
   - Added [`test/App/LedgerStateMachineSpec.hs`](../../test/App/LedgerStateMachineSpec.hs) (`>= 50` shrinking sequences across all 5 `AccountType`s including `CreditCard`/`Tracking` and all 11 command families including `MoveBudgetMoney`, `CoverOverspent`, `ReconcileAccount`, and `ArchiveCategory`), asserting Generalized Invariant 1 (`budgetBalancesAccounts`), lossless `export -> restore IntoEmpty -> re-export`, and clean `PRAGMA integrity_check` / `foreign_key_check` after every step (`AUDIT-48-F2`).
   - Added QuickCheck round-trip property tests for `PayeeText`, `BoundedDay`, `Sha256Hex`, and `ImportHash` (`AUDIT-48-F3`) and updated `bench/Main.hs` against sealed exports (`03b0ab9`).

---

## Hardening Wave 5 (`AUDIT-41`–`AUDIT-48`) Final Gate

- `stack test --fast --ghc-options="-Werror"`: **1,817 examples, 0 failures** (up from `1,535` pre-Wave-5)
- `hlint src/ app/ test/` (with full Wave 5 `.hlint.yaml` firewalls): **No hints**
- `npm run typecheck`: **Clean**
- `stack bench`: **Builds and runs cleanly**

---

## Unblocked Next Milestones (See [`docs/ROADMAP.md`](../ROADMAP.md))

1. **Post-Wave-5 Desktop UX & Toolbar Polish** (starting with the lean `HtmlT (Reader RenderCtx) ()` view seam)
2. **Haddock Warning Cleanup & `-Winvalid-haddock` Gate**
3. **Track 10 — Storage Decoupling Level 2 (`LedgerStore`)** & optional `libs/sqlite-tx-cap/` local library extraction

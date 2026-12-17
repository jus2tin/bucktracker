# Handoff Note — `AUDIT-47` (Hardening Wave 5 · Tier 3 · PR 7)

- **Date:** 2026-12-17
- **Commits Merged to `main`:** `5c76e96` + `2f6b637` (merged `--no-ff` from `refactor/audit-47-readtx-writetx-capability-lockdown`, branch deleted)
- **Spec:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-47`)
- **Adversarial Review:** [`docs/reviews/2026-12-17-audit-47-adversarial-review.md`](../reviews/2026-12-17-audit-47-adversarial-review.md) (**PASS** — `AUDIT-47-F1` and `AUDIT-47-F2` resolved and verified)

---

## What Shipped

1. **Complete `ReadTx` / `WriteTx` Capability Lockdown (`D-2A` Finalization):**
   - Exported pool-level capability runners (`withReadTx`, `withWriteTx`, `withWriteTxE`, `writeAsRead`) from [`src/Db/Pool.hs`](../../src/Db/Pool.hs) for `DbPool`-holding callers (`Api.Mcp`, `Infra.Webhook`) without introducing a `Db.Tx` ↔ `Db.Handle` import cycle.
   - Added `WriteTx`-scoped SQL execution helpers (`executeWrite`, `executeWrite_`, `executeWriteMany`, `lastInsertRowIdWrite`, `changesWrite`, `archiveByIdWrite`, `unarchiveByIdWrite`, `isActiveCategoryTx`, `requireActiveCategoryTx`) to [`src/Db/Sql.hs`](../../src/Db/Sql.hs).
   - Migrated all remaining `Db.*` modules off `readTxConn`, `writeTxConn`, and raw `withImmediateTransaction`/`withImmediateTransactionE` (zero escapes outside `Db.Tx`, `Db.Sql`, and `Db.Migrations.applyMigration`; verified compile-fail when attempting `executeWrite` inside `withReadTx`).
2. **Guard-Bypassing Primitives Sealed & TOCTOU Closed:**
   - Removed `insertInflowInTx`, `insertSpendingInTx`, `insertTransferWithHashesInTx`, `reconcileAccount`, `archiveAccount`, `archiveCategory`, and `archiveCategoryGroup` from public `Db.{Transaction,Account,Category}` export lists (retaining raw fixture/test archive helpers in `Db.{Account,Category}.Internal`).
   - Folded `App.LedgerService.{editInflow,editSpending}`'s pre-read into `Db.Transaction.Edit.{updateInflow,updateSpending}`, returning `(old, new)` atomically inside a single `WriteTx`.
3. **Single-Snapshot Page Loads & Token Validation:**
   - Consolidated `Api.Categories`, `Api.Reports`, `Api.Settings`, `Api.Import` (`preview`/`commit`, also avoiding duplicate `accounts` reads), and `Api.Transactions.quickAddHandler` onto named single-`ReadTx` snapshot helpers in `Db.*` (honoring `.hlint.yaml`'s ban on `Api.*` importing `Db.Tx`, verified via `test/Db/SqlTraceSpec.hs` asserting `BEGIN DEFERRED == 1` per request).
   - Added Haskell-side validation in `Db.ApiToken.insertApiToken` (`nonEmptyName`, `ApiTokenRequiresAtLeastOneScope`, lowercase-only 64-hex `InvalidApiTokenHash`, returning `Either DomainError ApiToken`), backed by Red-Green exact-error tests in [`test/Db/ApiTokenSpec.hs`](../../test/Db/ApiTokenSpec.hs).
   - Surfaced and fixed a pre-existing `test/Db/PayeeRuleSpec.hs` bare-`DbConn` bug (adding `upsertPayeeRuleForPayee`).
4. **Permanent `.hlint.yaml` Capability Firewalls:**
   - Locked `Db.Handle.wrapDbConn`, `Db.Handle.unwrapDbConn`, `Db.Tx.{readTxConn,writeTxConn}` (`[Db.Sql, Db.Tx]`), `Db.Tx.{withImmediateTransaction,withImmediateTransactionE,withReadSnapshot}` (`[Db.Tx, Db.Migrations, Db.TxSpec]`), and internal `Db.*` submodules (`Db.{Account,Category}.Internal`, `Db.Transaction.{Row,Query,Write,Edit}`) permanently in [`.hlint.yaml`](../../.hlint.yaml).

---

## Verification Gate

- `stack test --fast --ghc-options="-Werror"`: **1,782 examples, 0 failures**
- `hlint src/ app/ test/` (with new `.hlint.yaml` capability firewalls): **No hints**
- `bucktracker-bench`: builds and links cleanly

---

## Next Up

- **`AUDIT-48` (Hardening Wave 5 · Tier 3 · PR 8 — Final PR of Wave 5):** Sealed all 11 ID constructors + `TransferLeg`, end-to-end `PayeeText`/`BoundedDay`/`NonEmptyName`, `Domain.Internal.Reconstruct` firewall, stateful QuickCheck SQLite command-sequence fuzzing (`test/App/LedgerStateMachineSpec.hs`), and 50k-tx `stack bench` sign-off.

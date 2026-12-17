# Adversarial Review — `AUDIT-47` (Hardening Wave 5 · Tier 3 · PR 7)

- **Branch / Commit Reviewed:** `refactor/audit-47-readtx-writetx-capability-lockdown` @ `5c76e96` → Follow-up verified @ `2f6b637`
- **Spec Reference:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-47`)
- **Reviewer:** Carbon (Architect)
- **Date:** 2026-12-17
- **Verdict:** **PASS** *(both blocking findings `AUDIT-47-F1` and `AUDIT-47-F2` resolved and verified in `2f6b637`; `.hlint.yaml` capability firewalls locked)*

---

## Summary of What `5c76e96` Landed Cleanly

1. **Pool-level capability runners in `Db.Pool`:** Exported `withReadTx`, `withWriteTx`, `withWriteTxE`, and `writeAsRead` from [`src/Db/Pool.hs`](../../src/Db/Pool.hs) for `DbPool`-holding callers (`Api.Mcp`, `Infra.Webhook`). Placing these in `Db.Pool` instead of `Db.Handle` cleanly avoids a `Db.Tx` ↔ `Db.Handle` import cycle — approved deviation.
2. **Public guard-bypassing mutations sealed:** `Db.Transaction`, `Db.Account`, and `Db.Category` no longer re-export `insertInflowInTx`, `insertSpendingInTx`, `insertTransferWithHashesInTx`, `reconcileAccount`, `archiveAccount`, `archiveCategory`, or `archiveCategoryGroup`. Archive primitives moved into `Db.Account.Internal` and `Db.Category.Internal` (mirroring `Db.Transaction.*`).
3. **Closed `App.LedgerService.{editInflow,editSpending}` pre-read TOCTOU:** `Db.Transaction.Edit.{updateInflow,updateSpending}` now return `(old, new)` atomically inside a single write transaction, removing the separate pre-read in `App.LedgerService`.
4. **Single-snapshot handler reads respecting `.hlint.yaml`:** `Api.Categories`, `Api.Reports`, `Api.Settings`, `Api.Import` (`preview`/`commit`), and `Api.Transactions.quickAddHandler` now run one named snapshot query in `Db.*` per request instead of importing `Db.Tx` into `Api.*` (honoring Storage Decoupling Level 1).
5. **`Db.ApiToken.insertApiToken` Haskell-side validation:** Added `nonEmptyName`, `validateApiTokenScopes`, and `validateApiTokenHash` returning `Either DomainError ApiToken` before SQLite `CHECK` constraints fire.
6. **Zero `wrapDbConn (readTxConn ...)` laundering:** `wrapDbConn` now appears only in `Db.Handle`, `Db.Pool` (`closePool`), and `Db.Backup` (staging verification copy).

---

## Blocking Findings

### `AUDIT-47-F1` (High — Blocking): `ReadTx` / `WriteTx` Capability Lockdown Is Still Bypassable Across `Db.*`

- **Locations:**
  - [`src/Db/Tx.hs:23-24, 105-109`](../../src/Db/Tx.hs#L105-L109) (`readTxConn :: ReadTx -> DbConn`, `writeTxConn :: WriteTx -> DbConn` still used across 15 `Db.*` modules)
  - [`src/Db/Budget.hs:187-194, 208-214`](../../src/Db/Budget.hs#L186-L215) (`archiveCategoryIfClean` unwraps `writeTxConn` to call bare-`DbConn` `hasActiveRecurringRules` / `archiveCategory`; brand-new `loadReportsSnapshotTx` unwraps `readTxConn` to call `listAccounts` / `listCategoryGroups` / `listCategories` even though `listAccountsTx` / `listCategoryGroupsTx` / `listCategoriesTx` are already imported in `Db.Budget`!)
  - [`src/Db/Transaction.hs:124, 136, 148, 235, 245-246, 261, 290, 295, 301`](../../src/Db/Transaction.hs#L230-L302) (unwraps `readTxConn`/`writeTxConn`, including `loadCategoriesPageSnapshotTx` / `loadAccountsStripSnapshotTx` ignoring existing `Account.listAccountsTx` / `Category.listCategoriesTx`)
  - [`src/Db/Import.hs:135, 137, 152, 211, 213, 292, 318, 321`](../../src/Db/Import.hs#L132-L216) (unwraps `readTxConn`/`writeTxConn` 8 times inside `loadImportPageSnapshot`, `preparePreview`, `commitImportBatchWithStatus`, and `commitOneRow`)
  - Remaining `readTxConn`/`writeTxConn` unwraps and raw `withImmediateTransaction`/`withImmediateTransactionE` blocks in `Db.Account`, `Db.ApiToken`, `Db.Archive`, `Db.Assignment`, `Db.Category`, `Db.Export`, `Db.Forecast`, `Db.Goal`, `Db.Maintenance`, `Db.PayeeRule`, `Db.Recurring`, `Db.Settings`, `Db.Webhook`, `Db.Transaction.Write`, and `Db.Transaction.Edit`.
- **Failure Mechanics:**
  - The core goal of `AUDIT-47` (`D-2A` Finalization) is compile-time read/write capability separation: inside `withReadTx`, calling a write must be a **type error**, not merely a convention.
  - Because `readTxConn :: ReadTx -> DbConn` and `writeTxConn :: WriteTx -> DbConn` remain freely called across 15 `Db.*` modules — and 20+ write functions still open `withImmediateTransaction`/`withImmediateTransactionE` with bare `DbConn` instead of `withWriteTx`/`withWriteTxE` — any `Db.*` function holding a `ReadTx` can trivially execute `sqlExecute (readTxConn tx) ...` or call any bare-`DbConn` write, defeating both the capability boundary and our planned `.hlint.yaml` lockdown.
- **Concrete Remediation Blueprint (Zero Churn Outside `Db.*`):**
  1. **Add `WriteTx`-scoped SQL runners in [`src/Db/Sql.hs`](../../src/Db/Sql.hs)** (matching the existing `queryRead*` helpers so **`Db.Sql` is the sole module outside `Db.Tx` that ever imports `readTxConn` or `writeTxConn`**):
     - `executeWrite :: ToRow q => WriteTx -> Query -> q -> IO ()`
     - `executeWrite_ :: WriteTx -> Query -> IO ()`
     - `executeWriteMany :: ToRow q => WriteTx -> Query -> [q] -> IO ()`
     - `lastInsertRowIdWrite :: WriteTx -> IO Int64`
     - `changesWrite :: WriteTx -> IO Int`
     - `archiveByIdWrite :: ToField idType => WriteTx -> Query -> idType -> IO ()`
     - `unarchiveByIdWrite :: ToField idType => WriteTx -> Query -> idType -> IO ()`
     - `isActiveCategoryTx :: ReadTx -> CategoryId -> IO Bool`
     - `requireActiveCategoryTx :: WriteTx -> CategoryId -> ExceptT DomainError IO ()` (or `ReadTx` via `writeAsRead`)
  2. **Migrate all `Db.*` `*Tx` reads/writes and internal `withImmediateTransaction*` bodies to `ReadTx` / `WriteTx`:**
     - Keep existing public `DbConn -> ...` entrypoints intact so `Api.*`, `App.*`, and tests need zero signature churn — simply have them wrap `withReadTx` / `withWriteTx` / `withWriteTxE` around their `ReadTx` / `WriteTx` implementations (or `Db.Sql` primitives).
     - Inside `WriteTx` blocks, run reads through `*Tx (writeAsRead tx)` and writes through `executeWrite*` / `*Tx tx` (e.g., `hasActiveRecurringRulesTx (writeAsRead tx)`, `archiveCategoryTx tx`, `fetchExistingHashesTx (writeAsRead tx)`, `attachImportHashTx tx`, `insertTransferWithHashesTx tx`, `upsertPayeeRuleForPayeeTx tx`).
     - Leave `Db.Migrations.applyMigration`'s `withImmediateTransaction` intact (it legitimately requires raw `Raw.exec` on `DbConn` for multi-statement DDL scripts).
  3. **Verify zero escapes:** After this change, `readTxConn` and `writeTxConn` must appear **only** in `src/Db/Tx.hs` and `src/Db/Sql.hs`, and `withImmediateTransaction` / `withImmediateTransactionE` / `withReadSnapshot` must appear **only** in `src/Db/Tx.hs`, `src/Db/Migrations.hs`, and `test/Db/TxSpec.hs`. (At the merge gate, Carbon will lock all of these permanently in `.hlint.yaml`!)
- **Acceptance Criteria:**
  - [ ] `src/Db/Sql.hs` exposes `WriteTx`-scoped SQL execution helpers (`executeWrite*`, `lastInsertRowIdWrite`, `changesWrite`, `archiveByIdWrite`, `unarchiveByIdWrite`, `isActiveCategoryTx`, `requireActiveCategoryTx`).
  - [ ] Zero occurrences of `readTxConn` or `writeTxConn` anywhere outside `src/Db/Tx.hs` and `src/Db/Sql.hs`.
  - [ ] Zero occurrences of `withImmediateTransaction`, `withImmediateTransactionE`, or `withReadSnapshot` in `src/` outside `src/Db/Tx.hs` and `src/Db/Migrations.hs`.
  - [ ] Confirm (via a temporary compile-fail check or clear explanation) that calling `executeWrite` or any `*Tx :: WriteTx -> ...` mutation on a `ReadTx` inside `withReadTx` is a GHC type error with no in-scope escape hatch.

---

### `AUDIT-47-F2` (Medium — Blocking): Weak `Left _` Assertions & Uppercase Hex Gap in `Db.ApiToken`, Plus Missing Capability-Runner & Single-Snapshot Tests

- **Locations:**
  - [`src/Db/ApiToken.hs:132-135`](../../src/Db/ApiToken.hs#L132-L135) (`validateApiTokenHash` uses `Data.Char.isHexDigit`, which accepts uppercase `'A'..'F'`)
  - [`test/Db/ApiTokenSpec.hs:31-62`](../../test/Db/ApiTokenSpec.hs#L31-L62) (all 4 negative tests use broad `Left _` pattern matches instead of asserting exact `DomainError` constructors)
  - [`test/Db/TxSpec.hs`](../../test/Db/TxSpec.hs) (zero test coverage for the new `Db.Pool.{withReadTx,withWriteTx,withWriteTxE,writeAsRead}` runners)
  - [`test/Db/SqlTraceSpec.hs`](../../test/Db/SqlTraceSpec.hs) (no regression assertion verifying the newly consolidated read handlers open at most 1 `BEGIN DEFERRED` snapshot per request)
- **Failure Mechanics:**
  1. `Domain.ApiToken.hashToken` always emits lowercase SHA-256 hex, and `authenticateApiToken` queries `WHERE token_sha256 = ?` with case-sensitive equality. Allowing uppercase `'A'..'F'` in `validateApiTokenHash` permits inserting an `api_tokens` row that silently fails every future authentication attempt (and diverges from `AUDIT-48`'s lowercase-hex `Sha256Hex` / `validateWebhookSecretHex` rule).
  2. Broad `case result of Left _ -> pure ()` assertions in `test/Db/ApiTokenSpec.hs` violate the `GEMINI.md` §6 anti-tautology gate: swapping `InvalidApiTokenHash` with `EmptyName` (or tripping the wrong validator) would still pass every test.
  3. The new `Db.Pool.{withReadTx,withWriteTx,withWriteTxE,writeAsRead}` runners and the 5 single-snapshot read consolidations currently have no dedicated automated assertions.
- **Acceptance Criteria:**
  - [ ] Tighten `Db.ApiToken.validateApiTokenHash` to lowercase ASCII hex (`('0' <= c && c <= '9') || ('a' <= c && c <= 'f')`).
  - [ ] Update [`test/Db/ApiTokenSpec.hs`](../../test/Db/ApiTokenSpec.hs) so every negative test asserts the exact `DomainError` constructor (`Left (EmptyName "token")`, `Left (NameTooLong "token" 80)` or boundary check, `Left ApiTokenRequiresAtLeastOneScope`, `Left InvalidApiTokenHash`), and add a negative case rejecting 64 uppercase hex chars (`Text.replicate 64 "A"`) with `Left InvalidApiTokenHash` (Red-Green verified against the pre-fix `isHexDigit` validator).
  - [ ] Add a `Db.Pool` capability-runner spec block in [`test/Db/TxSpec.hs`](../../test/Db/TxSpec.hs) exercising `Db.Pool.withWriteTx` (commit + `writeAsRead`), `Db.Pool.withWriteTxE` (rollback on `Left`), and `Db.Pool.withReadTx` (observing committed state and not rolled-back state).
  - [ ] Add a read-snapshot count regression block in [`test/Db/SqlTraceSpec.hs`](../../test/Db/SqlTraceSpec.hs) confirming `GET /categories`, `GET /reports`, `GET /settings`, and `GET /transactions/quick-add` each emit `Text.count "BEGIN DEFERRED" trace == 1` (single snapshot per request).

---

## Non-Blocking Polish Note (Optional While Touching `Db.Import`)

- [`src/Db/Import.hs:107-120`](../../src/Db/Import.hs#L107-L120): `loadPreviewPageSnapshotTx` and `loadCommitPageSnapshotTx` call both `loadImportContextTx tx` (which queries `accounts`) and `Transaction.loadAccountsStripSnapshotTx tx` (which queries `accounts` a second time in the same `ReadTx`). Feel free to fetch `accounts <- Account.listAccountsTx tx` once and compute `buildAccountsStrip accounts txs` directly if convenient while migrating `Db.Import` for `AUDIT-47-F1`.

---

## Planned Merge-Gate `.hlint.yaml` Hardening (Carbon — After Follow-Up Commit)

Once `AUDIT-47-F1` and `AUDIT-47-F2` pass, Carbon will lock the new boundaries permanently in [`.hlint.yaml`](../../.hlint.yaml) before merging to `main`:
- Restrict `Db.Handle.wrapDbConn` to `within: [Db.Handle, Db.Pool, Db.Backup, Db.Setup, "*Spec", "*.*Spec", "*.*.*Spec"]`.
- Restrict `Db.Tx.readTxConn` and `Db.Tx.writeTxConn` to `within: [Db.Sql, Db.Tx]`.
- Restrict `Db.Tx.withImmediateTransaction`, `Db.Tx.withImmediateTransactionE`, and `Db.Tx.withReadSnapshot` to `within: [Db.Tx, Db.Migrations, Db.TxSpec]`.
- Restrict internal `Db` submodules (`Db.Account.Internal`, `Db.Category.Internal`, `Db.Transaction.Row`, `Db.Transaction.Query`, `Db.Transaction.Write`, `Db.Transaction.Edit`) to `Db.*` and test specs so `Api.*` / `App.*` can never bypass public guarded facades.

---

## Follow-Up Verification Addendum (`2f6b637`, 2026-12-17)

- **`AUDIT-47-F1` — Verified Fixed:**
  - `src/Db/Sql.hs` exposes `WriteTx`-scoped SQL execution helpers (`executeWrite`, `executeWrite_`, `executeWriteMany`, `lastInsertRowIdWrite`, `changesWrite`, `archiveByIdWrite`, `unarchiveByIdWrite`, `isActiveCategoryTx`, `requireActiveCategoryTx`).
  - Independent workspace scan confirms zero code references to `readTxConn`/`writeTxConn` outside `src/Db/Sql.hs` and `src/Db/Tx.hs`, and zero code references to `withImmediateTransaction`/`withImmediateTransactionE`/`withReadSnapshot` in `src/` outside `src/Db/Tx.hs` and `src/Db/Migrations.hs`.
  - Pre-existing test-only bug surfaced and fixed in `test/Db/PayeeRuleSpec.hs` (calling `WriteTx`-scoped `upsertPayeeRuleForPayeeTx` with a bare `DbConn`; added `upsertPayeeRuleForPayee` sibling).
  - Bonus polish landed cleanly in `src/Db/Import.hs` (`loadPreviewPageSnapshotTx`/`loadCommitPageSnapshotTx` query `accounts` once instead of twice).
- **`AUDIT-47-F2` — Verified Fixed:**
  - `Db.ApiToken.validateApiTokenHash` tightened to lowercase ASCII hex (`'0'..'9'`, `'a'..'f'`), with Red-Green proof in `test/Db/ApiTokenSpec.hs` (`Text.replicate 64 "A"` -> `Left InvalidApiTokenHash`) and exact `DomainError` assertions across all 5 negative cases.
  - `test/Db/PoolSpec.hs` covers `Db.Pool.{withReadTx,withWriteTx,withWriteTxE,writeAsRead}` against a real file-backed pool (commit, `writeAsRead` intra-tx read, and `Left` rollback).
  - `test/Db/SqlTraceSpec.hs` confirms `GET /categories`, `GET /reports`, `GET /settings`, and `GET /transactions/quick-add` each emit `Text.count "BEGIN DEFERRED" trace == 1`.
- **Gate & `.hlint.yaml` Lockdown:** `1,782` examples, `0` failures (`-Werror`), `bucktracker-bench` builds and links, and all new `.hlint.yaml` capability-firewall rules (`wrapDbConn`, `unwrapDbConn`, `readTxConn`/`writeTxConn`, raw `withImmediateTransaction*`/`withReadSnapshot`, and internal `Db.*` submodules) pass `hlint src/ app/ test/` with **0 hints**.


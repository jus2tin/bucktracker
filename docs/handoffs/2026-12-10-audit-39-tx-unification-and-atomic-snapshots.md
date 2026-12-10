# Handoff: Hardening Wave 4 — `AUDIT-39` (`ReadTx`/`WriteTx` Completion, Bulk Forecast Load, Atomic `/budget` Batches & 1-Snapshot Renders)

- **Date:** 2026-12-10
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Specification:** [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md) (§2 `AUDIT-39`)
- **Parent Audit:** [`../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md`](../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md)
- **Merged Commit:** `4fef388` on `refactor/audit-39-tx-unification-and-atomic-snapshots` → merged into `main`

## Summary of Completed Work

- [x] **`ReadTx`/`WriteTx` Completion & Bulk Forecast Load (`src/Db/{Sql,Account,Category,Assignment,Goal,Settings,Budget,Forecast,Export,Archive}.hs`):** Added read-only `Db.Sql` runners and `*Tx` helpers, deduplicated `Db.Account.ensureCreditCardPaymentCategory` onto `Db.Category`'s `WriteTx` helpers, switched `Db.Category.loadCategoriesSnapshot` to `withReadTx`, and collapsed `Db.Forecast`'s `5N+1` scenario loop into 4 bulk `ReadTx` queries (`listForecastScenariosTx`).
- [x] **Atomic `/budget` Batch Writes & 1-Snapshot Page Loads (`src/Db/Budget.hs`, `src/Api/*`, `src/Domain/Goal.hs`):** Moved `copy-previous`, `cover-overspent`, and `fund-underfunded` into single-`withWriteTxE` `Db.Budget.{applyCopyPreviousMonth,applyCoverOverspent,applyFundUnderfunded}`, folded `user_settings` + rollover history into single-snapshot records across all pages with $O(1)$ `IdMap` lookups, and collapsed `Api.Import.{previewSteps,commitSteps}` to one pool checkout each.
- [x] **In-Tx Unknown-vs-Archived Error Parity (`src/Domain/Error.hs`, `src/Api/Error.hs`, `src/Db/{Category,Assignment,Transaction/Edit}.hs`, `src/Api/{Budget,Categories,Accounts,Transactions}.hs`):** Added `UnknownCategoryGroupId`, `UnknownCategoryId`, and `MovesOntoArchived{Account,Category,TransferAccount}` to `DomainError`, moving existence/archived checks inside `WriteTx` and deleting ~90 LOC of unlocked pre-flight handler reads.
- [x] **`Api.Monad` Simplification (`src/Api/Monad.hs`, `test/Api/MonadSpec.hs`):** Embedded `connApp :: AppEnv` in `ConnEnv`, collapsed `HasCsrfToken`/`HasCreateBackup`/`HasAssetManifest`/`HasDbPath` into one `HasAppEnv`, and kept `db`/`dbE`/`askDbConn` concrete to `MonadReader ConnEnv` (preserving the compile-time `AppM` pool firewall).

## Verification Performed

- `stack test --fast`: **1,352 examples, 0 failures** (`0` warnings under `-Werror` via `stack.yaml`), including the `async` `concurrently_` WAL-contention test for `applyCoverOverspent` and `UnknownAccountId` regression test (`test/Db/TransactionSpec.hs`).
- `hlint src/ app/ test/`: **No hints**.
- `stack bench --no-run-benchmarks --fast`: compiles clean.
- Live mutation spot-check on `reconcileAccountIfMatches`'s existence check caught loudly and reverted cleanly.

## Next Step Ready

- **`AUDIT-40` (Hardening Wave 4 PR 5 — Final PR before Track 8 `schema-squash-v1` — [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md)):** Named `*Fields` records replacing positional 6–10-arg `unsafeReconstruct*` (plus deduplicating `Db.Archive` inserts), `Domain.Archive.{Types,Codec,Verify}` split, zero-dep `Monoid (IdMap id v)` + local `MonoidalMap` + local `Validation`, and structured `AppError` (`ErrForm | ErrDomain`) in `ActionM`.

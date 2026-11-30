# Handoff: Phase 2 — Track C (ABN AMRO Bank Statement Importer)

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect), documenting & auditing Claude's Track C implementation (`GEMINI.md` workflow)
- **Phase Plan & Spec:** [`docs/phases/phase-02-hardening-and-forecasting.md`](../phases/phase-02-hardening-and-forecasting.md) (Track C: Step 10) & [`docs/phases/track-c-abn-amro-import-spec.md`](../phases/track-c-abn-amro-import-spec.md)
- **Commits:**
  - `351e17c` — Carry-over `v0.1.1` UI micro-tweak (`Edit >` disclosure button CSS polish in `static/app.css`)
  - `79c8bc9` — Track C implementation (`CAMT.053` & `.TAB`/`.TXT` parsers, `ImportHash`, `/import` preview/commit, IBAN plumbing, multipart CSRF)
  - `d005635` — Post-commit audit fixes (`AUDIT-09`..`AUDIT-15`, 23 regression tests)

## Summary of Completed Deliverables

- [x] **Dependencies & Migration (`package.yaml`, `migrations/0003_account_iban.sql`):**
  - Added `xml-conduit`, `cryptohash-sha256`, and `wai-extra` to the library manifest (all resolved from `lts-24.68`, zero `extra-deps`).
  - Added `accounts.iban` (`TEXT`) in `0003_account_iban.sql`, paired with `0002_import_index_and_constraints.sql`'s existing partial unique index `idx_transactions_account_import_hash`.
- [x] **Pure Importer & Window-Invariant `ImportHash` (`src/Domain/Import.hs`, `src/Domain/Import/Camt053.hs`, `src/Domain/Import/AbnTab.hs`):**
  - Implemented `parseCamt053` (namespace-agnostic `Text.XML.parseLBS`, `OPBD`/`PRCD`/`CLBD` balances, `BOOK` filter, single & batch `NtryDtls/TxDtls`, direction-sensitive `RltdPties`, `RmtInf`, `AddtlNtryInf` POS fallback, per-`<Amt Ccy="...">` EUR validation, `<DtTm>` fallback, and `Left EmptyStatement` on empty statements).
  - Implemented `parseAbnTab` (total UTF-8 / Windows-1252 decoding, 8-column validation, `startBal <> amt == endBal` integrity check, `/TRTP/`, `BEA`/`GEA`, and legacy description extractors, plus `[1900, 2200]` year bounds).
  - Implemented `camt053:v1:`, `camt053-fallback:v1:`, and `abntab:v1:` SHA-256 `ImportHash` formulas (`canonicalWhitespace`, `normalizeAccountId`, `normalizeAccountDigits`).
- [x] **Database Deduplication & Atomic Batch Commit (`src/Db/Import.hs`, `src/Db/Transaction.hs`, `src/Db/Account.hs`):**
  - Implemented `Db.Import.classifyDuplicates` (`ExactDuplicate`, `PossibleDuplicate` within `±2` days & matching signed amount, `NewEntry`) and `Db.Import.commitImportBatch` inside a single `withImmediateTransaction` (via transaction-free `insertSpendingInTx` / `insertTransferWithHashesInTx`), idempotently skipping already-hashed rows.
  - Generalized `Db.Transaction.insertTransferWithHashes` (`(Maybe ImportHash, Maybe ImportHash)`) so incoming (`+`) and outgoing (`-`) transfers hash the target account's own leg, scoped `attachImportHash` to `WHERE id = ? AND account_id = ? AND kind = 'transfer' AND import_hash IS NULL`, and preserved `txImportHash` on same-account transfer edits in `updateTransfer`.
  - Added `accIban` (`Domain.Account.normalizeIban`), `Db.Account.setAccountIban`, and optional IBAN entry/inline editing on `/accounts` (`Api.Accounts`).
- [x] **Import UI, Multipart CSRF & Carry-Over CSS Polish (`src/Api/Import.hs`, `src/Api/Middleware.hs`, `src/Api/Html.hs`, `static/app.js`, `static/app.css`):**
  - Mounted `GET /import`, `POST /import/preview`, and `POST /import/commit` (`"import" :> Raw` with `wai-extra`'s `parseRequestBodyEx` and explicit `ParseRequestBodyOptions` caps), plus `"Import"` link in `Api.Html.page`.
  - Extended `Api.Middleware.checkFinalCsrf` for `multipart/form-data` `_csrf` via an independent `replayBody` wrapped in `try @SomeException` (`403` on malformed multipart), plus a `2 MiB` body cap on `/import/commit` (alongside `10 MiB` on `/import/preview`).
  - Added CSP-safe `importPreview` (`applyToSamePayee`) in `static/app.js` and applied §4.3's `Edit >` disclosure button CSS polish in `static/app.css`.

## Verification Performed

- `stack test --fast --ghc-options="-Werror"` (after `d005635`): **336 examples, 0 failures, 0 warnings** (including all 8 golden-fixture cases in `test/fixtures/abn-amro/` and 23 new audit regression tests across `test/Domain/ImportSpec.hs`, `test/Db/ImportSpec.hs`, and `test/Api/ImportSpec.hs`).
- `hlint` not installed locally during Claude's verification run — covered by CI's `haskell-actions/hlint-run` workflow on push.

## Audit Closure

- Post-Track-C adversarial review recorded in [`docs/reviews/2026-11-30-post-track-c-audit.md`](../reviews/2026-11-30-post-track-c-audit.md) — all 7 findings (`AUDIT-09`..`AUDIT-15`) resolved and regression-tested in `d005635`.

## Exit Gate & Next Track

- **Exit Gate Ready:** Track C is complete and ready for Product Owner sign-off and `origin/main` push.
- **Next Up:** **Track D — Zero-JS Net-Worth & Monthly Spending Reporting (`/reports`)** ([`docs/phases/track-d-reporting-spec.md`](../phases/track-d-reporting-spec.md)).

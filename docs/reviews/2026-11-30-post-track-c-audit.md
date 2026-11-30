# Post-Track-C Adversarial Audit & Fix Queue

- **Date:** 2026-11-30
- **Auditor:** Carbon / Gemini (Architect)
- **Audited Commit:** `79c8bc9` (`feat(import): Track C ABN AMRO bank statement importer (CAMT.053 & .TAB/.TXT)`)
- **Test Baseline at Audit:** `stack test --fast --ghc-options="-Werror"` — 313 examples, 0 failures, 0 warnings
- **Spec Reference:** [`docs/phases/track-c-abn-amro-import-spec.md`](../phases/track-c-abn-amro-import-spec.md)

---

## 1. What Passed Cleanly

- **Pure, total parsing & window-invariant `ImportHash` (`src/Domain/Import.hs`, `Camt053.hs`, `AbnTab.hs`):** Clean separation from `IO`/`Db`, namespace-agnostic `nameLocalName` matching, total CP1252 fallback decoding, balance-math integrity assertion (`startBal <> amt == endBal`), and exact `camt053:v1:` / `camt053-fallback:v1:` / `abntab:v1:` hash formulas. Same-day identical coffees remain distinct across both formats, and overlapping `.TAB` exports hash identically.
- **CSP-safe preview helper (`static/app.js:211-224`):** `importPreview` reads `dataset.payee` and compares strings directly (`select.dataset.payee === payee`) without interpolating into `querySelectorAll` (zero CSS selector injection) and remains compatible with `@alpinejs/csp`.
- **Independent multipart CSRF replay (`src/Api/Middleware.hs:249-256`):** Building a throwaway `replayBody` inside `checkFinalCsrf` keeps the downstream handler's `replayBody` stream intact, preventing body-exhaustion bugs on `POST /import/preview` and `POST /import/commit`.

---

## 2. Actionable Fix Queue (`AUDIT-09`..`AUDIT-15`)

### `AUDIT-09` [CRITICAL] Incoming internal transfer hashes the wrong leg
- **Location:** `src/Api/Import.hs:388-390`, `src/Db/Transaction.hs:345-361`
- **Failure Mechanics:** `Db.Transaction.insertTransferWithHash` always puts `importHash` on `fromAccId` and `Nothing` on `toAccId` (`(importHash, Nothing)`). When `Api.Import.performAction` imports a positive (`+€500`) incoming transfer onto `targetAccount` (e.g., Savings), `directedTransfer` passes `(otherId, accId targetAccount)` as `(fromAccId, toAccId)`. That stores Savings' `importHash` on **Checking's** leg and leaves Savings' leg `import_hash = NULL`. Re-uploading Savings' statement fails to classify that row as `ExactDuplicate`, while Checking's leg now holds Savings' hash!
- **Acceptance Criteria:**
  - [ ] Replace or generalize `insertTransferWithHash` to take `(Maybe ImportHash, Maybe ImportHash)` (e.g., `insertTransferWithHashes conn (fromAccId, toAccId) day status amount (fromHash, toHash)`), or pass explicit target-side placement.
  - [ ] In `directedTransfer`: when `amount < zeroCents`, pass `(Just hash, Nothing)` (target is `fromAccId`); when `amount > zeroCents`, pass `(Nothing, Just hash)` (target is `toAccId`).
  - [ ] Add a test in `test/Db/ImportSpec.hs` or `test/Api/ImportSpec.hs` importing an incoming (`+€500`) transfer onto Savings and verifying Savings' leg has `txImportHash == Just hash`, Checking's leg has `txImportHash == Nothing`, and re-previewing the same statement on Savings classifies the row as `ExactDuplicate`.

---

### `AUDIT-10` [HIGH] Whole-batch commit atomicity, duplicate-hash crash handling, and missing edge validation
- **Location:** `src/Api/Import.hs:146, 176, 282, 323-391`, `src/Domain/Import.hs:245-252`, `src/Domain/Import/AbnTab.hs:96-106`
- **Failure Mechanics:**
  1. **Per-row commits instead of single batch transaction:** `handleCommit` calls `forM [0 .. rowCount - 1] (commitRow ...)`, committing each row in its own `withImmediateTransaction`. A mid-batch failure leaves a partial import, and a double-click / concurrent submit hits `SQLITE_CONSTRAINT_UNIQUE` on `idx_transactions_account_import_hash`, throwing an unhandled `SQLError` (`500`) instead of skipping duplicates idempotently.
  2. **Archived targets & invalid row bounds in `Api.Import`:** `uploadForm` lists archived accounts; `handlePreview`/`handleCommit` never reject archived `targetAccount` or archived `category` selections; `commitRow` never checks `validatePayee` or `amount /= zeroCents`; `rowCount` is unbounded (a crafted `rowCount=100000000` loops 100M times).
  3. **Unbounded year in import date parsers (`AUDIT-01`):** `Domain.Import.parseIsoDashedDate` and `Domain.Import.AbnTab.dateFromDigitParts` accept years outside `[1900, 2200]`, which can make `Domain.Budget.monthsThrough` fold over millions of months.
- **Acceptance Criteria:**
  - [ ] Expose transaction-free inner DB helpers (e.g. `insertSpendingInTx`, `insertTransferWithHashesInTx`) and run the entire `POST /import/commit` batch inside one `Db.Import.commitImportBatch` wrapped in `withImmediateTransaction` (returning `(importedCount, skippedDuplicateCount)` and idempotently skipping any row whose `(account_id, import_hash)` already exists instead of throwing `SQLITE_CONSTRAINT_UNIQUE`).
  - [ ] Filter archived accounts/categories out of `uploadForm` and `actionSelect`, and reject archived `targetAccount`, archived categories, `amount == zeroCents`, invalid payees (`Domain.Validation.validatePayee`), and `rowCount < 0 || rowCount > 5000` server-side in `handlePreview`/`handleCommit`.
  - [ ] Enforce `y >= 1900 && y <= 2200` in both `Domain.Import.parseIsoDashedDate` and `Domain.Import.AbnTab.dateFromDigitParts`.
  - [ ] Add tests covering double-submit idempotency (no `500`), archived account/category rejection, invalid `rowCount`, and out-of-range year rejection.

---

### `AUDIT-11` [HIGH] Unscoped `attachImportHash` allows cross-account / already-hashed / reconciled overwrite
- **Location:** `src/Db/Transaction.hs:371-373`, `src/Api/Import.hs:374`
- **Failure Mechanics:** `attachImportHash` runs `UPDATE transactions SET import_hash = ? WHERE id = ?` with no `account_id`, `import_hash IS NULL`, or `kind = 'transfer'` predicate. A crafted `POST /import/commit` supplying `row0_existingId=42` can overwrite `import_hash` on a transaction belonging to a **different** account, overwrite an **existing** hash on an already-imported row, or mutate a non-transfer row.
- **Acceptance Criteria:**
  - [ ] Scope `attachImportHash` to `UPDATE transactions SET import_hash = ? WHERE id = ? AND account_id = ? AND kind = 'transfer' AND import_hash IS NULL` (taking `AccountId` as an explicit parameter and returning `Bool` via `changes conn > 0`, or verifying inside the batch transaction before updating).
  - [ ] In `Api.Import`, only pass `existingId` through `attachImportHash` when the target row belongs to `targetAccount`, is a `transfer` (or `PossibleDuplicate` linkable row if intended), and has `import_hash IS NULL`; skip safely otherwise.
  - [ ] Add a DB/API test confirming a crafted cross-account `existingId` cannot modify another account's `import_hash`.

---

### `AUDIT-12` [MEDIUM] Uncaught `parseRequestBodyEx` exceptions in `Api.Middleware.checkFinalCsrf`
- **Location:** `src/Api/Middleware.hs:249-256`, `src/Api/Import.hs:170, 325`
- **Failure Mechanics:** `wai-extra`'s `parseRequestBodyEx` can throw exceptions on malformed multipart boundaries/headers; inside `checkFinalCsrf`, an uncaught exception turns a malformed `multipart/form-data` request into a `500` before returning `403 Forbidden`. Additionally, `defaultParseRequestBodyOptions` does not explicitly cap per-file / file-count limits matching `maxBodyBytesForPath`.
- **Acceptance Criteria:**
  - [ ] Wrap `parseRequestBodyEx` inside `checkFinalCsrf` with `try @SomeException` (returning `False` → `403 Forbidden` on parse failure).
  - [ ] Use explicit `ParseRequestBodyOptions` (e.g. `setMaxRequestFileSize (10 * 1024 * 1024)` / `setMaxRequestNumFiles 1` for preview, `setMaxRequestNumFiles 0` for commit) in both `Api.Middleware` and `Api.Import`.
  - [ ] Add a `test/Api/SecuritySpec.hs` or `test/Api/ImportSpec.hs` case sending malformed `multipart/form-data` without `X-CSRF-Token` and asserting `403`.

---

### `AUDIT-13` [MEDIUM] `CAMT.053` entry `<Amt Ccy="...">` check, `<BookgDt><DtTm>` fallback, and multi-`selected` HTML bug
- **Location:** `src/Domain/Import/Camt053.hs:42, 82, 96, 127`, `src/Api/Import.hs:284-288`
- **Failure Mechanics:**
  1. `parseCamt053` checks `<Acct><Ccy>` (`line 42`), but never inspects the `Ccy` attribute on `<Ntry>/<Amt Ccy="...">` or `<TxDtls>/<AmtDtls>/<TxAmt>/<Amt Ccy="...">` (§3.2). A mixed-currency entry (`Ccy="USD"`) silently imports as EUR.
  2. `entryToRows` (`line 82`) only reads `BookgDt/Dt`; banks emitting `<BookgDt><DtTm>2026-11-15T00:00:00+01:00</DtTm></BookgDt>` (§3.2) fail with `Missing BookgDt/Dt` (same for `ValDt/DtTm`).
  3. `Api.Import.categoryOption` (`lines 286-288`) emits `selected=""` on **every** `<option>` when `noTransferMatch && irAmount row <= zeroCents` instead of only one option (or none), which is invalid HTML for a single `<select>` and makes the last category selected instead of the first/placeholder.
- **Acceptance Criteria:**
  - [ ] Validate `Ccy` attribute (when present) on `<Amt>` in `amountFromNtry`, `amountFromTxDtls`, and `balanceFor` equals `"EUR"`, propagating `Left (UnsupportedCurrency ccy)` (`Either ImportParseError`).
  - [ ] Support `<DtTm>` prefix (`Text.take 10`) fallback in `BookgDt` and `ValDt`.
  - [ ] Fix `categoryOption` so `selected=""` is never emitted on multiple `<option>`s (render a disabled/empty `"-- Choose category --"` default option or select only the first active category).
  - [ ] Add unit/API tests for non-EUR `<Amt Ccy="USD">`, `<BookgDt><DtTm>`, and single-`selected` preview HTML.

---

### `AUDIT-14` [LOW] `matchingAccount` pre-selects invalid transfer targets
- **Location:** `src/Api/Import.hs:290-294`
- **Failure Mechanics:** `matchingAccount` checks only `accIban acc == Just normalized` across `otherAccounts` (`accounts`), without excluding `targetAccount` itself, archived accounts, or accounts with a different `isOnBudget` status (`sameBudgetStatus`). A self-transfer or on-budget↔tracking match gets pre-selected as `Transfer -> ...`, only to be silently dropped by `Db.Transaction` on commit.
- **Acceptance Criteria:**
  - [ ] Filter `matchingAccount` by `accId acc /= accId targetAccount && not (isArchived acc) && sameBudgetStatus acc targetAccount`.
  - [ ] Add a unit/API test verifying archived or opposite-budget-status IBAN matches are not offered as `Transfer -> ...` options.

---

### `AUDIT-15` [LOW] Empty `CAMT.053` statement consistency
- **Location:** `src/Domain/Import/Camt053.hs:46-56`
- **Failure Mechanics:** `parseAbnTab` returns `Left EmptyStatement` when there are zero transaction rows, whereas `parseCamt053` returns `Right` with `psRows = []` when `<Stmt>` has zero `BOOK` `<Ntry>` entries.
- **Acceptance Criteria:**
  - [ ] Return `Left EmptyStatement` when `psRows` in `parseCamt053` is empty (or update `Api.Import.handlePreview` consistently — returning `Left EmptyStatement` from `parseCamt053` keeps both pure parsers uniform).
  - [ ] Add a test in `test/Domain/ImportSpec.hs` verifying a `<Stmt>` with zero `BOOK` entries returns `Left EmptyStatement`.

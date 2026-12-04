# Wave MOD-3b Adversarial Security & Correctness Audit

- **Date:** 2026-12-04
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `daec45d` (`feat(mod-3b): typed Api.Import + VaultMultipart, NamedRoutes, DuplicateRecordFields & PageView bundling`) on branch `feat/mod-3b-named-routes-and-import`
- **Resolution Commit:** `2c8a324` (`fix(mod-3b): address MOD3B-01..04 adversarial review findings`)
- **Specification:** [`docs/phases/codebase-modernization-spec.md`](../phases/codebase-modernization-spec.md) §4 (Wave `MOD-3b`)
- **Verdict:** **PASS — RESOLVED IN `2c8a324`** (cleared for merge to `main`; all `MOD3B-01`..`MOD3B-04` findings verified fixed with `681` passing tests under `-Werror` and `0` HLint hints).

---

## 1. Verified Strengths & Controls

1. **Typed `Api.Import` + `VaultMultipart` Combinator (`src/Api/Import.hs`, `src/Api.hs`, `src/Api/Import/Form.hs`):**
   - Replaced `"import" :> Raw` with typed Servant routes (`GET /import`, `POST /import/preview`, `POST /import/commit`) running in `AppM` and sharing `Api.View.Common.pageOrFragmentWithStrip`.
   - `VaultMultipart maxFiles maxFileSizeMiB` cleanly threads `MultipartVaultKey` via Servant `Context` (`Api.hs:88`), reuses `Api.Middleware.checkFinalCsrf`'s cached vault parse on the non-JS `_csrf` path, wraps fresh `parseRequestBodyEx` parses in `tryAny` so malformed multipart fails with `400` instead of `500`, and passes all existing `Api.Middleware.securityMiddleware` guarantees.
   - Commit-row parsing and re-validation extracted cleanly into `src/Api/Import/Form.hs`, and the post-commit success path (`src/Api/Import.hs:322-323`) folds the fresh accounts strip into the single `Db.loadBudgetHistory` read via `Domain.Account.buildAccountsStrip`.
2. **`Servant.API.Generic` `NamedRoutes` (`src/Api/Budget.hs`, `src/Api/Transactions.hs`, `src/Api/Transactions/Form.hs`):**
   - Converted `BudgetApi` (15 branches) and `TransactionsApi` (10 branches) to `BudgetRoutes` and `TransactionsRoutes` mounted once under `"budget"` and `"transactions"`, with plain record `ServerT` implementations and `Api.Transactions.Form` extracted cleanly.
3. **`DuplicateRecordFields`, `NoFieldSelectors` & `*PageView` Bundling (`src/Api/*`, `src/Api/View/*`):**
   - Consolidated `returnMonth` across `Api.Budget` forms (verified all 12 `name="returnMonth"` hidden inputs in `src/Api/View/Budget.hs`), `account`/`category`/`status` on `TransactionFilters`, `accountId`/`date`/`payee`/`amount`/`quickAddSource` in `Api.Transactions.Form`, and `name` in `Api.Recurring` (verified both `name="name"` inputs in `src/Api/View/Recurring.hs`).
   - Bundled multi-argument view functions into `BudgetPageView`, `TransactionsPageView`, and `ReportsPageView` unpacked via `RecordWildCards`.
4. **Manifest & HLint Sync (`package.yaml`, `bucktracker.cabal`, `.hlint.yaml`):**
   - `transformers` added cleanly for `Control.Monad.Trans.Class.lift` with zero new `default-extensions`, keeping `.hlint.yaml` in sync.

---

## 2. Adversarial Audit Findings (`MOD3B-01`..`MOD3B-04`)

### `MOD3B-01` [HIGH] Stale `input[name="spendingPayee"]` Selector Breaks Payee-Category Memory in `static/app.js`

- **Locations:**
  - `static/app.js:301` (`payeeCategoryMemory.rememberPayeeCategory`)
  - `src/Api/Transactions/Form.hs:68` (`NewSpendingForm.payee`)
  - `src/Api/View/Transactions/Forms.hs:245` (`newSpendingForm`)
- **Failure Mechanic:**
  1. Commit `daec45d` renamed the spending form's payee field from `spendingPayee` to `payee` in `src/Api/Transactions/Form.hs:68` and `src/Api/View/Transactions/Forms.hs:245`.
  2. However, `static/app.js:301` still queries `const payeeInput = form.querySelector('input[name="spendingPayee"]');`.
  3. On every `+ New Expense` submit, `payeeInput` is `null`, line `303` (`if (!payeeInput || !select) return;`) exits early without error, and Step UX-5's `localStorage` payee-to-category memory (`bt:lastCategoryByPayee`) silently stops recording new entries (while Hspec tests do not execute client-side JS).
- **Acceptance Criteria:**
  - [x] Update `static/app.js:301` from `input[name="spendingPayee"]` to `input[name="payee"]`.
  - [x] Grep `static/` for any remaining stale `spendingPayee` / `inflow*` / `transfer*` / `*ReturnMonth` / `rfName` selectors and confirm zero matches.
- **Status:** Resolved (`2c8a324`).

---

### `MOD3B-02` [MEDIUM] `VaultMultipart` Does Not Re-Validate `maxFileSizeMiB` Against Cached Vault Parses

- **Locations:**
  - `src/Api/Import.hs:114-118, 145, 152-161` (`VaultMultipart` `HasServer` instance)
  - `src/Api/Middleware.hs:318-319` (`csrfMultipartParseOptions`)
- **Failure Mechanic:**
  1. `VaultMultipart`'s Haddock (`src/Api/Import.hs:114-116`) states that `VaultMultipart` enforces both `maxFiles` and `maxFileSizeMiB` even against an already-cached parse from `Api.Middleware.checkFinalCsrf`.
  2. In `bodyCheck` (`src/Api/Import.hs:155`), only `length files <= maxFilesInt` is checked on a cached parse — `maxFileBytes` (`src/Api/Import.hs:145`) is only passed into `opts` for the fresh `parseRequestBodyEx` fallback and is never checked against `fileContent` of cached `files`.
  3. Today this is masked because both `VaultMultipart` routes declare `10` MiB (matching `csrfMultipartParseOptions`'s 10 MiB limit), and `POST /import/commit` rejects any `files` (`maxFiles = 0`). However, any route using `VaultMultipart` with `maxFileSizeMiB < 10` would silently bypass its size cap on the non-JS `_csrf` vault-cached path.
- **Acceptance Criteria:**
  - [x] Re-validate per-file byte length against `maxFileBytes` in `VaultMultipart`'s `bodyCheck` (`src/Api/Import.hs:155`), e.g. `all (\(_, f) -> LBS.length (fileContent f) <= fromIntegral maxFileBytes) files`.
  - [x] Add regression test coverage in `test/Api/ImportSpec.hs` (or a dedicated `VaultMultipart` test) confirming oversized cached file parts are rejected with `400`.
- **Status:** Resolved (`2c8a324`).

---

### `MOD3B-03` [LOW] `Api.Import` Un-Snapshotted `GET /import` Read and Pre-Commit `accounts` in Post-Commit Form

- **Locations:**
  - `src/Api/Import.hs:183-186` (`importShowFormHandler`)
  - `src/Api/Import.hs:275, 322, 336` (`commitSteps`)
- **Findings:**
  1. `importShowFormHandler` (`src/Api/Import.hs:183-186`) runs two separate `withReadTx` snapshots inside one `withConn` block (`loadImportContext conn` followed by `Db.loadAccountsStripSnapshot conn`) instead of folding both into one `Db.loadAccountsSnapshot` + `buildAccountsStrip` (or a single read snapshot).
  2. In `commitSteps`'s success branch (`src/Api/Import.hs:336`), `uploadForm csrf accounts Nothing` renders the pre-commit `accounts` list fetched at line `275` rather than `freshAccounts` already fetched at line `322`.
- **Acceptance Criteria:**
  - [x] Fold `importShowFormHandler` into a single `Db.loadAccountsSnapshot` + `buildAccountsStrip` read.
  - [x] Pass `freshAccounts` to `uploadForm` at `src/Api/Import.hs:336`.
- **Status:** Resolved (`2c8a324`).

---

### `MOD3B-04` [LOW] Typed `ImportApi` Route-Shape Test Coverage (`405` / `404`)

- **Location:** `test/Api/ImportSpec.hs`
- **Finding:** Replacing `"import" :> Raw` with typed Servant routes changes routing behavior for wrong methods (`GET /import/preview` -> `405`) and unknown subpaths (`GET /import/unknown` -> `404`), which `test/Api/ImportSpec.hs` does not yet assert.
- **Acceptance Criteria:**
  - [x] Add assertions in `test/Api/ImportSpec.hs` verifying `GET /import/preview` returns `405` and `GET /import/unknown` returns `404`.
- **Status:** Resolved (`2c8a324`).

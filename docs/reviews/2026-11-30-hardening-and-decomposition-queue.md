# Hardening, Module Decomposition & Type-Safety Queue (`AUDIT-20`–`AUDIT-33`)

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect)
- **Source Inspection:** [`2026-11-30-deep-codebase-inspection.md`](2026-11-30-deep-codebase-inspection.md) (`F-01`–`F-16`, Product Owner approved 2026-11-30)
- **Approved Decisions:** `D-1A` (`mtl` `ExceptT`), `D-2A` (`ReaderT AppEnv` + `ReadTx`/`WriteTx`), `D-3B` (`safe-exceptions`), `D-4A` (smart `newtype`s + read-only `HasField` & `OverloadedRecordDot`), `D-5A` (`vault` + `cookie`), `D-6A` (`QuickCheck` + test-only `async`/`temporary`), `D-7A` (`sqlite-simple` + decomposed `Db.Transaction`)
- **Governance:** [`GEMINI.md`](../../GEMINI.md)

---

## 1. Queue Sequencing & Manifest Prerequisites

> **Sequencing Gate:** Execute this queue **strictly after** Track E completes and `AUDIT-16`–`AUDIT-19` ([`2026-11-30-domain-encapsulation-and-optics-audit.md`](2026-11-30-domain-encapsulation-and-optics-audit.md)) land on `main`. All tickets below assume `OverloadedRecordDot` and read-only `HasField` encapsulation are already in place so Claude suffers zero double-churn.

### `package.yaml` Dependency Schedule (`-Wunused-packages` Safe)

All new Hackage dependencies are present in Stackage **`lts-24.68`** (zero `extra-deps` required). Because `package.yaml` enables `-Wunused-packages` and CI builds with `-Werror`, **add each dependency only in the ticket that first imports it**:

| Target | Package | Introducing Ticket | Purpose |
|---|---|---|---|
| `library` | `safe-exceptions` | `AUDIT-21` | `tryAny` / `catchAny` (never catch `SomeAsyncException`) |
| `library` | `vault` | `AUDIT-24` | Store parsed multipart `(params, files)` once on WAI `Request` `vault` |
| `library` | `cookie` | `AUDIT-24` | RFC 6265 `Web.Cookie.parseCookies` in `Api.Middleware` |
| `tests.bucktracker-test` | `async` | `AUDIT-33` | Multi-threaded SQLite WAL concurrency & race tests (`concurrently_`) |
| `tests.bucktracker-test` | `temporary` | `AUDIT-33` | Race-free `withSystemTempDirectory` in `Db.PoolSpec` & `Api.Setup` |

*(Note: `OverloadedRecordDot` is added to `default-extensions` in `AUDIT-16` with zero extra packages; `mtl` and `http-api-data` are already in `library.dependencies`.)*

### Traceability Matrix (`F-01`–`F-16` & `D-1A`–`D-7A` → `AUDIT-20`–`AUDIT-33`)

| Ticket | Wave | Severity | Findings & Decisions Covered |
|---|---|---|---|
| `AUDIT-20` | Wave 1 | HIGH | `F-03` (bounded `Integer` parsing, unified money & ISO-date parsers) — ✅ Resolved (`a98ce4d`) |
| `AUDIT-21` | Wave 1 | HIGH | `F-06` (`COMMIT` rollback, `ExceptT` tx), `D-2A` (`ReadTx`/`WriteTx`), `D-3B` (`safe-exceptions`) — ✅ Resolved (`f842944`) |
| `AUDIT-22` | Wave 1 | HIGH | `F-01`/`F-06`/`D-7A` (`Db.Transaction` split, `withReplaceable`, `UnknownAccount` fix, in-tx guards) — ✅ Resolved (`7d4debc`, `10ce552`) |
| `AUDIT-23` | Wave 1 | HIGH | `F-04` (eliminate silent row drop & `DomainError` swallowing in `POST /import/commit`) — ✅ Resolved (`db48794`, `10ce552`) |
| `AUDIT-24` | Wave 1 | HIGH | `F-05`/`F-11`/`D-5A` (single-parse multipart via `vault`, `tryAny` in `Api.Import`, `cookie`, Warp error sanitization) — ✅ Resolved (`dcc02ec`, `10ce552`) |
| `AUDIT-25` | Wave 1 | HIGH | `F-07`/`F-11`/`F-15` (read-only/non-mutating CLI maintenance open, concurrent backup isolation) — ✅ Resolved (`4cc752b`, `10ce552`) |
| `AUDIT-26` | Wave 2 | HIGH | `F-01`/`F-10`/`F-14` (`Api.Error`, `Api.Form`, `Api.View.Common`, `Db.Budget.loadBudgetHistory`) — ✅ Resolved (`42bcc2b`, `39a5812`) |
| `AUDIT-27` | Wave 2 | HIGH | `F-01`/`F-02`/`F-12`/`D-1A`/`D-2A` (decompose `Api.Transactions` + `ExceptT` flattening) — ✅ Resolved (`c7ff612`) |
| `AUDIT-28` | Wave 2 | HIGH | `F-01`/`F-02`/`F-10`/`F-12`/`F-15` (remaining `Api.View.*` partials, flatten handlers, fix `editRuleForm`) — ✅ Resolved (`51ac37e`) |
| `AUDIT-29` | Wave 3 | MEDIUM | `F-08`/`D-4A` (`RecurringSchedule`, `DayOfMonth`, `PositiveCents`, `NonEmptyName`, `Iban`, `dayToYearMonth`, `RecurringRuleDraft`) — ✅ Resolved (`a48aa06`) |
| `AUDIT-30` | Wave 3 | MEDIUM | `F-08`/`F-15` (`Camt053` `CreditDebit`, multi-`NtryDtls`, IBAN norm, `partitionEithers`; `Report` total `allocateBasisPoints`, `OpeningBalancePolicy`) — ✅ Resolved (`45b7a09`) |
| `AUDIT-31` | Wave 3 | MEDIUM | `F-09` ($O(T)$ `rolloverMonths` & `buildNetWorthSeries`, scoped `fetchLinesGrouped`, single-row `isActiveCategory`) — ✅ Resolved (`4c71a3b`, `e9dc06a`) |
| `AUDIT-32` | Wave 3 | MEDIUM | `F-11`/`F-16` (`migrations/0005_schema_check_constraints.sql`, before Track F's `0006_forecast_scenarios.sql`) — ✅ Resolved (`8343d90`, `e9dc06a`) |
| `AUDIT-33` | Wave 3 | MEDIUM | `F-13`/`D-6A` (`async` + `temporary`, `Db.PoolSpec` fix, importer QuickCheck properties, WAL concurrency & XSS tests) — ✅ Resolved (`702cb17`, `e9dc06a`) |

---

## 2. Wave 1 — Correctness, Security & Operational Safety (Before Track F)

### `AUDIT-20` [HIGH — `F-03`] Bounded `Integer` Parsing & Unified Euro/ISO-Date Parsers

- **Locations:** `src/Api/Money.hs:73-76`, `src/Domain/Types.hs:165-167`, `src/Domain/Import.hs:215-260`, `src/Api/Transactions.hs:987-1008`, `src/Api/Recurring.hs:259-267`, `src/Api/Import.hs:452-460`, `src/Api/Budget.hs:319-322`, `src/Api/Categories.hs:341-344`, `src/Api/Reports.hs:106-108`
- **Problem:** `Data.Text.Read.decimal` on `Int`/`Int64` wraps silently modulo $2^{64}$ on `>= 20`-digit strings (`"18446744073709551617.00"` wraps to `€1.00`; `?month=18446744073709553642-05` wraps to `2026-05`), and euro/date/decimal parsers are copy-pasted across 9 modules.
- **Implementation Requirements:**
  1. Create `src/Domain/Parse.hs` exporting `parseBoundedInteger :: Int -> Integer -> Integer -> Text -> Maybe Integer`, `parseStrictInt :: Int -> Int -> Text -> Maybe Int`, `parseStrictInt64 :: Int64 -> Int64 -> Text -> Maybe Int64`, and `parseIsoDashedDate :: Text -> Maybe Day` (using `parseStrictInt 1900 2200` + `parseStrictInt 1 12` + `parseStrictInt 1 31` + `fromGregorianValid`).
  2. Create `src/Domain/Money.hs` consolidating `parseSignedEuros`, `parseNonZeroSignedEuros`, `parsePositiveEuros`, `centsToEuroText`, and `basisPointsToPercentText` (using `parseStrictInt64 0 100000000000` for whole euros and `parseStrictInt64 0 99` for fractional cents). Have `Api.Money` re-export `Domain.Money`.
  3. Delete `Domain.Import.parseEuroCentsFlexible`, `Domain.Import.parseDecimalInt64`, `Domain.Import.parseDecimalInt`, `Api.Transactions.parseIsoDate`, and all local `parseInt64`/`parseInt` copies across `Domain.Types` and `Api.*`, routing every caller through `Domain.Parse` / `Domain.Money`.
- **Acceptance Criteria:**
  - [x] Zero direct `Data.Text.Read.decimal` calls into `Int` or `Int64` remain anywhere in `src/`.
  - [x] Tests in `test/Api/MoneySpec.hs`, `test/Domain/TypesSpec.hs`, and `test/Domain/ImportSpec.hs` reject `18446744073709551617.00`, `18446744073709553642-05`, and `18446744073709551622` cleanly.

---

### `AUDIT-21` [HIGH — `F-06`, `D-2A`, `D-3B`] `safe-exceptions`, Protected `COMMIT`, `withImmediateTransactionE` & `ReadTx`/`WriteTx` Tokens

- **Locations:** `package.yaml`, `src/Db/Tx.hs:1-57`, `src/Api/Middleware.hs:265`, `src/Db/Pool.hs:116`, `src/Db/Backup.hs:225`
- **Problem:** `execute_ conn "COMMIT"` in `Db.Tx` sits outside `onException ... ROLLBACK` (risking poisoned pooled connections with open transactions); `withImmediateTransaction` cannot roll back on `Either.Left`; there is no compile-time separation between read snapshots and `BEGIN IMMEDIATE` write contexts; and `try @SomeException` swallows async exceptions (`ThreadKilled`, `UserInterrupt`).
- **Implementation Requirements:**
  1. Add `- safe-exceptions` to `library.dependencies` in `package.yaml`.
  2. Replace `Control.Exception.try @SomeException` with `Control.Exception.Safe.tryAny` in `Db.Tx`, `Db.Pool`, `Db.Backup`, and `Api.Middleware`.
  3. In `src/Db/Tx.hs`, wrap the entire `restore (action >> execute_ conn "COMMIT")` inside `onException ... (ignoringSync (execute_ conn "ROLLBACK"))` for both `withImmediateTransaction` and `withReadSnapshot`.
  4. Add `withImmediateTransactionE :: Connection -> ExceptT e IO a -> IO (Either e a)` which issues `ROLLBACK` on `Left e` as well as on synchronous exceptions, and issues `COMMIT` only on `Right a`.
  5. Introduce opaque capability wrappers `newtype ReadTx = ReadTx Connection` and `newtype WriteTx = WriteTx Connection` (constructors internal to `Db.Tx`, plus `readTxConn`/`writeTxConn` accessors for `Db.*`) with `withReadTx :: Connection -> (ReadTx -> IO a) -> IO a`, `withWriteTx :: Connection -> (WriteTx -> IO a) -> IO a`, and `withWriteTxE :: Connection -> (WriteTx -> ExceptT e IO a) -> IO (Either e a)`.
- **Acceptance Criteria:**
  - [x] Zero `try @SomeException` calls remain in `src/`.
  - [x] `test/Db/TxSpec.hs` verifies `withImmediateTransactionE` rolls back SQLite writes on `Left` and `withImmediateTransaction` rolls back if `COMMIT` raises a constraint/SQL error (e.g. deferred constraint or injected failure), leaving the connection clean (`getAutocommit` / subsequent `BEGIN IMMEDIATE` succeeds).

---

### `AUDIT-22` [HIGH — `F-01`, `F-06`, `D-7A`] Split `Db.Transaction`, Fix `withReplaceable` & `UnknownAccount` 500, Move Archive/Existence Guards In-Transaction

- **Locations:** `src/Db/Transaction.hs:1-810`, `src/Db/Category.hs:84-97`, `src/Db/Account.hs`, `src/Db/Assignment.hs`, `src/Domain/Error.hs`, `src/Api/{Accounts,Budget,Categories,Transactions}.hs`
- **Problem:** `Db.Transaction` is 810 LOC with 5 copies of the 10-column `SELECT`; `withReplaceable` runs `deleteRowsFor` before `replaceWith` inside `withImmediateTransaction` (so a `Left` return from `replaceWith` would commit the `DELETE`!); `requireAccount` throws an uncaught `UnknownAccount` IO exception (`500`); and `Db.Category.insertCategory` plus `Api.*` archive/existence checks suffer from cross-transaction TOCTOU gaps.
- **Implementation Requirements:**
  1. Split `src/Db/Transaction.hs` into:
     - `src/Db/Transaction/Row.hs` (`TransactionRow`, `LineRow`, `GroupedLineRow`, `assembleTransaction`, `rowsToTransactions`, `transactionColumnsSelect`)
     - `src/Db/Transaction/Query.hs` (`getTransaction`, `listTransactionsForAccount`, `listTransactionsInMonth`, `listAllTransactions`, `transferSiblingsOf`)
     - `src/Db/Transaction/Write.hs` (`insertInflow`, `insertSpending`, `insertSpendingInTx`, `insertTransfer`, `insertTransferWithHashes`, `insertTransferWithHashesInTx`, `attachImportHash`)
     - `src/Db/Transaction/Edit.hs` (`withReplaceable`, `reconcileAccountIfMatches`, `setTransactionCleared`, `deleteTransaction`, `updateInflow`, `updateSpending`, `updateTransfer`)
     - `src/Db/Transaction.hs` (thin facade re-exporting public symbols).
  2. Add `UnknownAccountId AccountId`, `ArchivedAccount`, and `ArchivedCategory` to `DomainError`. Replace `requireAccount`'s `throwIO (UnknownAccount aid)` with `ExceptT` returning `Left (UnknownAccountId aid)` (removing `UnknownAccount` exception).
  3. Rewrite `withReplaceable` over `withImmediateTransactionE` (`AUDIT-21`), flattening its 5-level `case` pyramid (`getTransaction` → `transferSiblingsOf` → `lockCheck` → `precheck` → `deleteRowsFor` → `replaceWith`) so any `Left` rolls back `deleteRowsFor` automatically.
  4. Enforce active-account / active-category checks inside `Db.*` transactions:
     - Wrap `Db.Category.insertCategory` (`84-97`) in `withImmediateTransactionE` (returning `Left` if group is missing or archived).
     - Move `fromAccId == toAccId` and `amount <= zeroCents` guards into `insertTransferWithHashesInTx` as well as the public wrappers; verify target account(s) exist and are active on create (and not moved onto a newly chosen archived account/category on update) inside the `Db.Transaction.{Write,Edit}` transaction.
     - Add `Db.Account.archiveAccountIfClean`, `Db.Category.archiveCategoryGroupIfEmpty`, `Db.Category.archiveCategoryIfZero`, and `Db.Assignment.setAssignmentIfActive` (returning `Either DomainError ()`) so `Api.Accounts`, `Api.Categories`, and `Api.Budget` no longer run unlocked read-then-write preconditions across separate transactions.
- **Acceptance Criteria:**
  - [x] `Db.Transaction` has zero `SELECT` column-list duplication and no module over ~250 LOC.
  - [x] A `Left` from `replaceWith` inside `withReplaceable` leaves original rows intact; missing `AccountId` returns `Left (UnknownAccountId aid)` instead of throwing `500`.
  - [x] `test/Db/*Spec.hs` covers `insertCategory` archived/missing group, `UnknownAccountId`, and transactional archive guards. *(Note: `Db.Category.archiveCategoryIfZero` is intentionally deferred to `AUDIT-34` so it lands once together with the active-recurring-rule guard.)*

---

### `AUDIT-23` [HIGH — `F-04`] Eliminate Silent Row Drop & `DomainError` Swallowing in `POST /import/commit`

- **Locations:** `src/Api/Import.hs:311-312, 378, 397-434`, `src/Db/Import.hs:124-160`
- **Problem:** Checked import rows with an unselected category (`""`), invalid payee, or archived target yield `Nothing` in `resolveCommitRow` and are silently dropped, returning `"OK: N row(s) imported."`; `Db.Import.commitOneRow` swallows `Left DomainError` via `isRight <$>` and reports failed writes as `"already imported, skipped"`.
- **Implementation Requirements:**
  1. Change `resolveCommitRow` in `Api.Import` to return `Either (Int, Text) (Maybe CommitRowInput)` where `Right Nothing` means unchecked and `Left (rowNum, reason)` means checked-but-invalid (e.g. missing category selection, invalid payee, zero amount, invalid/archived target).
  2. In `handleCommit`, if any checked row returns `Left`, abort before calling `commitImportBatch` and re-render the import page under `400` with an `errorBanner` listing the invalid row number(s) and reason(s).
  3. Change `Db.Import.commitImportBatch` to run inside `withImmediateTransactionE` (`Connection -> AccountId -> [CommitRowInput] -> IO (Either DomainError (Int, Int))`), re-checking target account/category active status inside the batch transaction and propagating `Left DomainError` (rolling back the entire batch) instead of `isRight <$>`.
- **Acceptance Criteria:**
  - [x] Submitting a checked row with `-- Choose a category --` (`action=""`) returns `400` with a clear error banner and writes 0 rows.
  - [x] Any `DomainError` inside `commitImportBatch` rolls back the entire batch and surfaces `Left DomainError` to `handleCommit`.

---

### `AUDIT-24` [HIGH — `F-05`, `F-11`, `D-5A`] Single-Parse Multipart via WAI `Vault`, Catch `parseRequestBodyEx` in `Api.Import`, RFC 6265 `cookie` Parsing & Warp Error Sanitization

- **Locations:** `package.yaml`, `src/Api/Middleware.hs:241-269, 327-342`, `src/Api/Import.hs:189, 370`, `app/Main.hs:68`
- **Problem:** Requests carrying `X-CSRF-Token` bypass `checkFinalCsrf`'s `try` wrapper and crash with `500` on malformed multipart in `Api.Import`; non-JS multipart uploads parse 10 MiB into RAM twice; `parseCookies` is hand-rolled; `constTimeEq` allocates `[Word8]`; and Warp lacks an explicit `setOnExceptionResponse`.
- **Implementation Requirements:**
  1. Add `- vault` and `- cookie` to `library.dependencies` in `package.yaml`.
  2. In `src/Api/Middleware.hs`:
     - Replace `parseCookies` (`331-334`) with `Web.Cookie.parseCookies` (`cookie`).
     - Replace `BS.zipWith` in `constTimeEq` (`339-342`) with a zero-list strict byte loop (`BS.index` fold over `[0 .. BS.length a - 1]`).
     - Allocate an `unsafePerformIO Vault.newKey` (standard `vault` pattern; or pass `Vault.Key` in `SecurityConfig` / `AppEnv` to avoid `unsafePerformIO` completely!) for parsed multipart `([Param], [File LBS.ByteString])`. Passing `multipartVaultKey :: Vault.Key ([Param], [File LBS.ByteString])` via `SecurityConfig` and `AppEnv` keeps the code 100% pure/safe with zero `unsafePerformIO`.
     - When `checkFinalCsrf` parses `multipart/form-data` using `tryAny (parseRequestBodyEx ...)`, store the parsed result in `req'`'s `vault` so `Api.Import` reads it in $O(1)$ without re-parsing.
  3. In `src/Api/Import.hs:189, 370`: read from `vault` first; if absent (e.g. `X-CSRF-Token` header path), run `tryAny (parseRequestBodyEx ...)` and return a `400` HTML error banner on parse failure instead of `500`.
  4. In `app/Main.hs:68`: configure `setOnExceptionResponse` on `defaultSettings` to return a generic `500 Internal Server Error` plain-text body with zero exception details.
- **Acceptance Criteria:**
  - [x] Sending malformed `multipart/form-data` **with** a valid `X-CSRF-Token` header to `/import/preview` or `/import/commit` returns `400` (never `500`).
  - [x] Non-JS multipart submission parses the body only once; quoted/spaced `Cookie` headers parse via `Web.Cookie.parseCookies`.

---

### `AUDIT-25` [HIGH — `F-07`, `F-11`, `F-15`] Read-Only/Non-Mutating CLI Maintenance Open & Concurrent Backup Isolation

- **Locations:** `app/Main.hs:74-99`, `src/Db/Pool.hs`, `src/Db/Backup.hs:69-114, 173-201`, `src/Api/Monad.hs`, `src/Api/Accounts.hs:214-224`
- **Problem:** `--integrity-check` and `--backup` call `createPool`, which creates an empty DB on typos, switches `journal_mode = WAL`, runs migrations, and checkpoints WAL before inspecting or backing up; `isSelfOverwrite` creates destination parent directories before verifying non-self; and concurrent backups in the same second collide on `-00.db.tmp`.
- **Implementation Requirements:**
  1. Add `Db.Pool.openExistingForMaintenance :: Bool -> FilePath -> (Connection -> IO a) -> IO (Either MaintenanceOpenError a)` that:
     - Checks `doesFileExist dbPath` (returning `Left (MissingDatabaseFile dbPath)` if absent — never creating an empty DB).
     - Opens a single connection with `PRAGMA busy_timeout = 5000`, sets `PRAGMA query_only = ON` when `readOnly = True`, and **never** runs `PRAGMA journal_mode = WAL`, `runMigrations`, or `wal_checkpoint(TRUNCATE)`.
  2. Update `runIntegrityCheck` (`readOnly = True`), `runManualBackup` (`readOnly = False`, online backup source only), and `runBackupTo` (`readOnly = False`) in `app/Main.hs` to use `openExistingForMaintenance` and exit non-zero on missing DB.
  3. **CI Coordination Flag (for Architect post-commit sync):** Once `AUDIT-25` lands, `.github/workflows/ci.yml:67-68` must initialize a schema DB (e.g. a `--init-db` / quick startup-and-exit or existing fixture) before calling `--integrity-check`. Flag this in the commit summary so Carbon updates `.github/workflows/ci.yml` in the same milestone gate.
  4. In `src/Db/Backup.hs`:
     - Fix `isSelfOverwrite` (`103-114`) so it canonicalizes `takeDirectory` only if it already exists (`doesDirectoryExist`), avoiding creating `destPath`'s parent directory on a self-overwrite rejection.
     - Use a unique staging path (`destPath <> "." <> uuidText <.> "tmp"`) inside `backupTo`, and serialize `POST /accounts/backup` in `Api.Accounts` via an `appBackupLock :: MVar ()` on `AppEnv` (or `withMVar`).
- **Acceptance Criteria:**
  - [x] Running `bucktracker-exe --integrity-check` on a non-existent path exits non-zero and creates zero files.
  - [x] Running `--backup` on a DB with a pending migration does **not** apply the migration to the source DB.
  - [x] Concurrent `createTimestampedBackup` calls in the same second produce distinct verified files without `.tmp` collision.

---

## 3. Wave 2 — Module Decomposition, `ExceptT` Flattening & Lucid View Partials (Cuts Token Burn >50%)

### `AUDIT-26` [HIGH — `F-01`, `F-10`, `F-14`] Shared `Api.Error`, `Api.Form` (`FromHttpApiData`), `Api.View.Common` & `Db.Budget.loadBudgetHistory`

- **Locations:** New modules `src/Api/Error.hs`, `src/Api/Form.hs`, `src/Api/View/Common.hs`, `src/Db/Budget.hs`
- **Implementation Requirements:**
  1. **`src/Api/Error.hs`:** Single exhaustive `domainErrorText :: DomainError -> Text` covering every constructor in `Domain.Error` (no wildcard `_ ->` catch-all hiding `NameTooLong` / `InvalidCharacters` / `UnknownAccountId`).
  2. **`src/Api/Form.hs`:**
     - `ExceptT` ergonomics (`hoistMaybe`, `hoistEither`, `ensure`).
     - `FromHttpApiData` / `ToHttpApiData` instances (using `AUDIT-20`'s strict `parseStrictInt64` / `parseYearMonth` — put `{-# OPTIONS_GHC -Wno-orphans #-}` here cleanly, matching `Db.Field`) for `AccountId`, `CategoryGroupId`, `CategoryId`, `TransactionId`, `RecurringRuleId`, and `YearMonth`.
  3. **`src/Api/View/Common.hs`:** Shared Lucid components replacing 4–5× copy-pasted helpers:
     - `monthNav :: Text -> YearMonth -> Html ()` (with optional extra query suffix param)
     - `kpiCard :: Text -> Text -> Html ()`
     - `archiveToggleButton :: CsrfToken -> Text -> Text -> Bool -> Text -> Html ()`
     - `tableWrapper :: Text -> Html () -> Html ()`
     - `idText` helpers and $O(\log N)$ `Map`-indexed name lookup helpers (`accountNameMap`, `categoryNameMap`, `groupNameMap`, `lookupNameOrDash`).
  4. **`src/Db/Budget.hs`:** Extract `loadBudgetHistory :: Connection -> YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction])` wrapped in one `withReadSnapshot`, replacing the 3× duplicated 5-table rollover-loading blocks in `Api.Budget`, `Api.Categories`, and `Api.Recurring`.
- **Acceptance Criteria:**
  - [x] All four shared modules compile cleanly with `-Wall -Werror` and Haddock comments on every exported symbol.
- **Status:** Resolved (`42bcc2b`, `39a5812` with `.hlint.yaml` `0dddce3`).

---

### `AUDIT-27` [HIGH — `F-01`, `F-02`, `F-12`, `D-1A`, `D-2A`] Decompose `Api.Transactions` (1,008 LOC → ~160 LOC) & Flatten with `ExceptT`

- **Locations:** `src/Api/Transactions.hs`, new `src/Api/View/Transactions.hs`, new `src/Api/View/Transactions/Forms.hs`
- **Implementation Requirements:**
  1. Move all register rendering (`transactionsContent`, `accountFilterBanner`, `transactionsTable`, `transactionRow`, `statusBadge`, `clearButton`, `editToggle`, `deleteButton`, `categorizationText`, `isLockedTransaction`) into `src/Api/View/Transactions.hs`.
  2. Move all 6 create/edit forms + choice helpers (`accountChoices`, `categoryChoices`, `accountOption`, `categoryOption`, `newInflowForm`, `editInflowForm`, `newSpendingForm`, `editSpendingForm`, `splitLineRow`, `newTransferForm`, `editTransferForm`) into `src/Api/View/Transactions/Forms.hs`, factoring shared field grids between create and edit variants.
  3. In `src/Api/Transactions.hs`:
     - Replace `Capture "id" Int64` with `Capture "id" TransactionId` (via `Api.Form`).
     - Replace CPS `withValidInflow`, `withValidSpending`, and `withValidTransfer` (6–10 nesting levels) with flat `ExceptT Text IO` validators + a single `runTransactionMutation` helper that borrows `AppEnv` (`csrf` + `withConn`) once and routes `Left err` to `withError` and `Right ()` to `renderDefault`.
- **Acceptance Criteria:**
  - [x] `src/Api/Transactions.hs` contains zero Lucid markup and zero CPS callbacks (clean separation of concerns; ~200 LOC is a soft structural guide — keep meaningful "why"/invariant comments intact and flag if a future split would help).
  - [x] All existing `test/Api/TransactionsSpec.hs` examples pass unchanged.
- **Status:** Resolved (`c7ff612`; `Api.Transactions` 399 LOC flagged as a future split candidate).

---

### `AUDIT-28` [HIGH — `F-01`, `F-02`, `F-10`, `F-12`, `F-15`] Extract Remaining `Api.View.*` Partials, Flatten Handlers & Fix `Api.Recurring.editRuleForm`

- **Locations:** `src/Api/{Accounts,Budget,Categories,Import,Recurring,Reports}.hs`, new `src/Api/View/{Accounts,Budget,Categories,Import,Recurring,Reports}.hs`
- **Implementation Requirements:**
  1. Extract Lucid rendering from `Accounts`, `Budget`, `Categories`, `Import`, `Recurring`, and `Reports` into `src/Api/View/<Page>.hs` consuming `Api.View.Common`.
  2. Flatten 5–7-level nested `case`/`if` chains in `Api.Import.handlePreview`, `Api.Budget.assignHandler`, `Api.Accounts.reconcileAccountHandler`, and `Api.Categories.createCategoryHandler` using `ExceptT Text IO` + `Api.Error.domainErrorText` (surfacing `NameTooLong` and `InvalidCharacters` banners on `/accounts` and `/categories`).
  3. Switch `Capture "id" Int64` → `Capture "id" AccountId` / `CategoryGroupId` / `CategoryId` / `RecurringRuleId` across `Api.Accounts`, `Api.Categories`, and `Api.Recurring`.
  4. **Fix `Api.Recurring.editRuleForm` (`426`):** Retain the rule's existing target category in the `<select>` even if archived (labelled `(archived)`, matching `Api.Transactions.categoryChoices`) so editing another field never silently reassigns the rule.
  5. **Fix `Api.Recurring.fundedBanner` (`298-302`):** Ignore negative `?funded=` query values (`n < 0 -> mempty`), and document the HTMX (`200` + `errorBanner`) vs PRG (`400`/`404`) convention explicitly in module Haddocks.
- **Acceptance Criteria:**
  - [x] Every `src/Api/<Page>.hs` handler module contains zero inline Lucid page rendering and delegates markup cleanly to `Api.View.*` (~220 LOC is a soft structural guide — keep useful rationale comments intact and flag any still-large module for a future split).
  - [x] Editing a `RecurringRule` whose target category is archived preserves that category in the form `<select>` (covered in `test/Api/RecurringSpec.hs`).
- **Status:** Resolved (`51ac37e`; `Api.Import` 389 LOC and `Api.Recurring` 248 LOC flagged as future split candidates, and `Api.Categories.hasNonZeroBalanceFromNowOn` deferred to `AUDIT-34`'s atomic `archiveCategoryIfZero`).

---

## 4. Wave 3 — Type Safety, Performance & Test Suite Hardening

### `AUDIT-29` [MEDIUM — `F-08`, `D-4A`] Seal Remaining Domain Types (`RecurringSchedule`, `DayOfMonth`, `PositiveCents`, `NonEmptyName`, `Iban`, Bounded `dayToYearMonth`, `RecurringRuleDraft`)

- **Locations:** `src/Domain/Types.hs`, `src/Domain/Account.hs`, `src/Domain/Validation.hs`, `src/Domain/Recurring.hs`, `src/Db/Account.hs`, `src/Db/Recurring.hs`, `src/Api/Recurring.hs`
- **Implementation Requirements:**
  1. Add smart-constructed `newtype`s with read-only `GHC.Records.HasField` instances + `OverloadedRecordDot` (`D-4A`):
     - `PositiveCents` (`mkPositiveCents :: Cents -> Either DomainError PositiveCents` / `positiveCentsToCents`)
     - `DayOfMonth` (`mkDayOfMonth :: Int -> Either DomainError DayOfMonth`, `1..31`)
     - `MonthOfYear` (`mkMonthOfYear :: Int -> Either DomainError MonthOfYear`, `1..12`)
     - `NonEmptyName` (`mkNonEmptyName :: Text -> Text -> Either DomainError NonEmptyName`, `1..80`, no control chars)
     - `Iban` (`mkIban :: Text -> Maybe Iban`, uppercase alphanumeric `<= 34` chars) — update `Account` and `Db.Account.setAccountIban` to store `Maybe Iban`.
  2. Replace `rrCadence :: RecurringCadence` + `rrAnchorMonth :: Maybe Int` in `Domain.Recurring.RecurringRule` with one algebraic type `data RecurringSchedule = ScheduleMonthly | ScheduleQuarterly MonthOfYear | ScheduleAnnual MonthOfYear` alongside `PositiveCents` and `DayOfMonth`, eliminating every `fromMaybe 1` (`Domain/Recurring.hs:199-200`) and `maybe "?"` (`Api/Recurring.hs:482`). Keep `cadenceToText` / `cadenceFromText` at the `Db.Field` / form edge.
  3. Introduce `RecurringRuleDraft` record to eliminate the 8-tuple in `Api.Recurring.parseRecurringForm` (`:234`) and the 9–10 positional parameters in `Db.Recurring.insertRecurringRule` / `updateRecurringRule` (`:82-132`).
  4. Enforce `[1900, 2200]` in `dayToYearMonth` (`Domain/Types.hs:127-130`) / `Db.Field` `Day` decode or return `Either DomainError YearMonth` where `Day` is untrusted.
- **Acceptance Criteria:**
  - [x] Illegal recurring rule states (monthly with anchor month, quarterly/annual without anchor month, non-positive amount, day `0`/`32`) are unrepresentable in `RecurringRule`.
  - [x] `Db.Account.setAccountIban` accepts `Maybe Iban`, never raw `Maybe Text`.
- **Status:** Resolved (`a48aa06`; `NonEmptyName`/`mkNonEmptyName` added in `Domain.Validation` for new fields without rippling existing `.name` read sites).

---

### `AUDIT-30` [MEDIUM — `F-08`, `F-15`] Hardening `Domain.Import.Camt053` & `Domain.Report` Totality

- **Locations:** `src/Domain/Import/Camt053.hs:129, 160, 205, 218, 267-272, 299`, `src/Domain/Report.hs:69-101, 273-277`
- **Implementation Requirements:**
  1. In `src/Domain/Import/Camt053.hs`:
     - Parse `<CdtDbtInd>` into `data CreditDebit = Credit | Debit` (`"CRDT"` / `"DBIT"` only), returning `Left (MalformedXml ...)` on any other value instead of defaulting to positive credit.
     - Fix `txDtlsListOf` (`204-205`) to collect across **all** `<NtryDtls>` children (`concatMap (childrenNamed "TxDtls") (childrenNamed "NtryDtls" ntry)`).
     - Normalize `irCounterpartyIban` via `mkIban`/`normalizeIban` (`299`).
     - Replace `isPrimary` + `fromMaybe ""` (`267-272`) with `partitionEithers` separating `PrimaryRow` from `FallbackRow`.
  2. In `src/Domain/Report.hs`:
     - Remove partial `Map.!` at `:97` and `:100` in `allocateBasisPoints` using `Map.lookup` / `IntMap` or zip-tagged tuples.
     - Replace the bare `Bool` in `buildCashFlowSeries` (`:273`) with `data OpeningBalancePolicy = IncludeOpeningBalances | ExcludeOpeningBalances`.
     - Guard `ratioBasisPoints` (`:72`) against `Int64` overflow when scaling extreme ratios (`clampToInt64`).
- **Acceptance Criteria:**
  - [x] Zero partial `Map.!` calls anywhere in `src/`.
  - [x] `test/Domain/ImportSpec.hs` covers invalid `<CdtDbtInd>` rejection and multi-`<NtryDtls>` batch entries.
- **Status:** Resolved (`45b7a09`; `.hlint.yaml` temporary `Domain.Report` allowlist removed).

---

### `AUDIT-31` [MEDIUM — `F-09`] Algorithmic & Query Efficiency

- **Locations:** `src/Domain/Budget.hs:225-245`, `src/Domain/Report.hs:127-148`, `src/Api/View/Reports.hs`, `src/Db/Transaction/{Row,Query}.hs`, `src/Db/Recurring.hs:137-140`
- **Implementation Requirements:**
  1. **`Domain.Budget.rolloverMonths`:** Pre-index `assignments` into `Map (YearMonth, CategoryId) Cents`, `txs` into `Map (YearMonth, CategoryId) Cents` and `Map YearMonth Cents` (inflows), and on-budget `AccountId`s into `Set AccountId` so folding runs in $O((A + T)\log(A + T) + M \cdot C \log(M \cdot C))$.
  2. **`Domain.Report.buildNetWorthSeries` & `buildAccountSnapshots`:** Bucket transaction deltas per `(YearMonth, AccountId)` once and compute cumulative balances with `scanl` ($O(T \log T + M \cdot |accounts|)$). Expose `buildAccountSnapshots` from `Domain.Report` so `Api.View.Reports.accountSnapshotTable` does zero ledger filtering/summing.
  3. **`Db.Transaction` scoped `fetchLinesGrouped`:** Scope `SELECT transaction_id, category_id, amount FROM transaction_lines` to match the parent query (`WHERE transaction_id IN (SELECT id FROM transactions WHERE ...)` or month/account predicate) instead of scanning the entire `transaction_lines` table on every `listTransactionsInMonth` / `listTransactionsForAccount`, and build `NonEmpty` via `cons` + `NE.reverse` in $O(k)$ instead of $O(k^2)$ `old <> new`.
  4. **`Db.Recurring.isActiveCategory`:** Query `SELECT archived_at FROM categories WHERE id = ?` instead of loading the entire `categories` table.
- **Acceptance Criteria:**
  - [x] All QuickCheck invariants in `Domain.BudgetSpec` and `Domain.ReportSpec` pass with zero behavioral change.
- **Status:** Resolved (`4c71a3b`, plus `e9dc06a` fixing `buildAccountSnapshots` gap-month sweep via `sweepBalances`).

---

### `AUDIT-32` [MEDIUM — `F-11`, `F-16`] SQLite Schema Constraint Hygiene (`0005` Before Track F)

- **Locations:** `migrations/0005_schema_check_constraints.sql`, `test/Db/MigrationsSpec.hs` *(Track F's `forecast_scenarios` migration is shifted to `0006_forecast_scenarios.sql` across `docs/phases/*`)*
- **Problem:** `0001_initial.sql` lacks `CHECK (length(trim(name)) > 0)` on `accounts`/`category_groups`/`categories`, `CHECK (year BETWEEN 1900 AND 2200)` on `assignments`, and `CHECK (account_id != counterpart_account_id)` on transfers; `PRAGMA foreign_keys = ON;` inside `0001` and `0004` is a no-op inside `BEGIN IMMEDIATE`.
- **Implementation Requirements:**
  1. Do **not** edit already-shipped `0001`–`0004` migrations (applied DBs track applied filenames in `schema_migrations`).
  2. Add `migrations/0005_schema_check_constraints.sql` enforcing those invariants via `CREATE TRIGGER ... BEFORE INSERT` and `BEFORE UPDATE` (`SELECT RAISE(ABORT, ...)`), rather than table rebuilds—`applyMigration` runs inside `BEGIN IMMEDIATE`, where SQLite cannot toggle `PRAGMA foreign_keys = OFF` without risking FK/cascade issues on referenced tables:
     - `length(trim(NEW.name)) > 0` on `accounts`, `category_groups`, and `categories` (`BEFORE INSERT` & `BEFORE UPDATE`).
     - `NEW.year BETWEEN 1900 AND 2200` on `assignments` (`BEFORE INSERT` & `BEFORE UPDATE`).
     - `NEW.kind != 'transfer' OR NEW.account_id != NEW.counterpart_account_id` on `transactions` (`BEFORE INSERT` & `BEFORE UPDATE`).
  3. Omit any no-op `PRAGMA foreign_keys = ON;` statement from `0005_schema_check_constraints.sql` and all future migrations (`Db.Pool.openConfigured` sets it per connection).
- **Acceptance Criteria:**
  - [x] `Db.MigrationsSpec` validates constraint rejection (`empty name`, `year = 1800`, self-transfer) on both `INSERT` and `UPDATE` at the SQLite layer without breaking existing valid databases.
- **Status:** Resolved (`8343d90`, plus `e9dc06a` stripping tab/CR/LF via `trim(NEW.name, char(9, 10, 13, 32))`).

---

### `AUDIT-33` [MEDIUM — `F-13`, `D-6A`] Test Harness Hardening (`async` + `temporary`), Importer Property Tests, WAL Concurrency & XSS Tests

- **Locations:** `package.yaml`, `test/Db/PoolSpec.hs:74, 102, 117`, `test/Api/Setup.hs:84-90, 136, 141`, `test/Domain/ImportSpec.hs`, `test/Domain/Gen.hs`, `test/Db/TxSpec.hs` / `test/Db/TransactionSpec.hs`, `test/Api/*Spec.hs`
- **Implementation Requirements:**
  1. Add `- async` and `- temporary` to `tests.bucktracker-test.dependencies` in `package.yaml`.
  2. In `test/Db/PoolSpec.hs`: replace hardcoded `length rows shouldBe 3` (`:117`) with the dynamic count of `.sql` files in `migrations/`, and wrap every file-backed DB test in `System.IO.Temp.withSystemTempDirectory` (never shared `tmpDir </> "backups"`).
  3. In `test/Api/Setup.hs`: replace `openTempFile`/`removeFile`/`createDirectory` (`84-90`) with `withSystemTempDirectory` (eliminating the temp-dir TOCTOU race), and replace partial `TLE.decodeUtf8` (`136, 141`) with `TLE.decodeUtf8With TextEncodingError.lenientDecode`.
  4. In `test/Domain/ImportSpec.hs`: add QuickCheck properties for:
     - `decodeBytesTotal` totality across all 256 `Word8` values and arbitrary `ByteString`s.
     - Synthetic `.TAB` generator round-trip + window-invariance property (any contiguous slice `[i..j]` produces identical `ImportHash`es).
     - `parseCamt053` / `parseAbnTab` crash-freedom on arbitrary byte inputs.
  5. In `test/Domain/Gen.hs`: generate archived accounts/categories, non-consecutive gap months in `genMultiMonthWorld`, and `> 19`-digit overflow inputs.
  6. Add multi-threaded WAL concurrency tests (`Control.Concurrent.Async.concurrently_`) against a file-backed pooled DB exercising concurrent `updateSpending`, `reconcileAccountIfMatches`, `commitImportBatch`, and `createTimestampedBackup`.
  7. Add XSS/HTML-escaping tests in `test/Api/*Spec.hs` asserting payees, account names, category names, and `data-payee` attributes containing `<script>alert(1)</script>`, `"`, `'`, and `&` render properly escaped.
- **Acceptance Criteria:**
  - [x] `stack test --fast --ghc-options="-Werror"` passes with zero warnings, zero flaky temp-dir failures, and full concurrency/XSS/PBT coverage.
- **Status:** Resolved (`702cb17`, plus `e9dc06a` filtering `Db.PoolSpec` migration count to `.sql` files).

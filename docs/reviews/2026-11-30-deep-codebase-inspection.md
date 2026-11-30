# Deep Codebase Inspection & Improvement Options (Read-Only Analysis)

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect)
- **Mode:** Read-only full-codebase inspection (`src/`, `app/`, `migrations/`, `static/`, `test/`, `package.yaml`, `.github/workflows/`)
- **Workspace Snapshot:** Post-Track D (`8395816`) plus Claude's in-progress Track E working tree (`Domain.Recurring`, `Db.Recurring`, `Api.Recurring`, `migrations/0004_recurring_rules.sql`) — left strictly untouched.
- **Baseline Exclusions:** `AUDIT-01`–`AUDIT-15` (resolved) and `AUDIT-16`–`AUDIT-19` (queued in [`2026-11-30-domain-encapsulation-and-optics-audit.md`](2026-11-30-domain-encapsulation-and-optics-audit.md) for sealing domain encapsulation via `OverloadedRecordDot` + read-only `HasField`) are excluded. Every finding below (`F-01`–`F-16`) is **net-new**.

---

## Executive Summary & Token-Burn Impact

Bucktracker's pure domain core (`Domain.Budget`, `Domain.Report`, `Domain.Import`, `Domain.Recurring`) and security-middleware threat model (`Api.Middleware`, `Db.Tx`, `Db.Backup`) are already unusually disciplined. However, the **HTTP/persistence seams and module boundaries** have scaled organically through Tracks A–E into large, multi-responsibility files with deeply nested control flow and duplicated parsing/rendering boilerplate.

Three structural improvements stand out as the highest leverage for both **engineering quality** and **cutting Claude's token burn per ticket roughly in half**:

1. **Module Decomposition (`F-01`):** `src/Api/Transactions.hs` (**1,008 LOC**) and `src/Db/Transaction.hs` (**810 LOC**) alone account for ~23% of all production Haskell code. Splitting monolithic `Api.*` handlers from view rendering and splitting `Db.Transaction` into `Query`/`Write`/`Edit` submodules prevents Claude from reading 500–1,000 lines of unrelated Lucid HTML or SQL codecs on every single-route or single-query ticket.
2. **Extracting Lucid View Partials (`F-01`, `F-14`):** 50–70% of every `Api.*` module (`Api.Transactions`, `Api.Recurring`, `Api.Import`, `Api.Reports`, `Api.Accounts`, `Api.Categories`, `Api.Budget`) is inline Lucid markup, with `monthNav`, `kpiCard`, `archive*ToggleButton`, and linear `*NameFor` lookups copy-pasted across modules. Moving views into `Api.View.*` + `Api.View.Common` isolates HTML edits from Servant routing and form validation.
3. **Flattening Nested Control Flow (`F-02`):** Handler validators (`withValidSpending` + `editSpendingHandler` = **10 levels of nesting**), `Api.Import.handlePreview` (**7 levels**), and `Db.Transaction.withReplaceable` (**5 levels**) use deep `case`/`if`/CPS pyramids instead of `ExceptT` / `MaybeT` (`mtl` is already in `package.yaml`), inflating diffs and cognitive load.

In addition, the audit identified **four High-severity correctness/security/operational defects** (`F-03`–`F-07`) that warrant prioritization ahead of Track F: silent `Int`/`Int64` modular overflow in `Data.Text.Read.decimal` parsers, silent row/error swallowing in `POST /import/commit`, an uncaught `parseRequestBodyEx` `500` crash on `X-CSRF-Token` multipart requests, `withReplaceable` commit-on-`Left` / unprotected `COMMIT` holes in `Db.Tx`/`Db.Transaction`, and CLI `--backup`/`--integrity-check` mutating/migrating the database before inspecting or backing it up.

### Largest Production Modules Today (`src/`)

| Module | LOC | Primary Responsibilities Mixed Together |
|---|---:|---|
| `src/Api/Transactions.hs` | 1,008 | Servant API, `FromForm`, CPS validation, archived-move rules, 9 handlers, 6 forms, register table, date/ID parsers |
| `src/Db/Transaction.hs` | 810 | Row codecs + `FromRow`, batched line grouping, 3 inserts, 4 reads, reconciliation, `withReplaceable` delete/edit engine |
| `src/Api/Recurring.hs` | 499 | Servant API, `FromForm`, validation, `domainErrorText`, 6 PRG handlers, KPI/forms/tables, cadence formatting |
| `src/Api/Import.hs` | 463 | Raw WAI router, multipart parsing, preview classification UI, commit re-validation, duplicated parsers |
| `src/Api/Reports.hs` | 415 | Servant API, query parsing, balance recomputation inside HTML helpers, inline SVG charts, tables |
| `src/Api/Accounts.hs` | 406 | Servant API, `FromForm`, 7 handlers, reconciliation/IBAN/backup UI |
| `src/Domain/Recurring.hs` | 353 | `RecurringRule` smart constructor, date clamping, cycle accruals, baselines, status evaluation, funding plan |
| `src/Api/Middleware.hs` | 349 | Security headers, `Host` allowlist, streaming body cap, CSRF checks, cookie parser, constant-time compare |
| `src/Api/Categories.hs` | 344 | Servant API, `FromForm`, 7 handlers, rollover balance check, groups & categories HTML |
| `src/Api/Budget.hs` | 322 | Servant API, `FromForm`, 2 handlers, rollover loader, inline Alpine budget table |

---

## 1. High Severity / High Impact (`F-01`–`F-07`)

### `F-01` [HIGH — Architecture / Maintainability / Token Burn] Monolithic `Api.*` & `Db.Transaction` Modules Mixing Concerns

- **Locations:**
  - `src/Api/Transactions.hs:1-1008`
  - `src/Db/Transaction.hs:1-810` (specifically duplicated 10-column `SELECT` at `:500`, `:512`, `:526`, `:545`, `:647`; stale comment at `:490` still says "three times")
  - `src/Api/Recurring.hs:1-499`, `src/Api/Import.hs:1-463`, `src/Api/Reports.hs:1-415`, `src/Api/Accounts.hs:1-406`, `src/Api/Categories.hs:1-344`, `src/Api/Budget.hs:1-322`
- **Problem:**
  1. **Every `Api.*` module interleaves 5 distinct layers** in one file: Servant route types, `FromForm` DTOs, raw text/ID/date parsing, handler orchestration + error translation, and 200–500 lines of Lucid HTML templates. Modifying a single `<form>` attribute or fixing one validation rule forces reading and editing a 400–1,008-line file.
  2. **`Db.Transaction` (810 LOC)** combines internal row-mapping DTOs (`TransactionRow`, `LineRow`, `GroupedLineRow`), batched `Map` assembly, all `INSERT` operations, all `SELECT` queries, reconciliation, and the `withReplaceable` delete/update engine. Meanwhile, the exact 10-column `SELECT id, account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash FROM transactions ...` is copy-pasted 5 times (`:500`, `:512`, `:526`, `:545`, `:647`).
- **Concrete Target Architecture (Zero New Dependencies):**
  ```text
  src/
    Api/
      Error.hs                  -- single domainErrorText :: DomainError -> Text
      Form.hs                   -- shared bounded parsers + FromHttpApiData instances
      Transactions.hs           -- ~160 LOC: TransactionsApi + thin handlers only
      Recurring.hs              -- ~150 LOC: RecurringApi + thin PRG handlers only
      ...
      View/
        Common.hs               -- monthNav, kpiCard, archiveToggleButton, tableWrapper, Map-indexed lookup helpers
        Accounts.hs             -- Lucid partials for /accounts
        Budget.hs               -- Lucid partials for /budget
        Categories.hs           -- Lucid partials for /categories
        Import.hs               -- uploadForm, previewTable
        Recurring.hs            -- recurringContent, rulesTable, rule forms
        Reports.hs              -- SVG charts + breakdown tables
        Transactions.hs         -- transactionsContent, transactionsTable, transactionRow
        Transactions/Forms.hs   -- new/edit Inflow, Spending, Transfer forms + splitLineRow
    Db/
      Transaction.hs            -- thin facade re-exporting Query, Write, Edit
      Transaction/
        Row.hs                  -- TransactionRow, LineRow, assembleTransaction, rowsToTransactions
        Query.hs                -- getTransaction, listTransactions*, transferSiblingsOf
        Write.hs                -- insertInflow, insertSpending*, insertTransfer*, attachImportHash
        Edit.hs                 -- withReplaceable, reconcileAccount*, deleteTransaction, update*
  ```
- **Payoff:** `Api.Transactions` drops from **1,008 LOC → ~160 LOC**; `Db.Transaction` splits into four **~150–230 LOC** single-purpose modules. Combined with `F-02` and `F-14`, per-ticket context reads drop by >50% and merge/working-tree surface shrinks dramatically.

---

### `F-02` [HIGH — Readability / Control Flow / Token Burn] Deeply Nested Expression Trees ("Pyramids of Doom") & CPS Callbacks

- **Locations:**
  - `src/Api/Transactions.hs:217-236` (`withValidInflow`, 5 levels)
  - `src/Api/Transactions.hs:278-311` (`withValidSpending`, 7 levels) + `:330-348` (`editSpendingHandler`, +3 levels = **10 levels combined**)
  - `src/Api/Transactions.hs:374-393` (`withValidTransfer`, 6 levels)
  - `src/Api/Import.hs:187-210` (`handlePreview`, **7 levels** of nested `case`)
  - `src/Api/Budget.hs:121-136` (`assignHandler`, 5 levels)
  - `src/Api/Accounts.hs:173-197` (`reconcileAccountHandler`, 5 levels)
  - `src/Api/Categories.hs:121-136` (`createCategoryHandler`, 5 levels)
  - `src/Db/Transaction.hs:680-702` (`withReplaceable`, 5 levels)
  - `src/Domain/Recurring.hs:104-116` (`validateRecurringInputs`, 4 levels of nested `if`/`case`)
- **Failure Mechanics:** Every validation step uses manual `case ... of Nothing -> withError ...; Just x -> ...` combined with Continuation-Passing Style (`withValid* ... $ \accounts ... ->`), pushing business logic 40+ columns right and duplicating `withError conn csrf hx ...` at every branch.
- **Concrete Improvement (using existing `mtl` `ExceptT` — see Decision D-1):**
  ```haskell
  -- Before (Api/Transactions.hs:278-348 — 10 levels across CPS + handler):
  withValidSpending conn csrf hx form $ \accounts categories aid day payee lines' -> do
    existing <- Db.getTransaction conn txId'
    if maybe False (movesOntoArchivedAccount accounts aid) existing
      then withError conn csrf hx "..."
      else if maybe False (movesOntoArchivedCategory categories lines') existing
        then withError conn csrf hx "..."
        else do
          result <- Db.updateSpending conn txId' aid day payee lines'
          case result of ...

  -- After (flat, early-return ExceptT Text IO with shared hoistMaybe / hoistEither / ensure):
  validateSpending :: Connection -> NewSpendingForm -> ExceptT Text IO ValidatedSpending
  validateSpending conn form = do
    aid <- hoistMaybe "Unknown account." (parseAccountId (spendingAccountId form))
    day <- hoistMaybe "Invalid date." (parseIsoDate (spendingDate form))
    ensure (length (spendingLineCategoryIds form) == length (spendingLineAmounts form))
      "Mismatched category/amount fields."
    ensure (length (spendingLineCategoryIds form) <= 50)
      "Too many split lines (maximum 50)."
    rawLines <- hoistEither (parseSplitLines (zip (spendingLineCategoryIds form) (spendingLineAmounts form)))
    lines' <- hoistMaybe "A split needs at least one line." (NE.nonEmpty rawLines)
    payee <- withExceptT domainErrorText (ExceptT (pure (validatePayee (spendingPayee form))))
    accounts <- liftIO (Db.listAccounts conn)
    categories <- liftIO (Db.listCategories conn)
    ensure (any ((== aid) . accId) accounts) "Unknown account."
    ensure (all (\l -> any ((== tlCategory l) . catId) categories) (toList lines')) "Unknown category."
    pure (ValidatedSpending accounts categories aid day payee lines')

  editSpendingHandler :: Maybe Text -> Int64 -> NewSpendingForm -> AppM (Html ())
  editSpendingHandler hx rawId form =
    runTransactionMutation hx $ \conn -> do
      v <- validateSpending conn form
      existing <- liftIO (Db.getTransaction conn (TransactionId rawId))
      ensure (not (maybe False (movesOntoArchivedAccount (vsAccounts v) (vsAccountId v)) existing))
        "Cannot move a transaction onto an archived account."
      ensure (not (maybe False (movesOntoArchivedCategory (vsCategories v) (vsLines v)) existing))
        "Cannot categorize a transaction against a newly chosen archived category."
      withExceptT domainErrorText . ExceptT $
        Db.updateSpending conn (TransactionId rawId) (vsAccountId v) (vsDay v) (vsPayee v) (vsLines v)
  ```

---

### `F-03` [HIGH — Security / Correctness] Silent `Int` / `Int64` Modular Overflow in All `Data.Text.Read.decimal` Parsers (7+ Duplicated Sites)

- **Locations:**
  - `src/Api/Money.hs:73-76` (`parseInt64`)
  - `src/Domain/Import.hs:238-241` (`parseDecimalInt64`), `:257-260` (`parseDecimalInt`), and `:215-236` (`parseEuroCentsFlexible`, duplicating `Api.Money.parseSignedEuros`)
  - `src/Domain/Types.hs:165-167` (`parseYearMonth`)
  - `src/Api/Transactions.hs:987-990` (`parseInt64`) & `:999-1008` (`parseIsoDate`, duplicating `Domain.Import.parseIsoDashedDate`)
  - `src/Api/Recurring.hs:259-267` (`parseInt64Text`, `parseIntText`)
  - `src/Api/Import.hs:452-460` (`parseIntParam`, `parseInt64Text`)
  - `src/Api/Budget.hs:319-322` (`parseInt64`)
  - `src/Api/Categories.hs:341-344` (`parseCategoryGroupId`)
  - `src/Api/Reports.hs:106-108` (`parseRange`)
- **Failure Mechanics:** `Data.Text.Read.decimal` on bounded types (`Int`, `Int64`) **does not reject overflow** — it accumulates `a * 10 + d` modulo $2^{64}$ (`Integral a`)!
  - `"18446744073709551617.00"` ($2^{64} + 1$) parses `wholePart` via `TextRead.decimal :: Reader Int64` as **`1`**, passes `whole <= 100000000000` (`Api/Money.hs:71`), and silently becomes **`€1.00`**!
  - `GET /budget?month=18446744073709553642-05` wraps $2^{64} + 2026$ to **`2026`**, passing `AUDIT-01`'s `[1900, 2200]` guard.
  - `parseRange (Just "18446744073709551622")` wraps to `6`.
  - `parseAccountId "18446744073709551617"` silently targets `AccountId 1`.
- **Concrete Fix:** Parse into arbitrary-precision `Integer` after bounding digit length, then range-check before `fromIntegral` in one shared module (`Domain.Parse` or `Domain.Types`):
  ```haskell
  parseBoundedInteger :: Int -> Integer -> Integer -> Text -> Maybe Integer
  parseBoundedInteger maxDigits lo hi t
    | Text.null t || Text.length t > maxDigits = Nothing
    | otherwise = case TextRead.decimal t of
        Right (n, rest) | Text.null rest && n >= lo && n <= hi -> Just n
        _ -> Nothing

  parseStrictInt64 :: Text -> Maybe Int64
  parseStrictInt64 = fmap fromInteger . parseBoundedInteger 19 0 (toInteger (maxBound :: Int64))
  ```
  Also unify `Api.Money.parseSignedEuros` + `Domain.Import.parseEuroCentsFlexible` (e.g. `Domain.Money`) and `Api.Transactions.parseIsoDate` + `Domain.Import.parseIsoDashedDate` so `Domain/` is the single source of truth.

---

### `F-04` [HIGH — Correctness / Data Integrity] Silent Row Drop & `DomainError` Swallowing in `POST /import/commit`

- **Locations:**
  - `src/Api/Import.hs:311-312` (`actionSelect` placeholder), `:378` (`handleCommit`), `:397-434` (`resolveCommitRow`)
  - `src/Db/Import.hs:139, 159` (`commitOneRow`)
- **Failure Mechanics:**
  1. **Silent user-selection drop (`Api/Import.hs:378, 397-434`):** When a checked row fails validation (e.g., user forgets to pick a category on the disabled placeholder `option_ [value_ "", selected_ "", disabled_ ""]`, or an account/category was archived between preview and commit, or a payee exceeds 160 chars), `resolveCommitRow` returns `Nothing`. The list comprehension `[r | i <- [0 .. rowCount - 1], Just r <- [...]]` silently discards the row and still renders `"OK: N row(s) imported."` — even if 0 of 10 checked rows actually imported!
  2. **Silent DB error swallowing (`Db/Import.hs:139, 159`):** `isRight <$> insertSpendingInTx ...` and `isRight <$> insertTransferWithHashesInTx ...` discard `Left CategorizedTransactionRequiresOnBudgetAccount` / `Left TransferRequiresMatchingBudgetStatus` and return `False`, causing `commitImportBatch` (`:128`) to report those failed rows as `"already imported, skipped"`!
- **Concrete Fix:**
  - Distinguish unchecked rows (`Right Nothing`) from invalid checked rows (`Left (RowError idx msg)`), failing `POST /import/commit` with `400` and naming the offending row(s) before starting any transaction.
  - Propagate `Either DomainError Bool` inside `commitImportBatch` (using `ExceptT DomainError IO`, rolling back the entire batch on `Left`), never `isRight <$>`.

---

### `F-05` [HIGH — Security / Reliability] Uncaught `parseRequestBodyEx` Crash (`500`) in `Api.Import` + Double 10 MiB Multipart Parsing

- **Locations:**
  - `src/Api/Middleware.hs:242-269` (`checkFinalCsrf`)
  - `src/Api/Import.hs:189` (`handlePreview`) & `:370` (`handleCommit`)
- **Failure Mechanics:**
  1. **`500` DoS/crash vector:** `AUDIT-12` wrapped `parseRequestBodyEx` in `try @SomeException` inside `checkFinalCsrf`, **but only when `X-CSRF-Token` is absent**. Any HTMX/browser request (or curl test) that sends a valid `X-CSRF-Token` header short-circuits `checkFinalCsrf` at `Api/Middleware.hs:243-244` and enters `Api.Import.handlePreview:189` or `handleCommit:370`, where `parseRequestBodyEx` is **unwrapped**. A malformed multipart boundary, truncated body, or sending a file part to `/import/commit` (`setMaxRequestNumFiles 0`) throws an unhandled exception → **`500 Internal Server Error`**.
  2. **Double 10 MiB parse in RAM:** On non-JS multipart submissions without `X-CSRF-Token`, `checkFinalCsrf` parses the entire 10 MiB body with `lbsBackEnd`, throws away the parsed result, and `Api.Import` parses the exact same 10 MiB body a second time.
- **Concrete Fix:** Wrap `parseRequestBodyEx` safely (see **Decision D-3**) returning `400 Bad Request`, and eliminate double-parsing via `wai` `Vault` or `servant-multipart` (see **Decision D-5**).

---

### `F-06` [HIGH — Database Safety / Concurrency] SQLite Transaction Holes: Unprotected `COMMIT`, `withReplaceable` Commit-on-`Left`, `UnknownAccount` 500, and Remaining TOCTOU Races

- **Locations:**
  - `src/Db/Tx.hs:34-54` (`withImmediateTransaction`, `withReadSnapshot`)
  - `src/Db/Transaction.hs:680-702` (`withReplaceable`), `:448-451` (`requireAccount`)
  - `src/Db/Category.hs:84-97` (`insertCategory`)
  - `src/Api/Transactions.hs:241-427`, `src/Api/Accounts.hs:141-148`, `src/Api/Categories.hs:107-111, 127-130, 152-160`, `src/Api/Budget.hs:128-134`, `src/Api/Import.hs:190-209, 371-379`
- **Failure Mechanics:**
  1. **Unprotected `COMMIT` (`Db/Tx.hs:38, 53`):** `execute_ conn "COMMIT"` sits outside `onException ... ROLLBACK`. If `COMMIT` fails (I/O error, busy timeout on snapshot commit, etc.), `ROLLBACK` never runs and the `Connection` is returned to `resource-pool` with an active SQLite transaction still open — breaking subsequent callers that borrow that connection!
  2. **`withReplaceable` commits after `deleteRowsFor` on `Left` (`Db/Transaction.hs:699-701`):** `deleteRowsFor conn tx` executes, and *then* `replaceWith tx siblings conn` runs with type `IO (Either DomainError a)`. Because `withImmediateTransaction` only rolls back on exceptions (not `Either.Left`), any `Left` returned by `replaceWith` would **commit the `DELETE` and lose the transaction**! Today no `replaceWith` callback returns `Left`, making this a latent data-loss trap for the next developer.
  3. **Uncaught `UnknownAccount` `500` (`Db/Transaction.hs:448-451`):** `requireAccount` calls `throwIO (UnknownAccount aid)` instead of returning `Either DomainError Account`, turning a concurrent/crafted missing account ID into a `500` crash.
  4. **Remaining unlocked read-then-write TOCTOU gaps:**
     - `Db.Category.insertCategory` (`Db/Category.hs:88-96`) reads `getCategoryGroup` and writes `INSERT` **without** `withImmediateTransaction`.
     - `Api.Transactions` (`create*` / `edit*`) checks `isArchived` on `Db.listAccounts` / `Db.listCategories` **before** calling `Db.insert*` / `Db.update*` (different transactions!).
     - `Api.Accounts.archiveAccountHandler` (`141-148`), `Api.Categories.archiveCategoryGroupHandler` (`107-111`), `Api.Categories.archiveCategoryHandler` (`152-160`), and `Api.Budget.assignHandler` (`128-134`) each run precondition reads in one transaction and writes in a second.
     - `Api.Import.handlePreview` (`190-209`) reads `listAccounts`, `classifyDuplicates`, and `listCategories` without `withReadSnapshot`; `handleCommit` (`371-379`) validates active accounts/categories outside `commitImportBatch`.
- **Concrete Fix:**
  - Use `onException` around the entire `BEGIN ... action ... COMMIT` block in `Db.Tx` (plus `withImmediateTransactionE :: Connection -> ExceptT e IO a -> IO (Either e a)` that runs `ROLLBACK` on `Left`!).
  - Move `deleteRowsFor` inside `withImmediateTransactionE` in `withReplaceable` so any `Left` rolls back atomically.
  - Move archive/existence checks inside `Db.*` transactions (`insertInflow`, `insertSpending`, `archiveAccountIfClean`, `archiveCategoryIfZero`, `setAssignmentIfActive`, `commitImportBatch`).

---

### `F-07` [HIGH — Operational / Data Safety] CLI `--integrity-check` and `--backup` Mutate & Migrate the Database First

- **Locations:** `app/Main.hs:74-99`, `src/Db/Pool.hs:58-73`, `.github/workflows/ci.yml:67-68`
- **Failure Mechanics:** `runIntegrityCheck`, `runManualBackup`, and `runBackupTo` all call `Db.Pool.createPool (configDbPath config)`. `createPool` unconditionally:
  1. Creates missing parent directories and an empty SQLite file if `BUCKTRACKER_DB_PATH` has a typo (so `--integrity-check` reports `"OK"` on a typo'd path!).
  2. Executes `PRAGMA journal_mode = WAL`, `CREATE TABLE schema_migrations`, and **runs pending migrations** (plus creates `pre-migration-*` backups) *before* `--backup` or `--integrity-check` runs.
  3. Checkpoints and truncates WAL on exit, altering a potentially damaged database the operator wanted to inspect or back up untouched.
- **Concrete Fix:** Add `Db.Pool.openExistingForMaintenance :: FilePath -> (Connection -> IO a) -> IO (Either FilePath a)` (checks `doesFileExist`, sets `PRAGMA busy_timeout = 5000`, skips WAL conversion and `runMigrations`, and sets `PRAGMA query_only = ON` for `--integrity-check`).

---

## 2. Medium Severity / Medium Impact (`F-08`–`F-13`)

### `F-08` [MEDIUM — Type Safety & Domain Modeling] Illegal States & Primitive Obsession (Beyond `AUDIT-16`–`19`)

*(Note: Raw constructor/selector leaks on `Account`, `Category`, `CategoryGroup`, `YearMonth`, `Transaction`, and `RecurringRule` are already tracked in `AUDIT-16`–`19`. The items below are net-new.)*

1. **Illegal `RecurringRule` cadence/anchor combinations (`src/Domain/Recurring.hs:83-85, 112-116, 179-184, 197-205`; `src/Api/Recurring.hs:478-482`):** `rrCadence :: RecurringCadence` and `rrAnchorMonth :: Maybe Int` allow invalid states (`(CadenceMonthly, Just 5)` or `(CadenceAnnual, Nothing)`), forcing `fromMaybe 1` fallbacks in `monthlyAccrualForMonth` (`:199-200`) and `maybe "?"` in `Api.Recurring.cadenceText` (`:482`).
   - **Fix:** Replace both fields with one sum type:
     ```haskell
     data RecurringSchedule
       = Monthly
       | Quarterly MonthOfYear
       | Annual MonthOfYear
     ```
     paired with `DayOfMonth` (`1..31`), `PositiveCents` (`> 0`), and `NonEmptyName` (`1..80`, no control chars). This eliminates `InvalidAnchorMonth`, `InvalidExpectedDay`, and `RecurringAmountMustBePositive` inside `RecurringRule` by construction.
2. **Unvalidated `Iban` as `Maybe Text` (`src/Domain/Account.hs:45, 74-77`; `src/Db/Account.hs:69-70`):** `setAccountIban` accepts raw `Maybe Text` relying on callers calling `normalizeIban`. Wrapping in `newtype Iban = Iban Text` (smart constructor `mkIban :: Text -> Maybe Iban`) guarantees normalized IBANs at the type level.
3. **`dayToYearMonth` bypasses `[1900, 2200]` (`src/Domain/Types.hs:127-130`):** Unlike `mkYearMonth`, `dayToYearMonth` constructs `YearMonth (fromIntegral y) m` directly, so a `Day` outside `[1900, 2200]` (e.g. from SQLite or tests) silently bypasses `AUDIT-01`'s bound. Clamp or return `Either DomainError YearMonth` / validate at `Db.Field` `Day` decode boundary.
4. **Silent `"CRDT"` default on invalid `<CdtDbtInd>` (`src/Domain/Import/Camt053.hs:129, 160, 218`):** `if ind == "DBIT" then negateCents amt else amt` treats any unexpected tag (e.g. `"REVERSAL"` or `"CRDT "` with trailing whitespace) as a positive credit! Parse `parseCreditDebit :: Text -> Either ImportParseError CreditDebit` (`"CRDT"` / `"DBIT"` only).
5. **ISO 20022 `camt.053` `<NtryDtls>` truncation & unnormalized counterparty IBAN (`src/Domain/Import/Camt053.hs:205, 267-272, 299`):**
   - `txDtlsListOf` (`:205`) uses `childNamed "NtryDtls"` (`listToMaybe`), silently dropping the 2nd..Nth `<NtryDtls>` block in `camt.053` batch entries (`0..*` multiplicity). Use `concatMap (childrenNamed "TxDtls") (childrenNamed "NtryDtls" ntry)`.
   - `rowFrom` (`:299`) sets `irCounterpartyIban` directly from `rrCounterpartyIban` without calling `normalizeIban` (unlike `AbnTab.hs:117`).
   - `finalize` (`:267-272`) checks `isPrimary` and then calls `fromMaybe "" (rrAcctSvcrRef r)` — replace with `partitionEithers` into `(PrimaryRow, FallbackRow)`.
6. **Partial `Map.!` & Boolean blindness (`src/Domain/Report.hs:97, 100, 273, 277`):**
   - `allocateBasisPoints` uses partial `shares Map.! idx` (`:97, 100`), violating `CLAUDE.md`'s total-functions rule. Zip or use `Map.lookup` / `IntMap`.
   - `buildCashFlowSeries :: Bool -> ...` (`:273`) uses a raw `Bool` and hardcoded `"Opening Balance"` (`:277`). Use `data OpeningBalancePolicy = IncludeOpeningBalances | ExcludeOpeningBalances` (and consider `is_opening_balance` flag in Track F or document clearly).
7. **Positional 8-tuple & 10-arg parameter lists (`src/Api/Recurring.hs:234`, `src/Db/Recurring.hs:82-132`):** Replace the 8-tuple `(Text, Text, CategoryId, Cents, RecurringCadence, Int, Maybe Int, Bool)` and 9–10-argument `insertRecurringRule` / `updateRecurringRule` with a `RecurringRuleDraft` record.
8. **`Capture "id" Int64` & manual query parsing (`Api/{Accounts,Categories,Transactions,Recurring}.hs`):** Every route captures raw `Int64` and wraps in `AccountId rawId` / `TransactionId rawId` / `CategoryId rawId` / `RecurringRuleId rawId` inside handlers. Adding `FromHttpApiData` (using `http-api-data`, already in `package.yaml`) on `*Id`, `YearMonth`, and `FundMode` moves malformed-URL rejection into Servant (`400`) automatically.

---

### `F-09` [MEDIUM — Performance & Query Efficiency] Asymptotic Full-Ledger Rescans & Unscoped `transaction_lines` Loads

- **Locations:**
  - `src/Domain/Budget.hs:225-245` (`rolloverMonths`)
  - `src/Domain/Report.hs:127-148` (`buildNetWorthSeries`) & `src/Api/Reports.hs:292-295` (`accountSnapshotTable`)
  - `src/Db/Transaction.hs:204-231` (`rowsToTransactions`, `fetchLinesGrouped`)
  - `src/Db/Recurring.hs:137-140` (`isActiveCategory`)
  - `src/Api/Transactions.hs:832-839` (`transactionRow` inline edit forms)
- **Details:**
  1. **`rolloverMonths` ($O(M \cdot C \cdot (A + T \cdot |accounts|))$):** For every month ($M$) and every category ($C$), `buildCategoryMonth` scans all assignments ($A$) and all transactions ($T$), calling `any` over `accounts` per transaction. Pre-indexing `Map (YearMonth, CategoryId) Cents` and `Set AccountId` makes `rolloverMonths` linear $O(A + T + M \cdot C)$.
  2. **`buildNetWorthSeries` & `accountSnapshotTable`:** Re-filters all `txs` from scratch for each month (`$O(M \cdot T \cdot |accounts|)$`), and `accountSnapshotTable` (`Api/Reports.hs:292-295`) duplicates that computation inside the HTML view! Running a single `Map.scanl` over month-bucketed deltas reduces both to $O(T + M \cdot |accounts|)$ and keeps math out of `Api.Reports`.
  3. **`fetchLinesGrouped` (`Db/Transaction.hs:225-231`):** Loads the **entire** `transaction_lines` table on every `listTransactionsInMonth` or `listTransactionsForAccount` call, and merges via `Map.insertWith (\new old -> old <> new)` (`NonEmpty` `<>` appends at the tail, $O(k^2)$ per split). Scope the `SELECT` with `WHERE transaction_id IN (...)` or `JOIN transactions` matching the parent query's filter, and prepend (`:` / `NE.cons`) + reverse once.
  4. **`isActiveCategory` (`Db/Recurring.hs:137-140`):** Loads all rows of `categories` to check 1 `CategoryId` instead of `SELECT archived_at FROM categories WHERE id = ?`.
  5. **Eager edit forms per row (`Api/Transactions.hs:832-839`):** Every unlocked row in the register renders a complete hidden `editSpendingForm` containing every `<option>` in `accounts` and `categories`. With 200 transactions and 50 categories, a single `/transactions` response emits >10,000 DOM `<option>` nodes. Deferring edit-row HTML to `GET /transactions/:id/edit-form` via HTMX (`hx-get`, `hx-trigger="toggle once"`) would shrink register payload size by ~10× (with `<a href>` fallback if non-JS is required).

---

### `F-10` [MEDIUM — UX / Data Safety] `Api.Recurring.editRuleForm` Drops Archived Target Categories + Fragmented Error Mapping & Status Codes

- **Locations:**
  - `src/Api/Recurring.hs:426` (`editRuleForm`)
  - `src/Api/Accounts.hs:124-125`, `src/Api/Categories.hs:91-92, 132-134`, `src/Api/Recurring.hs:269-278`
  - `src/Api/Transactions.hs` / `Api/Accounts.hs` / `Api/Budget.hs` / `Api/Categories.hs` vs `src/Api/Recurring.hs:169, 173, 184, 188, 189`
- **Details:**
  1. **Archived category silent reassignment (`Api/Recurring.hs:426`):** `editRuleForm` uses `activeCategories categories`, omitting the rule's own target category if it was archived after rule creation. Opening and saving the edit form silently reassigns the rule to the first active category in the `<select>`. Contrast `Api.Transactions.categoryChoices` (`Api/Transactions.hs:580`), which preserves the current archived category as a labelled `(archived)` option.
  2. **Fragmented `DomainError` messages:** `Api.Accounts.createAccountHandler` (`124-125`) and `Api.Categories` (`91-92, 132-134`) only match `EmptyName` and collapse `NameTooLong` / `InvalidCharacters` into `"Could not create ..."`, while `Api.Recurring` has a separate local `domainErrorText` (`269-278`). Centralize `domainErrorText :: DomainError -> Text` in `Api.Error`.
  3. **HTTP status inconsistency on errors:** `Api.Recurring` returns `400` / `404` on invalid mutations, whereas HTMX endpoints (`Api.Accounts`, `Api.Budget`, `Api.Categories`, `Api.Transactions`, `Api.Import`) return `200 OK` with an `errorBanner` (and note `htmx.min.js` defaults `responseHandling` to ignore `4xx` swaps unless configured via `htmx-config` or `HX-Reswap`). Decide explicitly whether HTMX endpoints keep `200` + `errorBanner` or opt into `422` swaps uniformly via `<meta name="htmx-config">`.

---

### `F-11` [MEDIUM — Security & Hardening] Async Exception Swallowing, Warp Exception Policy, Cookie Parser, Backup Collision, and Schema `CHECK` Gaps

- **Locations:**
  - `src/Api/Middleware.hs:265`, `src/Db/Pool.hs:116`, `src/Db/Backup.hs:225` (`try @SomeException`)
  - `app/Main.hs:68` (`runSettings` without `setOnExceptionResponse`)
  - `src/Api/Middleware.hs:331-334` (`parseCookies`), `:339-342` (`constTimeEq`)
  - `src/Db/Backup.hs:76, 179-180` (`uniqueBackupPath` / `tmpPath`)
  - `migrations/0001_initial.sql:13, 15-89`, `migrations/0004_recurring_rules.sql:10`
- **Details:**
  1. **Async exception swallowing:** `try @SomeException` catches `SomeAsyncException` (`ThreadKilled`, `UserInterrupt`, Warp timeouts). See **Decision D-3**.
  2. **Error leakage via Warp / Servant defaults:** `app/Main.hs:68` does not set `setOnExceptionResponse` on Warp `defaultSettings` (Warp's default prints `"Something went wrong"` in newer versions, but explicit `setOnExceptionResponse` guarantees no exception text ever leaks), and Servant's default `FromForm` `400` responses expose raw Haskell field names (`"Error parsing form: could not find key spendingAccountId"`).
  3. **Hand-rolled cookie parser & boxed `constTimeEq` (`Api/Middleware.hs:331-342`):** `parseCookies` (`split ';'`, `break (== '=')`) does not trim spaces around `=` or strip RFC 6265 quotes (`cookie` package is already in LTS 24.68 as a transitive dep). `constTimeEq` allocates `[Word8]` via `BS.zipWith` rather than strict `BS.foldl'` or `crypton` / `memory` `constEq`.
  4. **Concurrent backup filename/tmp race (`Db/Backup.hs:76, 179-180`):** Two concurrent `POST /accounts/backup` requests in the same second both pick `bucktracker-...-00.db` in `uniqueBackupPath` and race on the same `...00.db.tmp` file.
  5. **SQLite migration hardening:**
     - `PRAGMA foreign_keys = ON` inside `0001_initial.sql:13` and `0004_recurring_rules.sql:10` is silently ignored by SQLite because `applyMigration` runs inside `BEGIN IMMEDIATE` (runtime `Db.Pool.openConfigured` enables it, so `PRAGMA foreign_keys` is enforced at runtime, just not by the SQL files themselves).
     - `0001_initial.sql` lacks `CHECK (length(trim(name)) > 0)` on `accounts`, `category_groups`, `categories` (which `0004_recurring_rules.sql` added), lacks `CHECK (year BETWEEN 1900 AND 2200)` on `assignments`, and lacks `CHECK (account_id != counterpart_account_id)` on `transactions` transfers. (Addable via a future migration if desired.)

---

### `F-12` [MEDIUM — Architecture / Effect Plumbing] Manual `Connection`/`CsrfToken`/`HX-Request` Threading & `Api.Import` Bypassing `AppM`

- **Locations:** `src/Api/Monad.hs:51-92`, `src/Api/Import.hs:94-112`, all `Api.*` handlers
- **Failure Mechanics:**
  - Every `Api.*` handler extracts `csrf <- askCsrfToken`, calls `withConn $ \conn -> ...`, and manually threads `(conn, csrf, hx)` through 4–8 helper functions (`withError conn csrf hx`, `renderFragment conn csrf hx`), even though `AppM` is already `ReaderT AppEnv Handler`.
  - `Api.Import` uses `"import" :> Raw` (`94-112`), bypassing `AppM` and re-implementing `Pool.withConnection`, `isHxRequest`, `htmlResponse`, and `wrapPage`.
- **Options:** See **Decision D-2** (structured `ReaderT`/`mtl` vs `effectful`/`bluefin`) and **Decision D-5** (`wai` `Vault` vs `servant-multipart`).

---

### `F-13` [MEDIUM — Test Suite Gaps & Brittle Fixtures] Brittle Migration/Temp-Dir Tests & Missing Property/Concurrency/XSS Coverage

- **Locations:**
  - `test/Db/PoolSpec.hs:74, 102, 117`
  - `test/Api/Setup.hs:84-90, 136, 141`
  - `test/Domain/ImportSpec.hs:1-220`, `test/Domain/Gen.hs:1-316`
- **Details:**
  1. **Already-broken brittle assertion in `test/Db/PoolSpec.hs:117`:** `length rows shouldBe 3` hardcodes 3 migrations (`0001`, `0002`, `0003`); adding Track E's `0004_recurring_rules.sql` immediately invalidates that magic number (`4`), and `Db/PoolSpec.hs:74, 102` writes directly to shared `tmpDir </> "backups"` rather than an isolated per-test temp directory (`temporary` package).
  2. **Unsafe test setup (`test/Api/Setup.hs:84-90, 136, 141`):** `acquireDir` deletes a file from `openTempFile` and calls `createDirectory` (classic temp-path TOCTOU race), and `bodyContains` uses `TLE.decodeUtf8` (which throws on invalid UTF-8) instead of `decodeUtf8With lenientDecode`.
  3. **Missing property-based tests:**
     - `Domain.ImportSpec` has **zero** QuickCheck properties: no `decodeBytesTotal` full-256-byte totality test, no `.TAB` synthetic round-trip + window-invariance property (random subset `[k..n]` of generated rows produces identical `ImportHash`), no `parseEuroCentsFlexible` vs `parseSignedEuros` equivalence property, and no `parseCamt053` crash-freedom/total-error property on malformed inputs.
     - `Domain.Gen` never generates archived accounts/categories, non-consecutive months with gaps in `genMultiMonthWorld`, or `> 19`-digit overflow inputs for `Api.Money` / `Domain.Types`.
  4. **Missing integration & security tests:**
     - **Zero concurrency tests:** No multi-threaded test (`async`) hammering `withImmediateTransaction`, `reconcileAccountIfMatches`, `updateSpending`, and `commitImportBatch` concurrently against a file-backed WAL DB.
     - **Missing `Api.Import` negative tests:** Sending malformed multipart *with* `X-CSRF-Token` (currently hits `F-05`'s `500`), submitting an unchecked vs checked-blank-category row (`F-04`), and `> maxCommitRows` boundary.
     - **Missing XSS/escaping assertions:** No test verifying user-controlled strings containing `<script>alert(1)</script>`, `"`, `'`, `&` in payees, account names, category names, and `data-payee` attributes render escaped in Lucid output.
- **Options:** See **Decision D-6**.

---

## 3. Low Severity / Polish (`F-14`–`F-16`)

### `F-14` [LOW — Duplication] Repeated View Helpers & Ledger-Rollover Boilerplate

- **`monthNav` copied 4 times:** `Api/Budget.hs:182-189`, `Api/Transactions.hs:544-553`, `Api/Reports.hs:152-170`, `Api/Recurring.hs:306-311`. Extract `monthNav :: Text -> YearMonth -> Html ()` into `Api.View.Common`.
- **`kpiCard` copied 2 times:** `Api/Reports.hs:191-194` and `Api/Recurring.hs:320-323`.
- **`archive*ToggleButton` copied 4 times:** `Api/Accounts.hs:335-354`, `Api/Categories.hs:256-275`, `Api/Categories.hs:309-328`, `Api/Recurring.hs:436-443`.
- **Linear $O(N)$ `*NameFor` lookups copied 5 times:** `Api/Transactions.hs:955-963`, `Api/Categories.hs:302-305`, `Api/Budget.hs:306-309`, `Api/Reports.hs:405-409`, `Api/Recurring.hs:492-493`. Replace with `Map`-backed lookup helpers in `Api.View.Common` / `Domain`.
- **Budget rollover loading duplicated 3 times:** `Api/Budget.hs:151-159`, `Api/Categories.hs:184-190`, `Api/Recurring.hs:135-143` all repeat the 5-table `Db.list*` + `monthsThrough` + `rolloverMonths` pipeline. Extract `Db.Budget.loadBudgetHistory :: Connection -> YearMonth -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction])` (inside one `withReadSnapshot`).

### `F-15` [LOW — Edge Hardening] Minor Boundary & CLI Gaps

- **`ratioBasisPoints` `fromInteger` overflow (`src/Domain/Report.hs:72`):** If `centsValue numerator * 10000 / centsValue denominator` exceeds `maxBound :: Int64` (e.g. `numerator = 10^17`, `denominator = 1`), `fromInteger` wraps silently. Saturate or document precondition.
- **`Cents` `Int64` saturation awareness (`src/Domain/Types.hs:68, 83, 87`):** `negateCents (cents minBound) == cents minBound`, and `scaleCents` / `<>` do not guard overflow. Worth noting before Track F implements 20-year compound growth (`(1 + r)^20`)!
- **`?funded=` banner spoofing (`src/Api/Recurring.hs:298-302`):** `?funded=-5` renders `"All recurring categories already funded..."` and `?funded=9999` renders `"Funded 9999 categories..."`. Guard `n >= 0` or ignore invalid query values.
- **`isSelfOverwrite` side effect (`src/Db/Backup.hs:107-108`):** Calls `createDirectoryIfMissing True (takeDirectory destPath)` *before* checking whether `destPath` matches `sourceDbPath`. Check existence/canonicalize safely or only create parent dir once non-self is confirmed.
- **Manual CLI `getArgs` (`app/Main.hs:27-36`):** Works cleanly for 4 flags today; if Track F or future ops add subcommands/flags (e.g. `--port`, `--verify-backup`), `optparse-applicative` (LTS 24.68) would provide proper help/validation.

### `F-16` [LOW — Storage Layer Evaluation] `sqlite-simple` vs Type-Safe SQL Libraries

Evaluated `beam-sqlite`, `selda`, and `rel8` against `sqlite-simple`:
- **`rel8`:** PostgreSQL-only (incompatible with SQLite).
- **`selda` / `beam-sqlite`:** Eliminate column-order mismatches (such as `TransactionRow`'s 10-field positional `FromRow` and `Db.Recurring`'s 10-field positional `FromRow`), **but** introduce heavy GHC generic/type-family compile times, complicate SQLite-specific pragmas (`BEGIN IMMEDIATE`, `ON CONFLICT ... DO UPDATE`, partial unique index `WHERE import_hash IS NOT NULL`), and conflict with `CLAUDE.md`'s explicit SQLite architecture (`sqlite-simple` + numbered `.sql` migrations).
- See **Decision D-7** below.

---

## 4. Ecosystem & Dependency Decision Matrix (Open for Product Owner Approval)

Per [`GEMINI.md`](../../GEMINI.md), **no Hackage dependencies are locked in without Justin's approval**. For each decision area (`D-1`–`D-7`), 2–3 concrete options are presented alongside a zero-dependency baseline. All non-baseline packages listed were verified available in **Stackage `lts-24`** (GHC 9.10).

---

### `D-1`: Validation & Flattening Nested Control Flow (`F-02`, `F-04`)

| Option | Package(s) | Compile Time | Ergonomics | Type-Safety Payoff | `lts-24` Status |
|---|---|---|---|---|---|
| **A (Baseline — Recommended)** | `mtl` (`ExceptT`, `MaybeT`) + `base` (`Either`) | **Zero impact** (already in `package.yaml`) | Clean `do`-notation early return via small `hoistMaybe` / `ensure` helpers; flattens 10-level trees to 1 level | Enforces fail-fast typed errors cleanly on single/sequential handler checks | Already installed |
| **B** | `validation-selective` (`0.2.x`) | Minimal (+1 small pure package) | `Validation (NonEmpty err) a` accumulates all form field errors simultaneously (`Applicative` + `Selective`) | Shows **all** broken fields on a form at once instead of stopping at the first error | Available in `lts-24` |
| **C** | `these` + `either` | Low | Adds `These` (success + warnings, e.g. import skipped-row warnings) and combinators | Useful if `/import/commit` wants partial success + warnings, though `ExceptT` + explicit result types already cover it | Available in `lts-24` |

> **Architect Note:** **Option A** solves `F-02` immediately with zero new dependencies. **Option B (`validation-selective`)** is a strong optional follow-on if you want forms (`Api.Transactions`, `Api.Recurring`) to report *every* invalid input in one banner rather than one error at a time.

---

### `D-2`: Effect & Dependency Plumbing (`F-06`, `F-12`)

| Option | Package(s) | Compile Time | Ergonomics | Type-Safety Payoff | `lts-24` Status |
|---|---|---|---|---|---|
| **A (Baseline — Recommended)** | `mtl` (`ReaderT AppEnv`, `ExceptT`) + distinct `ReadTx` / `WriteTx` newtypes | **Zero impact** (already in `package.yaml`) | Small `AppError` + `runReadTx` / `runWriteTx` helpers eliminate manual `(conn, csrf, hx)` passing | **Compile-time separation of read snapshots vs `BEGIN IMMEDIATE` write transactions** (prevents calling `insert*` inside `withReadSnapshot`) | Already installed |
| **B** | `effectful` (`2.6.x` / `2.7.x`) | Moderate (new effect stack + Servant `hoistServer` wiring) | `Eff '[DbRead, DbWrite, Clock, Error AppError, Reader AppConfig, IOE] a` — very readable handlers | Strong capability boundaries; makes pure-ish unit testing of handlers without `AppEnv` easy | Available in `lts-24` |
| **C** | `bluefin` (`0.0.17.x`) | Moderate | Value-level capabilities (`DbHandle e -> ...`); zero orphan/typeclass boilerplate | Highest safety for scoped resources (transaction handles cannot escape their `withTx` scope) | Available in `lts-24` |

> **Architect Note:** For a ~7,500-LOC codebase, **Option A** delivers 80% of the safety (`ReadTx`/`WriteTx` separation + removing `(conn, csrf, hx)` plumbing) with zero framework churn or compile-time hit. Choose **B (`effectful`)** only if you want full mockable capability effects before Track F grows.

---

### `D-3`: Safe Synchronous Exception Handling (`F-05`, `F-11`)

| Option | Package(s) | Compile Time | Ergonomics | Type-Safety Payoff | `lts-24` Status |
|---|---|---|---|---|---|
| **A (Baseline)** | `base` (`Control.Exception`) local `trySync` helper (8 lines) | **Zero impact** | `trySync :: IO a -> IO (Either SomeException a)` re-throws `SomeAsyncException` explicitly | Eliminates async-exception swallowing at all 3 `try @SomeException` sites | Already installed |
| **B (Recommended)** | `safe-exceptions` (`0.1.7.x`) | Negligible (tiny, ubiquitous package) | Drop-in `tryAny`, `catchAny`, `bracket`, `finally` | Battle-tested async-exception safety; impossible to accidentally write an unsafe `try @SomeException` helper | Available in `lts-24` |
| **C** | `unliftio` | Low–Moderate (pulls `unliftio-core`, `async`, `stm`, etc.) | Works directly inside `ReaderT AppEnv` without `liftIO` boilerplate | Ergonomic if staying on `ReaderT` heavily (`Option A` of D-2) | Available in `lts-24` |

---

### `D-4`: Refined Domain Value Wrappers (`F-08`)

| Option | Package(s) | Compile Time | Ergonomics | Type-Safety Payoff | `lts-24` Status |
|---|---|---|---|---|---|
| **A (Baseline — Recommended)** | Smart-constructor `newtype`s + read-only `HasField` + `OverloadedRecordDot` (`AUDIT-16`) | **Zero extra** (0 deps, 0 TH) | `PositiveCents`, `DayOfMonth`, `MonthOfYear`, `Iban`, `NonEmptyName`, `RecurringSchedule` | Full domain-specific error constructors (`InvalidExpectedDay`, `EmptyName`) with zero TH/Lift boilerplate | Built into GHC 9.10 |
| **B** | `refined` (`0.8.x`) | Moderate (TemplateHaskell / `TypeLits` error messages) | `Refined (FromTo 1 31) Int`, `Refined Positive Int64` | Concise predicate types, but error messages are generic `RefineException`s that still need mapping back to `DomainError` | Available in `lts-24` |

---

### `D-5`: Multipart Uploads & Cookie Parsing (`F-05`, `F-11`, `F-12`)

| Option | Package(s) | Compile Time | Ergonomics | Type-Safety Payoff | `lts-24` Status |
|---|---|---|---|---|---|
| **A (Recommended)** | `wai` (`Data.Vault.Lazy`, already transitive via `wai`) + `cookie` (`0.5.x`) | Negligible (likely already in build plan) | Middleware parses multipart **once** and stores `(params, files)` in `Request`'s `vault`; `cookie` replaces `parseCookies` | Eliminates double 10 MiB parsing, keeps custom `maxBodyBytesForPath` + `replayBody` CSRF intact | Available in `lts-24` |
| **B** | `servant-multipart` (`0.12.x`) + `cookie` (`0.5.x`) | Low–Moderate | Replaces `"import" :> Raw` with typed Servant `MultipartForm Mem PreviewForm` routes in `AppM` | Full Servant routing + `AppM` unification for `Api.Import`, though requires careful interaction with `checkFinalCsrf` body streaming | Available in `lts-24` |
| **C (Zero-Dep Baseline)** | Keep `wai-extra` only + wrap `Api.Import` `parseRequestBodyEx` in `trySync` | **Zero impact** | Minimal diff | Fixes the `500` crash (`F-05`), but keeps double 10 MiB parsing, `"import" :> Raw`, and hand-rolled `parseCookies` | Already installed |

---

### `D-6`: Property-Based Testing & Concurrency/Temp-Dir Harness (`F-13`)

| Option | Package(s) | Compile Time | Ergonomics | Type-Safety / Test Payoff | `lts-24` Status |
|---|---|---|---|---|---|
| **A (Recommended)** | Keep `QuickCheck` + add test-only `async` (`2.2.x`) & `temporary` (`1.3`) | Low (test target only) | Keeps existing `Domain.Gen` investment; `withSystemTempDirectory` fixes `PoolSpec`/`Api.Setup`; `concurrently_` tests SQLite WAL races | Closes all concurrency & brittle-path gaps without rewriting 316 lines of `Domain.Gen` | Available in `lts-24` |
| **B** | Add `hedgehog` (`1.5`) + `hspec-hedgehog` + `async` + `temporary` | Moderate (test target only) | Integrated shrinking & `Gen` monad for new Track C/F parser & forecasting properties | Best shrinking diagnostics on complex import/forecast generators; can coexist with `QuickCheck` | Available in `lts-24` |
| **C (Zero-Dep Baseline)** | Keep `QuickCheck` only | **Zero impact** | Hand-roll temp dir + `Control.Concurrent.forkIO` / `MVar` helpers in `test/` | Works, but reinvents `withSystemTempDirectory` and `concurrently` exception propagation | Already installed |

---

### `D-7`: SQL Access Layer (`F-01`, `F-06`, `F-16`)

| Option | Package(s) | Compile Time | Ergonomics | Type-Safety Payoff | `lts-24` Status |
|---|---|---|---|---|---|
| **A (Baseline — Recommended)** | Keep `sqlite-simple` + split `Db.Transaction` (`F-01`) + `withImmediateTransactionE` (`F-06`) | **Zero impact** | Preserves explicit SQL, SQLite `ON CONFLICT`, partial unique indexes, and `CLAUDE.md` rules | Fixes `withReplaceable` rollback, `UnknownAccount` `500`, and `SELECT` duplication without ORM friction | Already installed |
| **B** | `beam-sqlite` + `beam-core` | Heavy (GHC `Generic` type-level tables) | Typed Haskell queries | Compile-time column/type checking, but awkward for partial indexes, `BEGIN IMMEDIATE`, and `PRAGMA`s | Available in `lts-24` |
| **C** | `selda` + `selda-sqlite` | Moderate–Heavy | Clean monadic query DSL | Typed schemas, but requires snapshot verification / `extra-deps` and diverges from `CLAUDE.md` | Check `lts-24.68` manifest |

*(Note: `rel8` is PostgreSQL-only and excluded.)*

---

### Product Owner Decision Checklist (Approved 2026-11-30)

> **Approved by Justin (2026-11-30):** All findings (`F-01`–`F-16`) and options **`D-1A`, `D-2A`, `D-3B`, `D-4A`, `D-5A`, `D-6A`, `D-7A`** are locked into [`GEMINI.md`](../../GEMINI.md) and converted into the turnkey implementation queue [`2026-11-30-hardening-and-decomposition-queue.md`](2026-11-30-hardening-and-decomposition-queue.md) (`AUDIT-20`–`AUDIT-33`, queued after Track E and `AUDIT-16`–`19`).

- [x] **D-1 (Validation / Flattening):** `A (mtl ExceptT — 0 deps)` *(Approved)*
- [x] **D-2 (Effects / Tx Safety):** `A (ReaderT + ReadTx/WriteTx — 0 deps)` *(Approved)*
- [x] **D-3 (Sync Exceptions):** `B (safe-exceptions)` *(Approved)*
- [x] **D-4 (Refined Wrappers):** `A (newtypes + read-only HasField + OverloadedRecordDot — 0 deps, 0 TH)` *(Approved)*
- [x] **D-5 (Multipart & Cookies):** `A (Vault + cookie)` *(Approved)*
- [x] **D-6 (Test Harness):** `A (QuickCheck + async + temporary)` *(Approved)*
- [x] **D-7 (SQL Layer):** `A (keep sqlite-simple + split + ExceptT — 0 deps)` *(Approved)*

---

## 5. Suggested Execution Order (Post-Approval)

1. **Wave 1 — Correctness, Security & Operational Safety (before Track F):**
   - `F-03` (bounded `Integer` parsing; unify `parseEuroCentsFlexible`/`parseSignedEuros` and `parseIsoDate`/`parseIsoDashedDate`)
   - `F-04` (strict `POST /import/commit` row validation & `DomainError` propagation)
   - `F-05` (`parseRequestBodyEx` crash fix + `D-5` multipart/cookie choice)
   - `F-06` (`Db.Tx` `COMMIT` rollback protection, `withReplaceable` `ExceptT` rollback, `UnknownAccount` as `DomainError`, transactional archive/existence guards)
   - `F-07` (`openExistingForMaintenance` for CLI `--backup` and `--integrity-check`)
2. **Wave 2 — Token-Burn & Maintainability Refactor (paired with `AUDIT-16`–`19` right after Track E lands):**
   - `F-01` + `F-14` (split `Db.Transaction` and extract `Api.View.*` + `Api.View.Common` + `Api.Error` + `Api.Form`)
   - `F-02` (flatten nested `case`/`if`/CPS pyramids with `ExceptT` / `D-1`)
   - `F-10` (preserve archived target category in `Api.Recurring.editRuleForm`; unify error messages & status codes)
3. **Wave 3 — Type-Safety, Performance & Test Hardening:**
   - `F-08` (`RecurringSchedule` sum type, `Iban` newtype, `CreditDebit`, multi-`NtryDtls` fix, total `allocateBasisPoints`, `FromHttpApiData`)
   - `F-09` ($O(T)$ `rolloverMonths` / `buildNetWorthSeries`, scoped `fetchLinesGrouped`, single-row `isActiveCategory`, lazy edit-form option)
   - `F-11` & `F-13` (async-safe exceptions `D-3`, backup collision fix, `Db.PoolSpec` fix, property/concurrency/XSS tests `D-6`)

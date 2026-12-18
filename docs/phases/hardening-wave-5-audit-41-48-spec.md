# Engineering Specification — Hardening Wave 5: Post-Track-9 Architectural Hardening & Compile-Time Invariant Consolidation (`AUDIT-41`–`AUDIT-48`)

- **Date:** 2026-12-15
- **Author:** Architect, for Justin (Product Owner) & Claude (Developer)
- **Parent Audit:** [`../audits/post-track-9-architectural-review.md`](../audits/post-track-9-architectural-review.md)
- **Governance:** [`GEMINI.md`](../../GEMINI.md) & [`CLAUDE.md`](../../CLAUDE.md) (Spec-first Red-Green proof + post-implementation mutation spot-check mandatory on every ticket; QuickCheck lawfulness tests mandatory on every non-derived lawful typeclass instance; Architect syncs `.hlint.yaml`, `CLAUDE.md`, `ARCHITECTURE.md`, `DECISIONS.md`, and `CHANGELOG.md` at each merge gate).
- **Feature Freeze Rule:** **Zero new user-facing features.** Every ticket strictly eliminates active bugs, runtime crash vectors, behavioral drift across surfaces, algorithmic regressions, or illegal representable states ahead of Track 10 (`Store.Ledger.LedgerStore`).

---

## 1. Execution Sequence & Dependency Schedule

Hardening Wave 5 sits directly between **Track 9 (Complete)** and **Track 10 (`Storage Decoupling Level 2: LedgerStore`)**. Completing Wave 5 first ensures `LedgerStore` abstracts over a clean, single-snapshot, `ReadTx`/`WriteTx`-enforced storage boundary and a unified `App.LedgerService` use-case seam rather than cementing four-surface drift into the Level 2 interface.

```text
  Track 9 Complete (API-1..API-4 + AccountKind ADT, 1,535 tests)
       │
       ▼  ── Tier 1: High Leverage, Low Blast Radius ────────────────────────────
  AUDIT-41 (PR 1) ──► Fix /forecast rollover-policy drift + close 7 Archive verifier
       │              holes + add ARCH-1 SQLite restore QuickCheck ioProperty
       ▼
  AUDIT-42 (PR 2) ──► Crash-proof --mcp (tryAny) & /api/v1 (validatePayee/Day),
       │              reject malformed/duplicate IBANs, fix /api/v1 CSRF 401 vs 403,
       │              cross-month search parity, secure_delete bracket, webhook 4xx
       │              fail-fast & graceful drain, pure Config.parseEnvConfig
       ▼
  AUDIT-43 (PR 3) ──► Close 5 QuickCheck law gaps, upgrade Domain.Gen (CreditCards,
       │              unique TransferIds, shrink), purge scanl1/minimumBy/TypeFamilies/
       │              Num Months, harden .hlint.yaml, fix O(P*T) views & Text CSV,
       │              universal Db.Sql tracing & expand bench/Main.hs
       │
       ▼  ── Tier 2: Structural & Boundary Unification ──────────────────────────
  AUDIT-44 (PR 4) ──► Introduce src/App/LedgerService.hs unifying HTML, /api/v1 &
       │              --mcp, 1-snapshot post-write loads, uniform webhook dispatch,
       │              OpenAPI 3.0 completion & spy-dispatcher 4-surface parity tests
       ▼
  AUDIT-45 (PR 5) ──► Unified exported Db.Error.CorruptDatabaseRow (zero silent
       │              rollover fallbacks), AmountMustBePositive, total Api.Error
       │              status mapping (400/404/409/422) & uniform page protocols
       ▼
  AUDIT-46 (PR 6) ──► View poka-yoke: pure PostWriteNudge ADT, explicit GroupRole,
       │              SettingsPageView + OneTimeSecret, sum-typed view flags, full
       │              NumberLocale wiring & semantic HTML test assertions
       │
       ▼  ── Tier 3: Deep Architectural Hardening ───────────────────────────────
  AUDIT-47 (PR 7) ──► Complete ReadTx/WriteTx capability tokens across all Db.*,
       │              delete wrapDbConn(readTxConn) laundering & unexport raw guards
       ▼
  AUDIT-48 (PR 8) ──► Seal all 11 ID constructors + TransferLeg, adopt PayeeText/
       │              BoundedDay/NonEmptyName end-to-end, Domain.Internal.Reconstruct
       │              firewall, stateful SQLite QuickCheck fuzzing & 50k-tx bench gate
       ▼
  Track 10: Storage Decoupling Level 2 (Store.Ledger.LedgerStore)
```

### Dependency & Manifest Policy (`-Wunused-packages` Safe, Zero New Dependencies)

| Package | Target | Ticket(s) | Policy |
|---|---|---|---|
| *(Production deps)* | `library` | All (`41`–`48`) | **ZERO ADDED** — `Servant.API.Vault` (`servant-server`), `Control.Exception.Safe.tryAny` (`safe-exceptions`), and `Data.CaseInsensitive` (`case-insensitive`, transitive via `http-types`; verify direct listing in `package.yaml` if imported directly under `-Wunused-packages`) cover all needs without adding dependencies. |
| *(Test deps)* | `tests.bucktracker-test` | All (`41`–`48`) | **ZERO ADDED** — `quickcheck-classes-base`, `QuickCheck`, `hspec`, and `temporary` are already present. |
| `migrations/0003_category_group_role.sql` | `migrations/` | `AUDIT-46` | **LOCKED IN (PO approved 2026-12-15)** — `ALTER TABLE category_groups ADD COLUMN is_savings_group INTEGER NOT NULL DEFAULT 0 CHECK (is_savings_group IN (0, 1))` with case-insensitive backfill for `'Savings Goals'`, backing `GroupRole = StandardGroup | SavingsGoalsGroup`. |

---

## 2. Ticket Specifications

---

### Tier 1 — High Leverage, Low Blast Radius

#### `AUDIT-41` (PR 1) — `/forecast` Rollover-Policy Parity & Complete Archive Verification Gate

- **Branch:** `fix/audit-41-forecast-policy-and-archive-verify`
- **Blocks:** `AUDIT-44`, `AUDIT-48`.
- **Audit Refs:** §1.1, §1.2, §4.2.
- **Scope & Exact Targets:**
  1. **Fix `/forecast` & MCP `simulate_forecast` Rollover-Policy Drift (`src/Domain/Projection.hs:602-641`, `src/Api/Forecast.hs:207-225`, `src/Api/Mcp.hs:450-485`):**
     - Update `projectScenario` to accept `policyFor :: CategoryId -> CategoryRolloverPolicy` (or `UserSettings`, resolving `effectivePolicy settings` against `[Category]`) and delegate its budget fold to `rolloverMonthsWith policyFor` instead of legacy `rolloverMonths`.
     - Remove the redundant `settings <- db Db.getUserSettings` call in `src/Api/Forecast.hs:207` by reading `snap0.settings` directly from `Db.loadForecastSnapshot`.
  2. **Close All 7 Archive Verifier & Codec Holes (`src/Domain/Archive/Codec.hs:610-637`, `src/Domain/Archive/Verify.hs:118-220`, `src/Domain/Archive/Types.hs`):**
     - In `forecastEventFromJSON` / `validateAndVerifyArchive`: enforce `endDate >= startDate` (`ForecastEventEndBeforeStart`), `PlannedTransfer` distinct accounts (`counterpartId /= accountId`) with matching budget status (`sameBudgetStatus`), and `PlannedExpense` strictly on on-budget accounts (`CategorizedTransactionRequiresOnBudgetAccount`)—matching `mkForecastEvent` and `migrations/0001_initial.sql:194-205`.
     - Reject non-positive entity IDs (`<= 0`, including `TransferId <= 0`), out-of-range `[1900, 2200]` `Day` values on transactions and forecast events, duplicate normalized `accounts.iban` (`idx_accounts_iban`), and duplicate `forecast_scenarios.name` (`UNIQUE`).
     - Replace `Domain.ArchiveSpec.genForecastEvent`'s invalid raw construction (`test/Domain/ArchiveSpec.hs:138-170`) with valid `mkForecastEvent`-compliant generation so `genLedger` produces strictly valid archives.
- **Before / After Type Signatures:**
  ```haskell
  -- src/Domain/Projection.hs
  -- Before
  projectScenario
    :: Day -> ForecastHorizon -> [Account] -> [Category] -> [Assignment]
    -> [Transaction] -> [RecurringRule] -> ForecastScenario -> ProjectedWorld

  -- After
  projectScenario
    :: (CategoryId -> CategoryRolloverPolicy)
    -> Day -> ForecastHorizon -> [Account] -> [Category] -> [Assignment]
    -> [Transaction] -> [RecurringRule] -> ForecastScenario -> ProjectedWorld
  ```
- **Spec-First Concrete Assertions & Acceptance Criteria:**
  - [ ] **Red-Green Proof:** Before editing `Domain.Projection`, add a failing test in `test/Domain/ProjectionSpec.hs` with a category configured to `CarryCategoryDebt` (overspent by `-€50.00` in Month 1) and a second category configured to `SweepToRta` (surplus `+€80.00` in Month 1); verify `projectScenario` currently resets the debt to `0` and keeps the surplus (Red), then passes once `rolloverMonthsWith` is wired (Green).
  - [ ] **Updated `F-2` Property (`test/Domain/ProjectionSpec.hs:287-299`):** For arbitrary `genMultiMonthWorld`, arbitrary `UserSettings`, and arbitrary per-category overrides, `projectScenario (effectivePolicy settings cats)` with zero rules and zero events produces byte-identical `MonthlyBudget`s to `rolloverMonthsWith (effectivePolicy settings cats)` at every projected month.
  - [ ] **Archive Negative Cases (`test/Domain/ArchiveSpec.hs`):** `validateAndVerifyArchive` (and/or `FromJSON LedgerArchiveV1`) returns `Left` for every one of the 7 cases: (1) `endDate < startDate`, (2) `PlannedTransfer` with `counterpartId == accountId`, (3) `PlannedTransfer` across on-budget and tracking accounts, (4) `PlannedExpense` on a `TrackingAccount`, (5) `TransferId 0` or negative `AccountId (-1)`, (6) transaction or forecast event `Day` in year `1899` or `2201`, (7) two accounts sharing the same IBAN or two forecast scenarios sharing the same `name`.
  - [ ] **SQLite `ARCH-1` Round-Trip Property (`test/Db/ArchiveSpec.hs`):** QuickCheck `ioProperty` (`maxSuccess = 30`) restoring `genLedger` via `restoreLedgerArchive conn ":memory:" IntoEmpty` into a real migrated SQLite DB succeeds (`Right ()`), re-exports an identical `LedgerArchiveV1`, and passes `PRAGMA integrity_check` + `PRAGMA foreign_key_check`.
  - [ ] **Verification:** `stack test --fast --ghc-options="-Werror"` + mutation spot-check logged.

---

#### `AUDIT-42` (PR 2) — Crash-Proof Boundaries (`--mcp`, `/api/v1`, IBAN, Maintenance, Webhooks, Middleware & CLI Config)

- **Branch:** `fix/audit-42-boundary-safety-mcp-v1-webhooks`
- **Blocks:** `AUDIT-44`, `AUDIT-45`.
- **Audit Refs:** §1.1, §1.5, §2.2, §2.4, §3.1, §3.3.
- **Scope & Exact Targets:**
  1. **Crash-Proof `--mcp` & Input Validation Across `/api/v1` and `--mcp` (`src/Api/Mcp.hs:137-227, 398-408, 547-567`, `src/Api/V1.hs:189-263, 309-311`, `src/Api/Settings.hs:236-243`):**
     - Wrap `dispatchToolCall` inside `Control.Exception.Safe.tryAny` in `src/Api/Mcp.hs` so any unexpected `SQLError` / `IOException` produces a clean JSON-RPC `-32603` internal error response instead of crashing the stdio loop.
     - Enforce `Domain.Validation.validatePayee` (non-blank where required, `<= 160` chars, no `Char.isControl`), `[1900, 2200]` `Day` bounds (`validateDayBounds`), and non-zero transaction amounts in `Api.V1.{createTransactionHandler,importSyncHandler}` and `Api.Mcp.toolRecordQuickExpense`.
     - Replace `Api.Settings.validateTokenName` with `Domain.Validation.nonEmptyName "token"` so control characters are rejected consistently.
     - Reuse `resolveMonthScope` (`hasCrossMonthFacet`) + range-order checks (`dateFrom <= dateTo`, `minCents <= maxCents`) in `Api.V1.listTransactionsHandler` and `Api.Mcp.toolQueryTransactions` so `?q=` / `payeeQuery` without an explicit month searches across all months.
  2. **Strict IBAN Validation & Duplicate-IBAN Domain Error (`src/Domain/Account.hs:133`, `src/Domain/Error.hs`, `src/Api/Error.hs`, `src/Db/Account.hs:93-155`):**
     - In `Domain.Account.mkAccount`: blank input (`""` / whitespace) yields `Right Nothing`; non-blank input failing `mkIban` returns `Left InvalidIban` (never silently converting a mistyped 35-char IBAN into `Nothing`).
     - In `Db.Account.insertAccount` and `Db.Account.setAccountIban`: pre-check `SELECT 1 FROM accounts WHERE iban = ? AND id != ?` inside `WriteTx` and return `Left (DuplicateIban iban)` instead of throwing `SQLError` (`500`).
  3. **Fix Middleware `/api/v1/*` Cookie-CSRF Interception & Case-Insensitive `Bearer` (`src/Api/Middleware.hs:165-169, 204-207`, `src/Api/Auth/Token.hs:157`):**
     - Exempt `["api", "v1", ...]` paths from cookie-CSRF (`csrfGate`) unconditionally—`/api/v1/*` routes authenticate exclusively via `Authorization: Bearer` tokens (`requireScope`), never cookies—so unauthenticated `POST /api/v1/*` requests receive `401 Unauthorized` (`application/json` + `WWW-Authenticate: Bearer`) rather than `403` plain-text CSRF failure.
     - Match the `"bearer "` scheme case-insensitively (RFC 7235 §2.1) in `Api.Auth.Token.extractBearer`.
  4. **GDPR Maintenance `PRAGMA` Isolation & Webhook Retry/Drain Hygiene (`src/Db/Maintenance.hs:91-125`, `src/Infra/Webhook.hs:148-205`):**
     - In `Db.Maintenance.eraseAllLedgerData`: bracket `PRAGMA secure_delete = ON` with `finally (execute_ conn "PRAGMA secure_delete = OFF")` so pooled connections do not stay permanently slowed; inspect `PRAGMA wal_checkpoint(TRUNCATE)`'s `(busy, logPages, checkpointed)` row and return/throw a clear error if `busy /= 0` (leaving residual WAL bytes un-erased).
     - In `Infra.Webhook.deliverToWebhook`: retry only on network/IO exceptions or transient HTTP statuses (`408`, `429`, `500..599`); fail fast without sleeping 36s on permanent `4xx` responses (`400`, `401`, `403`, `404`, `410`, `422`). In `withWebhookWorker`, replace abrupt `withAsync` cancellation with an STM `TVar Bool` shutdown signal draining queued events up to a bounded grace window (e.g., 2s).
  5. **Pure `Config.parseEnvConfig` (`src/Config.hs:38-63`, `app/Main.hs:76-82`):**
     - Decouple env-var reading from `exitFailure`: expose `parseEnvConfig :: [(String, String)] -> Either ConfigError PartialConfig`, merge CLI `--port` / `--db` overrides in `app/Main.hs`, and require a valid port only for `RunServer` (not `--mcp`, `--backup`, `--integrity-check`, or `--export-archive`).
- **Before / After Type Signatures:**
  ```haskell
  -- src/Domain/Error.hs
  -- Add constructors:
  | InvalidIban
  | DuplicateIban Iban
  | DateOutOfRange Day

  -- src/Config.hs
  data PartialConfig = PartialConfig
    { dbPath     :: Maybe FilePath
    , port       :: Maybe Int
    , sqlTraceMs :: Maybe Int
    } deriving stock (Eq, Show)

  parseEnvConfig :: [(String, String)] -> Either ConfigError PartialConfig
  ```
- **Spec-First Concrete Assertions & Acceptance Criteria:**
  - [ ] **`test/Api/McpSpec.hs`:** Calling `record_quick_expense` with a 161-character `payee` or a payee containing `\n` returns `toolIsError == Just True`, leaves SQLite row count at `0`, and does **not** throw an uncaught exception. Calling `query_transactions` with `{"payeeQuery": "OldRent"}` (no `"month"`) finds a transaction dated 2 months earlier.
  - [ ] **`test/Api/V1Spec.hs`:**
    - `POST /api/v1/transactions` with **no** `Authorization` header returns HTTP **`401`** (`Content-Type: application/json`, `WWW-Authenticate: Bearer`)—never `403` CSRF!
    - `GET /api/v1/accounts` with lowercase `Authorization: bearer bt_pat_...` returns HTTP **`200`**.
    - `POST /api/v1/transactions` with a 161-character `payee`, `payee` containing `\0`, date `"1899-12-31"`, or `amountCents: 0` returns HTTP **`422`** (never `500`), inserting zero rows.
    - `GET /api/v1/transactions?q=PastItem` (omitting `month`) returns matches from prior months.
  - [ ] **`test/Domain/AccountSpec.hs` & `test/Db/AccountSpec.hs`:** `mkAccount` rejects a 35-char IBAN with `Left InvalidIban`; `insertAccount` and `setAccountIban` with an IBAN already owned by another account return `Left (DuplicateIban _)` (HTTP `422`/`409`, never `500`).
  - [ ] **`test/Db/ArchiveSpec.hs`:** After `eraseAllLedgerData conn`, querying `PRAGMA secure_delete` on `conn` returns `[Only (0 :: Int)]`.
  - [ ] **`test/Infra/WebhookSpec.hs`:** A fake sender returning `Right 400` or `Right 404` is invoked **exactly 1 time** (no retries), whereas `Right 429` and `Right 503` are retried up to the backoff list length.
  - [ ] **`test/ConfigSpec.hs`:** `parseEnvConfig [("BUCKTRACKER_PORT", "bad")]` returns `Left _`; running `--mcp` with no `BUCKTRACKER_PORT` set succeeds cleanly.
  - [ ] **Verification:** `stack test --fast --ghc-options="-Werror"` + Red-Green & mutation spot-checks logged.

---

#### `AUDIT-43` (PR 3) — Lawfulness Closure, Upgraded `Domain.Gen`, Partial/Extension Purge & Hot-Path Performance

- **Branch:** `chore/audit-43-laws-generators-hlint-and-perf`
- **Blocks:** `AUDIT-44`..`AUDIT-48`.
- **Audit Refs:** §1.3, §1.4, §2.3, §3.3, §3.4, §4.1, §4.3, §4.4.
- **Scope & Exact Targets:**
  1. **Close All 5 QuickCheck Lawfulness Gaps (`test/Test/Laws.hs`, `test/Domain/IdSpec.hs`, `test/Db/FieldSpec.hs`, `test/Api/FormSpec.hs`, `test/Domain/ValidationSpec.hs`, `test/Api/V1Spec.hs`, `src/Api/Form.hs`, `src/Api/Settings.hs:50`):**
     - Add `IdKey` bijection properties for `ApiTokenId` and `WebhookId` in `Domain.IdSpec`.
     - Add `ToField`/`FromField` SQLite round-trip for `ApiTokenId` in `Db.FieldSpec`.
     - Add `FromHttpApiData`/`ToHttpApiData` for `ApiTokenId` (replacing raw `Capture "id" Int64` on `/settings/tokens/:id/revoke` in `src/Api/Settings.hs:50` with `Capture "id" ApiTokenId`) and add `HttpApiData` round-trip + rejection properties for both `ApiTokenId` and `StatusFilter` in `Api.FormSpec`.
     - Replace ad-hoc `Validation` examples in `Domain.ValidationSpec` with `quickcheck-classes-base`'s `functorLaws` + `applicativeLaws` (`Proxy @(Validation [Int])`).
     - Add QuickCheck `Autodocodec` `decodeJSON . encodeJSON == Right` round-trip properties for `Api.V1.Dto` codecs (`AccountDto`, `TransactionDto`, `CreateTransactionRequest`, `ExternalBankTxDto`, `MoveMoneyRequest`, `MonthlyBudgetDto`).
  2. **Upgrade `Domain.Gen` (`test/Domain/Gen.hs`):**
     - Include active `CreditCardAccount`s (with linked payment categories and card purchases/payoffs), distinct sequential `TransferId`s `[1..]` (removing `Domain.ArchiveSpec.renumberTransfers`), archived accounts/categories, and per-category rollover overrides in `genWorld` / `genMultiMonthWorld`.
     - Implement `shrink` on `Cents`, `PositiveCents`, `Months`, `BasisPoints`, `YearMonth`, `SurplusPolicy`, `CategoryRolloverPolicy`, `World`, and `MultiMonthWorld`.
  3. **Purge Partial Escapes, Non-Servant `TypeFamilies` & Redundant Algebra (`src/Domain/Archive/Verify.hs:358`, `src/Domain/Projection.hs:669`, `src/Api/Import.hs:1-2, 179-203`, `src/Domain/Calendar.hs:153`, `src/Domain/Percentage.hs:68`):**
     - Replace `scanl1 (<>)` (`Domain.Archive.Verify`) and `minimumBy` (`Domain.Projection`) with total folds (`scanl` / explicit empty-case `foldl'`).
     - Replace `VaultMultipart` (`TypeFamilies` + `UndecidableInstances`) in `src/Api/Import.hs` and `src/Api/Export.hs` with standard `Servant.API.Vault` + a total vault lookup helper (`lookupMultipart :: Vault -> Maybe ParsedMultipart`).
     - Drop `Num` from `Months` (`src/Domain/Calendar.hs:153`; add `scaleMonths :: Int -> Months -> Months` if needed) and drop the redundant `total :: Cents` parameter from `allocateBasisPoints :: [(a, Cents)] -> [(a, BasisPoints)]` (`src/Domain/Percentage.hs:68`).
     - Replace partial `unsafeFromRight = either (error . show) id` in `test/Domain/{ArchiveSpec,WebhookSpec}.hs`, `test/Infra/WebhookSpec.hs`, and `!!` in `test/Domain/AlgebraSpec.hs:64`.
     - *(Architect Handoff Flag for Merge Gate):* Update `.hlint.yaml` to ban `scanl1`, `foldl1`, `foldl1'`, `foldr1`, `maximumBy`, `minimumBy`, `Data.IntMap.!`, `Data.IntMap.Strict.!`, and restrict `TypeFamilies` / `UndecidableInstances` (`within: [Api.Response]`). *(Note: `CLAUDE.md` `GHC2021` -> `GHC2024` + governance drift already synced ahead of `AUDIT-42`.)*
  4. **Hot-Path Performance, Universal SQL Tracing & Benchmark Expansion (`src/Api/View/{Transactions,Accounts,Forecast,Budget,Nudge}.hs`, `src/Domain/Import/Csv.hs:166-214`, `src/Db/Forecast.hs:128-137`, `src/Db/Sql.hs`, `bench/{BenchWorld,Main}.hs`):**
     - Precompute `reconciledTransfers :: Set TransferId` once in `Api.View.Transactions.transactionsTable` (eliminating `O(P * T)` 7.5M-step scan on 50k-row cross-month search).
     - Reuse `[AccountStripItem]` pre-aggregated balances in `Api.View.Accounts.accountsTable` (eliminating `O(A * T)` ledger re-scans), hoist `accountNameMap`/`categoryNameMap` out of `Api.View.Forecast.eventRow`, and pass `IdMap`s in `Api.View.{Budget,Nudge}`.
     - Rewrite `Domain.Import.Csv.parseCsvRows` directly over `Text` (`Text.span`/`Text.uncons`, zero `Text.unpack` `[Char]` expansion).
     - Remove the duplicate `SELECT ... FROM assignments` scan in `Db.Forecast.loadForecastSnapshot`.
     - Route all `Db.*` SQLite executions through `Db.Sql` (`sqlQuery`, `sqlQuery_`, `sqlExecute`, `sqlExecute_`) honoring `BUCKTRACKER_SQL_TRACE_MS`.
     - Expand `bench/BenchWorld.hs` with `CreditCard` accounts and `TransferLeg` pairs, and add `GET /transactions?q=Bench` (50k tx), `GET /forecast?horizon=20y` (50k tx), and `parseCsv` (5,000 rows) to `bench/Main.hs`.
- **Spec-First Concrete Assertions & Acceptance Criteria:**
  - [ ] All 11 ID types pass `Domain.IdSpec`, `Db.FieldSpec`, and `Api.FormSpec` QuickCheck round-trips; `StatusFilter` passes `Api.FormSpec`; `Validation` passes `functorLaws` + `applicativeLaws`; `Api.V1.Dto` codecs pass JSON round-trip properties.
  - [ ] `Domain.BudgetSpec` Generalized Invariant 1 (`rolloverMonthsWithDeltas`) passes over upgraded `genMultiMonthWorld` containing active `CreditCardAccount`s, transfers with unique `TransferId`s, and mixed per-category rollover overrides.
  - [ ] `grep` confirms zero `TypeFamilies` or `UndecidableInstances` outside `src/Api/Response.hs`, and zero `scanl1`/`minimumBy` in `src/`.
  - [ ] **Optimization PR Gate (`GEMINI.md` §6):** `stack bench` (`+RTS -T`) demonstrates statistically significant allocation/latency reduction on `parseCsv` (5,000 rows) and `GET /transactions?q=Bench` (50k rows) with `stack test --fast --ghc-options="-Werror"` passing 100%.


---

### Tier 2 — Structural & Boundary Unification

#### `AUDIT-44` (PR 4) — Unified `App.LedgerService` Use-Case Layer, 1-Snapshot Writes & Four-Surface Parity

- **Branch:** `refactor/audit-44-ledger-service-and-surface-parity`
- **Blocks:** `AUDIT-47`, Track 10 (`Store.Ledger.LedgerStore`).
- **Audit Refs:** §3.1, §3.2, §3.3, §4.2.
- **Scope & Exact Targets:**
  1. **Introduce `src/App/LedgerService.hs` (Single Command/Query Orchestration Seam):**
     - Consolidate multi-step ledger workflows currently duplicated across `Api.Transactions`, `Api.Budget`, `Api.Import`, `Api.V1`, and `Api.Mcp`:
       - Commands: `recordInflow`, `recordSpending`, `recordTransfer`, `editInflow`, `editSpending`, `editTransfer`, `deleteTransaction`, `commitImportBatchWithWebhooks`, `syncExternalImport`, `moveBudgetMoney`, `coverOverspent`.
       - Queries: `queryRegister`, `simulateForecastWithSettings`.
     - **Single-Snapshot Guarantee:** Each mutating command loads `BudgetHistorySnapshot` **at most once** post-commit and returns it inside its `*Outcome` record so both webhook diffing (`emitInflowReceived`, `emitNewlyOverspent`) and HTML/JSON response rendering consume the exact same snapshot (eliminating the double full-ledger snapshot reload in `src/Api/Transactions.hs:537, 578, 797` and the redundant `listCategories` in `src/Api/V1.hs:256`).
     - **Uniform Webhook Dispatch Across All Surfaces:** `editInflow`, `editSpending`, `commitImport`, `syncExternalImport`, and `--mcp` write tools all dispatch `InflowReceivedEvent` / `CategoryOverspentEvent` / `EnvelopeLowEvent` / `ImportSyncCompletedEvent` through the same `LedgerService` hooks (`src/Cli.hs` passes `WebhookDispatcher` into `--mcp` when `McpAllowWrites` is enabled). Per PO ruling (§3.1), emit `EnvelopeLowEvent` when an expense (or spending edit/import) drops a goal-bearing category's non-negative `available` balance below **20% of its goal target** (`available >= zeroCents && centsValue available * 5 < centsValue target`, crossing from `>= 20%` to `< 20%`).
  2. **Unify Wire Contracts & Complete OpenAPI 3.0 Spec (`src/Api/V1.hs:236-263, 347-353, 394-457`, `src/Api/V1/Dto.hs`, `src/Api/Budget.hs:611-613`, `src/Api/Mcp.hs:623-629`):**
     - Per PO ruling (§3.2), preserve signed `lines[].amountCents` on `POST /api/v1/transactions` (negative = expense, positive = refund) for backward compatibility, reject zero-cent lines/inflows consistently across all surfaces, and document the signed semantics explicitly in `HasCodec` descriptions and OpenAPI 3.0 examples.
     - Accept a single canonical `MoveSource` grammar across HTML, `/api/v1`, and `--mcp` (`"rta"` or `"category:<id>"`, optionally accepting bare `"<id>"` on JSON/MCP only if documented and tested identically).
     - Complete `Api.V1.openApiDocument`: add `components.securitySchemes.BearerAuth` (`type: http`, `scheme: bearer`), endpoint `security` requirements, `parameters` (query params on `/transactions`, path param `{month}` on `/budget/{month}`), and `requestBody` schemas for `POST /transactions`, `POST /import/sync`, and `POST /budget/{month}/move`.
  3. **Spy `WebhookDispatcher` & Cross-Surface Parity Tests (`test/Api/Setup.hs`, `test/Api/ParitySpec.hs` [new]):**
     - Add `withRawTestAppAndSpy` in `test/Api/Setup.hs` returning an `IORef [WebhookEvent]` wired into `AppEnv` instead of `noopWebhookDispatcher`.
- **Before / After Type Signatures:**
  ```haskell
  -- src/App/LedgerService.hs (new)
  data SpendingOutcome = SpendingOutcome
    { transaction        :: Transaction
    , snapshot           :: BudgetHistorySnapshot  -- loaded once post-commit
    , overspentEnvelopes :: [(Category, Cents)]
    }

  recordSpending
    :: AppEnv -> AccountId -> Day -> Text -> TransactionStatus
    -> NonEmpty TransactionLine -> Maybe ImportHash
    -> ExceptT DomainError IO SpendingOutcome
  ```
- **Spec-First Concrete Assertions & Acceptance Criteria:**
  - [ ] **`test/Api/ParitySpec.hs`:** Recording an overspending expense via HTML `POST /transactions/spending`, JSON `POST /api/v1/transactions`, and MCP `record_quick_expense` against identical seeded ledgers produces identical persisted `Transaction`/`TransactionLine` rows **and** records the exact same `CategoryOverspentEvent` in the spy `IORef [WebhookEvent]`.
  - [ ] **`test/Api/ParitySpec.hs`:** Editing a spending transaction (`POST /transactions/:id/edit-spending`) to push a category negative emits `CategoryOverspentEvent`; committing an import batch containing an inflow and an overspending expense emits `ImportSyncCompletedEvent`, `InflowReceivedEvent`, and `CategoryOverspentEvent`.
  - [ ] **`test/Api/V1Spec.hs`:** Decoded `/api/v1/openapi.json` contains `components.securitySchemes.BearerAuth` and non-empty `requestBody.content."application/json".schema` on `POST /api/v1/transactions`, `POST /api/v1/import/sync`, and `POST /api/v1/budget/{month}/move`.
  - [ ] **Verification:** `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, and Red-Green + mutation spot-checks logged.

---

#### `AUDIT-45` (PR 5) — Unified `CorruptDatabaseRow` Policy & Total HTTP Error-Status Mapping

- **Branch:** `refactor/audit-45-db-corruption-and-http-errors`
- **Blocks:** `AUDIT-47`, Track 10 (`LedgerStore`).
- **Audit Refs:** §1.3, §2.2, §3.3.
- **Scope & Exact Targets:**
  1. **Single Exported `Db.Error.CorruptDatabaseRow` (`src/Db/Error.hs` [new], `src/Db/{Account,Category,Goal,Settings,PayeeRule,Forecast,Transaction/Row}.hs`):**
     - Replace all four conflicting DB row-decoding strategies with one exported exception:
       ```haskell
       data CorruptDatabaseRow = CorruptDatabaseRow
         { table  :: Text
         , rowId  :: Maybe Int64
         , detail :: Text
         } deriving stock (Eq, Show)
       instance Exception CorruptDatabaseRow
       ```
     - Eliminate silent default fallback in `Db.Category.rowToCategory` (`src/Db/Category.hs:106` — corrupt `surplus_override_policy` / `surplus_override_cap` must throw `CorruptDatabaseRow`, never silently change rollover math to `KeepInCategory`!) and `Db.Settings.rowToSettings` (`src/Db/Settings.hs:94`).
     - Eliminate silent row dropping in `Db.Goal` (`src/Db/Goal.hs:72`) and consolidate unexported `CorruptAccountRow`, `CorruptPayeeRuleRow`, `CorruptForecastRow`, and `CorruptRow` onto `CorruptDatabaseRow`.
     - Eliminate silent token dropping on decode in `Domain.ApiToken.scopesFromText` (`src/Domain/ApiToken.hs:68-69`) and `Domain.Webhook.webhookEventTypesFromText` (`src/Domain/Webhook.hs:74-75`) so unrecognized CSV entries raise `CorruptDatabaseRow` when read from SQLite; fix `Db.Field.monthField` (`src/Db/Field.hs:200-202`) misreporting `InvalidYear` as `"invalid month"`.
     - Replace the last 3 `{-# OPTIONS_GHC -Wno-orphans #-}` pragmas in `src/Db/{Account,Category,Assignment}.hs` with private `Raw*Row` structs matching the other `Db.*` modules.
     - Fix `Db.Sql.requireActiveCategory` (`src/Db/Sql.hs:63-66`) conflating unknown IDs with `ArchivedCategory` (and collapse `Db.Assignment.requireActiveCategoryTx`'s 2 queries into 1 `SELECT archived_at IS NULL`); reject `archived_at IS NOT NULL` in `Db.Transaction.Edit.reconcileAccountIfMatches` (`src/Db/Transaction/Edit.hs:207-220`) and flatten its nested `Either DomainError (Either Cents ())` into `ReconcileBalanceMismatch`.
  2. **Accurate Positive-Amount Domain Error & Total HTTP Status Classification (`src/Domain/Algebra.hs:141`, `src/Domain/Error.hs`, `src/Api/Error.hs`, `src/Api/Auth/Token.hs:120-121`, `src/Api/{Categories,Forecast,Settings,Import,Export}.hs`):**
     - Replace `mkPositiveCents`'s hardcoded `RecurringAmountMustBePositive` with `AmountMustBePositive` (keeping domain error copy accurate on transfers, goals, forecast events, and moves).
     - Add total `domainErrorStatus :: DomainError -> (ErrorStatus, Text)` in `src/Api/Error.hs` mapping missing entities (`Unknown*Id`) -> `404 "not_found"`, state conflicts (`CannotModifyReconciledTransaction`, `ReconcileBalanceMismatch`, `DuplicateIban`) -> `409 "conflict"`, and validation failures -> `422 "validation_error"`.
     - Wire `domainErrorStatus` into `Api.Auth.Token.hoistDomainError` so `/api/v1/*` returns accurate `404`/`409`/`422` JSON envelopes instead of flattening all domain errors to `422`.
     - Standardize HTML page mutation error protocols:
       - Upgrade `Api.Categories` to `pageOrFragmentWithStrip` + `UVerb` `200`/`422` (matching `Accounts`/`Budget`/`Transactions`).
       - Upgrade `Api.Forecast` and `Api.Settings` (wiring `Header "HX-Request" Text` on token/webhook mutations and replacing non-atomic `toggleWebhookHandler` with single-statement `UPDATE webhooks SET is_enabled = 1 - is_enabled WHERE id = ?`) to return `422` on validation failures.
       - Replace `Api.Import.runCommitSteps`'s mixed `200`/`400` responses with consistent `422`/`400` status codes, and eliminate `ExceptT (Int, Html ())`'s dead `Left (200, ...)` branches in `Api.Export` and `Api.Settings` using a closed `data RestoreFailureStatus = RestoreBadRequest | RestoreUnprocessable | RestoreServerError`.
- **Spec-First Concrete Assertions & Acceptance Criteria:**
  - [ ] **`test/Db/{CategorySpec,SettingsSpec,GoalSpec,AccountSpec,ForecastSpec,TransactionSpec}.hs`:** Corrupt rows in any table (`categories.surplus_override_cap = -1`, `user_settings.default_surplus_policy = 'cap_carry_at'` with `NULL` cap, corrupt `category_goals`, unknown `transactions.kind`, unrecognized `api_tokens.scopes` / `webhooks.event_types`) all throw `CorruptDatabaseRow` carrying the expected `table` name—zero silent fallbacks or dropped rows; `reconcileAccountIfMatches` rejects archived accounts.
  - [ ] **`test/Api/V1Spec.hs`:** `POST /api/v1/transactions` targeting an unknown `accountId` returns HTTP **`404`** (`"error": "not_found"`); attempting to modify a reconciled transaction or duplicate IBAN returns HTTP **`409`**.
  - [ ] **`test/Api/{CategoriesSpec,ForecastSpec,SettingsSpec}.hs`:** Invalid POST mutations return HTTP **`422`** with an error banner (and `GET /categories` renders `#accounts-strip`).
  - [ ] **Verification:** `stack test --fast --ghc-options="-Werror"` + Red-Green & mutation spot-checks logged.

---

#### `AUDIT-46` (PR 6) — View Poka-Yoke, Pure `PostWriteNudge` ADTs, Explicit `GroupRole` & Full `NumberLocale`

- **Branch:** `refactor/audit-46-view-poka-yoke-and-locale`
- **Blocks:** `AUDIT-48`.
- **Audit Refs:** §3.4, §4.4.
- **Scope & Exact Targets:**
  1. **Remove `Html ()` From Data Payloads & Magic English Group Names (`src/Api/Transactions.hs:212-229`, `src/Api/View/Transactions.hs:128`, `src/Api/View/Nudge.hs`, `src/Api/Budget.hs:703, 737`):**
     - Replace `cta :: Html ()` in `RegisterPayload`, `QuickAddPayload`, and `TransactionsPageView` with a pure `data PostWriteNudge = NoNudge | PaydayNudge YearMonth Cents | OverspentNudge YearMonth [(Category, Cents)]` (`deriving stock (Eq, Show)`), rendered exclusively in `Api.View.Nudge`.
     - Replace hardcoded English `"Savings Goals"` string matching (`Api.Budget.savingsGoalsGroupName`) with explicit `GroupRole = StandardGroup | SavingsGoalsGroup` on `CategoryGroup`, backed by `migrations/0003_category_group_role.sql` (`is_savings_group` column auto-backfilling `'Savings Goals'` case-insensitively, per PO ruling §3.3). Also wire `Domain.Archive` export/restore for `GroupRole` (`Codec`/`Verify` backward-compatible default for pre-v1.1 archives without the field).
  2. **Eliminate Positional `Maybe Text` / `Bool` Blindness & Wildcards in Views (`src/Api/View/Settings.hs:43`, `src/Api/View/Common.hs:173-204`, `src/Api/View/Nudge.hs:113`, `src/Api/View/Transactions/Forms.hs:56-164`, `src/Api/View/Budget.hs:526-601`, `src/Api/Svg.hs:118`, `src/Api/Html.hs:408`):**
     - Bundle `Api.View.Settings.settingsContent`'s 8 arguments (4 `Maybe Text`s!) into `data SettingsPageView` with `newtype OneTimeSecret = OneTimeSecret Text` whose hand-written `Show` prints `"<redacted>"`.
     - Replace raw `Header "HX-Request" Text` `(Just "true")` and `Bool` flags (`isOob`, `useHx`, `isQuickAdd`, `onBudgetOnly`) with explicit sum types (`RenderTarget = FullDocument | HtmxSwap`, `StripPlacement = InlineStrip | OobStrip`, `EntrySurface = RegisterToolbar | QuickAddDialog`, `AccountScope = AllActiveAccounts | OnBudgetOnly`, `ReturnTarget = ReturnAccountsPage | ReturnAccountsStrip | ReturnTransactionsPage | ReturnBudgetPage`).
     - Deduplicate `Api.Svg.ariaLabelledBy_` against `Api.Html.ariaLabelledby_` and eliminate `_ ->` wildcards on `CategoryGoal` (`Api.View.Budget:600`) and `SurplusPolicy` (`Api.View.Budget:528`, `Api.View.Settings:278`).
  3. **Wire `UserSettings.numberLocale` Across All Display-Only Euro Figures (`src/Api/View/{Common,Accounts,Transactions,Reports,Forecast,Recurring,Import,Nudge}.hs`):**
     - Pass `settings.numberLocale` into `pageWithStrip`, `accountsStripAside`, `overspendingNudgeBanner`, and every page view so switching `/settings` to `nl-NL` formats all display-only currency figures consistently (`€ 1.234,56`) while keeping editable `<input value_>` / `data-initial-value` fields on ungrouped `centsToEuroText`.
  4. **Harden Brittle Assertions, Cleanup Parity Nits & Lighthouse A11y Fixes (`src/Api/Html.hs`, `src/Domain/Export.hs:255`, `src/Domain/Budget.hs:105-118`, `src/Api/Mcp.hs:478-480`, `test/Api/SecuritySpec.hs:368, 419`, `test/Api/ForecastSpec.hs:504-530`, `test/Domain/ArchiveSpec.hs:404-480`):**
     - Add semantic `data-token-status` / `data-webhook-status` attributes in `Api.View.Settings` and assert against those attributes in `Api.SecuritySpec` instead of loose `bodyContains "active"` / `bodyContains "enabled"`.
     - Make `Api.ForecastSpec.chartPoints` attribute-order-independent, and tighten `test/Domain/ArchiveSpec.hs`'s `archiveHolesSpec` from broad `isLeft` checks to exact `ArchiveError` constructors (fixing case #5 so it actually exercises `ArchiveNonPositiveId` rather than `ArchiveUnknownReference`).
     - Complete the remaining 4 `CorruptDatabaseRow` table unit assertions left over from `AUDIT-45-F3`: `test/Db/SettingsSpec.hs` (`table == "user_settings"`), `test/Db/AccountSpec.hs` (`table == "accounts"`), `test/Db/WebhookSpec.hs` (`table == "webhooks"` and `table == "api_tokens"`), and tightening `test/Db/GoalSpec.hs` from `SomeException` to `CorruptDatabaseRow { table = "category_goals" }`.
     - Replace the last remaining hand-rolled `policyFor` closure in `src/Domain/Export.hs:255` with `Domain.Budget.rolloverPolicyIn`, update stale Track-1 sign-invariant Haddocks on `CategoryMonth.carriedIn` and `Rollover` (`src/Domain/Budget.hs:105-118`), and make `Api.Mcp.buildAdHocScenario` (`src/Api/Mcp.hs:478-480`) return `ToolDomainError` for negative `extraMonthlySavingsCents` instead of silently treating it as `0`.
     - Close the two real Lighthouse Accessibility findings from [`docs/audits/2026-12-16-lighthouse-budget-baseline.md`](../audits/2026-12-16-lighthouse-budget-baseline.md) (`96 -> 100`): add `lang_ "en"` to `<html>` in `Api.Html.pageShell` (`html-has-lang`, WCAG 3.1.1) and align `#cmd-palette-btn`'s accessible name with its visible `"Search"` label (`aria-label="Search or open command palette"` or `<kbd aria-hidden="true">⌘K</kbd>`, `label-content-name-mismatch`, WCAG 2.5.3).
- **Spec-First Concrete Assertions & Acceptance Criteria:**
  - [ ] **`test/Api/SettingsSpec.hs`:** `show (OneTimeSecret "bt_pat_secret")` equals `"<redacted>"` (never leaks secret bytes).
  - [ ] **`test/Api/SettingsSpec.hs` & `test/Api/TransactionsSpec.hs`:** After switching `locale` to `nl-NL`, `GET /transactions` and `GET /reports` format display amounts in `#accounts-strip` and table cells using Dutch separators (`1.234,56`) while editable form `<input>` values remain machine-parseable (`1234.56`).
  - [ ] **`test/Api/SecuritySpec.hs`:** Token/webhook status checks assert exact `data-token-status="active"` / `data-webhook-status="enabled"` attributes (confirming mutation of status fails the test even if `"active"` appears elsewhere in the page).
  - [ ] **Verification:** `stack test --fast --ghc-options="-Werror"` + `hlint src/ app/ test/`.

---

### Tier 3 — Deep Architectural Hardening

#### `AUDIT-47` (PR 7) — Complete `ReadTx` / `WriteTx` Capability Tokens Across All `Db.*` (`D-2A` Finalization)

- **Branch:** `refactor/audit-47-readtx-writetx-capability-lockdown`
- **Blocks:** `AUDIT-48`, Track 10 (`Store.Ledger.LedgerStore`).
- **Audit Refs:** §2.1, §3.2.
- **Scope & Exact Targets:**
  1. **Export Pool-Level Capability Runners & `writeAsRead` (`src/Db/Handle.hs:30-60`):**
     - Export `withReadTx :: DbPool -> (ReadTx -> IO a) -> IO a`, `withWriteTx :: DbPool -> (WriteTx -> IO a) -> IO a`, `withWriteTxE :: DbPool -> (WriteTx -> ExceptT e IO a) -> IO (Either e a)`, and `writeAsRead :: WriteTx -> ReadTx` (one-way capability downgrade—**never** `ReadTx -> DbConn` or `WriteTx -> DbConn`).
  2. **Migrate All `Db.*` Primitives & Delete `wrapDbConn (readTxConn tx)` Laundering (`src/Db/**`):**
     - Parameterize every read query in `Db.{Account,Category,Assignment,Goal,Recurring,PayeeRule,Forecast,Settings,ApiToken,Webhook,Transaction/Query}` by `ReadTx -> IO a`, and every single-statement or composable write primitive (`insert*InTx`, `setAssignmentTx`, `upsertCategoryGoalTx`, `reconcileAccountTx`) by `WriteTx -> ...`.
     - Delete every `wrapDbConn (readTxConn tx)` call (`src/Db/Budget.hs:69`, `src/Db/Forecast.hs:133`, `src/Db/Transaction/Query.hs:96`) and every bare-`DbConn` call nested inside `withImmediateTransactionE` (`src/Db/Import.hs:176`, `src/Db/Budget.hs:133`).
     - Unexport guard-bypassing top-level `DbConn` mutations (`archiveAccount`, `archiveCategoryGroup`, `archiveCategory`, `reconcileAccount`, `insertInflowInTx`, `insertSpendingInTx`, `insertTransferWithHashesInTx`) from public `Db.*` module export lists so callers outside `Db.*` can only invoke atomic, invariant-checked operations.
     - Consolidate multi-query handler reads (`Api.Categories`, `Api.Reports`, `Api.Settings`, `Api.Import`, `Api.Transactions.quickAddHandler`) onto a single `withReadTx` snapshot per request.
     - Fold `App.LedgerService.{editInflow,editSpending}`'s pre-read `Db.getTransaction` inside `Db.Transaction.Edit.{updateInflow,updateSpending}`'s `WriteTx` (returning `(old, new)` atomically so `LedgerChange` has zero read-then-write TOCTOU), and enforce domain validation inside `Db.ApiToken.insertApiToken` (`nonEmptyName`, non-empty `scopes`, 64-hex `tokenHash`, returning `Either DomainError ApiToken` rather than letting raw `SQLError` escape).
- **Before / After Type Signatures:**
  ```haskell
  -- src/Db/Handle.hs
  withReadTx   :: DbPool -> (ReadTx -> IO a) -> IO a
  withWriteTx  :: DbPool -> (WriteTx -> IO a) -> IO a
  withWriteTxE :: DbPool -> (WriteTx -> ExceptT e IO a) -> IO (Either e a)
  writeAsRead  :: WriteTx -> ReadTx

  -- src/Db/Transaction.hs (public exports)
  -- Removed from public export list:
  --   insertInflowInTx, insertSpendingInTx, insertTransferWithHashesInTx, reconcileAccount
  -- Retained: atomic DbPool / WriteTx-scoped operations only.
  ```
- **Spec-First Concrete Assertions & Acceptance Criteria:**
  - [ ] `grep` confirms **zero** occurrences of `wrapDbConn (readTxConn` across `src/Db/**`, and zero `insert*InTx` / unguarded `archive*` / `reconcileAccount` exports in public `Db.*` headers.
  - [ ] Attempting to call a `WriteTx` mutation inside `withReadTx` fails to compile (compile-time capability separation verified during implementation).
  - [ ] `Db.TransactionSpec` WAL concurrency suite + all 1,500+ tests pass with `stack test --fast --ghc-options="-Werror"`.

---

#### `AUDIT-48` (PR 8) — Sealed Domain Scalars (`Id`, `PayeeText`, `BoundedDay`, `NonEmptyName`), `Domain.Internal.Reconstruct` & Stateful SQLite Fuzzing

- **Branch:** `refactor/audit-48-sealed-domain-and-stateful-fuzzing`
- **Blocks:** Track 10 (`Store.Ledger.LedgerStore`).
- **Audit Refs:** §1.1, §3.4, §4.1, §4.4.
- **Scope & Exact Targets:**
  1. **Seal All 11 Entity IDs & `TransferLeg` (`src/Domain/Id.hs`, `src/Domain/Types.hs`, `src/Domain/Transaction.hs`, `src/Api/View/{Common,Import,Settings}.hs`):**
     - Collapse all 10 view `*IdText` helpers in `Api.View.Common` & `Api.View.Import` into a single `idKeyText :: IdKey id => id -> Text` and replace `Api.View.Settings.scopeLabel` with `textEnumToText`.
     - Stop exporting raw ID constructors `(..)` and `unsafeIdFromInt64` from `Domain.Id` and `Domain.Types` (expose `mkPositiveId :: IdKey id => Int64 -> Maybe id` and `idKeyInt64 :: IdKey id => id -> Int64`; decode positive DB keys inside `Db.Field.FromField` / `Domain.Internal.Reconstruct`).
     - Seal `Categorization`'s `TransferLeg` constructor behind a unidirectional read-only `pattern TransferLeg` (`{-# COMPLETE Categorized, Inflow, TransferLeg #-}`) so transfer pairs can only be constructed through `mkTransferPair` or `Domain.Internal.Reconstruct`.
  2. **End-to-End Sealed Value Types, Webhook Validation & Cleanups (`src/Domain/Validation.hs`, `src/Domain/{Account,Category,Budget,Transaction,Recurring,Projection,ApiToken,Webhook,Import/Rules}.hs`, `src/App/LedgerService.hs`):**
     - Introduce sealed `PayeeText` (`<= 160` non-control chars, `mkPayeeText`, `payeeTextToText`) and `BoundedDay` (`[1900-01-01 .. 2200-12-31]`, `mkBoundedDay`, `boundedDayToDay`), plus seal `ImportHash`, `PayeePattern` (`<= 120` chars), `WebhookUrl`, and `Sha256Hex` with validating `mkApiToken` / `mkWebhook`.
     - Harden `Domain.Webhook.validateWebhookUrl` (`src/Domain/Webhook.hs:176-218`) to terminate authority parsing at `/`, `?`, or `#` (closing pathless-URL edge cases), reject HTTPS loopback/RFC1918/metadata IP literals up front, and enforce lowercase-only hex (`'0'..'9'` / `'a'..'f'`) in `validateWebhookSecretHex`.
     - Move legacy policy-oblivious rollover wrappers (`rolloverCategoryMonth`, `nextCarriedIn`, `rolloverMonths`) out of `Domain.Budget`'s production exports into test helpers so every production caller must pass `UserSettings` / `(CategoryId -> CategoryRolloverPolicy)`.
     - Replace `_rrIsFixedObligation :: Bool` with an explicit `ObligationKind` sum type and parameterize `clampDayInMonth` by `DayOfMonth` (`src/Domain/Recurring.hs:98, 258`); switch `WebhookEvent`'s adjacent positional `Cents`/`Int` fields to named record syntax (`src/Domain/Webhook.hs:244-253`).
     - Adopt `NonEmptyName`, `PayeeText`, and `BoundedDay` on domain entity constructors (`mkInflowTransaction`, `mkSpendingTransaction`, `mkAccount`, `mkCategory`, `mkCategoryGroup`, `mkRecurringRule`) and `App.LedgerService` command types so invalid strings/dates cannot reach persistence from any transport surface.
     - Relocate all `unsafeReconstruct*` functions and `*Fields` records out of public `Domain.*` modules into `src/Domain/Internal/Reconstruct.hs`, restricted via `.hlint.yaml` `modules:` rules strictly to `Db.*`, `Domain.Archive.Codec`, and `Domain.Gen`. *(Architect Handoff Flag for Merge Gate: also drop the `"*Spec"` exemption on `Prelude.error` and `Prelude.!!` in `.hlint.yaml`.)*
  3. **Stateful QuickCheck SQLite Command-Sequence Fuzzer & 50k-Row Benchmark Sign-Off (`test/App/LedgerStateMachineSpec.hs` [new], `bench/Main.hs`):**
     - Implement a QuickCheck monadic command-sequence test (`Test.QuickCheck.Monadic`) generating interleaved sequences of `CreateAccount` (including `CreditCard`), `CreateCategory`, `RecordInflow`, `RecordSpending`, `RecordTransfer`, `MoveBudgetMoney`, `CoverOverspent`, `ReconcileAccount`, `ArchiveCategory`, `ExportArchive`, and `RestoreArchive` executed through `App.LedgerService` against a real migrated SQLite DB, asserting after **every step**:
       1. Generalized Invariant 1 (`rolloverMonthsWithDeltas`) holds across every month in history;
       2. `exportLedgerArchive >>= restoreLedgerArchive IntoEmpty` is an exact lossless identity;
       3. `PRAGMA integrity_check` and `PRAGMA foreign_key_check` return clean.
     - Run full `stack bench` (`1y` / `5y` / `10y` 50k-row scale, `+RTS -T`) and record the hardened post-Wave-5 baseline in the handoff note.
- **Spec-First Concrete Assertions & Acceptance Criteria:**
  - [ ] QuickCheck law/round-trip properties for `PayeeText` and `BoundedDay` (accepting boundaries `160` chars, `1900-01-01`, `2200-12-31`; rejecting `161` chars, control chars, `1899-12-31`, `2201-01-01`).
  - [ ] `hlint src/ app/ test/` enforces `Domain.Internal.Reconstruct` import firewall (`0` hints).
  - [ ] `test/App/LedgerStateMachineSpec.hs` passes `>= 50` randomized multi-step command sequences with shrinking enabled.
  - [ ] Full verification gate passes: `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, `npm run typecheck`, and `stack bench`.

---

## 3. Locked Product Owner Decisions (Resolved 2026-12-15 — Zero Open Blockers)

All three Wave 5 product questions were resolved by Justin on 2026-12-15 (mirrored in `DECISIONS.md` §18):

1. **Keep & Emit `EventEnvelopeLow` (`"budget.envelope_low"`, `AUDIT-44`):**
   - **Decision:** Keep `EventEnvelopeLow` / `EnvelopeLowEvent` and emit it when an expense drops a goal-bearing category's non-negative `available` balance below **20% of its goal target** (`available >= zeroCents && centsValue available * 5 < centsValue target`, crossing downward from `>= 20%`).
2. **`POST /api/v1/transactions` Spending Line Sign Convention (`AUDIT-44`):**
   - **Decision:** Keep `lines[].amountCents` signed (negative = expense, positive = refund) for backward compatibility, reject `0`, and document the signed convention explicitly in `HasCodec` field descriptions, OpenAPI 3.0 schemas/examples, and `Api.V1Spec`.
3. **Dutch *Spaarpotjes* Explicit `GroupRole` (`AUDIT-46`):**
   - **Decision:** Add `migrations/0003_category_group_role.sql` (`is_savings_group INTEGER NOT NULL DEFAULT 0 CHECK (is_savings_group IN (0, 1))`, auto-backfilling `'Savings Goals'` case-insensitively) and model `GroupRole = StandardGroup | SavingsGoalsGroup` on `CategoryGroup`.

---

## 4. Wave 5 Exit Gate (Complete — 2026-12-18; Unblocks Track 10 `LedgerStore`)

Wave 5 is complete across all eight PRs (`AUDIT-41`–`AUDIT-48`):
- [x] Implemented with Red-Green proof and post-implementation mutation spot-checks (`1,817` passing tests);
- [x] Adversarially reviewed by the Architect with zero open high/medium findings (`docs/reviews/2026-12-15..18-audit-41..48-adversarial-review.md`);
- [x] Verified clean across CI (`stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, `npm run typecheck`, CLI smoke test, and `stack bench` build/run);
- [x] Synced into `ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, `docs/onboarding/README.md`, `.hlint.yaml`, and `docs/ROADMAP.md`.

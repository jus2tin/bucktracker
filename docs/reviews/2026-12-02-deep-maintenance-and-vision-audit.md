# Bucktracker Deep Maintenance, Architecture, Algebra & Product Vision Audit

- **Date:** 2026-12-02
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner)
- **Scope:** Full read-only inspection of 100% of `src/**` (55 modules), `app/Main.hs`, `migrations/0001..0006`, `static/**` (5 files, 238 KB), `test/**`, `package.yaml`, `stack.yaml`, `.hlint.yaml`, `.github/workflows/ci.yml`, and all 28 documentation files.
- **Companion Turnkey Specs Authored alongside this Audit:**
  1. [`2026-12-02-ux4-inflight-pre-audit.md`](2026-12-02-ux4-inflight-pre-audit.md) — Pre-audit of Claude's paused `feat/track-ux-step4` diff (`UX4-01`..`UX4-06`).
  2. [`../phases/schema-squash-v1-spec.md`](../phases/schema-squash-v1-spec.md) — Squashed canonical SQLite v1 schema (`STRICT`, `WITHOUT ROWID`, zero trigger workarounds).
  3. [`../phases/codebase-modernization-spec.md`](../phases/codebase-modernization-spec.md) — Helper extractions, module splits, GHC 9.10 extensions, selective TH boundary, space-leak fixes, `Idiomorph` & frontend build pipeline.
  4. [`../phases/profiling-and-benchmarks-spec.md`](../phases/profiling-and-benchmarks-spec.md) — GHC `-eventlog`, `tasty-bench`, `EXPLAIN QUERY PLAN` gates, and 10-year synthetic stress benchmarks.
  5. [`../phases/track-api-json-plugins-spec.md`](../phases/track-api-json-plugins-spec.md) — Servant HTML/JSON content negotiation, scoped `/api/v1` REST plugin API, webhooks & `--mcp` server.
  6. [`../phases/track-settings-and-budget-algebra-spec.md`](../phases/track-settings-and-budget-algebra-spec.md) — User settings, parametric rollover algebra (YNAB RTA vs. Red Arrow Right vs. Surplus Sweep), Category Goals & Credit-Card envelopes.
  7. [`../phases/gdpr-portable-bundle-spec.md`](../phases/gdpr-portable-bundle-spec.md) — Lossless GDPR portable archive (`.json` / `.csv` / `.db`) & schema-independent ledger restore.

> **Note for Claude:** Authored during your credit pause on `feat/track-ux-step4`. Do not execute these architectural tracks until Track UX (`UX-4` + `UX-5`) merges to `main` and Justin assigns the next spec.

---

## Executive Summary: Where Bucktracker Stands Today

Bucktracker has crossed the threshold from "toy prototype" into a genuine software system (~12,500 LOC across `src/` + `test/`, 594+ tests, strict zero-float money, WAL snapshots, CSP/CSRF hardening, bank import, zero-JS SVG reports, recurring sinking funds, and inline HTMX budgeting).

Because velocity has been so high over the past week, **organic friction has accumulated at the seams**:
1. **Live bugs & latent races caught in this audit:**
   - **Un-snapshotted 2-query `CorruptRow` HTTP 500 race** in `Db.Transaction.Query` (`Query.hs:35-76`) when called from `Db.Import.classifyDuplicates` (`Import.hs:62`) concurrently with `updateSpending` (`ON DELETE CASCADE`).
   - **7 completely unstyled CSS classes** emitted by views (`static/app.css` has zero rules for `.status-badge`, `.import-row-duplicate`, `.banner.warning`, `.avail-pill`, `.cover-drawer`, `.triage-bar`, `.activity-link`), plus an **`Escape` key bug in `static/app.js:281`** that slams every monthly spending `<details open>` table shut on `/reports`, and an **`inlineAssign` double-POST / stuck-blur bug** (`app.js:96-108`).
   - **Two lazy `(,)` tuple space leaks** in `Domain.Budget.bucketTx` (`Budget.hs:271`) and `Domain.Report.categoryRaw` (`Report.hs:294`) despite `StrictData`, plus an **$O(T \cdot C \log C)$ view bug** in `Api.View.Transactions` (`lines 191, 305, 309, 314`) that rebuilds `accountNameMap` and `categoryNameMap` inside every table row and split line.
   - **Redundant full-history DB scans:** Every page load re-queries all accounts and all historical transactions twice (`loadAccountsStripSnapshot`), and `POST /transactions/spending` runs **4 separate read-snapshot transactions** (folding full ledger history multiple times) after 1 write transaction.
   - **Unused `ReadTx` / `WriteTx` capability tokens** (`Db/Tx.hs:21-27` has zero callers!) and **2,500 re-prepared SQLite statements** on a single 500-row bank import (`Db/Import.hs:158-205`).
2. **Token-burn & readability tax:** Missing GHC extensions (`BlockArguments`, `LambdaCase`, `StandaloneDeriving`, `RecordWildCards`, `DuplicateRecordFields` in `Api.*`/`Db.*`, `PatternSynonyms`) and `"import" :> Raw` force Claude to write verbose boilerplate on every ticket.
3. **High-leverage product & UX frontier:** Adding **HTMX `Idiomorph` DOM morphing** (~4 KB), a **`⌘K` Command Palette**, **Category Goals**, **Configurable Rollover Algebra**, **Dutch banking polish (iDEAL/SEPA/Tikkie/Spaarpotjes + PSD2 sync)**, and a **Content-Negotiated JSON + MCP Plugin API** will elevate Bucktracker past YNAB and Actual Budget for personal daily use.

---

## 1. Extracting Repeated Logic & Eliminating Boilerplate

### 1.1 `src/Domain/**` Duplication Map
| Repeated Pattern | Exact Locations | Clean Helper / Replacement |
|---|---|---|
| Fixed-point cent/bp formatting & 4x `pad2` | `Domain/Money.hs:83-94`, `98-108`; `Domain/Types.hs:188-189`; `ImportSpec.hs:352` | Extract `formatScaled2 :: Int64 -> Text` + `Data.Text.justifyRight` (`text`). |
| Duplicate IBAN normalization | `Domain/Types.hs:358-359` vs `Domain/Account.hs:108-111` | Call `Domain.Types.normalizeIbanText` in `Domain.Account`; drop duplicate `Data.Char` imports. |
| Reinvented integer date parser | `Domain/Import/AbnTab.hs:98-108` (`textToInt` fold) vs `Domain/Parse.hs:54-61` | Reuse `Domain.Parse.parseStrictInt` (`1900..2200`, `1..12`, `1..31`). |
| Redundant month bounds guard | `Domain/Recurring.hs:154-155` (`m >= 1 && m <= 12` before `mkMonthOfYear`) | `bimap (const (InvalidAnchorMonth mAnchor)) ScheduleQuarterly (mkMonthOfYear m)`. |
| Duplicate text strip/control/length checks | `Domain/Validation.hs:29-36` (`nonEmptyName`) vs `42-48` (`validatePayee`) | Extract `validateBoundedText :: Text -> Int -> Text -> Either DomainError Text`. |
| 4x `isArchived*` predicates | `Account.hs:116`, `Category.hs:62, 107`, `Recurring.hs:239` | One polymorphic `isArchivedEntity :: HasField "archivedAt" a (Maybe UTCTime) => a -> Bool`. |
| 3x XML `<Amt Ccy="EUR">` + `CreditDebit` | `Domain/Import/Camt053.hs:147-154, 181-186, 244-249` | Extract `parseSignedEurElement :: Element -> Element -> Either ImportParseError Cents`. |
| 3x manual `Enum <-> Text` tables | `Domain/Types.hs:240-295` (`AccountType`, `TransactionStatus`, `RecurringCadence`) | Generic `boundedEnumFromText :: (Bounded a, Enum a) => (a -> Text) -> Text -> Maybe a`. |
| 20+ `mconcat (map f xs)` calls | `Transaction.hs:118`, `Budget.hs:210, 293`, `Report.hs:201, 232-236` | Replace with `foldMap f xs` (avoids intermediate list on `NonEmpty` in `Transaction.hs:118`). |
| Allocate-list-to-index-once in `cycleSlice` | `Domain/Recurring.hs:289-292` (`toList (splitEvenly ...) !! idx`) | Closed-form $O(1)$ zero-allocation `splitEvenlyAt :: Cents -> Int -> Int -> Cents`. |

### 1.2 `src/Db/**` Duplication & N+1 Query Map
| Issue | Exact Locations | Clean Helper / Fix |
|---|---|---|
| **5x copy-pasted active-category SQL** | `Db/Assignment.hs:57, 78, 115`; `Db/Transaction/Write.hs:381`; `Db/Recurring.hs:212` | Single `Db.Sql.requireActiveCategory :: WriteTx -> CategoryId -> ExceptT DomainError IO ()` using `SELECT 1 FROM categories WHERE id = ? AND archived_at IS NULL` (zero `UTCTime` parsing!). |
| **4x Archive / Unarchive SQL** | `Db/Account.hs:85, 94`; `Db/Category.hs:139, 164, 207, 261`; `Db/Recurring.hs:220, 244` | `Db.Sql.archiveById` / `unarchiveById` over table whitelist. |
| **48 LOC of newtype `ToField`/`FromField`** | `Db/Field.hs:32-79` (16 manual instances) | `StandaloneDeriving` + `DerivingVia` (`deriving via Int64 instance ToField AccountId`). |
| **4x transfer validation guards** | `Db/Transaction/Write.hs:249, 272, 294`; `Edit.hs:308` | Check once inside `insertTransferWithHashesE`; make `insertTransfer` delegate to `(Nothing, Nothing)`. |
| **2-statement `setTransactionCleared`** | `Db/Transaction/Edit.hs:70-76` (`SELECT` then `UPDATE`) | Single atomic SQL `UPDATE transactions SET status = CASE WHEN status = 'uncleared' THEN 'cleared' ELSE 'uncleared' END WHERE id = ? AND status != 'reconciled'`. |
| **500-row import = ~2,500 SQL queries** | `Db/Import.hs:158-205` (`traverse commitOneRow`) | Validate `targetAccount` once, load `Set CategoryId` & `Set ImportHash` once before loop, and batch inserts via `executeMany` / `withStatement`. |
| **Row-by-row split & assignment writes** | `Write.hs:209-213`, `Assignment.hs:75`, `Recurring.hs:262` | Use `Database.SQLite.Simple.executeMany`. |

### 1.3 `src/Api/**`, `src/Api/View/**` & `test/**` Duplication Map
1. **Eliminate Universal Double-Read (`loadAccountsStripSnapshot`):**
   - `Api/Budget.hs:404-405`, `Api/Recurring.hs:129-130`, `Api/Reports.hs:58-59`, `Api/Accounts.hs:236-237`, and `Api/Transactions.hs:562-564` all load `(accounts, allTxs)` in one snapshot and immediately run `db Db.loadAccountsStripSnapshot` in a second snapshot!
   - **Fix:** Make `buildAccountsStrip :: [Account] -> [Transaction] -> [AccountStripItem]` pure in `Domain.Account` (single $O(T + A \log A)$ pass via `IntMap`) and compute it from the already-loaded snapshot!
2. **Fix $O(T \cdot C \log C)$ Map Rebuilding in `Api.View.Transactions`:**
   - Bind `let accNames = accountNameMap accounts; catNames = categoryNameMap categories` **once** at the top of `transactionsTable` instead of rebuilding both `Map`s on every row and every split line (`Api/View/Transactions.hs:191, 305, 309, 314`), and replace the 6 private linear `groupNameFor`/`categoryNameFor` copies in `Budget`, `Categories`, `Reports`, and `Recurring` with `Api.View.Common.groupNameMap` (currently dead code!).
3. **Centralize Positive ID Parsers, `hxPostForm_`, and `Api.Nudge`:**
   - Move the 5 copies of `parseAccountId`/`parseCategoryId`/`parseCategoryGroupId` (`1 .. maxBound`) into `Api.Form`.
   - Add `hxPostForm_ :: CsrfToken -> Text -> Text -> [Attribute] -> Html () -> Html ()` in `Api.Html` (replacing ~25 verbose 6-attribute `csrfForm_` call sites and fixing forms that put `hxPost_` on `<button>` instead of `<form>`).
   - Extract shared `Api.Nudge` so `Api.Transactions` and `Api.Import` stop duplicating `paydayCtaFor` and `overspendingNudgeFor*`.
4. **Fix UTC vs. Local Midnight Test Flake (`test/Api/*Spec.hs`):**
   - Replace `utctDay <$> getCurrentTime` in `BudgetSpec`, `CategoriesSpec`, `TransactionsSpec`, and `AccountsSpec` with `Api.Monad.localToday` exported via `test/Api/Setup.hs`, plus deduplicate raw WAI request helpers between `SecuritySpec.hs` and `ImportSpec.hs`.

---

## 2. Performance Bottlenecks, Space Leaks & Future Profiling Strategy

### 2.1 Immediate Bottlenecks & Space Leaks Identified Static-First
Before even running a profiler, inspecting evaluation semantics and SQLite query plans surfaced **6 concrete O(N²) / memory bottlenecks**:
1. **Two Thunk/Space Leaks Under `StrictData`:**
   - `StrictData` only bangs fields of *module-declared* `data` types — **never standard `(a, b)` tuples!**
   - `Domain/Budget.hs:271` (`foldl' bucketTx (Map.empty, Map.empty) txs`) and `Domain/Report.hs:294` (`Map.fromListWith combine` over `(Cents, Cents)`) accumulate unevaluated thunks inside `(,)`. Replacing both with unpacked strict structs (`data SignSplit = SignSplit {-# UNPACK #-} !Cents {-# UNPACK #-} !Cents` and `data LedgerBuckets = LedgerBuckets !(IntMap Cents) !(IntMap Cents)`) drops tuple allocations and thunks to zero.
2. **Missing Composite Index `(account_id, date DESC, id DESC)` on `transactions` (`0001_initial.sql:66`):**
   - `listTransactionsForAccount` (`WHERE account_id = ? ORDER BY date, id`) currently triggers SQLite `USE TEMP B-TREE FOR ORDER BY` across 50k+ rows.
3. **Quadratic $O(R \times E)$ Duplicate Classification (`Db/Import.hs:62-95`):**
   - Linearly scans all `E` existing account transactions twice per imported row `R` (`1,000 × 50,000 = 50M` comparisons). Pre-indexing into `Set ImportHash` + `Map (Day, Cents) [(TransactionId, Text)]` makes it $O((E + R) \log E)$.
4. **Quadratic $O(M \times T)$ Cash-Flow Report (`Domain/Report.hs:374-401`):**
   - `buildCashFlowSeries` filters all `T` historical transactions once per month `M` (`120 × 100k = 12M` checks) instead of single-pass bucketing by `YearMonth` like `buildAccountSnapshots`.
5. **Full-History Materialization on Every Request:**
   - Every `/budget`, `/transactions`, `/reports`, `/recurring`, and `#accounts-strip` load pulls **every `Transaction` and `TransactionLine` since day 1** into Haskell heap.
   - **Two-Stage Solution (Preserving 100% Pure `Domain.Budget.rolloverMonths`):**
     - **Stage A (SQL Pre-Aggregation):** Query `SELECT year, month, category_id, SUM(amount)` (~4,800 rows for 10 years × 40 categories, whether you have 5k or 500k transactions!) and fold `rolloverMonths` over pre-summed monthly buckets, plus compute `AccountStripItem` balances via one `GROUP BY account_id` query!
     - **Stage B (`PRAGMA data_version` Generation Cache):** Cache the folded `[MonthlyBudget]` in an `IORef`/`TVar` keyed by `(processWriteSeq, PRAGMA data_version)` — an $O(1)$ (~50 µs) read hit that invalidates automatically even if an external `sqlite3` CLI modifies the DB!

### 2.2 Profiling & Benchmarking Architecture (`docs/phases/profiling-and-benchmarks-spec.md`)
1. **Always-Available GHC Eventlog (`-eventlog` in `package.yaml`):** Zero runtime cost unless invoked with `+RTS -l -T`; opens directly in **ThreadScope** / `ghc-events-analyze` to visualize Warp thread utilization, GC pause times, and custom `Debug.Trace.traceEventIO` markers around `Db.Tx` snapshots and `Domain.Budget.rolloverMonths`.
2. **Deterministic Allocation & Latency Suite (`tasty-bench`):** A `bucktracker-bench` target seeding synthetic 1-year (`2k` txs), 5-year (`15k` txs), and 10-year (`50k` txs) ledgers, asserting wall-clock (`< 5 ms` `/budget` render at 50k txs) and heap-allocation ceilings (`--stdev 5`) in CI.
3. **Cost-Centre Heap Profiling Recipe (`stack build --profile`):** Run `bucktracker-exe +RTS -p -hc -L64` against the 50k-tx benchmark script and convert `.hp` via `eventlog2html` into interactive flamegraphs and retainer bands.
4. **SQLite `EXPLAIN QUERY PLAN` Gate (`test/Db/QueryPlanSpec.hs`) + `BUCKTRACKER_SQL_TRACE`:** Automated Hspec test asserting zero `SCAN` or `USE TEMP B-TREE` on hot queries, plus an opt-in monotonic nanosecond query timer logging any SQL statement `> 5 ms` in dev.

---

## 3. SQL Migration Squash Blueprint (`migrations/0001_initial.sql`)

Squashing `0001`..`0006` + upcoming Track F (`forecast_*`), Track G (`payee_rules`), Goals, and `user_settings` into one baseline file right before you import your real personal ledger is **100% the right call**:
- **Eliminates all 10 `BEFORE INSERT/UPDATE` triggers in `0005`:** Those triggers existed *solely* because SQLite lacks `ALTER TABLE ADD CONSTRAINT CHECK (...)`. Folding them into native column/table `CHECK` constraints removes trigger execution overhead on every write and makes the DDL self-documenting.
- **Fixes 4 real schema defects found in `0001`..`0006`:**
  1. `0004` used 1-arg `trim(name)` (leaves `\t\n\r` unstripped!) and `AUTOINCREMENT` (`sqlite_sequence` write amplification).
  2. `0004`'s `idx_recurring_rules_active_cat (archived_at, target_category_id)` had its columns **backwards**, failing to index `FOREIGN KEY (target_category_id) REFERENCES categories(id)`!
  3. `accounts.iban` lacked both `CHECK` bounds and a partial `UNIQUE` index (`WHERE iban IS NOT NULL`), allowing two accounts to claim the same IBAN.
  4. `transactions.transfer_id` lacked `ON DELETE CASCADE`, and `kind = 'transfer'` allowed `amount = 0`.
- **Enables SQLite `STRICT` on every table** (preventing accidental float/text type-affinity bugs on integer cents) and **`WITHOUT ROWID` on `assignments` and `schema_migrations`**:
  - On `assignments`, `PRIMARY KEY (year, month, category_id) WITHOUT ROWID` drops the unused `id` column and collapses **3 B-trees + 2 triggers down to 1 single clustered B-tree** where an entire month's budget sits contiguously on one 4 KB page!
- **Future-Proofing Squash via Portable JSON Export/Import (§18):** Once our domain-level JSON archive (`--export-json` / `--import-json`) lands, you can *even* squash schemas in v2.0 *after* having years of real data without writing `ALTER TABLE` gymnastics!

Full DDL lives in [`docs/phases/schema-squash-v1-spec.md`](../phases/schema-squash-v1-spec.md).

---

## 4. Breaking Up Large Functions & Refining Module Topology

### 4.1 Function-Level Decomposition Targets
- **`Domain.Budget.rolloverMonths` (`Budget.hs:251-311`, 60 LOC):** Split into (1) `indexLedgerBuckets :: Set AccountId -> [Assignment] -> [Transaction] -> LedgerBuckets` and (2) pure Mealy step `stepMonthlyBudget :: [Category] -> LedgerBuckets -> RolloverCarryState -> YearMonth -> (RolloverCarryState, MonthlyBudget)` composed via `Data.Traversable.mapAccumL` (eliminating `reverse` and per-month `Map.fromList` rebuilds).
- **`Domain.Report.buildSpendingBreakdown` (`Report.hs:280-347`, 68 LOC):** Split into `accumulateCategorySignSplits`, `buildCategorySpendings`, and `groupCategorySpendings` (retaining `cat.groupId` directly instead of re-scanning `categories` in $O(|G|\cdot|C|^2)$).
- **`Db.Transaction.Edit.withReplaceable` (`Edit.hs:188-204`):** Replace CPS 4-callback nesting with a linear `loadModifiableTarget :: WriteTx -> TransactionId -> ExceptT DomainError IO (Maybe (Transaction, [Transaction]))` helper so `deleteTransaction`, `updateInflow`, `updateSpending`, and `updateTransfer` read top-to-bottom.
- **`Db.Backup.backupTo` (`Backup.hs:80-102`):** Replace 3-level nested `case` + 3 duplicate `removeFile tmpPath` calls with `bracketOnError` + `ExceptT BackupError IO`, and skip the 10ms per-chunk sleep during offline CLI `--backup` (5–10x faster CLI backups).

### 4.2 Module Topology & Breaking Circular-Import Workarounds

```mermaid
flowchart TD
    subgraph Api["src/Api/ (HTTP, Content Negotiation & Views)"]
        ApiRoutes["Api.{Budget,Transactions,Import,Reports,Recurring,Accounts,Settings}"]
        ApiForms["Api.{Form,Transactions.Form,Import.Form,Nudge}"]
        ApiViews["Api.View.{Common,Nudge,Budget,Transactions,Reports,Recurring,Import}"]
    end
    subgraph Store["src/Store/ & src/Db/ (Two-Tier Persistence)"]
        DbSnap["Tier 2: Db.Snapshot (DbConn -> Snapshot DTOs)"]
        DbPrim["Tier 1: Db.{Account,Category,Assignment,Transaction.*,Recurring} (ReadTx / WriteTx)"]
        DbSql["Db.{Sql,Tx,Field,Pool,Migrations,Backup}"]
    end
    subgraph Domain["src/Domain/ (100% Pure Algebraic Core)"]
        DomFeat["Domain.{Budget,Report,Recurring,Projection,Import.*}"]
        DomEntity["Domain.{Account,Category,Transaction,Validation,Error}"]
        DomBase["Domain.{Id,Calendar,Money,Percentage,Parse,Algebra}"]
    end

    ApiRoutes --> ApiForms
    ApiRoutes --> ApiViews
    ApiRoutes --> DbSnap
    DbSnap --> DbPrim
    DbPrim --> DbSql
    DbSnap --> DomFeat
    DbPrim --> DomEntity
    DomFeat --> DomEntity
    DomEntity --> DomBase
```

1. **Fix `Domain` Base Splits:**
   - Extract **`Domain.Id`** (all `*Id` newtypes) and **`Domain.Calendar`** (`YearMonth`, `Months`, `DayOfMonth`, `MonthOfYear`) from `Domain.Types` (370 LOC). This immediately fixes `Domain/Error.hs:7-10`, where `UnknownAccountId Int64` couldn't use `AccountId` due to an import cycle!
   - Extract **`Domain.Percentage`** (`BasisPoints`, `allocateBasisPoints`, `ratioBasisPoints`) out of `Domain.Report` (401 LOC), breaking the upside-down `Domain.Money -> Domain.Report` dependency (`Money.hs:23`).
2. **Fix the 6 Circular-Import Workarounds in `Db.*` via Two-Tier `ReadTx`/`WriteTx`:**
   - Today 6 files in `Db.*` apologize for cross-table raw SQL or Putting `loadAccountsStripSnapshot` in `Db.Transaction` to dodge module cycles, while `ReadTx`/`WriteTx` in `Db.Tx` sit completely unused!
   - **Solution:** Tier-1 table modules (`Db.Account`, `Db.Category`, `Db.Assignment`, `Db.Recurring`, `Db.Transaction.*`) take **`ReadTx` / `WriteTx`** (enforcing snapshot isolation at compile time and fixing the `classifyDuplicates` `CorruptRow` race!) and never import each other; Tier-2 **`Db.Snapshot`** opens `withReadTx` / `withWriteTxE` once on `DbConn` and composes Tier-1 calls cleanly!
3. **Decompose Large `Api.*` Modules & Kill `"import" :> Raw`:**
   - Split `Api.Transactions` (655 LOC) into `Api.Transactions` (~220 LOC) + `Api.Transactions.Form` (~180 LOC) + shared `Api.Nudge`.
   - Convert `Api.Import` (495 LOC) from raw WAI `"import" :> Raw` into normal typed Servant routes (`AppM` + a 25-line `MultipartForm` combinator reading the `Vault`-cached upload) + `Api.Import.Form`.
   - Split `Api.View.Budget` (495 LOC) into `Api.View.Budget` (~230 LOC) + `Api.View.Nudge` + parameterized entity action buttons.

---

## 5. Modern GHC Extensions & Re-Evaluating `TemplateHaskell`

### 5.1 Extensions to Enable Globally in `package.yaml` (and `.hlint.yaml`)
| Extension | What Our Code Currently Suffers Without It | Concrete Win |
|---|---|---|
| **`BlockArguments`** | `$ do` and `$ \conn -> do` on hundreds of Lucid & `runConnMutation` lines (`Api.View.Budget:272` hanging `$ do`) | `div_ [class_ "card"] do ...` and `runConnMutation render do ...` — immediate visual de-nesting across all 24 `Api` modules and specs. |
| **`LambdaCase`** | Single-use `err -> case err of` / `rows <- query ...; case rows of` (~40 sites; `domainErrorText` repeated 26x in `Api/Error.hs`) | `domainErrorText = \case ...` and `query ... >>= \case ...`. |
| **`MultiWayIf`** + **`ViewPatterns`** | Nested `if / else if / case` chains in `Domain/Money.hs:36-50` & `AbnTab.hs:131-179` | Clean guard tables without dummy helper functions. |
| **`StandaloneDeriving`** (+ `DerivingVia` / `GeneralizedNewtypeDeriving`) | 48 lines of manual `ToField`/`FromField` in `Db/Field.hs` + 30 lines of `FromHttpApiData`/`ToHttpApiData` in `Api/Form.hs` + manual `Cents` `Semigroup` | One-line `deriving via Int64 instance ToField AccountId` and `deriving (Semigroup, Monoid) via Sum Int64`. |
| **`PatternSynonyms`** (`{-# COMPLETE #-}`) | Verbose `positiveCentsToCents` / `dayOfMonthToInt` / `monthOfYearToInt` calls everywhere | Safe **unidirectional** read-only patterns (`pattern PosCents c <- PositiveCents c`) that allow pattern matching while keeping constructors unexported! |
| **`RecordWildCards`** (+ `NamedFieldPuns`) | 8–10 positional-argument walls in `transactionsContent`, `reportsContent`, `budgetContent` (including adjacent `[Transaction] -> [Transaction]`!) | Pass typed `*PageView` records and unpack via `transactionsContent TransactionsPageView {..}`. |
| **`DuplicateRecordFields` + `NoFieldSelectors`** (extend to `Api.*` & `Db.*`) | Apology comments & prefix soup: `groupReturnMonth`/`renameReturnMonth`, `rfName`/`frfMonth`, `criDay`, `trAmount`, `tfAccount` | Uniform `form.returnMonth`, `row.day`, `filters.account` everywhere. |
| **`FunctionalDependencies`** | Per-type `accountNameMap`/`categoryNameMap`/`groupNameMap` & `find ((== id) . (.id))` | `class HasId a id \| a -> id` + generic `indexById :: (Ord id, HasId a id) => [a] -> Map id a`. |

*(Note: Once Stackage LTS moves to **GHC 9.12**, enable **`MultilineStrings`** (`"""..."""`) to eliminate all `\n\ ... \` SQL multi-line escapes natively!)*

### 5.2 Pragmatic Ruling on `TemplateHaskell` & `QuasiQuotes`
You checked openness to lifting the repo-wide TH ban where ergonomics are massive. Here is the architectural surgical scalpel — **keep `Domain.*` and `Api.*` 100% Zero-TH** (for instant `-fast` compile times and clean types), and **allow scoped `QuasiQuotes` / `TemplateHaskell` in just 3 isolated places**:
1. **`src/Infra/EmbeddedAssets.hs` (`file-embed`) — HUGE DEPLOYMENT WIN:** Embeds `migrations/*.sql` and minified `static/*` directly into `bucktracker-exe` at compile time (falling back to live filesystem in dev mode when `BUCKTRACKER_DEV_ASSETS=1`). Your single `bucktracker.exe` binary now runs from **any directory or machine** with zero external `Paths_bucktracker` data-files dependency, AND computes compile-time SHA-256 asset ETags/URLs for free!
2. **`src/Db/**` (`QuasiQuotes` via `Database.SQLite.Simple.QQ.sql` — already installed!):** Eliminates fragile `"\n\ ... \"` backslash SQL strings today on GHC 9.10 with zero new dependencies until GHC 9.12's `MultilineStrings` arrives.
3. **`test/**` (`refined` / compile-time smart literals, optional):** Replaces 25+ `case mkYearMonth 2026 11 of Right ym -> ...` boilerplate wrappers in unit tests.
- **Where we still say NO to TH:** `lens` TH (we have `OverloadedRecordDot` + `optics-core`), `persistent`/`beam` ORMs, and `aeson` `deriveJSON` (`DerivingVia` + `autodocodec` gives zero-TH JSON **and** OpenAPI 3.1 schemas simultaneously!).

---

## 6. "Cool Math" & Higher-Level Concepts Worth Embracing

Because this is our personal flagship, we get to replace ad-hoc `if x < 0` bookkeeping with genuine **abstract algebra** that makes whole bug classes impossible and shrinks code at the same time:

1. **Lattice-Ordered Abelian Group ($\ell$-Group / Riesz Space) & Jordan Decomposition (`Domain.Algebra`):**
   - `Cents` is an ordered Abelian group $(\mathbb{Z}, +, 0, -, \le)$ (`groups` package: `(~~)` group subtraction replaces clunky `<> negateCents (...)`), and `PositiveCents` is its strict positive cone $G_{>0}$ (a `Semigroup` deliberately without `Monoid`!).
   - Every element $x \in G$ has a **unique orthogonal Jordan decomposition** into positive part $x^+ = x \vee 0$ and negative part $x^- = x \wedge 0$ such that:
     $$x^+ \ge 0, \qquad x^- \le 0, \qquad x^+ + x^- = x$$
   - **Three separate modules in Bucktracker today are secretly computing this exact identity:**
     1. `rolloverCategoryMonth` (`Budget.hs:99-104`): $(x^+, x^-)$ = `(carry, rtaAdjustment)`. Invariant 4 is literally $x^+ + x^- = x$!
     2. `buildNetWorthSeries` (`Report.hs:232-235`): $(\sum b_i^+, \sum b_i^-)$ = `(totalAssets, totalDebts)`. Invariant R-2 is linearity of summation over $x_i^+ + x_i^-$!
     3. `buildSpendingBreakdown` (`Report.hs:297-300`): `(amt ∧ 0, amt ∨ 0)` = `(grossOutflow, refunds)`.
   - Pairing this with **Monus** ($a \mathbin{\dot{-}} b = (a - b)^+$) and **Join-Semilattice** funding ($a' = a \vee \text{target}$, proving idempotency $(a \vee t) \vee t = a \vee t$ by lattice axioms!) turns accounting rules into one-line theorems.
2. **Torsors / Principal Homogeneous Spaces (`torsor` package):**
   - A **balance** at a point in time (`€1,250.00` on Nov 30) and a **cash flow / delta** (`-€40.00` groceries) have the same dimension, just like `UTCTime` vs `NominalDiffTime` or points vs vectors in affine geometry! Adding two *balances* from consecutive months on the same account is nonsensical; subtracting two balances yields a `Delta` (`Cents`), and translating a `Balance` by a `Cents` delta yields a new `Balance` (`Torsor Balance Cents`).
   - Likewise, `Torsor YearMonth Months` (packed into a single `Int`: `12 * y + (m - 1)`) gives $O(1)$ `addMonths` / `diffMonths` across multi-year cadences and forecast horizons!
3. **Augmentation Ideal $\ker(\varepsilon : \mathbb{Z}[X] \to \mathbb{Z})$ (Zero-Sum Dipoles):**
   - Account transfers (`mkTransferPair`) and envelope moves (`planMoveMoney (MoveFromCategory src) dst amt`) are both generators $m \cdot (e_{\text{dst}} - e_{\text{src}})$ of the augmentation ideal (the kernel of the sum homomorphism $\varepsilon(\sum c_x e_x) = \sum c_x = 0$). Modeling ledger mutations via a `ZeroSum k` constructor guarantees by type that neither transfers nor category-to-category moves can ever create or destroy a cent!
4. **Graded Modules for Multi-Currency & Investments ($\bigoplus_{a \in \text{Asset}} \mathbb{Z}_a$):**
   - When adding multi-currency (`USD`, `GBP`, `JPY`) and ETF shares, amounts live in a currency-indexed graded Abelian group (`Map AssetCode MinorUnits`), preventing `EUR + USD` without an explicit `FxRate` homomorphism while preserving exact integer conservation per asset!
5. **Applicative & Selective Error Accumulation (`validation-selective`):**
   - Replaces fail-on-first-error `Either` in multi-field forms and 500-row bank imports with `Validation (NonEmpty err) a`, surfacing *every* invalid field or row in one pass!

---

## 7. Curated Third-Party Library Recommendations (`lts-24.68`)

Your binary is 50 MB on Windows primarily due to static Win32/RTS/GMP/SQLite linking (adding `-split-sections` in release builds actually *shrinks* it!). Adding pure Haskell libraries from `lts-24.68` adds kilobytes while deleting hundreds of lines of hand-rolled code:

| Library | Already in `lts-24.68`? | What It Replaces / Unlocks | Verdict |
|---|:---:|---|---|
| **`Text.XML.Cursor` (`xml-conduit`)** | **Already in `package.yaml`!** | Deletes hand-rolled XML tree walkers in `Domain/Import/Camt053.hs:261-286`. | **Use immediately** |
| **`Data.IntMap.Strict` / `IntSet` (`containers`)** | **Already in `package.yaml`!** | Replaces boxed `Map AccountId` / `Map CategoryId` / `Map TransactionId` across 20+ sites. | **Use immediately** |
| **`optparse-applicative`** | Yes | Replaces fragile `case getArgs` in `app/Main.hs`; adds `--help`, `--version`, `--port`, `--db-path`, `--export-json`, `--mcp`. | **High priority** |
| **`aeson` + `autodocodec` (+ `autodocodec-openapi3`)** | Yes (or 1 light extra-dep) | Single declarative codec per DTO derives `ToJSON`, `FromJSON`, **and** a live `/api/v1/openapi.json` spec with **zero TemplateHaskell** and zero drift! | **Top pick for JSON API** |
| **`groups` + `torsor`** | Yes | Formalizes `Cents` Abelian group (`~~`) and `YearMonth` / `Balance` torsors (`base`-only footprint). | **Adopt** |
| **`validation-selective`** | Yes | Accumulates all form & import errors simultaneously (`Validation (NonEmpty e)`). | **Adopt** |
| **`megaparsec` + `cassava`** | Yes | `megaparsec` cleans up `Domain.Money` & `AbnTab` mainframe `.TAB` parsing; `cassava` handles RFC 4180 CSV imports/exports (ING, Rabobank, Bunq, YNAB) cleanly. | **Adopt for Track G** |
| **`base16-bytestring`** | Yes | Replaces `[Word8] -> [[Char]]` hex encoding in `Domain.Import.sha256Hex` with 1 flat C buffer pass. | **Adopt** |
| **`file-embed`** | Yes (scoped TH) | Optional single-file portable `.exe` bundling `migrations/` + `static/`. | **Adopt in `Infra.EmbeddedAssets`** |
| **`fast-logger`** | **Already transitive via Warp!** | Zero-allocation thread-safe structured JSON request/error logging (`Track H`). | **Adopt** |
| **`tasty-bench`** | Yes (benchmark-only) | Lightweight (`base`-only!) deterministic CPU + memory allocation regression benchmarks. | **Adopt in `benchmarks:`** |

---

## 8. GHC Compiler Pragmas & Build Optimization

1. **`{-# INLINE #-}` & `{-# INLINABLE #-}`:** Currently **zero** `INLINE` pragmas exist in `src/Domain/**`. Add `{-# INLINE #-}` on `Cents` group ops (`<>`, `mempty`, `negateCents`, `scaleCents`, `jordanSplit`, `monus`, `splitEvenlyAt`), packed `YearMonth` ops, and all 30 `HasField.getField` methods; add `{-# INLINABLE #-}` on `allocateBasisPoints` so GHC specializes `CategoryId` and `CategoryGroupId` loops without dictionary dispatch.
2. **Unboxed Keys & Packed `YearMonth`:**
   - Change `data YearMonth = YearMonth Int Int` (2 words + constructor = 24 bytes) to `newtype YearMonth = YearMonth Int` (`year * 12 + (month - 1)`, **0 bytes wrapper overhead**, 1 register!). `.year` (`quot 12`) and `.month` (`rem 12 + 1`) stay identical via `HasField`!
   - Wrap `IntMap` in a phantom `newtype IdMap id v = IdMap (IntMap v)` so `AccountId`, `CategoryId`, `TransactionId`, and `YearMonth` keys unbox straight into PATRICIA tries.
3. **Production Executable Flags (`package.yaml` release vs `--fast` dev):**
   - Keep `stack test --fast` (`-O0`) fast for Claude's inner loop!
   - For release builds (`stack build`), configure `-O2 -flate-dmd-anal -fspec-constr -split-sections -eventlog -with-rtsopts="-N -T -A32m -qn4"`:
     - `-A32m` (32 MB nursery vs GHC's tiny 1 MB default!) cuts minor GC pauses during bank imports and full-history folds by **5–10x** on modern desktop RAM!
     - `-split-sections` lets the linker dead-strip unused symbols from dependencies, noticeably trimming binary size.

---

## 9. Static Asset Minification, Frontend Pipeline & Highest-ROI UX Upgrades

### 9.1 Static Asset Minification & Wire Compression
- Today `static/` totals **238 KB** (`pico.min.css` 83 KB, `alpine-csp.min.js` 72 KB, `htmx.min.js` 50 KB, unminified `app.css` 18.4 KB, unminified `app.js` 13.7 KB), served **uncompressed** with `Cache-Control: no-cache` (5 round-trips on every full page navigation).
- **Three-part asset upgrade (included in [`codebase-modernization-spec.md`](../phases/codebase-modernization-spec.md)):**
  1. **Add `esbuild` + `lightningcss` build step (`frontend/` -> `static/dist/`):** Lets us author modular, type-checked **TypeScript** (`frontend/ts/*.ts` — catching DOM/dataset/Alpine CSP bugs at compile time!) and modular **CSS** (`frontend/css/*.css`), bundling & minifying into `static/app.min.js` (~6 KB) and `static/app.min.css` (~10 KB). (`esbuild` runs in **~15 ms**!)
  2. **Content-Hashed Immutable Caching (`?v=<sha256-8>`):** Hash each static asset once at boot via `cryptohash-sha256` on `AppEnv`, render `/static/pico.min.css?v=a1b2c3d4`, and serve `?v=` requests with `Cache-Control: public, max-age=31536000, immutable` -> **0 network revalidation requests** after first load!
  3. **Enable `wai-extra` `gzip` Middleware (`package.yaml` already depends on `wai-extra`!):** Compresses HTML fragments and static assets from **238 KB → ~52 KB** over the wire in 1 line of Haskell!

### 9.2 "If You Could Introduce Any Tool/Dependency for Free, Which Gives the Most UX Bang for Buck?"

Here is the ranked Top 4 — and because you're open to a fast build step, **we can adopt #1 + #2 together in under 15 KB of client code**:

1. **🥇 #1 Bang-for-Buck Winner: `Idiomorph` (`htmx-ext-idiomorph`, 4 KB) + Native HTML `Popover` / CSS Anchor Positioning**
   - **Why it transforms how Bucktracker feels:** Right now every HTMX action does `hx-swap="outerHTML"` on `#budget-content` or `#transactions-content`, destroying and recreating the entire table DOM. Reordering a category slams `<details class="manage-categories-drawer">` shut; clearing a transaction jumps scroll position and loses keyboard focus; opening `.cover-drawer` or `.rename-toggle` stretches table column widths!
   - Dropping in **`Idiomorph`** (`hx-ext="morph" hx-swap="morph:outerHTML"`) diffs the server's new HTML against the live DOM in <1 ms: **drawers stay open across multi-step edits, scroll & focus never jump, CSS transitions animate balance pills smoothly**, and switching inline cell menus (`.cover-drawer`, `.rename-toggle`, `.strip-reconcile-drawer`) to native HTML `popover` + CSS Anchor Positioning floats them cleanly above table cells like Linear/Figma with zero layout shift!
2. **🥈 #2 Bang-for-Buck Winner: Global `⌘K` / `Ctrl+K` Command Palette + Spreadsheet Arrow/Enter Navigation on `/budget`**
   - Built in ~120 lines of CSP-safe TypeScript compiled via `esbuild`:
     - Press `⌘K` anywhere to jump to any month (`"nov 25"`), filter to any account/category (`"groceries"`), trigger `"New Expense"`, `"Cover Overspent"`, `"Fund Recurring"`, or `"Toggle Dark/Light Theme"`.
     - On `/budget`, press `Enter` / `↓` / `↑` inside an `Assigned` cell to save and move directly to the next category row's `Assigned` cell — turning monthly budgeting of 30 categories from 60 mouse clicks into 20 seconds of pure keyboard flow!
3. **🥉 #3 Bang-for-Buck Winner: Interactive Zero-Canvas SVG Crosshair & Scrubbing on `/reports` & `/forecast`**
   - Keep server-rendered `Api.Svg` (zero Chart.js 200 KB bloat!), enhanced with a 50-line TypeScript hover/keyboard scrubber reading `data-month` / `data-net-worth` / `data-assets` / `data-debts` off `<g class="chart-point" tabindex="0">` nodes into a live header readout card!
4. **🏅 #4 Bang-for-Buck Winner (Data): PSD2 Open Banking Sync (`GoCardless` / `Enable Banking`) + Local MCP Server (`--mcp`)**
   - One-click `"Sync Bank Now"` pulling ABN AMRO / ING / Rabobank / Bunq transactions straight into `/import/preview` via existing `ImportHash` dedup, plus asking Antigravity / Claude *"Why did our grocery spending spike in November and how can we fund December's holiday envelope?"* over `bucktracker-exe --mcp`!

---

## 10. Content-Negotiated API (`HTML` + `JSON`) & Safe Third-Party Plugin Surface

### 10.1 Making Servant Routes Return-Type Agnostic (`Accept: text/html` vs `application/json`)
Today handlers return `AppM (Html ())`, trapping data inside rendered HTML strings. By introducing **`PageResponse a`** + **`Servant.API.Generic` (`NamedRoutes`)** + **`UVerb`**:
```haskell
data PageResponse a = PageResponse
  { csrf       :: CsrfToken          -- Used ONLY by MimeRender HTML; omitted from ToJSON!
  , renderMode :: RenderMode         -- FullPage | HxFragment | HxStripOnly | HxQuickAdd
  , strip      :: [AccountStripItem]
  , flash      :: Maybe FlashBanner
  , payload    :: a                  -- Pure typed DTO (e.g. BudgetPage, TransactionsPage)
  }
```
- `Get '[HTML, JSON] (PageResponse BudgetPage)` serves **server-rendered Lucid HTML** to browsers/HTMX and **structured JSON** (via `autodocodec` + `aeson`) to `Accept: application/json` clients from the **exact same handler**!
- **Fixing Error Status Codes for Both Worlds:** Updating `<meta name="htmx-config">` to swap `422 Unprocessable Entity` (`responseHandling`) lets failed mutations return an honest **`422`** via Servant `UVerb` (`Union '[WithStatus 200 (PageResponse a), WithStatus 422 (PageResponse a)]`) — HTMX swaps the HTML error banner cleanly, while JSON clients get a real HTTP `422` `{ "error": { "code": "...", "message": "..." } }` instead of a lying `200 OK`!

### 10.2 Safe, Easy-to-Write Plugin API (`/api/v1/*`, Webhooks & `--mcp`)
While content negotiation on UI routes is awesome for read models and testing, **third-party plugins** (bank sync scripts, iOS Shortcuts, Raycast, Google Sheets sync, AI agents, Telegram bots) deserve a clean, stable **`/api/v1/*`** contract backed by the exact same pure domain/store functions:
1. **Scoped Personal Access Tokens (`bt_pat_<random>` hashed with SHA-256 in `api_tokens`):**
   - `Authorization: Bearer bt_pat_...` bypasses browser cookie CSRF in `Api.Middleware` (Bearer headers are immune to ambient browser CSRF) while enforcing fine-grained scopes:
     - `read:ledger` — read accounts, balances, categories, monthly budgets, reports, forecast, OpenAPI schema (`/api/v1/openapi.json`).
     - `write:transactions` — quick-add expense/inflow/transfer from CLI / Raycast / iOS Shortcuts (**requires `Idempotency-Key` or auto-computed hash**, never modifies `Reconciled` rows!).
     - `write:import` — push bank statement batches (`POST /api/v1/import/transactions`) into an **Import Staging Queue** (or auto-categorize via `payee_rules` with `Uncleared` status) so a buggy scraper can *never* silently corrupt reconciled balances!
     - `write:budget` — move money / assign envelopes (for payday scripts or AI copilot with user confirmation).
2. **Outbound Signed Webhooks (`webhooks` table):**
   - Emit HMAC-SHA256 signed JSON payloads (`budget.category_overspent`, `budget.low_envelope`, `ledger.inflow_received`, `import.staged_rows_ready`) to local/self-hosted n8n, Home Assistant, Telegram, or Signal bridges!
3. **Built-in MCP Server Mode (`bucktracker-exe --mcp`):**
   - Speaks JSON-RPC over `stdio` exposing read tools (`get_budget_month`, `search_transactions`, `get_spending_report`, `simulate_forecast`) and guarded write tools (`stage_transaction`, `propose_move_money`, `suggest_payee_rules`) directly to Antigravity or Claude Desktop!

Full design in [`docs/phases/track-api-json-plugins-spec.md`](../phases/track-api-json-plugins-spec.md).

---

## 11. User-Controlled Settings & Configurable Domain Rollover Algebra

Separating **User Preferences** (presentation) from **Ledger Policy** (accounting rules) gives full customization without muddying pure domain invariants:

1. **UI & Presentation Settings:**
   - **Theme & Accent Palette:** `system | light | dark` + curated semantic palettes (`Default Slate`, `Emerald Ledger`, `Nordic Frost`, `Warm Paper`, `High Contrast`) implemented purely via CSS custom properties (`data-theme`, `data-accent`, `data-density="compact|comfortable"` on `<html>` — zero inline styles, 100% strict CSP!).
   - **Formatting:** Number format (`1.234,56` NL/EU vs `1,234.56` Anglo), date display, default landing page (`/budget` vs `/transactions`).
2. **Configurable Rollover Algebra (`RolloverPolicy` — Global Default + Optional Per-Category Override!):**
   - Different envelopes genuinely have different real-world financial physics! Look how cleanly all three classic philosophies unify into one **parametric conservation law**:
     - **`StrictRtaReset` (nYNAB default):** Positive carries in category; negative resets to `0` and deducts shortfall from next month's `Ready to Assign`: `(carry = x⁺, rtaAdj = x⁻)`.
     - **`CarryCategoryDebt` (YNAB4 "Red Arrow Right"):** Both positive *and* negative balances carry forward inside the category (`carry = x, rtaAdj = 0`)! Essential for **reimbursable expenses** (work travel, shared Tikkie dinners, health-insurance claims due next month) where deducting from RTA falsely Punishes next month's salary when a reimbursement is already on the way!
     - **`SweepSurplusToRta` / `CapCarryAt cap` (Zero-Sum Monthly Reset):** Unused positive surplus (or anything above `cap`) sweeps back into next month's `Ready to Assign` (`carry = min cap x⁺, rtaAdj = x⁻ + (x⁺ - min cap x⁺)`) — ideal for discretionary envelopes like *Dining Out* or *Coffee* where you don't want unspent budget snowballing!
   - **Universal Theorem (Holds for ALL combinations of per-category policies!):**
     $$\forall \text{policy } P, \forall x \in \text{Cents}: \quad \text{carry}_P(x) + \text{rtaAdj}_P(x) = x$$
     Because every policy satisfies $\text{carry}_P(x) + \text{rtaAdj}_P(x) = x$, **Invariant 1 (`sum(onBudgetAccounts) == sum(available) + RTA`) holds identically across every month without changing a single line of `budgetBalancesAccounts`!** *(With a clear UI indicator when total `CarryCategoryDebt < 0` exceeds cash reserves so overdraft risk is never hidden.)*

Full spec in [`docs/phases/track-settings-and-budget-algebra-spec.md`](../phases/track-settings-and-budget-algebra-spec.md).

---

## 12. Competitor Feature Gap Matrix (vs. YNAB, Actual Budget, Monarch, Copilot, Lunch Money)

| Capability | YNAB | Actual | Copilot / Monarch | Bucktracker Today | Recommended Priority & Bucktracker Edge |
|---|:---:|:---:|:---:|:---:|---|
| **Zero-float integer conservation + formal QuickCheck proofs** | Partial | Yes | No | **Yes (Best-in-class)** | Keep as core differentiator. |
| **Offline-first local speed (<2 ms) & strict CSP** | No (Cloud) | Yes | No (Cloud) | **Yes (Best-in-class)** | Enhance with `Idiomorph` + `⌘K`. |
| **Category Goals / Targets** (`Monthly`, `By Date`, `Balance Cap`) | Yes | Templates | Yes | Recurring bills only | **P1 (`track-settings-and-budget-algebra-spec.md`)** — huge daily budgeting aid. |
| **Configurable Rollover ("Red Arrow Right" + Surplus Cap)** | Removed! | Yes | Partial | Strict RTA only | **P1 (`track-settings-and-budget-algebra-spec.md`)** — YNAB users' #1 missed feature! |
| **Dutch / EU Banking Intelligence** (iDEAL/SEPA merchant cleanup, Tikkie reimbursements, *Spaarpotjes*, ING/Rabo/Bunq) | Weak | Weak | US-only | ABN AMRO CAMT/.TAB | **P1 (Track G + Dutch parser pack)** — Massive personal daily-driver win! |
| **Credit-Card Payment Envelope Mechanics** (auto-reserve cash on card swipe for monthly direct debit) | Yes | Partial | No | Manual transfer | **P2 (`track-settings-and-budget-algebra-spec.md`)** — Essential if using ICS/Amex credit cards. |
| **Undo / Redo (`Ctrl+Z`) & Mutation Audit Log** | Web only | Yes | No | No | **P2** — Append-only `undo_log` stack makes inline budgeting fearless. |
| **Automated PSD2 Bank Sync** (GoCardless / Enable Banking) | Yes (paid) | Yes | Yes (Plaid) | Manual upload | **P2** — Plugs straight into `/api/v1/import/transactions`! |
| **Multi-Currency Accounts & Travel FX** | No! (1 ccy/budget) | No! | Partial | EUR only | **P3** — Graded currency amounts + EUR valuation beats YNAB & Actual! |
| **Investment / Portfolio Tracking** (DEGIRO / Meesman snapshots + market gain vs cash contribution split) | Tracking only | Tracking only | Yes | Basic Tracking | **P3** — Add `ValuationAdjustment` tx kind on Tracking accounts so market gains don't fake cash flow! |
| **Receipt / Invoice Attachments** | No | No | Yes | No | **P4** — Local content-addressed blobs (`sha256`). |

---

## 13. Concurrency, Parallelisation & Microservices: Honest Systems Verdict

1. **Do NOT split Bucktracker into Microservices:**
   - Envelope budgeting has a **global synchronous conservation invariant** (`sum(onBudgetAccounts) == sum(available) + RTA`). Splitting `Accounts`, `Transactions`, and `Budget` into separate services replaces a `20 µs` ACID `BEGIN IMMEDIATE` SQLite transaction with distributed sagas, eventual-consistency drift, network serialization, and ops pain.
   - Even if Bucktracker grows into a public multi-user SaaS (`Track I`), a **single Haskell modular monolith** (`Store.Ledger.LedgerStore` + `hasql` against PostgreSQL 17) easily serves **5,000+ req/sec** and thousands of households on one 2-vCPU machine.
2. **Do NOT run parallel SQLite queries inside a single HTTP request:**
   - Checking out 2–3 pool connections via `concurrently` inside one handler breaks single-snapshot WAL read consistency (`BEGIN DEFERRED` is per-connection!) and risks deadlocking the 4-connection pool under load.
3. **Where Concurrency & Parallelism DO Belong:**
   - **Cross-request WAL Read Concurrency:** Already enabled (`1 writer + N non-blocking WAL readers`, `PRAGMA cache_size = -16000`).
   - **In-Process Background Workers (`Control.Concurrent.Async.withAsync` bracketed in `Main.hs`):**
     1. Outbound webhook delivery worker (bounded `TBQueue` + exponential backoff so HTTP POSTs never slow down UI mutations).
     2. Scheduled daily verified SQLite backup fiber (sharing `mkSerializedBackupAction`'s `MVar`).
     3. Optional scheduled PSD2 bank-sync poller staging new rows into `/import`.
   - **Pure CPU Data-Parallelism (`Control.Parallel.Strategies.parMap rdeepseq`):**
     - Future **Monte Carlo retirement / inflation simulations** on `/forecast` (e.g. running 1,000 30-year stochastic return paths across `-N` CPU cores in ~8 ms purely in `Domain.Projection`!).

---

## 14. Portable Data Export & GDPR Compliance (`docs/phases/gdpr-portable-bundle-spec.md`)

Allowing users to export (and re-import!) 100% of their data in open, documented formats serves **three goals at once**:
1. **Zero Lock-In & Personal Peace of Mind:** Your financial life is never trapped in an opaque format; human-readable `.csv` + lossless `.json` + verified `.db` snapshot can be archived anywhere.
2. **GDPR Compliance Out-of-the-Box (Track I Readiness):** Satisfies **GDPR Art. 20 (Right to Data Portability)** via structured machine-readable JSON/CSV export and **GDPR Art. 17 (Right to Erasure)** via cryptographic wipe / `ON DELETE CASCADE` ledger deletion + zero-PII logs.
3. **Zero-Pain Schema Squash Migration:** Exporting a ledger to canonical `bucktracker-archive-v1.json`, resetting the SQLite schema to a squashed `0001_initial.sql`, and running `bucktracker-exe --import-archive` restores 100% of domain entities while re-verifying every smart constructor and ledger conservation invariant!

---

## 15. Recommended Execution Order After Claude Wakes Up Tomorrow

1. **Finish Track UX (`Step UX-4` + `UX4-01..06` pre-audit fixes + `Step UX-5` CSS/JS polish, folding in the 7 missing CSS classes & `app.js` Escape/Enter fixes).**
2. **Execute Codebase Modernization & Profiling Pass (`codebase-modernization-spec.md` + `profiling-and-benchmarks-spec.md`):** GHC extensions (`BlockArguments`, `LambdaCase`, `StandaloneDeriving`, `RecordWildCards`, `DuplicateRecordFields`), `Db` two-tier `ReadTx`/`WriteTx` fix (closing the `CorruptRow` race), space-leak fixes, `Idiomorph` + `⌘K` + `esbuild`/`lightningcss` + `gzip`, and `tasty-bench` / `QueryPlanSpec`.
3. **Ship Track F (`/forecast`), Track G (Search, `payee_rules`, Dutch bank CSV/CAMT pack), Settings & Budget Algebra (`track-settings-and-budget-algebra-spec.md`), and GDPR Portable Archive (`gdpr-portable-bundle-spec.md`).**
4. **Execute Canonical SQL Schema Squash (`schema-squash-v1-spec.md`)** — lock down the pristine single-file `STRICT` / `WITHOUT ROWID` v1 schema right before importing your real personal bank history!
5. **Ship Content-Negotiated JSON + `/api/v1` Plugin API & `--mcp` Server (`track-api-json-plugins-spec.md`)**, followed by Level 2 `LedgerStore` / Track H / Track I whenever you want self-hosted Docker or multi-user mode.

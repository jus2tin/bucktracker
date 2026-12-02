# Engineering Specification — Codebase Modernization, Algebraic Core, Two-Tier `Db` & Frontend UX Pipeline

- **Date:** 2026-12-02
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Execute **immediately after Track UX (`feat/track-ux-step4` + `Step UX-5`) merges to `main`**, ahead of Track F (`/forecast`), so every subsequent track inherits modern GHC ergonomics, zero `Db` snapshot races, `Idiomorph` DOM morphing, and the TypeScript/`esbuild` asset pipeline.
- **Parent Audit:** [`../reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](../reviews/2026-12-02-deep-maintenance-and-vision-audit.md)

> **Note for Claude:** Do NOT start this spec while finishing Track UX on `feat/track-ux-step4`. Execute in 4 atomic waves (`MOD-1`..`MOD-4`) once scheduled.

---

## 1. Approved Manifest, Extension & TemplateHaskell Policy Updates

### 1.1 `package.yaml` Extensions & Dependencies
1. **`default-extensions` additions** *(flag `.hlint.yaml` for Carbon sync in the same milestone)*:
   - `BlockArguments`
   - `LambdaCase`
   - `MultiWayIf`
   - `ViewPatterns`
   - `StandaloneDeriving`
   - `PatternSynonyms`
   - `RecordWildCards`
   - `FunctionalDependencies`
2. **Scoped `TemplateHaskell` / `QuasiQuotes` Allowance:**
   - Keep `src/Domain/**` and `src/Api/**` **100% Zero-TH**.
   - Permit `QuasiQuotes` (`Database.SQLite.Simple.QQ.sql`) inside `src/Db/**` to eliminate `\n\ ... \` SQL backslash strings.
   - Permit `TemplateHaskell` (`Data.FileEmbed.embedDir`) **solely** inside `src/Infra/EmbeddedAssets.hs` (if single-binary embedding is enabled) and `Refined.refineTH` inside `test/**` *(Carbon updates `.hlint.yaml` `within:` list accordingly)*.
3. **Approved `lts-24.68` Dependencies to Add:**
   - `library`: `groups`, `torsor`, `validation-selective`, `base16-bytestring`, `megaparsec`, `cassava`, `file-embed`
   - `bucktracker-exe`: `optparse-applicative`, `wai-extra` (`Network.Wai.Middleware.Gzip`)

---

## 2. Wave `MOD-1` — Pure Algebraic Core, Module Splits, Unboxing & Pragmas (`src/Domain/**`)

### 2.1 Structural Splits Fixing Layer Cycles
1. **`src/Domain/Id.hs`:** Move `AccountId`, `CategoryGroupId`, `CategoryId`, `TransactionId`, `TransferId`, `RecurringRuleId` (+ `class HasId a id | a -> id` and `newtype IdMap id v = IdMap (IntMap v)` / `newtype IdSet id = IdSet IntSet`).
   - Update `Domain.Error.UnknownAccountId` (`src/Domain/Error.hs:10`) from raw `Int64` to typed `AccountId`!
2. **`src/Domain/Calendar.hs`:**
   - Pack `YearMonth` into a single unboxed word:
     ```haskell
     newtype YearMonth = YearMonth Int
       deriving stock (Eq, Ord)
     ```
     encoding `year * 12 + (month - 1)` (preserving `[1900, 2200]` bounds in `mkYearMonth`, `.year` / `.month` via `{-# INLINE #-}` `HasField` instances, and read-only `pattern YearMonthV :: Int -> Int -> YearMonth` with `{-# COMPLETE YearMonthV #-}`).
   - Define `newtype Months = Months Int deriving (Eq, Ord, Show, Num) deriving (Semigroup, Monoid, Group, Abelian) via (Sum Int)` and implement `Torsor YearMonth Months` (`addMonths`, `diffMonths`).
3. **`src/Domain/Percentage.hs`:** Move `BasisPoints` (`deriving (Semigroup, Monoid, Group, Abelian) via (Sum Int64)`), `ratioBasisPoints`, and `allocateBasisPoints` (`{-# INLINABLE #-}`, using `IntSet` instead of `Set Int` at `Report.hs:126`) out of `Domain.Report`, breaking the inverted `Domain.Money -> Domain.Report` import (`src/Domain/Money.hs:23`).
4. **`src/Domain/Algebra.hs`:**
   - Implement `Group Cents` and `Abelian Cents` (`invert = negateCents`, `(~~)` subtraction) with `{-# INLINE #-}` on all primitives; derive `Semigroup` on `PositiveCents` via `Cents` (no `Monoid`) and expose read-only `pattern PosCents :: Cents -> PositiveCents`.
   - Export `jordanSplit :: Cents -> (Cents, Cents)` (`(max zeroCents x, min zeroCents x)`), `monus :: Cents -> Cents -> Cents` (`max zeroCents (a ~~ b)`), and zero-allocation closed-form `splitEvenlyAt :: Cents -> Int -> Int -> Cents` (replacing list allocation in `Domain.Recurring.monthlyAccrualForMonth`, `src/Domain/Recurring.hs:289-292`).
   - Export `newtype Balance = Balance Cents` with `Torsor Balance Cents` (`shiftBalance`, `diffBalance`).

### 2.2 Deduplication, Space-Leak Fixes & Parser Cleanups
1. **Fix both lazy-tuple space leaks:**
   - In `Domain.Budget.rolloverMonths` (`Budget.hs:271`), replace `(Map, Map)` accumulator and `reverse . foldl'` with strict unpacked `LedgerBuckets` (`IdMap` / `IntMap`) and `Data.Traversable.mapAccumL stepRollover` (keeping carry state in `IdMap CategoryId Cents` without per-month `Map.fromList` rebuilds).
   - In `Domain.Report.buildSpendingBreakdown` (`Report.hs:294`), replace `Map CategoryId (Cents, Cents)` with `IdMap CategoryId SignSplit` where `data SignSplit = SignSplit {-# UNPACK #-} !Cents {-# UNPACK #-} !Cents`, and retain `cat.groupId` directly (eliminating the $O(|G|\cdot|C|^2)$ `find` at `Report.hs:346`).
   - In `Domain.Report.buildCashFlowSeries` (`Report.hs:374-401`), bucket transactions by `YearMonth` in one $O(T)$ pass instead of scanning `txs` once per month ($O(M \times T)$).
2. **Eliminate pure duplicates:**
   - Unify `centsToEuroText` and `basisPointsToPercentText` (`Money.hs:83-108`) via `formatScaled2` + `Text.justifyRight`; deduplicate `Domain.Account` IBAN normalization; replace `AbnTab.dateFromDigitParts` (`AbnTab.hs:98-108`) with `Domain.Parse.parseStrictInt`; replace `Domain.Import.sha256Hex` (`Import.hs:130-140`) with `base16-bytestring`; replace custom XML walkers in `Camt053.hs:261-286` with `Text.XML.Cursor`; replace 20+ `mconcat (map ...)` calls with `foldMap`; and add `{-# INLINE getField #-}` on all `HasField` instances.
3. **Pure `buildAccountsStrip`:**
   - Move `AccountStripItem` and a single-pass $O(T + A \log A)$ `buildAccountsStrip :: [Account] -> [Transaction] -> [AccountStripItem]` into `Domain.Account` so `Api.*` never runs a second DB snapshot just to render `#accounts-strip`.

---

## 3. Wave `MOD-2` — Two-Tier `ReadTx`/`WriteTx` Persistence, Batch SQL & CLI (`src/Db/**`, `app/Main.hs`)

### 3.1 Two-Tier `Db.*` Topology (Closing `CorruptRow` Race & Import Cycles)
1. **Activate `ReadTx` & `WriteTx` (`src/Db/Tx.hs`):**
   - Tier-1 table modules (`Db.Account`, `Db.Category`, `Db.Assignment`, `Db.Recurring`, `Db.Transaction.{Row,Query,Write,Edit}`) accept `ReadTx` for reads and `WriteTx` for writes — **never** bare un-snapshotted `Connection` on multi-query reads!
   - This makes the un-snapshotted 2-query `CorruptRow` race in `Db.Import.classifyDuplicates -> Db.Transaction.Query.listTransactionsForAccount` (`Import.hs:62`, `Query.hs:35-42`) **impossible to compile**.
   - Fix `Db.Recurring.loadRecurringSnapshot` (`Recurring.hs:271-278`) so `listRecurringRules` runs inside the *same* `withReadTx` snapshot as `loadBudgetHistory`.
2. **Shared `src/Db/Sql.hs` Primitives & `StandaloneDeriving` `Db.Field`:**
   - Replace the 16 manual `ToField`/`FromField` instances in `Db.Field` (`lines 32-79`) with `StandaloneDeriving` + `DerivingVia` (`Int64` / `Text` / `AsTextEnum`).
   - Centralize `requireActiveCategory` (replacing all 5 copies across `Assignment.hs`, `Write.hs`, `Recurring.hs`), `queryScalar`, `queryExists`, and `archiveById`/`unarchiveById`.
   - Rewrite `setTransactionCleared` (`Edit.hs:70-76`) as a single `UPDATE ... CASE WHEN` SQL statement; rewrite `withReplaceable` (`Edit.hs:188-204`) as a flat `loadModifiableTarget` helper; rewrite `Db.Backup.backupTo` (`Backup.hs:80-102`) with `bracketOnError` + `ExceptT`, and pass `yieldMicros = 0` (`stepPages = 1000`) for offline CLI `--backup`.
3. **Eliminate N+1 Writes & Quadratic Import Lookups:**
   - Use `executeMany` in `insertSpendingRows`, `setAssignmentsBatchIfActive`, and `applyFundingPlan`.
   - In `Db.Import.commitImportBatch` (`Import.hs:158-205`): validate `targetAccountId` once, pre-fetch active `IdSet CategoryId` and existing `Set ImportHash` once per transaction, cutting ~1,500 redundant `SELECT`s per 500-row import.
   - In `Db.Import.classifyDuplicates` (`Import.hs:62-95`): pre-index existing transactions into `Set ImportHash` + `Map (Day, Cents) [(TransactionId, Text)]` ($O((E + R) \log E)$).
   - In `Db.Transaction.Row.fetchLinesGrouped` (`Row.hs:204-217`): omit `WHERE transaction_id IN (... WHERE 1 = 1)` on full reads, and build `IdMap TransactionId (NonEmpty TransactionLine)` in $O(L)$ via `NonEmpty.groupBy` + `IntMap.fromDistinctAscList`.
4. **`optparse-applicative` CLI & Graceful Shutdown (`app/Main.hs`):**
   - Parse CLI flags (`serve`, `--init-db`, `--integrity-check`, `--backup [DEST]`, `--port`, `--db-path`, `--version`, `--help`) **before** `loadConfig` so `--help` exits `0` cleanly regardless of env vars.
   - Configure Warp `setGracefulShutdownTimeout (Just 5)` and release RTS options (`-with-rtsopts="-N -T -A32m -qn4"`).

---

## 4. Wave `MOD-3` — Servant Modernization, Handler Deduplication & View Cleanup (`src/Api/**`, `test/Api/**`)

1. **Eliminate `"import" :> Raw` (`src/Api/Import.hs`):**
   - Replace raw WAI routing (`Import.hs:112-143`) with typed Servant routes (`GET /import`, `POST /import/preview` via a small `VaultMultipart` combinator reading `appMultipartVaultKey`, and `POST /import/commit` via standard `FormUrlEncoded`/`VaultMultipart`), running in `AppM`/`ConnM` and sharing `pageOrFragmentWithStrip`.
   - Extract `Api.Import.Form` and `Api.Transactions.Form` so `Api.Import` and `Api.Transactions` drop under ~220 LOC each.
2. **Adopt `Servant.API.Generic` (`NamedRoutes`) & Module-Wide `DuplicateRecordFields`:**
   - Convert `BudgetApi` (15 `:<|>` branches) and `TransactionsApi` (10 `:<|>` branches) to `NamedRoutes` records (`BudgetRoutes mode`, `TransactionsRoutes mode`), writing `"budget" :>` once at mount time and deriving safe internal route links.
   - Enable `DuplicateRecordFields` + `NoFieldSelectors` across `Api.*` forms and view models, replacing `groupReturnMonth`/`newCategoryReturnMonth`/`rfName`/`tfAccount` prefix soup with clean dot fields, and bundling 8–10-arg view functions (`transactionsContent`, `budgetContent`, `reportsContent`) into `*PageView` records unpacked via `RecordWildCards`.
3. **Single-Snapshot Handlers, Shared `Api.Nudge` & $O(1)$ View Lookups:**
   - Remove every redundant `db Db.loadAccountsStripSnapshot` call across `Api.{Budget,Transactions,Reports,Recurring,Accounts}`, computing `buildAccountsStrip accounts allTxs` purely from the single request snapshot; collapse `Api.Transactions.renderFragmentWithCta` from 3–4 DB snapshots down to 1!
   - Extract `Api.Nudge` + `Api.View.Nudge` (shared by `Api.Transactions` and `Api.Import`), `Api.Html.hxPostForm_`, and centralize positive ID parsers in `Api.Form` (removing dead `Api.Form.hoistDb` and no-op `Api.Budget.categoryErrorText`).
   - Hoist `accountNameMap` / `categoryNameMap` / `groupNameMap` outside row loops in `Api.View.{Transactions,Budget,Categories,Reports,Recurring}`, add missing `tableWrapper` accessibility attributes on `Api.View.Import:102`, and change `transferAmount` (`Api/View/Transactions/Forms.hs:296,315`) from `type="number"` to `type="text" inputmode="decimal"` matching all other comma-safe euro inputs.
4. **Test Harness Deduplication & Midnight Timezone Fix (`test/Api/**`):**
   - Export `localToday` / `localThisMonth` and shared raw-WAI CSRF/cookie helpers from `test/Api/Setup.hs`, replacing `utctDay <$> getCurrentTime` in `BudgetSpec`, `CategoriesSpec`, `TransactionsSpec`, and `AccountsSpec`, and switch `test/Db/BackupSpec.hs` to `withSystemTempDirectory`.

---

## 5. Wave `MOD-4` — Frontend Build Pipeline (`esbuild` + `lightningcss`), `Idiomorph`, Popovers & `⌘K` UX Leap

### 5.1 Live CSS & JS Bug Fixes (Immediate)
1. **Add all 7 missing CSS rules in `frontend/css/` (`static/app.css`):**
   - `.banner.warning`, `.avail-pill` (`.avail-pos`, `.avail-zero`, `.avail-neg`), `.cover-drawer` (compact popover/dropdown disclosure, never stretching numeric cells), `.triage-bar` + `.triage-pill` (`display: flex; flex-wrap: wrap; gap: 0.5rem`), `.status-badge` (`.status-uncleared`, `.status-cleared`, `.status-reconciled`), `.import-row-duplicate` (`opacity: 0.58`), `.activity-link`, and `position: sticky; top: 0` on `.rta-bar` and `table.ledger-table thead th`.
2. **Fix all 4 `app.js` interaction bugs:**
   - Scope `Escape` listener (`app.js:281-286`) strictly to transient drawers (`details.entry-drawer, details.edit-toggle, details.rename-toggle, details.cover-drawer, details.strip-reconcile-drawer, details.nav-more`), **never** collapsing `/reports` `<details open>` spending sections!
   - Fix `inlineAssign`: add `.prevent` on `keydown.enter` (preventing double `POST /budget/assign`), skip POST when `this.value.trim() === this.displayValue.trim()`, add `x-on:blur="handleBlur()"`, and support `ArrowDown` / `ArrowUp` / `Enter` row-to-row spreadsheet progression on `/budget`!
   - Scope `openEntryDrawer` (`app.js:233-240`) by `[name="${details.name}"]`.
   - Open `#global-tx-dialog` (`showModal()`) inside `htmx:afterSwap` (preventing empty/stale dialog flash) and add `<dialog closedby="any">` + backdrop light-dismiss.

### 5.2 Fast Frontend Build Step + Wire Optimization
1. **Modular TypeScript + CSS Source (`frontend/` -> `static/`):**
   - Author typed strict-CSP client modules under `frontend/ts/` (`money.ts`, `inline-assign.ts`, `split-editor.ts`, `reconcile.ts`, `command-palette.ts`, `chart-scrub.ts`, `shortcuts.ts`) and `frontend/css/` (`tokens.css`, `layout.css`, `budget.css`, `transactions.css`, `charts.css`, `themes.css`).
   - Bundle & minify via **`esbuild`** + **`lightningcss`** (`npm run build` in <50 ms, committed or built in CI before `stack test`) into `static/app.min.js` and `static/app.min.css`.
2. **HTMX `Idiomorph` DOM Morphing (`static/idiomorph-ext.min.js`):**
   - Vendor `idiomorph-ext.min.js` (pinned, strict-CSP safe), enable `hx-ext="morph"` on `<body>`, and switch page container swaps (`#budget-content`, `#transactions-content`, `#accounts-content`, `#accounts-strip`) to `hx-swap="morph:outerHTML"` so open drawers, scroll positions, and focus persist smoothly across mutations!
3. **Native HTML `popover` Menus & Global `⌘K` Command Palette:**
   - Convert in-cell disclosures (`.cover-drawer`, `.rename-toggle`, `.strip-reconcile-drawer`) to native HTML `popover="auto"` panels anchored cleanly above the table so opening an action never shifts column widths.
   - Add `<dialog id="cmd-palette" closedby="any">` (`⌘K` / `Ctrl+K`) indexing routes, recent months, active accounts, categories, and quick actions (`New Expense`, `Fund Recurring`, `Copy Last Month`, `Toggle Theme`).
4. **Immutable Content-Hash Asset URLs + `gzip` Compression:**
   - Compute 8-hex SHA-256 digests of `static/*` once at startup (`AssetManifest` on `AppEnv`), link `/static/app.min.css?v=<hash>`, serve `?v=` requests with `Cache-Control: public, max-age=31536000, immutable`, and wrap `Api.application` with `Network.Wai.Middleware.Gzip.gzip def` (~78% smaller transfers).

---

## 6. Acceptance Criteria

- [ ] `stack test --fast --ghc-options="-Werror"` and `hlint src/ app/ test/` pass with **0 warnings and 0 hints**.
- [ ] `tsc --noEmit` + `npm run build` produce minified `static/app.min.js` & `static/app.min.css` compliant with `script-src 'self'; style-src 'self'` CSP.
- [ ] Zero un-snapshotted multi-query reads in `Db.*` (enforced by `ReadTx`/`WriteTx` types; verified by concurrent `updateSpending` vs `classifyDuplicates` contention test).
- [ ] Single DB snapshot per HTTP GET across `/budget`, `/transactions`, `/reports`, `/recurring`, and `/accounts`.
- [ ] Pressing `Escape` on `/reports` leaves `<details open>` spending breakdowns open; `Enter` on `/budget` `inlineAssign` fires at most 1 POST (0 when unchanged); `Idiomorph` keeps `manage-categories-drawer` open across category creation/reordering.

---

## 7. Execution Guardrails (`MOD-1`, `MOD-3`, `MOD-4`)

1. **Keep `npm run build` Optional / Zero-Friction for Local Dev (`MOD-4`):**
   - Commit the minified `static/app.min.js` and `static/app.min.css` outputs directly into git (and ensure `AppEnv` / `AssetManifest` falls back cleanly if unbuilt) so `stack run`, `stack test`, and CI remain 100% reproducible even without Node installed on a deployment machine.
2. **`DuplicateRecordFields` + `HasField` + `OverloadedRecordDot` (`MOD-1`, `MOD-3`):**
   - Keep `OverloadedRecordDot` enabled globally in `package.yaml` `default-extensions` so `form.payee` and `vm.month` work everywhere without per-file pragmas, while preserving `NoFieldSelectors` + custom read-only `HasField` encapsulation on `Account`, `Category`, `CategoryGroup`, `YearMonth`, `Transaction`, and `RecurringRule`.

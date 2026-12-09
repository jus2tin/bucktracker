# Engineering Specification — Hardening Wave 4: Safety, Lawfulness, Codec Compression & Transaction Unification (`AUDIT-36`–`AUDIT-40`)

- **Date:** 2026-12-09
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Parent Audit:** [`../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md`](../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md)
- **Governance:** [`GEMINI.md`](../../GEMINI.md) & [`CLAUDE.md`](../../CLAUDE.md) (Spec-first Red-Green proof + post-implementation mutation spot-check mandatory on every ticket; Carbon syncs `.hlint.yaml` in lockstep whenever `package.yaml` extensions change).

---

## 1. Interleaving & Dependency Schedule

> **Non-Interference Rule:** Do **NOT** begin `AUDIT-36` until Track 7 Step `T7-1` (`feat/track-7-step1-portable-archive-and-gdpr`) passes review and merges cleanly to `main`.

```text
  Track 7 Step T7-1 (In-Flight: Domain.Archive, Db.Archive, Db.Maintenance, CLI)
       │
       ▼
  AUDIT-36 (PR 1) ──► Closes CLI PRAGMA foreign_keys = OFF on --import-archive/--erase-ledger,
       │              flips GHC2024 + GHC 9.10 warnings, seals small boundary bugs, prunes dead code/deps
       ▼
  Track 7 Step T7-2 ──► Web /export/{archive.json,transactions.csv,budget.csv,snapshot.db}
       │                & POST /export/restore-json + POST /settings/erase-ledger (built directly on GHC2024)
       ▼
  AUDIT-37 (PR 2) ──► Replaces unlawful Torsor YearMonth Months + adds quickcheck-classes-base law suite
       │
       ▼
  AUDIT-38 (PR 3) ──► Domain.Codec (TextEnum dictionary CAF + AsPositiveId), O(N log N) resolveCommitBatch,
       │              pure Domain.Import dedup extraction, pure form parsers, parseScaledDecimal2, IdSet
       ▼
  AUDIT-39 (PR 4) ──► ReadTx/WriteTx completion, Db.Forecast 4-query bulk load, atomic /budget batch writes,
       │              1-snapshot page renders, unknown-vs-archived parity, MonadReader ConnEnv + HasAppEnv
       ▼
  AUDIT-40 (PR 5) ──► Named *Fields row reconstruction, Domain.Archive.{Codec,Verify} split,
       │              zero-dep Monoid (IdMap id v) + MonoidalMap + Validation, structured AppError in ActionM
       ▼
  Track 8 (schema-squash-v1) ──► Track 9 (/api/v1 JSON & UVerb 422) ──► Track 10 (Store.Ledger.LedgerStore)
```

### Manifest Dependency Policy (`-Wunused-packages` Safe, Zero New Production Dependencies)

| Package | Target | Ticket | Action & Rationale |
|---|---|---|---|
| `transformers` | `library` | `AUDIT-36` | **DROP** — imported only in `src/Api/Import.hs:45` for `lift`, already exported by `mtl` (`Control.Monad.Trans`). |
| `envparse` | `library` | `AUDIT-36` | **DROP** — 9 lines in `src/Config.hs:35-43` using `Text.Read.readEither` (wraps modulo $2^{64}$); replace with `System.Environment.lookupEnv` + `Domain.Parse.parseStrictInt`. |
| `quickcheck-classes-base` | `tests.bucktracker-test` | `AUDIT-37` | **ADD (test-only, `lts-24.68`)** — automated `semigroupLaws`, `monoidLaws`, `eqLaws`, `ordLaws` over bounded domain generators. |
| *(Production deps)* | `library` | All (`36`–`40`) | **ZERO ADDED** — `monoidal-containers` and `validation-selective` are vetoed under the Rent Test in favor of local `MonoidalMap` (~15 LOC) and `Validation` (~25 LOC). |

---

## 2. Ticket Specifications

---

### `AUDIT-36` (PR 1) — CLI Foreign-Key Safety, `GHC2024` Baseline, Boundary Fixes & Dead-Code Pruning

- **Branch:** `chore/audit-36-safety-ghc2024-and-pruning` (branched from `main` **after** `T7-1` merges, **before** `T7-2`).
- **Blocks:** Track 7 Step `T7-2`, `AUDIT-37`..`AUDIT-40`.
- **Scope & Exact Targets:**
  1. **CLI Maintenance Foreign-Key Enforcement & `MaintenanceMode` (`src/Db/Pool.hs:146-157`, `app/Main.hs:143, 165, 176, 190, 216`, `test/Db/PoolSpec.hs`):**
     - Replace `readOnly :: Bool` on `openExistingForMaintenance` with `MaintenanceMode` and unconditionally execute `PRAGMA foreign_keys = ON` and `PRAGMA temp_store = MEMORY` after `PRAGMA busy_timeout = 5000` (plus `PRAGMA query_only = ON` when `MaintenanceReadOnly`).
  2. **`RoleAnnotations` on `IdMap` & `IdSet` (`src/Domain/Id.hs:134-135, 175-176`):**
     - Prevent `Data.Coerce.coerce` from transmuting `IdMap AccountId v` into `IdMap CategoryId v` or `IdSet AccountId` into `IdSet CategoryId` (`RoleAnnotations` is included automatically by `GHC2024`).
  3. **Five Surgical Correctness & Sealing Fixes:**
     - **`Config` & `Cli` strict integer parsing (`src/Config.hs:15-69`, `src/Cli.hs:16-19, 144-149`, `package.yaml:88`):** Drop `envparse` and `Text.Read.readEither` (which accepts hex `"0x1F90"`, parens `"(8080)"`, and wraps modulo $2^{64}$ on overflow). Parse `BUCKTRACKER_PORT` / `--port` via `Domain.Parse.parseStrictInt 1 65535` and `BUCKTRACKER_SQL_TRACE_MS` via `Domain.Parse.parseStrictInt 1 86400000` over `System.Environment.lookupEnv`.
     - **Drop `transformers` (`src/Api/Import.hs:45`, `package.yaml:104`):** Replace `import Control.Monad.Trans.Class (lift)` with `import Control.Monad.Trans (lift)` from `mtl`.
     - **Overflow-free `ceilDivInt64` (`src/Domain/Goal.hs:158-163`):** Replace `(a + b - 1) \`div\` b` (overflows `Int64` near `maxBound`) with `let (q, r) = a \`quotRem\` b in if r > 0 then q + 1 else q`.
     - **Distinct `TransactionId` guard in `mkTransferPair` (`src/Domain/Transaction.hs:162-178`, `src/Domain/Error.hs`, `src/Api/Error.hs`):** Reject `fromTxId == toTxId` (`Left TransferRequiresDistinctTransactionIds` or `TransferLegsShareTransactionId`) before constructing transfer legs.
     - **Seal `SurplusPolicy` (`src/Domain/Settings.hs:38-42, 166-180`, `src/Domain/Budget.hs:159-163`):** Stop exporting raw `CapCarryAt` (export `SurplusPolicy (KeepInCategory, SweepToRta)` + unidirectional read-only `pattern CapCarryAt :: Cents -> SurplusPolicy` with `{-# COMPLETE KeepInCategory, SweepToRta, CapCarryAt #-}`, matching `PosCents` in `Domain.Algebra.hs:175-177`) so negative caps cannot be constructed outside `mkSurplusPolicy`.
     - **Loud corrupt-row detection in `Db.Forecast` (`src/Db/Forecast.hs:378-380, 415-435`):** In `listRuleOverridesForScenarioTx` and `listAccountRatesForScenarioTx`, throw `CorruptForecastEventRow` (or `CorruptForecastRow Text`) when a non-paused override row has `NULL` / non-positive `override_amount` or when `mkAccountGrowthRate` rejects an out-of-range `annual_rate_bp`, instead of silently dropping rows (`Nothing -> []`) or skipping bounds validation.
  4. **`GHC2024` Baseline, GHC 9.10 Warnings & Redundant Bang Cleanup (`package.yaml:38-70`, `stack.yaml`):**
     - Flip `language: GHC2021` → `language: GHC2024` in `package.yaml`; remove now-default `DataKinds` (`#L43`), `LambdaCase` (`#L49`), and unused `FunctionalDependencies` (`#L54`) *(flag `.hlint.yaml` in your handoff so Carbon mirrors `-XGHC2024` and drops those 3 flags at merge gate)*. Add explicit type signatures to any local `where` helper flagged by `GHC2024`'s `MonoLocalBinds`.
     - Add `-Wincomplete-record-selectors`, `-Wambiguous-fields`, `-Woperator-whitespace`, and `-Wredundant-bang-patterns` to top-level `ghc-options` in `package.yaml`.
     - **Important GHC 9.10 distinction:** `-Wredundant-bang-patterns` only checks pattern-match bangs (`!x`), *not* `!` strictness markers on data fields under `StrictData`. Perform an explicit manual cleanup removing redundant `!` field markers in `src/Domain/Budget.hs:400-411` (`LedgerBuckets`, `RolloverCarry`) and `src/Domain/Account.hs:163-165` (`StripAccumulator`), **keeping** `!` on `{-# UNPACK #-} !Cents` in `src/Domain/Report.hs:205` (`SignSplit`, where GHC's `UNPACK` pragma syntax requires `!`).
     - Optional dev-cache improvement: add `ghc-options: { "$locals": -Werror }` to `stack.yaml` so `stack build --fast` and `stack test --fast` share one `.stack-work` flag fingerprint.
  5. **Dead-Code Pruning:**
     - Delete zero-instance `class HasId` (`src/Domain/Id.hs:22, 88-89`).
     - Delete zero-caller `Balance`, `shiftBalance`, `diffBalance`, and `instance Torsor Balance Cents` (`src/Domain/Algebra.hs:33-35, 179-198`, `test/Domain/AlgebraSpec.hs:11-12, 59-71`).
     - Delete dead `ArchiveTargetNotEmpty` constructor (`src/Domain/Archive.hs:746`, duplicated by `Db.Archive.RestoreTargetNotEmpty`).
     - Delete pass-through `src/Api/Money.hs` (`20` LOC), updating callers (`Api.{Accounts,Budget,Forecast,Recurring,Settings,Transactions}` & `test/Api/MoneySpec.hs`) to import `Domain.Money` directly.
     - Remove redundant `{-# LANGUAGE PatternSynonyms #-}` / `{-# LANGUAGE ViewPatterns #-}` in `src/Domain/Calendar.hs:1-2` and stale `{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}` in `test/Domain/{AccountSpec,ReportSpec}.hs:6`.
- **Explicit Non-Goals:** Do not change `YearMonth`'s `Torsor` instance (`AUDIT-37`), codecs (`AUDIT-38`), `ReadTx`/`WriteTx` signatures (`AUDIT-39`), or HTTP route contracts.
- **Before / After Type Signatures:**
  ```haskell
  -- src/Db/Pool.hs
  -- Before
  openExistingForMaintenance :: Bool -> FilePath -> (Connection -> IO a) -> IO (Either MaintenanceOpenError a)
  -- After
  data MaintenanceMode = MaintenanceReadOnly | MaintenanceReadWrite deriving stock (Eq, Show)
  openExistingForMaintenance :: MaintenanceMode -> FilePath -> (Connection -> IO a) -> IO (Either MaintenanceOpenError a)

  -- src/Domain/Id.hs
  type role IdMap nominal representational
  newtype IdMap id v = IdMap (IntMap.IntMap v)
  type role IdSet nominal
  newtype IdSet id = IdSet IntSet.IntSet

  -- src/Config.hs
  -- Before
  validatePort       :: Int -> Either String Int
  validateSqlTraceMs :: String -> Either String Int
  -- After
  parsePort       :: String -> Either String Int
  parseSqlTraceMs :: String -> Either String Int

  -- src/Domain/Settings.hs
  -- Before: SurplusPolicy (..) exported raw
  -- After:  SurplusPolicy (KeepInCategory, SweepToRta, CapCarryAt) where CapCarryAt is a read-only pattern synonym
  pattern CapCarryAt :: Cents -> SurplusPolicy
  ```
- **Pre-Committed Assertions & Acceptance Criteria:**
  - [ ] `test/Db/PoolSpec.hs`: Opening an existing DB with `openExistingForMaintenance MaintenanceReadWrite` reports `PRAGMA foreign_keys == [Only (1 :: Int)]` and rejects inserting a child row referencing a nonexistent parent `account_id`; `MaintenanceReadOnly` rejects writes via `query_only = ON`.
  - [ ] `test/ConfigSpec.hs` & `test/CliSpec.hs`: Reject `"0x1F90"`, `"(8080)"`, and `"18446744073709559696"` (`2^64 + 8080`) on `BUCKTRACKER_PORT`, `--port`, and `BUCKTRACKER_SQL_TRACE_MS`.
  - [ ] `test/Domain/GoalSpec.hs`: `goalUnderfunded` on a `TargetByMonthGoal` with `PositiveCents (cents (maxBound - 2))` and `k = 12` computes without `Int64` overflow wraparound.
  - [ ] `test/Domain/TransactionSpec.hs`: `mkTransferPair` with `fromTxId == toTxId` returns `Left`.
  - [ ] `test/Db/ForecastSpec.hs`: Reading a `forecast_rule_overrides` row with `is_paused = 0, override_amount = NULL` (via raw throwaway table or trigger-off fixture) throws `CorruptForecastRow` instead of silently returning `Map.empty`.
  - [ ] Verification passes cleanly:
    `stack test --fast --ghc-options="-Werror"`, `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`, plus Red-Green & mutation spot-check logged.

---

### `AUDIT-37` (PR 2) — Bounded `YearMonth` Shift Algebra & `quickcheck-classes-base` Lawfulness Suite

- **Branch:** `fix/audit-37-calendar-bounds-and-qc-laws` (branched from `main` **after** Track 7 Step `T7-2` merges).
- **Blocks:** `AUDIT-38`..`AUDIT-40`, Track 8 (`schema-squash-v1`).
- **Scope & Exact Targets:**
  1. **Remove Unlawful `Torsor YearMonth Months` & Bound Month Shifts (`src/Domain/Calendar.hs:111-118, 159-170`, `src/Domain/Types.hs:31-32`, `src/Domain/Projection.hs`, `src/Domain/Goal.hs`, `test/Domain/CalendarSpec.hs`):**
     - Delete `instance Torsor YearMonth Months` and unbounded `addMonths` (`add (Months (-120))` on `1905-01` currently forges `1895-01`, escaping `[1900, 2200]`; `add (Months 50000000)` defeats `monthsThrough`'s DoS bound).
     - Provide `addMonthsChecked :: Months -> YearMonth -> Either DomainError YearMonth` (validating resulting year $\in [1900, 2200]$) and `addMonthsClamped :: Months -> YearMonth -> YearMonth` (clamping into `[1900-01 .. 2200-12]`), and clamp `nextYearMonth` / `prevYearMonth` at `2200-12` / `1900-01` so **no exported function in `Domain.Calendar` can ever construct a `YearMonth` outside `[1900, 2200]`**. Keep `diffMonths :: YearMonth -> YearMonth -> Months` (`Group`/`Abelian` on `Months` remains lawful).
     - Audit whether `torsor` is still imported anywhere once `Balance` (`AUDIT-36`) and `Torsor YearMonth Months` (`AUDIT-37`) are removed: if zero `Torsor` instances remain in `src/` and `test/`, **also drop `torsor` (and redundant `Additive` instances) from `package.yaml`** under `-Wunused-packages`!
  2. **Automated Typeclass Lawfulness via `quickcheck-classes-base` (`package.yaml`, `test/Domain/{AlgebraSpec,CalendarSpec,PercentageSpec,AccountSpec,ReportSpec}.hs`, `test/Db/FieldSpec.hs`, `test/Api/FormSpec.hs`):**
     - Add `quickcheck-classes-base` to `tests.bucktracker-test.dependencies` in `package.yaml`.
     - Add a small shared test helper (`test/Test/Laws.hs` or in `Domain.Gen`) bridging `Data.QuickCheck.Classes.Base.Laws` (`eqLaws`, `ordLaws`, `semigroupLaws`, `monoidLaws`) into Hspec `Spec` items using **bounded domain `Gen`s** (so `Cents` / `PositiveCents` generators stay within realistic non-overflowing ledger bounds like `±10^14` cents while `Int64` boundary tests stay explicit).
     - Close every untested/partial law gap from the audit table:
       - `Semigroup PositiveCents` (`semigroupLaws`);
       - `Semigroup Cents` & `Monoid Cents` (`semigroupLaws`, `monoidLaws`, `eqLaws`, `ordLaws`), `Months`, `BasisPoints`, `StripAccumulator`, `SignSplit`;
       - `ToField`/`FromField` SQLite round-trips in `test/Db/FieldSpec.hs` for the remaining 6 ID types (`AccountId`, `CategoryGroupId`, `CategoryId`, `TransactionId`, `TransferId`, `RecurringRuleId`) and `ImportHash`;
       - `parsePositiveRecurringRuleId` & `parsePositiveScenarioId` in `test/Api/FormSpec.hs`, plus `FromForm` round-trip/rejection coverage for `NewSpendingForm` (`test/Api/FormSpec.hs`).
- **Explicit Non-Goals:** Do not refactor `TextEnum` / `AsPositiveId` (`AUDIT-38`) or `Db.*` transactions (`AUDIT-39`).
- **Before / After Type Signatures:**
  ```haskell
  -- src/Domain/Calendar.hs
  -- Before
  instance Torsor YearMonth Months
  addMonths  :: Months -> YearMonth -> YearMonth
  diffMonths :: YearMonth -> YearMonth -> Months

  -- After
  addMonthsChecked :: Months -> YearMonth -> Either DomainError YearMonth
  addMonthsClamped :: Months -> YearMonth -> YearMonth
  diffMonths       :: YearMonth -> YearMonth -> Months
  ```
- **Pre-Committed Assertions & Acceptance Criteria:**
  - [ ] QuickCheck invariant property in `test/Domain/CalendarSpec.hs`: for arbitrary `ym :: YearMonth` (including `1900-01` and `2200-12`) and arbitrary unconstrained `n :: Int` (including `minBound + 1`, `-1000000`, `1000000`, `maxBound`), `addMonthsClamped (Months n) ym`, `nextYearMonth ym`, and `prevYearMonth ym` always satisfy `1900 <= res.year && res.year <= 2200 && 1 <= res.month && res.month <= 12`, and `addMonthsChecked` returns `Left (InvalidYear _)` iff the unclamped target year falls outside `[1900, 2200]`.
  - [ ] Every `Semigroup` and `Monoid` in `src/Domain/**` passes `quickcheck-classes-base` `semigroupLaws` / `monoidLaws`, and all 9 ID types + `ImportHash` pass `Db.FieldSpec` SQLite round-trips.
  - [ ] If `torsor` has zero remaining uses after removing `Balance` and `Torsor YearMonth Months`, `torsor` is cleanly removed from `package.yaml` (`library` and `tests`).
  - [ ] Verification passes: `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`.

---

### `AUDIT-38` (PR 3) — `Domain.Codec` (`TextEnum` CAF & `AsPositiveId`), Pure Extractions & $O(N \log N)$ Import Commit

- **Branch:** `refactor/audit-38-codecs-pure-extractions-and-import-batch` (after `AUDIT-37`).
- **Blocks:** `AUDIT-39`, `AUDIT-40`, Track 8 (`schema-squash-v1`), Track 9 (`/api/v1`).
- **Scope & Exact Targets:**
  1. **Universal `TextEnum` (0-Arity Dictionary CAF, No `Ord a`, Injectivity Law) & `AsTextEnum` (`src/Domain/Codec.hs` [new], `src/Domain/{Types,Settings,Goal,Projection,Import/Rules}.hs`, `src/Db/Field.hs:134-235`, `src/Api/Form.hs:149-184`, `src/Domain/Archive.hs`):**
     - Define `TextEnum` and `newtype AsTextEnum a = AsTextEnum a` in `src/Domain/Codec.hs` **without** an `Ord a` superclass constraint (`Map Text a` only requires `Ord Text`), storing the inverse lookup map as a **0-arity dictionary method** so GHC allocates one `Map Text a` thunk per concrete enum type for the lifetime of the process (never rebuilding per row):
       ```haskell
       class (Bounded a, Enum a, Eq a, Typeable a) => TextEnum a where
         textEnumToText     :: a -> Text
         textEnumInverseMap :: Map Text a
         textEnumInverseMap = Map.fromList [(textEnumToText x, x) | x <- [minBound .. maxBound]]

       textEnumFromText :: TextEnum a => Text -> Maybe a
       textEnumFromText t = Map.lookup t textEnumInverseMap
       ```
     - Delete the 11 hand-written `*FromText` pattern-match tables across `Domain.*` (routing existing `*FromText` exports to `textEnumFromText` if kept for readability, or calling `textEnumFromText` directly).
     - Provide **one** `ToField (AsTextEnum a)` / `FromField (AsTextEnum a)` in `Db.Field`, **one** `ToHttpApiData (AsTextEnum a)` / `FromHttpApiData (AsTextEnum a)` in `Api.Form` (`deriving via AsTextEnum ...`), and **one** `ToJSON (AsTextEnum a)` / `FromJSON (AsTextEnum a)` used by `Domain.Archive`.
     - **Mandatory Injectivity + Round-Trip Law Check:** Add a polymorphic Hspec helper `textEnumLaws :: forall a. (TextEnum a, Show a) => Proxy a -> Spec` run on **every** `TextEnum` instance asserting:
       1. `Map.size (textEnumInverseMap @a) \`shouldBe\` length [minBound @a .. maxBound]` (catches duplicate wire strings that `Map.fromList` would otherwise silently overwrite!);
       2. `forall (x :: a). textEnumFromText (textEnumToText x) === Just x`;
       3. `textEnumFromText "__invalid__"` is `Nothing`.
  2. **`AsPositiveId` Unifying All 9 Entity IDs (`src/Domain/Id.hs`, `src/Domain/Codec.hs`, `src/Api/Form.hs:101-148, 191-228`, `test/Api/FormSpec.hs`):**
     - Extend `IdKey` in `Domain.Id` with `idKeyInt64 :: a -> Int64` and `unsafeIdFromInt64 :: Int64 -> a` (or `mkPositiveId :: IdKey a => Int64 -> Maybe a` accepting `1 .. maxBound`), and define `newtype AsPositiveId a = AsPositiveId a`.
     - Derive `FromHttpApiData` and `ToHttpApiData` for all **9** ID types (adding missing `TransferId`) via `AsPositiveId`, rejecting `<= 0` in URL captures just like form fields do (`parseUrlPiece (toUrlPiece (AccountId n)) == Right (AccountId n)` for all $n \ge 1$, rejecting `"0"` and `"-5"` consistently).
     - Replace the 7–8 near-identical `parsePositive*Id` functions in `Api.Form` with one polymorphic `parsePositiveId :: IdKey id => Text -> Maybe id` (keep thin type-applied aliases only where call-site inference wants them).
  3. **$O(N \log N)$ First-Key-Wins `resolveCommitBatch` (`src/Api/Import/Form.hs:40-120`, `src/Api/Import.hs:399-408`):**
     - Replace per-row linear `lookup` over `[Param]` + linear `find` over `[Account]`/`[Category]` ($O(N^2)$, ~1.2B comparisons at `5,000` rows) with `resolveCommitBatch` pre-indexing `params` once via **`Map.fromListWith (\_new old -> old)`** (**first-key-wins**, matching `Data.List.lookup` semantics bit-for-bit!) and pre-indexing `accounts` / `categories` into `IdMap`.
  4. **Pure Dedup Extraction, Pure Form Parsers, `parseScaledDecimal2`, `IdSet` & `Generic` `FromForm`:**
     - Move pure duplicate classification (`DupIndex`, `buildDupIndex`, `classifyOne`, `possibleMatch` → `classifyImportedRows`) plus `CommitAction` and `CommitRowInput` from `src/Db/Import.hs:86-144, 188-209` into `src/Domain/Import.hs` so `src/Api/Import/Form.hs` no longer imports `Db.Import` and `test/Domain/ImportSpec.hs` can QuickCheck `±2`-day dedup purely in memory.
     - Deduplicate `src/Domain/Money.hs:38-111` (`parseSignedEuros` + `parsePercentToBasisPoints`) via shared `parseScaledDecimal2 :: Int64 -> Text -> Maybe Int64` (accepting optional leading `'+'` as well as `'-'`).
     - Extract pure form parsers out of `ActionM`/`ConnM` in `src/Api/Settings.hs:74-108` (`parseUpdateSettingsForm :: UpdateSettingsForm -> Either Text UserSettings`, sharing one pure `parseSurplusPolicyFields` with `Api.Budget`), `src/Api/Budget.hs:462-482` (`parseCategoryGoalForm :: CategoryGoalForm -> Either Text (Maybe CategoryGoal)`), and `src/Api/Forecast.hs:358-437` (`parseNewEventForm`, `parseRateForm`, `parseRuleOverrideForm`).
     - Switch `NewInflowForm` and `NewTransferForm` (`src/Api/Transactions/Form.hs:43-60, 86-102`) to `deriving stock (Generic)` + `deriving anyclass (FromForm)`.
     - Switch boxed `Data.Set.Set AccountId` / `Set CategoryId` hot paths in `src/Domain/Budget.hs` (`onBudgetIds`, `groupCategoryIds`), `src/Domain/Report.hs:149, 225`, and `src/Domain/Goal.hs:198` to unboxed `Domain.Id.IdSet`; switch `src/Domain/Percentage.hs:107` to `sortBy (comparing ...)` while **keeping `sortOn`** in `src/Domain/Import/Rules.hs` (because `Text.length` on `text-2.1` UTF-8 is $O(m)$).
- **Explicit Non-Goals:** Do not alter `Db.*` transaction boundaries or `Api.*` snapshot loading (`AUDIT-39`).
- **Before / After Type Signatures:**
  ```haskell
  -- src/Api/Import/Form.hs
  -- Before: O(N^2) per-row list scan, importing Db.Import
  resolveCommitRow   :: Account -> [Account] -> [Category] -> [Param] -> Int -> Either (Int, Text) (Maybe CommitRowInput)
  -- After: O(N log N) first-key-wins Map + IdMap lookup, importing only Domain.*
  resolveCommitBatch :: Account -> IdMap AccountId Account -> IdMap CategoryId Category -> [Param] -> Int -> Either [(Int, Text)] [CommitRowInput]

  -- src/Domain/Import.hs (extracted from src/Db/Import.hs)
  classifyImportedRows :: [Transaction] -> [ImportedRow] -> [(ImportedRow, DuplicateStatus)]

  -- src/Domain/Money.hs
  parseScaledDecimal2 :: Int64 -> Text -> Maybe Int64
  ```
- **Pre-Committed Assertions & Acceptance Criteria:**
  - [ ] Polymorphic `textEnumLaws` passes injectivity (`Map.size == length [minBound..maxBound]`) and round-trip on all `TextEnum` instances.
  - [ ] Duplicate-key regression test in `test/Api/ImportSpec.hs`: when `params` contains duplicate keys `[("row0_selected", "on"), ..., ("row0_action", "inflow"), ("row0_action", "bogus")]`, `resolveCommitBatch` honors the **first** key (`CommitInflow`), and when reversed (`"bogus"` first, `"inflow"` second) rejects row 1 (`Left [(1, "invalid action")]`).
  - [ ] Pure QuickCheck properties in `test/Domain/ImportSpec.hs` test `classifyImportedRows` (`ExactDuplicate` beats `PossibleDuplicate`; `±2` days matches earliest date; `±3` days returns `NewEntry`), and `Api.Import.Form` has zero `Db.*` imports.
  - [ ] `parseSignedEuros "+25,50"` returns `Just (cents 2550)`.
  - [ ] Run `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, and **`stack bench`** (confirming zero enum-decoding regression on the 50k-tx benchmark suite!).

---

### `AUDIT-39` (PR 4) — `ReadTx`/`WriteTx` Completion, `Db.Forecast` Bulk Load, Atomic `/budget` Batches & 1-Snapshot Renders

- **Branch:** `refactor/audit-39-tx-unification-and-atomic-snapshots` (after `AUDIT-38`).
- **Blocks:** `AUDIT-40`, Track 8 (`schema-squash-v1`), Track 10 (`Store.Ledger.LedgerStore`).
- **Scope & Exact Targets:**
  1. **Complete `ReadTx`/`WriteTx` Across `src/Db/*` & Hide Raw `readTxConn` Writes (`src/Db/Tx.hs`, `src/Db/Sql.hs`, `src/Db/{Account,Assignment,Category,Goal,Settings,Budget,Export,Archive,Import,Recurring}.hs`):**
     - Expose read-only SQLite runners on `ReadTx` in `Db.Sql` (`queryRead`, `queryRead_`, `queryScalarRead`, `queryExistsRead`) so table modules never need `let conn = wrapDbConn (readTxConn tx)` to compose reads.
     - Add `*Tx` primitives (`listAccountsTx`, `getAccountTx`, `listCategoryGroupsTx`, `getCategoryGroupTx`, `listCategoriesTx`, `insertCategoryGroupTx`, `insertCategoryTx`, `loadCategoryGoalsTx`, `getUserSettingsTx`) and refactor `Db.Account.ensureCreditCardPaymentCategory` (`src/Db/Account.hs:93-115`) to reuse `Db.Category`'s `WriteTx` helpers instead of duplicating raw SQL.
     - Switch `Db.Category.loadCategoriesSnapshot` (`src/Db/Category.hs:309-313`) from legacy `withReadSnapshot` to `withReadTx`.
  2. **Collapse `Db.Forecast`'s `4N + 1` Query Loop Into 4 Bulk `ReadTx` Queries (`src/Db/Forecast.hs:401-460`, `src/Db/{Export,Archive}.hs`):**
     - Replace `listScenarioRowsTx` + `traverse (assembleScenario tx)` (which runs 4 SQL queries per scenario, including re-SELECTing `archived_at` per row!) with `listForecastScenariosTx :: ScenarioFilter -> ReadTx -> IO [ForecastScenario]` executing **4 bulk `SELECT`s total** (`forecast_scenarios`, `forecast_events`, `forecast_rule_overrides`, `forecast_account_rates`) and grouping child rows purely by `ScenarioId`.
  3. **Eliminate `/budget` Batch Read-Then-Write TOCTOU Races (`src/Api/Budget.hs:493-564`, `src/Db/Budget.hs`):**
     - Move the read-plan-write cycles of `copyPreviousHandler`, `coverOverspentHandler`, and `fundUnderfundedHandler` into atomic single-`withWriteTxE` functions in `Db.Budget` (`applyCopyPreviousMonth`, `applyCoverOverspent`, `applyFundUnderfunded`, mirroring `Db.Recurring.applyFundingPlan`), so two concurrent requests can never over-allocate Ready to Assign negative.
  4. **True Single-Snapshot Page Loads & $O(1)$ `IdMap` Policy/Category Lookups (`src/Db/Budget.hs:56-118`, `src/Api/{Budget,Transactions,Forecast,Import,Accounts,Recurring,Settings}.hs`, `src/Domain/Goal.hs:185-205`):**
     - Replace `Db.Budget.loadBudgetHistory`'s 5-tuple (which discarded `user_settings`!) with `BudgetHistorySnapshot` / `BudgetPageSnapshot` loaded inside **one** `withReadTx` (folding `settings`, `accounts`, `groups`, `categories`, `budgets`, `transactions`, and — for `/budget` — `goals` and `recurringRules` into 1 atomic read snapshot instead of 4 separate transactions!).
     - Fold `getUserSettingsTx` into `ForecastSnapshot`, `loadAccountsSnapshot`, `loadRecurringSnapshot`, and `loadImportPageSnapshot`; collapse `Api.Import.previewSteps` (`2` `withConn` checkouts → `1`) and `commitSteps` (`3` `withConn` checkouts → `1`).
     - Replace $O(M \cdot |C|^2)$ linear `find ((== qcid) . (.id)) categories` inside `Db.Budget.{loadBudgetHistoryTx,archiveCategoryIfClean}` (`#L79, #L111`), `Domain.Goal.fundUnderfundedGoals` (`#L191`), and `Api.Transactions.renderFragmentWithCta` (`#L699`) with $O(1)$ `IdMap` / `IdSet` lookups.
  5. **Remove Unlocked Pre-Flight Queries With Strict Unknown-vs-Archived Error Parity (`src/Domain/Error.hs`, `src/Api/Error.hs`, `src/Db/{Category,Assignment}.hs`, `src/Db/Transaction/Edit.hs`, `src/Api/{Budget,Categories,Accounts,Transactions}.hs`):**
     - Add `UnknownCategoryId CategoryId` and `UnknownCategoryGroupId CategoryGroupId` to `DomainError` (`Api.Error.domainErrorText`: `"Unknown category."`, `"Unknown category group."`).
     - Inside `WriteTx`:
       - `Db.Category.insertCategory` returns `Left (UnknownCategoryGroupId gid)` when missing vs. `Left ArchivedCategoryGroup` when archived (delete unlocked `db Db.listCategoryGroups` in `Api.Budget:358` and `Api.Categories:104`).
       - `Db.Assignment.setAssignmentIfActive` / `setAssignmentsBatchIfActive` returns `Left (UnknownCategoryId cid)` when missing vs. `Left ArchivedCategory` when archived (delete unlocked `db Db.listCategories` in `Api.Budget:307`).
       - `Db.Transaction.Edit.reconcileAccountIfMatches` returns `Left (UnknownAccountId aid)` when the account does not exist vs. `Right (Left actualCleared)` on balance mismatch vs. `Right (Right ())` on match (delete unlocked `db Db.listAccounts` in `Api.Accounts:171`).
       - `Db.Transaction.Edit.{updateInflow,updateSpending,updateTransfer}` enforce both existence (`UnknownAccountId`/`UnknownCategoryId`) and `movesOntoArchived*` (with distinct `DomainError` constructors preserving exact user-facing error strings `"Cannot move a transaction onto an archived account."`, `"Cannot categorize a transaction against a newly chosen archived category."`, `"Cannot move a transfer onto an archived account."`), deleting ~90 LOC of unlocked pre-flight queries in `Api.Transactions:362-518`!
  6. **Simplify `Api.Monad` Capabilities Without Weakening the Pool Firewall (`src/Api/Monad.hs:110-197`):**
     - Embed `connApp :: !AppEnv` inside `ConnEnv`, replace `HasCsrfToken` + `HasCreateBackup` + `HasAssetManifest` (3 classes, 6 instances) with **one** `class HasAppEnv env where getAppEnv :: env -> AppEnv` (instances on `AppEnv` and `ConnEnv`), and type `db` / `dbE` over **`MonadReader ConnEnv m`** (deleting `HasDbConn` while keeping `AppM` statically forbidden from calling `db` without `withConnEnv`!).
- **Explicit Non-Goals:** Do not change positional `unsafeReconstruct*` signatures or `ActionM`'s `ExceptT Text` error type (`AUDIT-40`).
- **Before / After Type Signatures:**
  ```haskell
  -- src/Db/Forecast.hs
  data ScenarioFilter = ActiveScenariosOnly | AllScenarios deriving stock (Eq, Show)
  listForecastScenariosTx :: ScenarioFilter -> ReadTx -> IO [ForecastScenario]

  -- src/Db/Budget.hs
  applyCopyPreviousMonth :: DbConn -> YearMonth -> CopyAssignmentMode -> IO (Either DomainError Int)
  applyCoverOverspent    :: DbConn -> YearMonth -> IO (Either DomainError CoverOverspentPlan)
  applyFundUnderfunded   :: DbConn -> YearMonth -> IO (Either DomainError Int)

  -- src/Db/Transaction/Edit.hs
  reconcileAccountIfMatches :: DbConn -> AccountId -> Cents -> IO (Either DomainError (Either Cents ()))

  -- src/Api/Monad.hs (preserves compile-time AppM vs ConnM/ActionM pool-checkout firewall)
  class HasAppEnv env where getAppEnv :: env -> AppEnv
  db  :: (MonadIO m, MonadReader ConnEnv m) => (DbConn -> IO a) -> m a
  dbE :: (MonadIO m, MonadReader ConnEnv m, MonadError Text m) => (DomainError -> Text) -> (DbConn -> IO (Either DomainError a)) -> m a
  ```
- **Pre-Committed Assertions & Acceptance Criteria:**
  - [ ] Multi-threaded WAL contention test (`async` `concurrently_`) in `test/Db/AssignmentSpec.hs` (or `test/Api/BudgetSpec.hs`): two concurrent `applyCoverOverspent` calls against a month with `€50.00` RTA and `€80.00` overspending serialize cleanly via `BEGIN IMMEDIATE` and **never** drive resulting `readyToAssign < zeroCents`.
  - [ ] Error-message parity tests in `test/Api/{BudgetSpec,CategoriesSpec,AccountsSpec,TransactionsSpec}.hs` confirm unknown IDs still render `"Unknown category."`, `"Unknown category group."`, `"Unknown account."` while archived targets still render their exact archived messages.
  - [ ] Every `GET` and `POST` handler in `Api.{Budget,Transactions,Forecast,Import,Accounts,Recurring,Settings}` performs at most **one** `withConn` / `withConnEnv` checkout and **one** `withReadTx` snapshot for its render phase.
  - [ ] Verification passes: `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`.

---

### `AUDIT-40` (PR 5) — Named `*Fields` Reconstruction, `Domain.Archive` Split, Local `Monoid`/`Validation` & Structured `AppError`

- **Branch:** `refactor/audit-40-fields-archive-split-and-apperror` (after `AUDIT-39`, immediately before Track 8 `schema-squash-v1` and Track 9 `/api/v1`).
- **Blocks:** Track 8 (`schema-squash-v1-spec.md`), Track 9 (`track-api-json-plugins-spec.md`), Track 10 (`storage-decoupling-level2-spec.md`).
- **Scope & Exact Targets:**
  1. **Replace Positional 6–10-Arg `unsafeReconstruct*` With Named `*Fields` Records (`src/Domain/{Account,Category,Transaction,Recurring,Projection,Import/Rules}.hs`, `src/Db/**`, `src/Domain/Archive/**`, `test/**`):**
     - Positional `unsafeReconstructAccount` (`7` args including two adjacent `Maybe UTCTime` parameters `archivedAt` and `lastReconciledAt` at `src/Domain/Account.hs:120`), `unsafeReconstructCategory` (`7` args), `unsafeReconstructTransaction` (`7` args), `unsafeReconstructRecurringRule` (`9` args), `unsafeReconstructForecastEvent` (`10` args), and `unsafeReconstructPayeeRule` (`6` args) force 14-file positional edits on every schema change and risk silent same-type field transposition.
     - Replace each positional function with a named record (`AccountFields`, `CategoryGroupFields`, `CategoryFields`, `TransactionFields`, `RecurringRuleFields`, `ForecastEventFields`, `PayeeRuleFields` under `DuplicateRecordFields, NoFieldSelectors`) passed to `unsafeReconstruct* :: <Entity>Fields -> <Entity>`, and deduplicate `Db.Archive`'s raw `INSERT`s by calling shared `WriteTx` row-insert helpers in `Db.{Account,Category,Transaction.Write,Recurring,PayeeRule,Forecast}`.
  2. **Split `Domain.Archive` (~950 LOC) Into `Domain.Archive.Types`, `Domain.Archive.Codec` & `Domain.Archive.Verify` (`src/Domain/Archive.hs` facade + `src/Domain/Archive/{Types,Codec,Verify}.hs`):**
     - Keep `src/Domain/Archive.hs` as the clean public re-export facade while separating wire `aeson` codecs (`Codec.hs`) from pure whole-ledger relational & conservation verification (`Verify.hs`).
     - Use a ~25-line zero-dep `data Validation e a = Failure e | Success a` (`Functor`, `Applicative` accumulating `Semigroup e`) in `src/Domain/Validation.hs` so `validateAndVerifyArchive` composes declaratively instead of manual `++` list concatenation.
  3. **Zero-Dep Pointwise `Monoid (IdMap id v)` & Local `MonoidalMap k v` (`src/Domain/Id.hs`, `src/Domain/{Account,Budget,Report,Goal}.hs`, `test/Domain/IdSpec.hs`):**
     - Add `singletonId :: IdKey id => id -> v -> IdMap id v`, `instance Semigroup v => Semigroup (IdMap id v)` (`IntMap.unionWith (<>)`), and `instance Semigroup v => Monoid (IdMap id v)` (`emptyIdMap`), plus a ~15-line `newtype MonoidalMap k v = MonoidalMap (Map k v)` for composite keys (`(YearMonth, CategoryId)`), tested with `quickcheck-classes-base` `semigroupLaws`/`monoidLaws`.
  4. **Structured `AppError` in `ActionM` Ahead of Track 9's `422` Content Negotiation (`src/Api/Monad.hs`, `src/Api/Error.hs`, `src/Api/Form.hs`, `src/Api/{Accounts,Budget,Categories,Forecast,Settings,Transactions}.hs`):**
     - Replace `type ActionM = ExceptT Text ConnM` (which erases `DomainError`s into English prose mid-pipeline) with `type ActionM = ExceptT AppError ConnM` where:
       ```haskell
       data AppError
         = ErrForm Text            -- ^ Field/parse validation message at the HTTP form edge
         | ErrDomain DomainError   -- ^ Structured domain/persistence invariant error
         deriving stock (Eq, Show)
       ```
     - `dbE` lifts `IO (Either DomainError a)` straight into `MonadError AppError m` **without** taking a `(DomainError -> Text)` callback at every call site; `appErrorText :: AppError -> Text` (plus page-specific overrides where needed, e.g., `EmptyName` on `/accounts` and `/categories` or `CannotModifyReconciledTransaction` verb on `/transactions`) renders at `runConnMutation`'s `onOutcome` boundary — giving Track 9 (`PageResponse a` + `422` JSON error codes) structured errors out of the box!
- **Explicit Non-Goals:** Do not change HTTP status codes from `200` to `422` yet (that lands with `htmx-config` `responseHandling` in Track 9 Step `API-1`).
- **Before / After Type Signatures:**
  ```haskell
  -- src/Domain/Account.hs (mirrored across Category, Transaction, RecurringRule, ForecastEvent, PayeeRule)
  -- Before
  unsafeReconstructAccount :: AccountId -> Text -> AccountType -> Maybe UTCTime -> Maybe Iban -> Maybe UTCTime -> Maybe CategoryId -> Account
  -- After
  data AccountFields = AccountFields
    { id                :: AccountId
    , name              :: Text
    , accountType       :: AccountType
    , archivedAt        :: Maybe UTCTime
    , iban              :: Maybe Iban
    , lastReconciledAt  :: Maybe UTCTime
    , paymentCategoryId :: Maybe CategoryId
    } deriving stock (Eq, Show)
  unsafeReconstructAccount :: AccountFields -> Account

  -- src/Domain/Id.hs
  singletonId :: IdKey id => id -> v -> IdMap id v
  instance Semigroup v => Semigroup (IdMap id v)
  instance Semigroup v => Monoid (IdMap id v)

  -- src/Domain/Validation.hs
  data Validation e a = Failure e | Success a deriving stock (Eq, Show, Functor)
  instance Semigroup e => Applicative (Validation e)

  -- src/Api/Monad.hs
  type ActionM = ExceptT AppError ConnM
  dbE :: (MonadIO m, MonadReader ConnEnv m, MonadError AppError m) => (DbConn -> IO (Either DomainError a)) -> m a
  ```
- **Pre-Committed Assertions & Acceptance Criteria:**
  - [ ] `quickcheck-classes-base` `semigroupLaws` and `monoidLaws` pass on `IdMap AccountId Cents`, `MonoidalMap (YearMonth, CategoryId) Cents`, and `Validation (NonEmpty Text)` `Applicative` error-accumulation tests pass in `test/Domain/ValidationSpec.hs`.
  - [ ] No `Domain.*` module exceeds ~550 LOC (`Domain.Archive` split cleanly into `Types`/`Codec`/`Verify`), and zero positional `>3`-argument `unsafeReconstruct*` functions remain anywhere in `src/Domain/**`.
  - [ ] `Db.Archive.insertVerifiedLedger` delegates table inserts to shared `WriteTx` helpers rather than duplicating raw table column lists.
  - [ ] Verification passes: `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`.

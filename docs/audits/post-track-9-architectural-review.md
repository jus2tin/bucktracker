# Principal-Level Codebase Audit & 3-Month Architectural Hardening Review

- **Audit Baseline:** Commit `0db17c4` (Post-Track 9 + `AccountKind` ADT sealing)
- **Toolchain & Dialect:** Stack `lts-24.68` (GHC 9.10.3), `language: GHC2024`, `-Wall -Wcompat -Werror`, Zero-TH, Zero-`OVERLAPPING`, Zero-`Float`/`Double`
- **Codebase Telemetry:**
  - `src/Domain/**`: 32 modules (9,156 LOC) — pure domain types, envelope algebra, parsers, codecs, projections, and archive verification
  - `src/Db/**`: 27 modules (6,315 LOC) — SQLite WAL pool, `ReadTx`/`WriteTx` transaction tokens, snapshot loaders, online backup, and explicit row mappers
  - `src/Api/**`: 38 modules (12,400 LOC) — Servant routes, WAI security/CSRF middleware, Lucid+HTMX+Idiomorph views, content-negotiated `PageResponse`, `/api/v1` plugin REST API + OpenAPI 3.1, and `--mcp` stdio JSON-RPC server
  - `src/Infra/**` + top-level `src/*.hs` + `app/Main.hs`: 7 modules (964 LOC) — CLI, config, RTS eventlog spans, outbound HMAC-SHA256 webhook worker, and executable lifecycle
  - `migrations/*.sql`: 2 files (268 LOC) — squashed `STRICT` / `WITHOUT ROWID` `0001_initial.sql` + `0002_api_tokens_and_webhooks.sql`
  - `test/**`: 68 Haskell modules + 6 synthetic bank fixtures (17,874 LOC, ~1,535 passing tests)

---

## Executive Overview

Bucktracker enters this review from an unusually strong baseline. Over nine feature tracks and four hardening waves, the codebase has already eliminated entire classes of defects that plague typical commercial Haskell services: smart-constructed domain entities hide both data constructors and raw record selectors behind `NoFieldSelectors` + explicit read-only `GHC.Records.HasField` instances (`OverloadedRecordDot`); currency arithmetic is strictly `Int64` integer cents (`Cents`) and basis points (`BasisPoints`) backed by `groups` (`Group`/`Abelian`) laws; database reads and writes are separated at compile time via `ReadTx` and `WriteTx` capability tokens; partial Prelude functions and raw `Data.Text.Read.decimal` calls are banned mechanically by `.hlint.yaml`; and `migrations/0001_initial.sql` enforces `STRICT` column typing and inline relational `CHECK` constraints mirroring `Domain.Codec.TextEnum`.

Because the fundamentals are already disciplined, a three-month Principal Engineering hardening pass **must not** spend its budget on ornamental type-level machinery (such as Higher-Kinded Data or existential GADT wrappers that fail `DECISIONS.md` §17's "TypeFamilies Rent-Test"). Instead, the highest-leverage work lies in closing the **structural seams that opened as Bucktracker grew from a single-surface HTMX app into a four-surface platform** (server-rendered HTML/HTMX, content-negotiated `Accept: application/json` UI routes, Bearer-authenticated `/api/v1/*` + webhooks, and `bucktracker-exe --mcp`):

1. **Multi-Surface Use-Case Drift (Missing Application Service Layer):** Core mutations—recording expenses/transfers, covering overspent categories, upserting payee rules, and emitting post-commit `WebhookEvent`s—are currently orchestrated inside `src/Api/*` HTTP handlers rather than unified use-case functions. As a direct consequence, mutations executed through `Api.Transactions`, `Api.Import`, `Api.V1`, and `Api.Mcp` already exhibit behavioral divergence (for example, `Api.Mcp`'s `record_quick_expense` writes directly to `Db.*` without a `WebhookDispatcher`, silently dropping `transaction.created` webhooks that `Api.Transactions`, `Api.Import`, and `Api.V1` emit).
2. **Boundary Stringification & Two-Phase Re-Validation:** Many handlers parse untrusted inputs into validated domain values, collapse rich `DomainError` failures early into `ExceptT Text` or `AppError`, and perform non-transactional entity existence/archival pre-checks in `Api.*` that `Db.*` immediately repeats inside `BEGIN IMMEDIATE`. Tightening command/draft types and keeping structured `DomainError` sums alive all the way to the HTTP/JSON-RPC rendering edge eliminates redundant validation and ad-hoc status-code mapping.
3. **Residual Primitive Obsession at System Edges:** While core ledger entities are tightly sealed, boundary and infrastructure modules still pass unbranded primitives: `Int` ports and millisecond/microsecond durations (`Config`, `Cli`, `Infra.Webhook`), `FilePath` strings for validated DB paths, unvalidated `Text` for SHA-256 hex digests, webhook URLs, and payees on several internal types, and positional/unverified fields across `Db.*` reconstruction boundaries.
4. **Implicit Cross-Layer Coupling (Poka-Yoke Gaps):** Adding or evolving a domain concept still relies on human discipline across several non-compiler-checked seams: `0001_initial.sql` + `0002_api_tokens_and_webhooks.sql` `CHECK (... IN (...))` literals vs. `Domain.Codec.TextEnum`, `Api.V1.Dto` `Autodocodec` codecs vs. `Domain.Archive.Codec` hand-written `aeson` codecs vs. `Api.Response` JSON payloads, and catch-all wildcards in retry/error paths.
5. **Governance & Documentation Drift Note:** Even the project charter has minor drift worth fixing early—`CLAUDE.md:46` still specifies `language: GHC2021` and omits `DuplicateRecordFields`/`NoFieldSelectors` from `default-extensions`, whereas `package.yaml:38-53` and `.hlint.yaml:11-25` have upgraded to `GHC2024` with `DuplicateRecordFields` and `NoFieldSelectors` enabled globally.

### Audit Structure

The remainder of this review examines every layer of the repository in bottom-up dependency order, evaluating each across the seven requested dimensions (**1. Compile-Time Invariants**, **2. Poka-Yoke Design**, **3. Architecture & Module Boundaries**, **4. Readability & Cognitive Load**, **5. Error Handling & Boundary Hygiene**, **6. Test Suite & Lawfulness**, and **7. Sequenced Refactoring Roadmap**):

- **Section 1:** Core Domain, Algebra, Parsers & Value Types (`src/Domain/**`, `src/Config.hs`, `src/Cli.hs`)
- **Section 2:** Persistence, Transactions, Schema & Background Infrastructure (`src/Db/**`, `migrations/*.sql`, `src/Infra/**`, `app/Main.hs`)
- **Section 3:** HTTP, Servant, Lucid/HTMX Views, `/api/v1` & `--mcp` Boundaries (`src/Api/**`)
- **Section 4:** Test Suite, Generators & Algebraic Lawfulness (`test/**`)
- **Section 5:** Seven-Dimension Cross-Cutting Traceability Synthesis
- **Section 6:** Prioritized 3-Month Refactoring Roadmap (Tier 1, Tier 2, Tier 3)

---

## 1. Core Domain, Algebra, Parsers & Value Types (`src/Domain/**`, `src/Config.hs`, `src/Cli.hs`)

### 1.1 Unsealed Entity Identities & `Parser Int` Narrowing

- **Raw ID Constructors Exported Repo-Wide (`src/Domain/Id.hs:11-24, 56-164`; `src/Domain/Types.hs:34-45`):**
  Every entity ID newtype (`AccountId (..)`, `CategoryId (..)`, `TransactionId (..)`, etc.) exports its raw data constructor alongside `IdKey (..)` (including `unsafeIdFromInt64`). Although `mkPositiveId` (`src/Domain/Id.hs:172-175`) documents the invariant that *"every entity id is a positive, auto-generated database key, so 0 / a negative value is never a legitimate one to carry further"*, nothing enforces this at compile time.
  - **Concrete symptom:** `Domain.Projection.syntheticBudgetTxs` (`src/Domain/Projection.hs:521-523`) fabricates negative IDs (`TransactionId (negate idx)`) so synthetic projection rows can pose as persisted `Transaction` values inside `rolloverMonths`.
  - **JSON Archive `Int` Narrowing & Bypass (`src/Domain/Archive/Codec.hs:258, 265, 299, 337-338, 391, 409, 453-454, 470-471, 506, 509, 554, 561-562, 590-591, 611-614, 650, 667, 688`):** Every entity decoder parses `(o .: "id" :: Parser Int)` instead of `Int64` or `AsPositiveId`, bypassing `mkPositiveId` at decode time and relying on `Domain.Archive.Verify.checkUniquePositive` (`src/Domain/Archive/Verify.hs:230-235`) afterwards—which **forgets to check `TransferId`** (`TransferId 0` or `TransferId (-5)` passes both `Codec` and `Verify`!).
- **Proposed Redesign:** Seal all 11 ID constructors in `Domain.Id`, expose a read-only pattern synonym (`pattern PositiveId :: Int64 -> a` or `.int64` via `HasField`), add `FromJSON`/`ToJSON` for `AsPositiveId` in `Domain.Archive.Codec`, and restrict `unsafeIdFromInt64` via `.hlint.yaml` `within:` to `Db.*` and test generators:

```haskell
-- Before (src/Domain/Id.hs:56-57, src/Domain/Archive/Codec.hs:258)
newtype AccountId = AccountId Int64 deriving stock (Eq, Ord, Show)
-- Caller anywhere can write: AccountId 0 or AccountId (-99)
aid <- AccountId . fromIntegral <$> (o .: "id" :: Parser Int)

-- After (src/Domain/Id.hs + src/Domain/Archive/Codec.hs)
newtype AccountId = AccountId Int64 deriving stock (Eq, Ord, Show) -- constructor NOT exported

instance HasField "raw" AccountId Int64 where
  {-# INLINE getField #-}
  getField (AccountId n) = n

instance IdKey a => FromJSON (AsPositiveId a) where
  parseJSON v = do
    n <- parseJSON @Int64 v
    maybe (fail ("expected positive id, got " <> show n)) (pure . AsPositiveId) (mkPositiveId n)
```

For `Domain.Projection.syntheticBudgetTxs`, introduce a lightweight `BudgetActivity` value (or feed pre-bucketed `(YearMonth, CategoryId, Cents)` / `(YearMonth, Cents)` deltas into `rolloverMonthsWithDeltas`) so projection math never has to forge fake negative `TransactionId`s or lookup a `dummyAcc` (`src/Domain/Projection.hs:632`).

---

### 1.2 Half-Finished Value Sealing ("Parse, Don't Validate" Gaps)

1. **`NonEmptyName` Stranded Unused While Entities Store Raw `Text` (`src/Domain/Validation.hs:53-68`):**
   `AUDIT-29` introduced the sealed `NonEmptyName` newtype, yet **only `ForecastEvent`** (`src/Domain/Projection.hs:151`) uses it. `Account` (`src/Domain/Account.hs:111`), `CategoryGroup` (`src/Domain/Category.hs:31`), `Category` (`src/Domain/Category.hs:86`), `RecurringRule` (`src/Domain/Recurring.hs:92-93`), `ForecastScenario` (`src/Domain/Projection.hs:338`), `ApiToken` (`src/Domain/ApiToken.hs:91`), and `Webhook` (`src/Domain/Webhook.hs:91`) all still store raw `Text`. Worse, `RecurringRuleDraft` (`src/Domain/Recurring.hs:193-201`) seals `PositiveCents`, `RecurringSchedule`, and `DayOfMonth`, yet leaves `name :: Text` and `payeeMatch :: Text` unvalidated, forcing `Db.Recurring` and `Api.Recurring` to call `validateRecurringInputs` downstream.
   - **Zero-churn upgrade path:** Store `NonEmptyName` on `*Draft` and inside the hidden `_accName` / `_catName` / `_rrName` fields; if external views still expect `acc.name :: Text`, `HasField "name" Account Text` can project `nonEmptyNameToText _accName` while making unvalidated draft construction impossible.

2. **`mkInflowTransaction` & `mkSpendingTransaction` Bypass Payee & Date Validation, and `Categorization (..)` Leaks `TransferLeg` (`src/Domain/Transaction.hs:7, 48-62, 128-151`):**
   Unlike `mkAccount` or `mkCategory`, `mkInflowTransaction` and `mkSpendingTransaction` accept raw `Text` (`payee`) and raw `Day` and return a pure `Transaction` (no `Either DomainError`), never calling `Domain.Validation.validatePayee` or verifying the `[1900, 2200]` calendar range. Passing a 200-character or NUL-containing payee constructs a `Transaction` in Haskell that crashes SQLite's `CHECK (length(payee) <= 160)` (`migrations/0001_initial.sql:98`) at write time. Additionally, exporting `Categorization (..)` lets any caller construct `TransferLeg tid sameAccount zeroCents` directly, bypassing `mkTransferPair` (`src/Domain/Transaction.hs:168-177`).
   - **Proposed Redesign:** Introduce a sealed `Payee` newtype (`mkPayee :: Text -> Either DomainError Payee`) and `PayeePattern` (`<= 120` chars, `src/Domain/Import/Rules.hs:173-188`), and replace raw `Categorization` constructors with read-only `COMPLETE` pattern synonyms (`InflowCat`, `CategorizedCat`, `TransferLegCat`) so only `mkInflowTransaction`, `mkSpendingTransaction`, and `mkTransferPair` can mint valid transactions.

3. **Silent Data Drop on Mistyped IBANs (`src/Domain/Account.hs:170-173`; `src/Domain/Types.hs:216-219`):**
   `mkAccount` accepts `rawIban :: Text` and passes it to `mkIban :: Text -> Maybe Iban`, which collapses **both** a blank input (`""`) **and** a malformed/overlong input (e.g., a 35-character copy-paste typo) to `Nothing`. A user who mistypes their IBAN when creating an account gets an account silently created with `iban = Nothing` and zero feedback. Furthermore, `mkIban` accepts `"1"` or `"X"` as a valid IBAN because it only checks `1 <= length <= 34` alphanumeric characters rather than ISO 13616 country-prefix + check-digit structure (`2 ASCII letters + 2 digits + 11..30 alphanumeric`, mod-97 == 1).

```haskell
-- Before (src/Domain/Account.hs:170-173)
mkAccount :: AccountId -> Text -> AccountKind -> Text -> Either DomainError Account
mkAccount aid name kind rawIban =
  (\n -> Account aid n kind Nothing (mkIban rawIban) Nothing) <$> nonEmptyName "account" name

-- After: parse at the edge into Maybe Iban, distinguishing Blank from InvalidIban
parseOptionalIban :: Text -> Either DomainError (Maybe Iban)
parseOptionalIban raw
  | Text.null (normalizeIbanText raw) = Right Nothing
  | otherwise = maybe (Left InvalidIban) (Right . Just) (mkIban raw)

mkAccount :: AccountId -> NonEmptyName -> AccountKind -> Maybe Iban -> Account
mkAccount aid name kind mIban = Account aid name kind Nothing mIban Nothing
```

4. **Unbounded `Data.Time.Day` vs. Clamped `YearMonth` (`src/Domain/Calendar.hs:84-105`):**
   `YearMonth` enforces years in `[1900, 2200]`, whereas `Transaction`, `ForecastEvent`, and `ImportedRow` carry unbounded `Data.Time.Day`. Consequently, `dayToYearMonth` silently clamps out-of-range years (`max 1900 (min 2200 ...)`), meaning an untrusted `Day` (such as `0001-01-01` decoded via `aeson`'s `FromJSON Day` in `Domain.Archive.Codec:455, 620`) has `tx.date == 0001-01-01` while its budget rollover activity silently lands in `1900-01`! Introducing a sealed `LedgerDay` (`[1900-01-01 .. 2200-12-31]`) makes `dayToYearMonth :: LedgerDay -> YearMonth` total, exact, and clamp-free.

5. **Unsealed `ImportHash`, `WebhookUrl`, `Sha256Hex`, and Missing Smart Constructors on `ApiToken` / `Webhook` (`src/Domain/Types.hs:87`, `src/Domain/ApiToken.hs:75-143`, `src/Domain/Webhook.hs:89-232`):**
   - `ImportHash (..)` exports its raw constructor, permitting `ImportHash ""` or whitespace-laden strings.
   - Neither `ApiToken` nor `Webhook` defines a validating smart constructor (`mkApiToken`, `mkWebhook`); both export only `unsafeReconstruct*`.
   - `validateWebhookUrl :: Text -> Either DomainError Text` (`src/Domain/Webhook.hs:165-191`) validates and immediately discards type evidence back to `Text`, and has two edge-case flaws in `isValidHttpsAuthority`:
     1. It extracts `authority = Text.takeWhile (/= '/') rest`, so a pathless URL with a query or fragment (`https://example.com?next=http://foo@bar`) treats `?next=...` as part of the authority (or conversely, `https://169.254.169.254/latest/meta-data/`, `https://localhost/...`, `https://127.0.0.1/...`, and RFC 1918 literals `https://10.0.0.1/...` pass whenever spoken over TLS).
     2. `validateWebhookSecretHex` (`src/Domain/Webhook.hs:215-218`) uses `Char.isHexDigit` (which accepts uppercase `'A'..'F'`), contradicting `Domain.Error.InvalidWebhookSecret`'s contract (`src/Domain/Error.hs:275-279`: *"64 lowercase hex characters"*).

---

### 1.3 Illegal States Still Representable in ADTs & Function Contracts

1. **`ForecastEvent` Flat Cadence/Date Coupling (`src/Domain/Projection.hs:148-159, 473-489`):**
   `Domain.Recurring` sealed `(RecurringCadence, Maybe MonthOfYear)` into `RecurringSchedule` (`ScheduleMonthly | ScheduleQuarterly MonthOfYear | ScheduleAnnual MonthOfYear`), eliminating invalid combinations. `Domain.Projection.ForecastEvent` did not follow suit: it stores `_cadence :: ForecastCadence`, `_startDate :: Day`, `_endDate :: Maybe Day`, and `_expectedDay :: DayOfMonth` as independent fields. When `_cadence == ForecastOnce`, both `_endDate` (comment at line 157: *"ignored for ForecastOnce"*) and `_expectedDay` (`eventOccursInMonth` line 477 fires on `ev.startDate`, ignoring `ev.expectedDay`) are dead fields that can contradict `_startDate`.

```haskell
-- Before (src/Domain/Projection.hs:155-158)
  , _cadence     :: ForecastCadence
  , _startDate   :: Day
  , _endDate     :: Maybe Day -- ^ (>= _startDate when present; ignored for ForecastOnce)
  , _expectedDay :: DayOfMonth

-- After: illegal combinations & inverted date ranges become unrepresentable
data DateRange = DateRange { start :: LedgerDay, end :: Maybe LedgerDay } -- sealed via mkDateRange (end >= start)

data ForecastSchedule
  = ForecastOnceOn LedgerDay
  | ForecastRecurring RecurringCadence DayOfMonth DateRange
  deriving stock (Eq, Show)
```

2. **`VerifiedArchive` Permits Archives That Crash SQLite `CHECK`/`UNIQUE` Constraints Mid-Restore (`src/Domain/Archive/Codec.hs:610-637`; `src/Domain/Archive/Verify.hs:118-220`):**
   `VerifiedArchive` is intended to guarantee that `Db.Archive.restoreLedgerArchive` cannot fail on schema constraints once verification succeeds. However, `forecastEventFromJSON` calls `unsafeReconstructForecastEvent` directly without running `mkForecastEvent`'s cross-field validations, and `validateAndVerifyArchive` omits five schema-enforced invariants from `migrations/0001_initial.sql`:
   - `forecast_events`: `end_date >= start_date` (`0001_initial.sql:191`) and `counterpart_account_id != account_id` (`0001_initial.sql:196`), plus `PlannedExpense` on `Tracking` accounts and mixed-budget-status `PlannedTransfer`s.
   - `forecast_scenarios.name UNIQUE` (`0001_initial.sql:173`): duplicate scenario names pass `Verify` and throw an unhandled SQLite `UNIQUE` exception during restore.
   - `idx_accounts_iban UNIQUE` (`0001_initial.sql:83`): two accounts sharing the same `Just iban` pass `Verify` and crash restore.
   - `transfers.id`: positive `TransferId` check (`ArchiveNonPositiveId`) is missing from `checks` (`src/Domain/Archive/Verify.hs:119-128`).
   - All `Day` fields (`transactions.date`, `forecast_events.start_date`/`end_date`) decode via `aeson`'s unbounded `FromJSON Day` rather than `[1900, 2200]`-bounded `parseIsoDashedDate`.

3. **Redundant `total` Parameter in `allocateBasisPoints` (`src/Domain/Percentage.hs:88-109`):**
   `allocateBasisPoints :: Cents -> [(k, Cents)] -> [(k, BasisPoints)]` takes `total :: Cents` separately from `rows :: [(k, Cents)]` while claiming *"those shares sum to *exactly* `10000` whenever `total > 0`"*. That invariant only holds if the caller manually ensures `total == foldMap snd rows` and every row is non-negative (`>= zeroCents`). Passing `[(k, PositiveCents)]` (or deriving `total` internally after flooring/filtering positive weights) makes drift between `total` and `rows` impossible by construction:

```haskell
-- Before (src/Domain/Percentage.hs:88)
allocateBasisPoints :: Cents -> [(k, Cents)] -> [(k, BasisPoints)]

-- After: total is derived, non-positivity is impossible, sum == 10000Bp holds for all NonEmpty inputs
allocateBasisPoints :: [(k, PositiveCents)] -> [(k, BasisPoints)]
```

4. **Implicit Sorted/Unique List Preconditions on Core Folds (`src/Domain/Budget.hs:480, 530-533`; `src/Domain/Report.hs:90, 141`):**
   `rolloverMonthsWithDeltas`, `buildAccountSnapshots`, and `buildNetWorthSeries` take `[YearMonth]` and `[CategoryId]` with prose warnings that `@months@ must already be in ascending chronological order — this doesn't re-sort or deduplicate it`. If a caller passes duplicate `CategoryId`s or unsorted/duplicate `YearMonth`s, `rolloverMonthsWithDeltas` silently double-folds `rtaAdjustment` (`src/Domain/Budget.hs:581`) and violates Invariant 1. Accepting `Set YearMonth` (iterated via `Set.toAscList`) or a sealed `MonthRange` (`MonthRange { startMonth, endMonth }`) and `IdSet CategoryId` enforces distinct ascending order by type.

---

### 1.4 Poka-Yoke Gaps: Policy-Oblivious Legacy Overloads & Silent DTO Field Loss

1. **Active Bug — `/forecast` and MCP `simulate_forecast` Ignore User & Category Rollover Policies (`src/Domain/Projection.hs:602-641`):**
   When Track Settings (`Step SET-2`) introduced `rolloverMonthsWith :: (CategoryId -> CategoryRolloverPolicy) -> ...`, `Domain.Budget` kept the legacy zero-policy `rolloverMonths` (`const defaultCategoryRolloverPolicy`) exported (`src/Domain/Budget.hs:27, 500-502`). Consequently, `Domain.Projection.projectScenario` (`src/Domain/Projection.hs:641`) calls `rolloverMonths` instead of `rolloverMonthsWith (effectivePolicy settings)`, and `projectScenario` does not even take `UserSettings`!
   - **Impact:** Any user using `CarryCategoryDebt` (YNAB4 red-arrow debt carry), `SweepToRta`, `CapCarryAt`, or per-category overrides sees one budget reality on `/budget` and `/export/budget.csv`, and a **contradictory budget history and future shortfall count** on `/forecast` and MCP `simulate_forecast`.
   - **Fix:** Delete or unexport `rolloverMonths`, `rolloverCategoryMonth`, and `nextCarriedIn` from `Domain.Budget` (moving pure default-policy convenience wrappers to `test/` if desired) so every production caller is forced by the compiler to supply `UserSettings` / `(CategoryId -> CategoryRolloverPolicy)`.

2. **Silent Field Omission in `Domain.Export` JSON (`src/Domain/Export.hs:283-307, 397-425`):**
   `GET /export/ledger.json` (`buildLedgerExport`) was authored in Track G (`Step G-4`) before Track Settings (`SET-1..SET-4`). Because `accountToDto` reads `acc.accountType` via `HasField` rather than pattern-matching `acc.kind :: AccountKind`, and `categoryToDto` reads individual fields via `HasField`, adding `CreditCardAccount paymentCategoryId`, `lastReconciledAt`, `overspendOverride`, `surplusOverride`, `CategoryGoal`, and `UserSettings` produced **zero compiler warnings** in `Domain.Export`, leaving `ledger.json` silently incomplete even at `exportVersion = 1`.

3. **False Invariant Haddocks After Parametric Rollover Upgrade (`src/Domain/Budget.hs:96, 107-110`):**
   - `CategoryMonth.carriedIn` (`line 96`) still reads `-- ^ carried over from the previous month, always >= 0`.
   - `Rollover` (`lines 108-109`) still reads `carry :: Cents -- ^ into the next month, always >= 0` and `rtaAdjustment :: Cents -- ^ impact on Ready to Assign, always <= 0`.
   Under `CarryCategoryDebt`, `carry` and `carriedIn` can be negative (which `carriedDebtTotal` at line 446 explicitly sums!); under `SweepToRta` / `CapCarryAt`, `rtaAdjustment` can be positive. Stale sign-invariant comments on money types are high-risk traps for future maintainers.

---

### 1.5 Algebraic Hygiene, Boolean Blindness & Unbanned Partial Combinators

- **`Num` Derived on `Months` (`src/Domain/Calendar.hs:155-158`):**
  `Domain.Algebra` (`lines 8-12`) rightly refuses to put `Num` on `Cents` so `cents * cents` cannot compile. Yet `Domain.Calendar` derives `deriving (Num) via Int` on `newtype Months = Months Int`, allowing dimensional nonsense (`Months 3 * Months 4`, `abs`, implicit integer literals in `addMonthsChecked 6 ym`). Drop `Num` on `Months`; `Semigroup`/`Monoid`/`Group`/`Abelian` plus an explicit `months :: Int -> Months` constructor cover every legitimate operation.
- **Misnamed Scalar Error Coupling in `mkPositiveCents` (`src/Domain/Algebra.hs:39, 144-147`):**
  `mkPositiveCents` lives in the foundational `Domain.Algebra` module, yet returns `Left RecurringAmountMustBePositive`! Callers in `Domain.Goal:99` must patch this with `first (const GoalTargetMustBePositive)`, while `Domain.Projection.mkForecastEvent` (`src/Domain/Projection.hs:234`) forgets to map it—so submitting a `€0.00` **Forecast Event** surfaces a **`RecurringAmountMustBePositive`** ("Recurring rule amount must be greater than zero") error message to the user! `mkPositiveCents` should either return `Maybe PositiveCents` (like `mkPositiveId` and `mkIban`) or a neutral `AmountMustBePositive` error mapped with context at the call site.
- **Boolean Blindness & Positional Multi-`Cents` Constructors:**
  - Replace `isFixedObligation :: Bool` (`src/Domain/Recurring.hs:98, 200, 243`) with `data ObligationKind = FixedObligation | DiscretionarySubscription` (matching `OpeningBalancePolicy` and `McpWriteMode`).
  - Replace `WebhookEvent`'s positional constructors carrying adjacent `Cents` and `Int` arguments (`CategoryOverspentEvent YearMonth CategoryId Text Cents Cents`, `EnvelopeLowEvent YearMonth CategoryId Text Cents Cents`, `InflowReceivedEvent Day AccountId Cents Cents`, `ImportSyncCompletedEvent AccountId Int Int` at `src/Domain/Webhook.hs:244-253`) with named payload records per constructor (`CategoryOverspentPayload { month, categoryId, categoryName, shortfall, readyToAssign }`). Under `NoFieldSelectors` (already enabled in `package.yaml:53`), dedicated payload records trigger zero `-Wpartial-fields` warnings while making `shortfall` vs. `readyToAssign` transposition impossible.
- **Partial List Functions & `[Char]` Unpacking Slipping Past `.hlint.yaml`:**
  - `src/Domain/Archive/Verify.hs:358`: `cumulativeDeltas = scanl1 (<>) monthDeltaTotals` uses partial `Prelude.scanl1` (replace with total `drop 1 (scanl (<>) zeroCents monthDeltaTotals)`).
  - `src/Domain/Projection.hs:669`: `minimumBy (comparing ...)` uses partial `Data.List.minimumBy` behind a `null` guard (replace with `NE.nonEmpty` + `foldl1'`/`sconcat` over `Data.Semigroup.Min`).
  - Add `foldl1`, `foldl1'`, `foldr1`, `scanl1`, `scanr1`, `maximumBy`, and `minimumBy` to `.hlint.yaml`'s total-functions ban list.
  - `src/Domain/Recurring.hs:258`: `clampDayInMonth :: YearMonth -> Int -> Day` should take `DayOfMonth` instead of raw `Int`, removing `dayOfMonthToInt` unwrapping at all four call sites and eliminating its redundant `max 1` guard.
  - `src/Domain/Import/Csv.hs:64-87`: `parseCsvRows` unpacks the entire decoded CSV (`up to 10 MiB`) into `String` (`[Char]`) and builds reversed `[Char]` accumulators (~250+ MB heap for a 10 MiB upload); rewrite over `Text` slices (`Text.span`/`Text.uncons`) + `Data.Text.Lazy.Builder`.
- **Config & CLI Validation Order & Unsealed Primitives (`src/Config.hs:27-50`, `src/Cli.hs:67-71`, `app/Main.hs:62-63`):**
  `Config` exports raw `Int` (`configPort`), `FilePath` (`configDbPath`), and `Maybe Int` (`configSqlTraceMs`), and `loadConfig :: IO Config` calls `exitFailure` directly inside library code *before* `applyCliOverrides` runs in `app/Main.hs:63`. Thus, an invalid `BUCKTRACKER_PORT` env var aborts `bucktracker-exe --port 9000` (which explicitly overrode it!) and aborts `bucktracker-exe --mcp` / `--integrity-check` (which never bind a port!). Seal `Port` (`Word16`, `1..65535`), `NonEmptyFilePath`, and `TraceThresholdMs`, resolve raw env + CLI overrides *before* parsing only the settings required by the selected `CmdAction`, and return `Either ConfigError RuntimeConfig` to `app/Main.hs`.

---

## 2. Persistence, Transactions, Schema & Background Infrastructure (`src/Db/**`, `migrations/*.sql`, `src/Infra/**`, `app/Main.hs`)

### 2.1 Transaction Capability Tokens Bypassed via `DbConn` Laundering & `*InTx` Leaks

`AUDIT-21` and `AUDIT-39` introduced opaque `ReadTx` and `WriteTx` capability tokens (`src/Db/Tx.hs:98-132`) so multi-statement reads and writes prove at compile time that they execute inside an active `BEGIN DEFERRED` snapshot or `BEGIN IMMEDIATE` write lock. However, three leaks currently undermine that guarantee:

1. **Multi-Statement `*InTx` Writes Exported Over Bare `DbConn` (`src/Db/Transaction.hs:22, 24, 27, 149-197`):**
   `Db.Transaction` exports `insertInflowInTx`, `insertSpendingInTx`, and `insertTransferWithHashesInTx` taking **`DbConn`** rather than **`WriteTx`**. Calling `insertSpendingInTx` or `insertTransferWithHashesInTx` on an un-transactional `DbConn` compiles cleanly and executes 2–3 separate `INSERT` statements (`transactions` + `transaction_lines`, or `transfers` + two `transactions` legs) with **no SQLite transaction at all**, risking partial/orphan writes on mid-flight errors. Compare lines 265–278 of the same module (`insertInflowRowsTx :: WriteTx -> ...`), which properly require `WriteTx`.
2. **Nested-Transaction Time Bombs via `DbConn` Calls Inside Open Transactions:**
   Multiple write transactions call top-level `DbConn`-taking functions while a `BEGIN IMMEDIATE` lock is already open on that connection:
   - `Db.Category.archiveCategoryGroupIfEmpty` (`src/Db/Category.hs:226-230`) calls `listCategoriesInGroup dbConn gid`
   - `Db.Assignment.moveAssignment` (`src/Db/Assignment.hs:148-168`) calls `listAssignmentsForMonth dbConn ym` and `setAssignment dbConn`
   - `Db.Recurring.updateRecurringRule` / `unarchiveRecurringRule` / `applyFundingPlan` (`src/Db/Recurring.hs:238, 272, 292-294`) call `getRecurringRule dbConn`, `listRecurringRules dbConn`, `listCategories dbConn`, and `listAssignmentsForMonth dbConn`
   - `Db.PayeeRule.unarchivePayeeRule` (`src/Db/PayeeRule.hs:205`) calls `getPayeeRule dbConn`
   - `Db.Forecast.insertForecastEvent` / `upsertAccountRate` (`src/Db/Forecast.hs:284, 328-330, 378`) call `getAccount dbConn`
   Today these survive **only by accident** because those specific callees do not open `withReadTx`. If any of them is later wrapped in `withReadTx` (just as `MOD2-03` wrapped `listAllTransactions` at `src/Db/Transaction.hs:135-136`), SQLite will fail at runtime with `SQLITE_ERROR: cannot start a transaction within a transaction`.
3. **Ubiquitous `wrapDbConn (readTxConn tx)` Laundering (`src/Db/Budget.hs:186, 201`; `src/Db/Transaction.hs:236, 246-247, 256`; `src/Db/Export.hs:55-59`; `src/Db/Archive.hs:70-74, 79`; `src/Db/Import.hs:100, 102, 117, 171, 252, 275`):**
   Even where `listAccountsTx`, `listCategoryGroupsTx`, `listCategoriesTx`, `loadCategoryGoalsTx`, and `getUserSettingsTx` already exist, snapshot loaders repeatedly launder `ReadTx` / `WriteTx` back into `DbConn` via `wrapDbConn (readTxConn tx)` (which also silently strips `dbConnSqlTraceMs` to `Nothing` at `src/Db/Handle.hs:46`).

- **Proposed Redesign:** Separate **idle connection handles** (`DbConn`, capable only of opening a top-level `withReadTx` / `withWriteTx` / `withWriteTxE` or single atomic autocommit statements) from **in-transaction tokens** (`ReadTx`, `WriteTx`). Delete `wrapDbConn` from internal `Db.*` query composition, re-type `*InTx` helpers to take `WriteTx`, and expose `*Tx` (`ReadTx -> ...`) variants for every single-table query:

```haskell
-- Before (src/Db/Transaction.hs:164-173 & src/Db/Import.hs:274-275)
insertTransferWithHashesInTx
  :: DbConn -> (AccountId, AccountId) -> Day -> TransactionStatus -> Cents
  -> (Maybe ImportHash, Maybe ImportHash) -> IO (Either DomainError (Transaction, Transaction))
-- Called via: Transaction.insertTransferWithHashesInTx (wrapDbConn (writeTxConn tx)) ...

-- After: impossible to invoke outside BEGIN IMMEDIATE; zero wrapDbConn laundering
insertTransferWithHashesTx
  :: WriteTx -> (AccountId, AccountId) -> LedgerDay -> TransactionStatus -> PositiveCents
  -> (Maybe ImportHash, Maybe ImportHash) -> ExceptT DomainError IO (Transaction, Transaction)
```

---

### 2.2 Invariant-Bypassing Raw Helpers Leaked in `Db.*` Export Lists

Several repository modules export **both** a precondition-enforcing domain mutation **and** the unguarded raw SQL helper underneath it over the public `DbConn` boundary:

| Module | Guarded Public Entry Point | Leaked Unguarded Sibling (Bypasses Invariants) |
|---|---|---|
| `src/Db/Account.hs:14-15` | `archiveAccountIfClean` (enforces `balance == 0` & all `Reconciled`) | `archiveAccount :: DbConn -> AccountId -> IO ()` |
| `src/Db/Category.hs:11-12` | `archiveCategoryGroupIfEmpty` (enforces no active child categories) | `archiveCategoryGroup :: DbConn -> CategoryGroupId -> IO ()` |
| `src/Db/Budget.hs:36` vs `src/Db/Category.hs:22` | `Db.Budget.archiveCategoryIfClean` (enforces `available == 0` for `>= today` & no active recurring rules) | `Db.Category.archiveCategory :: DbConn -> CategoryId -> IO ()` |
| `src/Db/Assignment.hs:6, 8` | `setAssignmentIfActive` (rejects unknown/archived category) | `setAssignment :: DbConn -> CategoryId -> YearMonth -> Cents -> IO ()` |
| `src/Db/Transaction.hs:38-39` | `reconcileAccountIfMatches` (verifies `clearedBalance == statementBalance` & stamps `last_reconciled_at`) | `reconcileAccount :: DbConn -> AccountId -> IO ()` |

- **Poka-Yoke Fix:** Unexport `archiveAccount`, `archiveCategoryGroup`, `setAssignment`, and `reconcileAccount` from public `DbConn` APIs (keep `archiveCategoryTx :: WriteTx -> CategoryId -> IO ()` internal to `Db.*` for `Db.Budget.archiveCategoryIfClean`). Every external caller (`Api.*`, `Api.V1`, `Api.Mcp`) is then mechanically forced through the invariant-checked path.

---

### 2.3 Contradictory Row-Corruption & Constraint Policies Across `Db.*`

1. **Four Incompatible Behaviors When a Stored Row Violates a Domain Invariant:**
   - **Silent Financial Fallback (Dangerous):** `Db.Category.resolveSurplusOverride` (`src/Db/Category.hs:104-106`) and `Db.Settings.assembleUserSettings` (`src/Db/Settings.hs:85-97`) swallow `Left` from `mkSurplusPolicy` via `either (const Nothing)` / `fromRight defaultUserSettings.defaultSurplusPolicy`. A corrupt surplus policy column silently alters envelope rollover math without logging or failing! Similarly, `scopesFromText` (`src/Domain/ApiToken.hs:68-69`) and `webhookEventTypesFromText` (`src/Domain/Webhook.hs:74-75`) silently drop unrecognized tokens.
   - **Uncatchable Private `Exception`s:** `Db.Goal` throws `CorruptCategoryGoalRow` (`src/Db/Goal.hs:53`), `Db.Recurring` throws `CorruptRecurringRuleRow` (`src/Db/Recurring.hs:98`), `Db.PayeeRule` throws `CorruptPayeeRuleRow` (`src/Db/PayeeRule.hs:78`), and `Db.Forecast` throws `CorruptForecastEventRow` (`src/Db/Forecast.hs:446`)—**none of those four exception types are exported from their modules**, making them impossible for callers or tests to catch by type (unlike `Db.Transaction.Row.CorruptRow` and `Db.Forecast.CorruptForecastRow`, which *are* exported).
   - **`RowParser` `ConversionFailed`:** `Db.Field` (`AsTextEnum`, `Iban`, `yearMonthField`—note `src/Db/Field.hs:202` misreports `InvalidYear` as `"invalid month in (year, month) pair"`) and `Db.Account.accountKindField` (`src/Db/Account.hs:57-62`) fail cleanly inside `sqlite-simple`'s `FromRow` machinery.
   - **Unvalidated Coercions:** `Db.Field` (`src/Db/Field.hs:57-89, 104-105`) derives `FromField` via raw `Int64` for all 11 ID types (accepting `<= 0` instead of `AsPositiveId`) and raw `Text` for `ImportHash`, while `Account`/`Category`/`Transaction` skip `nonEmptyName`/`validatePayee` on read.
   - **Recommendation:** Never silently default financial policy fields (`resolveSurplusOverride`, `assembleUserSettings`). Standardize on `RowParser` `ConversionFailed` (via `FromField` instances on `AsPositiveId`, `NonEmptyName`, `Payee`, `LedgerDay`, and multi-column `RowParser` helpers) plus a single exported `DataIntegrityError` exception type for multi-query invariant failures (e.g., categorized transaction missing `transaction_lines`). Eliminate the three remaining `{-# OPTIONS_GHC -Wno-orphans #-}` pragmas in `Db.Account`, `Db.Category`, and `Db.Assignment` by using 5-line private `Raw*Row` structs matching the other seven repository modules.

2. **Unhandled SQLite Constraint Exceptions Escaping as HTTP `500`s:**
   - **Duplicate Account IBAN (`src/Db/Account.hs:97-125, 201-202`):** `migrations/0001_initial.sql:83` enforces `CREATE UNIQUE INDEX idx_accounts_iban ON accounts (iban) WHERE iban IS NOT NULL`, yet neither `insertAccount` nor `setAccountIban :: DbConn -> AccountId -> Maybe Iban -> IO ()` checks uniqueness or maps the constraint to a `DuplicateAccountIban` `DomainError`. Linking an already-used IBAN throws a raw `SQLError` (`500 Internal Server Error`).
   - **Unvalidated `payee` and `ApiToken` Writes (`src/Db/Transaction/Write.hs:79-89, 160-170`; `src/Db/Transaction/Edit.hs:273-304`; `src/Db/ApiToken.hs:71-91`):** `insertInflow`, `insertSpending`, `updateInflow`, and `updateSpending` accept raw `Text` without running `validatePayee`, and `insertApiToken` accepts raw `name :: Text`, `scopes :: Set TokenScope`, and `tokenHash :: Text` returning bare `IO ApiToken` without checking `nonEmptyName`, non-empty `scopes`, or 64-hex `token_sha256`. Any violation from a non-UI caller (`/api/v1`, `--mcp`) hits SQLite `CHECK` constraints as an unhandled exception.
   - **Missing vs. Archived Category Inconsistency (`src/Db/Sql.hs:45-56` vs. `src/Db/Assignment.hs:68-74`):** `Db.Assignment.requireActiveCategoryTx` distinguishes `UnknownCategoryId cid` from `ArchivedCategory` (albeit using two SQL queries instead of one `SELECT archived_at IS NULL FROM categories WHERE id = ?`), whereas `Db.Sql.requireActiveCategory` (used by `insertSpending`, `setCategoryGoal`, and `insertForecastEvent`) reports a nonexistent `CategoryId 99999` as `Left ArchivedCategory`! Unify `Db.Sql.requireActiveCategoryTx` on a single `SELECT archived_at IS NULL` query returning `UnknownCategoryId cid` when absent and `ArchivedCategory` when archived.

---

### 2.4 Performance, Telemetry & Operational Traps in `Db.*` and `Infra.*`

1. **`BUCKTRACKER_SQL_TRACE_MS` Is Silently Inert on 99% of Queries (`src/Db/Sql.hs:65-89`, `src/Db/Handle.hs:46`):**
   Setting `BUCKTRACKER_SQL_TRACE_MS` prints `"bucktracker: SQL trace enabled"` at boot (`src/Db/Pool.hs:76`), giving operators confidence that slow SQL is being monitored. In reality, **`traceSlowQuery` is only called inside `Db.Sql.queryScalar`** (`src/Db/Sql.hs:66`—used solely by `Db.Account.archiveAccountIfClean`!). None of `queryRead`, `queryRead_`, `queryExists`, `listAllTransactions`, `fetchAllLinesGrouped`, `insertSpending`, or `commitImportBatch` ever invoke `traceSlowQuery`, and `wrapDbConn` (`src/Db/Handle.hs:46`) zeroes out `traceMs` to `Nothing`. Route all `Db.*` queries and `execute`/`executeMany` calls through `Db.Sql` runners carrying `ReadTx`/`WriteTx` (with `traceMs` preserved inside `ReadTx`/`WriteTx`), or attach SQLite's native C-level profile callback via `direct-sqlite` so 100% of statements are traced automatically.

2. **Redundant Full-Table Assignment Scan & Duplicate Rollover Fold on `/forecast` (`src/Db/Forecast.hs:583-600`):**
   `loadForecastSnapshot` calls `loadBudgetHistorySnapshotTx tx ym` (which scans all `assignments` + `transactions` and runs `rolloverMonthsWith` across the entire ledger history, then discards `assignments`), and on line 587 immediately runs `listAllAssignmentsTx tx` **a second time** so `Api.Forecast` can run `projectScenario` (which re-folds the entire historical ledger **a second time**!). Including `assignments :: [Assignment]` on `BudgetHistorySnapshot` (or factoring a raw `LedgerInputsSnapshot` below `loadBudgetHistorySnapshotTx`) eliminates both the duplicate table scan and the wasted rollover pass.

3. **`Db.Maintenance.eraseAllLedgerData` Mutates Pooled Connection Pragma & Ignores WAL Truncation Busy Status (`src/Db/Maintenance.hs:30-64`):**
   - `execute_ conn "PRAGMA secure_delete = ON"` (`line 32`) permanently mutates one connection in the 4-connection pool when called via `POST /settings/erase-ledger` (`eraseAllLedgerDataConn`), because it is never reset in `finally` (contrast `Db.Migrations.applyMigration` at `src/Db/Migrations.hs:222-224`).
   - `execute_ conn "PRAGMA wal_checkpoint(TRUNCATE)"` (`line 52`) discards the `(busy, log, checkpointed)` row returned by SQLite. Under a 4-connection pool, if another connection holds a read snapshot, `busy == 1` and the `-wal` file is **not** truncated—silently violating the forensic GDPR erasure guarantee documented at lines 23–29.
   - Furthermore, `Db.Archive.restoreLedgerArchive` under `ReplaceWithBackup` (`src/Db/Archive.hs:163`) calls `eraseAllLedgerData`, **wiping all `api_tokens` and `webhooks`**, whereas `isLedgerEmpty` (`src/Db/Archive.hs:184-195`) ignores `api_tokens` and `webhooks`.

4. **Circular-Dependency Workarounds Between `Db.Account`, `Db.Category`, `Db.Transaction`, and `Db.Recurring`:**
   - `Db.Account.archiveAccountIfClean` (`src/Db/Account.hs:241-270`) re-implements `Domain.Budget.accountBalance` in two raw SQL `SUM(...)` queries because importing `Db.Transaction` would create a cycle (`Db.Transaction.Write -> Db.Account`).
   - `Db.Transaction.loadAccountsSnapshot` (`src/Db/Transaction.hs:228-238`) lives in `Db.Transaction` rather than `Db.Account` for the same reason.
   - `Db.Category.hasActiveRecurringRules` (`src/Db/Category.hs:362-371`) queries `recurring_rules` directly because `Db.Recurring -> Db.Category` would cycle.
   - **Clean Structural Fix:** Split low-level single-table CRUD (`Db.Table.{Account,Category,Transaction,Assignment,Recurring,...}`) from cross-table snapshot & atomic command orchestrators (`Db.Snapshot`, `Db.Command` / `App.Service.*`). Single-table modules never import one another, eliminating every cycle workaround and raw SQL balance re-derivation.

5. **Transaction Edits Churn Primary Keys & `reconcileAccountIfMatches` Has Nested-`Either` Ergonomics (`src/Db/Transaction/Edit.hs:116-130, 206-220`):**
   - `withReplaceable` implements edits via `DELETE` + `INSERT`, churning `TransactionId` (and `TransferId` + `transfers.created_at`) on every typo fix. Now that `/api/v1/transactions` exposes `TransactionId` externally, an in-place `UPDATE transactions` + `DELETE`/`INSERT` of `transaction_lines` preserves stable primary keys across edits.
   - `reconcileAccountIfMatches` returns `IO (Either DomainError (Either Cents ()))` and fails to reject archived accounts (`requireActiveAccount`). Flatten the return type to `IO (Either DomainError ReconcileOutcome)` (`data ReconcileOutcome = ReconciledOk | ReconcileMismatch Cents`) and guard against reconciling archived accounts.

6. **Schema Hardening Gaps (`migrations/0001_initial.sql`, `migrations/0002_api_tokens_and_webhooks.sql`):**
   - **Missing Singleton Baseline Index (`0001_initial.sql:171-178`):** `forecast_scenarios` lacks `CREATE UNIQUE INDEX idx_forecast_scenarios_baseline ON forecast_scenarios (is_baseline) WHERE is_baseline = 1`, leaving the "at most one baseline scenario" invariant unenforced at the DDL level.
   - **Lenient Date & Text `CHECK`s (`0001_initial.sql:97-98, 190-191`):** `CHECK (length(date) = 10)` accepts arbitrary 10-char strings (tighten with `GLOB '[12][09][0-9][0-9]-[01][0-9]-[0-3][0-9]' AND date BETWEEN '1900-01-01' AND '2200-12-31'`).

7. **Background Webhook Worker Retries Permanent `4xx` Failures & Drops Queued Events on Shutdown (`src/Infra/Webhook.hs:151-195`):**
   - In `deliverToWebhook` (`lines 166-168`), the wildcard `_ -> attempt rest` treats permanent client errors (`400`, `401`, `403`, `404`, `410`, `422`) identically to transient `5xx`/network failures, sleeping `1s + 5s + 30s = 36s` on the **single** sequential worker thread and stalling all subsequent events in the bounded 256-slot queue. Retry only on transport exceptions, `408`, `429`, and `5xx`.
   - `withWebhookWorker` (`line 195`) cancels `workerLoop` abruptly via `withAsync` on shutdown instead of signaling an STM close flag and draining already-enqueued events within Warp's graceful-shutdown window.


---

## 3. HTTP, Servant, Lucid/HTMX Views, `/api/v1` & `--mcp` Boundaries (`src/Api/**`)

At **12,400 LOC across 38 modules** (43% of production code), `src/Api/**` has outgrown thin transport translation. Track 9 (`Api.V1`, `Api.Mcp`, `Api.Auth.Token`, `Infra.Webhook`) turned Bucktracker from a single-UI web app into a **four-surface system** (HTML full-page forms, HTMX partial/OOB swaps, Bearer-authenticated `/api/v1/*` JSON, and stdio JSON-RPC `--mcp`), yet **no intermediate Application / Use-Case layer was introduced**. Consequently, multi-step business workflows (input validation, `WriteTx` execution, post-commit budget snapshot reloading, overspending detection, and webhook emission) are hand-assembled inside individual HTTP and MCP handlers—and they have already diverged in ways that cause silent data/event loss, HTTP `500`s, and full process crashes.

### 3.1 Missing Use-Case Layer & Four-Surface Behavioral Drift (`Api.*` vs. `Api.V1` vs. `Api.Mcp`)

1. **Unvalidated Inputs Crashing `/api/v1` (`500`) and Terminating `--mcp` (`src/Api/V1.hs:241-251, 309-311`, `src/Api/Mcp.hs:137, 195, 547-567`):**
   - HTML handlers (`src/Api/Transactions.hs:534, 570`) validate payees via `Domain.Validation.validatePayee` (non-blank, `<= 160` chars, no control characters) and parse dates via `Domain.Validation.parseFormDay` (`[1900, 2200]` calendar guard).
   - `Api.V1.createTransactionHandler` (`src/Api/V1.hs:241, 251`) and `Api.V1.importSyncHandler` (`lines 309-311`) pass `Autodocodec`-decoded `req.payee` and `req.date` straight into `Db.insertInflow` / `Db.insertSpending` / `Db.commitImport` with **zero** `validatePayee` or `[1900, 2200]` `Day` validation:
     - A JSON payee containing `\0` or `\n` bypasses `validatePayee` and is persisted verbatim (contaminating CSV exports and terminal logs).
     - A JSON payee `> 160` characters or `""` violates SQLite's `CHECK(length(trim(payee)) > 0 AND length(payee) <= 160)` (`migrations/0001_initial.sql:57`), throwing an uncaught `SQLite.SQLError` (`ErrorConstraint`) that escapes Servant as an unhandled **HTTP `500`**.
   - Worse, `Api.Mcp.toolRecordQuickExpense` (`src/Api/Mcp.hs:547-567`) checks only `nonBlank "payee"` (ignoring `maxPayeeLength = 160` and `Char.isControl`), and `Api.Mcp.handleMcpLine` -> `dispatchRpc` -> `dispatchToolCall` (`src/Api/Mcp.hs:139-227`) has **no `tryAny` guard around tool execution**—directly contradicting line 137's Haddock (`"never throws: even an unparseable input line comes back as a valid JSON-RPC -32700 Parse error"`). An LLM passing a 161-character merchant description throws `SQLError` out of `runMcpStdio`'s `loop` (`lines 118-132`) and **kills the entire `bucktracker-exe --mcp` server process**.
   - Similarly, `Api.Settings.validateTokenName` (`src/Api/Settings.hs:236-243`) re-invents `Domain.Validation.nonEmptyName` (`maxLength = 80`) without stripping/rejecting `Char.isControl`.

2. **Sign-Convention Trap & Zero-Cent Acceptance on `POST /api/v1/transactions` (`src/Api/V1.hs:236-263`, `src/Api/V1/Dto.hs:258-291`):**
   - Both the HTML register (`src/Api/Transactions.hs:921`, `negateCents centsAmt`) and MCP `record_quick_expense` (`src/Api/Mcp.hs:291, 553`, `"Expense amount in positive integer euro cents"`, `negateCents (cents amt)`) accept positive expense cents and negate them into stored outflow lines.
   - `Api.V1`'s `toDomainLine` (`src/Api/V1.hs:236`) passes `cents l.amountCents` **un-negated** into `Db.insertSpending`, while `CreateTransactionRequest` / `SplitLineInput`'s `HasCodec` descriptions (`src/Api/V1/Dto.hs:267-290`) say only `"Line amount in integer euro cents"` / `"Signed integer euro cents"`. An API consumer sending `"amountCents": 1250` for a €12.50 coffee silently records a **+€12.50 refund**, increasing category `Available` instead of spending from it! Furthermore, `POST /api/v1/transactions` accepts `amountCents: 0` on both `"inflow"` and `"spending"` lines (rejected in HTML by `parseNonZeroSignedEuros`, `src/Api/Transactions/Form.hs:91-93`).

3. **Dead Webhook Event (`EventEnvelopeLow`) & Inconsistent Webhook Emission Across Surfaces:**
   - `Domain.Webhook` defines `EventEnvelopeLow` (`"budget.envelope_low"`, `src/Domain/Webhook.hs:52, 69-74, 248`) and `/settings/webhooks` (`src/Api/View/Settings.hs:179`) renders a checkbox letting users subscribe to `"budget.envelope_low"`, yet **`EnvelopeLowEvent` is never constructed or emitted anywhere in the repository**. Either wire it to a well-defined threshold or remove the dead constructor before external consumers build dead integrations against it.
   - Webhook emission for the remaining three events depends arbitrarily on *which* endpoint mutated the ledger:
     - `Api.Mcp.toolRecordQuickExpense` (`src/Api/Mcp.hs:547-555`) never dispatches `CategoryOverspentEvent` (in fact, `--mcp` in `src/Cli.hs:105` never starts `withWebhookWorker`, silently dropping outbound webhooks for any mutation made via Claude/MCP).
     - `Api.Transactions.editSpendingHandler` (`src/Api/Transactions.hs:588-594`) and `editInflowHandler` (`lines 548-555`) emit **zero** webhooks even when an edit pushes a category into overspending or adds inflow.
     - `Api.Import.runCommitSteps` (`src/Api/Import.hs:449`) and `Api.V1.importSyncHandler` (`src/Api/V1.hs:297`) emit `ImportSyncCompletedEvent`, but never `InflowReceivedEvent` or `CategoryOverspentEvent` when imported rows bring in salary or overspend an envelope.

4. **Broken Cross-Month Search in `/api/v1/transactions` & MCP `query_transactions` (`src/Api/V1.hs:189-199`, `src/Api/Mcp.hs:398-408`):**
   - On the HTML register, `Api.Transactions.resolveMonthScope` (`src/Api/Transactions.hs:399-415`) widens `monthScope` to `Nothing` whenever `q`, `from`, `to`, `min`, or `max` is supplied without an explicit `?month=`, enabling global ledger search.
   - Both `Api.V1.listTransactionsHandler` and `Api.Mcp.toolQueryTransactions` construct `(defaultTransactionFilter ym) { queryText = ... }` (`monthScope = Just ym`) when `mMonth` is `Nothing`! Calling `GET /api/v1/transactions?q=Laptop` or MCP `query_transactions({"payeeQuery": "Laptop"})` silently searches **only the current calendar month** and returns `[]` for last month's purchase. Additionally, neither surface validates `dateFrom <= dateTo` or `minCents <= maxCents` (unlike `Api.Transactions.buildTransactionFilter`, `lines 370-377`).

5. **Divergent `MoveSource` Wire Grammars (`src/Api/Budget.hs:611-613` vs. `src/Api/V1.hs:347-353` & `src/Api/Mcp.hs:623-629`):**
   - HTML `POST /budget/move` parses `"rta"` or `"category:<id>"`, whereas `POST /api/v1/budget/move` and MCP `cover_overspent_category` parse `"rta"` or bare decimal `"<id>"` (rejecting `"category:5"`).

- **Concrete Redesign — Introduce `src/App/LedgerService.hs` as the Single Command/Query Seam:**
  Extract all multi-step domain orchestration out of `Api.*`, `Api.V1`, and `Api.Mcp` into pure-data commands executed by a single service layer over `(DbPool, Maybe WebhookDispatcher, IO UTCTime)`:

  ```haskell
  -- Proposed in src/App/LedgerService.hs:
  data RecordSpendingCmd = RecordSpendingCmd
    { accountId :: AccountId
    , date      :: BoundedDay        -- [1900..2200] enforced at parse boundary
    , payee     :: PayeeText         -- 1..160 non-control chars enforced at parse boundary
    , lines     :: NonEmpty NonZeroLine
    }

  data SpendingOutcome = SpendingOutcome
    { transactionId      :: TransactionId
    , snapshot           :: BudgetHistorySnapshot  -- loaded AT MOST ONCE post-commit
    , overspentEnvelopes :: [(Category, Cents)]
    }

  recordSpending :: AppEnv -> RecordSpendingCmd -> ExceptT DomainError IO SpendingOutcome
  ```
  HTML, `/api/v1`, and `--mcp` become 10-line adapters that parse their wire format into `RecordSpendingCmd`, call `recordSpending`, and project `SpendingOutcome` to `Html ()` or `Value`—guaranteeing identical validation, single-snapshot reads, and uniform webhook dispatch across every surface.

### 3.2 Snapshot Discipline & Multi-Query Read Races in Handlers

1. **Double Full-Ledger Snapshot Reload on Every UI Inflow & Spending Write (`src/Api/Transactions.hs:537, 578, 797`, `src/Api/V1.hs:255-256`):**
   - Track UX's `UX4-03` explicitly consolidated post-mutation rendering onto a single `Db.loadBudgetHistorySnapshot` call (`renderFragmentWithCta`, `line 797`). Track 9's webhook wiring (`emitInflowReceived`, `line 537`; `emitNewlyOverspent`, `line 578`) added a **second** full `db Db.loadBudgetHistorySnapshot` (re-scanning `accounts`, `category_groups`, `categories`, `transactions`, `transaction_lines`, `assignments`, and `user_settings`, plus re-folding `rolloverMonthsWith` over all ledger history) immediately before calling `renderFragmentWithCta`!
   - Likewise, `Api.V1.createTransactionHandler` (`src/Api/V1.hs:255-256`) calls `db Db.loadBudgetHistorySnapshot` (which already contains `snap.categories`) and on the very next line calls `db Db.listCategories` a second time.

2. **Unlocked Multi-Connection Reads Breaking Snapshot Isolation:**
   - Because `db :: (DbConn -> IO a) -> Handler a` (`src/Api/Monad.hs:111-112`) checks out and releases a pool connection *per call*, issuing consecutive `db` calls in a handler reads across multiple unlocked points in time:
     - `Api.Forecast.renderPage` (`src/Api/Forecast.hs:207-208`) runs `settings <- db Db.getUserSettings` followed by `snap0 <- db Db.loadForecastSnapshot`—even though `snap0.settings` (`src/Db/Forecast.hs:139`) **already loaded `UserSettings` inside `loadForecastSnapshot`'s `ReadTx`**!
     - `Api.Reports.reportsHandler` (`src/Api/Reports.hs:78, 83`), `Api.Categories.renderFragment` (`src/Api/Categories.hs:142-143`), `Api.Settings.renderFragment` (`src/Api/Settings.hs:321-323`), `Api.Import.runPreviewSteps` / `runCommitSteps` (`src/Api/Import.hs:349-351, 417-420`), and `Api.Transactions.quickAddHandler` (`src/Api/Transactions.hs:880-881, 908-909`) each make 2–4 separate `db` calls without a shared `withReadTx`.
     - `Api.Settings.toggleWebhookHandler` (`src/Api/Settings.hs:292-295`) loads `db Db.listWebhooks`, searches in Haskell, and calls `db (Db.setWebhookEnabled wid (not hook.isEnabled))` outside a transaction (a classic check-then-act race replaceable by a single `UPDATE webhooks SET is_enabled = 1 - is_enabled WHERE id = ?`).

### 3.3 Error Status Fragmentation, Middleware `/api/v1` Edge Cases & Servant Types

1. **Five Competing HTTP Error-Status Protocols Across Nine Page Modules:**
   - **Protocol A (`UVerb` `[PageResponse 200, PageResponse 422]`):** `Api.Accounts`, `Api.Budget`, `Api.Transactions` return semantic `422 Unprocessable Entity` (configured to swap cleanly in `static/app.js` `htmx.config.responseHandling`).
   - **Protocol B (`Post '[HTML] (Html ())` always `200 OK` on validation failure):** `Api.Forecast` (`src/Api/Forecast.hs:62-97`), `Api.Categories` (`src/Api/Categories.hs:38-55`—which also still renders via legacy `pageOrFragment` without the persistent Accounts Strip!), `Api.Settings` (`src/Api/Settings.hs:45-64`—where `createTokenHandler`, `revokeTokenHandler`, and `createWebhookHandler` also omit `Header "HX-Request" Text` and hardcode `Nothing` for `hx`), and `Api.Import` preview (`src/Api/Import.hs:360`).
   - **Protocol C (`303 See Other` PRG + `throwError err400`/`err404` HTML bodies):** `Api.Recurring` (`src/Api/Recurring.hs:108-123`).
   - **Protocol D (Mixed `200` vs. `400` in the same handler):** `Api.Import.runCommitSteps` returns `200 OK` when the target account ID is unknown/archived (`src/Api/Import.hs:422`), `400 Bad Request` when row form parsing fails (`line 436`), and `400 Bad Request` when `Db.commitImport` returns a `DomainError` (`line 443`, even for `422` domain errors!).
   - **Protocol E (`ExceptT (Int, Html ())` with dead `200` left-branches):** `Api.Export.exportRestoreJsonHandler` (`src/Api/Export.hs:234-286`) and `Api.Settings.eraseLedgerHandler` (`src/Api/Settings.hs:176-198`) use raw `Int` status codes (`throwE (400, ...)`, `throwE (422, ...)`, `throwE (500, ...)`), forcing unreachable fallback branches (`200 -> pure body; _ -> throwHtml status500 body`) to satisfy exhaustiveness.
   - **Lossy `DomainError -> 422` Flattening in `/api/v1` (`src/Api/Auth/Token.hs:120-121`):** `hoistDomainError` maps *every* `DomainError` to `422 "validation_error"`, even when the error is a missing entity (`UnknownAccountId`, `UnknownCategoryId`, `UnknownTransactionId` -> `404 Not Found`) or a state conflict (`CannotModifyReconciledTransaction`, `DuplicateIban` -> `409 Conflict`).

   ```haskell
   -- Proposed in src/Api/Error.hs: total, exhaustive status classification
   data ErrorStatus = Status400 | Status404 | Status409 | Status422

   domainErrorStatus :: DomainError -> (ErrorStatus, Text)
   domainErrorStatus err = case err of
     UnknownAccountId _                  -> (Status404, "not_found")
     UnknownCategoryId _                 -> (Status404, "not_found")
     UnknownCategoryGroupId _            -> (Status404, "not_found")
     UnknownTransactionId _              -> (Status404, "not_found")
     UnknownRecurringRuleId _            -> (Status404, "not_found")
     UnknownScenarioId _                 -> (Status404, "not_found")
     UnknownForecastEventId _            -> (Status404, "not_found")
     CannotModifyReconciledTransaction   -> (Status409, "reconciled_conflict")
     ReconcileBalanceMismatch _ _        -> (Status409, "balance_mismatch")
     _                                   -> (Status422, "validation_error")
   ```

2. **Middleware CSRF Gate Intercepts Unauthenticated `/api/v1/*` Mutations (`src/Api/Middleware.hs:165-169, 204-207`):**
   - `csrfGate` exempts a mutating request only when `isApiV1BearerRequest req` is `True`, which requires **both** path prefix `["api", "v1", ...]` **and** a case-sensitive `"Bearer "` prefix on `Authorization` (`BS.isPrefixOf "Bearer " auth`).
   - Consequences:
     1. An API client calling `POST /api/v1/transactions` without an `Authorization` header (or with RFC 7235 case-insensitive `Authorization: bearer bt_pat_...`) fails `isApiV1BearerRequest`, hits the browser CSRF cookie check, and receives **`403 Forbidden` (`text/plain`: `"Forbidden: missing or invalid CSRF cookie"`)** instead of `Api.Auth.Token.requireScope`'s **`401 Unauthorized` (`application/json` + `WWW-Authenticate: Bearer`)**!
     2. Fix: `/api/v1/*` routes NEVER authenticate via cookies (`Api.Auth.Token.requireScope` strictly reads `Authorization` Bearer tokens, so browsers cannot ambiently attach credentials cross-site). Exempt `["api", "v1", ...]` from cookie-CSRF unconditionally (or reject any `/api/v1/*` request carrying a `Cookie` without `Authorization` as JSON `401`), and match `"bearer "` case-insensitively (`CI.mk`) in both `Middleware.hs` and `Api/Auth/Token.hs:157`.

3. **`TypeFamilies` + `UndecidableInstances` in `Api.Import` (`src/Api/Import.hs:1-2, 179-203`):**
   - `DECISIONS.md` (Post-Track 9 TypeFamilies Rent-Test Ruling, commit `0db17c4`) explicitly banned non-Servant `TypeFamilies` across the repository, yet `Api.Import` enables `{-# LANGUAGE TypeFamilies, UndecidableInstances #-}` solely to define a custom `VaultMultipart` Servant combinator whose `HasServer` instance reaches into `Network.Wai.vault`.
   - `Servant.API.Vault` (`Vault :> ...`, already built into `servant-server` with zero custom `HasServer` or `UndecidableInstances`) passes the request `Vault` directly into the handler! Replacing `VaultMultipart :> Post ...` with `Servant.API.Vault :> Post ...` (plus a 3-line helper reading `Lookup parsedMultipartKey vault`) deletes `TypeFamilies`, `UndecidableInstances`, and `Servant.Server.Internal.Delayed` internals from `Api.Import` and `Api.Export`.

4. **Incomplete Hand-Built OpenAPI 3.0 Spec (`src/Api/V1.hs:394-457`):**
   - `openApiDocument` advertises `"openapi": "3.0.3"` with `components.schemas`, yet omits `components.securitySchemes` (`BearerAuth`), `security` requirements, `parameters` (query params on `/transactions` and `/budget/:month`), and `requestBody` schemas on `POST /transactions`, `POST /import/sync`, and `POST /budget/move`—making code generators and MCP/OpenAPI tool importers unable to call the mutating endpoints without reading Haskell source.

### 3.4 View Layer Poka-Yoke, `Html ()` in Data Records & Algorithmic Regressions (`src/Api/View/**`)

1. **`Html ()` Embedded Inside Domain/Handler Payload Records & Hardcoded English Group Magic (`src/Api/Transactions.hs:212-229`, `src/Api/Budget.hs:703, 737`):**
   - `RegisterPayload` (`line 215`), `QuickAddPayload` (`line 227`), and `TransactionsPageView` (`src/Api/View/Transactions.hs:128`) embed pre-rendered `cta :: Html ()` inside data records, coupling controller orchestration directly to Lucid markup (and preventing `Eq`/`Show` inspection in unit tests). Replace `cta :: Html ()` with a pure ADT (`data PostWriteNudge = NoNudge | PaydayNudge YearMonth Cents | OverspentNudge YearMonth [(Category, Cents)]`) rendered exclusively inside `Api.View.*`.
   - `Api.Budget.savingsGoalsGroupName` (`src/Api/Budget.hs:703, 737-741`) triggers Dutch *Spaarpotjes* savings-vs-envelope parity (`savingsGroupParity`) by matching the hardcoded English string `"Savings Goals"` (case-insensitively) against `CategoryGroup.name`! Renaming the group to `"Spaarpotjes"` or `"Savings"` silently disables the parity check with zero warning. If savings-group parity is a domain concept, model an explicit `isSavingsGroup :: Bool` (or `GroupRole = StandardGroup | SavingsGoalsGroup`) on `CategoryGroup` rather than magic group-name string matching.

2. **Positional `Maybe Text` & `Bool` Blindness in View Signatures:**
   - `Api.View.Settings.settingsContent` (`src/Api/View/Settings.hs:43`) has signature:
     `CsrfToken -> UserSettings -> Maybe Text -> Maybe Text -> [ApiToken] -> Maybe Text -> [Webhook] -> Maybe Text -> Html ()`
     — **four `Maybe Text` parameters** (`err`, `successMsg`, `newRawToken`, `newWebhookSecret`), two of which carry freshly minted bearer/HMAC secrets! Transposing `successMsg` and `newRawToken` compiles cleanly. Bundle `SettingsPageView` (like `BudgetPageView` and `ForecastPageView`) and wrap one-time secrets in `newtype OneTimeSecret = OneTimeSecret Text` (with a redacted `Show` instance).
   - Replace raw `Header "HX-Request" Text` `(Just "true")` pattern matching (`src/Api/Html.hs:96`, `src/Api/View/Common.hs:173`) and `Bool` view flags (`isOob`, `useHx`, `isQuickAdd`, `onBudgetOnly`) with self-documenting sum types (`data RenderTarget = FullDocument | HtmxSwap`, `data EntrySurface = RegisterToolbar | QuickAddDialog`, `data AccountScope = AllActiveAccounts | OnBudgetOnly`), and replace `returnTo :: Maybe Text` (`"accounts-strip"`, `"/transactions"`) with a closed `ReturnTarget` ADT implementing `FromHttpApiData`/`ToHttpApiData`.
   - Eliminate the two remaining nit-level traps: `Api.Svg.ariaLabelledBy_` (`src/Api/Svg.hs:118`) duplicates `Api.Html.ariaLabelledby_` (`src/Api/Html.hs:408`) with different casing, and `Api.View.Budget.goalProgressPill` (`src/Api/View/Budget.hs:598-600`) uses a `_ -> available cm` wildcard on `CategoryGoal` instead of matching `TargetBalanceGoal _` and `TargetByMonthGoal _` explicitly.

3. **Quadratic `O(P * T)` and `O(A * T)` View Loops Surviving `AUDIT-26`:**
   - **`Api.View.Transactions.isLockedTransaction` (`src/Api/View/Transactions.hs:343-345, 388-401`):** Called **3 times per rendered row**, linearly scanning `allTxsInMonth` for a reconciled sibling `TransferLeg`. On a cross-month search (`monthScope == Nothing`, `src/Api/Transactions.hs:806`), `allTxsInMonth` is `snap.transactions` (**all 50,000 ledger rows**), turning a 50-row page render into `50 * 3 * 50,000 = 7.5M` list steps. Precompute `reconciledTransfers :: Set TransferId` once in `transactionsTable` in `O(T)` and test `Set.member tid reconciledTransfers` in `O(log T)`.
   - **`Api.View.Accounts.accountsTable` (`src/Api/View/Accounts.hs:84, 121`):** Calls `accountBalance acc.id txs` and `clearedBalance acc.id txs` over the full `[Transaction]` list for every account (`O(A * T)`), even though `Api.Accounts.renderFragment` (`src/Api/Accounts.hs:198`) *already* loaded `[AccountStripItem]` containing pre-aggregated `balance` and `clearedBalance` for every account!
   - **`Api.View.Forecast.eventRow` (`src/Api/View/Forecast.hs:382-383`):** Rebuilds `accountNameMap` and `categoryNameMap` inside `eventRow` on *every* row instead of hoisting them to `eventsTable`.
   - **`Api.View.Budget` (`src/Api/View/Budget.hs:347, 359, 458, 463`) & `Api.View.Nudge` (`src/Api/View/Nudge.hs:147`):** Repeatedly run `Data.List.find` over `categories` and `categoryMonths` per cell despite already building `Map`s nearby; pass `IdMap Category` and `IdMap CategoryMonth` once.

4. **Raw ID Constructor Imports in Views & Half-Wired `NumberLocale`:**
   - `Api.View.Common` (`src/Api/View/Common.hs:79-86, 309-332`) and `Api.View.Import` (`src/Api/View/Import.hs:42-46, 292-298`) import raw `AccountId (AccountId)`, `CategoryId (CategoryId)`, etc., solely to write 10 duplicate `*IdText` functions—directly blocking `Domain.Id` from sealing its constructors (§1.1). Replace all 10 helpers with a single `idKeyText :: IdKey id => id -> Text; idKeyText = Text.pack . show . idKeyInt64` (and replace `Api.View.Settings.scopeLabel` at `src/Api/View/Settings.hs:121-125` with `textEnumToText`).
   - `UserSettings.numberLocale` (`formatMoney`) is wired **only** in `Api.View.Budget`, while `Api.View.Common` (the persistent Accounts Strip visible *on* `/budget`!), `Api.View.Nudge` (inline Cover popovers *on* `/budget`!), `Accounts`, `Transactions`, `Reports`, `Forecast`, `Recurring`, and `Import` all hardcode `centsToEuroText` (`en_US` dot-decimal). Thread a read-only `DisplayLocale` into `pageWithStrip` and all display-only view cells while keeping `centsToEuroText` strictly for machine-parsed `<input value_>` / `data-initial-value` attributes.


---

## 4. Test Suite, Generators, Benchmarks & Algebraic Lawfulness (`test/**`, `bench/**`, `.hlint.yaml`)

At **17,874 LOC across 68 Haskell test modules** (a **0.62 : 1** test-to-production ratio, backed by `quickcheck-classes-base`, `EXPLAIN QUERY PLAN` gates, multi-threaded WAL contention tests, and `tasty-bench` at 50k transactions), Bucktracker's test suite is already well above industry norms. However, auditing the generators and law suites against the hardest cross-layer invariants reveals **why** every high-severity defect found in Sections 1–3 escaped CI.

### 4.1 Generator Blind Spots & Missing Shrinking (`test/Domain/Gen.hs`, `test/Domain/ArchiveSpec.hs`)

1. **`CreditCardAccount` Is Systematically Excluded from `genWorld` and `genMultiMonthWorld` (`test/Domain/Gen.hs:426, 491`):**
   - Although `Arbitrary AccountKind` (`lines 158-166`) includes `CreditCardAccount <$> arbitrary`, both `genWorld` (`line 426`) and `genMultiMonthWorld` (`line 491`) hardcode:
     ```haskell
     onBudgetTypes <- vectorOf nOnBudget (elements [CheckingAccount, SavingsAccount, CashAccount])
     ```
   - Even `Domain.ArchiveSpec.genLedger` (`test/Domain/ArchiveSpec.hs:55-58, 208-224`) only ever attaches a `CreditCardAccount` with **zero transactions** (`"deliberately untouched payment category"`), and `bench/BenchWorld.hs:142` (`Checking :| [Savings, Cash, Checking, Savings, Tracking]`) seeds zero credit cards and zero transfers.
   - Consequently, **none** of the flagship multi-month conservation, reporting, or projection properties (`Domain.BudgetSpec` lines 211–236, `Domain.ReportSpec` `R-1..R-5`, `Domain.ProjectionSpec` `F-1..F-2`) ever exercise active `CreditCardAccount` purchases, refunds, or payoff transfers!

2. **Illegal Shared `TransferId 0` Across Every Generated World (`test/Domain/Gen.hs:74-86, 397`):**
   - `genTransferTxs` (`line 397`) stamps every generated transfer pair with literal `TransferId 0`, and `renumberTx` (`lines 74-86`) renumbers `TransactionId`s `[1..]` without renumbering `TransferId`s. Every `World` or `MultiMonthWorld` with `>= 2` transfers therefore violates the two-legs-per-`TransferId` database invariant (`Domain.ArchiveSpec` had to write a local `renumberTransfers` patch at `test/Domain/ArchiveSpec.hs:272-300` just to make `genMultiMonthWorld` pass archive verification!). Fix `genWorld` / `genMultiMonthWorld` at the source so generated worlds satisfy every relational invariant unconditionally.

3. **Zero Per-Category Overrides or Archived Entities in Generated Worlds (`test/Domain/Gen.hs:300-342, 424-436`):**
   - `genArchivedAccount` (`line 313`) and `genArchivedCategory` (`line 328`) are exported by `Domain.Gen` yet **never included in `genWorld` or `genMultiMonthWorld`**, and `genCategory` (`line 300`) always leaves `overspendOverride = Nothing, surplusOverride = Nothing`.

4. **Zero `shrink` Implementations Across All 27 `Arbitrary` Instances (`test/Domain/Gen.hs:96-290`):**
   - Every `Arbitrary` instance in `Domain.Gen` omits `shrink` (defaulting to `shrink _ = []`). When a multi-month property fails, QuickCheck dumps an unshrunk 4-month, 15-transaction ledger with 8-digit cent amounts instead of a minimal 2-month, 1-transaction, `1`-cent counterexample.

   ```haskell
   -- Proposed shrinking on core domain scalars and worlds (test/Domain/Gen.hs):
   instance Arbitrary Cents where
     arbitrary = genCents
     shrink c  = cents <$> shrink (centsValue c)

   instance Arbitrary PositiveCents where
     arbitrary = genPositiveCents
     shrink p  = [q | n <- shrink (centsValue (positiveCentsToCents p)), Right q <- [mkPositiveCents (cents n)]]
   ```

### 4.2 Missing Cross-Layer Property Tests That Allowed Real Bugs to Ship

1. **`ARCH-1` Never Restores `genLedger` Into SQLite (`test/Domain/ArchiveSpec.hs:138-171, 409-422`):**
   - `Domain.ArchiveSpec`'s `ARCH-1` property tests `LedgerArchiveV1 -> JSON -> decode -> validateAndVerifyArchive` purely in memory, while `Db.ArchiveSpec` (`test/Db/ArchiveSpec.hs:58-82`) only tests a tiny 4-row fixed fixture (`seedLedger`).
   - Remarkably, `Domain.ArchiveSpec.genForecastEvent` (`lines 138-170`) already generates `ForecastEvent`s via `unsafeReconstructForecastEvent` where `endDate < startDate`, `PlannedTransfer` targets `accountId'` itself (a self-transfer), and `PlannedExpense` lands on a `TrackingAccount`! Those illegal events **pass** `ARCH-1` today *only* because `forecastEventFromJSON` and `validateAndVerifyArchive` both forgot to check those invariants (§1.2). Running a single QuickCheck `ioProperty` restoring `genLedger` via `Db.Archive.restoreLedgerArchive` into an in-memory migrated SQLite connection immediately triggers SQLite's `CHECK` constraints (`migrations/0001_initial.sql:194-205`) and exposes every missing verifier rule.

2. **`F-2` Enshrines the `/forecast` Policy-Drift Bug (`test/Domain/ProjectionSpec.hs:287-299`):**
   - `f2Prop` asserts that `projectScenario` equals legacy `rolloverMonths`—testing `projectScenario` against the *wrong* specification (`StrictRtaReset`/`KeepInCategory` hardcoded) instead of testing `projectScenario settings` against `rolloverMonthsWith (effectivePolicy settings categories)` over arbitrary `(UserSettings, [Category])` rollover overrides (§1.1).

3. **`noopWebhookDispatcher` Masks All End-to-End Webhook Wiring (`test/Api/Setup.hs:123`):**
   - `withRawTestAppAndPool` injects `noopWebhookDispatcher` into every `Api.*Spec` and `Api.V1Spec` run. Because no integration test records emitted `WebhookEvent`s into an `IORef [WebhookEvent]` spy dispatcher, CI never noticed that `EnvelopeLowEvent` has zero emitters anywhere in `src/`, that `editSpendingHandler` and `Api.Mcp` emit zero webhooks, or that `Import` omits `InflowReceivedEvent` / `CategoryOverspentEvent` (§3.1).

4. **Zero Four-Surface Behavioral Parity Tests (`HTML` vs. `Accept: application/json` vs. `/api/v1` vs. `--mcp`):**
   - Each surface is tested in isolation (`Api.TransactionsSpec`, `Api.V1Spec`, `Api.McpSpec`) with bespoke happy-path inputs (`Api.V1Spec:352` manually passes `-2500` while `Api.McpSpec:313` passes `+350`, masking the sign-convention trap; `Api.McpSpec:214` always passes `"month" .= month` alongside `"payeeQuery"`, masking broken cross-month search when `"month"` is omitted; `Api.V1Spec:56` only tests missing `Authorization` on `GET /api/v1/accounts`, never `POST /api/v1/transactions`, masking `csrfGate`'s `403` interception of unauthenticated `POST /api/v1/*`!).

### 4.3 Lawfulness Gaps on Hand-Written Typeclass Instances (`CLAUDE.md` / `GEMINI.md` Violation)

Project governance mandates QuickCheck law/round-trip tests for *every* non-derived lawful instance, yet Track 9 and earlier steps left five concrete gaps:

| Type / Instance | Location | Missing Law / Round-Trip Suite |
| :--- | :--- | :--- |
| `IdKey ApiTokenId`, `IdKey WebhookId` | `src/Domain/Id.hs:89-103` | Omitted from `test/Domain/IdSpec.hs:31-40` (only 9 of 11 IDs tested). |
| `ToField ApiTokenId`, `FromField ApiTokenId` | `src/Db/Field.hs:62-63` | Omitted from `test/Db/FieldSpec.hs:139-160` (`WebhookId` was added; `ApiTokenId` was missed). |
| `FromHttpApiData StatusFilter`, `ToHttpApiData StatusFilter` | `src/Api/Form.hs:166-172` | Hand-written instances omitted from `test/Api/FormSpec.hs:72-130` (and `StatusFilter` is not an instance of `TextEnum`). |
| `Functor (Validation e)`, `Applicative (Validation e)` | `src/Domain/Validation.hs:25-39` | Tested via 5 ad-hoc examples in `test/Domain/ValidationSpec.hs:43-68` instead of `quickcheck-classes-base`'s `functorLaws` + `applicativeLaws`. |
| `HasCodec` DTOs (`Api.V1.Dto`) | `src/Api/V1/Dto.hs:111-342` | 15 hand-written bidirectional `Autodocodec` codecs have zero QuickCheck `decodeJSON . encodeJSON == Right` round-trip or OpenAPI schema-conformance properties. |

- **Structural Fix for Enum/ID Law Drift:** Notice *why* `ApiTokenId` and `WebhookId` were forgotten: `Domain.IdSpec`, `Db.FieldSpec`, and `Api.FormSpec` each maintain a manual enumeration of ID types. Export a type-level or Hspec checklist helper (or keep a single `allIdProxies` bundle in `Test.Laws`) so adding a 12th entity ID requires updating one list tested uniformly across `IdKey`, `ToField`/`FromField`, and `HttpApiData`.

### 4.4 Brittle Substring HTML Tests, `.hlint.yaml` Blind Spots & Benchmark Coverage Gaps

1. **Loose Substring Assertions (`bodyContains`) & Attribute-Order Fragility (`test/Api/Setup.hs:219`, `test/Api/ForecastSpec.hs:504-530`):**
   - `bodyContains "active"` (`test/Api/SecuritySpec.hs:368`) and `bodyContains "enabled"` (`line 419`) assert security-critical token/webhook state by checking whether the 6-letter English word `"active"` or `"enabled"` appears *anywhere* in a 15 KB HTML document (where `"active"` can match CSS classes, help prose, or navigation markup!). Scope HTML state assertions to semantic hooks (`data-token-status="active"`, `<tr id="token-1">`, or a lightweight `tagsoup`/`xml-conduit` test helper in `Api.Setup`).
   - `Api.ForecastSpec.chartPoints` (`lines 517-530`) splits raw HTML on `"\" class=\"" <> cls <> "\""` assuming `points_` always precedes `class_` in Lucid's attribute list—an invisible coupling to attribute ordering.

2. **`.hlint.yaml` Partial-Function & Extension Blind Spots (`.hlint.yaml:28-60`):**
   - `.hlint.yaml` bans `maximum` and `minimum`, **but omits** `Prelude.scanl1`, `Data.List.scanl1`, `Prelude.foldl1`, `Data.List.foldl1`, `Data.List.foldl1'`, `Prelude.foldr1`, `Data.List.foldr1`, `Data.List.maximumBy`, `Data.List.minimumBy`, `Data.IntMap.!`, and `Data.IntMap.Strict.!`—allowing `scanl1` (`src/Domain/Archive/Verify.hs:358`) and `minimumBy` (`src/Domain/Projection.hs:669`) into `src/Domain/`.
   - `.hlint.yaml` also exempts `"*Spec"` from `Prelude.error` and `Prelude.!!` (`lines 51, 53`), allowing `unsafeFromRight = either (error . show) id` into `test/Domain/ArchiveSpec.hs:304`, `test/Domain/WebhookSpec.hs:26`, `test/Infra/WebhookSpec.hs:45`, `test/Db/TransactionSpec.hs:497`, and `!!` into `test/Domain/AlgebraSpec.hs:64`.
   - Finally, `.hlint.yaml` bans `TemplateHaskell` (`line 30`) but does **not** restrict `TypeFamilies` or `UndecidableInstances` (`within: [Api.Response]`), which allowed `Api.Import` (`src/Api/Import.hs:1-2`) to introduce both extensions unnoticed after `DECISIONS.md`'s Post-Track 9 TypeFamilies ruling.

3. **Benchmark Blind Spots (`bench/Main.hs:213-220`, `bench/BenchWorld.hs:141-142`):**
   - `bench/Main.hs` benchmarks `GET /budget` and `GET /reports` at 50k rows, but omits `GET /transactions` (both single-month and cross-month `?q=` search with transfers), `GET /forecast` (20-year horizon), and `Domain.Import.Csv.parseCsv` (large CSV upload)—leaving the quadratic `isLockedTransaction` scan (§3.4) and `[Char]` CSV allocation (§1.4) outside the performance gate.


---

## 5. Seven-Dimension Cross-Cutting Synthesis

To ensure every architectural angle requested for this 3-month hardening cycle is directly traceable to concrete codebase evidence, the table below maps our primary findings across Dimensions 1–6 (with Dimension 7 detailed in §6):

| Evaluation Dimension | Highest-Impact Findings & Exact Locations | Architectural Cure |
| :--- | :--- | :--- |
| **1. Shifting Invariants to Compile Time ("Parse, Don't Validate")** | • All 11 ID newtypes export `(..)` + `unsafeIdFromInt64` (`src/Domain/Id.hs:11-24`), allowing non-positive/unvalidated IDs.<br>• `NonEmptyName` exists (`src/Domain/Validation.hs:49`) yet is unused on `Account`, `Category`, `CategoryGroup`, `RecurringRule`, `ForecastScenario`, `ApiToken`, and `Webhook`.<br>• `Payee` (`<= 160`, non-control) and `Day` (`[1900, 2200]`) remain raw `Text`/`Day`, allowing `/api/v1` and `--mcp` to bypass `validatePayee` and crash SQLite `CHECK` constraints (`src/Api/V1.hs:241`, `src/Api/Mcp.hs:553`).<br>• Boolean & `Maybe Text` blindness in `Api.View.Settings:43` (4 `Maybe Text`s!), `Api.View.Common:173`, `Api.View.Nudge:113`, `Api.View.Transactions.Forms:56`.<br>• `Months` derives `Num` (`*`, `abs`, `signum`, `src/Domain/Calendar.hs:153`). | • Seal ID constructors behind `mkPositiveId` + `FromField`; delete raw `*IdText` pattern matches.<br>• Introduce sealed `PayeeText`, `BoundedDay`, and universal `NonEmptyName` required by smart constructors and DB write APIs.<br>• Replace `Bool` / `Maybe Text` flags with `RenderTarget`, `EntrySurface`, `AccountScope`, `ReturnTarget`, and `OneTimeSecret`.<br>• Drop `Num` from `Months` in favor of `Group`/`Abelian` + `scaleMonths`. |
| **2. Poka-Yoke Design (Harder to Mess Up)** | • `Categorization (..)` exports raw `TransferLeg`, while `mkInflowTransaction`/`mkSpendingTransaction` accept unvalidated `Text` (`src/Domain/Transaction.hs:18, 92-120`).<br>• `Db.Transaction` exports `insert*InTx :: DbConn -> ...` (`src/Db/Transaction.hs:30-32`) and unguarded `archiveAccount`, `archiveCategory`, `setAssignment`, `reconcileAccount`.<br>• `Db.*` launders `wrapDbConn (readTxConn tx)` and nests `DbConn` calls inside `withImmediateTransactionE` (`src/Db/Import.hs:176`, `src/Db/Budget.hs:133`).<br>• `allocateBasisPoints` takes a redundant `total :: Cents` parameter (`src/Domain/Percentage.hs:68`).<br>• Wildcards `_ ->` on `CategoryGoal` (`src/Api/View/Budget.hs:600`) and `SurplusPolicy` (`line 528`). | • Seal `TransferLeg` as a unidirectional `pattern`; split `src/Db/Internal/Unsafe.hs` for `unsafeReconstruct*`.<br>• Parameterize every `Db.*` query by `ReadTx` and every mutation by `WriteTx` (`WriteTx` -> `ReadTx` via `writeAsRead`, never `ReadTx` -> `DbConn`), eliminating nested-`BEGIN` bugs at compile time.<br>• Unexport raw `archive*` / `reconcileAccount` helpers; compute `allocateBasisPoints` denominator internally.<br>• Match all domain sum types exhaustively without `_ ->`. |
| **3. Architecture, Module Boundaries & Dependency Graph** | • Missing Use-Case layer causes 4-surface drift across HTML, HTMX, `/api/v1`, and `--mcp`: `/forecast` & MCP `simulate_forecast` ignore `UserSettings` rollover policies (`src/Domain/Projection.hs:629`); `EventEnvelopeLow` is dead (`src/Domain/Webhook.hs:52`); webhooks & cross-month search diverge across surfaces.<br>• `RegisterPayload` / `QuickAddPayload` embed Lucid `Html ()` (`src/Api/Transactions.hs:215, 227`).<br>• `Api.Budget` triggers Dutch *Spaarpotjes* parity via hardcoded English string `"Savings Goals"` (`src/Api/Budget.hs:703`).<br>• `Config.loadConfig` calls `exitFailure` before CLI `--port` or portless `--mcp` (`src/Config.hs:59`, `app/Main.hs:79`). | • Introduce `src/App/LedgerService.hs` owning command execution, single-snapshot reloads, and uniform webhook dispatch across HTML, `/api/v1`, and `--mcp`.<br>• Pass `CategoryId -> CategoryRolloverPolicy` into `projectScenario`.<br>• Replace embedded `Html ()` with pure `PostWriteNudge` data; model `GroupRole` explicitly on `CategoryGroup`.<br>• Make `parseEnvConfig :: [(String, String)] -> Either ConfigError PartialConfig` pure and merge with `CliMode` before failing. |
| **4. Readability, Idiomatic Clarity & Cognitive Load** | • Quadratic view scans (`isLockedTransaction` `O(P * T)` over 50k rows in `src/Api/View/Transactions.hs:388`; `accountsTable` `O(A * T)` in `src/Api/View/Accounts.hs:84`; per-row `Map` rebuilds in `src/Api/View/Forecast.hs:382`).<br>• `[Char]` CSV state machine (`src/Domain/Import/Csv.hs:166`) and redundant double `assignments` query in `loadForecastSnapshot` (`src/Db/Forecast.hs:128-137`).<br>• 10 duplicate `*IdText` wrappers across `Api.View.Common` & `Api.View.Import`; `Api.Import` uses `TypeFamilies` + `UndecidableInstances` for `VaultMultipart` (`src/Api/Import.hs:1-2`). | • Precompute `Set TransferId` and reuse `[AccountStripItem]` / `IdMap` in views.<br>• Rewrite `parseCsvRows` with `Text.span`/`Text.uncons`; reuse `assignments` in `loadForecastSnapshot`.<br>• Collapse `*IdText` to `idKeyText`; replace `VaultMultipart` with standard `Servant.API.Vault` (zero `TypeFamilies`). |
| **5. Error Handling & Boundary Hygiene** | • Four contradictory DB corruption policies: silent default substitution on financial rollover rules (`src/Db/Category.hs:106`, `src/Db/Settings.hs:94`), row skipping (`src/Db/Goal.hs:72`), and unexported private `Exception` types (`CorruptAccountRow`, `CorruptPayeeRuleRow`, `CorruptForecastRow`).<br>• Uncaught `SQLError` (`idx_accounts_iban` duplicate IBAN in `src/Db/Account.hs:104, 152`; `>160`-char payee in `Api.V1` & `Api.Mcp`, crashing `--mcp` outright at `src/Api/Mcp.hs:195`).<br>• `mkPositiveCents` hardcodes `RecurringAmountMustBePositive` (`src/Domain/Algebra.hs:141`); `mkAccount` silently drops invalid `>34`-char IBANs (`src/Domain/Account.hs:133`).<br>• Five competing HTTP error-status conventions + `csrfGate` returning `403` plain text on unauthenticated `POST /api/v1/*` (`src/Api/Middleware.hs:166`).<br>• `Infra.Webhook` retries permanent `4xx` responses for 36s (`src/Infra/Webhook.hs:155`), and `eraseAllLedgerData` leaks `PRAGMA secure_delete = ON` onto pooled connections (`src/Db/Maintenance.hs:93`). | • Unify all DB row decoding onto one exported `CorruptDatabaseRow` exception (zero silent fallbacks).<br>• Pre-check unique IBANs in `WriteTx` -> `Left (DuplicateIban iban)`; wrap MCP `dispatchToolCall` in `Control.Exception.Safe.tryAny`.<br>• Fix `mkPositiveCents` -> `AmountMustBePositive` and reject malformed non-blank IBANs in `mkAccount`.<br>• Standardize `domainErrorStatus` (`400`/`404`/`409`/`422`), exempt `/api/v1/*` from browser cookie-CSRF cleanly, retry webhooks only on `408`/`429`/`5xx`, and bracket `PRAGMA secure_delete` + verify `wal_checkpoint(TRUNCATE)`. |
| **6. Test Suite & Lawfulness Leverage** | • `genWorld`/`genMultiMonthWorld` never generate `CreditCardAccount`s (`test/Domain/Gen.hs:426, 491`), share `TransferId 0` across all transfers (`line 397`), and implement zero `shrink` methods.<br>• `ARCH-1` never restores `genLedger` into SQLite (`test/Domain/ArchiveSpec.hs:410`), missing 7 archive verifier holes (`src/Domain/Archive/Verify.hs:118`).<br>• `F-2` tests `projectScenario` against legacy `rolloverMonths` (`test/Domain/ProjectionSpec.hs:298`).<br>• Missing QuickCheck laws for `IdKey` (`ApiTokenId`, `WebhookId`), `ToField`/`FromField` (`ApiTokenId`), `HttpApiData` (`StatusFilter`), `Applicative` (`Validation`), and `HasCodec` (`Api.V1.Dto`).<br>• `.hlint.yaml` misses `scanl1`, `foldl1`, `minimumBy`, `IntMap.!`, and `TypeFamilies` outside `Api.Response`. | • Upgrade `Domain.Gen` with active `CreditCardAccount`s, distinct `TransferId`s, category overrides, archived entities, and `shrink`.<br>• Add `ARCH-1` SQLite restore `ioProperty` + spy `WebhookDispatcher` in `Api.Setup` + 4-surface parity properties.<br>• Close all 5 QuickCheck lawfulness gaps and centralize `allIdProxies`.<br>• Harden `.hlint.yaml` and add `/transactions` & `/forecast` to `bench/Main.hs`. |

---

## 6. High-Leverage 3-Month Refactoring Roadmap (Tiers 1–3)

Assuming **12 engineering weeks with zero feature additions**, the work should be sequenced strictly by **risk-adjusted leverage**: fix active correctness/crash defects and close compile-time/lint escape hatches first (Tier 1), unify multi-surface application workflows and persistence/HTTP protocols second (Tier 2), and complete deep type-level/capability hardening third (Tier 3). Every PR in every tier must pass `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, `npm run typecheck`, and (for any hot-path change) `stack bench`.

---

### Tier 1 — High Leverage, Low Blast Radius (Weeks 1–3)
*Goal: Eliminate active financial/policy bugs, unhandled `500`/process crashes, silent DB fallbacks, lawfulness gaps, and partial-function escape hatches with localized, low-risk diffs.*

1. **W1.1 — Fix Active Financial Policy & Archive Verifier Bugs:**
   - **Deliverables:**
     - Thread `CategoryId -> CategoryRolloverPolicy` (`effectivePolicy snap.settings snap.categories`) into `Domain.Projection.projectScenario` (`src/Domain/Projection.hs:602-641`), fixing `/forecast` and MCP `simulate_forecast` parity with `/budget` (§1.1). Update `Domain.ProjectionSpec.f2Prop` to test arbitrary `(UserSettings, [Category])` rollover policies.
     - Close all 7 archive verification holes in `Domain.Archive.Codec` and `Domain.Archive.Verify` (§1.2): route `forecastEventFromJSON` through `mkForecastEvent` / `checkForecastEventSemantics` (`endDate >= startDate`, `PlannedTransfer` distinct same-budget-status accounts, `PlannedExpense` on-budget only), reject non-positive IDs (`TransferId`, entity IDs) and out-of-range `[1900, 2200]` `Day`s, and verify uniqueness of `accounts.iban` and `forecast_scenarios.name`.
     - Add an `ARCH-1` SQLite `restoreLedgerArchive` QuickCheck `ioProperty` in `test/Db/ArchiveSpec.hs` (§4.2).
   - **Blast Radius:** 5 files (`Domain.Projection`, `Api.Forecast`, `Api.Mcp`, `Domain.Archive.{Codec,Verify}`, specs).

2. **W1.2 — Eliminate Unhandled `SQLError` `500`s, `--mcp` Crashes & Maintenance Leaks:**
   - **Deliverables:**
     - Wrap `Api.Mcp.dispatchToolCall` in `Control.Exception.Safe.tryAny` (`src/Api/Mcp.hs:195`) so unexpected SQLite/IO exceptions return a structured JSON-RPC/tool error rather than killing `bucktracker-exe --mcp` (§3.1).
     - Validate payees (`validatePayee`), dates (`[1900, 2200]`), and non-zero transaction amounts in `Api.V1` (`createTransactionHandler`, `importSyncHandler`) and `Api.Mcp` (`toolRecordQuickExpense`), and reject malformed non-blank IBANs (`> 34` chars / invalid characters) in `Domain.Account.mkAccount` (`src/Domain/Account.hs:133`) instead of silently coercing them to `Nothing` (§1.1, §3.1).
     - Check IBAN uniqueness inside `Db.Account.insertAccount` and `setAccountIban` (`src/Db/Account.hs:93-155`), returning `Left (DuplicateIban iban)` instead of crashing on `idx_accounts_iban` (§2.2).
     - Bracket `PRAGMA secure_delete = ON` with `finally (execute_ conn "PRAGMA secure_delete = OFF")` and inspect `PRAGMA wal_checkpoint(TRUNCATE)`'s `(busy, log, checkpointed)` tuple in `Db.Maintenance.eraseAllLedgerData` (`src/Db/Maintenance.hs:91-125`) (§2.4).
     - Fix `Infra.Webhook.deliverToWebhook` (`src/Infra/Webhook.hs:155`) to retry only transient failures (`408`, `429`, `5xx`, network exceptions), failing fast on permanent `4xx` responses, and drain in-flight queued events on graceful shutdown (§2.4).
   - **Blast Radius:** 7 files (`Api.Mcp`, `Api.V1`, `Domain.Account`, `Domain.Error`, `Db.Account`, `Db.Maintenance`, `Infra.Webhook`).

3. **W2.1 — Fix `/api/v1` Middleware CSRF Interception, Cross-Month Search & CLI Config Purity:**
   - **Deliverables:**
     - Fix `Api.Middleware.csrfGate` (`src/Api/Middleware.hs:166, 204-207`) and `Api.Auth.Token.extractBearer` (`src/Api/Auth/Token.hs:157`) so `/api/v1/*` mutations without a Bearer token return JSON `401 Unauthorized` (`WWW-Authenticate: Bearer`) instead of plain-text `403 CSRF`, and accept RFC 7235 case-insensitive `Bearer` schemes (§3.3).
     - Reuse `resolveMonthScope` (`hasCrossMonthFacet`) and range-bound checks (`dateFrom <= dateTo`, `minCents <= maxCents`) across `Api.Transactions`, `Api.V1.listTransactionsHandler`, and `Api.Mcp.toolQueryTransactions` (§3.1).
     - Make `Config.parseEnvConfig` pure (`Either ConfigError PartialConfig`) so `bucktracker-exe --port 9000` and `bucktracker-exe --mcp` work cleanly even if `BUCKTRACKER_PORT` in the ambient shell is unset or invalid (`src/Config.hs:38-63`, `app/Main.hs:76-82`) (§1.5). Fix `CLAUDE.md:46` (`GHC2021` -> `GHC2024`).
   - **Blast Radius:** 6 files (`Api.Middleware`, `Api.Auth.Token`, `Api.V1`, `Api.Mcp`, `Config`, `Main`).

4. **W2.2 — Close All QuickCheck Lawfulness Gaps, Upgrade `Domain.Gen` & Harden `.hlint.yaml`:**
   - **Deliverables:**
     - Add missing QuickCheck law/round-trip suites for `IdKey` (`ApiTokenId`, `WebhookId`), `ToField`/`FromField` (`ApiTokenId`), `HttpApiData` (`ApiTokenId`, `StatusFilter`), `Functor`/`Applicative` (`Validation` via `quickcheck-classes-base`), and `Autodocodec` `HasCodec` DTOs (`Api.V1.Dto`) (§4.3).
     - Upgrade `test/Domain/Gen.hs`: include active `CreditCardAccount`s, distinct `TransferId`s `[1..]`, per-category rollover overrides, and archived accounts/categories in `genWorld` / `genMultiMonthWorld`, and implement `shrink` across core domain types (§4.1).
     - Replace `scanl1` (`src/Domain/Archive/Verify.hs:358`) and `minimumBy` (`src/Domain/Projection.hs:669`) with total folds over `NonEmpty`, remove `TypeFamilies` + `UndecidableInstances` from `Api.Import` via `Servant.API.Vault` (`src/Api/Import.hs:1-2`), delete `Num Months` (`src/Domain/Calendar.hs:153`), remove the redundant `total` parameter from `allocateBasisPoints` (`src/Domain/Percentage.hs:68`), and update `.hlint.yaml` to ban `scanl1`, `foldl1`, `foldl1'`, `foldr1`, `maximumBy`, `minimumBy`, `Data.IntMap.!`, and unauthorized `TypeFamilies`/`UndecidableInstances` (§1.3, §3.3, §4.4).
   - **Blast Radius:** 12 files (mostly `test/**`, `.hlint.yaml`, and 5 small domain/import sites).

5. **W3.1 — Fix `O(P * T)` View Loops, `Text` CSV Parser & `BUCKTRACKER_SQL_TRACE_MS`:**
   - **Deliverables:**
     - Precompute `reconciledTransfers :: Set TransferId` once in `Api.View.Transactions.transactionsTable` (`src/Api/View/Transactions.hs:312-401`); reuse `[AccountStripItem]` balances in `Api.View.Accounts` (`src/Api/View/Accounts.hs:84, 121`); hoist `accountNameMap`/`categoryNameMap` out of `Api.View.Forecast.eventRow` (`src/Api/View/Forecast.hs:382`); pass `IdMap`s in `Api.View.Budget` and `Api.View.Nudge` (§3.4).
     - Rewrite `Domain.Import.Csv.parseCsvRows` (`src/Domain/Import/Csv.hs:166-214`) directly over `Text` slices (`Text.span`/`Text.uncons`, zero `Text.unpack`), and eliminate the duplicate `SELECT ... FROM assignments` scan in `Db.Forecast.loadForecastSnapshot` (`src/Db/Forecast.hs:128-137`) (§1.4, §2.3).
     - Route all `Db.*` SQLite calls through a 4-function traced primitive module (`Db.Sql`: `sqlQuery`, `sqlQuery_`, `sqlExecute`, `sqlExecute_`) so `BUCKTRACKER_SQL_TRACE_MS` instruments 100% of SQL statements rather than only `queryScalar` (§2.3).
     - Add `GET /transactions` (with transfers & cross-month `?q=`), `GET /forecast` (`20y`), and `parseCsv` (`5,000` rows) to `bench/Main.hs` and `bench/BenchWorld.hs` (§4.4).
   - **Blast Radius:** 10 files (`Api.View.*`, `Domain.Import.Csv`, `Db.Forecast`, `Db.Handle`/`Db.Sql`, `bench/*`).

---

### Tier 2 — Structural Improvements & Boundary Unification (Weeks 4–7)
*Goal: Introduce a single Use-Case layer across all 4 surfaces, eliminate duplicate post-write DB snapshots, unify DB row-corruption and HTTP status handling, and purge boolean/string blindness from views.*

1. **W4.1–W5.1 — Introduce `src/App/LedgerService.hs` & Unify All Four Transport Surfaces:**
   - **Deliverables:**
     - Extract multi-step ledger commands and queries (`recordInflow`, `recordSpending`, `recordTransfer`, `editTransaction`, `deleteTransaction`, `commitImport`, `syncExternalImport`, `moveBudgetMoney`, `coverOverspent`, `queryRegister`, `simulateForecast`) into `src/App/LedgerService.hs` (§3.1).
     - Resolve `POST /api/v1/transactions` sign-convention ambiguity (validate non-zero amounts, document and enforce explicit sign semantics in `HasCodec` + OpenAPI 3.0 `requestBody`/`securitySchemes`/`parameters`), unify `MoveSource` parsing across HTML, `/api/v1`, and `--mcp`, and resolve `EventEnvelopeLow` (either emit it cleanly from `LedgerService` when an expense drops an active category with a funding goal below a configured threshold, or remove the dead event type before external adoption) (§3.1, §3.3).
     - Load `BudgetHistorySnapshot` **at most once** per mutation inside `LedgerService`, feeding *both* webhook diffing and `PageResponse` / JSON DTO rendering (eliminating the double full-ledger reload in `Api.Transactions:537, 578, 797` and `Api.V1:255-256`) (§3.2).
     - Add a spy `WebhookDispatcher` (`IORef [WebhookEvent]`) to `test/Api/Setup.hs` and add cross-surface QuickCheck/Hspec parity tests proving identical DB state and webhook events across HTML, `/api/v1`, and `--mcp` (§4.2).
   - **Blast Radius:** ~14 files (`src/App/LedgerService.hs`, `Api.Transactions`, `Api.Budget`, `Api.Import`, `Api.V1`, `Api.Mcp`, `test/Api/*`).

2. **W6.1 — Unify DB Row-Corruption Policy & HTTP Error-Status Mapping:**
   - **Deliverables:**
     - Replace the 4 contradictory DB row-decoding error policies (§2.2) with a single exported `CorruptDatabaseRow` exception in `Db.Error` (`table`, `rowId`, `detail`), eliminating silent financial policy substitution in `Db.Category.rowToCategory` (`src/Db/Category.hs:106`) and `Db.Settings.rowToSettings` (`src/Db/Settings.hs:94`), silent goal skipping in `Db.Goal` (`src/Db/Goal.hs:72`), and unexported private exception types in `Db.Account`, `Db.PayeeRule`, and `Db.Forecast`.
     - Replace `mkPositiveCents`'s misleading `RecurringAmountMustBePositive` (`src/Domain/Algebra.hs:141`) with `AmountMustBePositive`, and implement a total `domainErrorStatus :: DomainError -> (ErrorStatus, Text)` in `Api.Error` (`400` / `404` / `409` / `422`) used uniformly by `UVerb` pages, `/api/v1` (`hoistDomainError`), `Api.Import`, `Api.Forecast`, `Api.Categories` (upgraded to `pageOrFragmentWithStrip`), `Api.Settings` (wiring `HX-Request` and atomic `toggleWebhookEnabled`), and `Api.Export` (replacing `ExceptT (Int, Html ())`) (§3.3).
   - **Blast Radius:** ~15 files across `Db.*` and `Api.*`.

3. **W7.1 — View-Layer Poka-Yoke, Pure Nudge ADTs & End-to-End `NumberLocale`:**
   - **Deliverables:**
     - Replace `cta :: Html ()` in `RegisterPayload`, `QuickAddPayload`, and `TransactionsPageView` with a pure `PostWriteNudge` ADT; replace hardcoded `"Savings Goals"` English group-name matching (`src/Api/Budget.hs:703`) with an explicit `isSavingsGroup` / `GroupRole` attribute (§3.4).
     - Introduce `SettingsPageView` + `OneTimeSecret` (eliminating the 4-`Maybe Text` signature in `Api.View.Settings:43`), replace `Bool` / `Maybe Text` flags with `RenderTarget`, `EntrySurface`, `AccountScope`, and `ReturnTarget`, and remove all `_ ->` wildcards on domain sum types in `Api.View.*` (§3.4).
     - Thread `UserSettings.numberLocale` (`formatMoney`) consistently across all display-only euro figures in `Api.View.Common` (`accountsStripAside`), `Accounts`, `Transactions`, `Reports`, `Forecast`, `Recurring`, `Import`, and `Nudge`, keeping ungrouped `centsToEuroText` strictly for editable `<input>` values (§3.4).
     - Upgrade `test/Api/*Spec.hs` assertions from loose `bodyContains "active"` substring checks to targeted element/attribute assertions (§4.4).
   - **Blast Radius:** ~18 files in `src/Api/View/**` and `test/Api/**`.

---

### Tier 3 — Deep Architectural Shifts (Weeks 8–12)
*Goal: Seal persistence transaction capabilities and domain scalar invariants at compile time so entire categories of bugs (nested SQLite transactions, unvalidated strings/dates/IDs, and internal helper leaks) cannot be expressed.*

1. **W8.1–W9.2 — Enforce `ReadTx` / `WriteTx` Capability Tokens Across All `Db.*` (`GEMINI.md` `D-2A` Completion):**
   - **Deliverables:**
     - Complete the unfinished `Db.Handle` capability design (`src/Db/Handle.hs:30-60`): expose `withReadTx :: DbPool -> (ReadTx -> IO a) -> IO a`, `withWriteTx :: DbPool -> (WriteTx -> IO a) -> IO a`, and `withWriteTxE :: DbPool -> (WriteTx -> ExceptT e IO a) -> IO (Either e a)`, plus `writeAsRead :: WriteTx -> ReadTx` (§2.1).
     - Migrate every `Db.*` query function from `DbConn -> IO a` to `ReadTx -> IO a`, and every primitive mutation (`insert*InTx`, `setAssignment`, `upsertCategoryGoal`, `reconcileAccountTx`) to `WriteTx -> ...`.
     - Delete the `wrapDbConn (readTxConn tx)` laundering antipattern (`src/Db/Budget.hs:69`, `src/Db/Forecast.hs:133`, `src/Db/Transaction/Query.hs:96`) and unexport raw guard-bypassing helpers (`archiveAccount`, `archiveCategoryGroup`, `archiveCategory`, `reconcileAccount`, `insert*InTx` over `DbConn`) from public `Db.*` module headers.
     - **Compile-Time Guarantee:** Calling a read snapshot across two separate pool checkouts or nesting a transaction-opening `withWriteTx` inside an already-open `WriteTx` becomes a **GHC type error** rather than a runtime `SQLite3 returned ErrorError while attempting to perform step: cannot start a transaction within a transaction`.
   - **Blast Radius:** ~28 files across `src/Db/**`, `src/App/LedgerService.hs`, and `test/Db/**`.

2. **W10.1–W11.2 — Seal Domain IDs, `NonEmptyName`, `PayeeText`, `BoundedDay` & `Db.Internal.Unsafe`:**
   - **Deliverables:**
     - Collapse all 10 view `*IdText` helpers to `idKeyText :: IdKey id => id -> Text` (§3.4), stop exporting raw ID constructors `(..)` and `unsafeIdFromInt64` from `Domain.Id` / `Domain.Types` (exposing only `mkPositiveId`, `idKeyInt64`, and `Db.Field.FromField` positive-key decoding), and seal `Categorization`'s `TransferLeg` behind a unidirectional `pattern TransferLeg` (§1.1).
     - Adopt `NonEmptyName` (parameterized or accompanied by `PayeeText` `<= 160` and `BoundedDay` `[1900..2200]`) across `Account`, `CategoryGroup`, `Category`, `Transaction`, `RecurringRule`, `ForecastScenario`, `ApiToken`, and `Webhook`, so `mkInflowTransaction`, `mkSpendingTransaction`, and `LedgerService` commands require pre-parsed evidence at compile time ("Parse, Don't Validate") (§1.1).
     - Move all `unsafeReconstruct*` and `*Fields` records out of public `Domain.*` exports into `Domain.Internal.Reconstruct`, restricted via `.hlint.yaml` `modules:` rules exclusively to `Db.*`, `Domain.Archive.Codec`, and `Domain.Gen` (§1.1, §4.4).
   - **Blast Radius:** ~30 files across `src/Domain/**`, `src/Db/**`, `src/Api/**`, and `.hlint.yaml`.

3. **W12.1–W12.2 — Stateful Property-Based Command Fuzzing & Final 50k-Row Benchmark Sign-Off:**
   - **Deliverables:**
     - Build a stateful QuickCheck command-sequence property (`Test.QuickCheck.Monadic` over `App.LedgerService`) executing interleaved sequences of `createAccount` (including `CreditCard`), `recordInflow`, `recordSpending`, `recordTransfer`, `moveBudgetMoney`, `coverOverspent`, `reconcileAccount`, `archiveCategory`, `exportLedgerArchive`, and `restoreLedgerArchive` against a real migrated SQLite connection—asserting after **every step** that:
       1. Generalized Invariant 1 (`rolloverMonthsWithDeltas` cash + cumulative card reservation delta conservation) holds across all months;
       2. `exportLedgerArchive >>= restoreLedgerArchive IntoEmpty` is an exact lossless identity;
       3. `PRAGMA integrity_check` and `PRAGMA foreign_key_check` return clean.
     - Run the full expanded `stack bench` suite (`1y` / `5y` / `10y` 50k-row scale, `+RTS -T`) to verify allocation and latency improvements from single-snapshot writes, `Text`-native CSV parsing, and `O(log N)` view rendering before locking the hardened baseline.
   - **Blast Radius:** 3 files (`test/App/LedgerStateMachineSpec.hs`, `bench/Main.hs`, `docs/RUNBOOK.md`).

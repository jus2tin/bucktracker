# Repo-Wide Domain Encapsulation & `OverloadedRecordDot` Audit + Remediation Spec

- **Date:** 2026-11-30 *(Updated 2026-11-30: Product Owner selected Option A — GHC 9.10 `OverloadedRecordDot` + `DuplicateRecordFields` + `NoFieldSelectors` + read-only `HasField`, replacing `lens`)*
- **Author:** Carbon / Gemini (Architect)
- **Trigger:** Inspection of `Domain.Recurring.RecurringRule` (`rr*` prefix-soup accessors leaking record updates past `mkRecurringRule`/`validateRecurringInputs`)
- **Governance:** [`GEMINI.md`](../../GEMINI.md) ("Dependency Policy & Record Encapsulation")
- **Target Branch / Scope:** Repo-wide `src/Domain/**`, `src/Db/**`, `src/Api/**`, `test/**`, and `package.yaml` (`OverloadedRecordDot` in `default-extensions`; **zero** new Hackage packages, **zero** TemplateHaskell)
- **Resolution Commits (`refactor/record-encapsulation`):** `21e1ec4` (`AUDIT-16`), `2db309f` (`AUDIT-17`), `94e8d31` (`AUDIT-18`), `c3e671a` (`AUDIT-19`) — **All 4 tickets resolved (`409` examples, `0` failures, `-Werror` clean)**

---

## Resolution Sign-Off Summary (2026-11-30)

Commits `21e1ec4`..`c3e671a` cleanly closed `AUDIT-16`–`AUDIT-19` under **Option A** (GHC 9.10 `OverloadedRecordDot` + module-local `DuplicateRecordFields, NoFieldSelectors` + read-only `GHC.Records.HasField` instances):
- **Zero new dependencies & zero TemplateHaskell:** `package.yaml` adds only `- OverloadedRecordDot` under `default-extensions`.
- **All 6 invariant-guarded entities sealed:** `RecurringRule`, `Account`, `CategoryGroup`, `Category`, `YearMonth`, and `Transaction` export only their type constructors, validated constructors / `unsafeReconstruct*`, and read-only `HasField` instances (record-update syntax `x { ... }` fails to compile outside each defining module).
- **Zero leftover prefix-soup selectors:** Verified repo-wide across `src/` and `test/` (`409` examples, `0` failures, `-Werror` clean).

---

## 1. Executive Summary & Root Causes

A full audit of `src/Domain/**` uncovered two systemic design defects:

1. **Broken Invariant Encapsulation via Exported Record Selectors & Raw Constructors:**
   - Even where a module hides the data constructor (omitting `(..)` — e.g., `Domain.Recurring.RecurringRule`, `Domain.Account.Account`, `Domain.Category.Category`/`CategoryGroup`, `Domain.Types.YearMonth`), **exporting raw record field labels still leaks record-update syntax**:
     ```haskell
     -- Compiles everywhere, completely bypassing mkRecurringRule / validateRecurringInputs!
     let broken = rule { rrAmount = cents (-500), rrExpectedDay = 99 }
     ```
     The same leak applies to `a { accName = "", accIban = Just "bad" }`, `c { catName = "   " }`, and `ym { ymMonth = 99, ymYear = maxBound }` (bypassing `AUDIT-01`'s `[1900, 2200]` guard!).
   - Worse, `Domain.Transaction` literally exports `Transaction (..)`, `Categorization (..)`, and `TransactionLine (..)`, allowing any caller to bypass `mkTransferPair`'s `TransferRequiresDistinctAccounts` and `TransferAmountMustBePositive` checks or mutate a `Transaction` in place.
2. **Hand-Rolled Prefix-Soup Accessors (`rr*`, `acc*`, `tx*`, `nwp*`, etc.):**
   - Virtually every module in `src/Domain/**` prefixes every record field (`rr*`, `rrv*`, `rms*`, `acc*`, `cg*`, `cat*`, `tx*`, `tl*`, `asg*`, `cm*`, `rollover*`, `mb*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `ir*`, `ps*`) solely to avoid GHC field-name collisions.
   - Instead of pulling in `lens` (~40+ transitive packages) and `TemplateHaskell`, Bucktracker leverages **GHC 9.10's built-in record system** (`OverloadedRecordDot`, `DuplicateRecordFields`, `NoFieldSelectors`, and `GHC.Records.HasField`):
     - **Invariant-guarded entities** expose **read-only `HasField` instances** (`rule.amount`, `acc.name`, `tx.id`) while hiding raw constructors and `_`-prefixed fields under `NoFieldSelectors` so record update (`r { ... }`) is a compile-time error.
     - **Pure DTO / view / report records** use `DuplicateRecordFields` + `NoFieldSelectors` with clean unprefixed field names (`pt.netWorth`, `cm.assigned`, `row.bookingDate`).

---

## 2. Repo-Wide Audit Matrix (`src/Domain/**`)

### Group A — Invariant-Guarded Domain Types (CRITICAL / HIGH)

*These types enforce construction/domain invariants (`mk*`, `validate*`, `unsafeReconstruct*`). Raw constructors and raw record selectors MUST NOT be exported; expose only read-only `GHC.Records.HasField` instances and validated constructors/updaters.*

| Module | Type | Current Export & Leak | Invariant Bypassed |
|---|---|---|---|
| `src/Domain/Recurring.hs` | `RecurringRule` | Exports `RecurringRule` + 10 raw selectors (`rrId`, `rrName`, `rrPayeeMatch`, `rrCategoryId`, `rrAmount`, `rrCadence`, `rrExpectedDay`, `rrAnchorMonth`, `rrIsFixedObligation`, `rrArchivedAt`) | `r { rrAmount = cents (-500), rrExpectedDay = 99, rrAnchorMonth = Just 99 }` bypasses `validateRecurringInputs` / `mkRecurringRule` |
| `src/Domain/Account.hs` | `Account` | Exports `Account` + 5 raw selectors (`accId`, `accName`, `accType`, `accArchivedAt`, `accIban`) | `a { accName = "", accIban = Just "not normalized" }` bypasses `mkAccount` / `nonEmptyName` / `normalizeIban` |
| `src/Domain/Category.hs` | `CategoryGroup`, `Category` | Exports raw selectors (`cgId`, `cgName`, `cgArchivedAt`; `catId`, `catGroupId`, `catName`, `catArchivedAt`) | `c { catName = "   " }` bypasses `mkCategoryGroup` / `mkCategory` / `nonEmptyName` |
| `src/Domain/Types.hs` | `YearMonth` | Exports `ymYear`, `ymMonth` (raw record selectors) | `ym { ymYear = maxBound, ymMonth = 99 }` bypasses `mkYearMonth` (`AUDIT-01` `[1900, 2200]` & `[1..12]` bounds) |
| `src/Domain/Transaction.hs` | `Transaction`, `Categorization`, `TransactionLine` | Exports `Transaction (..)`, `Categorization (..)`, `TransactionLine (..)` and raw `tx*`/`tl*` selectors | Raw constructor / record update bypasses `mkTransferPair` (`TransferRequiresDistinctAccounts`, `TransferAmountMustBePositive`) and allows zero-sum transfer leg mismatch |

### Group B — Pure Value / View / Report DTOs (MEDIUM)

*These records are pure derived outputs or plain tuples-with-names (no cross-field smart-constructor invariants). Prefix soup (`rrv*`, `rms*`, `asg*`, `cm*`, `mb*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `ir*`, `ps*`) should be eliminated via module-local `DuplicateRecordFields` + `NoFieldSelectors` + unprefixed field names accessed with `OverloadedRecordDot`.*

| Module | Types | Current Prefix-Soup Fields |
|---|---|---|
| `src/Domain/Recurring.hs` | `RecurringRuleView`, `RecurringMonthSummary` | `rrvRule`, `rrvMonthlyAccrual`, `rrvDueDate`, `rrvStatus`; `rmsMonth`, `rmsFixedBaseline`, `rmsDiscretionaryBaseline`, `rmsCombinedBaseline`, `rmsTotalAccrualThisMonth`, `rmsRemainingUnfunded`, `rmsFixedRules`, `rmsDiscretionaryRules` |
| `src/Domain/Budget.hs` | `Assignment`, `CategoryMonth`, `Rollover`, `MonthlyBudget` | `asgCategory`, `asgMonth`, `asgAmount`; `cmCategory`, `cmMonth`, `cmAssigned`, `cmActivity`, `cmCarriedIn`; `rolloverCarry`, `rolloverRtaAdjustment`; `mbMonth`, `mbCategoryMonths`, `mbReadyToAssign` |
| `src/Domain/Report.hs` | `NetWorthPoint`, `CategorySpending`, `GroupSpending`, `CashFlowMonth` | `nwp*` (8 fields), `cs*` (5 fields), `gs*` (4 fields), `cfm*` (5 fields) |
| `src/Domain/Import.hs` | `ImportedRow`, `ParsedStatement` | `ir*` (8 fields), `ps*` (5 fields) |

---

## 3. Turnkey Remediation Queue (`AUDIT-16`–`AUDIT-19`)

> **Manifest Prerequisites (Updated 2026-11-30 — Product Owner Approved Option A):**
>
> - **Zero new Hackage dependencies & zero `TemplateHaskell`.**
> - **`package.yaml` (`default-extensions`):** Add `- OverloadedRecordDot` in `AUDIT-16` (and regenerate `bucktracker.cabal` via `hpack` / `stack`). Do **not** add `NoFieldSelectors` or `DuplicateRecordFields` to global `default-extensions`—keep them module-local inside `Domain.*` (and any opted-in modules) so each atomic commit `AUDIT-17`–`19` compiles cleanly without breaking unmigrated `Api.*` form selectors.
> - **`HasField` + `NoFieldSelectors` implementation detail:** Under `NoFieldSelectors`, GHC does not generate top-level selector functions for record fields (`_rrName`), so define `HasField` instances cleanly using pattern matching or field dot access inside the defining module (e.g. `instance HasField "name" RecurringRule Text where getField RecurringRule {_rrName = x} = x` or `getField r = r._rrName`, noting `OverloadedRecordDot` uses `HasField` *except* on fields whose selector/record is in scope inside the defining module — pattern matching `RecurringRule {_rrName = x} = x` is 100% unambiguous and never triggers `-Wunused-binds`!).

---

### `AUDIT-16` (HIGH) — Enable `OverloadedRecordDot` Globally in `package.yaml` — ✅ RESOLVED (`21e1ec4`)

- **Location:** `package.yaml`, `bucktracker.cabal`
- **Why:** Enables `x.field` and `(.field)` syntax across `src/` and `test/` with zero new dependencies and zero TemplateHaskell, preparing `AUDIT-17`–`AUDIT-19`.
- **Implementation Requirements:**
  1. Add `- OverloadedRecordDot` under `default-extensions` in `package.yaml` (and update generated `bucktracker.cabal`).
  2. Resolve any accidental spaceless function composition (`f.g` where `f . g` was intended — `ormolu` style already uses spaces, so likely zero sites).
- **Acceptance Criteria:**
  - [x] `package.yaml` enables `OverloadedRecordDot` in `default-extensions` with zero new packages added.
  - [x] `stack test --fast --ghc-options="-Werror"` passes with zero warnings and zero failures.

---

### `AUDIT-17` (CRITICAL) — Lock Down `RecurringRule` & Migrate `Domain.Recurring` to `HasField` / `OverloadedRecordDot` — ✅ RESOLVED (`2db309f`)

- **Location:** `src/Domain/Recurring.hs`, `src/Db/Recurring.hs`, `src/Api/Recurring.hs`, `test/*/RecurringSpec.hs`
- **Problem:** `Domain.Recurring` exports all 10 raw `rr*` record selectors alongside `RecurringRule`, letting any external caller write `rule { rrAmount = cents (-500), rrExpectedDay = 99 }` and bypass `mkRecurringRule` / `validateRecurringInputs`. It also uses `rr*`, `rrv*`, and `rms*` prefixes everywhere.
- **Implementation Requirements:**
  1. Add `{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}` at the top of `src/Domain/Recurring.hs` and import `GHC.Records (HasField (getField))`.
  2. Rename `RecurringRule` fields internally to `_rrId`, `_rrName`, `_rrPayeeMatch`, `_rrCategoryId`, `_rrAmount`, `_rrCadence`, `_rrExpectedDay`, `_rrAnchorMonth`, `_rrIsFixedObligation`, `_rrArchivedAt`, and export `RecurringRule` (type constructor only — **no** `(..)` and **no** `_rr*`).
  3. Define read-only `HasField` instances on `RecurringRule`:
     - `HasField "id" RecurringRule RecurringRuleId`
     - `HasField "name" RecurringRule Text`
     - `HasField "payeeMatch" RecurringRule Text`
     - `HasField "categoryId" RecurringRule CategoryId`
     - `HasField "amount" RecurringRule Cents`
     - `HasField "cadence" RecurringRule RecurringCadence`
     - `HasField "expectedDay" RecurringRule Int`
     - `HasField "anchorMonth" RecurringRule (Maybe Int)`
     - `HasField "isFixedObligation" RecurringRule Bool`
     - `HasField "archivedAt" RecurringRule (Maybe UTCTime)`
  4. Migrate `RecurringRuleView` (`rule`, `monthlyAccrual`, `dueDate`, `status`) and `RecurringMonthSummary` (`month`, `fixedBaseline`, `discretionaryBaseline`, `combinedBaseline`, `totalAccrualThisMonth`, `remainingUnfunded`, `fixedRules`, `discretionaryRules`) to clean unprefixed fields under `DuplicateRecordFields, NoFieldSelectors`.
  5. Update `baselineMonthlyAmount (.isFixedObligation)` / `(not . (.isFixedObligation))` and update all callers in `Domain.Recurring`, `Db.Recurring`, `Api.Recurring`, `test/Domain/RecurringSpec.hs`, `test/Db/RecurringSpec.hs`, and `test/Api/RecurringSpec.hs` to dot syntax (`rule.amount`, `view.status`, `rms.fixedBaseline`).
- **Acceptance Criteria:**
  - [x] Neither `RecurringRule (..)` nor any raw `RecurringRule` record selector (`rr*` / `_rr*`) is exported from `Domain.Recurring` or `Domain`.
  - [x] External code cannot mutate `RecurringRule` via record-update syntax (`r { ... }`) — only read via `r.field`.
  - [x] `rr*`, `rrv*`, and `rms*` prefix soup is removed.

---

### `AUDIT-18` (HIGH) — Lock Down `Account`, `CategoryGroup`, `Category`, `YearMonth`, `Transaction` — ✅ RESOLVED (`94e8d31`)

- **Locations:**
  - `src/Domain/Account.hs`
  - `src/Domain/Category.hs`
  - `src/Domain/Types.hs` (`YearMonth`)
  - `src/Domain/Transaction.hs` (`Transaction`, `TransactionLine`, `Categorization`)
  - Downstream callers in `src/Domain/**`, `src/Db/**`, `src/Api/**`, `test/**`
- **Problem:** Every invariant-guarded entity in Bucktracker leaks raw record selectors (`acc*`, `cg*`, `cat*`, `ymYear`/`ymMonth`, `tx*`/`tl*`), and `Domain.Transaction` also leaks `Transaction (..)`, `Categorization (..)`, and `TransactionLine (..)`.
- **Implementation Requirements:**
  1. Enable module-local `{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}` and import `GHC.Records (HasField (getField))` in `Domain.Account`, `Domain.Category`, `Domain.Types`, and `Domain.Transaction`.
  2. **`Account` (`Domain.Account`):** Rename fields to `_acc*`, hide constructor & `_acc*`, expose read-only `HasField` instances (`"id" :: AccountId`, `"name" :: Text`, `"accountType" :: AccountType`, `"archivedAt" :: Maybe UTCTime`, `"iban" :: Maybe Text`). Export type `Account` (no `(..)`), `mkAccount`, `unsafeReconstructAccount`, `isOnBudget`, `isArchived`, `sameBudgetStatus`, `normalizeIban`.
  3. **`CategoryGroup` & `Category` (`Domain.Category`):** Rename fields to `_cg*` and `_cat*`, hide constructors & `_`-fields, expose read-only `HasField` instances (`"id"`, `"name"`, `"archivedAt"`, plus `"groupId"` on `Category`).
  4. **`YearMonth` (`Domain.Types`):** Rename fields to `_ymYear`, `_ymMonth`, hide constructor & `_ym*`, expose read-only `HasField "year" YearMonth Int` and `HasField "month" YearMonth Int`, preserving `AUDIT-01`'s `[1900, 2200]` and `[1..12]` guarantees against `ym { ymMonth = 99 }`.
  5. **`Transaction` (`Domain.Transaction`):**
     - Hide `Transaction`'s raw constructor and `_tx*` fields; add `unsafeReconstructTransaction` for `Db.Transaction` / test fixtures (mirroring `Account`).
     - Expose read-only `HasField` instances (`"id" :: TransactionId`, `"accountId" :: AccountId`, `"date" :: Day`, `"payee" :: Text`, `"status" :: TransactionStatus`, `"categorization" :: Categorization`, `"importHash" :: Maybe ImportHash`, plus computed `"amount" :: Cents` delegating to `transactionAmount`).
     - On `TransactionLine`, use unprefixed `categoryId :: CategoryId` and `amount :: Cents` (exporting `TransactionLine (..)` under `NoFieldSelectors`).
     - Export `Categorization (..)` read-only for clean pattern matching (`Categorized`, `Inflow`, `TransferLeg`) — because `Transaction`'s constructor is hidden behind `mkInflowTransaction`, `mkSpendingTransaction`, `mkTransferPair`, and `unsafeReconstructTransaction`, external callers can no longer substitute an unvalidated `Categorization` into an existing `Transaction`.
  6. Update all `acc*`, `cg*`, `cat*`, `ym*`, `tx*`, `tl*` callers across `Domain.*`, `Db.*`, `Api.*`, and `test/**` to dot syntax (`acc.id`, `cat.name`, `ym.month`, `tx.accountId`, `tx.amount`, `l.categoryId`).
- **Acceptance Criteria:**
  - [x] No raw record selectors are exported from `Domain.Account`, `Domain.Category`, `Domain.Types` (`YearMonth`), or `Domain.Transaction` (`Transaction`, `TransactionLine`).
  - [x] `Transaction` raw constructor is hidden behind `mkInflowTransaction`, `mkSpendingTransaction`, `mkTransferPair`, and `unsafeReconstructTransaction`.
  - [x] All `acc*`, `cg*`, `cat*`, `ym*`, `tx*`, `tl*` callers updated to `OverloadedRecordDot`.

---

### `AUDIT-19` (MEDIUM) — Migrate Pure DTO/Budget/Report/Import Records to Unprefixed `NoFieldSelectors` + `OverloadedRecordDot` — ✅ RESOLVED (`c3e671a`)

- **Locations:**
  - `src/Domain/Budget.hs` (`Assignment`, `CategoryMonth`, `Rollover`, `MonthlyBudget`)
  - `src/Domain/Report.hs` (`NetWorthPoint`, `CategorySpending`, `GroupSpending`, `CashFlowMonth`)
  - `src/Domain/Import.hs` (`ImportedRow`, `ParsedStatement`) + `Domain.Import.{Camt053,AbnTab}`
- **Problem:** Non-invariant pure value records expose ~40+ hand-prefixed fields (`asg*`, `cm*`, `rollover*`, `mb*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `ir*`, `ps*`).
- **Implementation Requirements:**
  1. Enable module-local `{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}` in `Domain.Budget`, `Domain.Report`, and `Domain.Import`.
  2. Rename all prefix-soup fields to clean unprefixed names (e.g. `categoryId`, `month`, `amount`, `assigned`, `activity`, `carriedIn`, `carry`, `rtaAdjustment`, `categoryMonths`, `readyToAssign`, `onBudgetCash`, `trackingAssets`, `trackingLiabilities`, `totalAssets`, `totalDebts`, `netWorth`, `monthlyChange`, `grossOutflow`, `refunds`, `netSpent`, `shareBp`, `groupId`, `categories`, `inflows`, `netCategorized`, `netCashFlow`, `savingsRateBp`, `bookingDate`, `valueDate`, `suggestedPayee`, `counterpartyIban`, `remittance`, `bankTxCode`, `importHash`, `format`, `accountRef`, `openingBalance`, `closingBalance`, `rows`) while preserving explicit module export lists (`Type (..)`).
  3. Update callers in `Domain.*`, `Db.*`, `Api.*`, and `test/**` to dot syntax (`pt.netWorth`, `cm.assigned`, `row.bookingDate`, `stmt.rows`).
- **Acceptance Criteria:**
  - [x] Prefix-soup accessors (`asg*`, `cm*`, `rollover*`, `mb*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `ir*`, `ps*`) replaced by unprefixed `NoFieldSelectors` fields accessed via `OverloadedRecordDot`.
  - [x] `stack test --fast --ghc-options="-Werror"` passes with zero warnings (`-Wall`, `-Wmissing-export-lists`, `-Wunused-packages`, `-Wunused-top-binds`) and zero failures.

# Repo-Wide Domain Encapsulation & Optics Audit + Remediation Spec

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect)
- **Trigger:** Inspection of `Domain.Recurring.RecurringRule` (`rr*` prefix-soup accessors leaking record updates past `mkRecurringRule`/`validateRecurringInputs`)
- **Governance:** [`GEMINI.md`](../../GEMINI.md) ("Dependency Policy & Optics Preference")
- **Target Branch / Scope:** Repo-wide `src/Domain/**`, `src/Db/**`, `src/Api/**`, `test/**`, and `package.yaml` (upon Product Owner confirmation of the `lens` dependency)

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
   - Virtually every module in `src/Domain/**` prefixes every record field (`rr*`, `rrv*`, `rms*`, `acc*`, `cg*`, `cat*`, `tx*`, `tl*`, `asg*`, `cm*`, `rollover*`, `mb*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `ir*`, `ps*`) just to avoid GHC field-name collisions.
   - Instead of hand-rolling boilerplate accessors, Bucktracker should adopt **`lens`** (`Control.Lens` + `Control.Lens.TH`) once Justin approves adding `lens` to `package.yaml`: **read-only `Getter`s** for invariant-guarded domain entities, and **`makeFieldsNoPrefix` / `makeLenses`** for pure non-invariant DTOs/views/reports.

---

## 2. Repo-Wide Audit Matrix (`src/Domain/**`)

### Group A — Invariant-Guarded Domain Types (CRITICAL / HIGH)

*These types enforce construction/domain invariants (`mk*`, `validate*`, `unsafeReconstruct*`). Raw constructors and raw record selectors MUST NOT be exported; expose only read-only `Getter`s (`Control.Lens.Getter` / `to _field`) and validated constructors/updaters.*

| Module | Type | Current Export & Leak | Invariant Bypassed |
|---|---|---|---|
| `src/Domain/Recurring.hs` | `RecurringRule` | Exports `RecurringRule` + 10 raw selectors (`rrId`, `rrName`, `rrPayeeMatch`, `rrCategoryId`, `rrAmount`, `rrCadence`, `rrExpectedDay`, `rrAnchorMonth`, `rrIsFixedObligation`, `rrArchivedAt`) | `r { rrAmount = cents (-500), rrExpectedDay = 99, rrAnchorMonth = Just 99 }` bypasses `validateRecurringInputs` / `mkRecurringRule` |
| `src/Domain/Account.hs` | `Account` | Exports `Account` + 5 raw selectors (`accId`, `accName`, `accType`, `accArchivedAt`, `accIban`) | `a { accName = "", accIban = Just "not normalized" }` bypasses `mkAccount` / `nonEmptyName` / `normalizeIban` |
| `src/Domain/Category.hs` | `CategoryGroup`, `Category` | Exports raw selectors (`cgId`, `cgName`, `cgArchivedAt`; `catId`, `catGroupId`, `catName`, `catArchivedAt`) | `c { catName = "   " }` bypasses `mkCategoryGroup` / `mkCategory` / `nonEmptyName` |
| `src/Domain/Types.hs` | `YearMonth` | Exports `ymYear`, `ymMonth` (raw record selectors) | `ym { ymYear = maxBound, ymMonth = 99 }` bypasses `mkYearMonth` (`AUDIT-01` `[1900, 2200]` & `[1..12]` bounds) |
| `src/Domain/Transaction.hs` | `Transaction`, `Categorization`, `TransactionLine` | Exports `Transaction (..)`, `Categorization (..)`, `TransactionLine (..)` and raw `tx*`/`tl*` selectors | Raw constructor / record update bypasses `mkTransferPair` (`TransferRequiresDistinctAccounts`, `TransferAmountMustBePositive`) and allows zero-sum transfer leg mismatch |

### Group B — Pure Value / View / Report DTOs (MEDIUM)

*These records are pure derived outputs or plain tuples-with-names (no cross-field smart-constructor invariants). Prefix soup (`rrv*`, `rms*`, `asg*`, `cm*`, `mb*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `ir*`, `ps*`) should be eliminated via `_`-prefixed internal fields + `makeFieldsNoPrefix` / `makeLenses`.*

| Module | Types | Current Prefix-Soup Fields |
|---|---|---|
| `src/Domain/Recurring.hs` | `RecurringRuleView`, `RecurringMonthSummary` | `rrvRule`, `rrvMonthlyAccrual`, `rrvDueDate`, `rrvStatus`; `rmsMonth`, `rmsFixedBaseline`, `rmsDiscretionaryBaseline`, `rmsCombinedBaseline`, `rmsTotalAccrualThisMonth`, `rmsRemainingUnfunded`, `rmsFixedRules`, `rmsDiscretionaryRules` |
| `src/Domain/Budget.hs` | `Assignment`, `CategoryMonth`, `Rollover`, `MonthlyBudget` | `asgCategory`, `asgMonth`, `asgAmount`; `cmCategory`, `cmMonth`, `cmAssigned`, `cmActivity`, `cmCarriedIn`; `rolloverCarry`, `rolloverRtaAdjustment`; `mbMonth`, `mbCategoryMonths`, `mbReadyToAssign` |
| `src/Domain/Report.hs` | `NetWorthPoint`, `CategorySpending`, `GroupSpending`, `CashFlowMonth` | `nwp*` (8 fields), `cs*` (5 fields), `gs*` (4 fields), `cfm*` (5 fields) |
| `src/Domain/Import.hs` | `ImportedRow`, `ParsedStatement` | `ir*` (8 fields), `ps*` (5 fields) |

*(Note: `Domain.Account` / `Domain.Budget` / `Domain.Report` / `Domain.Import` also have small wrapper `newtype`s — `Cents`, `BasisPoints`, `*Id`, `ImportHash` — where `newtype` + `centsValue`/`basisPointsValue` has no cross-field invariant leak and no prefix soup; optionally keep their concise helpers or expose `Iso'` / `Getter`s as helpful.)*

---

## 3. Turnkey Remediation Queue (`AUDIT-16`..`AUDIT-19`)

> **Manifest Prerequisites (Approved by Product Owner Justin, 2026-11-30):**
>
> - **`package.yaml` (library & test `dependencies`):** Add `- lens` (already present in Stackage `lts-24.68`; zero `extra-deps` required). Note `bucktracker.cabal` is hpack-generated from `package.yaml`.
> - **TemplateHaskell Scope Clarification:** Per `CLAUDE.md`, TemplateHaskell remains forbidden for SQL ORMs and JSON, while module-local `{-# LANGUAGE TemplateHaskell, FunctionalDependencies #-}` inside `Domain.*` is explicitly permitted strictly for `Control.Lens.TH` (`makeLenses`, `makeFieldsNoPrefix`, `makeClassy`). Do **not** add `TemplateHaskell` to `default-extensions` in `package.yaml` (note `-Wunused-packages` is active in `package.yaml`).

---

### `AUDIT-16` (HIGH) — Add `lens` & Shared Read-Only Optics (`src/Domain/Optics.hs`)

- **Why:** Shared read-only `Getter` classes let callers use overloaded field optics (`rule ^. name`, `acc ^. name`, `cat ^. archivedAt`, `tx ^. amount`) without prefix soup *and* preserve strict write encapsulation at the type level (`rule & amount .~ cents (-500)` fails to compile when only a `Getter` is exposed!).
- **Implementation Requirements:**
  1. Create `src/Domain/Optics.hs` (and re-export from `src/Domain.hs`), defining minimal read-only `Getter` typeclasses with `FunctionalDependencies`:
     - `HasEntityId s a | s -> a` (`entityId :: Getter s a`) — named `entityId` instead of `id` so it never shadows `Prelude.id` under `-Wall -Werror`.
     - `HasName s a | s -> a` (`name :: Getter s a`)
     - `HasArchivedAt s a | s -> a` (`archivedAt :: Getter s a`)
     - `HasAccountId s a | s -> a` (`accountId :: Getter s a`)
     - `HasCategoryId s a | s -> a` (`categoryId :: Getter s a`)
     - `HasGroupId s a | s -> a` (`groupId :: Getter s a`)
     - `HasAmount s a | s -> a` (`amount :: Getter s a`)
     - `HasMonth s a | s -> a` (`month :: Getter s a`)
     - `HasPayee s a | s -> a` (`payee :: Getter s a`)
  2. Re-export `Control.Lens (Getter, Lens', (^.), (.~), (%~), to, view)` selectively (or via `Domain.Optics` / `Domain`) so every `Db.*`, `Api.*`, and `test/**` module shares consistent combinators without unused-import warnings.
- **Acceptance Criteria:**
  - [ ] `package.yaml` adds `lens` cleanly under `library.dependencies` (and `tests.bucktracker-test.dependencies`).
  - [ ] `src/Domain/Optics.hs` exposes read-only `Getter` classes with zero `Setter`/`Lens'` escape hatches for shared invariant fields.

---

### `AUDIT-17` (CRITICAL) — Lock Down `RecurringRule` & Refactor `Domain.Recurring`

- **Location:** `src/Domain/Recurring.hs`, `src/Db/Recurring.hs`, `src/Api/Recurring.hs`, `test/*/RecurringSpec.hs`
- **Problem:** `Domain.Recurring` exports all 10 raw `rr*` record selectors alongside `RecurringRule`, letting any external caller write `rule { rrAmount = cents (-500), rrExpectedDay = 99 }` and bypass `mkRecurringRule` / `validateRecurringInputs`. It also uses `rr*`, `rrv*`, and `rms*` prefixes everywhere.
- **Implementation Requirements:**
  1. Rename `RecurringRule` fields internally to `_rrId`, `_rrName`, `_rrPayeeMatch`, `_rrCategoryId`, `_rrAmount`, `_rrCadence`, `_rrExpectedDay`, `_rrAnchorMonth`, `_rrIsFixedObligation`, `_rrArchivedAt`, and **do not export** `RecurringRule (..)` or any `_rr*` record selector.
  2. Export `RecurringRule` (type constructor only), `validateRecurringInputs`, `mkRecurringRule`, `unsafeReconstructRecurringRule`, `isArchivedRecurringRule`, plus **read-only `Getter`s only**:
     - `HasEntityId`, `HasName`, `HasCategoryId`, `HasAmount`, `HasArchivedAt` instances on `RecurringRule` (`entityId`, `name`, `categoryId`, `amount`, `archivedAt`), plus module-level read-only `Getter RecurringRule ...` accessors:
       - `payeeMatch :: Getter RecurringRule Text`
       - `cadence :: Getter RecurringRule RecurringCadence`
       - `expectedDay :: Getter RecurringRule Int`
       - `anchorMonth :: Getter RecurringRule (Maybe Int)`
       - `isFixedObligation :: Getter RecurringRule Bool`
  3. Update `fixedObligationMonthlyBaseline` / `discretionaryMonthlyBaseline`: `baselineMonthlyAmount (view isFixedObligation)`.
  4. Migrate `RecurringRuleView` and `RecurringMonthSummary` to `_`-prefixed internal fields + `makeLenses` (or `makeFieldsNoPrefix`), removing all `rrv*` and `rms*` exports.
  5. Update all callers in `Db.Recurring`, `Api.Recurring`, `test/Domain/RecurringSpec.hs`, `test/Db/RecurringSpec.hs`, `test/Api/RecurringSpec.hs` to read via `^.`.
- **Acceptance Criteria:**
  - [ ] Neither `RecurringRule (..)` nor any raw `RecurringRule` record selector (`rr*` / `_rr*`) is exported from `Domain.Recurring` or `Domain`.
  - [ ] External code cannot mutate `RecurringRule` via record-update syntax (`r { ... }`) or `(.~)` — only read via `^.`.
  - [ ] `rr*`, `rrv*`, and `rms*` prefix soup is removed.

---

### `AUDIT-18` (HIGH) — Lock Down `Account`, `CategoryGroup`, `Category`, `YearMonth`, `Transaction`

- **Locations:**
  - `src/Domain/Account.hs`
  - `src/Domain/Category.hs`
  - `src/Domain/Types.hs` (`YearMonth`)
  - `src/Domain/Transaction.hs` (`Transaction`, `TransactionLine`, `Categorization`)
  - Downstream callers in `src/Domain/**`, `src/Db/**`, `src/Api/**`, `test/**`
- **Problem:** Every invariant-guarded entity in Bucktracker leaks raw record selectors (`acc*`, `cg*`, `cat*`, `ymYear`/`ymMonth`, `tx*`/`tl*`), and `Domain.Transaction` also leaks `Transaction (..)`, `Categorization (..)`, and `TransactionLine (..)`.
- **Implementation Requirements:**
  1. **`Account` (`Domain.Account`):** Rename fields to `_acc*`, do not export `_acc*`, implement read-only `Getter` instances (`entityId`, `name`, `archivedAt`) plus read-only `accountType :: Getter Account AccountType` and `iban :: Getter Account (Maybe Text)`. Export type `Account` (no `(..)`), `mkAccount`, `unsafeReconstructAccount`, `isOnBudget`, `isArchived`, `sameBudgetStatus`, `normalizeIban`.
  2. **`CategoryGroup` & `Category` (`Domain.Category`):** Rename fields to `_cg*` and `_cat*`, hide raw selectors, implement read-only `Getter` instances (`entityId`, `name`, `archivedAt`, `groupId` on `Category`), export types without `(..)`, smart constructors (`mkCategoryGroup`, `mkCategory`), `unsafeReconstruct*`, and `isArchivedGroup` / `isArchivedCategory`.
  3. **`YearMonth` (`Domain.Types`):** Rename fields to `_ymYear`, `_ymMonth`, hide raw selectors, export read-only `year :: Getter YearMonth Int` and `month :: Getter YearMonth Int` (or via `HasMonth` / `ymYearGetter`), preserving `AUDIT-01`'s `[1900, 2200]` and `[1..12]` guarantees against `ym { ymMonth = 99 }`.
  4. **`Transaction` (`Domain.Transaction`):**
     - Hide `Transaction`'s raw constructor and `_tx*` fields (`unsafeReconstructTransaction` added for `Db.Transaction` / test fixtures, mirroring `Account`).
     - Export read-only `Getter`s (`entityId`, `accountId`, `payee`, `amount` via `transactionAmount`, plus `txDate :: Getter Transaction Day`, `txStatus :: Getter Transaction TransactionStatus`, `categorization :: Getter Transaction Categorization`, `importHash :: Getter Transaction (Maybe ImportHash)`).
     - Replace `tlCategory`/`tlAmount` record selectors on `TransactionLine` with `_tlCategory`/`_tlAmount` + `makeLenses` (or read-only `categoryId`/`amount` `Getter`s — `TransactionLine` fields are `CategoryId` and `Cents` with no multi-field invariant, though `Categorization`'s `TransferLeg` MUST keep its invariants guarded by `mkTransferPair` / smart constructors or read-only inspection patterns if pattern matching is retained). Note: keep pattern matching ergonomic (either keep `Categorization` data constructors read-only if `mkTransferPair` guards `Transaction` construction, OR provide explicit prisms/patterns). Actually locking down `Transaction` itself (`_tx*` unexported + `mkInflowTransaction` / `mkSpendingTransaction` / `mkTransferPair` / `unsafeReconstructTransaction`) closes the record-update hole cleanly while keeping pattern matching on `Categorization` (`Categorized` / `Inflow` / `TransferLeg`) simple and readable. Even better: mark `TransferLeg` smartly via `Transaction` encapsulation so callers cannot substitute an unvalidated `Categorization` into a `Transaction`!
- **Acceptance Criteria:**
  - [ ] No raw record selectors are exported from `Domain.Account`, `Domain.Category`, `Domain.Types` (`YearMonth`), or `Domain.Transaction` (`Transaction`, `TransactionLine`).
  - [ ] `Transaction` raw constructor is hidden behind `mkInflowTransaction`, `mkSpendingTransaction`, `mkTransferPair`, and `unsafeReconstructTransaction`.
  - [ ] All `acc*`, `cg*`, `cat*`, `ym*`, `tx*`, `tl*` callers updated to `^.`.

---

### `AUDIT-19` (MEDIUM) — Migrate Pure DTO/Budget/Report/Import Records to `lens`

- **Locations:**
  - `src/Domain/Budget.hs` (`Assignment`, `CategoryMonth`, `Rollover`, `MonthlyBudget`)
  - `src/Domain/Report.hs` (`NetWorthPoint`, `CategorySpending`, `GroupSpending`, `CashFlowMonth`)
  - `src/Domain/Import.hs` (`ImportedRow`, `ParsedStatement`) + `Domain.Import.{Camt053,AbnTab}`
- **Problem:** Non-invariant pure value records expose ~40+ hand-prefixed fields (`asg*`, `cm*`, `rollover*`, `mb*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `ir*`, `ps*`).
- **Implementation Requirements:**
  1. Rename fields to `_`-prefixed internal names and generate optics via `makeLenses` / `makeFieldsNoPrefix` (and `Domain.Optics` instances where appropriate, e.g. `month`, `amount`, `categoryId`, `importHash`), keeping module exports explicit to satisfy `-Wmissing-export-lists`.
  2. Update callers in `Domain.*`, `Db.*`, `Api.*`, and `test/**`.
- **Acceptance Criteria:**
  - [ ] Prefix-soup accessors (`asg*`, `cm*`, `rollover*`, `mb*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `ir*`, `ps*`) replaced by clean `lens` optics.
  - [ ] `stack test --fast --ghc-options="-Werror"` passes with zero warnings (`-Wall`, `-Wmissing-export-lists`, `-Wunused-packages`, `-Wunused-top-binds`) and zero failures.

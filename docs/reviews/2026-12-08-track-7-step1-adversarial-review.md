# Adversarial Review — Track 7 Step `T7-1` (`Domain.Archive`, `Db.Archive`, `Db.Maintenance` & CLI)

- **Date:** 2026-12-08
- **Reviewer:** Carbon / Gemini (Architect)
- **Reviewed Commit:** `44c2451` on branch `feat/track-7-step1-portable-archive-and-gdpr`
- **Spec Baseline:** [`../phases/gdpr-portable-bundle-spec.md`](../phases/gdpr-portable-bundle-spec.md) (§§1–4)
- **Verdict:** **PASS** — `T71-01` through `T71-03` verified resolved in `cc00e4a` (`1,203` tests, `0` HLint hints; original `44c2451` was `CHANGES REQUESTED`)

---

## Executive Summary

[`src/Domain/Archive.hs`](../../src/Domain/Archive.hs), [`src/Db/Archive.hs`](../../src/Db/Archive.hs), [`src/Db/Maintenance.hs`](../../src/Db/Maintenance.hs), [`src/Cli.hs`](../../src/Cli.hs), and [`app/Main.hs`](../../app/Main.hs) deliver the full Track 6 lossless JSON schema with zero new dependencies, smart-constructor decoding, and solid test infrastructure (`1,192` tests, `0` HLint hints).

However, inspecting the actual SQL foreign-key graph and credit-card conservation math surfaced **two critical runtime/validation bugs (`T71-01`, `T71-02`)** and **several pre-write validation/fidelity gaps (`T71-03`)** that must be fixed before merging `T7-1` or exposing `T7-2` web routes.

---

## Findings Queue

### `T71-01` [CRITICAL] — `Db.Maintenance.eraseAllLedgerData` Crashes with `SQLITE_CONSTRAINT_FOREIGNKEY` When Any `CreditCard` Account Exists

**Location:** [`src/Db/Maintenance.hs#L42-L46`](../../src/Db/Maintenance.hs#L42-L46)

**Failure Mechanics:**
In `eraseAllLedgerData`:
```haskell
execute_ conn "DELETE FROM category_goals"
execute_ conn "DELETE FROM categories"
execute_ conn "DELETE FROM category_groups"
execute_ conn "DELETE FROM accounts"
```
Since [`migrations/0012_credit_card_accounts.sql#L30`](../../migrations/0012_credit_card_accounts.sql#L30), `accounts.payment_category_id` carries `REFERENCES categories (id) ON DELETE RESTRICT`. Because [`test/Db/ArchiveSpec.hs#L131`](../../test/Db/ArchiveSpec.hs#L131) only tested `eraseAllLedgerData` with a `Checking` account (`payment_category_id IS NULL`), the constraint stayed unexercised. When **any** `CreditCard` account exists, `DELETE FROM categories` fails immediately with `SQLITE_CONSTRAINT_FOREIGNKEY`, crashing both `--erase-ledger --confirm-erase` and `--import-archive ... --replace-with-backup`.

**Fix & Acceptance Criteria:**
- [x] Reorder [`src/Db/Maintenance.hs#L43-L45`](../../src/Db/Maintenance.hs#L43-L45) so `DELETE FROM accounts` executes **before** `DELETE FROM categories` and `DELETE FROM category_groups`. *(Resolved in `cc00e4a`)*
- [x] Add concrete tests in [`test/Db/ArchiveSpec.hs`](../../test/Db/ArchiveSpec.hs) exercising both `eraseAllLedgerData` (with a `CreditCard` account + sentinel IBAN/payee) and `restoreLedgerArchive ... ReplaceWithBackup` over a target containing a `CreditCard` account. *(Resolved in `cc00e4a`)*

---

### `T71-02` [CRITICAL] — `Domain.Archive.checkConservation` Double-Counts Payment-Category Assignments and Falsely Rejects Valid Credit-Card Ledgers

**Location:** [`src/Domain/Archive.hs#L954-L976`](../../src/Domain/Archive.hs#L954-L976)

**Failure Mechanics:**
`checkConservation` asserts:
```haskell
holds mb =
  onBudgetBalanceTotal accounts (txsThrough mb.month)
    <> mconcat [available cm | cm <- mb.categoryMonths, memberIdSet cm.categoryId paymentCategoryIds]
    == foldMap available mb.categoryMonths <> mb.readyToAssign
```
This copies a shortcut that only held in `Domain.BudgetSpec.genMultiMonthCardScenario` where the card's payment category never received manual `Assignment`s (`assigned = 0`) and never went negative (`payoff <= reserved`). Whenever a user **manually assigns money directly to a credit card payment category** (e.g., `€50.00` from `Checking` `RTA` to pay down a pre-existing balance, or covering an overspent card) or overpays a card into `StrictRtaReset`:
- `paymentCategory.assigned` (`€50.00`) increases `available(paymentCategory)` (`+€50.00`), so the LHS adds `+€50.00` **a second time** on top of `Checking`'s `+€50.00` in `onBudgetBalanceTotal` (= `€100.00`), while the RHS (`sum(available) + RTA`) is `€50.00` → **`ArchiveConservationLawViolated` on a completely valid ledger!**

**Exact Conservation Law:**
Because `rolloverCategoryMonthWith` satisfies `carry + rtaAdjustment == available` identically (`ALG-1`), the exact cumulative gap between `sum(available) + RTA` and `onBudgetBalanceTotal` at month `m` is **exclusively** the cumulative credit-card envelope delta (`creditCardEnvelopeDelta`: net reservations minus net card transfer settlements) injected across all months `<= m`, never `available(paymentCategory)`:
$$\sum_{cm \in m.\text{categoryMonths}} \text{available}(cm) + m.\text{readyToAssign} \;=\; \text{onBudgetBalanceTotal}(m) + \sum_{k \le m} \sum_{\text{pid}} \text{creditCardEnvelopeDelta}_k[\text{pid}]$$

**Fix & Acceptance Criteria:**
- [x] Expose a small pure helper from [`src/Domain/Budget.hs`](../../src/Domain/Budget.hs) (`rolloverMonthsWithDeltas`) so `rolloverMonthsWith` shares the exact same `creditCardEnvelopeDelta` calculation and `checkConservation` (as well as [`test/Domain/BudgetSpec.hs`](../../test/Domain/BudgetSpec.hs)) never diverges or approximates. *(Resolved in `cc00e4a`)*
- [x] Add concrete tests in [`test/Domain/ArchiveSpec.hs`](../../test/Domain/ArchiveSpec.hs): (a) a valid ledger with a `CreditCard` purchase, a **manual `Assignment` directly to the card's payment category**, and a `Transfer` payoff passes `validateAndVerifyArchive`; (b) regression guard confirming the old naive `available(paymentCategory)` formula numerically diverges from the exact cumulative envelope-delta sum on that fixture *(accepted scope adjustment: once FK/transfer/categorization checks pass, a conservation violation is algebraically unconstructible unless `rolloverMonthsWith` itself regresses)*. *(Resolved in `cc00e4a`)*

---

### `T71-03` [HIGH] — Pre-Write Archive Validation & Restore Fidelity Gaps

**Locations:**
- [`src/Domain/Archive.hs#L326`](../../src/Domain/Archive.hs#L326), [`#L459-L493`](../../src/Domain/Archive.hs#L459-L493), [`#L665-L686`](../../src/Domain/Archive.hs#L665-L686), [`#L770-L920`](../../src/Domain/Archive.hs#L770-L920)
- [`src/Db/Archive.hs#L119-L183`](../../src/Db/Archive.hs#L119-L183), [`#L313-L322`](../../src/Db/Archive.hs#L313-L322)

**Gaps Identified:**
1. **Mutual counterpart check on transfer legs (`Domain.Archive.checkTransfers`):** Currently checks `a.accountId /= b.accountId` and `sum == 0`, but never checks that `a`'s `counterAccountId == b.accountId` and `b`'s `counterAccountId == a.accountId`.
2. **Silent coercion / missing smart-constructor checks in `FromJSON`:**
   - `accountFromJSON` (`#L326`): `ibanText >>= mkIban` silently turns a corrupted/invalid non-null JSON `iban` string into `Nothing` instead of failing decode.
   - `lineFromJSON` / `transactionFromJSON` (`#L462-L491`): allow `amountCents == 0` on `TransactionLine`, `Inflow`, and `TransferLeg`, whereas the domain/UI parsers disallow zero-cent lines/inflows/transfers.
   - `forecastScenarioFromJSON` (`#L668`): accepts empty/whitespace/control-char `name` without `nonEmptyName` validation (`forecast_scenarios` triggers reject it at DB insert).
3. **Missing SQLite `UNIQUE`/`PRIMARY KEY` pre-checks in `validateAndVerifyArchive`:**
   Before `ReplaceWithBackup` erases an existing database, `validateAndVerifyArchive` must also reject:
   - duplicate `(categoryId, month)` pairs in `assignments` (`PRIMARY KEY (category_id, year, month)`);
   - duplicate `(accountId, importHash)` pairs where `importHash = Just _` in `transactions` (`idx_transactions_account_import_hash`);
   - more than one `isBaseline == True` row in `forecastScenarios` (`idx_forecast_scenarios_baseline`, if present in `0007`).
4. **TOCTOU on `IntoEmpty` & dropped `forecast_scenarios.archived_at` (`src/Db/Archive.hs`):**
   - `restoreLedgerArchive` (`#L172-L174` & `#L210`) checks `isLedgerEmpty` outside `withImmediateTransaction`, creating a TOCTOU window once `T7-2` exposes concurrent HTTP restore (`POST /export/restore-json`). Wrap `IntoEmpty` emptiness verification and `insertVerifiedLedger` in **one** `withImmediateTransactionE` (returning `Left RestoreTargetNotEmpty` cleanly).
   - `allScenarioRowsTx` (`#L119-L121`) omits `archived_at` and `insertForecastScenario` (`#L318`) hardcodes `NULL` for `archived_at` — either include `archived_at` on `ForecastScenario` (so archived scenarios remain archived across round-trips, matching `Db.Archive.hs` Haddock `#L117`) or filter active-only consistently rather than unarchiving them silently on restore.

**Acceptance Criteria:**
- [x] All 4 items above resolved in `Domain.Archive` / `Db.Archive` / `Domain.Projection.ForecastScenario` (`archivedAt` threaded through export/restore; zero-cent rejection kept on `TransferLeg` to match `mkTransferPair`, while `TransactionLine`/`Inflow` stay aligned with their real constructors and generators). *(Resolved in `cc00e4a`)*
- [x] Unit/integration tests in [`test/Domain/ArchiveSpec.hs`](../../test/Domain/ArchiveSpec.hs) & [`test/Db/ArchiveSpec.hs`](../../test/Db/ArchiveSpec.hs) cover: mismatched `counterAccountId` rejection, invalid non-null `iban` / zero-cent transfer leg JSON rejection, duplicate `(categoryId, month)` assignment, duplicate `(accountId, importHash)`, multiple baseline scenarios, and preserved `forecast_scenarios.archived_at`. *(Resolved in `cc00e4a`)*

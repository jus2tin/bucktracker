# Adversarial Review — Track 6 Step `SET-4` (`CreditCard` Envelopes & *Spaarpotjes* Parity)

- **Date:** 2026-12-08
- **Reviewer:** Carbon / Gemini (Architect)
- **Reviewed Commit:** `ca060c4` on branch `feat/track-6-step4-credit-cards-and-spaarpotjes`
- **Spec Baseline:** [`../phases/track-settings-and-budget-algebra-spec.md`](../phases/track-settings-and-budget-algebra-spec.md) (§5, §6.1.4)
- **Verdict:** **CHANGES REQUESTED** (`SET4-01` through `SET4-03`)

---

## Executive Summary

Migration [`0012_credit_card_accounts.sql`](../../migrations/0012_credit_card_accounts.sql), atomic payment-category provisioning in [`src/Db/Account.hs`](../../src/Db/Account.hs), and the UI wiring in [`src/Api/View/Budget.hs`](../../src/Api/View/Budget.hs) are well-structured, and the reported test run (`1,169` examples, `0` failures, `hlint` clean, `stack bench --no-run-benchmarks` clean) shows strong engineering hygiene.

However, the core accounting model for `AccountType = CreditCard` contains a **critical double-debit & rollover defect (`SET4-01`)** (which was also inadvertently encoded into two new tests and masked by an off-by-one category ID fixture), alongside a **migration FK-restoration exception-safety gap (`SET4-02`)** and an **archived-group filter omission (`SET4-03`)**.

---

## Findings Queue

### `SET4-01` [CRITICAL] — Credit-Card Auto-Reservation Double-Debits Spending Categories, Drops Across Month Rollovers, and Never Settles Card Payments

**Locations:**
- [`src/Domain/Budget.hs#L329-L353`](../../src/Domain/Budget.hs#L329-L353) (`applyCreditCardReservations`)
- [`src/Domain/Budget.hs#L456-L524`](../../src/Domain/Budget.hs#L456-L524) (`rolloverMonthsWith`)
- [`src/Api/Budget.hs#L652-L655`](../../src/Api/Budget.hs#L652-L655) (`renderFragment`)
- [`test/Domain/BudgetSpec.hs#L412-L451`](../../test/Domain/BudgetSpec.hs#L412-L451)
- [`test/Api/TransactionsSpec.hs#L413-L444`](../../test/Api/TransactionsSpec.hs#L413-L444)

**Failure Mechanics:**
1. **Double-debiting the spending category (`-s` AND `-r`):**
   Suppose `Checking` holds `+€100.00`, the user assigns `€100.00` to `Groceries`, and spends `-€30.00` on `ICS Visa` (`CreditCard`) categorized to `Groceries`.
   - `buildCategoryMonth` / `rolloverMonthsWith` **already** records `Groceries.activity = -€30.00` (`Groceries.available = €70.00`).
   - `applyCreditCardReservations` then computes `s = €30.00`, `baseline = €100.00`, `r = min(€30.00, €100.00) = €30.00`, and executes:
     - `Groceries.activity := -€30.00 <> (-€30.00) = -€60.00` (**`Groceries.available = €40.00` instead of `€70.00`**)
     - `ICS Visa Payment.activity := +€30.00`
   - A `€30.00` grocery purchase on a credit card incorrectly removes **`€60.00`** from `Groceries` purely to force `sum(available) + RTA == onBudgetBalanceTotal` at display time.
2. **Dropped across month rollovers & never settled on card payoff:**
   - Because `applyCreditCardReservations` runs only as a post-hoc UI transform inside [`Api.Budget.renderFragment`](../../src/Api/Budget.hs#L652), `rolloverMonthsWith` never sees the `+r` reservation in `ICS Visa Payment`. Rolling from Month 1 into Month 2 resets `ICS Visa Payment.carriedIn` to `€0.00` instead of carrying the reserved `+€30.00` to cover next month's `SEPA incasso`.
   - Conversely, paying the card (`Transfer €30.00` from `Checking` to `ICS Visa`) never debits `ICS Visa Payment.activity` by `-€30.00`.
3. **Self-categorization & multi-card edge cases:**
   - In `applyCreditCardReservations` (`src/Domain/Budget.hs#L350-L353`), when `cm.categoryId == cid == paymentCid`, the first guard matches and drops `+r`, breaking zero-sum conservation. That exact bug was triggered and masked in [`test/Api/TransactionsSpec.hs#L414-L420`](../../test/Api/TransactionsSpec.hs#L414-L420), where `POST /accounts (credit_card)` created `category_groups.id = 1` (`"Credit Card Payments"`) and `categories.id = 1` (`"ICS Visa"`), so `groupId = "1"` and `assignCategoryId = "1"` placed `"Groceries"` at `id = 2` while assigning `€100` to and spending `€30` from `id = 1` (`"ICS Visa"` itself), producing `100 - 30 - 30 = 40.00`!
   - When multiple `CreditCard` accounts spend from the same category `C` in one month, each card independently caps `r` against the same `baseline`, allowing total reserved cash to exceed `max(0, available_C^before)`.

**Exact Accounting Law to Implement Inside `rolloverMonthsWith`:**
1. **Integrate credit-card envelope physics directly into `rolloverMonthsWith`** (and remove the render-time-only patch in [`Api.Budget.renderFragment`](../../src/Api/Budget.hs#L652)):
   - **Spending category `C`:** debited **once** (`-s`) by its normal `Categorized` lines — **never** subtract `-r` again from `C`.
   - **Credit-card payment category `paymentCid` (for card `cardAccId`):**
     - **Purchase reservation (`+r`):** For each spending category `cid /= paymentCid` that has net negative card outflows in `(month, cardAccId, cid)` — or summing negative card lines per `(cardAccId, cid)` — move up to `r` into `paymentCid.activity`, threading the remaining `baseline = max zeroCents (nonCardAvailableBefore)` across cards (in ascending `AccountId` order) so multiple cards sharing `C` never reserve more in aggregate than `C` actually had backed in cash.
       - *Note on card refunds:* If a card has a positive `Categorized` line (refund/return) in `cid /= paymentCid`, either net `(cardAccId, cid)` within the month before reserving `s = max 0 (-netCardInC)` (and for net refunds carried over or between months, optionally reduce `paymentCid` by at most `min refund (max 0 paymentAvailable)`, or clearly document month-scoped netting). At minimum, same-month purchase + full refund on the same card must reserve `€0.00`, not `+s`!
     - **Card payoff settlement (`TransferLeg`):** Every `TransferLeg` touching `cardAccId` with amount `legAmt` contributes `negateCents legAmt` to `paymentCid.activity` (so a `+€30.00` payoff from `Checking` into `CreditCard` shifts `ICS Visa Payment.activity` by `-€30.00`, bringing `ICS Visa Payment.available` from `+€30.00` back to `€0.00`).
     - *(Note: User manual assignments to `paymentCid` — e.g., funding an initial pre-existing card debt or covering unbacked overspending — add normally to `paymentCid.assigned`, and `paymentCid` carries forward normally across months via `KeepInCategory`.)*
2. **Universal Conservation Law with Credit Cards:**
   - Because card purchases spend `-s` once on `C`, reserve `+r` into `paymentCid`, and card payoffs add `-legAmt` into `paymentCid`, at every month `m`:
     $$\sum_{cm \in m.\text{categoryMonths}} \text{available}(cm) + m.\text{readyToAssign} \;=\; \text{onBudgetBalanceTotal}(m) + \text{unsettledCardReservation}(m)$$
     where $\text{unsettledCardReservation}(m) = \sum_{\text{card} \in \text{CreditCard}} \bigl(\text{cumReserved}_{\text{card}}(m) - \text{cumCardTransfers}_{\text{card}}(m)\bigr)$.
   - Intuitively: when every card purchase is cash-backed ($r = s$) and unpaid, $\text{cumReserved}_{\text{card}} - \text{cumCardTransfers}_{\text{card}} = -\text{cardBalance}_{\text{card}}$, so **total envelope balances + RTA equals real liquid non-card on-budget cash (`Checking + Savings + Cash`)**; once `Checking` pays `€30.00` to `ICS Visa`, `Checking` drops by `€30.00`, `ICS Visa` rises by `+€30.00` to `€0.00`, `ICS Visa Payment` drops by `-€30.00` to `€0.00`, and `sum(available) + RTA == onBudgetBalanceTotal` holds directly. When no `CreditCard` accounts exist, $\text{unsettledCardReservation}(m) = 0$ and the law reduces identically to `budgetBalancesAccounts`.

**Acceptance Criteria:**
- [ ] `Groceries` (`€100.00` assigned) + `-€30.00` purchase on `ICS Visa` yields **`Groceries.available = €70.00`** and **`ICS Visa Payment.available = €30.00`** (never `€40.00`).
- [ ] Partially backed (`€20.00` assigned, `-€50.00` card spend) yields **`Groceries.available = -€30.00`** and **`ICS Visa Payment.available = €20.00`**.
- [ ] Unbacked (`€0.00` assigned, `-€10.00` card spend) yields **`Groceries.available = -€10.00`** and **`ICS Visa Payment.available = €0.00`**.
- [ ] Multi-month rollover preserves `ICS Visa Payment.carriedIn = €30.00` into Month 2, and a `Transfer` (`Checking` → `ICS Visa` of `€30.00`) in Month 2 settles `ICS Visa Payment.available` to `€0.00` and `ICS Visa` account balance to `€0.00`.
- [ ] Two `CreditCard` accounts spending from the same `Groceries` envelope (`€100.00` assigned, `-€70.00` on Card A, `-€60.00` on Card B) reserve at most `€100.00` total across both payment categories.
- [ ] Same-month purchase `-€30.00` + refund `+€30.00` on `ICS Visa` against `Groceries` reserves `€0.00`.
- [ ] QuickCheck property over multi-month histories with `CreditCard` purchases + `Transfer` payoffs asserts the exact generalized conservation law at every month.
- [ ] [`test/Api/TransactionsSpec.hs`](../../test/Api/TransactionsSpec.hs#L413-L444) fixes the ID off-by-one (`Everyday Expenses` = group `2`, `Groceries` = category `2`, card account `1` or `2` explicit), verifies `Groceries` shows `70.00` (and `ICS Visa` payment envelope shows `30.00`) before payoff, and verifies the payment envelope settles to `0.00` after `Transfer` payoff.

---

### `SET4-02` [HIGH] — `Db.Migrations.applyMigration` Fails to Restore `PRAGMA foreign_keys = ON` on Exception

**Location:** [`src/Db/Migrations.hs#L141-L152`](../../src/Db/Migrations.hs#L141-L152)

**Failure Mechanics:**
In `applyMigration`:
```haskell
when needsFkOff (execute_ conn "PRAGMA foreign_keys = OFF")
withImmediateTransaction conn $ do ...
when needsFkOff $ do
  violations <- query_ conn "PRAGMA foreign_key_check" ...
  unless (null violations) (throwIO (ForeignKeyViolationAfterMigration fileName))
  execute_ conn "PRAGMA foreign_keys = ON"
```
If `Raw.exec` fails mid-migration OR `ForeignKeyViolationAfterMigration` is thrown on line 151, `execute_ conn "PRAGMA foreign_keys = ON"` on line 152 is skipped. A caller catching the exception (or inspecting the connection afterward in tests/startup diagnostics) is left with foreign-key enforcement **silently disabled** on `conn`.

**Fix:**
Wrap the `needsFkOff` block in `Control.Exception.Safe.finally` (since `safe-exceptions` is already our project dependency, `DECISIONS.md` D-3B):
```haskell
if needsFkOff
  then finally
    (do
      execute_ conn "PRAGMA foreign_keys = OFF"
      runBody
      violations <- query_ conn "PRAGMA foreign_key_check" :: IO [(Text.Text, Int, Text.Text, Int)]
      unless (null violations) (throwIO (ForeignKeyViolationAfterMigration fileName)))
    (execute_ conn "PRAGMA foreign_keys = ON")
  else runBody
```

**Acceptance Criteria:**
- [ ] `Db.Migrations.applyMigration` guarantees `PRAGMA foreign_keys = ON` is re-executed via `finally` even when a `REQUIRES-FOREIGN-KEYS-OFF` migration throws an SQL error or `ForeignKeyViolationAfterMigration`.
- [ ] Regression test in [`test/Db/MigrationsSpec.hs`](../../test/Db/MigrationsSpec.hs) executes a failing `REQUIRES-FOREIGN-KEYS-OFF` migration inside a temporary directory, catches the exception, and asserts `PRAGMA foreign_keys` returns `[Only (1 :: Int)]`.

---

### `SET4-03` [MEDIUM] — `Api.Budget.renderFragment` Matches Archived `"Savings Goals"` Groups

**Location:** [`src/Api/Budget.hs#L653-L655`](../../src/Api/Budget.hs#L653-L655)

**Failure Mechanics:**
`renderFragment` resolves the Dutch *Spaarpotjes* group via:
```haskell
savingsGroup <- find ((== savingsGoalsGroupName) . (.name)) groups
```
where `groups` returned by `Db.loadBudgetHistory` includes soft-deleted (`archived_at IS NOT NULL`) category groups. If a user archives an old `"Savings Goals"` group — or recreates a fresh `"Savings Goals"` group while an older archived one shares that name — `find` matches the archived group first (because `ORDER BY sort_order, id` often puts the older archived row earlier), displaying a stale/wrong parity banner instead of hiding it or matching the active `"Savings Goals"` group.

Likewise, `savingsGroupParity` in [`src/Domain/Budget.hs#L364-L370`](../../src/Domain/Budget.hs#L364-L370) sums all `Savings` accounts (including archived zero-balance/legacy accounts if ever present) and all categories in `groupId` without checking `not . isArchivedCategory` — filtering to active categories in `groupId` (and active `Savings` accounts or verifying archival invariants) keeps the parity check consistent with active envelopes.

**Acceptance Criteria:**
- [ ] [`src/Api/Budget.hs#L653-L655`](../../src/Api/Budget.hs#L653-L655) filters `filter (not . isArchivedGroup) groups` before matching `savingsGoalsGroupName` (using `isArchivedGroup` from [`Domain.Category`](../../src/Domain/Category.hs#L67)).
- [ ] [`test/Api/BudgetSpec.hs`](../../test/Api/BudgetSpec.hs) (or `test/Domain/BudgetSpec.hs`) includes a negative regression test showing an archived `"Savings Goals"` group does not display a parity banner or shadow a newly created active `"Savings Goals"` group.

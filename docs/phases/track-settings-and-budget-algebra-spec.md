# Engineering Specification — User Settings, Parametric Rollover Algebra, Category Goals & Credit-Card Envelopes

- **Date:** 2026-12-02 (Refined 2026-12-08 for post-Track G execution)
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing & Migration Gate:** Track G is complete. Execute **before** Track 7 (`gdpr-portable-bundle-spec.md`) and Track 8 (`schema-squash-v1-spec.md`). Use incremental numbered SQL migrations starting at **`migrations/0009_user_settings.sql`** for Step `SET-1` (followed by `0010_*` for `SET-2`/`SET-3`/`SET-4` — Track 8 folds all `0001..000N` migrations cleanly later).
- **Parent Audit:** [`../reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](../reviews/2026-12-02-deep-maintenance-and-vision-audit.md) §§6, 11–12

---

## 1. Track Goal

Unlock the four capabilities that turn Bucktracker from a strict nYNAB clone into a customizable, mathematically airtight European & power-user flagship:
1. **User-Controlled Presentation Settings (`/settings`):** Theme (`system | light | dark`), semantic accent palettes, compact/comfortable table density, and `nl-NL` (`1.234,56`) vs `en-US` (`1,234.56`) formatting — 100% strict CSP (`style-src 'self'`).
2. **Configurable Rollover Algebra (`RolloverPolicy`):** Support nYNAB's strict RTA reset, YNAB4's beloved **"Red Arrow Right"** category debt carry (for reimbursable work/Tikkie expenses!), and automatic surplus sweeping/caps — all proven under **one universal conservation law**.
3. **Category Targets / Goals (`CategoryGoal`):** Monthly funding targets, target balances, and target-by-date goals with visual progress bars and one-click *"Fund Underfunded"*.
4. **Credit-Card Payment Envelopes (`AccountType = CreditCard`) & Dutch *Spaarpotjes* Check:** Automatic cash reservation on credit-card purchases so monthly direct-debit (`SEPA incasso`) card bills are always 100% cash-backed, plus a savings-pot parity check.

---

## 2. Step `SET-1` — User Presentation & Locale Settings (`/settings`)

### 2.1 Pure Domain Types (`src/Domain/Settings.hs`)

```haskell
{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}
module Domain.Settings where

data ThemeMode     = ThemeSystem | ThemeLight | ThemeDark deriving stock (Eq, Ord, Show, Enum, Bounded)
data AccentPalette = AccentSlate | AccentEmerald | AccentNord | AccentAmber | AccentContrast deriving stock (Eq, Ord, Show, Enum, Bounded)
data UiDensity     = DensityComfortable | DensityCompact deriving stock (Eq, Ord, Show, Enum, Bounded)
data NumberLocale  = LocaleNl | LocaleEnUs deriving stock (Eq, Ord, Show, Enum, Bounded)

data UserSettings = UserSettings
  { themeMode              :: ThemeMode
  , accentPalette          :: AccentPalette
  , uiDensity              :: UiDensity
  , numberLocale           :: NumberLocale
  , defaultLanding         :: Text            -- "/budget" | "/transactions" | "/reports" | "/forecast"
  , defaultOverspendPolicy :: OverspendPolicy
  , defaultSurplusPolicy   :: SurplusPolicy
  } deriving stock (Eq, Show)
```

### 2.2 Zero-FOUC Strict-CSP Rendering (`src/Api/Html.hs`, `frontend/css/themes.css`)
- Load `UserSettings` inside the single per-request snapshot (or fast `IORef` cache updated on `POST /settings`) and emit root attributes directly on `<html>`:
  ```html
  <html lang="en" data-theme="dark" data-accent="emerald" data-density="compact">
  ```
  *(When `themeMode == ThemeSystem`, omit `data-theme` so Pico CSS v2 + `light-dark()` automatically follow `prefers-color-scheme`!)*
- Define all 5 accent palettes (`[data-accent="emerald"] { --pico-primary: ...; }`) and `[data-density="compact"] { --bt-row-pad-y: 0.22rem; font-size: 0.92rem; }` in `themes.css` — **zero inline `<style>` tags, zero dynamic CSS generation, 100% CSP `style-src 'self'` compliant**.
- Update `formatMoney :: NumberLocale -> Cents -> Text` so `LocaleNl` renders `1.234,56` (while `Domain.Money.parseSignedEuros` already accepts both `,` and `.` decimals seamlessly!).

### 2.3 Singleton Persistence (`migrations/0009_user_settings.sql`, `src/Db/Settings.hs`, `src/Api/Settings.hs`)
- Store singleton settings in `user_settings (id INTEGER PRIMARY KEY CHECK (id = 1), theme_mode TEXT NOT NULL CHECK (...), accent_palette TEXT NOT NULL CHECK (...), ui_density TEXT NOT NULL CHECK (...), number_locale TEXT NOT NULL CHECK (...), default_landing TEXT NOT NULL CHECK (...), default_overspend_policy TEXT NOT NULL CHECK (...), default_surplus_policy TEXT NOT NULL CHECK (...))` seeded idempotently with `(1, 'system', 'slate', 'comfortable', 'en-US', '/budget', 'strict_rta_reset', 'keep_in_category')` (mirroring Track F's `ensureBaselineScenario` lazy/cold-start pattern so read-only `GET` requests never acquire write locks once row `1` exists, `TF2-01`).
- Seal enum text codecs (`ThemeMode`, `AccentPalette`, `UiDensity`, `NumberLocale`, `DefaultLanding`) in `Domain.Settings` with `TextEnum` / `FromHttpApiData` / `ToHttpApiData` + QuickCheck round-trip properties (`CLAUDE.md` QuickCheck Lawfulness), and never leak raw `SQLError` `500`s on invalid `POST /settings` form inputs.

---

## 3. Step `SET-2` — Parametric Rollover Algebra (`Domain.Budget`)

### 3.1 Policy Sum Types & Universal Conservation Law

Each category resolves its effective `CategoryRolloverPolicy` by falling back from `cat.policyOverride` to `settings.defaultPolicy`:

```haskell
data OverspendPolicy
  = StrictRtaReset     -- ^ nYNAB default: available < 0 resets category to 0, deducts shortfall from next RTA
  | CarryCategoryDebt  -- ^ YNAB4 "Red Arrow Right": available < 0 carries into next month's category carriedIn
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data SurplusPolicy
  = KeepInCategory     -- ^ Default envelope/sinking fund: available > 0 stays in category
  | SweepToRta         -- ^ Monthly cap reset: unspent available > 0 sweeps back into next month's RTA!
  | CapCarryAt Cents   -- ^ >= 0: carries up to `cap`, sweeping `(available - cap)+` back to RTA!
  deriving stock (Eq, Ord, Show)

data CategoryRolloverPolicy = CategoryRolloverPolicy
  { overspend :: OverspendPolicy
  , surplus   :: SurplusPolicy
  } deriving stock (Eq, Show)
```

### 3.2 Exact Transition Function (`rolloverCategoryMonthWith`)

Given $x = \text{available}(cm) \in \mathbb{Z}$ with Jordan decomposition $x = x^+ + x^-$ ($x^+ = x \vee 0 \ge 0$, $x^- = x \wedge 0 \le 0$):

$$\text{carry}^+(x^+) = \begin{cases} x^+ & \text{KeepInCategory} \\ 0 & \text{SweepToRta} \\ \min(\text{cap}, x^+) & \text{CapCarryAt}(\text{cap}) \end{cases}, \qquad \text{rta}^+(x^+) = x^+ - \text{carry}^+(x^+)$$

$$\text{carry}^-(x^-) = \begin{cases} 0 & \text{StrictRtaReset} \\ x^- & \text{CarryCategoryDebt} \end{cases}, \qquad \text{rta}^-(x^-) = x^- - \text{carry}^-(x^-)$$

$$\text{rollover}(P, x) = \bigl(\text{carry} = \text{carry}^+(x^+) + \text{carry}^-(x^-),\; \text{rtaAdjustment} = \text{rta}^+(x^+) + \text{rta}^-(x^-)\bigr)$$

**Conservation Theorem (QuickCheck Property `ALG-1`):**
For **any** `CategoryRolloverPolicy` $P$ (including mixed per-category overrides in the same month!):
$$\text{carry}(P, x) + \text{rtaAdjustment}(P, x) = x^+ + x^- = x = \text{available}(cm)$$
Therefore **Invariant 1 (`budgetBalancesAccounts`) holds unchanged across arbitrary multi-month histories!**

**Cash-Backing Safety Guard (`overdraftExposure`):**
When one or more categories use `CarryCategoryDebt` (e.g. *Reimbursable Work Expenses* or *Tikkie Split Bills* sitting at `-€120.00`), their negative `available` offsets positive `available` in other envelopes inside `sum(available)`. Add pure `carriedDebtTotal :: MonthlyBudget -> Cents` ($\sum_{cm} \min(0, \text{cm.carriedIn})$) and surface a subtle amber pill in `.rta-bar` (`"€120.00 pending reimbursement debt carried"`) so negative carry is transparent, never silent!

---

## 4. Step `SET-3` — Category Targets / Goals (`Domain.Goal`)

Orthogonal to Track E's bill-specific `RecurringRule`s, a `CategoryGoal` sets a funding rule on the envelope itself:

```haskell
data CategoryGoal
  = MonthlyFundingGoal PositiveCents              -- ^ Assign at least €X every month (e.g. Groceries €400/mo)
  | TargetBalanceGoal PositiveCents               -- ^ Top up until available >= €X (e.g. Emergency Buffer €2,000)
  | TargetByMonthGoal PositiveCents YearMonth     -- ^ Reach available >= €X by targetYm (sinking fund for Vacation)
  deriving stock (Eq, Show)
```

### Pure Underfunded Formula (`goalUnderfunded :: YearMonth -> CategoryMonth -> CategoryGoal -> Cents`)
Let $T = \text{posCents}(goal)$:
1. **`MonthlyFundingGoal T`:** $\text{underfunded} = \text{monus}(T,\; cm.\text{assigned})$.
2. **`TargetBalanceGoal T`:** $\text{underfunded} = \text{monus}(T,\; \text{available}(cm))$.
3. **`TargetByMonthGoal T targetYm`:**
   - Let $\Delta m = \max(0,\; \text{diffMonths}(\text{targetYm}, ym))$, so remaining months inclusive is $k = \Delta m + 1 \ge 1$.
   - Total remaining needed from this month onward (before this month's assignment, counting positive carry + net refunds/activity if positive, or simply from current pre-assignment base $B = cm.\text{carriedIn} + cm.\text{activity}$):
     $$\text{neededTotal} = \text{monus}(T,\; B), \qquad \text{monthlyTarget} = \left\lceil \frac{\text{neededTotal}}{k} \right\rceil$$
   - $\text{underfunded} = \text{monus}(\text{monthlyTarget},\; cm.\text{assigned})$.

**UI Integration on `/budget`:**
- Compact progress bar / pill (`"€150 / €400"` or `"On track ✓"`) + one-click **"Fund Underfunded (€X)"** button in `.rta-bar` composing cleanly with Track E's `computeFundingPlan` (`max goalTarget recurringAccrual`, join-semilattice `∨` so a category with both a recurring rule and a goal is never double-counted!).

---

## 5. Step `SET-4` — Credit-Card Payment Envelopes & Dutch *Spaarpotjes* Parity

### 5.1 Credit-Card Payment Envelope (`AccountType = CreditCard`)
- Creating a `CreditCard` account (e.g. *ICS Visa* or *Amex Flying Blue*) automatically creates ( inside the same `BEGIN IMMEDIATE` transaction) a dedicated system category in group `"Credit Card Payments"` linked via `accounts.payment_category_id`.
- `isOnBudget CreditCard == True` (spending on a credit card is real on-budget spending, and its negative balance reduces total on-budget net cash!).
- **Pure Auto-Reservation Law in `Domain.Budget`:**
  - When a `Categorized` outflow of $-s$ ($s > 0$) occurs on a `CreditCard` account against category $C$, `Domain.Budget` transfers the **cash-backed portion** $r = \min(s,\; \max(0, \text{available}_C^{\text{before}}))$ as an implicit zero-sum activity dipole $(-r \text{ on } C \text{ already spent},\; +r \text{ reserved into } C_{\text{cardPayment}})$ — or equivalently shifts $+r$ into `cardPaymentCategory.activity` while deducting $+r$ from backed pool so **Invariant 1 holds to the exact cent**!
  - Paying the monthly credit-card direct debit (`SEPA incasso` from *ABN AMRO Checking* → *ICS Visa*) is an ordinary `Transfer` between two on-budget accounts, paired with spending/settling the reserved payment envelope!

### 5.2 Dutch Savings Sub-Pots (*Spaarpotjes*) Parity Indicator
- In the Netherlands, users often keep an on-budget *Savings Account* (*Spaarrekening*) and a Budget Category Group `"Savings Goals"` (*Vakantie*, *Auto*, *Belasting*).
- Add pure `savingsGroupParity :: [Account] -> [Transaction] -> CategoryGroupId -> [Category] -> MonthlyBudget -> (Cents, Cents, Cents)` comparing `sum(Savings Accounts Balances)` vs `sum(Savings Category Group Available)` so `/budget` shows `"Savings accounts match Savings envelopes ✓"` (or highlights any `€X` mismatch to transfer!).

---

## 6. Acceptance Criteria

- [x] QuickCheck Property `ALG-1`: For arbitrary `MultiMonthWorld` and arbitrary per-category `(OverspendPolicy, SurplusPolicy)` combinations, `rolloverCarry <> rolloverRtaAdjustment == available` and `budgetBalancesAccounts` hold at every month.
- [x] QuickCheck Property `GOAL-1`: Applying `fundUnderfundedGoals` leaves `goalUnderfunded == zeroCents` for every active goal and is idempotent (`f . f == f`).
- [x] Switching theme, accent palette, density, and `nl-NL` number formatting on `/settings` updates all pages with zero CSP violations (`style-src 'self'`).

### 6.1 Concrete Pre-Committed Assertions, QuickCheck Lawfulness & Mutation Spot-Checks (`GEMINI.md` §6)

Claude must capture Red-Green proof (`stack test` failing *before* implementation) and run at least one temporary post-implementation mutation spot-check on every step (`CLAUDE.md`):

1. **Step `SET-1` — User Presentation & Locale Settings (`/settings`):**
   - *Pure Domain (`test/Domain/SettingsSpec.hs`, `Db.FieldSpec`, `Api.FormSpec`):*
     - `formatMoney LocaleNl (cents 123456)` renders `"1.234,56"` (and negative `-123456` → `"-1.234,56"`, `< 1000` `950` → `"9,50"`); `formatMoney LocaleEnUs (cents 123456)` renders `"1,234.56"`.
     - QuickCheck round-trip laws for every non-derived `TextEnum`/`FromField`/`ToField` and `FromHttpApiData`/`ToHttpApiData` codec (`ThemeMode`, `AccentPalette`, `UiDensity`, `NumberLocale`, `DefaultLanding`, plus invalid-value rejection).
   - *Persistence & HTTP / CSP (`test/Db/SettingsSpec.hs`, `test/Api/SettingsSpec.hs`, `test/Api/SecuritySpec.hs`):*
     - `GET /settings` loads defaults on cold start (`200`, `assertCspClean`, no `data-theme` attribute when `ThemeSystem` is active).
     - `POST /settings` with `theme=dark`, `accent=emerald`, `density=compact`, `locale=nl-NL`, `landing=/forecast` persists cleanly, subsequent `GET /budget` emits `<html ... data-theme="dark" data-accent="emerald" data-density="compact">` and Dutch-formatted euro numbers, and all pages pass `assertCspClean`.
     - Invalid enum/landing values (`theme=neon`, `landing=//evil.com`) reject cleanly (error banner, never `500`, DB unchanged); CSRF-less `POST /settings` returns `403`.
   - *Mutation spot-check:* Omit `data-theme="dark"` (or swap `.` and `,` in `formatMoney LocaleNl`), confirm `stack test` fails loudly, and revert cleanly.
2. **Step `SET-2` — Parametric Rollover Algebra (`test/Domain/BudgetSpec.hs`, `test/Api/BudgetSpec.hs`):**
   - QuickCheck `ALG-1` (`rolloverCarry <> rolloverRtaAdjustment == available`) across arbitrary `(OverspendPolicy, SurplusPolicy)` pairs including negative `CapCarryAt` clamping guard (`cap >= zeroCents`), plus concrete "Red Arrow Right" negative-carry vs `SweepToRta` vs `CapCarryAt` assertions, `carriedDebtTotal`, and mutation spot-check.
3. **Step `SET-3` — Category Goals (`test/Domain/GoalSpec.hs`, `test/Db/GoalSpec.hs`, `test/Api/BudgetSpec.hs`):**
   - Concrete `goalUnderfunded` positive/zero/already-funded assertions for `MonthlyFundingGoal`, `TargetBalanceGoal`, and `TargetByMonthGoal` (including past-due `targetYm < ym` safety `k = 1`), join-semilattice `max goalTarget recurringAccrual`, QuickCheck `GOAL-1`, and mutation spot-check.
4. **Step `SET-4` — Credit-Card Payment Envelopes & *Spaarpotjes* Parity (`test/Domain/BudgetSpec.hs`, `test/Db/AccountSpec.hs`, `test/Api/TransactionsSpec.hs`):**
   - Concrete `CreditCard` purchase auto-reservation (cash-backed vs unbacked overspent portion), Invariant 1 across `SEPA incasso` card payoff transfers, `savingsGroupParity` exact match vs mismatch banner, and mutation spot-check.

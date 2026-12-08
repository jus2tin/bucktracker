# Handoff: Track 6 Complete (`SET-1`–`SET-4`) — Settings, Parametric Rollover Algebra, Category Goals & Credit-Card Envelopes

- **Date:** 2026-12-08
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Phase Plan:** [`../phases/track-settings-and-budget-algebra-spec.md`](../phases/track-settings-and-budget-algebra-spec.md)
- **Adversarial Reviews:**
  - `SET-1`: `2be700e` + `724e02b` (`SET1-01`..`03` closed) → merged `e78164d`
  - `SET-2`: `3dbc311` (clean first pass) → merged `38deb4e`
  - `SET-3`: `7dc9c21` + `274e0b4` (`SET3-01` closed) → merged `6dea12d`
  - `SET-4`: `ca060c4` + `ff367e5` ([`2026-12-08-track-6-step4-adversarial-review.md`](../reviews/2026-12-08-track-6-step4-adversarial-review.md), `SET4-01`..`03` closed) → merged into `main`

## Summary of Completed Steps

- [x] **Step `SET-1` — User Presentation, Themes & Locale Settings:** Singleton `migrations/0009_user_settings.sql` + lockless-read `Db.Settings.getUserSettings`, pure `Domain.Settings` (`formatMoney` `nl-NL` / `en-US` + `SurplusPolicy`), `GET`/`POST /settings` (`Api.Settings` ignoring stale `surplusCap` and using full-page POST so `<html data-theme/accent/density>` applies immediately), strict-CSP `frontend/css/themes.css` (`1,079` tests).
- [x] **Step `SET-2` — Parametric Rollover Algebra & Per-Category Overrides:** `migrations/0010_category_rollover_policies.sql`, `CategoryRolloverPolicy`, Jordan-split `rolloverCategoryMonthWith` / `rolloverMonthsWith` (QuickCheck `ALG-1` conservation law across mixed overrides), `carriedDebtTotal` amber pill, and per-row `"Rollover"` popover (`1,100` tests).
- [x] **Step `SET-3` — Category Targets / Goals & *Fund Underfunded*:** `migrations/0011_category_goals.sql`, pure `Domain.Goal` (`MonthlyFundingGoal`, `TargetBalanceGoal`, `TargetByMonthGoal` with past-due `k = 1` clamp + join-semilattice `max goalNeed recurringNeed`), `Db.Goal`, `"Goal"` popover + `goalProgressPill` + one-click `"Fund Underfunded"` (`1,149` tests).
- [x] **Step `SET-4` — Credit-Card Payment Envelopes & Dutch *Spaarpotjes* Parity:** `migrations/0012_credit_card_accounts.sql`, `Db.Migrations.applyMigration` `REQUIRES-FOREIGN-KEYS-OFF` with `finally`-guaranteed `PRAGMA foreign_keys = ON` (`SET4-02`), atomic `"Credit Card Payments"` category provisioning in `Db.Account.insertAccount`, `buildCreditCardLedger`/`creditCardEnvelopeDelta` inside `rolloverMonthsWith` (single debit on spending categories, shared-category capacity threading, same-month refund netting, `TransferLeg` payoff settlement, and generalized conservation law — `SET4-01`), and active-entity `savingsGroupParity` + `savingsParityBanner` (`SET4-03`, `1,175` tests).

## Verification Performed

- `stack test --fast --ghc-options="-Werror"`: **1,175 examples, 0 failures** (`0` warnings) after `ff367e5`.
- `hlint src/ app/ test/`: **No hints**.
- `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"`: compiles clean.
- Empirical Red-Green & Mutation Spot-Checks executed on `SET1-01`..`03`, `SET3-01`, and `SET4-01`..`03` (dropping `negateCents` from `payoffs` failed both `Domain.BudgetSpec` multi-month rollover and `Api.TransactionsSpec` payoff settlement before reverting cleanly).

## Next Track Ready

- **Track 7 (`docs/phases/gdpr-portable-bundle-spec.md`):** Lossless `BucktrackerArchiveV1` JSON export/restore (`export-archive` / `import-archive`), formula-safe CSV exports, and `VACUUM` + `PRAGMA secure_delete = ON` GDPR hard erasure (`erase-ledger`).

# Handoff — Hardening Wave 5 `AUDIT-46` (Tier 2 Complete: View Poka-Yoke, `PostWriteNudge`, `GroupRole`, Full `NumberLocale` & Lighthouse A11y)

- **Date:** 2026-12-17
- **Branch:** `refactor/audit-46-view-poka-yoke-and-locale` (commits `8090dba`, `106e35e`, `8e80f64`, `f7ef7d1`, `89833bf`)
- **Spec:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-46`)
- **Adversarial Review:** [`docs/reviews/2026-12-17-audit-46-adversarial-review.md`](../reviews/2026-12-17-audit-46-adversarial-review.md) — **PASS** (`AUDIT-46-F1`/`F2`/`F3` resolved & mutation-verified in `89833bf`)
- **Verification Gate:** `stack test --fast --ghc-options="-Werror"` (`1,769` examples, `0` failures, up from `1,735`), `hlint src/ app/ test/` (`0` hints), `bucktracker-bench` builds and runs clean.

---

## Summary of Changes

1. **Pure `PostWriteNudge` & `TriageSummary` Payloads + Explicit `GroupRole` (`8090dba`, `89833bf`):**
   - Replaced pre-rendered `cta :: Html ()` and `triage :: Html ()` in `RegisterPayload`, `QuickAddPayload`, and `TransactionsPageView` with pure ADTs (`Api.View.Nudge.PostWriteNudge = NoNudge | PaydayNudge YearMonth Cents | OverspentNudge YearMonth [(Category, Cents)]`, unit-tested in `test/Api/View/NudgeSpec.hs`, and `TriageSummary`), leaving zero `Html ()` fields in data payloads (`AUDIT-46-F2`).
   - Added `migrations/0003_category_group_role.sql` (`is_savings_group INTEGER NOT NULL DEFAULT 0 CHECK (is_savings_group IN (0, 1))` with case-insensitive backfill for `'Savings Goals'`, verified in `Db.MigrationsSpec`) and `Domain.Category.GroupRole = StandardGroup | SavingsGoalsGroup` (`Db.Field` `ToField`/`FromField` verified in `Db.FieldSpec` per `AUDIT-46-F1`; backward-compatible `o .:? "isSavingsGroup"` in `Domain.Archive.Codec` verified in `Domain.ArchiveSpec`). Deleting `Api.Budget.savingsGoalsGroupName` lets users rename their savings group freely (e.g. `"Spaarpotjes"`) without disabling savings-vs-envelope parity (`DECISIONS.md` §18.3).
2. **View Poka-Yoke, `SettingsPageView` & Redacted `OneTimeSecret` (`106e35e`, `89833bf`):**
   - Bundled `Api.View.Settings.settingsContent`'s 8 arguments into `SettingsPageView` with `newtype OneTimeSecret = OneTimeSecret Text` whose `Show` returns `"<redacted>"` (verified in `Api.SettingsSpec`).
   - Replaced positional `Bool`/raw-header flags across `Api.View.*` with explicit sum types (`RenderTarget`, `StripPlacement`, `EntrySurface`, `AccountScope`, `ReturnTarget`), deduplicated `Api.Svg.ariaLabelledBy_` onto `Api.Html.ariaLabelledby_`, and removed `_ ->` wildcards on `CategoryGoal`/`SurplusPolicy` in `Api.View.{Budget,Settings}`.
3. **Full `UserSettings.numberLocale` Display Formatting (`8e80f64`, `89833bf`):**
   - Wired `NumberLocale` + `formatMoney` across all display-only Euro figures in `Api.View.{Common,Accounts,Transactions,Reports,Forecast,Recurring,Import,Nudge}` while keeping every editable `<input value_>` / `data-initial-value` / URL query parameter on ungrouped `centsToEuroText` (verified end-to-end under `nl-NL` on `/transactions` and `/reports`, and `/import/preview`).
4. **Assertion Hardening, Parity Nits & Lighthouse Accessibility `96 -> 100` (`f7ef7d1`, `89833bf`):**
   - Closed both real Lighthouse A11y findings (`docs/audits/2026-12-16-lighthouse-budget-baseline.md`): `lang_ "en"` on `<html>` (`Api.Html.pageShell`) and `aria-label="Search or open command palette"` on `#cmd-palette-btn`, verified in `Api.SecuritySpec`.
   - Added `data-token-status` / `data-webhook-status` attributes in `Api.View.Settings` (asserted in `Api.SecuritySpec`), made `Api.ForecastSpec.chartPoints` attribute-order-independent, tightened all cases of `ArchiveSpec.archiveHolesSpec` to exact `ArchiveError` constructors, added all 5 remaining `CorruptDatabaseRow` table assertions (`user_settings`, `accounts`, `webhooks`, `api_tokens`, `category_goals`), replaced the last hand-rolled `policyFor` in `Domain.Export` with `Domain.Budget.rolloverPolicyIn`, updated stale `CategoryMonth.carriedIn` / `Rollover` Haddocks, and rejected negative `extraMonthlySavingsCents` in `Api.Mcp.buildAdHocScenario`.

---

## Documentation & Next Steps

- Synced `ARCHITECTURE.md`, `CHANGELOG.md`, `docs/ROADMAP.md`, and `docs/onboarding/README.md`.
- **Hardening Wave 5 Tier 2 (`AUDIT-44`–`AUDIT-46`) is now complete!**
- **Next Up (Tier 3):** **`AUDIT-47`** (PR 7 — Complete `ReadTx` / `WriteTx` Capability Tokens Across All `Db.*`, `D-2A` Finalization) on `refactor/audit-47-readtx-writetx-capability-lockdown`.

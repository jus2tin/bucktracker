# Adversarial Review — `AUDIT-46` (View Poka-Yoke, `PostWriteNudge`, `GroupRole`, `NumberLocale` & Lighthouse A11y)

- **Reviewed Commits:** `8090dba`, `106e35e`, `8e80f64`, `f7ef7d1` + follow-up `89833bf` on `refactor/audit-46-view-poka-yoke-and-locale`
- **Spec Reference:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-46`)
- **Date:** 2026-12-17
- **Auditor:** Carbon (Architect)
- **Verdict:** **PASS** (`AUDIT-46-F1`, `AUDIT-46-F2`, and `AUDIT-46-F3` resolved and mutation-verified in `89833bf`; `1,769` passing tests, `-Werror`, `0` HLint hints)

---

## Executive Summary

The four commits on `refactor/audit-46-view-poka-yoke-and-locale` are remarkably clean and well-structured:
- `migrations/0003_category_group_role.sql` + `Domain.Category.GroupRole` + `Db.Category` + backward-compatible `Domain.Archive.Codec` cleanly replace magic `"Savings Goals"` matching (`DECISIONS.md` §18.3).
- `SettingsPageView` + redacted `OneTimeSecret`, sum-typed view flags (`RenderTarget`, `StripPlacement`, `EntrySurface`, `AccountScope`, `ReturnTarget`), `Api.Svg.ariaLabelledBy_` deduplication, and wildcard removal on `CategoryGoal`/`SurplusPolicy` all landed cleanly.
- `git grep centsToEuroText src/Api/View/` confirms **100%** of display-only Euro figures now use `formatMoney locale` while **100%** of editable `<input value_>` / `data-initial-value` / URL query parameters remain ungrouped `centsToEuroText`.
- Lighthouse A11y fixes (`lang_ "en"`, `#cmd-palette-btn` `aria-label="Search or open command palette"`), `data-token-status`/`data-webhook-status`, attribute-order-independent `ForecastSpec.chartPoints`, all 5 `CorruptDatabaseRow` table assertions (`user_settings`, `accounts`, `webhooks`, `api_tokens`, `category_goals`), `Domain.Export.rolloverPolicyIn`, updated `Domain.Budget` Haddocks, and `Api.Mcp.buildAdHocScenario` negative-savings rejection all landed cleanly (`1,760` passing tests, `0` HLint hints).

However, adversarial review identified **3 focused blocking gaps** before merge:

---

## Blocking Findings

### `AUDIT-46-F1` (High — Resolved in `89833bf`, `GEMINI.md` §6 Law Gate): Missing `ToField` / `FromField` QuickCheck Round-Trip & Rejection Tests for Non-Derived `GroupRole` Instance

- **Locations:**
  - `src/Db/Field.hs:128-138` (`instance ToField GroupRole`, `instance FromField GroupRole`)
  - `test/Db/FieldSpec.hs` (untouched)
- **Failure Mechanics:** Commit `8090dba` introduced a hand-written (non-derived) `ToField`/`FromField` bijection (`StandardGroup <-> 0`, `SavingsGoalsGroup <-> 1`, rejecting any other `Int64`) without adding a round-trip or invalid-value rejection test in `test/Db/FieldSpec.hs`. Under `GEMINI.md` §6 (*QuickCheck Lawfulness on Non-Derived Type Class Instances*), any PR adding a non-derived lawful codec instance without round-trip tests must be rejected until covered.
- **Required Fix:** Add `ToField`/`FromField` round-trip tests for `GroupRole` (`StandardGroup`, `SavingsGoalsGroup`) and rejection tests for invalid stored values (`2`, `-1`, `"bogus"`) in `test/Db/FieldSpec.hs`.
- **Acceptance Criteria:**
  - [x] `test/Db/FieldSpec.hs` verifies `GroupRole` SQLite round-trip (`0`/`1`) and rejects invalid integers/text (`2`, `-1`, `"bogus"`) in `89833bf`.

---

### `AUDIT-46-F2` (Medium — Resolved in `89833bf`): `RegisterPayload` and `TransactionsPageView` Still Carry Pre-Rendered `triage :: Html ()`

- **Locations:**
  - `src/Api/Transactions.hs:224` (`RegisterPayload.triage :: Html ()`)
  - `src/Api/View/Transactions.hs:137` (`TransactionsPageView.triage :: Html ()`)
- **Failure Mechanics:** Commit `8090dba` replaced the nudge half of `cta :: Html ()` with pure `PostWriteNudge`, but left the triage half as a pre-rendered `triage :: Html ()` blob inside `RegisterPayload` and `TransactionsPageView`.
- **Required Fix:** Replace `triage :: Html ()` with a pure `data TriageSummary = TriageSummary { unclearedCount :: Int, overspentCount :: Int, readyToAssign :: Cents } deriving stock (Eq, Show)` and render `triageBar view.locale ... view.ym` inside `Api.View.Transactions.transactionsContent` so `RegisterPayload`, `QuickAddPayload`, and `TransactionsPageView` contain **zero** `Html ()` fields.
- **Acceptance Criteria:**
  - [x] Replaced `triage :: Html ()` with pure `TriageSummary` (`unclearedCount`, `overspentCount`, `readyToAssign`) rendered by `triageBar` inside `transactionsContent`; zero `Html ()` record fields remain (`89833bf`).

---

### `AUDIT-46-F3` (Medium — Resolved in `89833bf`): Missing Spec-First Concrete Assertions (`OneTimeSecret` Redaction, End-to-End `nl-NL` `/transactions` & `/reports`, and Remaining `isLeft` Checks in `archiveHolesSpec`)

- **Locations:**
  - `test/Api/SettingsSpec.hs` (untouched)
  - `test/Api/TransactionsSpec.hs` / `test/Api/ReportsSpec.hs` (untouched)
  - `test/Domain/ArchiveSpec.hs:408-485` (`archiveHolesSpec`)
- **Gaps vs. `AUDIT-46` Spec-First Concrete Assertions:**
  1. **`OneTimeSecret` redaction (`test/Api/SettingsSpec.hs`):** No test verifies `show (OneTimeSecret "bt_pat_secret") == "<redacted>"` (and never exposes `"bt_pat_secret"`).
  2. **End-to-end `nl-NL` locale test (`test/Api/SettingsSpec.hs` or `test/Api/TransactionsSpec.hs`):** Switching `/settings` `locale` to `nl-NL` is not yet tested on `GET /transactions` or `GET /reports` (asserting `#accounts-strip` and display cells show `1.234,56` while editable `<input>` values remain machine-parseable `1234.56`).
  3. **Broad `isLeft` checks in `archiveHolesSpec` (`test/Domain/ArchiveSpec.hs:408-485`):** Case (5b) was tightened to `isNonPositiveId`, but the other 8 cases (`(1)`–`(4)`, `(5a)`, `(6a)`, `(6b)`, `(7)`, `(8)`) still assert bare `shouldSatisfy isLeft` instead of their specific `ArchiveError` constructors.
  4. **Migration `0003` backfill test (`test/Db/MigrationsSpec.hs` or `test/Db/CategorySpec.hs`):** Add a concise test verifying `0003_category_group_role.sql` backfills an existing `'savings goals'` row to `is_savings_group = 1` while leaving `'Everyday'` at `0`.
- **Acceptance Criteria:**
  - [x] `show (OneTimeSecret "bt_pat_secret") == "<redacted>"` tested in `test/Api/SettingsSpec.hs` (`89833bf`).
  - [x] End-to-end `nl-NL` formatting tested on `GET /transactions` (`#accounts-strip` + table cell `1.234,56`, edit `<input>` `1234.56`) and `GET /reports` (`kpi-value">1.234,56<`, `89833bf`).
  - [x] Every test case in `archiveHolesSpec` asserts its specific `ArchiveError` constructor (zero remaining `shouldSatisfy isLeft`, `89833bf`).
  - [x] `migrations/0003_category_group_role.sql` case-insensitive backfill verified against a genuine pre-`0003` schema in `test/Db/MigrationsSpec.hs` (`89833bf`).
  - [x] `stack test --fast --ghc-options="-Werror"` (`1,769` examples, `0` failures) and `hlint src/ app/ test/` (`0` hints) pass clean.

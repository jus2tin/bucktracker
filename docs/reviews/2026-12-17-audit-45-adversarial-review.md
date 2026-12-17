# Adversarial Review — `AUDIT-45` (`Db.Error.CorruptDatabaseRow` & Total HTTP Error-Status Mapping)

- **Reviewed Commits:** `c0c4596` + follow-up `7c6999e` on `refactor/audit-45-db-corruption-and-http-errors`
- **Spec Reference:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-45`)
- **Date:** 2026-12-17
- **Auditor:** Carbon (Architect)
- **Verdict:** **PASS** (`AUDIT-45-F1`, `AUDIT-45-F2`, and core `AUDIT-45-F3` resolved and verified in `7c6999e`; `1,735` passing tests, `-Werror`, `0` HLint hints; 4 remaining minor `CorruptDatabaseRow` table specs folded into `AUDIT-46` item 4)

---

## Executive Summary

The structural direction in `c0c4596` is solid: `Db.Error.CorruptDatabaseRow` replaces all private corrupt-row exceptions and silent CSV/settings/goal fallbacks, all 3 remaining `Db.*` `-Wno-orphans` pragmas are gone (`RawAccountRow`/`RawCategoryGroupRow`/`RawCategoryRow`/`RawAssignmentRow`), `Db.Sql.requireActiveCategory` and `Db.Assignment` now distinguish `UnknownCategoryId` vs `ArchivedCategory` in a single `SELECT`, `Domain.Algebra.mkPositiveCents :: Cents -> Maybe PositiveCents` cleanly breaks the `Domain.Algebra ↔ Domain.Error` cycle, `Api.Error.domainErrorStatus` is total with zero wildcards, `Api.Categories` joins `PageResponse`/`UVerb` `200`/`422` with `#accounts-strip`, `Api.Forecast`/`Api.Import`/`Api.Export` return honest `422`/`400`/`503` statuses, and `Db.Webhook.toggleWebhookEnabled` is one atomic `UPDATE`.

However, adversarial audit caught **two real production bugs** and **a major Spec-First test gap** (only `+1` net test added across 57 files, leaving nearly all of `AUDIT-45`'s concrete acceptance assertions untested):

---

## Blocking Findings

### `AUDIT-45-F1` (High — Resolved in `7c6999e`): `Api.Settings.updateSettingsHandler` Still Returns `200` on Validation Failure & `createWebhookHandler` Checks Out Two Pool Connections

- **Locations:**
  - `src/Api/Settings.hs:155-158, 333-336` (`updateSettingsHandler`, `renderOutcome`)
  - `src/Api/Settings.hs:292-302` (`createWebhookHandler`)
- **Failure Mechanics:**
  1. `updateSettingsHandler` (`POST /settings`) still calls `runConnMutation (renderOutcome hx)` where `renderOutcome hx (Left err) = renderFragment hx ...`, returning **HTTP `200 OK`** on invalid `theme`/`accent`/`density`/`locale`/`surplusPolicy` or negative `surplusCap` — violating `AUDIT-45` §2 (*"Upgrade `Api.Forecast` and `Api.Settings` ... to return `422` on validation failures"*). Notice `test/Api/SettingsSpec.hs:84` only asserted `shouldNotBe status500`, hiding the `200`.
  2. `createWebhookHandler` invokes `withConnEnv` **twice** in one HTTP request (first for `Webhook.insertWebhook`, then a second time for `renderFragment`), violating Bucktracker's single-pool-checkout-per-request invariant (`ARCHITECTURE.md` / `Track B §1.4`).
- **Required Fix:**
  1. Make `updateSettingsHandler` return HTTP **`422`** via `htmlStatus 422` when `parseUpdateSettingsForm` or `Db.updateUserSettings` fails (running inside a single `withConnEnv`, matching `Api.Forecast`'s `Either (Int, Html ()) (Html ())` pattern).
  2. Refactor `createWebhookHandler` (and `createTokenHandler` / `eraseLedgerHandler` where helpful) so every branch runs inside **one** `withConnEnv` checkout per HTTP request.
- **Acceptance Criteria:**
  - [x] Invalid `POST /settings` (unknown theme, open-redirect landing, negative `surplusCap`) returns HTTP **`422`** with the error banner and leaves persisted settings unchanged (Red-Green verified in `7c6999e`).
  - [x] `createWebhookHandler` runs both `Webhook.insertWebhook` and `renderFragment` inside **one** `withConnEnv` checkout per request (`7c6999e`).

---

### `AUDIT-45-F2` (High — Resolved in `7c6999e`): `Db.Category.resolveSurplusOverride` Still Silently Ignores Corrupt `(NULL, non-NULL)` `surplus_cap_cents`

- **Location:** `src/Db/Category.hs:129-137` (`resolveSurplusOverride`)
- **Failure Mechanics:**
  ```haskell
  resolveSurplusOverride :: CategoryId -> Maybe Text -> Maybe Int64 -> IO (Maybe SurplusPolicy)
  resolveSurplusOverride _ Nothing _ = pure Nothing
  resolveSurplusOverride cid (Just tag) mCapRaw = ...
  ```
  When a corrupt row in `categories` has `surplus_policy = NULL` and `surplus_cap_cents = -1` (or `500`), `_ Nothing _` silently discards the corrupt cap and returns `pure Nothing` instead of throwing `CorruptDatabaseRow`. This violates `migrations/0001_initial.sql`'s coupled `CHECK` (`surplus_policy IS NULL AND surplus_cap_cents IS NULL`) and `AUDIT-45`'s spec assertion (`categories.surplus_override_cap = -1` throws `CorruptDatabaseRow`).
- **Required Fix:**
  ```haskell
  resolveSurplusOverride _ Nothing Nothing = pure Nothing
  resolveSurplusOverride cid Nothing (Just _) =
    throwIO (CorruptDatabaseRow "categories" (Just (idKeyInt64 cid)) "surplus_policy/surplus_cap_cents")
  resolveSurplusOverride cid (Just tag) mCapRaw = ...
  ```
- **Acceptance Criteria:**
  - [x] Both `(surplus_policy = NULL, surplus_cap_cents = -1)` and `(surplus_policy = 'cap_carry_at', surplus_cap_cents = -1)` throw `CorruptDatabaseRow { table = "categories" }` (Red-Green verified in `test/Db/CategorySpec.hs`, `7c6999e`).

---

### `AUDIT-45-F3` (High — Resolved in `7c6999e`): Missing Spec-First Concrete Assertions & Red-Green Proof Across `Db.*` and `Api.*` (`GEMINI.md` §6)

Resolved in `7c6999e` (`1,718 → 1,735` tests): added `CorruptDatabaseRow` exact `err.table` assertions for `categories` (×2), `forecast_rule_overrides`, and `transactions`; `Db.Field.monthField` `"invalid year"` vs `"invalid month"` regression tests; `/api/v1/transactions` `404` (unknown account) and `409` (archived account & archived category) assertions; `Api.CategoriesSpec` `#accounts-strip`, `Accept: application/json`, and `422` (×3) assertions; `Api.SettingsSpec` `422` (×7 across `/settings`, `/settings/tokens`, `/settings/webhooks`) plus `HX-Request` fragment & atomic toggle assertions; and `ReconcileBalanceMismatch Cents Cents` restoring the original `", not <stmt>"` copy. *(Four remaining minor corrupt-row table unit assertions — `user_settings`, `accounts`, `webhooks`/`api_tokens`, and tightening `GoalSpec` from `SomeException` to `CorruptDatabaseRow` — are queued in `AUDIT-46` item 4; all four assemblers were verified clean by code inspection.)*

Commit `c0c4596` added only `+1` net test (`1,717 → 1,718`) and left almost every concrete acceptance criterion in `AUDIT-45` untested (which is how `AUDIT-45-F1` and `AUDIT-45-F2` went undetected):

- **Missing Tests to Add (with Red-Green verification for F1/F2 and mutation spot-checks for the new assertions):**
  1. **`CorruptDatabaseRow` across tables (asserting exact `err.table`, not bare `Left _` / `SomeException`):**
     - `test/Db/CategorySpec.hs`: corrupt `categories` (`surplus_policy = NULL, surplus_cap_cents = -1` AND `surplus_policy = 'cap_carry_at', surplus_cap_cents = -1`) → `CorruptDatabaseRow` with `table == "categories"`.
     - `test/Db/SettingsSpec.hs`: corrupt `user_settings` (`default_surplus_policy = 'cap_carry_at', default_surplus_cap_cents = NULL`) → `CorruptDatabaseRow` with `table == "user_settings"`.
     - `test/Db/GoalSpec.hs`: corrupt `category_goals` row → `CorruptDatabaseRow` with `table == "category_goals"` (upgrading from `SomeException`).
     - `test/Db/AccountSpec.hs`: corrupt `accounts` row (`type = 'credit_card', payment_category_id = NULL` or `type = 'checking', payment_category_id = 1`) → `CorruptDatabaseRow` with `table == "accounts"`.
     - `test/Db/WebhookSpec.hs` (and `api_tokens` test in `Db.WebhookSpec` or `Api.SecuritySpec`): corrupt `webhooks.event_types` (`"budget.overspent,bogus"`) → `CorruptDatabaseRow` with `table == "webhooks"`; corrupt `api_tokens.scopes` (`"read:ledger,bogus"`) → `CorruptDatabaseRow` with `table == "api_tokens"`.
     - `test/Db/ForecastSpec.hs` & `test/Db/TransactionSpec.hs`: tighten `isLeftCorrupt` checks to also assert `err.table == "forecast_rule_overrides"` / `err.table == "transactions"`.
     - `test/Db/FieldSpec.hs`: assert `monthField` reports `"invalid year"` (not `"invalid month"`) on an out-of-range year.
  2. **`/api/v1` `404` & `409` HTTP status tests (`test/Api/V1Spec.hs`):**
     - `POST /api/v1/transactions` targeting an unknown `accountId` (e.g., `999999`) returns HTTP **`404`** (and writes `0` rows).
     - `POST /api/v1/transactions` targeting an **archived** account or archived category (state conflict) returns HTTP **`409`** (and writes `0` rows).
     - *(Note: keeping `jsonError`'s `{"error": "<domainErrorText>"}` envelope is approved as backward-compatible with existing `/api/v1` callers; assert the status code + non-empty `"error"` text.)*
  3. **HTML page `422`, `#accounts-strip` & `HX-Request` tests (`test/Api/CategoriesSpec.hs` & `test/Api/SettingsSpec.hs`):**
     - `test/Api/CategoriesSpec.hs`: assert `GET /categories` renders `#accounts-strip`, invalid `POST /category-groups` / `POST /categories` / `POST /category-groups/:id/archive` return HTTP **`422`** with error banners, and `GET /categories` with `Accept: application/json` returns valid JSON (`groups` & `categories`).
     - `test/Api/SettingsSpec.hs`: assert invalid `POST /settings` (negative `surplusCap`), invalid `POST /settings/tokens` (bad name & empty scopes), and invalid `POST /settings/webhooks` (non-HTTPS URL / empty events) all return HTTP **`422`**; assert `POST /settings/tokens` and `POST /settings/webhooks/:id/toggle` with `HX-Request: true` return a fragment (no `<!doctype html>`) and actually flip `is_enabled` in SQLite.

---

## Non-Blocking Cleanup Notes (Optional Polish in Same Follow-Up)

1. **`ReconcileBalanceMismatch` copy (`src/Domain/Error.hs:311`, `src/Api/Error.hs:303-305`, `src/Db/Transaction/Edit.hs:136`):** Carrying both `cleared` and `statement` (`ReconcileBalanceMismatch Cents Cents`) preserves the original `", not " <> centsToEuroText stmt` phrasing in `domainErrorText` instead of dropping the user's entered statement balance.
2. **Double `ReadTx` snapshot in `Api.Categories.renderFragment` (`src/Api/Categories.hs:254-255`):** Acceptable for `AUDIT-45`; already scheduled to collapse into one `withReadTx` in `AUDIT-47`.

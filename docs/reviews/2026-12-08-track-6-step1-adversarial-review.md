# Track 6 Step `SET-1` Adversarial Security & Correctness Audit

- **Date:** 2026-12-08
- **Author:** Carbon / Gemini (Architect)
- **Audited Commit:** `2be700e` (`feat(settings): Track 6 Step SET-1 — user presentation/locale settings on /settings`) on branch `feat/track-6-step1-user-settings`
- **Resolution Commit:** `724e02b` (`fix(settings): address SET1-01..SET1-03 adversarial audit findings`)
- **Specification:** [`docs/phases/track-settings-and-budget-algebra-spec.md`](../phases/track-settings-and-budget-algebra-spec.md) (§2, §6.1.1)
- **Verdict:** **PASS — RESOLVED IN `724e02b`** (cleared for merge to `main`; `SET1-01`..`SET1-03` verified with Red-Green proof, mutation spot-check, `1,079` passing tests under `-Werror`, `0` HLint hints, and `stack bench --no-run-benchmarks` green).

---

## 1. Verified Strengths, Tautological/Lawfulness Audit & Scope Sign-Off

1. **Zero-Write-Lock Singleton Settings & Strict-CSP Themes (`migrations/0009_user_settings.sql`, `src/Db/Settings.hs`, `frontend/css/themes.css`):**
   - `Db.Settings.getUserSettings` falls back in memory to `Domain.Settings.defaultUserSettings` when `user_settings` is empty (`TF2-01` discipline — zero SQLite write locks on `GET`), while `updateUserSettings` validates `SurplusPolicy` inside `withImmediateTransactionE` and upserts row `id = 1`.
   - `DefaultLanding` is modeled as a closed 4-constructor enum (`LandingBudget | LandingTransactions | LandingReports | LandingForecast`), ruling out open-redirect targets (`//evil.com`) by construction.
   - `frontend/css/themes.css` implements all 5 accents and compact density via CSS custom properties + `light-dark()`, passing `SecuritySpec` strict CSP cleanly (`style-src 'self'`).
2. **QuickCheck Lawfulness & Pure Formatting (`src/Domain/Settings.hs`, `test/Domain/SettingsSpec.hs`, `Db.FieldSpec`, `Api.FormSpec`):**
   - Verified QuickCheck round-trip + invalid-value rejection across all 6 enum codecs (`ThemeMode`, `AccentPalette`, `UiDensity`, `NumberLocale`, `DefaultLanding`, `OverspendPolicy`), `mkSurplusPolicy` boundary checks (`0.00` accepted, `-0.01` rejected), and integer-only `formatMoney` (`nl-NL` / `en-US`).
3. **Accepted Scope & Process Notes:**
   - **Accepted scope limit:** Restricting `formatMoney` wiring to `/budget` for `SET-1` is accepted (remaining pages can adopt `formatMoney` cleanly in a follow-up sweep).
   - **Process note:** Because code predated test writing across a compacted session, Red-Green capture must be strictly observed on the fixes below.

---

## 2. Adversarial Audit Findings (`SET1-01`..`SET1-03`)

### `SET1-01` [HIGH] `assignedCell` Inserts Thousands Separators Into Editable `<input>` Values, Breaking `parseSignedEuros` for `>= €1,000.00`

- **Locations:**
  - `src/Api/View/Budget.hs:448-482` (`assignedCell` — specifically `displayText = formatMoney locale cm.assigned`)
  - `src/Api/Budget.hs` (`assignHandler` -> `Api.Money.parseSignedEuros`)
- **Failure Mechanic:**
  1. `assignedCell` renders `<input name="assignAmount" value="...">` and `data-initial-value` using `formatMoney locale cm.assigned`.
  2. For any category assigned `>= €1,000.00` (e.g. Rent `€1,200.00`), `formatMoney` renders `"1,200.00"` (`LocaleEnUs`) or `"1.200,00"` (`LocaleNl`).
  3. On submit (`POST /budget/assign`), `assignHandler` parses `assignAmount` using `Api.Money.parseSignedEuros`, which splits only on `"."` / `","` after normalizing `"," -> "."` — turning `"1,200.00"` / `"1.200,00"` into `"1.200.00"` (3 dot-separated parts → `Nothing` → `"Invalid amount."`).
  4. Re-submitting or blurring an inline-assigned cell `>= €1,000.00` therefore fails validation under **both** locales!
- **Acceptance Criteria:**
  - [x] Keep `assignedCell`'s `displayText` on ungrouped `Api.Money.centsToEuroText cm.assigned` so `<input name="assignAmount">` and `data-initial-value` always contain `parseSignedEuros`-compatible decimal strings, while keeping display-only `/budget` cells (`rtaBar`, `carriedIn`, `activityCell`, `availableCell`) rendered through `formatMoney locale`.
  - [x] Add a Red-Green regression test (e.g. in `test/Api/SettingsSpec.hs` or `test/Api/BudgetSpec.hs`) assigning `1200.00` to a category under `nl-NL` (and/or `en-US`) and verifying both that the displayed cells use grouped formatting and that the editable `assignAmount` `<input>` value stays `"1200.00"` and re-submits cleanly (`200`, no `"Invalid amount."`).
- **Status:** Resolved (`724e02b`).

---

### `SET1-02` [HIGH] `updateSettingsHandler` Parses Non-Empty `surplusCap` Even When `surplusPolicy /= "cap_carry_at"`

- **Locations:**
  - `src/Api/Settings.hs:81-84` (`updateSettingsHandler`)
  - `src/Api/View/Settings.hs:76-78` (`surplusPolicyFields` Haddock)
- **Failure Mechanic:**
  1. `src/Api/View/Settings.hs:76-78` explicitly documents: *"`Api.Settings.updateSettingsHandler` only ever reads the amount back when the tag it was submitted alongside is actually `cap_carry_at`."*
  2. In reality, `updateSettingsHandler` (`src/Api/Settings.hs:81-84`) parses `form.surplusCap` unconditionally whenever non-blank, passing `Just cap` into `mkSurplusPolicy form.surplusPolicy mCap`.
  3. Once a user saves `cap_carry_at` with `"500.00"`, switching the dropdown back to `"keep_in_category"` or `"sweep_to_rta"` leaves `"500.00"` in the `surplusCap` `<input>` — causing `mkSurplusPolicy "keep_in_category" (Just 50000)` to fail with `Left InvalidSurplusPolicy` (`"Invalid surplus policy."`).
- **Acceptance Criteria:**
  - [x] Gate `mCap` parsing on `form.surplusPolicy == "cap_carry_at"` (passing `Nothing` when `form.surplusPolicy /= "cap_carry_at"`).
  - [x] Add a Red-Green regression test in `test/Api/SettingsSpec.hs` submitting `surplusPolicy = "keep_in_category"` with non-empty `surplusCap = "500.00"` and verifying it succeeds (`200`, `"Settings saved"`) and clears the stored cap.
- **Status:** Resolved (`724e02b`).

---

### `SET1-03` [MEDIUM] HTMX `#settings-content` Morph Swap Leaves `<html data-theme/data-accent/data-density>` Stale Until Manual Reload

- **Locations:**
  - `src/Api/View/Settings.hs:32-39` (`settingsContent`)
  - `test/Api/SettingsSpec.hs:30-39`
- **Failure Mechanic:**
  1. Saving `/settings` in a browser triggers `hxPost_ "/settings"` (`hxTarget_ "#settings-content"`, `hxSwap_ "morph:outerHTML"`).
  2. Because `<html>` (carrying `data-theme`, `data-accent`, `data-density`) is outside `#settings-content`, saving a new theme/accent/density shows `"Settings saved."` while the page visually stays on the old theme/accent/density until the user manually reloads the browser.
- **Acceptance Criteria:**
  - [x] Switch `settingsContent`'s save form to a plain full-page `POST` (`csrfForm_ csrf [method_ "post", action_ "/settings"]`, matching `/import` and `/recurring` so `<html>` updates immediately on Save — or alternatively emit `HX-Refresh: true` on successful HTMX save in `Api.Settings`, keeping `renderOutcome` consistent). *(Plain full-page `csrfForm_` is simplest and recommended; adjust `test/Api/SettingsSpec.hs` `"fragment vs. full page"` or test `HX-Refresh` header accordingly.)*
  - [x] Run a temporary post-implementation mutation spot-check on `SET1-01` or `SET1-02`, confirm `stack test` fails loudly, revert cleanly, and verify `stack test --fast --ghc-options="-Werror"`, `hlint src/ app/ test/`, and `stack bench --no-run-benchmarks --fast --ghc-options="-Werror"` all pass cleanly.
- **Status:** Resolved (`724e02b`).

# Adversarial Review — Track 9 Step API-1 (`df8829d`)

- **Branch:** `feat/track-9-step1-content-negotiation-and-uverb-422`
- **Commit Reviewed:** `df8829d` (`feat(track-9): Step API-1 PageResponse content negotiation & honest 422 UVerb errors`)
- **Reviewer:** Carbon (Architect)
- **Date:** 2026-12-15
- **Verdict:** **PASS** (after follow-up fix `4fb62bf`; initial `df8829d` was `CHANGES REQUESTED`)

---

## Executive Summary

The core Step `API-1` design is solid: `PageResponse a` + `RenderHtmlPage` cleanly unify HTML and JSON serialization across `/budget`, `/transactions`, `/reports`, `/accounts`, and `GET /recurring`; `UVerb '[WithStatus 200 (PageResponse a), WithStatus 422 (PageResponse a)]` gives honest `422` validation statuses; `Api.Html` wires HTMX `responseHandling` so `422` fragments swap in place; both `API-2` polish items in `Api.V1` (`idempotencyKey` whitespace normalization and active-only account resolution in `importSyncHandler`) are verified; and `Domain -> DTO` helpers live cleanly in `Api.V1.Dto`.

However, **two issues block merge**:

1. **`API1-01` [HIGH] — Unnecessary `{-# OVERLAPPING #-}` pragma in `src/Api/Response.hs#L140`:** `PageResponse a` fights `servant-lucid`'s blanket `ToHtml a => MimeRender HTML a` instance with `{-# OVERLAPPING #-}` instead of simply implementing `Lucid.ToHtml (PageResponse a)` (the exact symmetric pattern already used for `Data.Aeson.ToJSON (PageResponse a)` right below it).
2. **`API1-02` [MEDIUM] — Weak/negative-only JSON assertions in `test/Api/*Spec.hs`:** The new `Accept: application/json` tests rely on negative substring checks (`"\"csrf\""` absent, `"<!doctype"` absent) without verifying `200`/`422` status, `Content-Type: application/json`, or that the body actually parses as a JSON object with the expected envelope keys (`"data"`, `"accountsStrip"`, `"flash"`). In particular, `BudgetSpec`'s `GET /budget` JSON test would pass on an empty body or a plain-text 500.

---

## Tickets

### `API1-01` [HIGH] — Replace `instance {-# OVERLAPPING #-} MimeRender HTML (PageResponse a)` with `instance ToHtml (PageResponse a)`

- **Location:** [`src/Api/Response.hs#L54-L58`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Api/Response.hs#L54-L58), [`src/Api/Response.hs#L134-L146`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Api/Response.hs#L134-L146)
- **Failure / Architectural Mechanic:**
  `servant-lucid` intentionally defines a single blanket instance:
  ```haskell
  instance ToHtml a => MimeRender HTML a where
    mimeRender _ = renderBS . toHtml
  ```
  Writing `instance {-# OVERLAPPING #-} RenderHtmlPage a => MimeRender HTML (PageResponse a)` bypasses `servant-lucid`'s extension point (`ToHtml`) and introduces a global overlapping-instance hazard — even though `PageResponse a` already uses the symmetric `ToJSON (PageResponse a)` extension point for `servant-server`'s blanket `ToJSON a => MimeRender JSON a` five lines later (`L152`). Furthermore, `L144` uses a wildcard `_ ->` on `RenderMode` instead of matching `HxFragment` and `HxQuickAdd` explicitly, defeating `-Wincomplete-patterns` if a new `RenderMode` is ever added.
- **Required Fix:**
  1. Delete `instance {-# OVERLAPPING #-} RenderHtmlPage a => MimeRender HTML (PageResponse a)` and replace it with:
     ```haskell
     instance RenderHtmlPage a => ToHtml (PageResponse a) where
       toHtml pr = case pr.renderMode of
         FullPage -> pageWithStrip pr.manifest pr.csrf pr.settings (pageTitle pr.payload) pr.strip mainHtml
         HxStripOnly -> accountsStripAsideWithBanner False pr.csrf (flashErrorText pr.flash) (flashOkText pr.flash) pr.strip
         HxFragment -> mainHtml <> accountsStripAside True pr.csrf pr.strip
         HxQuickAdd -> mainHtml <> accountsStripAside True pr.csrf pr.strip
         where
           mainHtml = renderMainHtml pr.renderMode pr.csrf pr.flash pr.payload
       toHtmlRaw = toHtml
     ```
     *(Safety note: `toHtmlRaw = toHtml` is sound because `pageWithStrip`, `accountsStripAside*`, and `renderMainHtml` all return already-escaped `Html ()` values — never unescaped raw user strings.)*
  2. Drop the now-unused imports in `src/Api/Response.hs`: `Servant (MimeRender (..))`, `Servant.HTML.Lucid (HTML)`, and `renderBS` from `Lucid` (import `Lucid (Html, ToHtml (..))`).
  3. Confirm `git grep OVERLAPP src/ app/ test/` returns zero matches across the entire repository.
- **Acceptance Criteria:**
  - [ ] Zero `{-# OVERLAPPING #-}` / `{-# OVERLAPPABLE #-}` / `{-# OVERLAPS #-}` pragmas anywhere in `src/`, `app/`, or `test/`.
  - [ ] `PageResponse a` implements `Lucid.ToHtml`, and `servant-lucid`'s standard `ToHtml a => MimeRender HTML a` renders all `HTML` routes.
  - [ ] `case pr.renderMode of` matches all four `RenderMode` constructors explicitly (no `_` wildcard).

---

### `API1-02` [MEDIUM] — Parse and assert the JSON envelope in Step `API-1` content-negotiation tests

- **Location:** [`test/Api/Setup.hs#L157-L176`](file:///c:/Users/JustinTermaat/projects/bucktracker/test/Api/Setup.hs#L157-L176), [`test/Api/BudgetSpec.hs#L89-L103`](file:///c:/Users/JustinTermaat/projects/bucktracker/test/Api/BudgetSpec.hs#L89-L103), [`test/Api/AccountsSpec.hs#L30-L43`](file:///c:/Users/JustinTermaat/projects/bucktracker/test/Api/AccountsSpec.hs#L30-L43), [`test/Api/TransactionsSpec.hs`](file:///c:/Users/JustinTermaat/projects/bucktracker/test/Api/TransactionsSpec.hs), [`test/Api/ReportsSpec.hs#L32-L37`](file:///c:/Users/JustinTermaat/projects/bucktracker/test/Api/ReportsSpec.hs#L32-L37), [`test/Api/RecurringSpec.hs#L35-L40`](file:///c:/Users/JustinTermaat/projects/bucktracker/test/Api/RecurringSpec.hs#L35-L40)
- **Failure Mechanic:**
  The `Accept: application/json` tests currently check negative substrings (`bodyContains "\"csrf\"" == False`, `bodyContains "<!doctype" == False`) without checking HTTP status (on GETs), `Content-Type: application/json`, or that the body decodes as a valid JSON object containing `"data"`, `"accountsStrip"`, and `"flash"` while omitting `"csrf"` and `"renderMode"`. In `BudgetSpec.hs#L90-L95`, an empty body or a plain-text 500 error would pass every assertion in the test. Also, in `BudgetSpec.hs#L104`, the pre-existing `"accepts a negative assignment..."` test was accidentally nested inside `describe "content negotiation (Track 9 Step API-1)"`.
- **Required Fix:**
  1. Add a small helper in `test/Api/Setup.hs` (e.g., `expectJsonEnvelope :: Status -> SResponse -> IO Aeson.Object`) that asserts:
     - `simpleStatus response == expectedStatus`
     - `Content-Type` header is present and starts with `"application/json"`
     - `Aeson.eitherDecode (simpleBody response)` succeeds as a JSON `Object`
     - `"data"`, `"accountsStrip"`, and `"flash"` keys are present
     - `"csrf"` and `"renderMode"` keys are **absent** (and `"csrf"` does not appear anywhere in the decoded JSON or raw body).
  2. Use `expectJsonEnvelope` in all Step `API-1` `Accept: application/json` tests across `BudgetSpec`, `AccountsSpec`, `TransactionsSpec`, `ReportsSpec`, and `RecurringSpec` (asserting `status200` on GETs and `status422` on failing mutations).
  3. Restore the indentation of `"accepts a negative assignment..."` in `test/Api/BudgetSpec.hs` so it sits back under its original `describe` block rather than inside `describe "content negotiation (Track 9 Step API-1)"`.
- **Acceptance Criteria:**
  - [ ] Every `Accept: application/json` test verifies exact HTTP status, `Content-Type: application/json`, valid `Aeson.Object` decoding, presence of `"data"`/`"accountsStrip"`/`"flash"`, and absence of `"csrf"`/`"renderMode"`.
  - [ ] `BudgetSpec`'s `"accepts a negative assignment..."` test is back in its original `describe` block.
  - [ ] `stack test --fast`, `hlint src/ app/ test/`, and `stack bench --no-run-benchmarks --fast` all pass clean.

---

## Re-Review (`4fb62bf`) — PASS

Verified against `4fb62bf` (`fix(track-9): address Step API-1 adversarial review (API1-01, API1-02)`):

- **`API1-01` RESOLVED:** [`src/Api/Response.hs`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Api/Response.hs#L147-L155) now implements `instance RenderHtmlPage a => ToHtml (PageResponse a)` using `Lucid.Base.relaxHtmlT` and explicit matching on all four `RenderMode` constructors (`FullPage`, `HxStripOnly`, `HxFragment`, `HxQuickAdd`). `git grep OVERLAPP src/ app/ test/` returns zero matches.
- **`API1-02` RESOLVED:** [`test/Api/Setup.hs`](file:///c:/Users/JustinTermaat/projects/bucktracker/test/Api/Setup.hs#L194-L207) adds `expectJsonEnvelope` (asserting HTTP status, `Content-Type: application/json`, valid `Aeson.Object` decode, `"data"`/`"accountsStrip"`/`"flash"` present, `"csrf"`/`"renderMode"` absent, and `"csrf"` absent in raw bytes), applied across all five converted page specs (`AccountsSpec`, `BudgetSpec`, `TransactionsSpec`, `ReportsSpec`, `RecurringSpec`), with `BudgetSpec`'s negative-assignment test restored to its original `describe` block.
- **Verification:** `1,453/1,453` tests passing, `hlint src/ app/ test/` clean, `stack bench --no-run-benchmarks --fast` clean, mutation spot-checks confirmed failing loudly before revert.

**Ready for Product Owner sign-off, doc sync, merge to `main`, and push.**

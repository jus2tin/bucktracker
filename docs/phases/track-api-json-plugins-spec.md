# Engineering Specification — Content-Negotiated API (`HTML` + `JSON`), Safe `/api/v1` Plugin REST Surface, Webhooks & `--mcp` Server

- **Date:** 2026-12-02 (Updated 2026-12-14: Track 8 complete; `Step API-2` executes first with `migrations/0002_api_tokens_and_webhooks.sql` + `autodocodec`/`autodocodec-openapi3`/`openapi3`)
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Prerequisites:** Track 8 (`schema-squash-v1-spec.md`, merged at `b72c6c7`) and Wave 4 (`AUDIT-36`–`40`: `Domain.Codec.TextEnum`/`AsPositiveId`, `AppError` in `ActionM`).
- **Execution Order (PO Approved 2026-12-14):** `Step API-2` (`/api/v1/*` + `0002_api_tokens_and_webhooks.sql` + `/settings/tokens` + `/api/v1/openapi.json`) → `Step API-1` (`PageResponse a` + `422` `UVerb`) → `Step API-3` (Webhooks) → `Step API-4` (`--mcp`).

---

## 1. Architectural Design: Content Negotiation + Dedicated Plugin Contract

Bucktracker serves two distinct programmatic audiences cleanly from one shared Haskell core:

1. **Content-Negotiated UI Routes (`Accept: text/html` vs `Accept: application/json`):**
   - Every UI `GET` and mutating `POST` route returns a typed **`PageResponse a`** DTO (`Get '[HTML, JSON] (PageResponse BudgetPage)`), eliminating HTML-trapped state and making `hspec` handler assertions pure Haskell record checks.
2. **Versioned, Token-Scoped Plugin API (`/api/v1/*`) + OpenAPI 3.1 + Webhooks + `--mcp`:**
   - External automations (GoCardless/PSD2 bank sync scripts, iOS Shortcuts, Raycast quick-entry, Google Sheets live queries, Telegram/Signal bots, and local AI agents via Model Context Protocol) integrate against **`/api/v1/*`** using **scoped Bearer tokens** (`bt_pat_...`), **idempotency keys**, and **non-destructive guardrails** (never able to alter `Reconciled` history).

### Approved Dependencies (`lts-24.68`, Zero TemplateHaskell)
- `aeson` + `autodocodec` + `autodocodec-openapi3` + `openapi3`: One `HasCodec` definition per DTO derives `ToJSON`, `FromJSON`, **and** `/api/v1/openapi.json` simultaneously with **zero `TemplateHaskell`** and zero schema drift!
- `http-client` + `http-client-tls` + `cryptohash-sha256` (HMAC-SHA256 for outbound webhooks).

---

## 2. Step `API-1` — Return-Type Agnostic `PageResponse a` & Honest `422` Status Codes

### 2.1 `PageResponse a` Envelope (`src/Api/Response.hs`)

```haskell
{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}
module Api.Response
  ( RenderMode (..)
  , FlashBanner (..)
  , PageResponse (..)
  , RenderHtmlPage (..)
  , ApiOutcome
  ) where

data RenderMode
  = FullPage
  | HxFragment
  | HxStripOnly
  | HxQuickAdd
  deriving stock (Eq, Show)

data FlashBanner
  = FlashSuccess Text
  | FlashWarning Text
  | FlashError Text
  deriving stock (Eq, Show)

data PageResponse a = PageResponse
  { csrf       :: CsrfToken          -- ^ Consumed ONLY by MimeRender HTML; NEVER serialized to JSON!
  , renderMode :: RenderMode
  , strip      :: [AccountStripItem]
  , flash      :: Maybe FlashBanner
  , payload    :: a
  }

class RenderHtmlPage a where
  pageTitle      :: a -> Text
  renderMainHtml :: CsrfToken -> Maybe FlashBanner -> a -> Html ()
```

- **`instance RenderHtmlPage a => MimeRender HTML (PageResponse a)`:**
  - `FullPage` -> wraps `renderMainHtml` in `pageWithStrip` (`<!doctype html>...`).
  - `HxFragment` -> emits `renderMainHtml` + OOB `accountsStripAside True` (`Idiomorph`-compatible).
  - `HxStripOnly` -> emits `accountsStripAsideWithBanner`.
  - `HxQuickAdd` -> emits `#quick-add-panel` + OOB `#accounts-strip`.
- **`instance HasCodec a => ToJSON (PageResponse a)`:**
  - Serializes `{ "flash": ..., "accountsStrip": ..., "data": <payload> }` — **strictly omitting `csrf` and `renderMode`** so CSRF secrets never leak into JSON responses!

### 2.2 Honest HTTP `422` Validation Errors for Both HTMX & JSON (`UVerb`)
1. In `src/Api/Html.hs`, update `<meta name="htmx-config">`:
   ```json
   {
     "includeIndicatorStyles": false,
     "responseHandling": [
       {"code": "204", "swap": false},
       {"code": "[23]..", "swap": true},
       {"code": "422", "swap": true},
       {"code": "[45]..", "swap": false, "error": true}
     ]
   }
   ```
2. Use Servant `UVerb` on mutating endpoints:
   ```haskell
   type PostPage a = UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse a), WithStatus 422 (PageResponse a)]
   ```
   - When a mutation fails domain/form validation, **both** HTMX (`Accept: text/html`) and JSON (`Accept: application/json`) receive a genuine **`422 Unprocessable Entity`** — HTMX swaps the updated fragment + `.banner.error`, while JSON callers inspect `response.status === 422` without scraping HTML!

---

## 3. Step `API-2` — Safe RESTful Plugin API (`/api/v1/*`), `0002_api_tokens_and_webhooks.sql` & Scoped Bearer Auth

### 3.0 Migration `migrations/0002_api_tokens_and_webhooks.sql`
Create `migrations/0002_api_tokens_and_webhooks.sql` (`STRICT`, zero `AUTOINCREMENT`, 2-arg `trim(..., char(9, 10, 13, 32))`, matching Track 8's canonical v1 style — `Db.Migrations.legacyPreSquashFilenames` already permits `"0002_api_tokens_and_webhooks.sql"`):
```sql
CREATE TABLE api_tokens (
    id           INTEGER PRIMARY KEY,
    name         TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    token_sha256 TEXT    NOT NULL UNIQUE CHECK (length(token_sha256) = 64),
    scopes       TEXT    NOT NULL CHECK (length(trim(scopes, char(9, 10, 13, 32))) > 0),
    created_at   TEXT    NOT NULL,
    last_used_at TEXT,
    revoked_at   TEXT
) STRICT;

CREATE TABLE webhooks (
    id          INTEGER PRIMARY KEY,
    name        TEXT    NOT NULL CHECK (length(trim(name, char(9, 10, 13, 32))) > 0 AND length(name) <= 80),
    target_url  TEXT    NOT NULL CHECK (length(trim(target_url, char(9, 10, 13, 32))) > 0 AND length(target_url) <= 500),
    secret_hex  TEXT    NOT NULL CHECK (length(secret_hex) = 64),
    event_types TEXT    NOT NULL CHECK (length(trim(event_types, char(9, 10, 13, 32))) > 0),
    is_enabled  INTEGER NOT NULL DEFAULT 1 CHECK (is_enabled IN (0, 1)),
    created_at  TEXT    NOT NULL
) STRICT;
```

### 3.1 Scoped Personal Access Tokens (`src/Api/Auth/Token.hs`, `Api.Middleware`)
- Generated on `/settings/tokens` with prefix `bt_pat_` + 256 bits of CSPRNG hex (`generateApiToken`). The raw token is displayed **once** on creation; only `SHA256(rawToken)` is stored in `api_tokens.token_sha256`.
- **Scopes (`Set TokenScope`):**
  1. `ScopeReadLedger` (`read:ledger`) — read accounts, categories, monthly budgets, transactions, reports, forecast scenarios, and `/api/v1/openapi.json`.
  2. `ScopeWriteTransactions` (`write:transactions`) — create `Uncleared`/`Cleared` expense, inflow, or transfer (iOS Shortcuts / Raycast / CLI quick-entry). **Cannot** delete or edit `Reconciled` transactions.
  3. `ScopeWriteImport` (`write:import`) — submit idempotent bank statement batches (`POST /api/v1/import/transactions`) from GoCardless/PSD2/FinTS sync scripts.
  4. `ScopeWriteBudget` (`write:budget`) — assign category funds or move money (`POST /api/v1/budget/:month/move`, `POST /api/v1/budget/:month/fund-recurring`).
- **Middleware Interaction (`src/Api/Middleware.hs`):**
  - Requests under `/api/v1/*` carrying `Authorization: Bearer bt_pat_...` authenticate via constant-time hash lookup against non-revoked `api_tokens` (stamping `last_used_at`) and **do not require browser `bt_csrf` cookies** (Bearer headers cannot be attached cross-origin by browsers without CORS preflight, and Bucktracker sets zero permissive `Access-Control-Allow-Origin` headers).
  - Requests to `/api/v1/*` *without* a Bearer token still work seamlessly from same-origin browser JS using existing `bt_csrf` + `X-CSRF-Token`!

### 3.2 Curated Plugin Endpoints (`/api/v1`)

| Endpoint | Scope | Primary Plugin Use Case & Safety Guarantee |
|---|---|---|
| `GET /api/v1/openapi.json` | Public (loopback) | Auto-generated OpenAPI 3.1 spec (`autodocodec-openapi3`) for instant TypeScript/Python/Swift client generation. |
| `GET /api/v1/accounts` | `read:ledger` | Account balances (`balanceCents`, `clearedCents`, `unclearedCount`, `lastReconciledAt`). |
| `GET /api/v1/budget/:month` | `read:ledger` | Full `MonthlyBudget` (`readyToAssignCents`, `categories` with `carriedIn`, `assigned`, `activity`, `available`, goal progress) — powers custom dashboards & Google Sheets (`IMPORTDATA`/Apps Script). |
| `GET /api/v1/transactions` | `read:ledger` | Paginated filterable register (`?month=&account=&category=&status=&q=&limit=`). |
| `POST /api/v1/transactions` | `write:transactions` | Quick-entry JSON (`accountId`, `date`, `payee`, `kind`: `inflow \| spending \| transfer`, optional `status` defaulting to `uncleared`, `amountCents` / `lines` / `toAccountId`, optional `idempotencyKey` mapped to `import_hash = "api:v1:<sha256>"` so mobile retries return `200` with the existing transaction instead of inserting a duplicate!). |
| `POST /api/v1/import/sync` | `write:import` | **Bank Auto-Sync Endpoint** (GoCardless / PSD2 / FinTS): accepts `[ExternalBankTx]` (`iban` or `accountId`, `bookingDate`, `amountCents`, `payee`, `remittance`, `bankRef`), computes deterministic `ImportHash`, skips `ExactDuplicate`s idempotently, applies active `payee_rules` (`Step G-2`), commits matched rows as `Uncleared`, and returns `{ imported, skippedDuplicates, unmatchedForReview }`! |
| `POST /api/v1/budget/:month/move` | `write:budget` | Atomic `planMoveMoney` (`from`: `"rta"` or `categoryId`, `toCategoryId`, `amountCents`). |
| `GET /api/v1/reports/summary` | `read:ledger` | Net-worth series, monthly spending breakdown (in cents & basis points), and cash-flow series. |

---

## 4. Step `API-3` — Outbound Signed Webhooks (`src/Infra/Webhook.hs`)

- **Events:**
  - `budget.category_overspent` (`{ month, categoryId, categoryName, shortfallCents, readyToAssignCents }`)
  - `budget.envelope_low` (`{ month, categoryId, categoryName, availableCents, thresholdCents }`)
  - `ledger.inflow_received` (`{ date, accountId, amountCents, readyToAssignCents }`)
  - `import.sync_completed` (`{ accountId, importedCount, skippedCount }`)
- **Non-Blocking Delivery & Security:**
  - Mutations enqueue events into an in-memory bounded `TBQueue WebhookJob` (`stm`) drained by a background `Async` worker started in `app/Main.hs` (3 retries with exponential backoff `1s, 5s, 30s`, `5s` HTTP timeout).
  - Every request carries `X-Bucktracker-Event`, `X-Bucktracker-Delivery` (UUID), and `X-Bucktracker-Signature: sha256=<hex(HMAC_SHA256(secret, body))>`.
  - Target URL validation requires `https://` (or `http://127.0.0.1` / `http://localhost` for local Home Assistant / n8n bridges).

---

## 5. Step `API-4` — Local AI Copilot via Built-In MCP Server (`bucktracker-exe --mcp`)

Adding `bucktracker-exe --mcp` (`src/Api/Mcp.hs`, ~200 LOC over `stdin`/`stdout` newline-delimited JSON-RPC 2.0 using existing `aeson` + `DbPool`) lets **Antigravity** or **Claude Desktop** act as a local financial analyst with **zero cloud data leakage**:

- **Read Tools (Safe, Zero Mutation):**
  - `get_budget_snapshot` (`month`) — envelopes, RTA, overspent categories, underfunded goals.
  - `query_transactions` (`month`, `category`, `payeeQuery`, `minCents`, `maxCents`) — inspect spending anomalies.
  - `get_spending_trends` (`monthsBack`) — compare category/group spend & savings rate across months.
  - `simulate_forecast` (`horizonMonths`, `extraMonthlySavingsCents`) — run `Domain.Projection` what-if queries.
- **Guarded Write Tools (Opt-in via `--mcp --allow-writes`):**
  - `record_quick_expense` (always `Uncleared` so it surfaces in the `"N uncleared"` triage pill for human review!).
  - `propose_payee_categorization_rule` (creates `payee_rules` entry).
  - `cover_overspent_envelope` (calls `Db.Assignment.moveAssignment` — preserves Invariant 1 atomically).

---

## 6. Acceptance Criteria

- [ ] `GET /budget`, `/transactions`, `/reports`, `/recurring`, `/accounts` return valid HTML on `Accept: text/html` and valid JSON (matching `/api/v1/openapi.json` schema, with zero `CsrfToken` field) on `Accept: application/json`.
- [ ] Failed mutations return `422 Unprocessable Entity` for both HTML (swapped by HTMX) and JSON.
- [ ] Scoped `bt_pat_...` tokens enforce `403 Insufficient Scope` when a `read:ledger` token attempts `POST /api/v1/transactions`, and replay of an identical `idempotencyKey` returns `200` without inserting a duplicate transaction.
- [ ] `bucktracker-exe --mcp` responds to `initialize`, `tools/list`, and `tools/call` over `stdio` cleanly against a test SQLite DB.

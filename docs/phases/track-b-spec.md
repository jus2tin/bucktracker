# Track B Engineering Specification — Concurrency, Security, Backups & CI (`v0.1.0` Release Gate)

- **Date:** 2026-11-27 (Refreshed: 2026-11-30 after `AUDIT-01..08` & `6a02c8e`)
- **Author:** Carbon / Gemini (Architect), for Claude (Developer) & Justin (Product Owner)
- **Parent Plan:** [`docs/phases/phase-02-hardening-and-forecasting.md`](phase-02-hardening-and-forecasting.md) (Track B: Steps 7–9, 11–12)
- **Companion Audit:** [`docs/reviews/2026-11-27-post-track-a-audit.md`](../reviews/2026-11-27-post-track-a-audit.md) (`AUDIT-01..08` — ✅ all resolved in `9ae5492`)

> **Purpose & Execution Order:** Turnkey engineering blueprint for Track B so implementation requires zero exploratory design. Completing this spec is the **exit gate for tagging `v0.1.0`**.
>
> **Status: ✅ COMPLETE (`v0.1.0` Release Gate Ready — 2026-11-30; Handoff: [`../handoffs/2026-11-30-phase-02-track-b.md`](../handoffs/2026-11-30-phase-02-track-b.md))**
> - **Done (`c90b7cf` / `6a02c8e`):** §1 Core SQLite WAL concurrency (`Db.Pool`, `Db.Tx`, single-`withConn` handlers across `Api.*`).
> - **Done (`52dc4d6`, `d7ac10d`):** §2 Localhost Security Middleware (`src/Api/Middleware.hs`, `CsrfToken` threading, `htmx:configRequest` + `csrfForm_`), `AUDIT-09..10`, and §2.5 `test/Api/Setup.hs` `bracket` pool/temp-dir cleanup + `test/Api/SecuritySpec.hs`.
> - **Done (`7ac07aa`):** §3.1 Config/Split/`splitEvenly` guardrails & `0002` index migration + §3.2 Hardened Online Backups (`Db.Backup`, `hasPendingUpgrade` pre-migration auto-backup, CLI `--backup` & `--integrity-check`, `POST /accounts/backup`).
> - **Done (`effb6f5`):** §4 Zero-Warning `--ghc-options="-Werror"` sweep (`package.yaml` unused-packages, `-Worphans`), §1.2 `Db.Transaction` & `Db.Backup` polish (batched `fetchLinesGrouped`, explicit `"categorized"` match + exported `CorruptRow`, `requireAccount` inside `withImmediateTransaction`, `equalFilePath` in `isSelfOverwrite`), UTF-8 `bodyContains` test helper & `Domain.Gen` boundary cases — **268 examples, 0 failures, 0 warnings**.

---

## 1. SQLite Concurrency, Pool Sizing & Write-Serialization

### 1.1 Completed Core Concurrency (`c90b7cf` / `6a02c8e`) ✅
- **`src/Db/Pool.hs` & `app/Main.hs`:** `PRAGMA busy_timeout = 5000` first in `openConfigured` (inside `bracketOnError`), single-stripe `resource-pool` (`maxResources = 4`, idle `60s`), one-time `PRAGMA journal_mode = WAL` + `wal_autocheckpoint = 1000` in `createPool`, `PRAGMA wal_checkpoint(TRUNCATE)` in `closePool`, and `bracket (createPool ...) closePool` in `app/Main.hs`.
- **`src/Db/Tx.hs`:** `withImmediateTransaction` (`BEGIN IMMEDIATE`) and `withReadSnapshot` (`BEGIN DEFERRED`), masked against async exceptions with best-effort `ROLLBACK`, wired across `Db.Transaction` write paths and `Db.Migrations.applyMigration`.
- **Single-checkout `src/Api/*` handlers:** Every handler borrows at most one `Connection` per HTTP request via `withConn` and wraps multi-table renders in `withReadSnapshot`; `localToday` and `resolveViewedMonth` run in plain `IO`.

### 1.2 Remaining Polish Items (Scheduled for Batch 3 / Step 12)
1. **Eliminate the `1 + N` `fetchLines` query (`src/Db/Transaction.hs`):**
   - Replace per-row `fetchLines` in `listTransactionsForAccount`, `listTransactionsInMonth`, and `listAllTransactions` with batched line loading:
     - When no returned row has `trKind == "categorized"`, skip querying `transaction_lines`.
     - For `listAllTransactions`: run one `SELECT transaction_id, category_id, amount FROM transaction_lines ORDER BY transaction_id, id`, group into `Map TransactionId (NonEmpty TransactionLine)` via `Data.Map.Strict`, and assemble each `Categorized` row in memory (`O(N log N)`). For `listTransactionsForAccount` / `listTransactionsInMonth`, either filter lines via a subquery (`WHERE transaction_id IN (SELECT id FROM transactions WHERE ...)`) or reuse the grouped helper.
   - Match `"categorized"` explicitly in `rowToTransaction` and throw exported `CorruptRow` on any unknown `trKind` instead of a wildcard `_ ->`.
2. **Fold remaining precondition reads inside `withImmediateTransaction`:**
   - Move `requireAccount` inside `withImmediateTransaction` in `Db.Transaction.insertSpending`, `insertTransfer`, `updateSpending`, and `updateTransfer` (closing any narrow window between checking account type/status and inserting rows).

---

## 2. Localhost Security Middleware & CSRF (`Batch 1` — Step 7)

### 2.1 Threat Model Summary

Bucktracker runs unauthenticated on `127.0.0.1:<port>`. An attacker **cannot** reach the socket from the LAN, **but any website opened in the user's browser on the same machine can**:
1. **Forge cross-origin `POST` requests (CSRF)** to `http://127.0.0.1:8080/*` via auto-submitted HTML forms or `fetch(..., { mode: 'no-cors' })`.
2. **Perform DNS Rebinding** (resolving `attacker.example` to `127.0.0.1` after TTL expiry) to read `/budget`, `/accounts`, and `/transactions` with full Same-Origin privileges unless the `Host` header is checked.
3. **Inject malicious strings** via payees or future imported bank remittance descriptions (Track C) into Lucid HTML or `@alpinejs/csp` directives unless CSP and template rules are airtight.
4. **Exhaust memory/CPU** via multi-megabyte form bodies.

*(Note: Front-end strict-CSP prerequisites are **already complete** on `main` from `AUDIT-06` and `AUDIT-07`: `/static/app.css` holds all styles including `.htmx-indicator` and `[x-cloak]`, `Api.Html.page` sets `<meta name="htmx-config" content='{"includeIndicatorStyles":false}'>` with zero inline `<style>` tags, and `inlineAssign` uses `data-initial-value` with zero string interpolation inside `x-*` attributes.)*

### 2.2 `CsrfToken`, `AppEnv` & `package.yaml` Wiring

1. **Manifest change (`package.yaml`):**
   - Add `http-types` to `library.dependencies` (already present in `tests.bucktracker-test.dependencies` and in `lts-24.68`; needed by `src/Api/Middleware.hs` under `-Wunused-packages`). Do **not** add `cookie` or any new external package.
2. **Token type & generator (`src/Api/Middleware.hs`, re-exported or imported by `Api.Monad` / `Api.Html`):**
   ```haskell
   -- | 256-bit per-boot secret (64 lowercase hex characters from two v4 UUIDs).
   -- Deliberately omits a stock 'Show' instance (or redacts in 'Show') so the
   -- token cannot leak into logs or exception messages.
   newtype CsrfToken = CsrfToken { unCsrfToken :: Text }
     deriving stock (Eq)

   generateCsrfToken :: IO CsrfToken
   -- Concatenate two Data.UUID.V4.nextRandom values stripped of '-' (or
   -- Data.UUID.toText without hyphens) -> 64 hex chars backed by OS CSPRNG.
   ```
3. **`AppEnv` (`src/Api/Monad.hs`) & `app/Main.hs`:**
   ```haskell
   data AppEnv = AppEnv
     { appPool      :: Pool Connection
     , appStaticDir :: FilePath
     , appPort      :: Int
     , appCsrfToken :: CsrfToken
     }
   ```
   - Add `askCsrfToken :: AppM CsrfToken` (`asks appCsrfToken`) to `Api.Monad`.
   - In `app/Main.hs`: generate `csrfToken <- generateCsrfToken` once at startup and pass `configPort config` and `csrfToken` into `AppEnv`.
   - In `src/Api.hs`: wrap the Servant `Application` directly inside `application`:
     ```haskell
     application :: AppEnv -> Application
     application env =
       securityMiddleware
         SecurityConfig
           { secPort = appPort env
           , secCsrfToken = appCsrfToken env
           }
         (serve rootApi (hoistServer rootApi (runAppM env) (server env)))
     ```
     Wrapping inside `Api.application` guarantees `app/Main.hs` and `test/Api/*` exercise the exact same middleware stack.

### 2.3 WAI Security Middleware Stack (`src/Api/Middleware.hs`)

Export:
```haskell
module Api.Middleware
  ( CsrfToken (..)
  , SecurityConfig (..)
  , generateCsrfToken
  , securityMiddleware
  ) where
```

Compose in **exact outer-to-inner order**:
```haskell
securityMiddleware :: SecurityConfig -> Middleware
securityMiddleware cfg =
    securityHeadersMiddleware
  . hostAllowlistMiddleware (secPort cfg)
  . csrfAndBodyLimitMiddleware cfg
```
*(Or keep `csrfHeaderGateMiddleware`, `bodyLimitMiddleware`, and `csrfTokenMiddleware` as distinct composable `Middleware` functions composed in that exact order — see execution flow below so unauthenticated cross-site `POST`s are rejected with `403` **before** reading a single body chunk!)*

#### Step-by-Step Request & Response Execution Order

1. **Layer A — Security Response Headers (`securityHeadersMiddleware`, outermost):**
   Attach to **every** HTTP response (`200`, `303`, `403`, `404`, `413`, `500`), filtering out any existing header of the same name via `Network.Wai.mapResponseHeaders`:
   ```http
   Content-Security-Policy: default-src 'none'; script-src 'self'; style-src 'self'; img-src 'self' data:; font-src 'self'; connect-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'
   X-Content-Type-Options: nosniff
   Referrer-Policy: no-referrer
   X-Frame-Options: DENY
   ```

2. **Layer B — `Host` Header Allowlist (`hostAllowlistMiddleware`, zero body read):**
   - Inspect `requestHeaderHost req`.
   - Allow **only** `Just rawHost` whose ASCII-lowercased bytes equal one of:
     - `"localhost"`
     - `"127.0.0.1"`
     - `"localhost:" <> portBytes`
     - `"127.0.0.1:" <> portBytes`
   - Any other value — **including `Nothing`** (HTTP/1.0 missing `Host`), `localhost.evil.example`, `[::1]`, or a mismatched port (`localhost:9999`) — returns an immediate `403 Forbidden` plain-text response (`Content-Type: text/plain; charset=utf-8`). Never add a test-bypass flag in `src/`.

3. **Layer C1 — Pre-Body CSRF Header & Cookie Gate (on unsafe methods, zero body read):**
   - Safe methods are `GET` and `HEAD` (`methodGet`, `methodHead`). Every other HTTP method (`POST`, `PUT`, `PATCH`, `DELETE`, etc.) is treated as **unsafe**.
   - On unsafe methods, verify **before reading any request body**:
     1. **`Sec-Fetch-Site` check:** If header `"Sec-Fetch-Site"` is present, its ASCII-lowercased value must be `"same-origin"` or `"none"`; otherwise return `403 Forbidden`.
     2. **`Origin` check:** If header `hOrigin` (`"Origin"`) is present, its ASCII-lowercased value must be one of `"http://localhost"`, `"http://127.0.0.1"`, `"http://localhost:" <> portBytes`, or `"http://127.0.0.1:" <> portBytes`; otherwise return `403 Forbidden`.
     3. **Cookie check (`bt_csrf`):** Parse the `Cookie` header (`split ';'` → trim ASCII spaces → split on first `'='`) and require a `bt_csrf` cookie value matching `secCsrfToken` via **constant-time byte comparison** (`constTimeEq`). If missing or mismatched, return `403 Forbidden` immediately without reading the body.

4. **Layer D — Streaming Request Body Cap (`bodyLimitMiddleware`):**
   - Determine the route's byte limit from `pathInfo req`:
     ```haskell
     maxBodyBytesForPath :: [Text] -> Int
     maxBodyBytesForPath ["import", "preview"] = 10 * 1024 * 1024 -- 10 MB reserved for Track C
     maxBodyBytesForPath _                     = 65536            -- 64 KB everywhere else
     ```
   - **GHC 9.10 / WAI 3.2.4 `-Werror` warning trap:** Do **NOT** use the deprecated `requestBody` record field on `Network.Wai.Request` (it triggers `-Wdeprecations` under `-Wall`!). Exclusively use `Network.Wai.getRequestBodyChunk` and `Network.Wai.setRequestBodyChunks`.
   - Read chunks in a strict loop using `getRequestBodyChunk req`, accumulating total byte count and stopping **immediately** the instant `accumulatedBytes > limit` (never call `strictRequestBody`, which buffers unbounded streams into RAM first!).
   - If `accumulatedBytes > limit`: return `413 Payload Too Large` (`text/plain; charset=utf-8`) immediately.
   - Otherwise (`accumulatedBytes <= limit`): materialize the strict `bodyBytes :: ByteString` once and replay it downstream via a fresh `IORef Bool` + `setRequestBodyChunks` so Servant's `ReqBody '[FormUrlEncoded]` reads the full body normally.

5. **Layer C2 — CSRF Token Verification (on unsafe methods) & Cookie Delivery (on safe methods):**
   - **On unsafe methods** (having already passed C1 and buffered `bodyBytes` in D):
     - Accept if **either**:
       - Request header `"X-CSRF-Token"` matches `expectedTokenBytes` via `constTimeEq` (covers all HTMX requests in `O(1)`), **OR**
       - `Content-Type` starts with `"application/x-www-form-urlencoded"` (case-insensitive, ignoring `; charset=...` parameters) and `lookup "_csrf" (parseSimpleQuery bodyBytes)` is `Just formTok` matching `expectedTokenBytes` via `constTimeEq` (covers non-JS progressive-enhancement `<form method="post">` submissions).
     - Otherwise return `403 Forbidden`.
   - **On safe methods (`GET`, `HEAD`):**
     - Pass the request to the inner `Application`.
     - Unless `pathInfo req` starts with `("static" : _)` **or** the request already presented a valid `bt_csrf == expectedToken` cookie, append:
       ```http
       Set-Cookie: bt_csrf=<token>; Path=/; HttpOnly; SameSite=Strict
       ```
       *(Checking `not (hasValidCsrfCookie ...)` rather than mere cookie presence ensures that if the user restarts `bucktracker-exe` while keeping an open browser tab, refreshing any page automatically replaces the stale `bt_csrf` cookie with the new boot token!)*

   - **Constant-time helper (`constTimeEq`):**
     ```haskell
     -- Note: in GHC 9.10 (base-4.20), 'foldl'' is exported by Prelude — do NOT
     -- import Data.List (foldl') or -Wall emits a redundant-import warning.
     constTimeEq :: BS.ByteString -> BS.ByteString -> Bool
     constTimeEq a b
       | BS.length a /= BS.length b = False
       | otherwise = foldl' (.|.) (0 :: Word8) (BS.zipWith xor a b) == 0
     ```

### 2.4 HTML & HTMX Token Threading (`src/Api/Html.hs`, `src/Api/*`, `static/app.js`)

1. **`src/Api/Html.hs`:**
   - Update `page :: CsrfToken -> Text -> Html () -> Html ()` to render `<meta name="csrf-token" content="<token>">` inside `<head>`.
   - Update `pageOrFragment :: CsrfToken -> Maybe Text -> Text -> Html () -> Html ()` to forward `CsrfToken` to `page`.
   - Export `csrfForm_ :: CsrfToken -> [Attribute] -> Html () -> Html ()`:
     ```haskell
     -- | Every mutating POST <form> in Bucktracker goes through 'csrfForm_'
     -- rather than bare 'Lucid.form_' so non-JS progressive-enhancement
     -- submissions carry @_csrf@ automatically.
     csrfForm_ :: CsrfToken -> [Attribute] -> Html () -> Html ()
     csrfForm_ (CsrfToken tok) attrs inner =
       form_ attrs $ do
         input_ [type_ "hidden", name_ "_csrf", value_ tok]
         inner
     ```
2. **`src/Api/Accounts.hs`, `src/Api/Budget.hs`, `src/Api/Categories.hs`, `src/Api/Transactions.hs`:**
   - Fetch `csrf <- askCsrfToken` in each `AppM` handler and pass `csrf` to `renderFragment` / `withError` / `renderDefault`.
   - Replace every mutating `form_` across all four modules with `csrfForm_ csrf` (including single-button archive/unarchive/clear/delete forms as well as create/edit/assign/reconcile forms).
3. **`static/app.js`:**
   - Add a document-level `htmx:configRequest` listener so every HTMX request (`<form hx-post>` and `<button hx-post>` alike) sends `X-CSRF-Token`:
     ```javascript
     document.addEventListener('htmx:configRequest', (event) => {
       const meta = document.querySelector('meta[name="csrf-token"]');
       if (meta) {
         event.detail.headers['X-CSRF-Token'] = meta.getAttribute('content') || '';
       }
     });
     ```

### 2.5 Test Harness Cleanup (`test/Api/Setup.hs`) & `test/Api/SecuritySpec.hs` (`Batch 1`)

1. **Deterministic Pool & Temp-Dir Cleanup + Clean Test Ergonomics (`test/Api/Setup.hs`):**
   - `Test.Hspec.Wai`'s `get` and `postHtmlForm` build synthetic `Network.Wai.Request` values with `requestHeaderHost = Nothing` and no `Cookie`/`X-CSRF-Token` headers, and `Test.Hspec.Wai.with` previously leaked open SQLite pools and `.db`/`.db-wal`/`.db-shm` files on Windows.
   - Refactor `test/Api/Setup.hs` to provide **two** `bracket`-managed harnesses with zero production backdoors:
     - **`withRawTestApp :: ((CsrfToken, Application) -> IO ()) -> IO ()`:**
       - Creates a private per-test temp directory (`openTempFile` → `hClose` → `removeFile` → `createDirectory`), opens `bracket (createPool (dir </> "test.db")) closePool` **inside** `bracket acquireDir cleanupDir` (so `closePool` always releases Windows SQLite locks *before* `removePathForcibly dir` runs!), generates a `CsrfToken`, sets `appPort = 8080`, and passes `(csrfToken, Api.application env)` **completely unwrapped** for `test/Api/SecuritySpec.hs`.
     - **`withTestApp :: SpecWith ((), Application) -> Spec`:**
       - Uses `Test.Hspec.around` over `withRawTestApp`, wrapping the `Application` in a small test-only WAI helper (`defaultLocalBrowserHeaders :: CsrfToken -> Middleware`, living strictly in `test/Api/Setup.hs`) that injects `Host: localhost:8080`, `Cookie: bt_csrf=<token>`, and `X-CSRF-Token: <token>` **only when absent** on the synthetic `hspec-wai` request.
       - Every existing spec (`AccountsSpec`, `BudgetSpec`, `CategoriesSpec`, `StaticSpec`, `TransactionsSpec`) changes `spec = with withTestApp $ do` → `spec = withTestApp $ do` (1-word change per file!), runs every test through the real `securityMiddleware`, and deterministically closes its pool and deletes its temp directory after every `it` block.

2. **Required Test Cases in `test/Api/SecuritySpec.hs` (against `withRawTestApp`):**
   - **`Host` allowlist:**
     - Missing `Host` (`Nothing`) → `403`.
     - Forged `Host: evil.example`, `Host: localhost.evil.example`, and wrong port `Host: localhost:9999` → `403`.
     - Allowed `Host: localhost:8080`, `Host: 127.0.0.1:8080`, `Host: localhost`, `Host: 127.0.0.1`, and `Host: LOCALHOST:8080` → `200` on `GET /budget`.
   - **CSRF cookie delivery & HTML embedding:**
     - Fresh `GET /budget` (with `Host: localhost:8080`) returns `Set-Cookie` containing `bt_csrf=<token>`, `HttpOnly`, `SameSite=Strict`, `Path=/`, and renders `<meta name="csrf-token" content="<token>">`.
     - `GET /budget` when `Cookie: bt_csrf=stale-token` is sent refreshes `Set-Cookie` with the current token; `GET /budget` when the valid `bt_csrf` cookie is already sent does not emit a redundant `Set-Cookie`; `GET /static/app.js` does not emit `Set-Cookie`.
     - Rendered forms on `/accounts` include `<input type="hidden" name="_csrf" value="<token>">`.
   - **CSRF enforcement & non-mutation on `POST /accounts`:**
     - `POST` without `Cookie` → `403`, and subsequent `GET /accounts` confirms the account was **not** created.
     - `POST` with valid `Cookie` but neither `X-CSRF-Token` nor `_csrf` form field → `403` (no row created).
     - `POST` with valid `Cookie` + wrong same-length `X-CSRF-Token` (and wrong `_csrf` form field) → `403` (no row created).
     - `POST` with valid `Cookie` + valid `X-CSRF-Token` + `Sec-Fetch-Site: cross-site` → `403`.
     - `POST` with valid `Cookie` + valid `X-CSRF-Site` / `Origin: https://evil.example` (and `Origin: http://localhost:9999`) → `403`.
     - **HTMX path:** `POST /accounts` with `Host: localhost:8080`, `Cookie: bt_csrf=<token>`, `X-CSRF-Token: <token>`, `HX-Request: true` → `200` and creates the account.
     - **Progressive-enhancement non-JS path:** `POST /accounts` with `Host: localhost:8080`, `Cookie: bt_csrf=<token>`, **no** `X-CSRF-Token` header, and form body `_csrf=<token>&name=Main+Checking&accountType=checking` → `200` full page and creates `"Main Checking"` (proving `bodyLimitMiddleware` replays the body stream cleanly to Servant's `FromForm`!).
   - **Streaming body size limit (`413`):**
     - `POST /accounts` (with valid `Host`, `Cookie`, and `X-CSRF-Token`) carrying a `70,000`-byte body returns `413 Payload Too Large` (and works identically when delivered across multiple chunks).
   - **Security headers:**
     - Assert exact `Content-Security-Policy`, `X-Content-Type-Options: nosniff`, `Referrer-Policy: no-referrer`, and `X-Frame-Options: DENY` headers on `200` (`GET /budget`), `303` (`GET /`), `200` static (`GET /static/app.js`), and `403` responses.

---

## 3. Post-Batch-1 Audit Fixes, Guardrails, Schema Index & Online Backups (`Batch 2` — `AUDIT-09..10` + Steps 9 + 11)

### 3.0 Post-Batch-1 Adversarial Audit Tickets (`AUDIT-09` & `AUDIT-10` on `52dc4d6`)

Resolve these two surgical items at the start of Batch 2 (either as a small standalone `fix(api,static): resolve AUDIT-09..10` commit or at the front of Batch 2):

- **`AUDIT-09` (Medium — UX Regression: `n`/`i`/`t` keyboard shortcuts focus hidden `_csrf` input in `static/app.js:231`):**
  - **Mechanic:** `Api.Html.csrfForm_` prepends `<input type="hidden" name="_csrf" value="...">` as the first child of every `<form>`. In `static/app.js:231`, `details.querySelector('input, select')` now matches that hidden `<input>` first; calling `.focus()` on `<input type="hidden">` is a silent browser no-op, breaking first-field auto-focus when opening drawers via `n`, `i`, or `t`.
  - **Fix:** Change `static/app.js:231` to:
    ```javascript
    const firstField = details.querySelector('input:not([type="hidden"]), select');
    ```
- **`AUDIT-10` (Low — Multi-Cookie / Localhost Cookie Coexistence & HLint `Use maybe` Cleanliness in `src/Api/Middleware.hs`):**
  - **Mechanic:**
    1. `lookupCookie` (`src/Api/Middleware.hs:265-272`) uses `lookup hCookie hdrs >>= lookup name . parseCookies`, inspecting only the first `Cookie` header and only the first `bt_csrf` pair. Because RFC 6265 shares cookies across ports on `localhost`, another local dev service or path-scoped cookie ahead of `Path=/` (or HTTP/2 split `Cookie` headers) would cause false-negative `403`s even when the valid `bt_csrf` cookie is present.
    2. Three `case ... of { Just v -> constTimeEq v expected; Nothing -> False }` blocks (`src/Api/Middleware.hs:220-222`, `225-227`, `250-252`) match HLint's default `Use maybe` hint (`haskell-actions/hlint-scan@v2` runs in CI).
    3. In `checkFinalCsrf` (`src/Api/Middleware.hs:214-227`), if an explicit `X-CSRF-Token` header is present and wrong, reject immediately rather than falling through to `formMatches`.
  - **Fix:**
    - Collect all cookie values matching `name` across all `hCookie` headers (`lookupCookies :: BS.ByteString -> [Header] -> [BS.ByteString]`) and accept when `any (\v -> constTimeEq v expected)` holds; simplify `trimSpaces` with `BS8.dropWhileEnd (== ' ') . BS8.dropWhile (== ' ')`.
    - Replace the `case ... of Just v -> ...; Nothing -> False` blocks with `maybe False (\v -> constTimeEq v expected) ...` (and tighten `checkFinalCsrf` when `X-CSRF-Token` is `Just v`).
    - Add a regression case in `test/Api/SecuritySpec.hs` verifying a valid `bt_csrf` cookie still succeeds when preceded by another cookie or stale `bt_csrf` pair (`Cookie: other=1; bt_csrf=old; bt_csrf=<valid>`).

### 3.1 Remaining Domain, API & Config Guardrails (Step 9)
*(Note: `[1900, 2200]` year bounds in `mkYearMonth`/`parseIsoDate`, trimmed/bounded `nonEmptyName` `<= 80` & `validatePayee` `<= 160` with control-char rejection, `TransferAmountMustBePositive` in `Domain`/`Db`, and unequal split-field count rejection already landed in `9ae5492`.)*

Complete the remaining Step 9 items:
1. **`Config.hs` validation (`src/Config.hs` + `test/Domain/` or `test/ConfigSpec.hs`):**
   - Extract a pure, testable helper (e.g., `validatePort :: Int -> Either String Int` requiring `1 <= p && p <= 65535`, and `validateDbPath :: String -> Either String FilePath` rejecting empty or all-whitespace paths) wired into `Env.var` custom readers in `loadConfig`.
2. **Split-line upper bound (`src/Api/Transactions.hs` + `test/Api/TransactionsSpec.hs`):**
   - Reject `NewSpendingForm` submissions with `> 50` split lines (`"Too many split lines (maximum 50)."`).
3. **`Domain.Types.splitEvenly` cap (`src/Domain/Types.hs` + `test/Domain/TypesSpec.hs`):**
   - Cap `count = min 10000 (max 1 n)` (or document/bound `n`) so an arbitrary huge `Int` cannot trigger multi-gigabyte list allocation while preserving the exact-sum QuickCheck property for all realistic split counts (`1..10,000`).
4. **Schema index migration (`migrations/0002_import_index_and_constraints.sql` + `test/Db/MigrationsSpec.hs`):**
   ```sql
   CREATE UNIQUE INDEX idx_transactions_account_import_hash
       ON transactions (account_id, import_hash)
       WHERE import_hash IS NOT NULL;

   CREATE INDEX idx_assignments_year_month
       ON assignments (year, month);
   ```

### 3.2 Hardened `src/Db/Backup.hs` & Three Wiring Points (Step 11)

Keep `Db.Backup`'s SQLite Online Backup API (`direct-sqlite`), harden its chunking and atomicity, and pair every backup with `PRAGMA integrity_check(10)`:

```haskell
module Db.Backup
  ( BackupError (..)
  , backupTo
  , createTimestampedBackup
  , pruneBackups
  , checkIntegrity
  ) where
```

1. **`backupTo :: Connection -> FilePath -> FilePath -> IO (Either BackupError ())`** (`backupTo conn sourceDbPath destPath`):
   - **Self-overwrite guard:** When `sourceDbPath /= ":memory:"`, canonicalize existing parent directories (`canonicalizePath (takeDirectory ...)` after `createDirectoryIfMissing True`) + normalized filenames (`takeFileName`); if source and destination resolve to the same file, return `Left BackupDestinationMatchesSource`.
   - **Directory prep & atomic `.tmp` target:** `createDirectoryIfMissing True (takeDirectory destPath)`. Write into `let tmpPath = destPath <.> "tmp"` (removing any stale `tmpPath` first if it exists), wrapped in `onException ... (ignoringExceptions (removeFile tmpPath))`.
   - **Chunked stepping (`100` pages per step):**
     - Call `Raw.backupStep backup 100`.
     - On `Raw.BackupDone`: finish backup (`Raw.backupFinish`), close `dest` handle (`Raw.close`), open `tmpPath` via `sqlite-simple` (`bracket (open tmpPath) close checkIntegrity`) to verify `PRAGMA integrity_check(10)` returns `[Only "ok"]` (returning `Left (BackupIntegrityFailed reasons)` and removing `tmpPath` if not!), and only then `renameFile tmpPath destPath`.
     - On `Raw.BackupOK`: `threadDelay 10000` (10 ms yield so active HTMX writers are never starved) and recurse.
     - Catch `Raw.SQLError` with `Raw.ErrorBusy` or `Raw.ErrorLocked` during `backupStep`, sleep `50000` (50 ms) up to `100` retries (~5 s total), and return `Left (BackupFailed ...)` if still locked.
2. **`checkIntegrity :: Connection -> IO (Either [Text] ())`:**
   - Execute `query_ conn "PRAGMA integrity_check(10)" :: IO [Only Text]`; return `Right ()` iff `[Only "ok"]`, else `Left [r | Only r <- rows]`.
3. **`createTimestampedBackup :: Connection -> FilePath -> Text -> Int -> IO (Either BackupError FilePath)`:**
   - Given `sourceDbPath`, prefix (`"pre-migration"`, `"manual"`, or `"bucktracker"`), and `keepCount`:
     - Format UTC or local timestamp `<prefix>-<YYYYMMDD-HHMMSS>.db` inside `<takeDirectory sourceDbPath>/backups/` (if that exact filename already exists within the same second, append `-1`, `-2`, … so rapid back-to-back clicks never overwrite an existing backup).
     - Run `backupTo conn sourceDbPath destPath`; on `Right ()`, prune older `<prefix>-*.db` files in `<dbDir>/backups/` beyond the newest `keepCount` (sorted lexicographically descending), and return `Right destPath`.
4. **Three Concrete Wiring Points:**
   - **Auto-backup before migrations (`src/Db/Migrations.hs` + `src/Db/Pool.hs`):**
     - **CRITICAL Fresh-DB Trap to Avoid:** In `Db.Pool.createPool`, `PRAGMA journal_mode = WAL` writes a 4096-byte header to a brand-new `.db` file *before* `runMigrations` runs! Do **not** rely solely on `getFileSize dbPath > 0` after opening the pool, or every brand-new database and every unit test will create an empty `pre-migration-*.db` snapshot!
     - Instead: export `hasPendingUpgrade :: Connection -> IO Bool` from `Db.Migrations`, returning `True` **iff** `schema_migrations` already has **at least one** applied migration (`not (Set.null applied)`) **AND** at least one `.sql` migration file in `migrations/` is not yet in `applied`!
     - In `Db.Pool.createPool`: when `dbPath /= ":memory:"` and `hasPendingUpgrade conn` is `True`, call `createTimestampedBackup conn dbPath "pre-migration" 10` (throwing an explicit exception if the pre-migration backup fails, so a failing backup aborts schema upgrade safely before touching user data!) and then call `runMigrations conn`.
   - **CLI Subcommands (`app/Main.hs` via `System.Environment.getArgs`):**
     - `[]` → start Warp server as today.
     - `["--integrity-check"]` → run `bracket (createPool dbPath) closePool` (or `withConnection`), run `checkIntegrity`, print `"bucktracker: integrity_check OK"` and `exitSuccess` on `Right ()`, or print errors to `stderr` and `exitFailure` on `Left`. *(Automatically activates the waiting smoke test in `.github/workflows/ci.yml`!)*
     - `["--backup"]` → open pool/connection on `configDbPath config`, run `createTimestampedBackup conn dbPath "manual" 20`, print destination path, `exitSuccess` (or `stderr` + `exitFailure` on `Left`).
     - `["--backup", customDest]` → run `backupTo conn dbPath customDest`, print `customDest`, `exitSuccess` (or `stderr` + `exitFailure` on `Left`).
     - Unknown CLI flags → print concise usage to `stderr` and `exitFailure`.
   - **Web UI Trigger (`POST /accounts/backup` on `/accounts`):**
     - Add `appDbPath :: FilePath` to `AppEnv` (`src/Api/Monad.hs`, set to `configDbPath config` in `Main.hs` and `dir </> "test.db"` in `test/Api/Setup.hs`).
     - Add `Header "HX-Request" Text :> "accounts" :> "backup" :> Post '[HTML] (Html ())` to `AccountsApi` (`zero` user-supplied path parameters — eliminating path traversal by construction!) and a `csrfForm_ csrf` *"Create Backup"* button on `/accounts`.
     - Handler calls `createTimestampedBackup conn dbPath "bucktracker" 20` and re-renders `/accounts` with `successBanner (Just ("Backup created and verified: " <> Text.pack (takeFileName path)))` (or `withError` on `Left`).
5. **Required Tests (`test/Db/BackupSpec.hs`, `test/Db/MigrationsSpec.hs`, `test/Api/AccountsSpec.hs`):**
   - `Db.BackupSpec`: online backup round-trip, `checkIntegrity` `Right ()`, self-overwrite rejection (`BackupDestinationMatchesSource`), automatic parent-dir creation, collision-safe `createTimestampedBackup` + `pruneBackups` retention count.
   - `Db.MigrationsSpec` / `Db.PoolSpec`: fresh `createPool` creates **zero** `pre-migration-*.db` files, whereas opening `createPool` on a DB that has only `0001_initial.sql` applied **automatically** creates a verified `backups/pre-migration-*.db` snapshot before applying `0002_import_index_and_constraints.sql`!
   - `Api.AccountsSpec`: `POST /accounts/backup` returns `"Backup created and verified: bucktracker-"` and creates the verified `.db` file inside `<testDir>/backups/`.

---

## 4. Zero-Warning `-Werror` Build, Final `Db.*` Polish & CI Activation (`Batch 3` — Step 12)

### 4.1 Exact `-Werror` & Final Polish Checklist (`package.yaml`, `src/Db/*`, `test/*`)

1. **`-Wunused-packages` in `package.yaml`:**
   - Keep `base` and `text` in top-level `dependencies:` (`app/Main.hs` imports `Data.Text` as of `7ac07aa`!).
   - Move `time` **out** of top-level `dependencies:` into `library.dependencies` and `tests.bucktracker-test.dependencies` (`app/Main.hs` does not import `time`).
   - Remove unused `aeson`, `transformers`, and `warp` from `library.dependencies` (`warp` stays in `executables.bucktracker-exe.dependencies`).
2. **`-Worphans` across `src/Db/*` and `test/Domain/Gen.hs`:**
   - Add `{-# OPTIONS_GHC -Wno-orphans #-}` at the top of `src/Db/Field.hs` (whose module Haddock documents why centralizing scalar `FromField`/`ToField` instances there is deliberate) and `test/Domain/Gen.hs` (which defines `Arbitrary` instances for `Domain.*` types and is also compiled under `--ghc-options="-Werror"` during `stack test`!).
   - Eliminate or silence `-Worphans` in `src/Db/Account.hs`, `src/Db/Assignment.hs`, `src/Db/Category.hs`, and `src/Db/Transaction.hs` (preferably via private row types `AccountRow`, `AssignmentRow`, `CategoryGroupRow`, `CategoryRow`, `TransactionLineRow` matching `TransactionRow`, or `{-# OPTIONS_GHC -Wno-orphans #-}`).
3. **Remaining `src/Db/Transaction.hs` & `src/Db/Backup.hs` Polish (§1.2 + Windows case-insensitivity):**
   - **`src/Db/Transaction.hs`:**
     - Export `CorruptRow (..)` in the module export list.
     - Match `"categorized"` explicitly in `rowToTransaction` / batched assembly and throw `CorruptRow ("unknown transaction kind: " <> other)` on any unknown `trKind` instead of a wildcard `_ ->`.
     - Replace per-row `1 + N` `fetchLines` calls in `listTransactionsForAccount`, `listTransactionsInMonth`, and `listAllTransactions` with batched line loading via `Data.Map.Strict` (`containers` is already in `library.dependencies`): when zero returned `TransactionRow`s have `trKind == "categorized"`, skip querying `transaction_lines`; otherwise fetch lines in **one** query (`ORDER BY transaction_id, id`), group into `Map TransactionId (NonEmpty TransactionLine)`, and assemble in memory (throwing `CorruptRow` if a `"categorized"` row has no lines). Keep `getTransaction` working cleanly (either reusing the helper on `[row]` or single-row lookup).
     - Move `requireAccount` **inside** `withImmediateTransaction` in `insertSpending`, `insertTransfer`, `updateSpending`, and `updateTransfer` so precondition reads and row writes share the same `BEGIN IMMEDIATE` write lock.
   - **`src/Db/Backup.hs` (`isSelfOverwrite` on Windows):**
     - Replace `sourceDir == destDir && takeFileName sourceDbPath == takeFileName destPath` (`src/Db/Backup.hs:106`) with `System.FilePath.equalFilePath (sourceDir </> takeFileName sourceDbPath) (destDir </> takeFileName destPath)` so case-variant paths on Windows (e.g. `bucktracker.db` vs `BUCKTRACKER.DB`) are caught reliably.
4. **Test UTF-8 Helpers & `Domain.Gen` Boundary Coverage:**
   - Export shared UTF-8 `bodyContains :: String -> SResponse -> Bool` and `bodyContainsCI :: String -> SResponse -> Bool` (decoding via `Data.Text.Lazy.Encoding.decodeUtf8` rather than Latin-1 `BSL8.unpack`) from `test/Api/Setup.hs`, and remove the 5 duplicated `BSL8.unpack` helpers in `AccountsSpec`, `BudgetSpec`, `CategoriesSpec`, `SecuritySpec`, and `TransactionsSpec` (dropping unused `BSL8` imports where no longer needed!).
   - In `test/Domain/Gen.hs`:
     - Weight `genCents` with `frequency` so `zeroCents` and `±1` cent (`cents 1`, `cents (-1)`) are regularly sampled alongside `choose (-100000000, 100000000)`.
     - Update `genDayIn` to sample across the full calendar month (`1 .. gregorianMonthLength (fromIntegral (ymYear ym)) (ymMonth ym)`) so 29th (leap-year), 30th, and 31st month-end dates are exercised in QuickCheck properties.
5. **Verify Zero Warnings Locally & Flip CI:**
   - Confirm `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"` passes with **0 warnings and 0 failures**.
   - Carbon appends `--ghc-options="-Werror"` to `.github/workflows/ci.yml`, writes `docs/handoffs/2026-11-30-phase-02-track-b.md`, merges into `main`, and tags **`v0.1.0`**.

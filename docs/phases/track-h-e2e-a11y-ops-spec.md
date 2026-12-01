# Track H Engineering Specification — Browser E2E Testing, Accessibility, Observability & Container Ops

- **Date:** 2026-12-01
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Execute **after Storage Decoupling Level 2 (`DECOUPLE-04`–`08`)**, ahead of Track I (PostgreSQL & Multi-User SaaS). Corresponds to **Deployment Stage 1** in [`DECISIONS.md` §15](../../DECISIONS.md).

---

## 1. Track Goal & Architectural Rules

Before turning on multi-user PostgreSQL and public signups, Bucktracker needs:
1. Automated browser execution of `static/app.js` + HTMX + Alpine CSP (`Step H-1`).
2. Verified keyboard/screen-reader accessibility & mobile ergonomics (`Step H-2`).
3. Structured zero-PII JSON logging (`Logger` handle, `Step H-3`).
4. Production containerization (`SIGTERM`, `/healthz`, reverse-proxy origin/cookie config, Dockerfile + Caddy Compose + tested backup-restore drills, `Step H-4`).

**Non-negotiable rules:**
- **Zero JS build step for the app itself:** `static/` stays vendored vanilla JS + CSS; Playwright lives solely in a standalone `e2e/` test harness for CI verification, never compiled or bundled into `static/`.
- **Strict Zero-PII logging:** No payees, euro amounts, IBANs, XML/CSV payloads, cookies, or CSRF secrets in server logs.

---

## 2. Step H-1 — Headless Browser E2E Smoke Suite (Playwright in CI)

### 2.1 Scope (`e2e/`)

Create a lean Playwright suite (`e2e/package.json`, `e2e/playwright.config.ts`, `e2e/tests/smoke.spec.ts`) starting `bucktracker-exe` against an isolated temp DB (`BUCKTRACKER_DB_PATH` + random free `BUCKTRACKER_PORT`):

1. **Bootstrap & Onboarding:** Create Checking + Savings accounts, Category Group + Categories via UI forms.
2. **Transactions & Alpine `splitEditor` + Shortcuts:** Press `n`, add dynamic 2-line split, verify live `Unallocated` hits `0.00 ✓`, submit via HTMX, verify row renders without full reload.
3. **Inline Budget Cell (`inlineAssign`):** Click `Assigned` cell, enter `250.00`, press `Enter`, verify `#budget-content` updates Ready to Assign and Available.
4. **Live Reconciliation (`reconcileCalc`):** Clear transaction, verify `Difference` preview hits `0.00` live, reconcile, confirm `Edit`/`Delete` controls lock.
5. **Bank Import (`applyToSamePayee`):** Upload `test/fixtures/abn-amro/sample.tab`, click *"Apply to same payee"*, commit, re-upload and verify `ExactDuplicate` skip.
6. **Reports, Recurring & Forecast:** Visit `/reports`, `/recurring`, `/forecast`, confirm `<svg>` charts render with non-zero geometry.
7. **Strict Zero-Console/CSP Assertion:** Attach Playwright `page.on('console', ...)` and `page.on('pageerror', ...)` listeners failing the test on *any* uncaught JS error or CSP violation.

### 2.2 CI Integration (`.github/workflows/ci.yml`)

Add an `e2e` job on `ubuntu-latest` building `bucktracker-exe` once (`stack build`), installing Chromium, and running `npx playwright test`.

---

## 3. Step H-2 — Accessibility, Mobile Ergonomics & Lightweight PWA

1. **HTMX Focus & Announcement Discipline (`static/app.js`, `src/Api/Html.hs`):**
   - Preserve/restore logical focus on `htmx:afterSwap` (e.g. moving focus cleanly to an `.banner.error` or next actionable control instead of dropping focus to `<body>` after an `outerHTML` swap).
   - Ensure `errorBanner` (`role="alert"`) and `successBanner` (`role="status"`, `aria-live="polite"`) are announced reliably by screen readers.
2. **Keyboard & Semantic Audit:**
   - Verify keyboard-only operation for all `<details>` drawers, inline `/budget` editing, split-line add/remove buttons, `<label for=...>` associations, and contrast in both light and dark modes.
   - Verify no horizontal page overflow at `375px` mobile viewport (`.table-wrapper` horizontal scroll only).
3. **Optional Offline-Ready PWA Shell (`static/manifest.json`):**
   - Serve `/static/manifest.json` + `<link rel="manifest">` for mobile "Add to Home Screen" convenience alongside existing `NoMaxAge` static serving.

---

## 4. Step H-3 — Structured Zero-PII JSON Logging (`src/Infra/Log.hs`)

Per [`DECISIONS.md` §15.5](../../DECISIONS.md):

```haskell
data LogSeverity = LogInfo | LogWarn | LogError
  deriving stock (Eq, Ord, Show)

data Logger = Logger
  { logEvent :: LogSeverity -> Text -> [(Text, Value)] -> IO ()
  }

newStdoutJsonLogger :: IO Logger   -- thread-safe MVar-serialized single-line JSON to stdout
noopLogger :: Logger               -- zero-output logger for deterministic tests
```

- Attach `appLogger :: Logger` to `AppEnv` and `secLogger :: Logger` to `SecurityConfig`.
- Generate a per-request UUID `request_id` in `Api.Middleware`, emitting one completion log (`request_id`, `method`, `path` without sensitive query params if needed, `status`, `duration_ms`) and typed security/bug events:
  - `WARN`: `host_rejected`, `origin_rejected`, `sec_fetch_rejected`, `csrf_rejected`, `body_too_large`, `multipart_malformed`.
  - `ERROR`: `unhandled_exception` (logged from Warp's `setOnException` with `request_id` while client still receives generic `500`), `corrupt_row`, `backup_failed`, `migration_failed`, `db_busy_timeout`.
  - `INFO`: `server_started`, `server_stopping`, `migration_applied`, `backup_created`.
- **Automated Test (`test/Infra/LogSpec.hs`):** Trigger failed CSRF, malformed multipart, and mocked unhandled exception through a capture `Logger`, asserting valid JSON structure, expected event codes, and **absence** of payees, cookie values, or CSRF tokens in emitted log lines.

---

## 5. Step H-4 — Containerization, Reverse-Proxy Config & Automated Restore Drills

### 5.1 Application Runtime Seams (`src/Config.hs`, `src/Api/Middleware.hs`, `src/Api.hs`, `app/Main.hs`)

1. **`GET /healthz`:** Unauthenticated read-only check verifying `Store.Ledger` / DB liveness (`200 OK` JSON `{"status":"ok"}`, `503 Service Unavailable` on failure), bypassing CSRF and `Host` checks when configured for internal Docker/Caddy healthprobes (or honoring `Host`).
2. **`SIGTERM` Graceful Shutdown (`app/Main.hs`):** Wire Warp's `setInstallShutdownHandler` to catch both `SIGINT` and `SIGTERM` (`System.Posix.Signals` on Linux, `#ifdef` or `unix`/conditional compilation keeping Windows dev builds working cleanly), cleanly closing Warp and running `closePool` (`wal_checkpoint(TRUNCATE)`).
3. **Configurable Origin & Cookie Security (`src/Config.hs`, `src/Api/Middleware.hs`):**
   - `BUCKTRACKER_BIND_HOST` (default `127.0.0.1`; container sets `0.0.0.0` behind Caddy's internal Docker bridge).
   - `BUCKTRACKER_PUBLIC_ORIGIN` (optional, e.g. `https://budget.example.com`, expanding `Host`/`Origin` allowlist alongside localhost dev).
   - `BUCKTRACKER_SECURE_COOKIES` (`true`/`false`, default `false` on localhost HTTP, `true` behind Caddy TLS).

### 5.2 Docker & Caddy Assets (`Dockerfile`, `docker-compose.yml`, `deploy/Caddyfile`, `scripts/`)

- **Multi-stage `Dockerfile`:** Haskell builder stage (`haskell:9.10` / Stack) → minimal `debian:bookworm-slim` runtime containing only `bucktracker-exe` + `static/` + `migrations/` (resolved via `bucktracker_datadir`), running as non-root `bucktracker` user with `HEALTHCHECK`.
- **`docker-compose.yml` + `deploy/Caddyfile` (Stage 1 Single-User):**
  - `caddy` (ports `80`/`443`, automatic Let's Encrypt TLS, security headers/rate limiting, Basic Auth or Tailscale gate for Stage 1 single-user dogfooding) → private internal network → `bucktracker` (`read_only: true`, `tmpfs: /tmp`, `cap_drop: [ALL]`, persistent `/var/lib/bucktracker` volume).
- **Automated Backup Restore Drill (`scripts/verify-backup-restore.sh` or Haskell CLI `--verify-backup`):** Takes a live backup, copies to an isolated scratch dir, runs `PRAGMA integrity_check` + `PRAGMA foreign_key_check` + domain SQL invariant queries (from `docs/RUNBOOK.md` §3.2), and boots `--integrity-check` against the restored copy in CI.

---

## 6. Acceptance Criteria

- [ ] Playwright E2E suite passes headlessly on CI with zero console/CSP errors across all core journeys.
- [ ] Post-swap HTMX focus management and `aria-live` announcements verified; no mobile horizontal overflow.
- [ ] Structured JSON logger logs `WARN`/`ERROR`/`INFO` events with `request_id` and zero PII/secrets.
- [ ] `Dockerfile` builds cleanly, responds `200` on `GET /healthz`, shuts down cleanly on `SIGTERM`, and automated backup-restore drill passes in CI.

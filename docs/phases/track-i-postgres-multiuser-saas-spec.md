# Track I Engineering Specification — PostgreSQL (`hasql`), Multi-User Auth & Public SaaS Readiness

- **Date:** 2026-12-01
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Final track — execute **only after Tracks F, G, H and Storage Decoupling Level 2 (`DECOUPLE-04`–`08`)** are complete on `main`. Implements **Deployment Stages 2 & 3** from [`DECISIONS.md` §15](../../DECISIONS.md).
- **Prerequisite:** [`storage-decoupling-level2-spec.md`](storage-decoupling-level2-spec.md) (`Store.Ledger.LedgerStore`).

---

## 1. Track Goal & Hard Security Bar

Turn Bucktracker from a single-user local tracker into a **self-hosted public multi-user SaaS** running on Ubuntu + Docker Compose (`Caddy` + `bucktracker` + `postgres:17`), while keeping single-user local SQLite working cleanly as a first-class mode.

Because Track I holds financial data for multiple unrelated users on the public internet:
- **Zero ORM magic:** All PostgreSQL queries use explicit, readable SQL executed via **`hasql`** (`hasql-pool`, `hasql-transaction`, binary wire protocol + strict nullability encoders/decoders; complex SQL optionally kept in `.sql` data-files via `Paths_bucktracker`).
- **Schema-enforced tenant isolation:** Every multi-user table carries `ledger_id NOT NULL`, **composite foreign keys** `(ledger_id, ...)` (so cross-tenant joins/inserts fail at the database constraint layer even if Haskell code has a bug), and optional Row-Level Security (RLS).
- **Zero-PII logs & zero pre-hijacking auth bugs:** Enforce strict `users` / `user_identities` / `ledgers` / `sessions` separation and immutable Google `sub` claims.

---

## 2. Step I-1 — PostgreSQL Backend via `hasql` (`src/Db/Postgres/*`, `migrations/postgres/`)

### 2.1 Dialect-Native Migrations (`migrations/postgres/`)

- Keep `migrations/sqlite/` untouched for SQLite users. Create `migrations/postgres/0001_initial.sql` (tracked in Postgres `schema_migrations` inside `SERIALIZABLE` advisory-locked startup runner):
  - `BIGINT GENERATED ALWAYS AS IDENTITY` primary keys (mapping cleanly to existing `Int64` newtype IDs).
  - `TIMESTAMPTZ NOT NULL DEFAULT now()` for `created_at` / `archived_at`.
  - Native `CHECK` constraints + exclusion/trigger invariants replacing SQLite-specific trigger workarounds (`0005`), plus `ledgers(id)` foreign-key scoping on all tenant tables (`accounts`, `category_groups`, `categories`, `transactions`, `transaction_lines`, `transfers`, `assignments`, `recurring_rules`, `forecast_scenarios`, `payee_rules`) via composite FKs `(ledger_id, id)`.

### 2.2 `hasql` Store Implementation (`src/Db/Postgres/`)

- Implement `mkPostgresLedgerStore :: Hasql.Pool.Pool -> LedgerId -> LedgerStore` fulfilling **every** sub-store in `Store.Ledger`:
  - `Db.Postgres.Pool`, `Db.Postgres.Migrations`, `Db.Postgres.SqlLoader` (optional loader for `.sql` query files packaged in Cabal `data-files`), and per-domain query/statement modules (`Db.Postgres.{Account,Category,Transaction,Budget,Import,Recurring,Forecast,PayeeRule}`).
  - Multi-step atomic writes (`commitImportBatch`, `applyFundingPlan`, `reconcileIfMatches`, `archiveAccountIfClean`, `archiveGroupIfEmpty`, `archiveIfZero`, `setAssignmentIfActive`) run inside `Hasql.Transaction.Sessions.transaction Hasql.Transaction.Sessions.Serializable Hasql.Transaction.Sessions.Write`.
- **Shared Contract Verification:** Execute `DECOUPLE-08`'s `ledgerContractSpec` against an ephemeral test PostgreSQL instance (Docker / CI `postgres:17` service) alongside `SqliteStore` to prove identical ledger/rollover/import/archive invariants.

---

## 3. Step I-2 — Unified Multi-User Auth, Google OIDC & Per-Session CSRF

### 3.1 Auth & Tenancy Schema (`migrations/postgres/0002_auth_and_sessions.sql`)

```sql
CREATE TABLE users (
  id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  display_name TEXT NOT NULL CHECK (length(trim(display_name)) > 0 AND length(display_name) <= 80),
  email TEXT NOT NULL UNIQUE,
  email_verified_at TIMESTAMPTZ,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE user_identities (
  id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  user_id BIGINT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  provider TEXT NOT NULL CHECK (provider IN ('password', 'google')),
  provider_subject TEXT NOT NULL, -- Google immutable `sub`, or normalized email
  password_hash TEXT,             -- Argon2id PHC string (NULL for google)
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  UNIQUE (provider, provider_subject),
  CHECK (
    (provider = 'password' AND password_hash IS NOT NULL) OR
    (provider = 'google'   AND password_hash IS NULL)
  )
);

CREATE TABLE ledgers (
  id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  name TEXT NOT NULL CHECK (length(trim(name)) > 0 AND length(name) <= 80),
  currency_code TEXT NOT NULL DEFAULT 'EUR' CHECK (currency_code IN ('EUR', 'USD', 'GBP')),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE ledger_members (
  ledger_id BIGINT NOT NULL REFERENCES ledgers(id) ON DELETE CASCADE,
  user_id BIGINT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  role TEXT NOT NULL CHECK (role IN ('owner', 'member')),
  PRIMARY KEY (ledger_id, user_id)
);

CREATE TABLE sessions (
  token_hash BYTEA PRIMARY KEY, -- SHA-256 of 256-bit OS-CSPRNG cookie secret
  user_id BIGINT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  active_ledger_id BIGINT NOT NULL REFERENCES ledgers(id) ON DELETE CASCADE,
  csrf_secret BYTEA NOT NULL,   -- 256-bit per-session CSRF token
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  expires_at TIMESTAMPTZ NOT NULL,
  last_seen_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
```

### 3.2 Authentication Flows (`src/Api/Auth.hs`, `src/Api/Middleware.hs`)

1. **Dual-Mode Auth Bootstrap (`Config.AuthMode`):**
   - `LocalSingleUser`: preserves existing zero-login `127.0.0.1` experience with SQLite.
   - `MultiUserAuth`: mounts `/login`, `/signup`, `/logout`, `/auth/google/start`, `/auth/google/callback`, `/forgot-password`, `/reset-password`, `/verify-email`, and requires an authenticated valid session on all ledger routes.
2. **Google OIDC (`GET /auth/google/start` & `GET /auth/google/callback`):**
   - Standard Authorization Code flow + **PKCE (`S256`)** + CSPRNG **`state`** + **`nonce`** stored in a short-lived `HttpOnly; Secure; SameSite=Lax` cookie (`5 min` TTL).
   - Server-to-server token exchange via `http-client-tls`, verifying ID token / userinfo (`iss`, `aud`, `exp`, `nonce`, `email_verified = true`), and keying identity strictly on Google's immutable **`sub`** claim (`provider = 'google'`).
   - **Pre-hijacking defense:** Never auto-link a Google login into an existing unverified `'password'` account sharing the same email; require explicit verification or explicit authenticated linking in `/settings`.
3. **Home-Rolled Email + Password (`password` library, Argon2id):**
   - Enforce minimum length (`>= 12` chars, max `128`), Argon2id hashing + verification, generic non-enumerating responses on login/forgot-password, and immediate session rotation on login/password change (`DELETE` old session, issue new `bt_session` cookie with `HttpOnly; Secure; SameSite=Lax`).
4. **Per-Session CSRF:**
   - Middleware resolves `(session.active_ledger_id, session.csrf_secret)` from `bt_session` cookie (via `LedgerStore` / auth store) and verifies `X-CSRF-Token` / `_csrf` against `session.csrf_secret` (instead of a global boot-wide secret).
   - Automatically inserts a default `"Personal Budget"` `ledgers` row + `'owner'` `ledger_members` row upon new user creation inside one serializable transaction.

---

## 4. Step I-3 — Transactional Email Handle, Invite Gate & Per-Ledger Currency

1. **Email Handle (`src/Infra/Email.hs`):**
   - Pure handle `data EmailSender = EmailSender { sendEmail :: EmailMessage -> IO (Either Text ()) }`, with `noopEmailSender` / `inMemoryEmailSender` for tests and a lightweight HTTPS API (Brevo/Resend) or SMTP sender in production.
   - Powers email verification tokens, single-use time-limited password reset tokens (`SHA-256` hashed in `auth_tokens` table, `15 min` TTL), and security alerts (new password set / Google linked / account deletion).
2. **Controlled Beta Gate (`BUCKTRACKER_SIGNUP_MODE=closed|invite|open`):**
   - Optional invite codes table (`invite_codes`) so you can invite friends/testers cleanly before flipping `open` to the public internet.
3. **Per-Ledger Currency Formatting (`ledgers.currency_code`):**
   - Single currency per ledger (`EUR`, `USD`, `GBP`) stored as integer minor units (`Cents` / `Int64`) — purely formatting symbol/prefix (`€`, `$`, `£`) in `Api.View.*` and `Domain.Money`, avoiding cross-currency FX state while opening SaaS outside the Eurozone.

---

## 5. Step I-4 — Public SaaS Hardening, Quotas, GDPR & Stage 3 Compose

1. **Rate Limiting & Upload Concurrency Caps:**
   - Caddy rate limits + app-level token bucket / Postgres or in-memory IP limiter on `/login`, `/signup`, `/forgot-password`, and `/auth/google/*`.
   - Semaphore/concurrency bound on `/import/preview` and `/import/commit` so concurrent `10 MiB` multipart uploads cannot exhaust container RAM.
2. **Per-Ledger Resource Quotas (Configurable):**
   - Sensible ceilings per ledger (e.g., max accounts, categories, transactions, recurring rules, scenarios) checked cleanly with friendly `400` errors before runaway abuse fills disk.
3. **GDPR Compliance & Zero-Banner Cookies (`/privacy`, `/terms`, `/settings`):**
   - Keep cookies 100% strictly necessary (`bt_session`, OIDC handshake cookie — zero analytics/tracking cookies, avoiding cookie banners).
   - **Self-service Export:** Reuse Track G's `/export/ledger.{csv,json}` scoped strictly to the authenticated `active_ledger_id`.
   - **Self-service Hard Delete:** Password/re-auth confirmation endpoint deleting the `user` + sole-owned `ledger` (`ON DELETE CASCADE`) and invalidating all sessions cleanly, emitting a zero-PII `INFO account_deleted` audit event.
4. **Stage 3 Docker Compose & Encrypted Off-Box Backups:**
   - Extend `docker-compose.yml` with private `postgres:17` (`healthcheck`, `PGDATA` volume, tuned `work_mem`/`shared_buffers`) and cron `pg_dump | age -r <pubkey>` off-box backup script verified by automated restore tests.

---

## 6. Acceptance Criteria

- [ ] `Db.Postgres` (`hasql`) passes 100% of `ledgerContractSpec` with zero `Database.SQLite.*` dependencies and zero TemplateHaskell.
- [ ] Cross-tenant access tests confirm User A cannot read, edit, transfer into, assign, export, or delete any entity belonging to User B (including SQL-level composite FK verification).
- [ ] Google OIDC validates PKCE, `state`, `nonce`, and `sub` cleanly; Argon2id login rotates session + CSRF secret and resists account-pre-hijacking.
- [ ] Rate limits, self-service export, and `ON DELETE CASCADE` account deletion verified by integration tests; SQLite local mode continues passing 100% unchanged.

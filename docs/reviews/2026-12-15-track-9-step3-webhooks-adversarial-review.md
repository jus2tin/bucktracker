# Adversarial Review — Track 9 Step `API-3` (Outgoing Signed Webhooks, `6e428ed`)

- **Branch:** `feat/track-9-step3-signed-webhooks`
- **Commit Reviewed:** `6e428ed` (`feat(track-9): Step API-3 outgoing HMAC-SHA256 signed webhooks`)
- **Reviewer:** Carbon (Architect)
- **Date:** 2026-12-15
- **Verdict:** **PASS** (after follow-up fix `acc41d4`; initial `6e428ed` was `CHANGES REQUESTED`)

---

## Executive Summary

The overall Step `API-3` architecture is clean and well-structured: `Domain.Webhook` stays 100% pure with an RFC 4231-verified HMAC-SHA256 implementation and sealed `Webhook` (`HasField` + `WebhookFields`); `Db.Webhook` uses `withWriteTxE`; `Infra.Webhook` isolates concurrency behind `WebhookDispatcher` + `TBQueue` + `withAsync` + `tryAny`; `Api.{Transactions,Import,V1}` emit events strictly after commit; and `/settings/webhooks` enforces CSRF and display-once secrets.

However, **three concrete security/correctness issues block merge**:

1. **`API3-01` [HIGH — SSRF Redirect Bypass]:** `Infra.Webhook.productionWebhookSender` leaves `http-client`'s default `redirectCount = 10`, allowing a registered `https://...` URL to `302` redirect to `http://169.254.169.254/...` (or any internal `http://` host), bypassing `validateWebhookUrl` and leaking the signed payload.
2. **`API3-02` [MEDIUM — 1s Artificial Delay on First Attempt]:** `deliverToWebhook` sleeps `delayMicros` *before* every attempt with `productionBackoffDelaysMicros = [1_000_000, 5_000_000, 30_000_000]`, forcing every healthy first delivery to wait 1 full second (and performing 2 retries instead of 1 initial immediate attempt + retries).
3. **`API3-03` [MEDIUM — `validateWebhookUrl` Authority/Whitespace Gaps]:** `validateWebhookUrl` accepts embedded spaces (`"https://example.com/has space"`), empty-host HTTPS URLs (`"https:///etc/passwd"`), and userinfo credentials (`"https://user:pass@example.com/hook"`).

---

## Tickets

### `API3-01` [HIGH] — Disable HTTP redirects (`redirectCount = 0`) in `Infra.Webhook.productionWebhookSender`

- **Location:** [`src/Infra/Webhook.hs#L105-L116`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Infra/Webhook.hs#L105-L116)
- **Failure Mechanic:** `Network.HTTP.Client.parseRequest` defaults to `redirectCount = 10`. A registered `https://...` webhook that returns `302 Found` with `Location: http://169.254.169.254/latest/meta-data` causes `httpLbs` to follow the redirect automatically, defeating `validateWebhookUrl`'s SSRF gate and forwarding the signed webhook payload to an unvalidated host.
- **Required Fix:**
  1. Set `redirectCount = 0` on the `Request` in `productionWebhookSender` (extracting a pure `configureWebhookRequest :: [Header] -> LBS.ByteString -> Request -> Request` helper so the request configuration is directly unit-testable without network I/O).
  2. Add a concrete test in `test/Infra/WebhookSpec.hs` building a `Request` via `parseRequest "https://example.com/hook"` + `configureWebhookRequest` and asserting `redirectCount req == 0`, `method req == "POST"`, and `responseTimeout req == responseTimeoutMicro 5_000_000`.
- **Acceptance Criteria:**
  - [ ] `productionWebhookSender` sets `redirectCount = 0`.
  - [ ] `Infra.WebhookSpec` asserts `redirectCount req == 0` on the configured `Request`.

---

### `API3-02` [MEDIUM] — Deliver first webhook attempt immediately (no 1s pre-sleep)

- **Location:** [`src/Infra/Webhook.hs#L118-L154`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Infra/Webhook.hs#L118-L154)
- **Failure Mechanic:** `productionBackoffDelaysMicros = [1_000_000, 5_000_000, 30_000_000]` coupled with `threadDelay delayMicros` *before* `sender` sleeps 1 second before the very first attempt on every healthy webhook delivery.
- **Required Fix:**
  1. Change `productionBackoffDelaysMicros` to `[0, 1_000_000, 5_000_000, 30_000_000]` (immediate first attempt + 3 retries at `1s`, `5s`, `30s` per spec §4), and guard `when (delayMicros > 0) (threadDelay delayMicros)`.
  2. Add a unit assertion in `test/Infra/WebhookSpec.hs` checking `head` / pattern-match of `productionBackoffDelaysMicros == [0, 1_000_000, 5_000_000, 30_000_000]` (initial attempt is `0` µs, followed by 3 retries).
- **Acceptance Criteria:**
  - [ ] First delivery attempt executes with `0` µs delay; retries sleep `1s`, `5s`, `30s` (total 4 attempts = 1 initial + 3 retries).
  - [ ] `Infra.WebhookSpec` asserts the exact production backoff schedule.

---

### `API3-03` [MEDIUM] — Tighten `validateWebhookUrl` against embedded whitespace, empty HTTPS hosts, and userinfo (`@`)

- **Location:** [`src/Domain/Webhook.hs#L157-L185`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Domain/Webhook.hs#L157-L185)
- **Failure Mechanic:** `isHttps` only checks `not (Text.null rest)` after `"https://"`, allowing `"https:///etc/passwd"`, `"https://example.com/has space"`, and `"https://user:pass@example.com/hook"` (userinfo `@` is also a classic URL-parser confusion vector).
- **Required Fix:**
  1. In `validateWebhookUrl`:
     - Reject any whitespace (`Text.any isSpace stripped`).
     - For `https://`, extract the authority (`Text.takeWhile (/= '/') rest`) and require it to be non-empty, not contain `'@'`, and not start with `'.'` or `':'`.
  2. Add negative tests in `test/Domain/WebhookSpec.hs` for `"https:///etc/passwd"`, `"https://example.com/has space"`, and `"https://user:pass@example.com/hook"`.
- **Acceptance Criteria:**
  - [ ] All three malformed URLs return `Left InvalidWebhookUrl`.
  - [ ] `stack test --fast`, `hlint src/ app/ test/`, and `stack bench --no-run-benchmarks --fast` all pass clean.

---

## Re-Review (`acc41d4`) — PASS

Verified against `acc41d4` (`fix(track-9): address adversarial review API3-01/02/03 on signed webhooks`):

- **`API3-01` RESOLVED:** [`src/Infra/Webhook.hs`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Infra/Webhook.hs) extracts `configureWebhookRequest` setting `redirectCount = 0`, `method = "POST"`, and `responseTimeout = responseTimeoutMicro 5_000_000`, used by `productionWebhookSender` and asserted directly in `test/Infra/WebhookSpec.hs`.
- **`API3-02` RESOLVED:** `productionBackoffDelaysMicros` is now `[0, 1_000_000, 5_000_000, 30_000_000]` (immediate first attempt + 3 retries at `1s`, `5s`, `30s`) with `when (delayMicros > 0) (threadDelay delayMicros)`, asserted in `test/Infra/WebhookSpec.hs`.
- **`API3-03` RESOLVED:** [`src/Domain/Webhook.hs`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Domain/Webhook.hs) rejects embedded whitespace, empty/dot/colon-leading HTTPS authorities, and `'@'` userinfo credentials (`isValidHttpsAuthority`), backed by 3 new regression tests in `test/Domain/WebhookSpec.hs` with Red→Green confirmation.
- **Verification:** `1,528/1,528` tests passing, `hlint src/ app/ test/` clean, `stack bench --no-run-benchmarks --fast` clean.

**Ready for Product Owner sign-off, Track 9 completion doc sync, merge to `main`, and push.**

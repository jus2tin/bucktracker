# Handoff — Track 9 Step `API-3` (Outgoing Signed Webhooks) & Track 9 Complete

- **Date:** 2026-12-15
- **Merged Branch:** `feat/track-9-step3-signed-webhooks`
- **Commits:** `6e428ed` (Step `API-3` implementation), `acc41d4` (`API3-01`..`03` review fixes)
- **Review Record:** [`docs/reviews/2026-12-15-track-9-step3-webhooks-adversarial-review.md`](../reviews/2026-12-15-track-9-step3-webhooks-adversarial-review.md) (**PASS**)
- **Verification Gate:** `1,528` passing tests (`0` failures), `hlint src/ app/ test/` (`No hints`), `stack bench --no-run-benchmarks --fast` clean.

---

## What Shipped in Step `API-3`

1. **Pure Domain (`src/Domain/Webhook.hs`, `src/Domain/Id.hs`, `src/Domain/Error.hs`):**
   - Added `WebhookId` (`IdKey`, `AsPositiveId` in `Db.Field` and `Api.Form`), `WebhookEventType` (`TextEnum` verified via `textEnumLaws` in `Domain.CodecSpec`), sealed `Webhook` + `WebhookFields`, RFC 4231-verified `signWebhookPayload`, and `WebhookEvent` sum type.
   - SSRF-safe `validateWebhookUrl` allowing only `https://` or loopback `http://127.0.0.1` / `http://localhost`, rejecting non-loopback `http://`, embedded whitespace, empty/dot/colon-leading HTTPS hosts, `'@'` userinfo credentials (`API3-03`), control chars, and `> 500` chars.
2. **Persistence & Non-Blocking Delivery Worker (`src/Db/Webhook.hs`, `src/Infra/Webhook.hs`, `app/Main.hs`):**
   - Added `Db.Webhook` (`listWebhooks`, `listEnabledWebhooksForEvent`, `insertWebhook` in `withWriteTxE`, `setWebhookEnabled`, `deleteWebhook`) over the existing `webhooks` table (`migrations/0002_api_tokens_and_webhooks.sql`).
   - Added `Infra.Webhook` (`WebhookDispatcher`, `noopWebhookDispatcher`, bounded `stm` `TBQueue` capacity 256 with non-blocking drop-on-full, bracketed `async` `withWebhookWorker` in `app/Main.hs`, `configureWebhookRequest` setting `redirectCount = 0` + `5s` timeout closing `302` SSRF redirects per `API3-01`, immediate-first `[0, 1s, 5s, 30s]` backoff per `API3-02`, and `tryAny` isolation).
3. **Event Hooks & `/settings/webhooks` UI (`src/Api/{Monad,Transactions,Import,V1,Settings,View/Settings}.hs`):**
   - Wired post-commit `emitWebhookEvent` into inflow, spending (overspent check), and import-sync handlers.
   - Added CSRF-protected `/settings/webhooks` create (display-once 64-hex CSPRNG secret), toggle, and delete controls.

---

## Track 9 Summary (Complete — `1,528` Tests)

All four steps of [`docs/phases/track-api-json-plugins-spec.md`](../phases/track-api-json-plugins-spec.md) are now merged on `main`:
- **`API-2`:** `/api/v1/*`, OpenAPI 3.1 (`autodocodec-openapi3`), scoped `bt_pat_` Bearer PATs, `/settings/tokens` (`f539097`).
- **`API-1`:** `PageResponse a` (`ToHtml` + `ToJSON`, zero `OVERLAPPING`), `422` `UVerb` + HTMX `responseHandling` (`7aec572`).
- **`API-4`:** Zero-dep `bucktracker-exe --mcp` stdio JSON-RPC server with `McpReadOnly`/`McpAllowWrites` (`5cd2946`).
- **`API-3`:** Outgoing HMAC-SHA256 signed webhooks, SSRF/redirect guards, bounded `TBQueue` + `withAsync` worker, `/settings/webhooks` (this handoff).

## Next Up

- **Track 10:** Storage Decoupling Level 2 (`Store.Ledger.LedgerStore`, [`docs/phases/storage-decoupling-level2-spec.md`](../phases/storage-decoupling-level2-spec.md)) — or the deferred post-Track-9 `TypeFamilies` design pass (`docs/ROADMAP.md`).

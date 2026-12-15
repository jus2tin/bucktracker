# Handoff — Track 9 Step `API-1` (`PageResponse a` Content Negotiation & `422` `UVerb`)

- **Date:** 2026-12-15
- **Merged Branch:** `feat/track-9-step1-content-negotiation-and-uverb-422`
- **Commits:** `df8829d` (Step `API-1` implementation), `4fb62bf` (`API1-01` & `API1-02` review fixes)
- **Review Record:** [`docs/reviews/2026-12-15-track-9-step1-adversarial-review.md`](../reviews/2026-12-15-track-9-step1-adversarial-review.md) (**PASS**)
- **Verification Gate:** `1,453` passing tests (`0` failures), `hlint src/ app/ test/` (`No hints`), `stack bench --no-run-benchmarks --fast` clean.

---

## What Shipped

1. **`Api.Response` (`PageResponse a` Envelope):**
   - Added [`src/Api/Response.hs`](../../src/Api/Response.hs) defining `PageResponse a`, `RenderHtmlPage`, `RenderMode` (`FullPage | HxFragment | HxStripOnly | HxQuickAdd`), `FlashBanner`, `PageOutcome`, and `respondOutcome`.
   - Implements `Lucid.ToHtml (PageResponse a)` via `Lucid.Base.relaxHtmlT` (hooking directly into `servant-lucid`'s standard `ToHtml a => MimeRender HTML a` with **zero `{-# OVERLAPPING #-}` pragmas**, `API1-01`) and `Data.Aeson.ToJSON (PageResponse a)` (strictly omitting `csrf` and `renderMode` from JSON responses).
2. **`HTML`+`JSON` Content Negotiation & Honest `422` `UVerb` Validation Errors:**
   - Converted `/budget`, `/transactions`, `/reports`, `/accounts`, and `GET /recurring` to `Get '[HTML, JSON] (PageResponse ...)`.
   - Converted `/budget`, `/transactions`, and `/accounts` mutating routes to `UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse a), WithStatus 422 (PageResponse a)]`, with explicit `servant` dependency in `package.yaml` and HTMX `responseHandling` in `Api.Html` so `422` fragments swap in place.
   - Kept `/recurring` `POST` mutations on `303` PRG / `400`/`404` HTML-only per Product Owner decision so browser F5 refresh never duplicates rules.
   - Moved shared `Domain -> DTO` helpers (`toAccountDto`, `toTransactionDto`, `toMonthlyBudgetDto`, `toNetWorthPointDto`, `toCashFlowMonthDto`, `toCategorySpendingDto`) into `Api.V1.Dto` so `/api/v1/*` and `PageResponse` share one implementation.
3. **`API-2` Polish & Envelope Test Gate:**
   - `Api.V1`: blank/whitespace `idempotencyKey` is treated as absent; `importSyncHandler`'s `resolveAccount` matches active accounts only.
   - Added `expectJsonEnvelope` in `test/Api/Setup.hs` (`API1-02`) verifying exact HTTP status, `Content-Type: application/json`, valid `Aeson.Object` decode, `"data"`/`"accountsStrip"`/`"flash"` present, and `"csrf"`/`"renderMode"` absent across all five converted page specs.

---

## Next Up

- **Track 9 Step `API-3`:** Outgoing HMAC-SHA256 signed webhooks (`webhooks` table already created in `migrations/0002_api_tokens_and_webhooks.sql`), background delivery queue, SSRF guard, and `/settings/webhooks` UI — or **Step `API-4`**: `bucktracker-exe --mcp` stdio JSON-RPC server.

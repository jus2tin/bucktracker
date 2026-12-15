# Handoff — Track 9 Step `API-4` (`bucktracker-exe --mcp` Stdio Server)

- **Date:** 2026-12-15
- **Merged Branch:** `feat/track-9-step4-mcp-stdio-server`
- **Commit:** `9b460a5` (`feat(track-9): Step API-4 bucktracker-exe --mcp stdio JSON-RPC server`)
- **Review Record:** [`docs/reviews/2026-12-15-track-9-step4-mcp-adversarial-review.md`](../reviews/2026-12-15-track-9-step4-mcp-adversarial-review.md) (**PASS**)
- **Verification Gate:** `1,478` passing tests (`0` failures), `hlint src/ app/ test/` (`No hints`), `stack bench --no-run-benchmarks --fast` clean, zero new dependencies.

---

## What Shipped

1. **CLI & Stdio Process Lifecycle (`src/Cli.hs`, `app/Main.hs`):**
   - Added `McpWriteMode = McpReadOnly | McpAllowWrites` and `McpServer McpWriteMode` (`--mcp`, optional `--allow-writes`, rejecting bare `--allow-writes`).
   - Wired `runMcpServer` in `app/Main.hs` inside `bracket (createPool ...) closePool` without starting Warp, enforcing UTF-8 + `LineBuffering` on `stdin`/`stdout` and logging startup notes strictly to `stderr`.
2. **Zero-Dep MCP Server (`src/Api/Mcp.hs`):**
   - Exposed `handleRpcLine` (pure-ish testable core) and `runMcpStdio` (newline-delimited JSON-RPC 2.0 loop over `stdin`/`stdout`), supporting `initialize`, `notifications/initialized`, `ping`, `tools/list`, and `tools/call`.
   - **4 Read Tools (always enabled, zero mutation):** `get_budget_snapshot`, `query_transactions`, `get_spending_trends`, and read-only `simulate_forecast` (in-memory ad-hoc `ForecastScenario`, never writing to SQLite).
   - **3 Guarded Write Tools (`McpAllowWrites` only; absent and `-32602` under `McpReadOnly`):** `record_quick_expense` (strictly `Uncleared`), `propose_payee_categorization_rule` (`Db.PayeeRule.insertPayeeRule`), and `cover_overspent_envelope` (atomic `Db.Assignment.moveAssignment` preserving Invariant 1).
3. **Tests (`test/Api/McpSpec.hs`, `test/CliSpec.hs`):**
   - 25 new concrete tests covering lifecycle, `tools/list` counts, read-tool math, read-only zero-row write rejection, persisted-DB assertions for all 3 write tools, and CLI parsing, plus a verified Red→Green `Uncleared` → `Cleared` mutation spot-check.

---

## Next Up

- **Track 9 Step `API-3` (Final Track 9 Step):** Outgoing HMAC-SHA256 signed webhooks (`webhooks` table already in `migrations/0002_api_tokens_and_webhooks.sql`), bounded `TBQueue` + `Async` delivery worker, SSRF URL guard, and `/settings/webhooks` UI.

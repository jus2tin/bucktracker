# Adversarial Review — Track 9 Step `API-4` (`bucktracker-exe --mcp`, `9b460a5`)

- **Branch:** `feat/track-9-step4-mcp-stdio-server`
- **Commit Reviewed:** `9b460a5` (`feat(track-9): Step API-4 bucktracker-exe --mcp stdio JSON-RPC server`)
- **Reviewer:** Carbon (Architect)
- **Date:** 2026-12-15
- **Verdict:** **PASS** (0 Critical, 0 High, 0 Medium, 2 Non-Blocking Low Notes)

---

## Executive Summary

Commit `9b460a5` delivers a clean, zero-new-dependency stdio MCP server (`bucktracker-exe --mcp`, with opt-in `--allow-writes`) that reuses Bucktracker's existing `Db.*`, `Domain.*`, and `Api.V1.Dto` paths without introducing parallel business logic:

- **CLI & Process Boundary (`src/Cli.hs`, `app/Main.hs`):** `McpWriteMode` (`McpReadOnly | McpAllowWrites`) eliminates boolean blindness; `--allow-writes` is scoped strictly inside the `--mcp` parser alternative so a bare `--allow-writes` fails to parse; `runMcpServer` runs inside a single `bracket (createPool ...) closePool` without starting Warp, forces UTF-8 + `LineBuffering`, and writes startup messages strictly to `stderr`.
- **Write-Mode Safety (`src/Api/Mcp.hs`):** Under `McpReadOnly` (default), write tools are absent from `toolSpecsFor`, so both `tools/list` and `tools/call` reject them identically to unknown tools (`-32602`) with zero SQLite mutation. Under `McpAllowWrites`, `record_quick_expense` hardcodes `Uncleared` (never `Cleared`/`Reconciled`), `propose_payee_categorization_rule` delegates to `Db.PayeeRule.insertPayeeRule`, and `cover_overspent_envelope` delegates to atomic `Db.Assignment.moveAssignment` (preserving Invariant 1).
- **Read-Only Simulation (`simulate_forecast`):** Reads `Db.Forecast.loadForecastSnapshot` directly (never `ensureBaselineScenario`) and constructs an in-memory ad-hoc `ForecastScenario` so read-only what-if queries never write to SQLite.
- **Test Quality (`test/Api/McpSpec.hs`, `test/CliSpec.hs`):** All 25 new tests (`1,478` total) make concrete numeric and persisted-SQLite assertions (including read-only zero-row guards and a verified Red→Green `Uncleared` → `Cleared` mutation spot-check); zero tautological tests.

---

## Non-Blocking Notes (Future Polish)

1. **`API4-N1` [LOW — Resilience]:** [`src/Api/Mcp.hs#L190-L195`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Api/Mcp.hs#L190-L195) does not wrap `spec.toolHandler argsObj pool` in `Control.Exception.Safe.tryAny`, so an unexpected runtime `SQLError` (e.g. `SQLITE_BUSY` past 5s) would terminate the stdio loop rather than returning JSON-RPC `-32603 Internal error`. Safe to fold into a future polish pass.
2. **`API4-N2` [LOW — Edge Case]:** [`src/Api/Mcp.hs#L478`](file:///c:/Users/JustinTermaat/projects/bucktracker/src/Api/Mcp.hs#L478) treats negative `extraMonthlySavingsCents` (`extraCents <= 0`) the same as `0` rather than rejecting negative values with `ToolDomainError`. Non-blocking since it never mutates state.

---

**Ready for Product Owner sign-off, doc sync, merge to `main`, and push.**

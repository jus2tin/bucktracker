# Handoff: Hardening Wave 4 — `AUDIT-38` (`Domain.Codec`, Pure Extractions & $O(N \log N)$ Import Commit)

- **Date:** 2026-12-10
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Specification:** [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md) (§2 `AUDIT-38`)
- **Parent Audit:** [`../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md`](../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md)
- **Merged Commit:** `c749a11` on `refactor/audit-38-codecs-pure-extractions-and-import-batch` → merged into `main`

## Summary of Completed Work

- [x] **Universal `Domain.Codec` (`TextEnum` 0-Arity CAF & `AsPositiveId`):** Defined `TextEnum` (no `Ord a` constraint, 0-arity `textEnumInverseMap` dictionary CAF), `AsTextEnum`, and `AsPositiveId` in `src/Domain/Codec.hs`; deleted 12 hand-written `*FromText` tables; unified `Db.Field`, `Api.Form` (all 9 IDs including `TransferId`, rejecting `<= 0`, plus polymorphic `parsePositiveId`), and `Domain.Archive` JSON codecs; verified all 12 enums with polymorphic `Test.Laws.textEnumLaws` injectivity + round-trip suite (`test/Domain/CodecSpec.hs`).
- [x] **$O(N \log N)$ First-Key-Wins `resolveCommitBatch` (`src/Api/Import/Form.hs`):** Replaced $O(N^2)$ linear `[Param]`/`[Account]`/`[Category]` scans with `Map.fromListWith (\_new old -> old)` + `IdMap` lookups and zero `Db.*` imports, verified by duplicate-key regression tests and mutation spot-check.
- [x] **Pure Extractions & Micro-Cleanups:** Moved `classifyImportedRows` / `CommitAction` / `CommitRowInput` from `Db.Import` to `Domain.Import` (with 4 QuickCheck properties); deduplicated `Domain.Money.parseScaledDecimal2` (accepting leading `+`); extracted pure form parsers in `Api.{Settings,Budget,Forecast}`; switched `NewInflowForm`/`NewTransferForm` to `Generic` `FromForm`; switched hot `Set`s to `IdSet` (`Domain.{Budget,Report,Goal}`); switched `Domain.Percentage` to `sortBy (comparing ...)` while keeping `sortOn` in `Domain.Import.Rules`.
- [x] **Windows UTF-8 Test Runner (`test/Main.hs`, `test/Spec.hs`):** Configured `hspec-discover --no-main` + `hSetEncoding stdout/stderr utf8`, permanently preventing `commitBuffer` crashes on legacy Windows OEM code pages.

## Verification Performed

- `stack test --fast`: **1,350 examples, 0 failures** (`0` warnings under `-Werror` via `stack.yaml`).
- `hlint src/ app/ test/`: **No hints**.
- `stack bench --fast`: **14/14 benchmarks pass** with zero regression signal.
- Empirical Red-Green (`commitBuffer` crash & `AsPositiveId` zero-rejection) + mutation spot-check (`Map.fromListWith` → `Map.fromList` caught loudly by both first-key-wins tests and reverted cleanly).

## Next Step Ready

- **`AUDIT-39` (Hardening Wave 4 PR 4 — [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md)):** Complete `ReadTx`/`WriteTx` across `Db.*` (hiding raw `readTxConn` writes), collapse `Db.Forecast`'s `4N+1` queries into 4 bulk `ReadTx` reads, eliminate `/budget` batch TOCTOU races (`applyCopyPreviousMonth`/`applyCoverOverspent`/`applyFundUnderfunded`), unify 1-snapshot page loads + unknown-vs-archived error parity, and replace the 4 `Has*` classes with `MonadReader ConnEnv` + `HasAppEnv`.

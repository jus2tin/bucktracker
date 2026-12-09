# Handoff: Hardening Wave 4 — `AUDIT-37` (Bounded `YearMonth` Shifts & `quickcheck-classes-base` Law Suite)

- **Date:** 2026-12-09
- **Author:** Carbon / Gemini (Architect, consolidating Developer checkpoints)
- **Specification:** [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md) (§2 `AUDIT-37`)
- **Parent Audit:** [`../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md`](../reviews/2026-12-09-whole-repo-architecture-and-algebra-audit.md)
- **Merged Commit:** `2b4ee7a` on `fix/audit-37-calendar-bounds-and-qc-laws` → merged into `main`

## Summary of Completed Work

- [x] **Bounded Calendar Shift Algebra (`src/Domain/Calendar.hs`, `src/Domain/Types.hs`, `test/Domain/CalendarSpec.hs`):** Removed unlawful `Torsor YearMonth Months` and unbounded `addMonths`, replacing them with `Integer`-widened `addMonthsChecked` (`Either DomainError YearMonth`) and `addMonthsClamped` (clamping into `[1900-01, 2200-12]`) plus clamped `nextYearMonth`/`prevYearMonth`.
- [x] **`torsor` Dependency Pruned (`package.yaml`, `bucktracker.cabal`, `src/Domain/Algebra.hs`):** Dropped `torsor` from both `library` and `tests` along with the orphaned `Additive Cents` instance.
- [x] **Automated Typeclass Lawfulness (`test/Test/Laws.hs`, `test/Domain/*Spec.hs`, `test/Db/FieldSpec.hs`, `test/Api/FormSpec.hs`):** Added test-only `quickcheck-classes-base` + `Test.Laws.testLaws` covering `Eq`/`Ord`/`Semigroup`/`Monoid` over bounded domain generators for `Cents`, `PositiveCents`, `Months`, `BasisPoints`, `StripAccumulator`, and `SignSplit` (removing the hand-written `mempty <> a == a` assertions and `-Wno-unrecognised-pragmas` / `HLINT ignore` pragmas in `AccountSpec`/`ReportSpec`), plus the remaining 6 ID + `ImportHash` SQLite round-trips and `NewSpendingForm` `FromForm` coverage.

## Verification Performed

- `stack test --fast`: **1,299 examples, 0 failures** (`0` warnings under `-Werror` via `stack.yaml`).
- `stack bench --no-run-benchmarks --fast`: compiles clean.
- `hlint src/ app/ test/`: **No hints**.
- Empirical Red-Green (`addMonths (Months (-120))` on `1905-01` forged `1895-01`) & directional mutation spot-check on `addMonthsClamped`'s `Integer` widening (caught loudly and reverted cleanly).

## Next Step Ready

- **`AUDIT-38` (Hardening Wave 4 PR 3 — [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md)):** `Domain.Codec` (`TextEnum` 0-arity dictionary CAF without `Ord a` + injectivity law; `AsPositiveId`), `parseScaledDecimal2`, `Generic` `FromForm`, `IdSet` hot paths, pure `Domain.Import.classifyImportedRows` & pure form parsers, and first-key-wins $O(N \log N)$ `Api.Import.Form.resolveCommitBatch`.

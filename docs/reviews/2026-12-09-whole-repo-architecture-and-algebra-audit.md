# Whole-Repository Architecture, Invariant, Algebra & Ecosystem Audit (`AUDIT-36`–`AUDIT-40`)

- **Date:** 2026-12-09
- **Auditor:** Carbon / Gemini (System Architect), incorporating Adversarial Second-Pass Rulings & Product Owner Corrections
- **Baseline Inspected:** `main` at `1505f91` + Track 7 Step `T7-1` (`44c2451` on `feat/track-7-step1-portable-archive-and-gdpr`; Stackage `lts-24.68`, GHC 9.10 / `base-4.20`, `1,192` tests)
- **Executable Ticket Spec:** [`../phases/hardening-wave-4-audit-36-40-spec.md`](../phases/hardening-wave-4-audit-36-40-spec.md)

---

## 1. Executive Diagnosis

- **Purity Ratio (`Functional Core, Imperative Shell`):** All `22` modules under `src/Domain/` (~6,800 LOC) have **zero `IO`, `Db`, or `Api` imports**, enforce exact `Int64` integer-cent arithmetic (`Cents`), and seal core entities behind unexported `_`-prefixed fields and read-only `GHC.Records.HasField` instances.
- **Single Highest-Risk Blind Spot — Half-Finished Transaction & Snapshot Capabilities (`ReadTx`/`WriteTx` vs. `DbConn`):**
  [`src/Db/Tx.hs`](../../src/Db/Tx.hs) introduced `ReadTx` and `WriteTx` capability tokens, **but exported raw `readTxConn :: ReadTx -> Connection`** while leaving half of `src/Db/*` parameterized over `DbConn`. Consequently:
  1. Read-write CLI maintenance connections ([`Db.Pool.openMaintenanceConnection`](../../src/Db/Pool.hs#L153-L157)) omit `PRAGMA foreign_keys = ON`, running `--import-archive` and `--erase-ledger` with SQLite foreign-key enforcement disabled.
  2. Primary HTTP pages (`Api.Budget`, `Api.Transactions`, `Api.Forecast`, `Api.Import`) open **2 to 5 separate, uncoordinated SQLite transactions per request** (`Db.Budget.loadBudgetHistoryTx` reads `user_settings` and discards it while callers re-query it separately), and `/budget`'s three batch mutations (`copy-previous`, `cover-overspent`, `fund-underfunded`) suffer from read-then-write TOCTOU races that can over-allocate Ready to Assign negative.
  3. [`Db.Account.ensureCreditCardPaymentCategory`](../../src/Db/Account.hs#L87-L115) and [`Db.Archive.insertVerifiedLedger`](../../src/Db/Archive.hs#L210-L361) duplicate raw table SQL because `DbConn`-taking repository functions open nested `BEGIN IMMEDIATE` transactions that SQLite rejects.

---

## 2. Traceability Matrix (Findings → `AUDIT-36`..`AUDIT-40`)

| Finding | Severity | Summary & Primary Location | Assigned Ticket |
|---|---|---|---|
| **§2.1** | **CRITICAL** | `Db.Pool.openMaintenanceConnection` omits `PRAGMA foreign_keys = ON` on read-write CLI commands + `Bool` blindness (`src/Db/Pool.hs:146-157`) | **`AUDIT-36`** |
| **§2.3** | **HIGH** | `IdMap id v` & `IdSet id` infer `phantom` role on `id`, allowing `Data.Coerce.coerce` cross-ID transmutation (`src/Domain/Id.hs:134, 175`) | **`AUDIT-36`** |
| **§2.5** | **MEDIUM-HIGH** | `Text.Read.readEither` `Int` wraparound in `Config`/`Cli` (`Config.hs:40-52`); `ceilDivInt64` overflow (`Domain/Goal.hs:162`); `mkTransferPair` missing `fromTxId /= toTxId` (`Domain/Transaction.hs:170`); unsealed `SurplusPolicy.CapCarryAt` (`Domain/Settings.hs:166`); silent corrupt-row drops in `Db.Forecast` (`Db/Forecast.hs:424-435`) | **`AUDIT-36`** |
| **§3.1/3.2 (GHC)** | **MEDIUM** | Upgrade `GHC2021` → `GHC2024` (dropping `DataKinds`, `LambdaCase`), add `-Wincomplete-record-selectors`, `-Wambiguous-fields`, `-Woperator-whitespace`, `-Wredundant-bang-patterns`, and manual redundant record-field `!` cleanup | **`AUDIT-36`** |
| **§5c / §7** | **LOW-MEDIUM** | Drop unused `transformers` & `envparse` deps; delete zero-instance `HasId` + `FunctionalDependencies`, dead `Balance` (`Torsor Balance Cents`), dead `ArchiveTargetNotEmpty`, `Api.Money` pass-through shim, and stale pragmas | **`AUDIT-36`** |
| **§2.2** | **HIGH** | Unlawful `Torsor YearMonth Months` escapes `[1900, 2200]`, defeating `monthsThrough` OOM/DoS bound (`src/Domain/Calendar.hs:162`) | **`AUDIT-37`** |
| **§2.6 / §5b** | **MEDIUM-HIGH** | Add test-only `quickcheck-classes-base` (bounded `Gen`s) and close missing law/round-trip coverage (`Semigroup PositiveCents`, `Semigroup`/`Monoid Cents`, `Additive`, 6 IDs + `ImportHash` in `Db.FieldSpec`, `FromForm` round-trips) | **`AUDIT-37`** |
| **§4.1 / §4.2** | **MEDIUM-HIGH** | Move `TextEnum` (0-arity `textEnumInverseMap` dictionary CAF, no `Ord a`, injectivity law check) + `AsTextEnum` and `AsPositiveId` to `Domain`, deleting ~320 LOC across `Domain.*`, `Db.Field`, `Api.Form`, `Domain.Archive` | **`AUDIT-38`** |
| **§2a.2** | **HIGH** | $O(N^2)$ `[Param]` scan (~1.2B comparisons at `maxCommitRows = 5000`) in `Api.Import.Form.resolveCommitRow` (`Api/Import/Form.hs:62-105`) → $O(N \log N)$ first-key-wins `Map.fromListWith (\_new old -> old)` | **`AUDIT-38`** |
| **§2a.3 / §2a.4** | **MEDIUM** | Move pure dedup engine (`DupIndex`/`classifyDuplicates`) + commit DTOs from `Db.Import` to `Domain.Import`; extract pure form parsers out of `ActionM`/`ConnM` in `Api.{Settings,Budget,Forecast}`; deduplicate `Domain.Money.parseScaledDecimal2`; `IdSet` hot paths; `Generic` `FromForm` | **`AUDIT-38`** |
| **§2a.1** | **HIGH** | TOCTOU read-then-write races on `/budget` batch actions (`copyPrevious`, `coverOverspent`, `fundUnderfunded` in `Api/Budget.hs:493-564`) → atomic `WriteTx` operations in `Db.Budget` | **`AUDIT-39`** |
| **§2.4 / §3.1 / §3.2** | **HIGH** | Complete `*Tx` (`ReadTx`/`WriteTx`) across `Db.*`, hide raw `readTxConn` writes behind `Db.Sql`, collapse `Db.Forecast`'s `4N+1` queries into 4 bulk `ReadTx` reads, unify 1-snapshot page loads + $O(1)$ `IdMap` policy lookups | **`AUDIT-39`** |
| **§2a.5 / §7.5** | **MEDIUM** | Remove redundant unlocked pre-flight handler queries while preserving exact unknown-vs-archived `DomainError` copy parity; replace `HasDbConn` + 3 `Has*` classes with `MonadReader ConnEnv` + `HasAppEnv` | **`AUDIT-39`** |
| **§6.1 / §3.5 / §4.3 / §6.2** | **MEDIUM-HIGH** | Named `*Fields` records replacing positional 7–10-arg `unsafeReconstruct*`; split `Domain.Archive.{Codec,Verify}`; zero-dep pointwise `Monoid (IdMap id v)` + `MonoidalMap` + `Validation`; structured `AppError` in `ActionM` ahead of Tracks 8 & 9 | **`AUDIT-40`** |

---

## 3. Complete Non-Derived Typeclass Lawfulness Baseline

| Instance(s) | Location | Status Before Wave 4 | Remediation |
|---|---|---|---|
| `Torsor YearMonth Months` | `src/Domain/Calendar.hs:162` | **UNLAWFUL** — `add` escapes `[1900, 2200]` | Remove instance; replace with `addMonthsChecked` / `addMonthsClamped` (`AUDIT-37`) |
| `FromHttpApiData`/`ToHttpApiData` (8 IDs) | `src/Api/Form.hs:101-148` | **UNLAWFUL** — fails round-trip on `id < 0`; accepts `0` unlike form parsers; `TransferId` missing | Unify all 9 IDs via `AsPositiveId` (`1 .. maxBound`, `AUDIT-38`) |
| `Semigroup PositiveCents` | `src/Domain/Algebra.hs:160` | **UNTESTED** | `quickcheck-classes-base` `semigroupLaws` (`AUDIT-37`) |
| `Semigroup Cents`, `Monoid Cents`, `Additive Cents`, `Additive Months` | `src/Domain/Algebra.hs:51-99`, `src/Domain/Calendar.hs:153` | **PARTIAL / UNTESTED** | `quickcheck-classes-base` `semigroupLaws` + `monoidLaws` + `Additive` properties (`AUDIT-37`) |
| `Torsor Balance Cents` | `src/Domain/Algebra.hs:194` | Dead code (0 production call sites) | Delete `Balance` (`AUDIT-36`) |
| `ToField`/`FromField` (6 of 9 IDs + `ImportHash`) | `src/Db/Field.hs:67-84, 108` | **UNTESTED** in `Db.FieldSpec` | Cover all 9 IDs + `ImportHash` in `Db.FieldSpec` (`AUDIT-37`) |
| `FromForm` (`NewInflowForm`, `NewSpendingForm`, `NewTransferForm`) | `src/Api/Transactions/Form.hs:51-102` | **UNTESTED**; 2 of 3 hand-written unnecessarily | Derive `NewInflowForm`/`NewTransferForm` via `Generic`; property-test `NewSpendingForm` (`AUDIT-37`/`38`) |
| `TextEnum` (11 enums) | `src/Db/Field.hs:153-200` | Tested per-SQLite column, no compile-time injectivity check | Polymorphic `textEnumLaws` asserting `Map.size textEnumInverseMap == length [minBound..maxBound]` + round-trip (`AUDIT-38`) |

---

## 4. Reconciled Architectural Rulings & Rent-Test Vetoes

1. **Zero New Production Dependencies:** Vetoed `monoidal-containers` (use a 15-line local `MonoidalMap k v` alongside `Monoid (IdMap id v)`) and `validation-selective` (use a 25-line local `Validation e a` in `Domain.Validation`). Approved test-only **`quickcheck-classes-base`** (`lts-24.68`). Prune **`transformers`** (1 import already in `mtl`) and **`envparse`** (9 lines in `Config.hs` harboring `Text.Read.readEither` overflow).
2. **`TextEnum` Dictionary-CAF Pattern & Injectivity Law:** `textEnumInverseMap :: Map Text a` is a 0-arity class method (allocated once per instance dictionary, no `Ord a` constraint) and verified injective (`Map.size == cardinality`) in Hspec.
3. **`resolveCommitBatch` First-Key-Wins Parity:** Pre-indexing `[Param]` uses `Map.fromListWith (\_new old -> old)` to match `Data.List.lookup`'s first-key-wins semantics bit-for-bit, pinned by an explicit duplicate-key regression test.
4. **UTF-8 `text-2.1` `sortOn` Preservation:** Keep `sortOn` in `Domain.Import.Rules.findMatchingRule` (`Text.length` is $O(m)$ UTF-8 byte scanning in `text-2.1`); use `sortBy (comparing ...)` only on pre-computed scalar tuple fields (`Domain.Percentage.allocateBasisPoints`).
5. **Compile-Time Pool-Checkout Firewall (`MonadReader ConnEnv`):** Typing `db`/`dbE` over `MonadReader ConnEnv m` preserves the compile-time ban on `AppM` running un-pooled queries without `withConnEnv` while collapsing `HasDbConn` + 3 `Has*` classes down to one `HasAppEnv` class.
6. **Distinct Unknown-vs-Archived `DomainError` Parity:** Moving pre-flight checks into `WriteTx` preserves distinct `UnknownCategoryId` / `UnknownCategoryGroupId` / `UnknownAccountId` vs. `Archived*` errors so zero user-facing validation messages regress.

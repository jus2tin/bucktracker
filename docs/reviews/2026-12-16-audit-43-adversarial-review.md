# Adversarial Review — Hardening Wave 5 `AUDIT-43` (PR 3): Lawfulness Closure, Upgraded `Domain.Gen`, Partial/`TypeFamilies` Purge & Hot-Path Performance

- **Date:** 2026-12-16
- **Reviewed Commit:** `fcfc1b2` (`chore/audit-43-laws-generators-hlint-and-perf`)
- **Spec:** [`../phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-43`)
- **Verdict:** ✅ **PASS — 0 Blocking Findings** (`1,668` passing tests, `-Werror`, `0` HLint hints under newly tightened `.hlint.yaml`, zero new Hackage dependencies)

---

## Audit Summary

Inspected the 86-file diff (`+2,077 / -1,574`) of `fcfc1b2` across `Domain`, `Db`, `Api`, `test`, `bench`, and `package.yaml`, and verified all static bans and empirical gates.

### 1. Optimization PR Gate (`GEMINI.md` §6) — **PASS**
- **`parseCsv` (5,000 rows):** **121 → 70 ms (-42%)**, **130 → 80 MB (-38% allocated bytes)**, with zero new pragmas and a 2,000-trial differential QuickCheck property (`parseCsvRows delim input === referenceCsvRows delim input`) in `test/Domain/ImportSpec.hs`.
- **`GET /transactions?q=Transfer` (50k rows):** **1,456 → 762 ms (-48%, ~1.9× faster)**, **693 → 672 MB** — empirically proves precomputing `reconciledTransfers :: Set TransferId` once per render eliminated the `O(P * T)` sibling scan.
- **`GET /transactions?q=Bench` (50k rows):** `786 → 759 ms` (flat within noise) is fully explained — transfer legs always have payee `"Transfer"`, so `?q=Bench` never renders a transfer row and never ran the `O(P * T)` scan. Remaining ~760 ms is full-ledger SQLite deserialization (`listAllTransactions`), which belongs in its own future ticket if search is ever pushed into SQLite.
- **Forecast duplicate scan removed:** `Db.SqlTraceSpec` asserts `Text.count "FROM assignments" trace == 1` on `loadForecastSnapshot`.

### 2. QuickCheck Lawfulness Closure (All 5 Gaps)
- `Domain.IdSpec`: added `IdKey` bijection properties for `ApiTokenId` and `WebhookId` (all 11 ID types covered).
- `Db.FieldSpec`: added SQLite `INTEGER` round-trip for `ApiTokenId`.
- `Api.FormSpec` & `Api.Settings`: added `FromHttpApiData`/`ToHttpApiData` for `ApiTokenId` (upgrading `/settings/tokens/:id/revoke` from raw `Int64` to `Capture "id" ApiTokenId`) and strict `StatusFilter` (plus `TextEnum` in `Domain.CodecSpec`), with QuickCheck round-trip and garbage-rejection properties.
- `Domain.ValidationSpec`: added `quickcheck-classes-base` `functorLaws` + `applicativeLaws` on `Validation [Int]` alongside left-to-right error-accumulation property.
- `Api.V1Spec`: added `Autodocodec` `eitherDecodeJSONViaCodec . encodeJSONViaCodec === Right` properties over full `Int64` range across all 6 `Api.V1.Dto` codecs (`AccountDto`, `TransactionDto`, `CreateTransactionRequest`, `ExternalBankTxDto`, `MoveMoneyRequest`, `MonthlyBudgetDto`; listed already-present `autodocodec` in test deps).

### 3. Upgraded `Domain.Gen` & `Domain.GenSpec`
- `Domain.Gen` now produces active `CreditCardAccount`s (with linked payment categories, card purchases, and card payoffs), sequential `TransferId`s `[1..]` (removing `Domain.ArchiveSpec.renumberTransfers`), archived accounts/categories, mixed per-category rollover overrides, and terminating, consistency-preserving `shrink` instances.
- New `test/Domain/GenSpec.hs` locks down generator coverage via QuickCheck `checkCoverage` and shrink consistency — catching and fixing a pre-existing bug where the old generator produced zero transfers.

### 4. Partial, Extension & Algebra Purge + `.hlint.yaml` Lockdown
- Verified **zero** occurrences of `TypeFamilies`, `UndecidableInstances`, `scanl1`, `minimumBy`, `maximumBy`, `foldl1`, `foldr1`, or `IntMap.!` anywhere in `src/` or `app/`.
- Replaced `VaultMultipart` (`TypeFamilies` + `UndecidableInstances`) with standard `Servant.API.Vault` + `Api.Multipart.lookupMultipart` (and fixed a pre-existing bug where `/import/commit` rejected forms over `wai-extra`'s 64 KiB default via `setMaxRequestParmsSize (2 * 1024 * 1024)`).
- Dropped `Num` from `Months` (`Domain.Calendar`) and dropped the redundant `total` parameter from `Domain.Percentage.allocateBasisPoints`.
- Purged partial `unsafeFromRight` and `!!` from test specs.

### 5. Universal `Db.Exec` SQL Tracing
- All `Db.*` SQL execution now routes through leaf `src/Db/Exec.hs` (re-exported by `Db.Sql`); `ReadTx`/`WriteTx`, migrations, backup, archive, and maintenance now take `DbConn` directly (dropping `*Conn` duplicates).
- New `test/Db/SqlTraceSpec.hs` empirically verifies `0 ms` tracing on writes, transaction control, snapshot reads, migrations, and maintenance connections, with zero PII/bind values logged and zero output when unset.
- Tightened `.hlint.yaml` at merge gate to ban `TypeFamilies`/`UndecidableInstances` repo-wide, ban `scanl1`/`scanr1`/`foldl1`/`foldl1'`/`foldr1`/`maximumBy`/`minimumBy`/`IntMap.!` in `src/` and `app/`, and ban direct `sqlite-simple` `query`/`execute` calls outside `Db.Exec` and tests.

# Milestone Handoff — Hardening Wave 5 `AUDIT-43` (PR 3 — Tier 1 Complete): Lawfulness Closure, Upgraded `Domain.Gen`, Partial/`TypeFamilies` Purge & Hot-Path Performance

- **Date:** 2026-12-16
- **Spec:** [`../phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-43`)
- **Review:** [`../reviews/2026-12-16-audit-43-adversarial-review.md`](../reviews/2026-12-16-audit-43-adversarial-review.md) (`✅ PASS`, 0 blocking findings)
- **Merged Commit:** `fcfc1b2` via `--no-ff` merge onto `main`
- **Test & Lint Gate:** `1,668` tests passing (`+50`, `-Werror`), `0` HLint hints under newly tightened `.hlint.yaml`, zero new Hackage packages (`autodocodec` listed in test deps)
- **Optimization Gate (`stack bench`, 8 alternating medians, 0 new pragmas):**
  - `parseCsv` (5,000 rows): `121 → 70 ms` (`-42%`), `130 → 80 MB` (`-38%`)
  - `GET /transactions?q=Transfer` (50k tx): `1,456 → 762 ms` (`-48%`), `693 → 672 MB`

## Summary of Changes

1. **Lawfulness Closure (5 Gaps Closed):** Added `IdKey` (`ApiTokenId`, `WebhookId`), SQLite `FromField`/`ToField` (`ApiTokenId`), `FromHttpApiData`/`ToHttpApiData` (`ApiTokenId` + strict `StatusFilter`, upgrading `/settings/tokens/:id/revoke` to `Capture "id" ApiTokenId`), `quickcheck-classes-base` `functorLaws`/`applicativeLaws` (`Validation`), and `Autodocodec` JSON round-trip properties over full `Int64` across all 6 `Api.V1.Dto` codecs.
2. **Upgraded `Domain.Gen` + `Domain.GenSpec`:** Added active `CreditCardAccount`s (with purchases & payoffs), sequential `TransferId`s `[1..]`, archived entities, mixed rollover overrides, and terminating/consistency-preserving `shrink`s guarded by `checkCoverage` (fixing a latent bug where the old generator produced zero transfers).
3. **Partial, Extension & Algebra Purge + `.hlint.yaml` Lockdown:** Replaced `scanl1`/`minimumBy` with total folds, replaced `VaultMultipart` (`TypeFamilies` + `UndecidableInstances`) with `Servant.API.Vault` + `Api.Multipart.lookupMultipart` (fixing `/import/commit`'s latent 64 KiB `wai-extra` param cap), dropped `Num Months` and `allocateBasisPoints`'s redundant `total` argument, purged `unsafeFromRight`/`!!` from tests, and tightened `.hlint.yaml` at merge gate (`TypeFamilies`/`UndecidableInstances`, partial folds/`IntMap.!`, and direct `sqlite-simple` calls outside `Db.Exec`).
4. **Hot-Path Performance, Universal `Db.Exec` Tracing & Benchmarks:** Rewrote `Domain.Import.Csv.parseCsvRows` on `Text` slices (verified against a 2,000-trial differential QuickCheck reference), precomputed `reconciledTransfers` & `IdMap` lookups in `Api.View.*`, removed `Db.Forecast`'s duplicate `FROM assignments` scan, routed all `Db.*` SQL through `src/Db/Exec.hs` (`DbConn` across `ReadTx`/`WriteTx`/migrations/backup/archive/maintenance, verified in `Db.SqlTraceSpec`), and expanded `bench/BenchWorld.hs` & `bench/Main.hs`.

## Next Step
- **Immediate Hotfix (discovered via live Chrome smoke test):** Change `Referrer-Policy` in `src/Api/Middleware.hs` from `"no-referrer"` to `"same-origin"` (and update `test/Api/SecuritySpec.hs`) so Chrome sends `Origin: http://localhost:8080` instead of `Origin: null` on full-page `<form method="post">` submissions (`/settings`, `/recurring`, `/import/*`, `/export/restore-json`).
- **Hardening Wave 5 · Tier 2 · PR 4 (`AUDIT-44`):** Unified `App.LedgerService`, 1-snapshot post-write loads, uniform webhook dispatch (including `EventEnvelopeLow` `< 20%` goal), complete OpenAPI 3.0 schemas, and spy-dispatcher 4-surface parity tests on branch `refactor/audit-44-ledger-service-and-surface-parity`.

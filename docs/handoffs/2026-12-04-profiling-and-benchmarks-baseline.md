# Untouched 10-Year Performance Baseline — Profiling & Benchmarks (`1f62e1d`)

- **Date:** 2026-12-04
- **Baseline Commit:** `1f62e1d` (merged to `main`)
- **Test & Lint Gate:** `stack test --fast --ghc-options="-Werror"` → **719 examples, 0 failures**; `hlint src/ app/ test/` → **0 hints**
- **Benchmark Harness:** `stack bench` (`tasty-bench`, deterministic `mkStdGen 42`, `Small` = 1y / `2,000` txs, `Medium` = 5y / `15,000` txs, `Large` = 10y / `50,000` txs; `RelStDev 0.05` + `mkTimeout 15s` on `domain`; `RelStDev 0.30` on `db` and `http (gzip)`; `+RTS -N -T -A32m -qn4`)
- **Total Run Time:** `153.15s` (`14/14` benchmarks passed)

---

## 1. Untouched Baseline Numbers (Before Any `src/` Optimization PR)

### Pure `domain` Group (`RelStDev 0.05`, `mkTimeout 15s`)

| Benchmark | Mean ± Stdev | Allocated (`+RTS -T`) | Peak / Notes |
|---|---|---|---|
| `rolloverMonths / 1y` (`2k` txs) | `3.22 ms ± 384 μs` | `4.1 MB` | `393 MB` peak |
| `rolloverMonths / 5y` (`15k` txs) | `33.8 ms ± 889 μs` | `35 MB` | `393 MB` peak |
| `rolloverMonths / 10y` (`50k` txs) | `129 ms ± 11 ms` | `118 MB` | `393 MB` peak (hit 15s timeout) |
| `reports (10y): net-worth+spending+cash-flow` | `171 ms ± 55 ms` | `199 MB` | — |
| `parseCamt053 (500 entries)` | `106 ms ± 7.1 ms` | `190 MB` | Real XML parse per iteration |
| `parseAbnTab (500 entries)` | `6.15 ms ± 277 μs` | `8.2 MB` | Real TAB parse per iteration |

### SQLite `db` Group (`RelStDev 0.30`)

| Benchmark | Mean ± Stdev | Allocated (`+RTS -T`) | Notes |
|---|---|---|---|
| `loadBudgetHistory+render / 1y` (`2k` txs) | `27.3 ms ± 14 ms` | `28 MB` | — |
| `loadBudgetHistory+render / 5y` (`15k` txs) | `203 ms ± 43 ms` | `185 MB` | — |
| `loadBudgetHistory+render / 10y` (`50k` txs) | `975 ms ± 99 ms` | `606 MB` | ~`846 ms` in SQLite read/hydration vs `129 ms` domain fold |
| `commitImportBatch (500 rows)` | `381 ms ± 226 ms` | `85 MB` | Isolated `commitPool`, fresh `ImportHash` per iteration (`500/500` inserted) |
| `classifyDuplicates (500 vs existing)` | `497 ms ± 85 ms` | `334 MB` | Against immutable `50k` `largePool` |

### End-to-End `http (gzip)` Group (`RelStDev 0.30`)

| Benchmark | Mean ± Stdev | Allocated (`+RTS -T`) | Compressed Payload (`gzip`) |
|---|---|---|---|
| `GET /budget (15k tx)` | `200 ms ± 71 ms` | `194 MB` | `8,247 bytes` (`200 OK`) |
| `GET /budget (50k tx)` | `1.022 s ± 197 ms` | `630 MB` | `10,635 bytes` (`200 OK`) |
| `GET /reports (50k tx)` | `1.069 s ± 448 ms` | `722 MB` | `3,544 bytes` (`200 OK`) |

---

## 2. Key Bottleneck Takeaways for Future Optimization PRs

1. **50k-Transaction `loadBudgetHistory` (~`846 ms` / ~`488 MB` outside `rolloverMonths`):** Hydrating all `50,000` `Transaction` rows + `68,000` `TransactionLine`s from SQLite on every `GET /budget` or `GET /reports` accounts for ~85% of the `~1.02s–1.07s` 10-year request latency (addressed later via SQL monthly pre-aggregation / `PRAGMA data_version` snapshot caching).
2. **`parseCamt053` (`106 ms` / `190 MB` for 500 entries):** `xml-conduit` DOM + cursor traversal allocates ~`380 KB` per XML entry.
3. **Optimization PR Gate (`GEMINI.md` §6 / `CLAUDE.md`):** Any future optimization PR must keep all `719+` Hspec/QuickCheck tests passing under `-Werror`, beat these baseline numbers cleanly (including `+RTS -T` allocated bytes), and justify any new GHC pragmas with `-ddump-simpl` or allocation metrics.

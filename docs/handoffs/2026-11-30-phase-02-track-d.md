# Handoff: Phase 2 — Track D (Zero-JS Net-Worth & Monthly Spending Reports)

- **Date:** 2026-11-30
- **Author:** Carbon (Architect / Auditor)
- **Phase Plan & Spec:** [`phase-02-hardening-and-forecasting.md`](../phases/phase-02-hardening-and-forecasting.md), [`track-d-reporting-spec.md`](../phases/track-d-reporting-spec.md)
- **Commits on `main`:**
  - `e7fb4ca` — housekeeping: committed 5 pre-existing uncommitted edits (module Haddocks on `Budget`/`Category`/`Transaction`, boundary-case tests in `TransactionSpec`/`TypesSpec`).
  - `8395816` — `feat(reports): Track D zero-JS net-worth and monthly spending reports`.

---

## Summary of Completed Deliverables

- **Pure Reporting Engine (`src/Domain/Report.hs`, `test/Domain/ReportSpec.hs`):**
  - Implemented integer `BasisPoints` (`basisPointsValue`, `zeroBp`, `allocateBasisPoints` deterministic largest-remainder allocator over `[0..]`, and `ratioBasisPoints`) with zero `Double`/`Float`, zero `IO`, and zero partial functions.
  - `buildNetWorthSeries`: computes historical monthly series across all accounts (including archived accounts per the Historical Truth Rule), partitioning `nwpTotalAssets` and `nwpTotalDebts` per account.
  - `buildSpendingBreakdown`: filters on-budget `Categorized` lines, nets refunds before flooring category groups, and applies independent `allocateBasisPoints` calls for categories and groups.
  - `buildCashFlowSeries`: supports `excludeOpening` filtering where `txPayee == "Opening Balance"`.
  - QuickCheck coverage of all 5 reporting invariants (`R-1`..`R-5`).
- **Pure-Integer Inline SVG Combinators (`src/Api/Svg.hs`):**
  - Added Lucid `<svg>` combinators (`g_`, `rect_`, `line_`, `polyline_`, `text_`, `desc_`, `viewBox_`, `x_`, `y_`, `x1_`, `y1_`, `x2_`, `y2_`, `rx_`, `points_`, `ariaLabelledBy_`, `scaleToRange`) using `Lucid.Base` and integer coordinates with zero new Cabal dependencies and zero inline `style="..."` attributes (reusable by Track F).
- **Reports Route, Views & Styling (`src/Api/Reports.hs`, `src/Api/Money.hs`, `src/Api.hs`, `src/Api/Html.hs`, `static/app.css`, `test/Api/ReportsSpec.hs`):**
  - Mounted `GET /reports` accepting `QueryParam "month"`, `QueryParam "range"` (default `12`, capped to `[1..60]`), and `QueryParam "excludeOpening"` (`"true"` only), running all reads inside a single `withConn` + `withReadSnapshot`.
  - Rendered KPI cards (`kpiCards`, `periodChangeCard`), `netWorthChart`, `accountSnapshotTable` (hiding archived accounts only when their balance was `0` across all months in the selected window), `spendingSection` (`spendingBar`, `groupDetails` with `<details open>`, `smallProportionBar`), and `cashFlowTable` (`lastOf` via `foldl'`).
  - Added `basisPointsToPercentText` in `Api.Money`, nav link in `Api.Html`, and Pico-token / `color-mix(in oklab, ...)` chart & KPI classes in `static/app.css` (`.kpi-grid`, `.kpi-card`, `.kpi-label`, `.kpi-value`, `.kpi-change`, `.positive`/`.negative`, `.chart-networth`, `.chart-bar-cash`, `.chart-bar-tracking`, `.chart-bar-debt`, `.chart-line`, `.chart-zero-line`, `.chart-spend-bar`, `.chart-spend-0`..`.chart-spend-5`, `.spend-bar-track`).
  - End-to-end handler tests verify On-Budget + Tracking net-worth math, archived-account historical preservation, refund netting, `excludeOpening` toggle, and strict CSP compliance (no `style=` attributes).

---

## Verification & Adversarial Audit Verdict

- **Developer Test Run:** `stack test --fast --ghc-options="-Werror"` → **364 examples, 0 failures, 0 warnings** (no `package.yaml`/Cabal dependency changes, no `Double`/`Float`, no inline `style=`).
- **Carbon Audit Verdict:** **Clean pass (0 blocking or security findings).**
  - Verified pure integer arithmetic across `Domain.Report`, `Api.Money.basisPointsToPercentText`, and `Api.Svg`.
  - Verified single-snapshot read consistency (`withConn` + `withReadSnapshot`) in `Api.Reports`.
  - Verified Historical Truth preservation for archived accounts and strict CSP compliance without inline styles or JS chart libraries.

---

## Exit Gate & Next Track

- Track D exit gate is complete (`[x]` `R-1`..`R-4` in [`track-d-reporting-spec.md`](../phases/track-d-reporting-spec.md)).
- **Next Up:** Author full turnkey spec for **Track E — Recurring Obligations & Sinking Funds (`/recurring`)** in [`track-e-recurring-spec.md`](../phases/track-e-recurring-spec.md) ahead of **Track F (`/forecast`)**.

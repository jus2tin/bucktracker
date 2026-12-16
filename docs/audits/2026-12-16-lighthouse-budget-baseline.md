# Lighthouse Baseline Audit — `GET /budget` (2026-12-16)

- **Date:** 2026-12-16 (`20:49 UTC` foreground verification run)
- **URL:** `http://localhost:8080/budget` (Desktop, empty ledger, `data-accent="emerald"`, `data-density="compact"`)
- **Lighthouse Version:** `13.6.0` (Chrome `159.0.0.0`, Windows 10/11)
- **Raw Report Note:** Stripped base64 filmstrip/full-page screenshots (~350 KB) to keep the repository lean; all verified foreground scores, timings, and actionable findings are captured below.

---

## 1. Category Scores & Core Vitals (Foreground Run)

| Category / Metric | Result | Score | Notes |
|---|---:|---:|---|
| **Performance** | — | **100** | Perfect score (`0` long tasks, `0 ms` forced reflow, `0 ms` TBT, `0` CLS). |
| **Accessibility** | — | **96** | Only 2 real failures (`html-has-lang`, `label-content-name-mismatch`) — queued in `AUDIT-46`. |
| **Best Practices** | — | **100** | Zero console errors, zero DevTools issues, zero deprecations, zero 3P cookies. |
| **SEO** | — | **90** | Only missing `<meta name="description">` (private localhost app). |
| **Agentic Browsing** | — | **100** | Accessibility tree passed all checks; `CLS = 0`. |
| **Server Response Time (TTFB)** | **11 ms** | **1.00** | Fast Warp + SQLite response; HTML gzipped (`6.5 KB` → `2.7 KB`). |
| **First Contentful Paint (FCP)** | **0.3 s** (`204 ms` obs.) | **1.00** | Simulated `341 ms`, observed `204 ms`. |
| **Largest Contentful Paint (LCP)** | **0.3 s** (`204 ms` obs.) | **1.00** | `section.rta-bar > p.rta-bar-label`. |
| **Speed Index** | **0.3 s** (`197 ms` obs.) | **1.00** | Initial `9.5 s` reading was confirmed to be a backgrounded-tab artifact. |
| **Total Blocking Time (TBT)** | **0 ms** | **1.00** | Zero main-thread blocking. |
| **Cumulative Layout Shift (CLS)** | **0** | **1.00** | Zero layout shift. |
| **Total Network Payload** | **244 KiB** (7 reqs) | **1.00** | `DOM`: 104 elements, max depth 9. |

---

## 2. Actionable Findings (Scheduled Into Roadmap & Specs)

1. **Accessibility — Missing `lang` attribute on `<html>` (`html-has-lang`, serious, WCAG 3.1.1) → Queued in `AUDIT-46`:**
   - `Api.Html.pageShell` renders `<html data-accent="..." data-density="...">` without `lang="en"`.
   - **Fix:** Add `lang_ "en"` to `htmlAttrs` in `src/Api/Html.hs`.
2. **Accessibility — Accessible name mismatch on `#cmd-palette-btn` (`label-content-name-mismatch`, serious, WCAG 2.5.3) → Queued in `AUDIT-46`:**
   - `<button id="cmd-palette-btn" aria-label="Command palette">Search ⌘K</button>` has visible text `"Search ⌘K"` that is not contained in `aria-label="Command palette"`, breaking speech-input users saying *"Click Search"*.
   - **Fix:** Change to `aria-label="Search or open command palette"` (or mark `<kbd aria-hidden="true">⌘K</kbd>` and drop `aria-label`). Fixing #1 and #2 brings Lighthouse Accessibility from **96 → 100**.
3. **Performance (WAN / Self-Hosted) — Static assets not gzipped (`ResponseFile`) → Queued in Track H (Stage 1):**
   - HTML (`GET /budget`) is gzipped (`6,476 B` → `2,665 B`), whereas `/static/pico.min.css` (`83 KiB`) and `/static/alpine-csp.min.js` (`72 KiB`) transferred uncompressed because `wai-extra`'s default `gzip def` sets `gzipFiles = GzipIgnore`.
   - Negligible on `127.0.0.1` (`0.9 ms` RTT), but enabling `GzipCompress` (or Caddy `encode zstd gzip`) in Track H Stage 1 will cut cold WAN static transfer by ~70% (`244 KiB` → `~75 KiB`).

---

## 3. Findings Safely Ignored (Expected / Non-Applicable)

- **`has-hsts`, `origin-isolation` (COOP), `trusted-types-xss`:** Not applicable to plain HTTP `127.0.0.1` (Caddy adds HSTS on TLS in Track H Stage 1; HTMX/Alpine do not support Trusted Types).
- **`unused-css-rules` (`67 KiB`) & `unused-javascript` (`103 KiB`):** Normal on an empty `/budget` page — Pico CSS styles all pages and HTMX/Alpine handlers execute on interaction.
- **`th-has-data-cells`:** Only triggered because the empty test ledger had 0 rows in `<tbody>`.
- **`meta-description` (`SEO: 90`):** Private localhost app, never indexed by search engines.

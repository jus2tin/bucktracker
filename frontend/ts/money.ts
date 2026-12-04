// Bucktracker's own static JS (MOD-4b: now TypeScript, bundled by
// esbuild into static/app.min.js) — Alpine.js components are
// registered via `Alpine.data`, never inline `x-data="{ ... }"`
// object literals: the vendored build is the CSP build
// (DECISIONS.md §12), which can't evaluate arbitrary inline JS
// expressions — only simple property/method references in
// directives, and calls into pre-registered `Alpine.data` factories.
//
// Server remains the sole source of truth: every component here is
// ephemeral local UI state only (what's visible right now), never
// persisted data, and never does currency math on floating-point
// numbers — only passing already-formatted euro strings through to a
// real HTMX form submission, which Haskell parses and computes on
// independently (Api.Money, integer cents).

/** Parses a euro string ("-25.50", "12,34", "12") into integer cents,
 * total: returns null instead of throwing on anything it can't make
 * sense of. Mirrors Api.Money.parseSignedEuros's shape (not its exact
 * validation — this is only ever a *preview*; Haskell is still the
 * one source of truth on submit, see the module comment above). */
export function parseEuroCents(text: string): number | null {
  if (typeof text !== 'string') return null;
  const trimmed = text.trim();
  if (trimmed === '') return null;
  const negative = trimmed.startsWith('-');
  const unsigned = negative ? trimmed.slice(1) : trimmed;
  const normalized = unsigned.replace(',', '.');
  const parts = normalized.split('.');
  if (parts.length > 2 || parts[0] === '') return null;
  if (!/^\d+$/.test(parts[0])) return null;
  const whole = Number.parseInt(parts[0], 10);
  let fracText = parts.length === 2 ? parts[1] : '00';
  if (fracText.length === 1) fracText = fracText + '0';
  if (fracText.length !== 2 || !/^\d+$/.test(fracText)) return null;
  const frac = Number.parseInt(fracText, 10);
  const cents = whole * 100 + frac;
  return negative ? -cents : cents;
}

/** The inverse of parseEuroCents, for displaying a live preview figure. */
export function formatEuroCents(cents: number): string {
  const sign = cents < 0 ? '-' : '';
  const absValue = Math.abs(cents);
  const whole = Math.floor(absValue / 100);
  const frac = absValue % 100;
  return sign + whole + '.' + String(frac).padStart(2, '0');
}

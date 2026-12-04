import { inlineAssign } from './inline-assign.js';
import { splitEditor } from './split-editor.js';
import { reconcileCalc } from './reconcile.js';
import { payeeCategoryMemory } from './payee-memory.js';
import { importPreview } from './import-preview.js';
import { initShortcuts } from './shortcuts.js';
import { initCommandPalette } from './command-palette.js';

// Sends the per-boot CSRF token (Api.Html.pageShell's
// <meta name="csrf-token">) as X-CSRF-Token on every HTMX request —
// both <form hx-post> and bare <button hx-post> alike (Track B §2.4).
// The server's final CSRF check (Api.Middleware) accepts this header
// OR a non-JS form's hidden _csrf field (Api.Html.csrfForm_); this is
// what the HTMX path actually sends.
document.addEventListener('htmx:configRequest', (event) => {
  const meta = document.querySelector('meta[name="csrf-token"]');
  const detail = (event as CustomEvent<{ headers: Record<string, string> }>).detail;
  if (meta) {
    detail.headers['X-CSRF-Token'] = meta.getAttribute('content') ?? '';
  }
});

document.addEventListener('alpine:init', () => {
  Alpine.data('inlineAssign', inlineAssign);
  Alpine.data('splitEditor', splitEditor);
  Alpine.data('reconcileCalc', reconcileCalc);
  Alpine.data('payeeCategoryMemory', payeeCategoryMemory);
  Alpine.data('importPreview', importPreview);
});

initShortcuts();
initCommandPalette();

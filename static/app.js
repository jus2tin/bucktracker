// Bucktracker's own static JS — plain ES6, no build step, loaded via
// <script defer src="/static/app.js">. Alpine.js components are
// registered via `Alpine.data`, never inline `x-data="{ ... }"` object
// literals: the vendored build is the CSP build (DECISIONS.md §12),
// which can't evaluate arbitrary inline JS expressions — only simple
// property/method references in directives, and calls into
// pre-registered `Alpine.data` factories.
//
// Server remains the sole source of truth: every component here is
// ephemeral local UI state only (what's visible right now), never
// persisted data, and never does currency math on floating-point
// numbers — only passing already-formatted euro strings through to a
// real HTMX form submission, which Haskell parses and computes on
// independently (Api.Money, integer cents).

// Parses a euro string ("-25.50", "12,34", "12") into integer cents,
// total: returns null instead of throwing on anything it can't make
// sense of. Mirrors Api.Money.parseSignedEuros's shape (not its exact
// validation — this is only ever a *preview*; Haskell is still the
// one source of truth on submit, see the module comment above).
function parseEuroCents(text) {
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

// The inverse of parseEuroCents, for displaying a live preview figure.
function formatEuroCents(cents) {
  const sign = cents < 0 ? '-' : '';
  const absValue = Math.abs(cents);
  const whole = Math.floor(absValue / 100);
  const frac = absValue % 100;
  return sign + whole + '.' + String(frac).padStart(2, '0');
}

// Backs the 'payeeCategoryMemory' Alpine component below (Step UX-5):
// a strictly ephemeral, client-side-only "last category used for this
// payee" convenience, never anything the server trusts or even sees
// as-is. See that component's own comment for the full picture.
const PAYEE_CATEGORY_STORAGE_KEY = 'bt:lastCategoryByPayee';
const PAYEE_CATEGORY_STORE_LIMIT = 200;

// Same normalization on both the read and write side, so "Albert
// Heijn" and "albert heijn " (leading/trailing whitespace, differing
// case) share one entry instead of two.
function normalizePayee(text) {
  return typeof text === 'string' ? text.trim().toLowerCase() : '';
}

// Never throws: a disabled/unavailable localStorage (a private window,
// a locked-down browser) or corrupted JSON both fall back to "no
// memory yet" instead of breaking the form around it.
function loadPayeeCategoryStore() {
  try {
    const raw = localStorage.getItem(PAYEE_CATEGORY_STORAGE_KEY);
    const parsed = raw ? JSON.parse(raw) : {};
    return parsed && typeof parsed === 'object' ? parsed : {};
  } catch {
    return {};
  }
}

// Sends the per-boot CSRF token (Api.Html.page's <meta name="csrf-token">)
// as X-CSRF-Token on every HTMX request — both <form hx-post> and bare
// <button hx-post> alike (Track B §2.4). The server's final CSRF check
// (Api.Middleware) accepts this header OR a non-JS form's hidden _csrf
// field (Api.Html.csrfForm_); this is what the HTMX path actually sends.
document.addEventListener('htmx:configRequest', (event) => {
  const meta = document.querySelector('meta[name="csrf-token"]');
  if (meta) {
    event.detail.headers['X-CSRF-Token'] = meta.getAttribute('content') || '';
  }
});

document.addEventListener('alpine:init', () => {
  // Backs the inline click-to-edit "Assigned" cell on /budget
  // (Api.Budget.assignedCell). Takes no arguments (AUDIT-06.1: never
  // interpolate a dynamic string into an x-data="..." expression) —
  // `init()` instead reads the euro string already rendered
  // server-side off the element's own data-initial-value attribute
  // (e.g. "50.00", matching reconcileCalc below). This component only
  // toggles between showing that text and showing an editable input
  // pre-filled with it; Haskell/Api.Money still owns parsing and
  // validating whatever the user actually submits.
  Alpine.data('inlineAssign', () => ({
    editing: false,
    value: '',
    displayValue: '',

    init() {
      this.value = this.$el.dataset.initialValue;
      this.displayValue = this.$el.dataset.initialValue;
      // Idiomorph patches this exact <form> in place on a
      // morph:outerHTML swap (e.g. POST /budget/assign, Copy Last
      // Month, Fund Recurring, Cover) instead of replacing it, so
      // init() never runs again when that mutation updates
      // data-initial-value server-side (MOD4A-01) — without this,
      // displayValue/value stay frozen at whatever they were before
      // the morph. Observing the attribute directly keeps both in
      // step with every such morph, not just the first page load.
      this.observer = new MutationObserver(() => {
        this.displayValue = this.$el.dataset.initialValue;
        if (!this.editing) this.value = this.displayValue;
      });
      this.observer.observe(this.$el, { attributes: true, attributeFilter: ['data-initial-value'] });
    },

    destroy() {
      this.observer.disconnect();
    },

    get notEditing() {
      return !this.editing;
    },

    startEdit() {
      this.value = this.displayValue;
      this.editing = true;
      this.$nextTick(() => this.$refs.input.focus());
    },

    cancelEdit() {
      this.value = this.displayValue;
      this.editing = false;
    },

    submitEdit() {
      // A second call (Enter then a trailing blur, or a doubled event)
      // on an already-closed edit is a no-op instead of a duplicate
      // POST.
      if (!this.editing) return;
      this.editing = false;
      // Nothing to save when the figure wasn't actually changed (MOD-4a)
      // — e.g. blurring straight out of a cell that was only opened and
      // never edited. Skips the round trip entirely instead of posting
      // the same value back to itself.
      if (this.value.trim() === this.displayValue.trim()) return;
      // requestSubmit (not submit()) fires the real "submit" event, so
      // HTMX's own hx-post/hx-target/hx-swap on the form still
      // intercepts it exactly as a click on a submit button would.
      this.$refs.form.requestSubmit();
    },

    // Bound to the input's own "blur" (MOD-4a, replacing a bare
    // "change" listener, which never fired on an unchanged value and
    // left a half-edited cell open): cleanly cancels when nothing
    // changed, saves once when it did — either way, exactly one path
    // out of "editing" per blur.
    handleBlur() {
      this.submitEdit();
    },

    // Row-to-row keyboard progression across every inline-assign cell
    // in the same table (MOD-4a) — dispatched by this exact input's
    // own keydown.arrow-down.prevent/keydown.arrow-up.prevent (Enter
    // instead dispatches submitEdit()), so an arrow key never also
    // moves a native text-cursor or scrolls the page. Clicking the
    // next row's own display span re-enters that row's *own* Alpine scope
    // (startEdit() there already focuses its input on $nextTick),
    // rather than reaching into another component's private state
    // directly.
    moveRow(direction) {
      const cell = this.$el.closest('td, th');
      const row = cell ? cell.closest('tr') : null;
      if (!row) return;
      let target = direction > 0 ? row.nextElementSibling : row.previousElementSibling;
      while (target && !target.querySelector('.inline-assign-display')) {
        target = direction > 0 ? target.nextElementSibling : target.previousElementSibling;
      }
      const display = target && target.querySelector('.inline-assign-display');
      if (display) display.click();
    },
  }));

  // Backs the spending form's split editor (Api.Transactions
  // .newSpendingForm). Deliberately no x-for/<template>: "Add"/
  // "Remove" just clone or remove a plain .split-line DOM node inside
  // $refs.lines — every line's inputs already share the same name
  // attributes (lineCategoryId/lineAmount) regardless of how many
  // lines exist, so there's no per-row indexing to keep in sync, and
  // this sidesteps needing more elaborate templating support from the
  // CSP build. Haskell/Domain.Transaction is still what actually
  // derives the transaction's total from whichever lines are
  // submitted (Invariant 3) — this is only a live preview.
  Alpine.data('splitEditor', () => ({
    receiptTotal: '',
    remainingLabel: '',

    addLine() {
      const lines = this.$refs.lines;
      const clone = lines.lastElementChild.cloneNode(true);
      const amountInput = clone.querySelector('input[name="lineAmount"]');
      if (amountInput) {
        amountInput.value = '';
        amountInput.removeAttribute('value');
      }
      // AUDIT-06.2: a new line must never silently inherit the row it
      // was cloned from having a since-archived category selected —
      // strip that option (Api.Transactions.categoryOption marks it
      // with data-archived-extra) and fall back to the select's first
      // (always-active) option instead.
      clone.querySelectorAll('option[data-archived-extra]').forEach((option) => option.remove());
      const categorySelect = clone.querySelector('select[name="lineCategoryId"]');
      if (categorySelect) categorySelect.selectedIndex = 0;
      lines.appendChild(clone);
      this.recalc();
    },

    removeLine(event) {
      const lines = this.$refs.lines;
      if (lines.children.length > 1) {
        event.target.closest('.split-line').remove();
      }
      this.recalc();
    },

    recalc() {
      const total = parseEuroCents(this.receiptTotal);
      if (total === null) {
        this.remainingLabel = '';
        return;
      }
      const amountInputs = this.$refs.lines.querySelectorAll('input[name="lineAmount"]');
      let sum = 0;
      amountInputs.forEach((input) => {
        sum += parseEuroCents(input.value) ?? 0;
      });
      const remaining = total - sum;
      const doneMarker = remaining === 0 ? ' ✓' : '';
      this.remainingLabel = 'Unallocated: ' + formatEuroCents(remaining) + doneMarker;
    },
  }));

  // Backs the reconcile form on /accounts (Api.Accounts.reconcileForm).
  // clearedCents comes from the element's own data-cleared-cents
  // attribute (the server-computed Domain.Budget.clearedBalance, in
  // integer cents) — this component only ever previews
  // Cleared - Statement = Difference as the user types; whether they
  // actually match, and whether to write anything, is still decided
  // server-side in Api.Accounts.reconcileAccountHandler.
  Alpine.data('reconcileCalc', () => ({
    statementBalance: '',
    differenceLabel: '',

    recalc() {
      // Read directly off the element every call, never cached in
      // init() (MOD4A-02) — an OOB morph:outerHTML swap of
      // #accounts-strip (clearing/unclearing a transaction,
      // reconciling an account) patches this exact
      // <form x-data="reconcileCalc()">'s own data-cleared-cents in
      // place without re-running init(), so a cached value would go
      // stale the moment that happens.
      const clearedCents = Number.parseInt(this.$el.dataset.clearedCents, 10) || 0;
      const statementCents = parseEuroCents(this.statementBalance);
      if (statementCents === null) {
        this.differenceLabel = '';
        return;
      }
      const difference = clearedCents - statementCents;
      const matchMarker = difference === 0 ? ' ✓' : '';
      this.differenceLabel =
        'Cleared ' + formatEuroCents(clearedCents) +
        ' - Statement ' + formatEuroCents(statementCents) +
        ' = Difference ' + formatEuroCents(difference) + matchMarker;
    },
  }));

  // Backs the Import Preview table (Api.Import.previewTable, Track C
  // §4.2). Takes no arguments: applyToSamePayee reads everything it
  // needs off the <select> that actually fired "change" ($event.target)
  // and its own data-payee attribute (set server-side from the parsed
  // statement row), never a dynamically interpolated x-data expression
  // or x-on handler. Only fills rows sharing that exact payee when the
  // user picked a category — never a transfer/inflow action, which are
  // specific to one row's own counterparty match, not generalizable to
  // "every row with this payee". This is purely a client-side
  // convenience: Api.Import.commitRow still re-reads whatever each
  // row's own <select> ends up holding at submit time.
  // Backs /transactions' "+ New Expense" drawer (Api.View.Transactions
  // .Forms.newSpendingForm, Step UX-5): a purely client-side, ephemeral
  // convenience that remembers which category was last chosen for a
  // given payee and pre-selects it next time the same payee is typed —
  // nothing here is ever sent to the server as-is, and nothing here is
  // authoritative. The server (Api.Transactions, Domain.Validation)
  // still independently validates the payee and re-checks the chosen
  // category exists and isn't archived on every submit, exactly as it
  // already did before this existed; losing localStorage (a private
  // window, a cleared cache, a disabled API) only loses the
  // pre-selection convenience, never anything the server itself needs.
  // This is also *only* wired up on the create ("+ New Expense") form,
  // never the edit form, which already shows the transaction's real,
  // previously-saved category and has no business guessing a different
  // one. Superseded once Track G's persistent, server-side
  // "payee_rules" table (migration 0008) ships; until then this is the
  // one place any such memory lives.
  Alpine.data('payeeCategoryMemory', () => ({
    // True once the user has manually changed *any* category <select>
    // on this one form instance (via the delegated x-on:change below,
    // which 'newSpendingForm' attaches to the whole <details> so it
    // also covers every split line splitEditor() clones afterward) —
    // from then on, typing/blurring the payee field never overwrites
    // whatever the user already picked themselves.
    categoryTouched: false,

    trackCategoryTouch(event) {
      if (event.target.matches('select[name="lineCategoryId"]')) {
        this.categoryTouched = true;
      }
    },

    // Pre-selects the payee's remembered category (if any) the moment
    // its own <input> fires change/blur — never on every keystroke, and
    // never once the user has already touched a category <select>
    // themselves this form instance.
    onPayeeChange(event) {
      if (this.categoryTouched) return;
      const payee = normalizePayee(event.target.value);
      if (!payee) return;
      const form = event.target.closest('form');
      const select = form && form.querySelector('select[name="lineCategoryId"]');
      if (!select) return;
      const rememberedCid = loadPayeeCategoryStore()[payee];
      if (!rememberedCid) return;
      for (const option of select.options) {
        if (option.value === rememberedCid && !option.hasAttribute('data-archived-extra')) {
          select.value = rememberedCid;
          return;
        }
      }
    },

    // On submit, remembers this payee's *first* split line's currently
    // selected category — skipped for a blank payee, an empty
    // selection, or one that happens to land on a since-archived
    // data-archived-extra option (Api.View.Transactions.Forms
    // .categoryOption). Wrapped in try/catch end-to-end: a disabled or
    // full localStorage must never block the real submit this listener
    // rides along with.
    rememberPayeeCategory(event) {
      try {
        const form = event.target;
        const payeeInput = form.querySelector('input[name="payee"]');
        const select = form.querySelector('select[name="lineCategoryId"]');
        if (!payeeInput || !select) return;
        const payee = normalizePayee(payeeInput.value);
        if (!payee) return;
        const chosen = select.options[select.selectedIndex];
        if (!chosen || !chosen.value || chosen.hasAttribute('data-archived-extra')) return;
        const store = loadPayeeCategoryStore();
        delete store[payee];
        store[payee] = chosen.value;
        const keys = Object.keys(store);
        for (let i = 0; i < keys.length - PAYEE_CATEGORY_STORE_LIMIT; i++) {
          delete store[keys[i]];
        }
        localStorage.setItem(PAYEE_CATEGORY_STORAGE_KEY, JSON.stringify(store));
      } catch {
        // localStorage disabled/full — this memory is strictly
        // ephemeral UI convenience, never worth failing the submit for.
      }
    },
  }));

  Alpine.data('importPreview', () => ({
    applyToSamePayee(event) {
      const changed = event.target;
      if (!changed.value.startsWith('category:')) return;
      const payee = changed.dataset.payee;
      const table = changed.closest('table');
      if (!table || !payee) return;
      table.querySelectorAll('select[data-payee]').forEach((select) => {
        if (select !== changed && select.dataset.payee === payee) {
          select.value = changed.value;
        }
      });
    },
  }));
});

// Opens one of the <details> entry drawers on /transactions
// (Api.Transactions.newInflowForm/newSpendingForm/newTransferForm),
// mimicking the native exclusive-<details> behavior the
// `name="entry-drawer"` attribute (Api.Transactions) asks browsers
// for, so keyboard shortcuts behave identically even in a browser
// without HTMLDetailsElement.prototype.name support.
function openEntryDrawer(details) {
  // Scoped to this exact drawer group (Api.View.Transactions.Forms
  // .drawerGroupName's own "entry-drawer"/"quick-add-drawer") when it
  // has one (MOD-4a), so opening the toolbar's drawer never also
  // closes the quick-add dialog's separate copy, or vice versa.
  const selector = details.name
    ? `details.entry-drawer[name="${CSS.escape(details.name)}"][open]`
    : 'details.entry-drawer[open]';
  document.querySelectorAll(selector).forEach((open) => {
    if (open !== details) open.open = false;
  });
  details.open = true;
  const firstField = details.querySelector('input:not([type="hidden"]), select');
  if (firstField) firstField.focus();
}

// The global "+ Transaction" dialog (Api.Html's <dialog
// id="global-tx-dialog">, Track UX Step UX-2): a native <dialog>, not
// an Alpine component — showModal()/Escape-to-close are both already
// handled by the browser itself, so there's no focus trap to get
// wrong by hand. One delegated click listener covers every page
// (#global-add-tx-btn lives in the shared nav, present on every page)
// and every dialog's own close button (data-close-dialog, in case a
// future dialog besides #global-tx-dialog needs the same pattern).
document.addEventListener('click', (event) => {
  const addBtn = event.target.closest('#global-add-tx-btn');
  if (addBtn) {
    // MOD-4a: showModal() moves to the htmx:afterSwap listener below,
    // right before focusing the first field — opening the dialog here,
    // immediately, raced the still-in-flight GET and flashed an empty
    // dialog for one frame before #global-tx-body actually had content.
    htmx.ajax('GET', addBtn.dataset.quickAddUrl, '#global-tx-body');
    return;
  }
  const closeBtn = event.target.closest('[data-close-dialog]');
  if (closeBtn) {
    const dialog = document.getElementById(closeBtn.dataset.closeDialog);
    if (dialog) dialog.close();
  }
});

// Opens #global-tx-dialog (if not already open) and focuses the
// quick-add panel's first field once it's actually swapped into
// #global-tx-body (Api.Transactions.quickAddHandler) — checked by id
// so this doesn't steal focus, or pop the dialog open, from an
// unrelated swap elsewhere on the page.
document.addEventListener('htmx:afterSwap', (event) => {
  if (event.target.id !== 'global-tx-body') return;
  const dialog = document.getElementById('global-tx-dialog');
  if (dialog && !dialog.open) dialog.showModal();
  const firstField = event.target.querySelector('input:not([type="hidden"]), select');
  if (firstField) firstField.focus();
});

// Fallback light-dismiss for browsers without closedby="any" support
// (MOD-4a) — a native click on the <dialog> element itself only ever
// fires when the click lands on its own backdrop (a click inside
// <article> stops there and never reaches <dialog>, since it's a
// descendant of the event target, not the target itself).
document.addEventListener('click', (event) => {
  if (event.target instanceof HTMLDialogElement && event.target.id === 'global-tx-dialog') {
    event.target.close();
  }
});

// Global keyboard shortcuts: n/i/t open an entry drawer, Escape closes
// whichever is open. Plain DOM, not an Alpine component — this has no
// per-element state of its own, just document-level key handling, so
// it runs independently of Alpine's lifecycle entirely.
document.addEventListener('keydown', (event) => {
  if (event.key === 'Escape') {
    // Scoped to this site's own disclosure/drawer widgets (MOD-4a) —
    // never the unrelated <details open> spending-breakdown sections
    // on /reports (Api.Reports.spendingBreakdown), which Escape must
    // leave alone.
    document
      .querySelectorAll(
        'details.entry-drawer[open], details.edit-toggle[open], details.rename-toggle[open], details.cover-drawer[open], details.strip-reconcile-drawer[open], details.nav-more[open]'
      )
      .forEach((details) => {
        details.open = false;
      });
    return;
  }

  const target = event.target;
  const isTyping =
    target &&
    (target.tagName === 'INPUT' ||
      target.tagName === 'TEXTAREA' ||
      target.tagName === 'SELECT' ||
      target.isContentEditable);
  if (isTyping || event.metaKey || event.ctrlKey || event.altKey) return;

  // "n" prefers the /transactions toolbar's own drawer when it's on
  // the page; everywhere else it opens the global +Transaction dialog
  // instead (Track UX Step UX-2) — "i"/"t" stay /transactions-only,
  // since the global dialog's own quick-add panel already offers all
  // three forms together.
  if (event.key === 'n') {
    const expenseDetails = document.getElementById('new-expense-details');
    if (expenseDetails) {
      openEntryDrawer(expenseDetails);
    } else {
      const addBtn = document.getElementById('global-add-tx-btn');
      if (addBtn) addBtn.click();
    }
    return;
  }

  const detailsIdByKey = {
    i: 'new-inflow-details',
    t: 'new-transfer-details',
  };
  const detailsId = detailsIdByKey[event.key];
  if (!detailsId) return;

  const details = document.getElementById(detailsId);
  if (details) openEntryDrawer(details);
});

/** Opens one of the <details> entry drawers on /transactions
 * (Api.Transactions.newInflowForm/newSpendingForm/newTransferForm),
 * mimicking the native exclusive-<details> behavior the
 * `name="entry-drawer"` attribute (Api.Transactions) asks browsers
 * for, so keyboard shortcuts behave identically even in a browser
 * without HTMLDetailsElement.prototype.name support. */
export function openEntryDrawer(details: HTMLDetailsElement): void {
  // Scoped to this exact drawer group (Api.View.Transactions.Forms
  // .drawerGroupName's own "entry-drawer"/"quick-add-drawer") when it
  // has one (MOD-4a), so opening the toolbar's drawer never also
  // closes the quick-add dialog's separate copy, or vice versa.
  const selector = details.getAttribute('name')
    ? `details.entry-drawer[name="${CSS.escape(details.getAttribute('name') ?? '')}"][open]`
    : 'details.entry-drawer[open]';
  document.querySelectorAll<HTMLDetailsElement>(selector).forEach((open) => {
    if (open !== details) open.open = false;
  });
  details.open = true;
  const firstField = details.querySelector<HTMLElement>('input:not([type="hidden"]), select');
  if (firstField) firstField.focus();
}

type QuickAddKind = 'expense' | 'inflow' | 'transfer';

const TOOLBAR_DRAWER_ID: Record<QuickAddKind, string> = {
  expense: 'new-expense-details',
  inflow: 'new-inflow-details',
  transfer: 'new-transfer-details',
};

const QUICK_ADD_DRAWER_ID: Record<QuickAddKind, string> = {
  expense: 'quick-add-expense-details',
  inflow: 'quick-add-inflow-details',
  transfer: 'quick-add-transfer-details',
};

// Set by openQuickAddEntry just before it falls back to the global
// dialog's GET (#global-tx-body is still empty at that point), read
// once by the htmx:afterSwap listener below once that GET's content
// actually lands — so it can open that *specific* drawer inside the
// freshly-swapped quick-add panel, instead of just focusing whichever
// field happens to come first in DOM order.
let pendingQuickAddKind: QuickAddKind | null = null;

/** Opens the given kind of entry drawer wherever it can — the
 * /transactions toolbar's own copy when the page has one, otherwise
 * the global "+ Transaction" dialog's matching drawer once its
 * content loads (Command Palette §3.3: every "New ..." quick action
 * must do something useful from *any* page, not just /transactions). */
export function openQuickAddEntry(kind: QuickAddKind): void {
  const details = document.getElementById(TOOLBAR_DRAWER_ID[kind]);
  if (details instanceof HTMLDetailsElement) {
    openEntryDrawer(details);
    return;
  }
  const addBtn = document.getElementById('global-add-tx-btn');
  if (!(addBtn instanceof HTMLElement)) return;
  pendingQuickAddKind = kind;
  addBtn.click();
}

/** Registers every global, document-level UI behavior that isn't its
 * own Alpine component: the scoped Escape listener, n/i/t drawer
 * shortcuts, and the global "+ Transaction" dialog's open/close
 * wiring (Api.Html.globalTxDialog, Track UX Step UX-2). Called once
 * from main.ts — kept as an explicit init function (not top-level
 * side effects) so this module is safe to import without immediately
 * registering listeners twice if it's ever imported from more than
 * one entry point. */
export function initShortcuts(): void {
  // The global "+ Transaction" dialog: a native <dialog>, not an
  // Alpine component — showModal()/Escape-to-close are both already
  // handled by the browser itself, so there's no focus trap to get
  // wrong by hand. One delegated click listener covers every page
  // (#global-add-tx-btn lives in the shared nav, present on every
  // page) and every dialog's own close button (data-close-dialog, in
  // case a future dialog besides #global-tx-dialog needs the same
  // pattern).
  document.addEventListener('click', (event) => {
    if (!(event.target instanceof Element)) return;
    const addBtn = event.target.closest('#global-add-tx-btn');
    if (addBtn instanceof HTMLElement) {
      // MOD-4a: showModal() moves to the htmx:afterSwap listener
      // below, right before focusing the first field — opening the
      // dialog here, immediately, raced the still-in-flight GET and
      // flashed an empty dialog for one frame before #global-tx-body
      // actually had content.
      const url = addBtn.dataset.quickAddUrl;
      if (url) htmx.ajax('GET', url, '#global-tx-body');
      return;
    }
    const closeBtn = event.target.closest<HTMLElement>('[data-close-dialog]');
    if (closeBtn) {
      const dialog = document.getElementById(closeBtn.dataset.closeDialog ?? '');
      if (dialog instanceof HTMLDialogElement) dialog.close();
    }
  });

  // Opens #global-tx-dialog (if not already open) and focuses the
  // quick-add panel's first field once it's actually swapped into
  // #global-tx-body (Api.Transactions.quickAddHandler) — checked by
  // id so this doesn't steal focus, or pop the dialog open, from an
  // unrelated swap elsewhere on the page.
  document.addEventListener('htmx:afterSwap', (event) => {
    if (!(event.target instanceof HTMLElement) || event.target.id !== 'global-tx-body') return;
    const dialog = document.getElementById('global-tx-dialog');
    if (dialog instanceof HTMLDialogElement && !dialog.open) dialog.showModal();
    const kind = pendingQuickAddKind;
    pendingQuickAddKind = null;
    if (kind) {
      const specific = event.target.querySelector(`#${QUICK_ADD_DRAWER_ID[kind]}`);
      if (specific instanceof HTMLDetailsElement) {
        openEntryDrawer(specific);
        return;
      }
    }
    const firstField = event.target.querySelector<HTMLElement>('input:not([type="hidden"]), select');
    if (firstField) firstField.focus();
  });

  // Fallback light-dismiss for browsers without closedby="any"
  // support (MOD-4a) — a native click on the <dialog> element itself
  // only ever fires when the click lands on its own backdrop (a click
  // inside <article> stops there and never reaches <dialog>, since
  // it's a descendant of the event target, not the target itself).
  document.addEventListener('click', (event) => {
    if (event.target instanceof HTMLDialogElement && event.target.id === 'global-tx-dialog') {
      event.target.close();
    }
  });

  // Global keyboard shortcuts: n/i/t open an entry drawer, Escape
  // closes whichever is open. Plain DOM, not an Alpine component —
  // this has no per-element state of its own, just document-level key
  // handling, so it runs independently of Alpine's lifecycle entirely.
  document.addEventListener('keydown', (event) => {
    if (event.key === 'Escape') {
      // Scoped to this site's own <details>-based disclosure/drawer
      // widgets (MOD-4a) — never the unrelated <details open>
      // spending-breakdown sections on /reports
      // (Api.Reports.spendingBreakdown), which Escape must leave
      // alone. .cover-drawer/.rename-toggle/.strip-reconcile-drawer
      // dropped (MOD-4b): all three are now native popover="auto"
      // elements, which the browser already closes on Escape itself,
      // with nothing left here to do for them.
      document
        .querySelectorAll<HTMLDetailsElement>('details.entry-drawer[open], details.edit-toggle[open], details.nav-more[open]')
        .forEach((details) => {
          details.open = false;
        });
      return;
    }

    const target = event.target;
    const isTyping =
      target instanceof HTMLElement &&
      (target.tagName === 'INPUT' ||
        target.tagName === 'TEXTAREA' ||
        target.tagName === 'SELECT' ||
        target.isContentEditable);
    if (isTyping || event.metaKey || event.ctrlKey || event.altKey) return;

    // "n" prefers the /transactions toolbar's own drawer when it's on
    // the page; everywhere else it opens the global +Transaction
    // dialog instead (Track UX Step UX-2) — "i"/"t" stay
    // /transactions-only, since the global dialog's own quick-add
    // panel already offers all three forms together (the Command
    // Palette's own "New Inflow"/"New Transfer" actions use the
    // fuller-fallback openQuickAddEntry instead — see that function's
    // own comment for why the two deliberately differ).
    if (event.key === 'n') {
      openQuickAddEntry('expense');
      return;
    }

    const detailsIdByKey: Record<string, string> = {
      i: 'new-inflow-details',
      t: 'new-transfer-details',
    };
    const detailsId = detailsIdByKey[event.key];
    if (!detailsId) return;

    const details = document.getElementById(detailsId);
    if (details instanceof HTMLDetailsElement) openEntryDrawer(details);
  });
}

import { openQuickAddEntry } from './shortcuts.js';

interface PaletteItem {
  label: string;
  hint: string;
  action: () => void;
}

const ROUTES: ReadonlyArray<readonly [string, string]> = [
  ['Budget', '/budget'],
  ['Transactions', '/transactions'],
  ['Reports', '/reports'],
  ['Forecast', '/forecast'],
  ['Recurring', '/recurring'],
  ['Import', '/import'],
  ['Export', '/export'],
  ['Accounts & Backups', '/accounts'],
  ['Settings', '/settings'],
];

function buildRouteItems(): PaletteItem[] {
  return ROUTES.map(([label, href]) => ({
    label,
    hint: href,
    action: () => {
      window.location.href = href;
    },
  }));
}

// The account name alone, without the balance figure also nested
// inside the same <a> (Api.View.Common.stripChip) — cloning and
// stripping that nested .strip-acc-balance <span> instead of touching
// .innerHTML anywhere (strict CSP, never trust-but-verify: there is
// nothing here to trust in the first place, since this only ever
// reads the server's own already-rendered text back out again).
function accountLabel(link: HTMLAnchorElement): string {
  const clone = link.cloneNode(true);
  if (!(clone instanceof HTMLElement)) return link.href;
  clone.querySelector('.strip-acc-balance')?.remove();
  return clone.textContent?.trim() || link.href;
}

function buildAccountItems(): PaletteItem[] {
  const strip = document.getElementById('accounts-strip');
  if (!strip) return [];
  const links = strip.querySelectorAll<HTMLAnchorElement>('a.strip-acc-link[href]');
  return Array.from(links).map((link) => ({
    label: accountLabel(link),
    hint: 'Account',
    action: () => {
      window.location.href = link.href;
    },
  }));
}

// Matched purely by its own exact, rendered button text
// (Api.View.Budget.rtaBar) — neither button carries an id or
// data-* hook of its own, and this is the one place anything other
// than a direct click ever needs to find them.
function findSubmitButtonByText(text: string): HTMLButtonElement | null {
  const buttons = document.querySelectorAll<HTMLButtonElement>('button[type="submit"]');
  for (const button of buttons) {
    if (button.textContent?.trim() === text) return button;
  }
  return null;
}

function buildQuickActionItems(): PaletteItem[] {
  const items: PaletteItem[] = [
    { label: 'New Expense', hint: 'Quick action', action: () => openQuickAddEntry('expense') },
    { label: 'New Inflow', hint: 'Quick action', action: () => openQuickAddEntry('inflow') },
    { label: 'New Transfer', hint: 'Quick action', action: () => openQuickAddEntry('transfer') },
  ];
  const copyLastMonth = findSubmitButtonByText('Copy Last Month');
  if (copyLastMonth) {
    items.push({ label: 'Copy Last Month', hint: 'Quick action', action: () => copyLastMonth.click() });
  }
  const fundRecurring = findSubmitButtonByText('Fund Recurring');
  if (fundRecurring) {
    items.push({ label: 'Fund Recurring', hint: 'Quick action', action: () => fundRecurring.click() });
  }
  return items;
}

function buildIndex(): PaletteItem[] {
  return [...buildRouteItems(), ...buildAccountItems(), ...buildQuickActionItems()];
}

/** Wires up the global ⌘K / Ctrl+K command palette (Api.Html's
 * <dialog id="cmd-palette">, MOD-4b §3.3): opens on the trigger
 * button/shortcut, builds a fresh in-memory index of routes, this
 * page's own accounts-strip entries, and quick actions every time it
 * opens (never once at load, since the strip and the budget-only
 * action buttons both vary by page/content), filters by substring as
 * the user types, and renders results via safe textContent-only DOM
 * construction — never innerHTML. */
export function initCommandPalette(): void {
  const dialogEl = document.getElementById('cmd-palette');
  const inputEl = document.getElementById('cmd-palette-input');
  const listEl = document.getElementById('cmd-palette-results');
  const trigger = document.getElementById('cmd-palette-btn');
  if (!(dialogEl instanceof HTMLDialogElement) || !(inputEl instanceof HTMLInputElement) || !(listEl instanceof HTMLUListElement)) {
    return;
  }
  // Re-bound to freshly, explicitly typed consts (rather than relying
  // on the guard above narrowing dialogEl/inputEl/listEl themselves
  // inside the nested closures below): a plain, static type on the
  // binding itself needs no cross-closure flow analysis to hold.
  const dialog: HTMLDialogElement = dialogEl;
  const input: HTMLInputElement = inputEl;
  const list: HTMLUListElement = listEl;

  let items: PaletteItem[] = [];
  let activeIndex = -1;

  function currentFiltered(): PaletteItem[] {
    const query = input.value.trim().toLowerCase();
    if (query === '') return items;
    return items.filter((item) => item.label.toLowerCase().includes(query));
  }

  function render(filtered: PaletteItem[], selected: number): void {
    activeIndex = filtered.length === 0 ? -1 : Math.min(Math.max(selected, 0), filtered.length - 1);
    list.textContent = '';
    filtered.forEach((item, index) => {
      const li = document.createElement('li');
      li.id = `cmd-palette-option-${index}`;
      li.setAttribute('role', 'option');
      li.setAttribute('aria-selected', index === activeIndex ? 'true' : 'false');
      if (index === activeIndex) li.classList.add('cmd-palette-active');
      const label = document.createElement('span');
      label.className = 'cmd-palette-label';
      label.textContent = item.label;
      li.appendChild(label);
      const hint = document.createElement('span');
      hint.className = 'cmd-palette-hint';
      hint.textContent = item.hint;
      li.appendChild(hint);
      // mousedown (not click): fires before the input's own blur, so
      // activating a result by pointer never has to fight the dialog
      // over which "close" wins first.
      li.addEventListener('mousedown', (event) => {
        event.preventDefault();
        activate(item);
      });
      list.appendChild(li);
    });
  }

  function activate(item: PaletteItem): void {
    closePalette();
    item.action();
  }

  function openPalette(): void {
    items = buildIndex();
    input.value = '';
    render(items, 0);
    if (!dialog.open) dialog.showModal();
    input.focus();
  }

  function closePalette(): void {
    if (dialog.open) dialog.close();
  }

  input.addEventListener('input', () => render(currentFiltered(), 0));

  input.addEventListener('keydown', (event) => {
    if (event.key === 'ArrowDown') {
      event.preventDefault();
      render(currentFiltered(), activeIndex + 1);
    } else if (event.key === 'ArrowUp') {
      event.preventDefault();
      render(currentFiltered(), activeIndex - 1);
    } else if (event.key === 'Enter') {
      event.preventDefault();
      const chosen = currentFiltered()[activeIndex];
      if (chosen) activate(chosen);
    }
  });

  trigger?.addEventListener('click', openPalette);

  document.addEventListener('keydown', (event) => {
    const comboKey = event.key === 'k' || event.key === 'K';
    if (!comboKey || !(event.metaKey || event.ctrlKey)) return;
    event.preventDefault();
    openPalette();
  });

  // Fallback light-dismiss for browsers without closedby="any"
  // support, same reasoning as #global-tx-dialog's own fallback in
  // shortcuts.ts.
  dialog.addEventListener('click', (event) => {
    if (event.target === dialog) closePalette();
  });
}

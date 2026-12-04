/** Backs /transactions' "+ New Expense" drawer (Api.View.Transactions
 * .Forms.newSpendingForm, Step UX-5): a purely client-side, ephemeral
 * convenience that remembers which category was last chosen for a
 * given payee and pre-selects it next time the same payee is typed —
 * nothing here is ever sent to the server as-is, and nothing here is
 * authoritative. The server (Api.Transactions, Domain.Validation)
 * still independently validates the payee and re-checks the chosen
 * category exists and isn't archived on every submit, exactly as it
 * already did before this existed; losing localStorage (a private
 * window, a cleared cache, a disabled API) only loses the
 * pre-selection convenience, never anything the server itself needs.
 * This is also *only* wired up on the create ("+ New Expense") form,
 * never the edit form, which already shows the transaction's real,
 * previously-saved category and has no business guessing a different
 * one. Superseded once Track G's persistent, server-side
 * "payee_rules" table (migration 0008) ships; until then this is the
 * one place any such memory lives. */
const PAYEE_CATEGORY_STORAGE_KEY = 'bt:lastCategoryByPayee';
const PAYEE_CATEGORY_STORE_LIMIT = 200;

type PayeeCategoryStore = Record<string, string>;

// Same normalization on both the read and write side, so "Albert
// Heijn" and "albert heijn " (leading/trailing whitespace, differing
// case) share one entry instead of two.
function normalizePayee(text: string): string {
  return typeof text === 'string' ? text.trim().toLowerCase() : '';
}

// Never throws: a disabled/unavailable localStorage (a private
// window, a locked-down browser) or corrupted JSON both fall back to
// "no memory yet" instead of breaking the form around it.
function loadPayeeCategoryStore(): PayeeCategoryStore {
  try {
    const raw = localStorage.getItem(PAYEE_CATEGORY_STORAGE_KEY);
    const parsed = raw ? JSON.parse(raw) : {};
    return parsed && typeof parsed === 'object' ? (parsed as PayeeCategoryStore) : {};
  } catch {
    return {};
  }
}

export class PayeeCategoryMemory {
  // True once the user has manually changed *any* category <select>
  // on this one form instance (via the delegated x-on:change below,
  // which 'newSpendingForm' attaches to the whole <details> so it
  // also covers every split line SplitEditor clones afterward) — from
  // then on, typing/blurring the payee field never overwrites
  // whatever the user already picked themselves.
  categoryTouched = false;

  trackCategoryTouch(event: Event): void {
    if (event.target instanceof Element && event.target.matches('select[name="lineCategoryId"]')) {
      this.categoryTouched = true;
    }
  }

  // Pre-selects the payee's remembered category (if any) the moment
  // its own <input> fires change/blur — never on every keystroke, and
  // never once the user has already touched a category <select>
  // themselves this form instance.
  onPayeeChange(event: Event): void {
    if (this.categoryTouched) return;
    if (!(event.target instanceof HTMLInputElement)) return;
    const payee = normalizePayee(event.target.value);
    if (!payee) return;
    const form = event.target.closest('form');
    const select = form?.querySelector('select[name="lineCategoryId"]');
    if (!(select instanceof HTMLSelectElement)) return;
    const rememberedCid = loadPayeeCategoryStore()[payee];
    if (!rememberedCid) return;
    for (const option of select.options) {
      if (option.value === rememberedCid && !option.hasAttribute('data-archived-extra')) {
        select.value = rememberedCid;
        return;
      }
    }
  }

  // On submit, remembers this payee's *first* split line's currently
  // selected category — skipped for a blank payee, an empty
  // selection, or one that happens to land on a since-archived
  // data-archived-extra option (Api.View.Transactions.Forms
  // .categoryOption). Wrapped in try/catch end-to-end: a disabled or
  // full localStorage must never block the real submit this listener
  // rides along with.
  rememberPayeeCategory(event: Event): void {
    try {
      const form = event.target;
      if (!(form instanceof HTMLFormElement)) return;
      const payeeInput = form.querySelector('input[name="payee"]');
      const select = form.querySelector('select[name="lineCategoryId"]');
      if (!(payeeInput instanceof HTMLInputElement) || !(select instanceof HTMLSelectElement)) return;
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
  }
}

export function payeeCategoryMemory(): PayeeCategoryMemory {
  return new PayeeCategoryMemory();
}

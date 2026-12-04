import { formatEuroCents, parseEuroCents } from './money.js';
import type { AlpineMagics } from './alpine-types.js';

/** Backs the spending form's split editor (Api.Transactions
 * .newSpendingForm). Deliberately no x-for/<template>: "Add"/"Remove"
 * just clone or remove a plain .split-line DOM node inside
 * $refs.lines — every line's inputs already share the same name
 * attributes (lineCategoryId/lineAmount) regardless of how many lines
 * exist, so there's no per-row indexing to keep in sync, and this
 * sidesteps needing more elaborate templating support from the CSP
 * build. Haskell/Domain.Transaction is still what actually derives
 * the transaction's total from whichever lines are submitted
 * (Invariant 3) — this is only a live preview. */
export class SplitEditor {
  receiptTotal = '';
  remainingLabel = '';

  declare $el: AlpineMagics['$el'];
  declare $refs: AlpineMagics['$refs'];
  declare $nextTick: AlpineMagics['$nextTick'];

  addLine(): void {
    const lines = this.$refs.lines;
    const clone = lines.lastElementChild?.cloneNode(true);
    if (!(clone instanceof HTMLElement)) return;
    const amountInput = clone.querySelector('input[name="lineAmount"]');
    if (amountInput instanceof HTMLInputElement) {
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
    if (categorySelect instanceof HTMLSelectElement) categorySelect.selectedIndex = 0;
    lines.appendChild(clone);
    this.recalc();
  }

  removeLine(event: Event): void {
    const lines = this.$refs.lines;
    if (lines.children.length > 1 && event.target instanceof Element) {
      event.target.closest('.split-line')?.remove();
    }
    this.recalc();
  }

  recalc(): void {
    const total = parseEuroCents(this.receiptTotal);
    if (total === null) {
      this.remainingLabel = '';
      return;
    }
    const amountInputs = this.$refs.lines.querySelectorAll<HTMLInputElement>('input[name="lineAmount"]');
    let sum = 0;
    amountInputs.forEach((input) => {
      sum += parseEuroCents(input.value) ?? 0;
    });
    const remaining = total - sum;
    const doneMarker = remaining === 0 ? ' ✓' : '';
    this.remainingLabel = 'Unallocated: ' + formatEuroCents(remaining) + doneMarker;
  }
}

export function splitEditor(): SplitEditor {
  return new SplitEditor();
}

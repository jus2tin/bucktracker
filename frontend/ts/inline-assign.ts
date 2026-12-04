import type { AlpineMagics } from './alpine-types.js';

/** Backs the inline click-to-edit "Assigned" cell on /budget
 * (Api.Budget.assignedCell). Takes no constructor arguments
 * (AUDIT-06.1: never interpolate a dynamic string into an
 * x-data="..." expression) — `init()` instead reads the euro string
 * already rendered server-side off the element's own
 * data-initial-value attribute (e.g. "50.00", matching ReconcileCalc
 * below). This component only toggles between showing that text and
 * showing an editable input pre-filled with it; Haskell/Api.Money
 * still owns parsing and validating whatever the user actually
 * submits. */
export class InlineAssign {
  editing = false;
  value = '';
  displayValue = '';
  private observer: MutationObserver | undefined;

  declare $el: AlpineMagics['$el'];
  declare $refs: AlpineMagics['$refs'];
  declare $nextTick: AlpineMagics['$nextTick'];

  init(): void {
    this.value = this.$el.dataset.initialValue ?? '';
    this.displayValue = this.$el.dataset.initialValue ?? '';
    // Idiomorph patches this exact <form> in place on a
    // morph:outerHTML swap (e.g. POST /budget/assign, Copy Last
    // Month, Fund Recurring, Cover) instead of replacing it, so
    // init() never runs again when that mutation updates
    // data-initial-value server-side (MOD4A-01) — without this,
    // displayValue/value stay frozen at whatever they were before
    // the morph. Observing the attribute directly keeps both in
    // step with every such morph, not just the first page load.
    this.observer = new MutationObserver(() => {
      this.displayValue = this.$el.dataset.initialValue ?? '';
      if (!this.editing) this.value = this.displayValue;
    });
    this.observer.observe(this.$el, { attributes: true, attributeFilter: ['data-initial-value'] });
  }

  destroy(): void {
    this.observer?.disconnect();
  }

  get notEditing(): boolean {
    return !this.editing;
  }

  startEdit(): void {
    this.value = this.displayValue;
    this.editing = true;
    this.$nextTick(() => this.$refs.input.focus());
  }

  cancelEdit(): void {
    this.value = this.displayValue;
    this.editing = false;
  }

  submitEdit(): void {
    // A second call (Enter then a trailing blur, or a doubled event)
    // on an already-closed edit is a no-op instead of a duplicate
    // POST.
    if (!this.editing) return;
    this.editing = false;
    // Nothing to save when the figure wasn't actually changed
    // (MOD-4a) — e.g. blurring straight out of a cell that was only
    // opened and never edited. Skips the round trip entirely instead
    // of posting the same value back to itself.
    if (this.value.trim() === this.displayValue.trim()) return;
    // requestSubmit (not submit()) fires the real "submit" event, so
    // HTMX's own hx-post/hx-target/hx-swap on the form still
    // intercepts it exactly as a click on a submit button would.
    const form = this.$refs.form;
    if (form instanceof HTMLFormElement) form.requestSubmit();
  }

  // Bound to the input's own "blur" (MOD-4a, replacing a bare
  // "change" listener, which never fired on an unchanged value and
  // left a half-edited cell open): cleanly cancels when nothing
  // changed, saves once when it did — either way, exactly one path
  // out of "editing" per blur.
  handleBlur(): void {
    this.submitEdit();
  }

  // Row-to-row keyboard progression across every inline-assign cell
  // in the same table (MOD-4a) — dispatched by this exact input's
  // own keydown.arrow-down.prevent/keydown.arrow-up.prevent (Enter
  // instead dispatches submitEdit()), so an arrow key never also
  // moves a native text-cursor or scrolls the page. Clicking the next
  // row's own display span re-enters that row's *own* Alpine scope
  // (startEdit() there already focuses its input on $nextTick),
  // rather than reaching into another component's private state
  // directly.
  moveRow(direction: number): void {
    const cell = this.$el.closest('td, th');
    const row = cell ? cell.closest('tr') : null;
    if (!row) return;
    let target: Element | null = direction > 0 ? row.nextElementSibling : row.previousElementSibling;
    while (target && !target.querySelector('.inline-assign-display')) {
      target = direction > 0 ? target.nextElementSibling : target.previousElementSibling;
    }
    const display = target?.querySelector('.inline-assign-display');
    if (display instanceof HTMLElement) display.click();
  }
}

export function inlineAssign(): InlineAssign {
  return new InlineAssign();
}

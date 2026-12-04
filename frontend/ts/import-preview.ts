/** Backs the Import Preview table (Api.Import.previewTable, Track C
 * §4.2). Takes no constructor arguments: applyToSamePayee reads
 * everything it needs off the <select> that actually fired "change"
 * (event.target) and its own data-payee attribute (set server-side
 * from the parsed statement row), never a dynamically interpolated
 * x-data expression or x-on handler. Only fills rows sharing that
 * exact payee when the user picked a category — never a
 * transfer/inflow action, which are specific to one row's own
 * counterparty match, not generalizable to "every row with this
 * payee". This is purely a client-side convenience: Api.Import
 * .commitRow still re-reads whatever each row's own <select> ends up
 * holding at submit time. */
export class ImportPreview {
  applyToSamePayee(event: Event): void {
    const changed = event.target;
    if (!(changed instanceof HTMLSelectElement)) return;
    if (!changed.value.startsWith('category:')) return;
    const payee = changed.dataset.payee;
    const table = changed.closest('table');
    if (!table || !payee) return;
    table.querySelectorAll<HTMLSelectElement>('select[data-payee]').forEach((select) => {
      if (select !== changed && select.dataset.payee === payee) {
        select.value = changed.value;
      }
    });
  }
}

export function importPreview(): ImportPreview {
  return new ImportPreview();
}

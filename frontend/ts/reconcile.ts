import { formatEuroCents, parseEuroCents } from './money.js';
import type { AlpineMagics } from './alpine-types.js';

/** Backs the reconcile form on /accounts and the persistent Accounts
 * Strip (Api.View.Common.reconcileForm). data-cleared-cents comes off
 * the element's own attribute (the server-computed
 * Domain.Budget.clearedBalance, in integer cents) — this component
 * only ever previews Cleared - Statement = Difference as the user
 * types; whether they actually match, and whether to write anything,
 * is still decided server-side in Api.Accounts.reconcileAccountHandler. */
export class ReconcileCalc {
  statementBalance = '';
  differenceLabel = '';

  declare $el: AlpineMagics['$el'];

  recalc(): void {
    // Read directly off the element every call, never cached in
    // init() (MOD4A-02) — an OOB morph:outerHTML swap of
    // #accounts-strip (clearing/unclearing a transaction, reconciling
    // an account) patches this exact <form x-data="reconcileCalc()">'s
    // own data-cleared-cents in place without re-running init(), so a
    // cached value would go stale the moment that happens.
    const clearedCents = Number.parseInt(this.$el.dataset.clearedCents ?? '', 10) || 0;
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
  }
}

export function reconcileCalc(): ReconcileCalc {
  return new ReconcileCalc();
}

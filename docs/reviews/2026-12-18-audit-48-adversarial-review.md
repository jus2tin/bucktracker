# Adversarial Review — `AUDIT-48` (Hardening Wave 5 · Tier 3 · PR 8 — Final PR of Wave 5)

- **Branch / Commits Reviewed:** `refactor/audit-48-sealed-domain-and-stateful-fuzzing` @ `487264d..03b0ab9` → Follow-up verified @ `ca39294`, `90ba81a`, `7d9b1ea`
- **Spec Reference:** [`docs/phases/hardening-wave-5-audit-41-48-spec.md`](../phases/hardening-wave-5-audit-41-48-spec.md) (`AUDIT-48`)
- **Reviewer:** Carbon (Architect)
- **Date:** 2026-12-18
- **Verdict:** **PASS** *(all 3 follow-up items `AUDIT-48-F1`..`F3` resolved and verified in `ca39294..7d9b1ea`; `.hlint.yaml` Wave 5 firewalls locked — Hardening Wave 5 Complete)*

---

## Summary of What `487264d..03b0ab9` Landed Cleanly

1. **All 11 Entity IDs & `TransferLeg` Sealed (`487264d`):**
   - Collapsed all 10 view `*IdText` helpers into `idKeyText :: IdKey id => id -> Text` and replaced `Api.View.Settings.scopeLabel` with `textEnumToText`.
   - Stopped exporting raw ID constructors `(..)` and `unsafeIdFromInt64` from `Domain.Id` and `Domain.Types`; `Db.Field.FromField` now validates positive DB keys via `mkPositiveId` (Red-Green verified).
   - Sealed `Categorization`'s `TransferLeg` behind a unidirectional read-only `pattern TransferLeg` (`{-# COMPLETE Categorized, Inflow, TransferLeg #-}`), with `unsafeMkTransferLeg` centralized in `Domain.Internal.Reconstruct`.
2. **`Domain.Internal.Reconstruct` & `test/**` Partial Cleanup (`487264d`, `b5dc271`):**
   - Consolidated all 9 `*Fields` records and `unsafeReconstruct*` functions into [`src/Domain/Internal/Reconstruct.hs`](../../src/Domain/Internal/Reconstruct.hs).
   - Consolidated `Prelude.error` escape hatches out of `*Spec.hs` into `Db.Setup`, unblocking the merge-gate removal of the `*Spec` exemption for `Prelude.error` and `Prelude.!!` in `.hlint.yaml`.
3. **Sealed Value Types, Cleanups & `bench/` Repair (`f8d9ec2`, `b6b8ebf`, `5d5f62f`, `ab2b3c4`, `03b0ab9`):**
   - Added sealed `PayeeText`, `BoundedDay`, `Sha256Hex`, `WebhookUrl`, `PayeePattern`, `mkApiToken`, `mkWebhook`, `ObligationKind`, `DayOfMonth`-typed `clampDayInMonth`, `mkTransferPair` date-bounds validation, and `App.LedgerService` command-seam re-validation (`test/App/LedgerServiceSpec.hs`), moved legacy rollover wrappers out of `Domain.Budget` production exports, and repaired `bench/Main.hs` (`03b0ab9`).
4. **Approved Pragmatic Deviations (Logged — Non-Blocking):**
   - `ImportHash` remains total/normalizing by design (idempotency QuickCheck-proven in `Domain.ValidationSpec`).
   - `mkInflowTransaction`/`mkSpendingTransaction` keep `Day`/`Text` signatures while `App.LedgerService` + `mkTransferPair` enforce `mkBoundedDay`/`mkPayeeText` at the command seam.
   - `WebhookEvent` named-record-field refactor is accepted as deferred (zero correctness impact).

---

## Blocking Findings

### `AUDIT-48-F1` (High — Blocking): `Domain.Webhook.mkWebhookUrl` Still Allows `https://[::1]`, IPv4-Mapped IPv6 (`[::ffff:127.0.0.1]`), and `https://0.0.0.0` SSRF Targets

- **Location:** [`src/Domain/Webhook.hs:219-264`](../../src/Domain/Webhook.hs#L219-L264) (`isValidHttpsAuthority`, `hostOf`, `isPrivateOrLoopbackHost`, `isPrivateOrLoopbackV4`)
- **Failure Mechanics:**
  1. `hostOf = Text.takeWhile (/= ':')` mis-splits RFC 3986 bracketed IPv6 literals: on `"https://[::1]/webhook"`, `hostOf "[::1]"` yields `"["`, which matches neither `"localhost"` nor `parseIPv4`. As a result, **`https://[::1]/webhook`**, **`https://[::ffff:127.0.0.1]/webhook`**, and **`https://[::ffff:169.254.169.254]/webhook`** all bypass the SSRF gate and return `Right`.
  2. `isPrivateOrLoopbackV4` checks `127/8`, `10/8`, `172.16/12`, `192.168/16`, and `169.254/16`, but omits `0.0.0.0/8` (`a == 0`), which routes to localhost on Linux/macOS (`https://0.0.0.0/webhook` currently returns `Right`).
- **Acceptance Criteria:**
  - [ ] Reject `0.0.0.0/8` (`a == 0`) in `isPrivateOrLoopbackV4`.
  - [ ] Reject bracketed IPv6 literals (`"[" `Text.isPrefixOf` authority`) in `isValidHttpsAuthority` (HTTPS webhooks use DNS hostnames or public IPv4 literals, never raw IPv6 literals).
  - [ ] Add Red-Green unit tests in [`test/Domain/WebhookSpec.hs`](../../test/Domain/WebhookSpec.hs) proving `https://[::1]/webhook`, `https://[::ffff:127.0.0.1]/webhook`, `https://[::ffff:169.254.169.254]/webhook`, and `https://0.0.0.0/webhook` all return `Left InvalidWebhookUrl`.

---

### `AUDIT-48-F2` (Medium-High — Blocking): Stateful SQLite Fuzzer (`test/App/LedgerStateMachineSpec.hs`) Omits 5 Required Command Families (`CreditCard`, `MoveBudgetMoney`, `CoverOverspent`, `ReconcileAccount`, `ArchiveCategory`)

- **Location:** [`test/App/LedgerStateMachineSpec.hs:68-88, 160-200`](../../test/App/LedgerStateMachineSpec.hs#L68-L88)
- **Failure Mechanics:**
  - The `AUDIT-48` spec explicitly required interleaved command sequences covering `CreateAccount` (including **`CreditCard`**), `CreateCategory`, `RecordInflow`, `RecordSpending`, `RecordTransfer`, **`MoveBudgetMoney`**, **`CoverOverspent`**, **`ReconcileAccount`**, **`ArchiveCategory`**, `ExportArchive`, and `RestoreArchive`.
  - Currently `Cmd` only generates `[Checking, Savings, Cash]` (never exercising `CreditCard` auto-created payment categories, `creditCardEnvelopeDelta`, or credit-card payoff transfers in Generalized Invariant 1!) and omits `MoveBudgetMoney`, `CoverOverspent`, `ReconcileAccount`, and `ArchiveCategory` completely.
- **Acceptance Criteria:**
  - [ ] Include `CreditCard` (and `Tracking`) in `NewAccount`'s generated `AccountType`s.
  - [ ] Add `MoveBudgetMoney`, `CoverOverspent`, `ReconcileAccount`, and `ArchiveCategory` to `Cmd` in [`test/App/LedgerStateMachineSpec.hs`](../../test/App/LedgerStateMachineSpec.hs), wired through `App.LedgerService.{moveBudgetMoney,coverOverspent}`, `Db.Transaction.reconcileAccountIfMatches` (clearing transactions or reconciling against the account's current `clearedBalance`), and `Db.Budget.archiveCategoryIfClean`.
  - [ ] Keep `>= 50` randomized sequences with shrinking passing cleanly under `stack test --fast --ghc-options="-Werror"`.

---

### `AUDIT-48-F3` (Low — Required Spec Closure): Add QuickCheck Round-Trip Properties for `PayeeText` and `BoundedDay`

- **Location:** [`test/Domain/ValidationSpec.hs:34-58`](../../test/Domain/ValidationSpec.hs#L34-L58)
- **Failure Mechanics:**
  - `Domain.ValidationSpec` currently covers `validateDayBounds` and `validatePayee` with fixed unit examples only, whereas `AUDIT-48`'s spec explicitly calls for QuickCheck round-trip property tests for `PayeeText` and `BoundedDay` (matching `mkSha256Hex`'s `forAll` round-trip right below it).
- **Acceptance Criteria:**
  - [ ] Add QuickCheck round-trip properties in [`test/Domain/ValidationSpec.hs`](../../test/Domain/ValidationSpec.hs) for `mkPayeeText`/`payeeTextToText` (valid non-control strings `<= 160` chars) and `mkBoundedDay`/`boundedDayToDay` (days across `[1900-01-01 .. 2200-12-31]`).

---

## Planned Merge-Gate `.hlint.yaml` Hardening (Carbon — After Follow-Up Commit)

Once `AUDIT-48-F1`..`F3` pass, Carbon will lock all new Wave 5 firewalls permanently in [`.hlint.yaml`](../../.hlint.yaml) before merging to `main`:
- Restrict `Domain.Internal.Reconstruct` imports to `Db.*`, `Domain.Archive.Codec`, `Domain.Gen`, and the exact test specs using it.
- Restrict every `Domain.*.unsafe*Ctor` trampoline strictly to `[Domain.<Entity>, Domain.Internal.Reconstruct]`.
- Restrict `Domain.Id.unsafeSyntheticId` strictly to `[Domain.Id, Domain.Projection, Db.Forecast, Api.Mcp, ...exact test specs]`.
- Drop the `"*Spec"` / `"*.*Spec"` / `"*.*.*Spec"` exemption on `Prelude.error` / `GHC.Err.error` and `Prelude.!!` / `Data.List.!!` (retaining `Db.Setup`/`Api.Setup`/`Domain.Gen` only as needed).

---

## Follow-Up Verification Addendum (`ca39294..7d9b1ea`, 2026-12-18)

- **`AUDIT-48-F1` — Verified Fixed (`ca39294`):** `Domain.Webhook.isValidHttpsAuthority` rejects bracketed IPv6 literals (`"["` prefix) and `isPrivateOrLoopbackV4` rejects `0.0.0.0/8` (`a == 0`); Red-Green proven across all 4 new cases in `test/Domain/WebhookSpec.hs` (`[::1]`, `[::ffff:127.0.0.1]`, `[::ffff:169.254.169.254]`, `0.0.0.0`).
- **`AUDIT-48-F2` — Verified Fixed (`90ba81a`):** `test/App/LedgerStateMachineSpec.hs` now generates all 5 `AccountType`s (`minBound .. maxBound`, including `CreditCard` and `Tracking`) and exercises `MoveBudgetMoney`, `CoverOverspent`, `ReconcileAccount` (against live `clearedBalance`), and `ArchiveCategory` across `>= 50` shrinking sequences.
- **`AUDIT-48-F3` — Verified Fixed (`7d9b1ea`):** Added `mkPayeeText`/`payeeTextToText` and `mkBoundedDay`/`boundedDayToDay` QuickCheck round-trip properties in `test/Domain/ValidationSpec.hs`.
- **Gate & `.hlint.yaml` Lockdown:** `1,817` examples, `0` failures (`-Werror`), `npm run typecheck` clean, `bucktracker-bench` builds and runs, and all new `.hlint.yaml` firewalls (`Domain.Internal.Reconstruct`, `Domain.Id.unsafeSyntheticId`, all 10 `unsafe*Ctor` trampolines, and dropping the `*Spec` exemption on `Prelude.error` / `Prelude.!!`) pass `hlint src/ app/ test/` with **0 hints**.


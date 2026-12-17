# Bucktracker — Decisions

This document records the decisions made before the code was written.
Where a decision turned out to have a subtlety that wasn't explicitly
discussed, it's noted as an "Implementation note" directly under the
relevant decision — not a silent deviation, but something to confirm/
revisit later.

## 1. Toolchain & repo

- **Resolver:** `lts-24.68` (GHC 9.10.3). The original CLAUDE.md mentioned
  GHC 9.14.2 — that was inconsistent with `stack.yaml` and not installed;
  this has been corrected.
- **License:** MIT (`LICENSE` and `package.yaml` updated).
- **`src/Lib.hs`:** removed now that `src/Domain/` is in place.
- **Compiler flags:** `-Wall -Wmissing-export-lists -Wunused-packages`
  (plus the other standard `stack new` warnings). `-Werror` is
  **CI-only**, not in `package.yaml` itself (see §6).
  - **Implementation note (2026-12-01):** Track B activated `.github/workflows/ci.yml`, and `CLAUDE.md` now enforces `--ghc-options="-Werror"` + `hlint src/ app/ test/` locally before every commit as well as in CI (using `.hlint.yaml`, synced with `package.yaml`'s `default-extensions` and encoding Bucktracker's total-functions & `Domain.Parse` rules).

## 2. Technical choices

| Area | Choice |
|---|---|
| Database | SQLite via `sqlite-simple`, hand-written numbered `.sql` migrations, explicit `FromRow`/`ToRow` (no TemplateHaskell, no `persistent`/`beam`). |
| Frontend | Servant + Lucid + HTMX + Pico CSS + Alpine.js — server-rendered semantic HTML with locally vendored static assets (`/static/*`), no npm/JS build step (updated ahead of Phase 2, see §12). |
| Auth | None in v0.1 (localhost-only). Does use `ReaderT AppEnv Handler` + `hoistServer` so handlers are testable without starting a real server. |
| Config | Env vars. Defaults: port `8080`, DB path `%APPDATA%\bucktracker\bucktracker.db` on Windows — the path is configurable so a later Linux port (`$XDG_DATA_HOME` / `~/.local/share/bucktracker/bucktracker.db`) is trivial. |
| IDs | `newtype` around `Int64`, auto-increment from SQLite (`rowid`). UUID only where dedup is needed later (import). |
| Currency | EUR only, in `Cents` (`Int64`). No `Currency` field in v0.1. |
| Tests | `hspec` + `QuickCheck` for `Domain/`, in-memory SQLite for `Db/` (phase 2), `hspec-wai` for `Api/` (phase 3). |

## 3. Domain rules (the YNAB engine)

### Accounts
- `AccountType = Checking | Savings | Cash | Tracking`. On-budget =
  anything except `Tracking`.
- An opening balance is **not a field** on `Account`, but an `Inflow`
  transaction on that account (see "Transactions" below) — just like in
  YNAB, that amount flows straight into Ready to Assign.

### Categories & months
- Two levels: `CategoryGroup -> Category`.
- The period is always a calendar month (`YearMonth`).
- **Month rollover (crucial):** a positive category balance (`available`)
  carries forward unchanged into the next month. A negative balance
  (overspending) resets the category to 0 and the whole shortfall is
  deducted from Ready to Assign. Implemented in
  `Domain.Budget.rolloverCategoryMonth`, with the core invariant that no
  money is created or lost during that transition:
  `rolloverCarry <> rolloverRtaAdjustment == available cm` always holds
  (hard-tested, see `BudgetSpec`).

### Transactions & splits
- Amounts: expenses negative, income positive, in `Cents`. A transaction
  has **three** possible "destinations", modeled as one closed sum type,
  `Categorization`:
  1. `Categorized (NonEmpty TransactionLine)` — a normal expense/income,
     split across one or more categories. `NonEmpty` guarantees at the
     type level that a categorized transaction can never exist "without
     lines" — this enforces invariant 5 ("exactly one category or a
     split") at compile time, no runtime check needed.
  2. `Inflow Cents` — flows straight into Ready to Assign, with no
     category. **Implementation note:** this is the explicit exception
     to "every non-transfer transaction has a category" — income and the
     opening balance *are*, by definition, uncategorized money that still
     needs to be allocated. That's exactly how YNAB treats "Inflow: Ready
     to Assign", and it matches the opening-balance decision above.
  3. `TransferLeg TransferId AccountId Cents` — the other side of a
     transfer; touches no category and no Ready to Assign.
- **Splits sum to exactly the total by construction**
  (`transactionAmount` derives the total from the lines instead of
  storing and validating it separately) — invariant 3 is therefore
  impossible to violate, not just "tested".
- **Transfers:** two linked `Transaction` legs sharing a `TransferId`.
  One leg is literally `negateCents` of the other (`mkTransferPair`), so
  invariant 2 (sum = 0) is also a construction guarantee. The only
  validation: the two accounts must differ
  (`TransferRequiresDistinctAccounts`).
  - **Implementation note / known v0.1 limitation:** the invariant "sum
    of on-budget account balances = categories + Ready to Assign" only
    holds as long as (a) `Categorized` transactions live exclusively on
    on-budget accounts, and (b) a transfer never connects an on-budget
    account with a tracking account (otherwise money disappears from the
    on-budget side without the budget side seeing it, or vice versa).
    Neither rule was **yet** enforced as a runtime `DomainError` in
    Phase 1, because `Transaction`/`mkTransferPair` on its own has no way
    to know whether an `AccountId` is on-budget (that's aggregate
    knowledge). This became a validation in the assembly/service layer
    once `Db`/`Api` existed (phase 2/3) — until then it was a documented
    assumption, and the property tests deliberately generate only "valid
    worlds" (see `Domain.Gen.genWorld`) to demonstrate this.
- **Import dedup:** every `Transaction` has an optional
  `txImportHash :: Maybe ImportHash` *(originally reserved in v0.1;
  ABN AMRO `CAMT.053`/`.TAB` import (`/import`) shipped in Phase 2
  Track C — see §12 and §14, accessed via `OverloadedRecordDot` as
  `tx.importHash`)*.

### Status & payees
- `TransactionStatus = Uncleared | Cleared | Reconciled`.
- Reconciliation is a pure comparison
  (`clearedBalance == bankStatementBalance`), not a separate domain type
  — the caller (eventually `Api`) decides what to do with a mismatch.
- In v0.1, payee is just `Text` on the transaction, no separate
  table/entity.

## 4. Scope v0.1 (MVP)

**In scope:** accounts (on-budget & tracking), category groups +
categories, manual transactions (incl. splits & transfers), monthly
budget with rollover/overspending reset, reconciliation, Lucid+HTMX UI.

**Out of scope (later):** credit-card envelope logic, targets/goals,
recurring transactions, CSV/CAMT.053 import (the hash column is already
in place), reporting.

## 5. Invariants (hard-tested with QuickCheck in Phase 1)

1. Sum of all on-budget account balances = sum of all category balances +
   Ready to Assign. → `Domain.Budget.budgetBalancesAccounts`,
   `BudgetSpec`, within the v0.1 limitation noted in §3 (no mixed
   on-budget/tracking transfers, categorization only on on-budget
   accounts).
2. Every transfer sums to 0 across its two legs. → construction
   guarantee in `mkTransferPair`, tested in `TransactionSpec`.
3. Split lines sum exactly to the transaction total. → construction
   guarantee (`transactionAmount` derives, doesn't validate), tested in
   `TransactionSpec`.
4. Per month: available = assigned + carried over from the previous
   month + activity (activity is already *signed*: expenses negative —
   this is equivalent to "... − expenses" with expenses as a positive
   amount, but written consistently in code as one signed `Cents`
   addition to avoid a separate plus/minus distinction). →
   `Domain.Budget.available`, and the matching conservation law at the
   month rollover
   (`rolloverCarry <> rolloverRtaAdjustment == available cm`) in
   `BudgetSpec`.
5. No transaction without an account; every non-transfer transaction has
   exactly one category (or is a split). → `txAccount` is a required
   field (type level), `Categorized` uses `NonEmpty` (type level); the
   explicit `Inflow` exception is described above.

## 6. Open items from Phase 1 — now decided in §7, or deliberately deferred

- **`-Werror` in CI:** once `Db/`/`Api/` actually use the dependencies
  already listed in `package.yaml` (`sqlite-simple`, `servant*`, `warp`,
  `lucid`, …), the current `-Wunused-packages` warnings on the `library`
  component disappear. Only enable `-Werror` in CI after that happens (or
  add dependencies per phase instead of all at once), otherwise every CI
  run on phase 1 would fail. *(Resolved in Track B — see §1's 2026-12-01 note: `.github/workflows/ci.yml` and `hlint` are active, enforcing `--ghc-options="-Werror"` and `hlint src/ app/ test/` both locally and in CI.)*
- **On-budget/tracking transfer validation** (see §3): decided in §7 —
  now, in phase 2.
- **CI pipeline:** decided in §7 — deliberately *not* now, only after the
  MVP (see §4 for that MVP's scope).
- **Backup strategy** for the SQLite file: decided in §7.

## 7. Phase 2 decisions (Db layer)

Interviewed ahead of phase 2. Per item: the choice and the reason.

| Area | Choice | Reason |
|---|---|---|
| Migration delivery | Cabal `data-files` + `Paths_bucktracker` (`getDataFileName`) | Stay plain, reviewable `.sql` files; no TemplateHaskell; cabal/stack installs them automatically. |
| Migration runner | Auto-apply on startup, tracked in a `schema_migrations` table | Simple for a single-user app; no separate command to remember or forget. |
| DB connection management | A real connection pool (`resource-pool`) | A deliberate choice against the "one connection + lock" recommendation — see the note under the table. |
| SQLite pragmas | `journal_mode=WAL`, `foreign_keys=ON`, `busy_timeout` | Better concurrency (relevant now that there's a pool), FKs are actually enforced, no immediate "database is locked" errors. |
| `YearMonth` storage | Two columns `year INTEGER, month INTEGER` | No parse step, trivial to sort/filter, 1-to-1 with `ymYear`/`ymMonth`. |
| Deleting accounts/categories | Soft delete (`archived_at`/`closed` column) | Historical transactions stay consistent; no cascade-delete hassle. |
| Transfer validation (on-budget/tracking) | Becomes a real `DomainError` now, in Phase 2 | The Db/repository layer can look up accounts when storing a transfer; prevents an inconsistent ledger from ever being persisted. |
| Loading config | A config library (`envparse`) *(superseded in `AUDIT-36` — see §17.2: dropped `envparse` in favor of `Domain.Parse.parseStrictInt`)* | Structured validation/error messages for env vars, instead of manual `lookupEnv`. |
| Db test strategy | A fresh `:memory:` connection per test, migrations run over it each time | Full test isolation; slightly more overhead per test, but no chance of tests affecting each other. |
| CI pipeline | **Not now** — set up only after the MVP (see §4) | Build out the MVP first; CI gets added once there's a stable whole to guard. (Decision revisited during the Phase 2 interview: originally "now", changed to "after MVP".) |
| Backup strategy | SQLite's online backup API, from within the app itself | More robust than a plain file copy, and consistent even while in use; a bit more code than a `.bak` copy. |

**Implementation note — DB connection management:** a pool has little
benefit for *writes* on a single-user SQLite db (SQLite is single-writer
regardless), but it does help with concurrent *reads* (e.g. multiple open
browser tabs/HTMX requests) without every request having to wait on a
writing transaction — especially with WAL mode, which doesn't let readers
be blocked by an active writer. `resource-pool` with a small maximum (e.g.
4-8 connections) is the library used for this in Phase 2.

## 8. External review backlog (Gemini review, 2026-11-26)

An external review (`GEMINI_REVIEW.md`, written by Gemini, not by us) was
read and independently checked against the actual code before acting on
it — not taken at face value, since a review from one model is exactly as
fallible as code from another. Checking involved reading the relevant
source, and in a few cases compiling and running a small standalone
repro rather than reasoning from memory. Full detail (locations, exact
remediation code) lives in the conversation that did this triage, not
repeated here — this section is the durable pointer back to it.

**Fixed immediately** (both verified as real; see §3/§5 for why they
matter):
- Server bound to all network interfaces (`0.0.0.0`) instead of
  loopback only, contradicting the no-auth/"localhost only" assumption
  in §2 — confirmed by reading Warp's own source (`defaultSettings`'
  host is `"*4"`). Fixed in `app/Main.hs` via `runSettings` +
  `setHost "127.0.0.1"`.
- `Db.Transaction.insertSpending` didn't check that the account is
  on-budget, so a `Categorized` transaction on a `Tracking` account
  would silently break invariant 1 (its activity would count toward
  `categoryActivity`/`available`, but the account's balance is excluded
  from `onBudgetBalanceTotal`). Fixed: `insertSpending` now rejects this
  with `CategorizedTransactionRequiresOnBudgetAccount`, and
  `Domain.Budget.categoryActivity` got the same on-budget filter
  `accountInflows` already had, as defense-in-depth. Regression test
  added in `Db.TransactionSpec`.

**One claim checked and found wrong:** the review said an empty
`BUCKTRACKER_DB_PATH` "crashes inside `createDirectoryIfMissing True
(takeDirectory "")`" — compiled and ran exactly that: `takeDirectory ""`
returns `"."`, no crash. (The underlying point — nothing rejects an
empty path — still stands, see M-9 below.)

**Deferred, not forgotten** — *(Historical 2026-11-26 triage log; all items below have since been resolved across Tracks A–G, Hardening Waves 1–4, and Track 8, with remaining post-Track-9 hardening tracked in §18 and `docs/ROADMAP.md`.)* Real or plausible, lower urgency than the
two above (mostly because the HTTP surface they need doesn't exist yet,
e.g. there's no Categories/Transactions UI to reach them through).
Verification depth varies: items marked *(confirmed)* were checked
against the code or reproduced; the rest are plausible on inspection but
not individually re-derived.

- **H-1.** No CSRF/`Host`/`Origin` protection on the mutating endpoints.
  Matters more now that the server used to be LAN-reachable (fixed
  above), but cross-origin requests to `127.0.0.1` from a malicious page
  in the browser are still a real concern even loopback-only.
- **H-2.** HTMX loads from a CDN with no SRI hash, and there are no
  security headers (`CSP`, `X-Frame-Options`, etc.). The CDN dependency
  itself is already a documented v0.1 tradeoff (`Api.Html`); the missing
  SRI/headers are the new part.
- **H-3.** *(confirmed)* `Db.Pool.openConfigured` sets `busy_timeout`
  *after* `journal_mode=WAL`/`foreign_keys`; `withTransaction`'s
  deferred `BEGIN` can hit `SQLITE_BUSY` immediately on a write-upgrade
  without waiting for `busy_timeout`; and the `PRAGMA foreign_keys = ON`
  inside `migrations/0001_initial.sql` is a documented SQLite no-op
  because `applyMigration` runs it inside a transaction (harmless today
  only because `openConfigured`/`Db.Setup` already set it per-connection
  beforehand).
- **H-4.** *(Fixed 2026-11-27 — see §9.)* *(confirmed, reproduced)* `Db.Migrations.applyMigration`
  reads `.sql` files with `Data.Text.IO.readFile`, which decodes using
  the system locale encoding, not UTF-8. On this machine that's
  `CP850`; reading the "§" in `migrations/0001_initial.sql`'s own header
  comment silently produces two different, wrong characters instead.
  Harmless today (it's inside a `--` comment) but will corrupt any
  future migration with meaningful non-ASCII content. Same bug family
  as the stdout encoding crash already fixed in `Main.hs` — that fix
  didn't cover file reads.
- **H-5.** *(Rollover-orchestrator half fixed 2026-11-27 — see §9; the
  archive/cascade half below is still open.)* `archiveAccount`/
  `archiveCategory` don't check for a zero balance, don't block new
  transactions/assignments against an archived entity, and
  `archiveCategoryGroup` doesn't cascade to its categories. ~~Also,
  there's no multi-month rollover orchestrator in `Domain.Budget` yet
  (something that folds `nextCarriedIn`/`rolloverRtaAdjustment`
  month-to-month) — `budgetBalancesAccounts` is only ever exercised
  single-month, with `carriedIn = zeroCents`, in `BudgetSpec` today.~~
- **H-6.** `Db.Backup.backupTo` copies in one `backupStep (-1)` call,
  which (for a large db) holds the lock for the whole backup rather than
  yielding between chunks — in tension with its own "doesn't lock out
  writers" docstring. Also: no atomic temp-file-then-rename (a failed
  backup can leave a half-written file and destroys any previous backup
  at that path), and no guard against `destPath == sourcePath`.
- **M-1.** `negate (minBound :: Int64) == minBound` (two's-complement
  wraparound) — `negateCents`/`scaleCents` have no bounds checking.
  `splitEvenly` also has no bound on `n` (memory use is `O(n)`).
- **M-2.** `mkTransferPair`/`insertTransfer` don't reject `amount <= 0`.
- **M-3.** `insertTransfer`'s account lookups run outside the write
  transaction (TOCTOU window), and `CorruptRow`/`UnknownAccount` are
  thrown as unexported `IO` exceptions rather than surfaced as
  `DomainError` — a caller can't catch `UnknownAccount` to return a 404.
- **M-4.** N+1 queries in `listTransactionsForAccount`/
  `listTransactionsInMonth` (one `fetchLines` call per categorized
  transaction); no shared read-transaction across that initial query and
  the follow-ups; `rowToTransaction`'s wildcard branch treats any
  unrecognized `kind` as `"categorized"` instead of matching the literal
  — currently inert because the DB `CHECK` constraint already limits
  `kind` to the three known values, but worth tightening for clarity.
- **M-5.** `mkYearMonth` doesn't bound the year, and
  `listTransactionsInMonth`'s `date >= ? AND date < ?` text comparison
  only sorts correctly for 4-digit years (a 5-digit year would compare
  as "less than" a 4-digit one as plain text).
- **M-6.** `nonEmptyName` validates against the *stripped* name but
  stores the *unstripped* one (so `"  Checking  "` is stored verbatim);
  no max length anywhere. *(Resolved in Track A `AUDIT-01`..`08`: trimmed/bounded names & payees via `Domain.Validation`; further hardened by §14 `D-4A` `NonEmptyName` wrapper.)*
- **M-7.** Several `Api.Accounts` HTTP-semantics nitpicks: the form has
  no `method_ "post"`/`action_` fallback for when HTMX fails to load;
  validation errors return `200 OK` instead of a 4xx; archiving an
  unknown or already-archived ID is a silent no-op; no `hx-confirm` on
  archiving; `createAccountHandler`/`archiveAccountHandler` each check
  out a pool connection twice (once for the write, once inside
  `renderFragment`'s re-read) instead of once.
- **M-8.** No graceful shutdown (`Main` never calls `closePool`); if
  `runMigrations` throws inside `Db.Pool.createPool`, the pool it just
  made is never destroyed; `openConfigured` doesn't close the connection
  if a `PRAGMA` call fails after `open`.
- **M-9.** `BUCKTRACKER_PORT` has no `1..65535` range check;
  `BUCKTRACKER_DB_PATH` uses `str` instead of `nonempty`, so an
  explicitly-empty value passes config parsing. (The specific crash
  claimed for the empty-path case was checked and is wrong — see above —
  but the missing validation itself is real.) *(Resolved in Track B `Config.hs` `validatePort` / `validateDbPath`; further domain-type hardening tracked in §14 `D-4A`.)*
- ~~**M-10.** `Account`/`CategoryGroup`/`Category` export their raw data
  constructors, so code outside `Domain` can build one bypassing
  `mkAccount`/`mkCategory` (unlike `YearMonth`, which hides its
  constructor on purpose). Also, `DECISIONS.md` §3 names reconciliation
  as in-scope for v0.1, but `Domain.Budget` only has `accountBalance`
  (all statuses combined) — no `clearedBalance`/reconciliation function
  exists yet.~~ *(Fixed 2026-11-27 — see §9.)*
- **L-2.** The "Categories" nav link in `Api.Html` points at `/categories`,
  which isn't mounted yet — a dead link until that page exists (next on
  the roadmap anyway).
- **L-3.** The schema could use a few more defense-in-depth `CHECK`
  constraints (same-account transfer legs, non-zero transfer amount,
  non-blank names, a sane year range on `assignments`, a partial unique
  index on `import_hash`). *(Partial unique `import_hash` & `assignments` indexes shipped in `0002`; remaining trigger/check constraints queued in §14 via `AUDIT-32` / `0005_schema_check_constraints.sql`.)*
- **L-6.** `README.md` is still just a title (no setup instructions/env
  vars documented); `stack.yaml`'s snapshot is a raw GitHub URL rather
  than the equivalent `snapshot: lts-24.68` shorthand (mitigated today
  by `stack.yaml.lock`).
- **Test suite gaps**, mostly a consequence of the above not being fixed
  yet rather than independent bugs: invariant 1 is never tested across
  multiple months; `Domain.Gen`'s `genCents`/`genDayIn` are bounded in
  ways that hide the `Int64`/calendar edge cases above by construction;
  `genWorld` never generates a `Tracking -> Tracking` transfer and gives
  every transfer `TransferId 0` before renumbering (only `txId` gets
  renumbered); `Api.AccountsSpec` checks status codes/error text more
  often than actual persisted state (e.g. the "without adding a row"
  tests don't re-query to confirm); `bodyContains` in that spec decodes
  the response body as Latin-1 (`BSL8.unpack`), which would mismatch a
  genuine multi-byte UTF-8 comparison (harmless today since all current
  fixture strings are ASCII); `Api.Setup`/`Db.PoolSpec`'s temp
  files/pools are never cleaned up after a test run.

**Discarded** (checked and found to not apply, so deliberately left out
above): the English-only violation finding — true when the review was
written, resolved by the translation pass earlier in this project's
history; the unused-dependency/orphan-instance warnings — not a finding,
an already-documented deliberate Phase 3 tradeoff (§1, §6, and the
comments in `package.yaml`); the missing WAL-sidecar `.gitignore`
patterns — fixed directly instead of deferred.

## 9. Product-owner prioritization (2026-11-27): backlog items pulled forward

Product direction (reviewed against this file and the actual code, same
discipline as §8): keep v0.1's scope exactly as set in §4 — no
forecasting yet — but pull four specific §8 backlog items forward ahead
of finishing the Budget UI, "so real data entry doesn't hit preventable
bugs". All four are now fixed; all 82 tests pass (`stack test`).

- **H-4 (UTF-8 migration reading).** `Db.Migrations.applyMigration` now
  reads each migration file as raw bytes (`Data.ByteString.readFile`)
  and decodes them explicitly with `decodeUtf8'`, instead of
  `Data.Text.IO.readFile`'s locale-dependent decoding. A bad decode
  throws a new typed `InvalidMigrationEncoding` exception (same pattern
  as `Db.Transaction.CorruptRow`) rather than silently mis-decoding.
  Both `applyMigration` and the exception are now exported so
  `Db.MigrationsSpec` can regression-test the encoding directly: a
  file with multi-byte UTF-8 content applies cleanly, and a file that
  isn't valid UTF-8 is rejected instead of silently accepted.
- **M-10a (sealed constructors).** `Account`/`CategoryGroup`/`Category`
  no longer export their raw data constructors — `Domain.Account`/
  `Domain.Category` now export the types and their field accessors
  separately (the `YearMonth` pattern). The only ways to build one from
  outside are `mkAccount`/`mkCategoryGroup`/`mkCategory` (validating) or
  the new `unsafeReconstructAccount`/`unsafeReconstructCategoryGroup`/
  `unsafeReconstructCategory` (deliberately named for grep-ability: for
  `Db.Account`/`Db.Category`'s `FromRow` instances and insert functions
  to rebuild a value from data that's already valid, without
  re-validating a name on every read). `Domain.Budget`/`Domain.Gen` were
  updated to import explicit field accessors instead of the now-gone
  wildcard constructor import.
- **M-10b (reconciliation).** `Domain.Budget.clearedBalance` sums only
  `Cleared`/`Reconciled` transactions for an account (excluding
  `Uncleared`), matching the "pure comparison" reconciliation design
  already described in §3 — the caller still does
  `clearedBalance aid txs == bankStatementBalance` itself; this
  deliberately isn't a separate domain type. Two new QuickCheck
  properties in `BudgetSpec`.
- **H-5 (multi-month rollover orchestrator).** `Domain.Budget` gained
  `MonthlyBudget` and `rolloverMonths`, which fold the month rollover
  (`nextCarriedIn` per category, plus `rolloverRtaAdjustment` into the
  next month's Ready-to-Assign carry-in) across a whole ascending
  sequence of months, instead of every month starting at `zeroCents`.
  `Domain.Gen` gained `MultiMonthWorld`/`genMultiMonthWorld` (several
  consecutive months, same accounts/categories throughout), and
  `BudgetSpec` gained a property test asserting invariant 1
  (`budgetBalancesAccounts`'s equation) holds at *every* month in the
  sequence, not just a single isolated one.
  - **Also wired into `Api.Budget`**, not just left as unused Domain
    code: the Budget page now reads the *entire* assignment/transaction
    history (`Db.Assignment.listAllAssignments`,
    `Db.Transaction.listAllTransactions`, both new) and folds
    `rolloverMonths` from the earliest month with any activity through
    the current one, picking out the current month's `MonthlyBudget`
    for display. The page still has no month picker (unchanged
    simplification, consistent with `Api.Transactions`), but its carry
    and Ready-to-Assign figures are no longer always zero going into a
    new month.
  - The archive/zero-balance/cascade half of the original H-5 entry is
    **not** part of this fix and remains open (see §8 above).

## 10. Post-v0.1 roadmap: scheduled transactions & projections

Confirmed as a core v0.2+ requirement (product direction, 2026-11-27):
forecasting and scheduled bills, promoted out of the generic "recurring
transactions" line in §4's out-of-scope list into an explicit design,
decided now so v0.1's ledger isn't built in a way that has to be undone
later.

- **The real ledger stays strictly historical/present-tense.** No
  future or hypothetical row is ever inserted into `transactions`,
  `transaction_lines`, or `assignments` — a forecast is a *view*, never
  a write. All 5 invariants in §5 keep holding over actual cash exactly
  as they do today; nothing about `Domain.Transaction`/`Domain.Budget`
  changes to accommodate this.
- **Recurrence gets its own storage, separate from the ledger.**
  Scheduled bills, recurring expenses and expected income live in a new
  `scheduled_items` table (recurrence rule + category/account + amount
  template), not in `transactions`. A scheduled item is a *template*;
  it only ever produces a real transaction when the user actually
  confirms/enters one (manually, or — much later — via a "confirm
  today's scheduled items" action). It never auto-inserts into the real
  ledger on its own.
- **Projections are a pure simulation, not a new persisted state.**
  `Domain.Projection` (new module, same purity rules as the rest of
  `Domain/`: no `IO`, no DB) expands each `ScheduledItem`'s recurrence
  rule into synthetic future events and folds them forward month by
  month, reusing `rolloverCategoryMonth`/`available` (§3, now also
  `rolloverMonths`, §9) exactly as the real ledger does — a projected
  month is computed with the *same* rollover function as a real one,
  just fed synthetic activity instead of real transactions. Shape:
  `project :: World -> [ScheduledItem] -> YearMonth -> ProjectedWorld`,
  where `World` is the real present-day state (accounts, categories,
  assignments, transactions — closely related to `Domain.Gen.World`,
  though that's currently test-only) and `ProjectedWorld` carries the
  simulated `MonthlyBudget`s from the current month through the target
  month. Never touches the database.
- **UI: a separate `/forecast` page**, not a mode of `/budget`. Shows
  projected category balances, a cash-flow runway, and a savings
  trajectory, built from `Domain.Projection`'s pure output. `/budget`
  itself stays exactly as strict as it is today — no scheduled item or
  projected number ever appears there, so the envelope page a user
  budgets from never mixes real and hypothetical money.
- **Not yet decided** (left for when this phase actually starts):
  the exact recurrence-rule representation (RFC 5545-style vs. a
  simpler fixed set of patterns), whether `ScheduledItem` needs its own
  soft-delete/pause state, and how far into the future `/forecast`
  defaults to projecting. *(Update 2026-11-27: see §13 and
  `docs/phases/track-e-recurring-spec.md` for how recurring obligations
  and subscriptions are modeled in natural categories with an
  orthogonal `is_fixed_obligation` flag.)*

## 11. Flagged for v0.1 completion — resolved in Phase 2 Track A Step 6 (2026-11-27)

- ~~**Archiving is a one-way trip.** `archiveAccount`/`archiveCategory`/
  `archiveCategoryGroup` only ever set `archived_at` — there's no
  "unarchive" function anywhere in `Db.*`, and no UI control for one.
  Combined with there being no confirmation step before archiving
  anything (M-7 above already named this for `Api.Accounts`
  specifically; it's equally true of `Api.Categories` and category
  groups, which M-7 doesn't mention), one accidental click on "Archive"
  is effectively permanent today — the only way back is a direct SQL
  `UPDATE ... SET archived_at = NULL`.~~
  - **Resolved (2026-11-27, Track A Step 6):**
    1. Added idempotent `unarchiveAccount`, `unarchiveCategoryGroup`,
       and `unarchiveCategory` (`SET archived_at = NULL WHERE id = ? AND
       archived_at IS NOT NULL`) alongside idempotent `archive*` (`AND
       archived_at IS NULL`), exposed via `Archive`/`Unarchive` toggle
       buttons on `/accounts` and `/categories`.
    2. Added `hx-confirm` prompts on every `Archive` button across
       accounts, category groups, and categories.
    3. Added precondition & server-side entity guards (closing the
       remaining archive/cascade half of §8 H-5 as well): accounts with
       non-zero `accountBalance`, categories with non-zero current
       folded `available`, and category groups that still contain active
       categories cannot be archived; new categories in archived groups
       (`ArchivedCategoryGroup`), new budget assignments on archived
       categories, and new transactions on archived accounts/categories
       are rejected server-side; `Tracking` accounts are excluded from
       the spending create picker; `Reconcile` is hidden on archived
       accounts (and archiving an account requires every row on it to be
       `Reconciled` first, `AUDIT-04`); category archiving checks all
       folded months `>= today` so future assignments cannot be stranded
       (`hasNonZeroBalanceFromNowOn`, `AUDIT-04`); and empty-state
       onboarding prompts guide first-run setup.

## 12. Phase 2 decisions: Frontend & UX foundation, inline editing & bank import (2026-11-27)

Decided at the start of Product Phase 2 (after the MVP adversarial
review, `docs/reviews/2026-11-27-mvp-adversarial-review.md`) to turn
Bucktracker into a fast, pleasant daily driver without compromising the
zero-build-step, minimal-dependency, server-truthful architecture.

### Static asset serving (vendored, zero build step)
- **Delivery:** Static assets (`pico.min.css`, `htmx.min.js`,
  `alpine.min.js` / `alpine-csp.min.js`, and a small local `app.js` if
  needed) are checked into `static/`, listed under Cabal `data-files` in
  `package.yaml` (the exact same mechanism already proven for
  `migrations/*.sql`), located at runtime via
  `Paths_bucktracker.getDataDir`, and served by Servant at `/static/*`
  via `"static" :> Raw` (`Servant.Server.StaticFiles.serveDirectoryWebApp`,
  already included in `servant-server`).
- **Why:** Eliminates the v0.1 `unpkg.com` CDN dependency (`Api.Html`),
  makes Bucktracker work **100% offline**, removes third-party network
  calls from a personal finance app, and still requires **no Node, npm,
  bundler, or asset pipeline**.

### Low-level semantic CSS: Pico CSS (`pico.min.css`)
- **Choice:** Adopt [Pico CSS](https://picocss.com/) (`pico.min.css`),
  targeting semantic HTML elements (`<header>`, `<nav>`, `<main>`,
  `<table>`, `<form>`, `<fieldset>`, `<dialog>`) inside a standard
  `.container` wrapper.
- **Why:** Gives clean typography, spacing, form/table styling, native
  `<dialog>` modals, responsive layout, and automatic light/dark mode
  (`prefers-color-scheme`) immediately, while keeping Haskell/Lucid
  templates clean and free of Tailwind/Bootstrap utility-class noise.

### Low-level client-side JS: Alpine.js (strictly ephemeral micro-interactions)
- **Choice:** Add Alpine.js alongside HTMX **strictly** for local,
  ephemeral UI state that should not require a server round-trip:
  1. **Dynamic split-transaction editor:** Adding/removing split lines
     (`1..N`) in the DOM and live-displaying unallocated remaining cents
     before form submission (unlocking the arbitrary-length
     `NonEmpty TransactionLine` that `Domain.Transaction` and
     `Db.Transaction` already support).
  2. **Live reconciliation math:** Computing
     `Cleared Balance − Statement Balance = Remaining Difference` live
     as the user types their bank statement balance.
  3. **Inline edit toggles, `<dialog>` modals/drawers & keyboard
     shortcuts:** Opening/closing quick-entry `<dialog>` modals or
     drawers and handling keyboard shortcuts (e.g. `n` for new
     transaction, `Escape` to cancel/close).
- **Hard architectural boundary (non-negotiable):**
  - **Server remains the sole source of truth.** HTMX + Servant + Lucid
    still own all data fetching, persistence, validation, and canonical
    HTML rendering. Alpine never owns persistent application state or
    client-side routing.
  - **No floating-point money in JS either.** Any client-side preview
    arithmetic (split remainder, reconciliation difference) must parse
    euro strings into whole integer cents first — never `parseFloat`
    addition — and the Haskell `Domain`/`Db` layer still validates and
    computes every persisted cent independently.
  - **CSP compatibility:** Prefer `@alpinejs/csp` (`alpine-csp.min.js`)
    with named `Alpine.data(...)` components in `/static/app.js` so
    `Content-Security-Policy` can enforce `script-src 'self'` without
    `'unsafe-eval'`. If standard `alpine.min.js` is used instead,
    `'unsafe-eval'` in `script-src 'self' 'unsafe-eval'` must be
    documented as an explicit local-only tradeoff (with external script
    origins still completely blocked).

### High-impact daily UX workflows promoted into Phase 2
- **Inline cell editing on `/budget`:** Clicking directly on a
  category's `Assigned` cell switches it to an inline `<input>` (Alpine
  toggle) that saves via HTMX on `Enter` / `change` (`Escape` cancels)
  and swaps `#budget-content`, replacing the detached top-of-page
  assignment form as the primary budgeting interaction.
- **Bank statement import (CSV & CAMT.053):** Promoted from §4's
  out-of-scope list into Phase 2, leveraging `transactions.import_hash`:
  - Pure parsers in `Domain.Import` for **CAMT.053** (ISO 20022 XML,
    standard across Dutch/EU banks) and **CSV** (configurable/preset
    delimiters and `.`/`,` decimals).
  - Deterministic `ImportHash` scoped per account (`UNIQUE (account_id,
    import_hash) WHERE import_hash IS NOT NULL`), incorporating the
    within-statement occurrence index of identical `(date, amount,
    payee/ref)` tuples so two legitimate identical purchases on the same
    day are preserved while re-importing the same file is 100%
    idempotent.
  - **Two-step Import Preview → Commit UI (`/import`):** Because
    Invariant 5 forbids uncategorized expenses in `transactions`, file
    upload first renders a pure preview table flagging duplicates and
    letting the user pick categories/transfers/inflows before committing
    selected rows atomically (`Cleared` by default).

## 13. Track E: Recurring obligations, subscriptions & sinking-fund auto-funding (2026-11-27; implemented 2026-11-30)

Captured ahead of implementation (`docs/phases/track-e-recurring-spec.md`) so key
domain boundaries were preserved across intermediate tracks, and shipped in Track E:

- **Decouple recurring schedule from category placement:** Every
  `recurring_rule` (amount, cadence: `Monthly | Quarterly | Annual`,
  expected day, target category) targets its **natural budget category**
  (e.g. Netflix/Crunchyroll in *Entertainment*, Basic-Fit in *Sport*,
  rent in *Housing*), never a catch-all *"Subscriptions"* or *"Fixed
  Bills"* category. Recurring charges therefore compete directly with
  one-off discretionary spending inside the same envelope.
- **Orthogonal `is_fixed_obligation` flag (`Bool`):** Separates
  non-negotiable baseline bills (rent/mortgage, health insurance,
  utilities, internet, municipal/vehicle taxes) from cancellable
  discretionary subscriptions without forcing separate category groups.
- **Dedicated `/recurring` view & baseline summary:** Displays all
  recurring items with derived monthly status (`Funded` / `Paid` / `Due`,
  matched via category activity and imported transactions) and reports
  the **monthly mandatory fixed-obligation baseline** (including `1/3`
  quarterly and `1/12` annual integer-cent sinking-fund accruals)
  separately from **discretionary recurring subscriptions**.
- **One-click "Fund Recurring" action:** Atomically tops up each active
  recurring rule's target category `Assignment` for the viewed month to
  cover its scheduled monthly accrual (aggregating multiple rules that
  share a category, idempotently) without manual row-by-row entry —
  while keeping `transactions` strictly historical (no synthetic ledger
  writes, consistent with §10).

**Implementation note (2026-11-30, commit `311b299`):**
- Implemented across `migrations/0004_recurring_rules.sql`, `Domain.Recurring`,
  `Db.Recurring`, `Db.Field`, and `Api.Recurring` (`409` total passing tests).
- `/recurring` uses real `303 See Other` Post/Redirect/Get redirects on
  successful mutations and `400`/`404` full-page `errorBanner` renders on
  errors (rather than HTMX fragment swaps), because rule/funding changes
  can update every KPI card and rule status on the page.
- `baselineMonthlyAmount` uses pooled `Integer` ceiling division
  `ceil((12*M + 4*Q + A) / 12)` so obligations never round downward for
  Track F's emergency-runway denominator. Because ceiling division can
  preserve the ceiling when a tiny annual/quarterly rule is added to an
  already-rounded-up pool, Invariant E-3 was refined to **non-decreasing
  monotonicity (`>=`)** and **strict positivity (`> zeroCents`) once at
  least one active fixed rule exists**.
- `RecurringRule`, `RecurringRuleId`, `clampDayInMonth`, and
  `fixedObligationMonthlyBaseline` are ready for direct reuse by Track F (`/forecast`).

---

## 14. Domain Encapsulation (`OverloadedRecordDot`) & Hardening Architecture (2026-11-30)

1. **GHC 9.10 `OverloadedRecordDot` + `NoFieldSelectors` over `lens` (`AUDIT-16`–`AUDIT-19`, commits `21e1ec4`..`c3e671a`):**
   - Exporting raw record field selectors (`rrAmount`, `accName`, `ymMonth`) in Haskell still leaks unvalidated record-update syntax (`x { field = ... }`) even when the data constructor is omitted, and `Domain.Transaction` previously exported `Transaction (..)` directly.
   - Instead of pulling in `lens` (~40+ transitive packages) and `TemplateHaskell` for a codebase that performs ~99% flat reads and ~0% deeply nested immutable updates, Bucktracker enables `OverloadedRecordDot` globally in `package.yaml` and uses module-local `DuplicateRecordFields, NoFieldSelectors` in `src/Domain/**`:
     - All 6 invariant-guarded entities (`Account`, `CategoryGroup`, `Category`, `YearMonth`, `Transaction`, `RecurringRule`) hide their constructors and `_`-prefixed internal fields behind explicit read-only `GHC.Records.HasField` instances (`acc.name`, `rule.amount`, `tx.id`, computed `tx.amount`), making unvalidated record-update syntax a compile error outside each defining module.
     - Pure DTOs (`Assignment`, `CategoryMonth`, `Rollover`, `MonthlyBudget`, `NetWorthPoint`, `CategorySpending`, `GroupSpending`, `CashFlowMonth`, `ImportedRow`, `ParsedStatement`, `RecurringRuleView`, `RecurringMonthSummary`) use unprefixed `NoFieldSelectors` fields accessed cleanly with dot syntax (`pt.netWorth`, `cm.assigned`, `row.bookingDate`), eliminating prefix soup with **zero new Hackage dependencies** and **zero TemplateHaskell**.
2. **Approved Hardening, Decomposition & Type-Safety Stack (`AUDIT-20`–`AUDIT-35`):**
   - **Control flow & effects (`D-1A`, `D-2A`):** Keep `mtl` (`ReaderT AppEnv`, `ExceptT`, `MaybeT`) to flatten nested `case`/`if`/CPS validation pyramids, paired with opaque `ReadTx` / `WriteTx` tokens (`withReadTx`, `withWriteTx`, `withWriteTxE`) for compile-time read-snapshot vs. `BEGIN IMMEDIATE` separation and automatic SQLite rollback on `Left`.
   - **Safe sync exceptions & HTTP (`D-3B`, `D-5A`):** Adopt `safe-exceptions` (`tryAny`/`catchAny`), `vault` (parse multipart uploads once on WAI `Request` `vault`), and `cookie` (`Web.Cookie.parseCookies`).
   - **Domain value wrappers & SQLite persistence (`D-4A`, `D-7A`):** Keep smart-constructed `newtype`s (`NonEmptyName`, `Iban`, `PositiveCents`, `DayOfMonth`, `MonthOfYear`, `RecurringSchedule`) + read-only `HasField`, keep `sqlite-simple` decomposed into `Db.Transaction.{Row,Query,Write,Edit}`, extract Lucid partials into `Api.View.*`, and ship trigger-based `0005_schema_check_constraints.sql` (`AUDIT-32`) ahead of Track UX (`0006`) and Track F (`0007_forecast_scenarios.sql`).
   - **Test harness (`D-6A`):** Keep `QuickCheck` plus test-only `async` and `temporary` (`lts-24.68`) for multi-threaded WAL contention tests and race-free temporary directories.

---

## 15. Future Postgres, Multi-User Auth & Self-Hosted SaaS Deployment (2026-12-01)

> **Status: Post-Track-F / Future Direction — Do NOT introduce multi-tenant `ledger_id`, user-auth, or `LedgerStore` abstractions during Wave 2–3 hardening or Track F (`/forecast`).**

Captured as Product Owner architectural direction for the post-Track-F evolution toward an eventual public multi-user SaaS hosted without recurring PaaS subscriptions:

1. **Storage Decoupling & Roadmap Execution Order:**
   - Finish hardening Wave 2 & Wave 3 (`AUDIT-26`–`AUDIT-35` ✅), **Storage Decoupling Level 1** (`docs/phases/storage-decoupling-level1-spec.md` ✅, commits `80f6bff` & `6ee49f4`), and **Option B (`Has*` `ReaderT`/`ExceptT` over Handle records)** (`docs/phases/mtl-has-reader-pattern-spec.md` ✅, commit `46ba92f`: `ConnEnv`/`ConnM`/`ActionM`, `db`/`dbE`, `runConnMutation`, shared `Api.Form.hoistDb`).
   - Execute **Track UX** (`docs/phases/phase-02-hardening-and-forecasting.md`: UX cohesion, persistent Accounts Strip & happy flows), then ship **Track F** (`/forecast`) and **Track G** (`docs/phases/track-g-daily-driver-polish-spec.md`: search, `payee_rules`, bulk cover-overspent, CSV/JSON export).
   - Then execute **Storage Decoupling Level 2** (`docs/phases/storage-decoupling-level2-spec.md`: pure `Store.Ledger.LedgerStore` Handle record + `MaintenanceOps`, `Db.Sqlite` / `Db.Postgres` split, and backend-agnostic `ledgerContractSpec`), followed by **Track H** (Playwright E2E, a11y, zero-PII logging, Stage 1 Docker/Caddy ops) and **Track I** (`hasql` PostgreSQL, multi-user Google OIDC + Argon2id auth, quotas, GDPR & Stage 3 SaaS Compose).

2. **Explicit SQL & `hasql` for PostgreSQL (No Cross-DB ORMs):**
   - Each backend owns its native SQL dialect and numbered DDL migrations (`migrations/sqlite/` and future `migrations/postgres/`), never squeezed through `persistent`/`beam`/`selda` or TemplateHaskell.
   - PostgreSQL uses **`hasql`** (`hasql-pool`, `hasql-transaction`) rather than `postgresql-simple`: explicit raw PostgreSQL with strict binary-protocol encoders/decoders and compile-time column-nullability discipline. Complex queries may be stored in plain `.sql` files loaded via Cabal `data-files` (`Paths_bucktracker`) where that improves readability and reviewability.

3. **Unified Multi-User Auth & Tenant Isolation:**
   - Separate **`users`**, **`user_identities`**, **`ledgers`** (`+ ledger_members`, enabling shared household budgets without schema rewrites), and **`sessions`** (storing SHA-256 hashes of random 256-bit `HttpOnly; Secure; SameSite=Lax` tokens alongside per-session `csrf_secret`).
   - Support both **Google OIDC** (Authorization Code + PKCE + `state` + `nonce`, keyed strictly on Google's immutable `sub` claim) and **email + Argon2id password** accounts, with strict verification rules preventing pre-hijacking via unverified email auto-linking.
   - Back `LedgerStore`'s per-request tenant scoping with Postgres **composite foreign keys** `(ledger_id, ...)` (making cross-tenant links impossible at the schema level) and optional Row-Level Security (RLS).

4. **Zero-Subscription Self-Hosted Deployment Stack (Ubuntu + Docker Compose):**
   - **3-stage rollout:** (1) Containerize single-user SQLite (`SIGTERM` pool drain, `GET /healthz`, configurable `BUCKTRACKER_PUBLIC_ORIGIN` / `BUCKTRACKER_SECURE_COOKIES`, multi-stage `debian:bookworm-slim` behind Caddy auto-TLS + Basic Auth / Tailscale), (2) plug in Level 2 `LedgerStore` + `hasql` `postgres:17`, and (3) layer multi-user auth, Caddy/app rate limits (including `/import/*`), zero-PII logging, full ledger export, `ON DELETE CASCADE` GDPR deletion, and `age`-encrypted off-box `pg_dump` backups.

5. **Structured Security & Operational Logging (Zero-PII JSON Handle):**
   - Expose a thin `Logger` handle on `AppEnv` (`noopLogger` in test suites, zero TemplateHaskell) writing single-line JSON events via `aeson` to `stdout` for Docker log rotation, `jq`, `fail2ban`, or Loki.
   - **Zero-PII invariant:** never log payees, euro amounts, IBANs, raw bank statement uploads, cookies/tokens/passwords, or raw SQL parameter values.
   - Pair every HTTP request with a per-request `request_id` (UUID), wire Warp `setOnException` to log unexpected Haskell exceptions server-side while keeping HTTP `500` responses generic, and emit typed event codes (`WARN` for `host_rejected`/`csrf_rejected`/`origin_rejected`/`body_too_large`/`multipart_malformed`/`auth_failed`/`rate_limited`, `ERROR` for `corrupt_row`/`backup_failed`/`migration_failed`, and `INFO` for lifecycle/auth/export/delete audit events). Wire core request/security/bug logging in Deployment Stage 1 and multi-user auth/tenant events in Stage 3.

---

## 16. Track UX: Ritual Happy Flows, Navigation Consolidation & Ergonomics (2026-12-01)

Architectural rulings for Track UX (`docs/phases/phase-02-hardening-and-forecasting.md`, queued immediately after Storage Decoupling Level 1 + Option B `Has*` `ReaderT`/`ExceptT`, and immediately before Track F `/forecast`):

1. **Navigation Consolidation Without Breaking Routes:**
   - Collapse top-level navigation to daily workflows (`Budget`, `Transactions`, `Reports`, plus `Forecast` once Track F lands), a semantic `<details class="nav-more">` (`Tools`: `Recurring`, `Import`, `Accounts & Backups`), a global `+ Transaction` `<dialog>`/`n` trigger, and a persistent `<aside id="accounts-strip">` with inline Reconcile drawers. Keep existing `/categories`, `/accounts`, `/recurring`, and `/import` routes intact so bookmarks and tests never break, while folding day-to-day group/category creation, renaming, reordering, and archiving directly into `/budget`.
2. **Invariant 5 Preservation on Triage Pills:**
   - Committed `transactions` never hold uncategorized expenses (`Categorized (NonEmpty TransactionLine)`). Triage pills on `/transactions` therefore surface real committed actionable states (`"N uncleared"` → `?status=uncleared`, `"N overspent"` → `/budget`, `"€X Ready to Assign"` → `/budget`), reserving uncategorized prompts strictly for uncommitted `/import/preview` rows.
3. **Migration Numbering (`0006_ux_ordering_and_reconciled_at.sql`):**
   - Persist `sort_order` (`category_groups`, `categories`) and `last_reconciled_at` (`accounts`, stamped atomically inside `reconcileAccountIfMatches`) in `0006_ux_ordering_and_reconciled_at.sql`, shifting Track F (`0007_forecast_scenarios.sql`) and Track G (`0008_payee_rules.sql`).
4. **Pure + Atomic Allocation & Move-Money Loops (`POST /budget/copy-previous`, `POST /budget/move`):**
   - Both helpers emit only standard `assignments` rows inside `withImmediateTransactionE`, keeping **Invariant 1** (`budgetBalancesAccounts`) exact by construction and ensuring overspending nudges (`<Category> is overspent by €X`) resolve through real envelope reallocations.
5. **Ephemeral Client-Side Payee Memory (`localStorage`):**
   - Client-side `payeeCategoryMemory` (`@alpinejs/csp` `Alpine.data` bound via `data-*`, wrapped in `try/catch`) pre-selects a last-used category purely as UI convenience; Haskell server validation remains sole source of truth until/beyond Track G's persistent `payee_rules`.
6. **Implementation Note (2026-12-03 — Track UX Shipped, `Steps UX-1`..`UX-6`, `632` Tests):**
   - **Cross-page `coverDrawer` submission (`UX4-01`):** Only the inline `/budget` trigger uses HTMX (`hx-post="/budget/move"` targeting `#budget-content`); `overspendingNudgeBanner` on `/transactions`, `#quick-add-panel`, and `/import` uses a plain progressive-enhancement `<form method="post">` so browser submits follow `/budget/move`'s allowlisted `303` redirect (`/transactions`) or full-page render cleanly without HTMX swap-target or nested-document mismatches.
   - **Single-snapshot nudge/triage reads (`UX4-03`):** `Api.Transactions.renderFragmentWithCta` (`OutcomeCta`) and `Api.Import.commitSteps` load `Db.loadBudgetHistory` once per request and derive triage counts, payday CTAs, and overspending nudges from that single snapshot.

---

## 17. Maintenance Deep-Dive Rulings: Algebraic Core, Modern GHC, Frontend Pipeline, Rollover Policies & Plugin API (2026-12-02)

Product Owner interview decisions captured during the 2026-12-02 repository-wide audit ([`docs/reviews/2026-12-02-deep-maintenance-and-vision-audit.md`](docs/reviews/2026-12-02-deep-maintenance-and-vision-audit.md), master queue in [`docs/ROADMAP.md`](docs/ROADMAP.md)):

1. **Product Identity & Modular Monolith Rule:**
   - Optimize first for a world-class personal & household daily driver while keeping clean boundaries (`Store.Ledger.LedgerStore`, portable JSON archive) so open-source self-hosting (Track H) and multi-user PostgreSQL SaaS (Track I) remain straightforward.
   - Reject microservices and intra-request parallel SQLite queries (both violate single-transaction ACID conservation and add latency); restrict concurrency to WAL non-blocking readers, bracketed in-process `Async` background workers (webhook queue, scheduled backups/sync), and pure `parMap` simulation paths.
2. **Algebraic Domain Modeling & Modern GHC 9.10 Extensions (`docs/phases/codebase-modernization-spec.md`):**
   - Formalize `Cents` as a lattice-ordered Abelian group (`groups`: `Group`/`Abelian`, Jordan decomposition `jordanSplit`, `monus`, `splitEvenlyAt`), `YearMonth` (packed single `Int`), and entity maps as unboxed `IdMap`/`IdSet` (`IntMap`/`IntSet`) with explicit `nominal` `RoleAnnotations` (`AUDIT-36`).
   - **Update (2026-12-09..11, Hardening Wave 4 `AUDIT-36`–`AUDIT-40` shipped, `1,371` tests):** Upgraded `package.yaml` and `.hlint.yaml` from `GHC2021` to **`GHC2024`** (removing redundant `DataKinds`, `LambdaCase`, and unused `FunctionalDependencies`), added `-Wincomplete-record-selectors`, `-Wambiguous-fields`, `-Woperator-whitespace`, and `-Wredundant-bang-patterns`, dropped `envparse`, `transformers`, and **`torsor`** (pruning zero-caller `HasId`, `Balance` / `Torsor Balance Cents`, and unlawful `Torsor YearMonth Months` — a bounded `[1900-01, 2200-12]` interval cannot form a total $\mathbb{Z}$-torsor without breaking closure/DoS bounds, so `YearMonth` uses `Integer`-widened `addMonthsChecked`/`addMonthsClamped`), adopted test-only `quickcheck-classes-base` (`test/Test/Laws.hs`) for automated `Eq`/`Ord`/`Semigroup`/`Monoid` law gates, unified all 12 enums and 9 IDs in `Domain.Codec` (`TextEnum` 0-arity CAF + `AsPositiveId`), completed `ReadTx`/`WriteTx` + atomic `/budget` batch writes + `HasAppEnv`, replaced positional `unsafeReconstruct*` with named `*Fields` records, and shipped zero-dep local `Validation` (`Domain.Validation`), pointwise `IdMap` / `MonoidalMap` (`Domain.Id`, superseding `validation-selective` / `monoidal-containers`), and structured `AppError` in `ActionM` ahead of Track 8 & Track 9.
   - **Scoped TemplateHaskell / `QuasiQuotes` Refinement (superseding repo-wide blanket ban where justified):** Keep `src/Domain/**` and `src/Api/**` strictly Zero-TH, while permitting `QuasiQuotes` (`Database.SQLite.Simple.QQ.sql`) in `src/Db/**`, `file-embed` solely in `src/Infra/EmbeddedAssets.hs` for single-binary asset/migration bundling, and `refined` literals in `test/**`. *(Note: `MOD-1..4` completed cleanly without enabling any of these, so the repository remains 100% Zero-TH and Zero-`QuasiQuotes`; `DuplicateRecordFields` and `NoFieldSelectors` were promoted to global `package.yaml` `default-extensions` in `a5acd2f`.)*
3. **First-Class Frontend Build Step & `Idiomorph` UX Upgrade (amending §12's zero-build rule post-Track UX):**
   - Adopt a fast `esbuild` + `lightningcss` + TypeScript frontend build step (`frontend/` -> minified `static/app.min.{js,css}`), paired with content-hashed `?v=<sha256>` immutable caching, `wai-extra` `gzip` compression, **HTMX `Idiomorph` DOM morphing** (`hx-swap="morph:outerHTML"`), native HTML `popover` menus, and a global `⌘K` Command Palette while keeping Pico CSS v2 semantic markup and strict `script-src 'self'; style-src 'self'` CSP intact.
4. **Parametric Rollover Algebra, Category Goals & Credit-Card Envelopes (`docs/phases/track-settings-and-budget-algebra-spec.md`):**
   - Support user-configurable presentation settings (`/settings`) and per-ledger / per-category `RolloverPolicy` (`StrictRtaReset` vs. YNAB4 `CarryCategoryDebt` for reimbursable expenses vs. `SweepToRta` / `CapCarryAt`), all satisfying $\text{carry}_P(x) + \text{rtaAdj}_P(x) = x$ so Invariant 1 holds universally, alongside `CategoryGoal`s, `CreditCard` payment envelopes, and Dutch *Spaarpotjes* parity checks.
   - **Implementation note (2026-12-08, `SET-1`..`SET-4` shipped, `1,175` passing tests):** Under `CreditCard` envelopes (`SET4-01`), card purchases debit spending category $C$ **once** (preserving true available balances without double-debiting), reserve $+r = \min(s, \text{remainingBaseline})$ into the card's payment category directly inside `Domain.Budget.rolloverMonthsWith` (with same-month refund netting and ascending `AccountId` capacity threading), and settle via `-legAmt` on `TransferLeg` card payoffs — upholding the generalized conservation law $\sum \text{available} + \text{RTA} = \text{onBudgetBalanceTotal} + \sum_{\text{card}}(\text{cumReserved} - \text{cumCardTransfers})$ at every month (which reduces identically to `budgetBalancesAccounts` when no credit cards exist).
5. **Canonical SQLite v1 Schema Squash & Lossless Archive (`docs/phases/schema-squash-v1-spec.md`, `docs/phases/gdpr-portable-bundle-spec.md`):**
   - Squash `0001..000N` into one `STRICT`, `WITHOUT ROWID`, native-`CHECK` `migrations/0001_initial.sql` right before importing real personal ledger data, paired with lossless `BucktrackerArchiveV1` JSON export/restore (`--export-archive` / `--import-archive`) and forensic `VACUUM` GDPR erasure.
   - **Implementation note (2026-12-09, Track 7 Complete — `T7-1` + `T7-2`, `1,228` passing tests):** Implemented lossless `LedgerArchiveV1` / `ArchiveEnvelope` (`src/Domain/Archive.hs`) using hand-written `aeson` smart-constructor codecs (zero `autodocodec`/`cassava` deps), canonical SHA-256 `payloadSha256`, pure `validateAndVerifyArchive` verifying the generalized conservation law via `Domain.Budget.rolloverMonthsWithDeltas` (`T71-02`), single-snapshot `Db.Archive.exportLedgerArchive{,Conn}` + atomic `restoreLedgerArchive{,Conn}` (`IntoEmpty` / `ReplaceWithBackup`), forensic `Db.Maintenance.eraseAllLedgerData{,Conn}` (`PRAGMA secure_delete = ON`, FK-ordered `accounts`-before-`categories` deletion per `T71-01`, `VACUUM`, `PRAGMA wal_checkpoint(TRUNCATE)`), CLI `--export-archive` / `--import-archive` / `--erase-ledger --confirm-erase`, and web endpoints `GET /export/{archive.json,transactions.csv,budget.csv,snapshot.db}` (strict `BS.readFile` per `T72-01`), `POST /export/restore-json` (`10 MiB` cap, `"RESTORE"` confirmation, `400` on bad input), and `POST /settings/erase-ledger` (`"ERASE"` confirmation, `400` on bad input).
   - **Implementation note (2026-12-14, Track 8 Complete — `1,407` passing tests):** Squashed `migrations/0001..0012` into a single canonical `STRICT` `migrations/0001_initial.sql` (`WITHOUT ROWID` on `assignments`, `category_goals`, `forecast_rule_overrides`, `forecast_account_rates`, and `schema_migrations`), folding all triggers into native inline `CHECK`s aligned 1:1 with `Domain.Codec.TextEnum`, enforcing `transactions.transfer_id ON DELETE CASCADE`, adding `PRAGMA cache_size = -16000` + `PRAGMA optimize`, adding the exact-filename `LegacyPreSquashDatabase` guard (`T8-01`) + `--reset-db --yes-i-am-sure`, and verifying zero `USE TEMP B-TREE` / full covering-index plans in `Db.QueryPlanSpec`. Ready for real personal ledger import.
6. **Content-Negotiated `HTML`+`JSON` Routes, Scoped `/api/v1` Plugin API & `--mcp` (`docs/phases/track-api-json-plugins-spec.md`):**
   - Unify UI handlers around `PageResponse a` (`MimeRender HTML` + `ToJSON` + `422` `UVerb`), expose token-scoped `/api/v1/*` + OpenAPI 3.0 (`openapi3` 3.0.3) + signed webhooks for bank sync / mobile shortcuts / external sheets, and provide `bucktracker-exe --mcp` for local AI copilot analysis.
   - **Implementation note (2026-12-14, Track 9 Step `API-2` shipped, `1,440` passing tests):** Shipped `migrations/0002_api_tokens_and_webhooks.sql`, `Domain.ApiToken` / `Db.ApiToken` / `Api.Auth.Token` (`bt_pat_...` SHA-256 hashed tokens, `requireScope` strictly enforcing Bearer auth on all `/api/v1/*` endpoints except loopback `GET /api/v1/openapi.json`), `/settings/tokens` display-once UI, and curated `/api/v1/*` endpoints backed by zero-TH `autodocodec` + `autodocodec-openapi3` + `openapi3` (`idempotencyKey` replay on `POST /api/v1/transactions`, `apiSyncHash` + `payee_rules` on `POST /api/v1/import/sync`).
   - **Implementation note (2026-12-15, Track 9 Step `API-1` shipped, `1,453` passing tests):** Shipped `src/Api/Response.hs` (`PageResponse a`, `RenderHtmlPage`, `RenderMode`, `FlashBanner`, `PageOutcome`, `respondOutcome`), using `Lucid.ToHtml` (`relaxHtmlT`, zero `{-# OVERLAPPING #-}`, `API1-01`) + `Data.Aeson.ToJSON` (omitting `csrf` and `renderMode`) to serve `HTML`+`JSON` on `/budget`, `/transactions`, `/reports`, `/accounts`, and `GET /recurring`, plus `UVerb` `200`/`422` responses with HTMX `responseHandling` (`Api.Html`) on `/budget`, `/transactions`, and `/accounts` mutations. `/recurring` `POST` mutations intentionally remain `303` PRG / `400`/`404` HTML-only so browser F5 refresh never duplicates rules.
   - **Implementation note (2026-12-15, Track 9 Step `API-4` shipped, `1,478` passing tests):** Shipped zero-new-dep `bucktracker-exe --mcp` (`src/Api/Mcp.hs`, `src/Cli.hs` `McpWriteMode = McpReadOnly | McpAllowWrites`, `app/Main.hs` bracketed no-Warp stdio loop) exposing 4 read tools (`get_budget_snapshot`, `query_transactions`, `get_spending_trends`, read-only `simulate_forecast`) and 3 `--allow-writes`-gated write tools (`record_quick_expense` strictly forcing `Uncleared`, `propose_payee_categorization_rule`, and atomic `cover_overspent_envelope`).
   - **Implementation note (2026-12-15, Track 9 Step `API-3` & Track 9 Complete — `1,528` passing tests):** Shipped `Domain.Webhook` (`WebhookEventType` `TextEnum`, RFC 4231 `signWebhookPayload`, SSRF-safe `validateWebhookUrl` blocking non-loopback `http://`, embedded whitespace, empty/dot/colon-leading hosts, and `'@'` userinfo per `API3-03`), `Db.Webhook` CRUD, and `Infra.Webhook` (`WebhookDispatcher`, bounded `TBQueue` cap 256 drop-on-full, bracketed `withAsync` `withWebhookWorker`, `configureWebhookRequest` with `redirectCount = 0` closing `302` SSRF redirects per `API3-01`, immediate-first `[0, 1s, 5s, 30s]` backoff per `API3-02`, and `tryAny` isolation), wired post-commit into `Api.{Transactions,Import,V1}` with CSRF-protected `/settings/webhooks` display-once secret UI. All four Track 9 steps (`API-1`..`API-4`) are complete.
   - **Post-Track 9 `TypeFamilies` Rent-Test Ruling (2026-12-15, `0d1d72a`, `1,535` passing tests):** Audited both candidates from `docs/ROADMAP.md`: (1) skipped HKD (`type family Field phase a`) because `*Form`, `*Draft`, `*Fields`, and `Api.V1.Dto` records genuinely diverge across layers; (2) replaced `Account`'s correlated `(AccountType, Maybe CategoryId)` pair with a plain ADT `AccountKind` (`CreditCardAccount CategoryId` vs four non-card kinds, validated at `Db.Account.fromRow` and `Domain.Archive.Codec.accountFromJSON`), making invalid `CreditCard` coupling unrepresentable at compile time without paying `TypeFamilies` / `SomeAccount` existential wrapping across 18 modules.


---

## 18. Hardening Wave 5 Product Owner Rulings (`AUDIT-41`–`AUDIT-48`, 2026-12-15)

Product Owner decisions resolving all remaining design questions for Hardening Wave 5 ([`docs/phases/hardening-wave-5-audit-41-48-spec.md`](docs/phases/hardening-wave-5-audit-41-48-spec.md), parent audit [`docs/audits/post-track-9-architectural-review.md`](docs/audits/post-track-9-architectural-review.md)):

1. **Keep & Emit `EventEnvelopeLow` (`"budget.envelope_low"`, `AUDIT-44`):**
   - Retain `EventEnvelopeLow` / `EnvelopeLowEvent` in `Domain.Webhook`, `Db.Field`, and `/settings/webhooks`, and emit `EnvelopeLowEvent` inside `App.LedgerService` whenever an expense (or spending edit/import) drops a category that has a `CategoryGoal` below **20% of its goal target** (using integer-cent comparison, e.g., `available * 5 < target` while `available >= zeroCents`, so negative overspending continues to emit `CategoryOverspentEvent` without noisy double-firing, or crossing downward from `>= 20%` to `< 20%`).
2. **Preserve Backward-Compatible Signed `lines[].amountCents` on `POST /api/v1/transactions` (`AUDIT-44`):**
   - Keep `CreateTransactionRequest.lines[].amountCents` strictly signed (**negative = expense, positive = refund**), matching existing `Api.V1Spec` payloads without breaking existing plugin consumers. Enforce **non-zero** amounts (`amountCents /= 0`) and make the sign convention explicit in `HasCodec` field descriptions, `OpenAPI 3.0` request-body schemas/examples, and `Api.V1Spec` negative tests.
3. **Explicit `is_savings_group` Column for Dutch *Spaarpotjes* Parity (`AUDIT-46`):**
   - Ship `migrations/0003_category_group_role.sql` adding `is_savings_group INTEGER NOT NULL DEFAULT 0 CHECK (is_savings_group IN (0, 1))` to `category_groups` (auto-backfilling any existing group named `'Savings Goals'` case-insensitively), modeled in Haskell as `GroupRole = StandardGroup | SavingsGoalsGroup`. Users can rename their savings group freely (e.g., `"Spaarpotjes"`) without silently disabling savings-vs-envelope parity checks.
4. **Honest HTTP Error Statuses (Zero `200 OK` Errors), Fail-Loud `CorruptDatabaseRow` & Opt-In `TypeFamilies` Rent Test (`AUDIT-45`, 2026-12-17):**
   - **No HTTP `200 OK` on validation/domain/server errors (superseding early MVP `200`-with-banner convention):** Every HTML/HTMX mutation route returns `422 Unprocessable Entity` on validation or domain rejection (via `PageOutcome`/`UVerb` on `/accounts`, `/budget`, `/categories`, `/transactions` or `Api.Monad.htmlStatus` on `/forecast`, `/settings`, `/import`, swapped in place by `Api.Html`'s HTMX `responseHandling`), `400`/`422`/`503` via `RestoreFailureStatus` on GDPR restore/erase, and `404`/`409`/`422` via total `Api.Error.domainErrorStatus` on `/api/v1/*`.
   - **Unified `Db.Error.CorruptDatabaseRow`:** Every `Db.*` row assembler decodes via private `Raw*Row` structs (zero orphan `FromRow` instances) and throws `Db.Error.CorruptDatabaseRow { table, rowId, detail }` on any corrupt persisted row — zero silent default fallbacks or dropped rows.
   - **Opt-In Rent Test for `TypeFamilies` & Separate `UndecidableInstances` Gate:** Both remain `within: []` in `.hlint.yaml` by default. `TypeFamilies` may be allowlisted per-module only when (1) an upstream library's typeclass API literally requires an associated type family and no built-in combinator (`Vault`, `Header`, `UVerb`) solves it, or (2) a plain ADT/`newtype`/`HasField` cannot express the invariant without worse ergonomic/existential (`Some*`) cost. `UndecidableInstances` is gated separately and requires both GHC needing it for an approved instance and an adjacent termination comment.

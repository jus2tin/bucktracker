# Bucktracker — Architecture (the Owner's Manual)

This is the plain-English tour: how a click in the browser turns into a
row in SQLite and back, and how the budgeting math actually works. It
deliberately skips Haskell syntax trivia — read the code itself for
that, with `DECISIONS.md` for *why* each choice was made. This file is
for *how it fits together* and *where to go to change something*.

If you only read one section, make it
["Where do I change X?"](#where-do-i-change-x) — it's the fastest way
back into this codebase after time away from it.

## The shape of it

Four layers, each only allowed to know about the ones below it:

```
 Browser (HTMX) / /api/v1 (JSON) / --mcp (stdio JSON-RPC)
      |  transport-specific input/output
      v
 src/Api/     <- Servant routes, handlers & MCP JSON-RPC. Thin translation.
      |  commands & shared queries
      v
 src/App/     <- App.LedgerService: single ledger use-case seam (1 post-commit
      |          snapshot + uniform post-commit webhook dispatch).
      v
 src/Domain/  <- Pure business logic. No IO, no SQL, no HTTP. The
      |           actual "budgeting app" lives here (including Domain.EnvelopeEvents).
      | (Api & App call Db for persistence — Domain never does)
      v
 src/Db/      <- SQLite queries. Talks to Domain's types, never the
                  other way around.
```

The rule that matters: **`Domain/` never imports `Api/`, `App/`, or `Db/`.** You
can read and understand the entire budgeting engine (`src/Domain/`)
without a database or a web server in the picture at all — which is
exactly how it's tested (`test/Domain/`, pure QuickCheck properties, no
I/O whatsoever). Every ledger write across HTML forms, `/api/v1/*`,
statement imports, bank auto-sync, and `--mcp --allow-writes` routes
through `App.LedgerService` (parameterized by a lightweight `LedgerEnv`
carrying one `DbConn`, a `WebhookDispatcher`, and `viewedMonth`), ensuring
at most one post-commit `BudgetHistorySnapshot` load per mutation and
identical post-commit webhook dispatch (`Domain.EnvelopeEvents.envelopeEvents`
emits `CategoryOverspentEvent` / `EnvelopeLowEvent` only when a write
worsens an envelope, `editInflow` re-emits `InflowReceivedEvent` only when
amount/date/account changes, and multi-account `syncExternalImport`
announces already-committed accounts even if a later account fails with
`422`). `Api/` stays thin HTTP/MCP translation over `App.LedgerService`,
`Domain/`, and single-snapshot `Db/` reads.

There's a fourth, much smaller piece: `app/Main.hs` wires up validated
config (`src/Config.hs`, enforcing port `1..65535` and non-empty DB
path), handles one-shot operator CLI flags (`--init-db`,
`--integrity-check`, and `--backup [DEST]`), or opens the SQLite
connection pool inside `Control.Exception.bracket` (`Db.Pool.createPool`
/ `closePool`) and starts the Warp web server bound strictly to
`127.0.0.1` (with `setOnExceptionResponse genericErrorResponse`
suppressing raw exception details on unhandled errors). Maintenance
flags `--integrity-check` and `--backup [DEST]` use
`Db.Pool.openExistingForMaintenance` so missing database paths fail
cleanly without creating files, switching WAL mode, or running pending
migrations. `Db.Pool` configures a single-stripe pool of at most 4
connections (`busy_timeout = 5000` first on every connection,
`journal_mode = WAL` + `wal_autocheckpoint = 1000`, an automatic
verified `backups/pre-migration-*.db` snapshot via
`Db.Backup.createTimestampedBackup` whenever
`Db.Migrations.hasPendingUpgrade` detects an existing schema being
upgraded, `runMigrations` once on pool creation, and
`PRAGMA wal_checkpoint(TRUNCATE)` on `closePool` via `safe-exceptions`
`tryAny` so clean exits fold `.db-wal` back into the main DB file). Every
HTTP handler in `src/Api/*` checks out **one** opaque
`Db.Handle.DbConn` per request (`Api.Monad.withConnEnv` / `runConnMutation`
over `DbPool`, packing `ConnEnv { connApp :: AppEnv, connDb :: DbConn }` for
`ConnM` / `ActionM` via a single `HasAppEnv` class for boot-time capabilities
and `MonadReader ConnEnv`-constrained `db`/`dbE`/`askDbConn` preserving the
compile-time `AppM` pool-checkout firewall — never importing
`Database.SQLite.*` or `Db.Tx` directly, enforced by
`.hlint.yaml`), running multi-statement writes and read-then-write checks
through `Db.Tx.withWriteTxE` / `withImmediateTransactionE`
(`BEGIN IMMEDIATE`, wrapping `COMMIT` inside `onException ... ROLLBACK`,
automatically rolling back `Left`, and enforcing `ReadTx`/`WriteTx`
separation inside `Db.*`) and multi-table page renders through cohesive
single-snapshot `Db.*` loaders (`Db.Budget.loadBudgetHistorySnapshot` /
`loadBudgetPageSnapshot` / `loadReportsSnapshot`, `Db.Forecast.loadForecastSnapshot`
with 4-query bulk `listForecastScenariosTx`, `Db.Export.loadExportSnapshot`,
`Db.Transaction.loadAccountsSnapshot`, `Db.Category.loadCategoriesSnapshot`,
`Db.Recurring.loadRecurringSnapshot`, `Db.Import.loadImportPageSnapshot`)
backed by `Db.Tx.withReadTx` (`BEGIN DEFERRED` consistent WAL snapshots).
`Db.Transaction` acts as a thin `DbConn` facade over
`Db.Transaction.{Row,Query,Write,Edit}` (and exposes the plain
`AccountStripItem` DTO with module-local `DuplicateRecordFields`/
`NoFieldSelectors`), and local backups enter `AppEnv`
strictly as `appCreateBackup :: Maybe (IO (Either Text FilePath))` wired
via `Db.Backup.mkSerializedBackupAction` (hiding `"Create Backup"` when
`Nothing`).

## Localhost security & CSRF

Bucktracker binds strictly to `127.0.0.1` with no user accounts, which
keeps LAN neighbors out — **not** malicious websites opened in the same
browser on the same machine (CSRF and DNS rebinding). Every HTTP request
therefore passes through `Api.Middleware.securityMiddleware` (wired
directly inside `Api.application` so both `app/Main.hs` and `test/Api/*`
run the exact same stack), outer-to-inner:

1. **Strict response headers on every status code (`200`, `303`, `403`,
   `413`, …):** `Content-Security-Policy` (`default-src 'none';
   script-src 'self'; style-src 'self'; img-src 'self' data:; font-src
   'self'; connect-src 'self'; form-action 'self'; base-uri 'none';
   frame-ancestors 'none'`), `X-Content-Type-Options: nosniff`,
   `Referrer-Policy: same-origin`, and `X-Frame-Options: DENY`.
2. **`Host` header allowlist (DNS-rebinding defense):** Rejects anything
   other than `localhost`, `127.0.0.1`, `localhost:<port>`, or
   `127.0.0.1:<port>` (including missing `Host`) with `403 Forbidden`
   before touching cookies, request bodies, or SQLite.
3. **Stateless per-boot 256-bit CSRF defense (`CsrfToken`):** `app/Main.hs`
   generates one OS-CSPRNG 256-bit token (`generateCsrfToken`, two v4
   UUIDs) stored on `AppEnv` (`appCsrfToken`). Non-static `GET`/`HEAD`
   responses set `Set-Cookie: bt_csrf=<token>; Path=/; HttpOnly;
   SameSite=Strict` whenever a valid cookie isn't already present
   (parsed with RFC 6265 `Web.Cookie.parseCookies`, transparently
   refreshing stale cookies after a server restart). On unsafe methods
   (`POST`/`PUT`/`PATCH`/`DELETE`), the middleware first verifies
   `Sec-Fetch-Site` (`same-origin`/`none`), `Origin`, and the `bt_csrf`
   cookie (via a zero-allocation `BS.index` `constTimeEq` loop) *before*
   reading body bytes, then requires **either** `X-CSRF-Token` (attached
   to every HTMX request by `static/app.js`'s `htmx:configRequest`
   listener from `<meta name="csrf-token">`) **or** a matching `_csrf`
   form field (parsed for `multipart/form-data` via `tryAny` and cached
   on the WAI `Request` `vault` via `appMultipartVaultKey` so non-JS
   progressive-enhancement submissions keep working without double
   parsing).
4. **Streaming request body cap (`readBodyUpTo`):** Reads chunks via
   `getRequestBodyChunk`, aborting immediately with `413 Payload Too
   Large` once accumulated bytes exceed `64 KB` (`10 MB` on
   `/import/preview`, `2 MB` on `/import/commit`) and replaying bounded
   bytes downstream via `setRequestBodyChunks`.

## Static assets

Pico CSS, HTMX, and Alpine.js (the `@alpinejs/csp` build) are vendored,
pinned, minified files checked into `static/` — never fetched from a
CDN, never run through a bundler. They're installed via Cabal
`data-files` (`package.yaml`, the exact mechanism `migrations/*.sql`
already used — see `DECISIONS.md` §7/§12), located at runtime via the
generated `Paths_bucktracker.getDataDir`, and stored once at startup as
`appStaticDir` on `AppEnv` (`src/Api/Monad.hs`). `Api.hs` mounts
`"static" :> Raw`, served via `wai-app-static`'s `serveDirectoryWith`
with `ssMaxAge = NoMaxAge` — deliberately not `servant-server`'s own
`serveDirectoryWebApp`, whose default one-year `Cache-Control: max-age`
is right for content-hashed CDN assets but wrong here: these files have
no hash in their names and change on every Track A step, and a
year-long browser cache silently serving a stale `app.js` past a
rebuild is exactly the kind of bug a live-browser check (CLAUDE.md
"Run the app") exists to catch, not reproduce. So `GET /static/pico.min.css`, `/static/app.css`, `/static/htmx.min.js`,
`/static/alpine-csp.min.js`, and our own `/static/app.js` all just work,
including in tests (`Api.Setup` resolves the same `appStaticDir` the
real app does). `Api.Html.page` links all five from `<head>` — zero
inline `<style>` elements (all app overrides, `.htmx-indicator`, and
`[x-cloak]` live in `/static/app.css`, paired with `<meta
name="htmx-config">` setting `includeIndicatorStyles: false` (so HTMX
never injects an inline stylesheet at boot) and a `responseHandling` table
that swaps `422 Unprocessable Entity` validation fragments in place), and `htmx.min.js`,
`app.js`, and `alpine-csp.min.js` deferred in that exact order so
`Alpine.data(...)` components register before Alpine initializes. Server
values passed into Alpine components always travel via `data-*`
attributes (`data-initial-value`, `data-cleared-cents`,
`data-archived-extra`), never string-interpolated into `x-*` attributes,
keeping every page clean under strict `script-src 'self'; style-src
'self'` Content-Security-Policy. No CDN, no network dependency:
Bucktracker works fully offline.

## Request lifecycle: clicking "Add expense"

Concretely, here's everything that happens when someone on the
Transactions page fills in the spending form and clicks submit.

1. **Browser → HTMX.** The form has
   `hx-post="/transactions/spending" hx-target="#transactions-content"
   hx-swap="outerHTML"`. HTMX intercepts the submit, sends a perfectly
   ordinary form POST to that URL, and — this is the only "magic" HTMX
   does — takes whatever HTML comes back and swaps it into
   `#transactions-content` instead of letting the browser navigate to a
   new page. No JSON, no client-side framework, no build step.

2. **Servant routes it.** `src/Api/Transactions.hs` declares
   `Header "HX-Request" Text :> "transactions" :> "spending" :>
   ReqBody '[FormUrlEncoded] NewSpendingForm :> Post '[HTML] (Html ())`.
   Servant matches the URL and method, decodes the raw form fields (all
   plain `Text`) into a `NewSpendingForm` record via `FromForm` —
   matched by the HTML `name="..."` attributes — and hands the handler
   the `HX-Request` header as a `Maybe Text` (HTMX always sends
   `HX-Request: true`; a plain browser form POST never sends it at
   all).

3. **The handler does HTTP-shaped validation.**
   `createSpendingHandler` (flattened via `ExceptT` inside `runTransactionMutation` and `validateSpendingForm` using `Api.Form`'s `hoistMaybe`/`hoistEither`/`ensure`) turns the form's
   `Text` fields into real types: an `AccountId`, `CategoryId`s, a `Day`
   (bounded to years `1900..2200` via `Domain.Parse.parseIsoDashedDate`,
   matching `Domain.Types.mkYearMonth`), a validated payee
   (`validatePayee`: trimmed, `<= 160` chars, no control characters),
   and `Cents` amounts — using small overflow-safe total parsers
   (`Domain.Parse.parseStrictInt64`, `Domain.Money.parseNonZeroSignedEuros`
   `Domain.Money`, `Domain.Parse.parseIsoDashedDate`; never
   `Prelude.read`, which can crash on bad input, and never raw `Int64`
   decimal wraparound). It rejects unequal `lineCategoryId`/`lineAmount`
   field counts rather than silently truncating via `zip`, and checks
   the account and categories actually exist and are not archived.
   Anything wrong here short-circuits straight to an error message —
   the database is never touched.

4. **The Db layer enforces transactional invariants.** Using the single
   `Connection` borrowed by the handler's top-level `Api.Monad.withConn`,
   the handler calls `Db.insertSpending` (`src/Db/Transaction.hs` ->
   `src/Db/Transaction/Write.hs`), which verifies inside
   `Db.Tx.withImmediateTransactionE` (`BEGIN IMMEDIATE`) that the
   account exists (`UnknownAccountId`), is active (`ArchivedAccount`),
   is on-budget (`CategorizedTransactionRequiresOnBudgetAccount`), and
   that every line's category is active (`ArchivedCategory`), before
   inserting into `transactions` and `transaction_lines` atomically (rolling
   back on any `Left` or exception).

5. **Success re-renders, fragment or full page.** On that same borrowed
   `Connection`, `renderFragment` opens a consistent point-in-time WAL
   snapshot (`Db.Tx.withReadSnapshot`), re-reads the current month's
   accounts/categories/transactions straight back out of `Db.*`, and
   delegates HTML construction to `Api.View.Transactions.transactionsContent`
   (and `Api.View.Transactions.Forms`), which builds the updated
   `#transactions-content` `Html ()` value with ordinary Lucid
   combinators (`table_`, `tr_`, `td_`, …) — there's no diffing or
   templating language, it's just Haskell building a tree of HTML. It
   then hands that, and the `HX-Request` header from step 2, to
   `Api.Html.pageOrFragment`: an HTMX request gets just that `Html ()`
   value back; a plain browser request (HTMX didn't load, is blocked,
   or JS is off) gets it wrapped in a full `Api.Html.page` instead —
   the progressive-enhancement fallback, since every `<form>` also
   carries a real `method="post" action="..."` pair, so a plain
   submission is a genuine page navigation, not a dead click. This one
   function is also what fixed a real bug: earlier, `Api.Transactions`
   and `Api.Budget` wrapped *every* response in `page` unconditionally,
   so HTMX kept swapping a full document — `<head>`, `<nav>`, scripts
   and all — into `#transactions-content`/`#budget-content`, nesting a
   new copy of the page inside itself on every single click.

6. **Servant serializes it, HTMX swaps it in.** `servant-lucid`'s
   `MimeRender` instance turns that `Html ()` into the HTTP response
   body. HTMX receives the 200 and replaces `#transactions-content` —
   the new expense's row appears, with no full page reload.

Every other HTMX-enabled page (`Api.Accounts`, `Api.Categories`, `Api.Budget`) is
the exact same shape: parse the form → ask `Domain`/`Db` to do the real
work → re-render through `pageOrFragment` on success *or* on a
validation error (so the error banner and the unchanged table render
together, not a separate error page). (`Api.Recurring` on `/recurring`
deliberately uses standard `303 See Other` Post/Redirect/Get redirects on
successful mutations and `400`/`404` full-page `errorBanner` renders on
failure instead of HTMX fragment swapping, because rule/funding changes
can affect every KPI card and rule status across the page.)

## Illegal states, unrepresentable

A theme worth naming explicitly, because it explains a lot of
`Domain/`'s shape: wherever possible, the types make a wrong value
impossible to *construct*, rather than validating it after the fact.

- A split transaction's lines are a `NonEmpty TransactionLine` — "a
  split with zero lines" doesn't typecheck, so there's nothing to
  validate.
- A transfer's total is never stored at all — it's *derived* as the
  sum of its lines (`transactionAmount`), so a split can never drift
  from its total because there's no separate total to drift from.
- IDs are `newtype`s around `Int64` (`AccountId`, `CategoryId`, …) so
  you can't accidentally pass a `CategoryId` where an `AccountId` is
  expected — that's a compile error, not a 3 a.m. production bug.
- `Account`/`CategoryGroup`/`Category`/`YearMonth`/`Transaction`/`RecurringRule`
  hide **both** their raw constructors and their `_`-prefixed internal
  record fields under module-local `DuplicateRecordFields` +
  `NoFieldSelectors`. The only way to build one from outside `Domain/`
  is through a smart constructor (`mkAccount`, `mkYearMonth`,
  `mkPositiveCents`, `mkDayOfMonth`, `mkMonthOfYear`, `mkIban`,
  `mkNonEmptyName`, `mkRecurringSchedule`, `mkRecurringRule`,
  `mkInflowTransaction`, `mkSpendingTransaction`,
  `mkTransferPair`) that validates as it goes (`mkYearMonth` bounds
  months to `1..12` and years to `1900..2200` via `InvalidMonth` /
  `InvalidYear`, and `dayToYearMonth` clamps untrusted `Day`s to
  `[1900, 2200]`; `Domain.Validation.nonEmptyName` trims whitespace,
  caps names at `80` characters, and rejects control characters;
  `RecurringSchedule` seals monthly vs. quarterly/annual `MonthOfYear`
  anchors alongside `PositiveCents`, `DayOfMonth`, `Iban`, and
  `RecurringRuleDraft`; `mkTransferPair` enforces strictly positive
  amounts via `TransferAmountMustBePositive`), or — for the `Db` layer
  reading already-valid data back out of storage — a clearly-named
  `unsafeReconstruct*` function that skips validation on purpose and
  says so in its name. External callers read fields via read-only
  `GHC.Records.HasField` instances (`OverloadedRecordDot`, e.g.
  `acc.name`, `rule.amount`, `tx.id`, computed `tx.amount`), so record-update
  syntax (`x { ... }`) is a compile-time error outside the defining
  module. Pure non-invariant DTOs (`Assignment`, `CategoryMonth`,
  `MonthlyBudget`, `NetWorthPoint`, `CategorySpending`, `GroupSpending`,
  `CashFlowMonth`, `ImportedRow`, `ParsedStatement`, `RecurringRuleView`,
  `RecurringMonthSummary`) likewise use module-local
  `DuplicateRecordFields` + `NoFieldSelectors` with clean unprefixed
  fields (`pt.netWorth`, `cm.assigned`, `row.bookingDate`).

Where a rule genuinely can't be enforced by the type alone (e.g. "the
two legs of a transfer must be on different accounts"), it's a
`DomainError` — a plain value in a closed `Either`, in
`src/Domain/Error.hs` — never an exception, never a silent default.

## The Money Engine

This is the part that makes Bucktracker a budgeting app and not just a
transaction log. All of it lives in `src/Domain/Budget.hs`, and all of
it is pure — no database, no dates-are-actually-"today" assumptions,
just functions from numbers to numbers. Every example below uses real
euro amounts so the formulas are concrete, not abstract.

### Ready to Assign

Money doesn't belong to a category until you put it there. When income
arrives, it's an `Inflow` transaction — not categorized, not yet
"spent on" anything — and it flows straight into **Ready to Assign**
(RTA): the pool of unassigned money.

> Say your salary of **€2,000** lands in Checking in November, and
> you haven't assigned anything yet: **Ready to Assign = €2,000.**
> You then assign €200 to Groceries and €50 to Dining Out. Those two
> amounts leave the pool: **Ready to Assign = €2,000 − €200 − €50 =
> €1,750.**

That's exactly `Domain.Budget.readyToAssign`:

```
readyToAssign rtaCarriedIn accounts month assignments txs =
  rtaCarriedIn <> accountInflows accounts month txs <> negateCents (assignedTotal month assignments)
```

`rtaCarriedIn` is what's left over from *previous* months — see
rollover below.

### CategoryMonth and the rollover

Every category, every month, has one `CategoryMonth`: how much was
**assigned**, how much **activity** it saw (signed — a €40 grocery
run is `-€40`), and how much was **carried in** from the month before.
Its `available` balance is just the three added together:

```
available cm = carriedIn <> assigned <> activity
```

> **Groceries, November:** assigned €200, spent €150 (activity
> `-€150`), nothing carried in yet (first month). Available =
> €0 + €200 − €150 = **€50 left over.**

At the turn of the month, `rolloverCategoryMonth` decides what happens
to that €50 — and this is the one rule every envelope-budgeting app
lives or dies by:

- **If available ≥ 0** (you didn't overspend): the whole amount
  **carries forward unchanged** into next month's `carriedIn`, and
  Ready to Assign is untouched.
  > Groceries' €50 becomes **December's `carriedIn` for Groceries** —
  > it's still "Groceries money", not lumped back into Ready to
  > Assign.
- **If available < 0** (you overspent): the category resets to **€0**
  — it can't carry a debt forward — and the *entire shortfall* is
  deducted from Ready to Assign instead.
  > **Dining Out, November:** assigned €50, spent €80 (activity
  > `-€80`). Available = €0 + €50 − €80 = **−€30.** December's
  > `carriedIn` for Dining Out is **€0**, and that **−€30** comes
  > straight out of Ready to Assign — so overspending in one envelope
  > is never invisible; it's always paid for by *some* money,
  > immediately.

Either way, **no money is created or destroyed** — `rolloverCarry <>
rolloverRtaAdjustment == available` always holds, and it's
QuickCheck-tested, not just asserted in a comment.

Doing this for one month is easy; doing it correctly across *many*
consecutive months — where this month's carry depends on last month's
rollover, which depends on the month before that — is what
`Domain.Budget.rolloverMonths` does: it folds the whole chain forward,
month by month, so the Budget page's numbers are correct no matter how
long the ledger's history is, not just in the first month anyone ever
used the app.

**Moving money back out of a category.** Groceries' carried-in €50
isn't stuck there — assigning it a **negative** amount (`-€50.00`, via
`Domain.Money.parseSignedEuros`) sends that €50 back to Ready to Assign:
`available = €50 (carried in) + (-€50) (assigned) + €0 = €0`, and
`readyToAssign`'s `negateCents (assignedTotal month assignments)` term
flips the sign, adding the €50 back. The `/budget` page's "Assigned" cell is editable inline (click it,
type, Enter or Escape) via an Alpine component (`static/app.js`'s
`inlineAssign`, registered through `Alpine.data` with
`x-data="inlineAssign()"` and reading its server-rendered starting text
from `data-initial-value` — the vendored build is CSP-restricted, so
there's no inline `x-data="{ ... }"` object literal, no dynamic string
interpolation inside `x-*`, and every `x-on` handler calls a named
method with `()`, e.g. `x-on:click="startEdit()"`, never a bare
reference); without JS, it's still an ordinary `<form>` whose single
text input submits on Enter.

### Split transactions

A single receipt can touch more than one category — a supermarket run
that's both groceries and household supplies, say:

> A **€64.30** receipt, split as **€40.00 → Groceries** and **€24.30
> → Household Supplies.**

The transaction's total isn't a separate field that could drift out of
sync with its lines — it's *computed* as their sum
(`transactionAmount`). €40.00 + €24.30 is mathematically always
€64.30; there's no code path where a split's lines could add up to
something other than its total, because there's no second number to
disagree with them.

On the Transactions page, the spending form is a genuine arbitrary-
length (1..N) split editor, not a fixed number of slots: every split
line's category/amount inputs share the same `name` attributes
(`lineCategoryId`/`lineAmount`) regardless of how many lines exist, and
`Api.Transactions.NewSpendingForm`'s hand-written `FromForm` instance
collects all of them via `Web.FormUrlEncoded.lookupAll` rather than
`Generic`-deriving fixed field names. The Alpine `splitEditor` component (`static/app.js`) adds/removes rows
by cloning/removing a plain `.split-line` DOM node — stripping any
`option[data-archived-extra]` and prefilled `value` attribute from cloned
rows so a newly added split line never inherits an archived category —
and shows a live, client-side-only "Unallocated: €X" preview as you type
(a receipt total minus the lines' sum, in integer cents); Haskell never
trusts that figure and still derives `transactionAmount` strictly from
whatever lines actually arrive (invariant 3).

A line's amount is *signed*: typing a negative amount
(`Domain.Money.parseNonZeroSignedEuros`) records a refund/credit against
that category rather than an expense — the existing `negateCents`
convention (a typed `40.00` is stored as `-€40`) already turns a typed
`-15.00` into a stored `+€15` for free, so refunds needed no change to
that convention, only to the parser accepting a sign at all. An
inflow's amount is signed the same way (a negative inflow is an
opening-balance correction); a transfer's amount stays strictly
positive, since the direction is already chosen by which account is
"from" and which is "to".

### Zero-sum transfers

Moving your own money between your own accounts — Checking to Savings,
say — isn't income and it isn't an expense, so it must never touch a
category or Ready to Assign. A transfer is two `Transaction` rows
sharing one `TransferId`:

> Moving **€300** from Checking to Savings: Checking gets a leg of
> **−€300**, Savings gets a leg of **+€300.**

`mkTransferPair` builds the second leg as the literal `negateCents` of
the first — there's no way to construct a transfer whose two legs
don't sum to zero, because the second leg's value *is* "the first
leg's value, negated", not an independently-chosen number.

### Reconciliation

Reconciling against a bank statement is nothing more exciting than a
comparison: `clearedBalance` sums every transaction on an account that
the bank has already shown you (status `Cleared` or `Reconciled`) —
deliberately ignoring anything still `Uncleared` (money that's left
your side but the bank hasn't posted yet, like a pending card charge).

> Your bank statement says Checking has **€1,245.67**. If
> `clearedBalance` for Checking also comes out to **€1,245.67**, the
> account reconciles. If it doesn't, something's missing, duplicated,
> or on the wrong account — and now you know to go look, instead of
> silently trusting a number that was already wrong.

There's deliberately no separate "Reconciliation" type or table —
reconciling is just `clearedBalance aid txs == bankStatementBalance`,
decided by whoever's looking at the two numbers. In the UI this is two
small, separate steps: the Transactions page has a "Clear"/"Unclear"
button per row (`Domain.Types.toggleCleared`) so you can mark what the
bank has actually shown you so far; the Accounts page then has a
one-field "Reconcile" form per account that compares `clearedBalance`
to whatever you type in. The statement-balance field is signed
(`Domain.Money.parseSignedEuros`, zero included) so an overdrawn checking
account or a negative-balance liability can reconcile too; an Alpine
`reconcileCalc` component (`static/app.js`) reads the account's current
`clearedBalance` off a `data-cleared-cents` attribute the server
renders and shows a live "Cleared − Statement = Difference" preview as
you type, before you even click "Reconcile" — again purely a preview,
never the actual comparison. On submission, `Db.Transaction.reconcileAccountIfMatches` runs inside a
single SQLite transaction: it loads the account's transactions, compares
`clearedBalance` against `statementBalance`, and on a match locks every
`Cleared` transaction on that account in as `Reconciled`; on a mismatch,
nothing is written at all and `Left actualClearedBalance` comes back so
you can go find the missing, duplicate, or still-uncleared transaction
yourself.

### Entry drawers and keyboard shortcuts

The three entry forms on the Transactions page (Expense, Inflow,
Transfer) live in a horizontal `.entry-toolbar` as mutually exclusive
`<details class="entry-drawer" name="entry-drawer">` disclosures with
button-styled `<summary role="button">` triggers rather than `<dialog>`
modals — native, no JS required for open/close, and no focus-trap
behavior to get wrong. A document-level `keydown` listener in
`static/app.js` (not an Alpine component — it has no per-element state,
just global key handling) opens the matching drawer on `n` (Expense), `i`
(Inflow), or `t` (Transfer), closes any other open `.entry-drawer`, and
focuses its first non-hidden field (`input:not([type="hidden"]),
select`), ignoring the shortcut entirely while focus is already in an
input/textarea/select or a modifier key is held; `Escape` closes
whichever drawer is open, everywhere on the page.

### Editing and deleting a transaction

A transaction's row on `/transactions` (`<tr class="tx-row">`) carries a
compact trailing actions cell (`Clear`/`Unclear`, an `<details
class="edit-toggle"><summary>Edit</summary></details>` toggle, and a
`Delete` button with `hx-confirm`), paired with an immediately-following
`<tr class="tx-edit-row"><td colspan="7">` holding the pre-filled edit
form (revealed purely via CSS `tr.tx-row:has(details.edit-toggle[open]) +
tr.tx-edit-row` so opening an edit form never squishes table columns or
depends on JS); neither `Edit` nor `Delete` renders once the transaction
is locked (`isLockedTransaction`: either the row itself is `Reconciled`,
or it is a `TransferLeg` whose sibling leg on the counterpart account is
already `Reconciled`).
`Db.Transaction.deleteTransaction` and the `update*` family
(`updateInflow`/`updateSpending`/`updateTransfer`, in
`src/Db/Transaction/Edit.hs`) all go through a shared `withReplaceable`
inside `Db.Tx.withImmediateTransactionE`: look up the transaction (plus
`transferSiblingsOf` when it's a transfer), reject with
`CannotModifyReconciledTransaction` if the row or any sibling transfer
leg is `Reconciled`, verify the row's existing categorization matches the
requested edit route (`TransactionKindMismatch` blocks cross-kind
overwrites) and that no newly chosen account/category is missing or
archived (while permitting edits that stay on an already-archived entity),
delete its old row(s) (both legs plus the shared `transfers` row, for a
transfer), and — for an edit — insert the new ones through the exact
same raw `insert*Rows` helpers a fresh create uses (rolling back
deletions automatically if `precheck` or `replaceWith` returns `Left`).
`updateInflow` and `updateSpending` preserve `txImportHash` whenever the
transaction stays on the same account (`preservedImportHash`, dropping
it if moved to another account), and `updateTransfer` preserves each
leg's independent `Uncleared`/`Cleared` status per account rather than
clobbering one leg with the other's status. The edited transaction gets
a *new* `TransactionId` — nothing in Bucktracker outside of one page
render depends on an id staying stable across an edit (and SQLite's own
rowid allocator can reuse a deleted row's id anyway, so "the old id is
gone" isn't even a safe assumption to test for).

### Month navigation, local dates, and the account filter

Both `/budget` and `/transactions` show whichever month `?month=YYYY-MM`
names, defaulting to today's *local* calendar month — `Api.Monad
.localToday` (via `Data.Time.LocalTime.getZonedTime`), not
`getCurrentTime`/`utctDay`, since a UTC "today" can roll over several
hours early or late for anyone not in UTC themselves (Architect review
S-4). `Api.Monad.resolveViewedMonth` is the one shared parser: an
absent or unparseable `?month=` just falls back, exactly as if it had
been omitted, through `Domain.Types.parseYearMonth`/`yearMonthToText`
(the canonical `"YYYY-MM"` text form). Both pages' Prev/Next links are
a plain `<ul>`, not a `<nav>` — the latter is already what `Api.Html
.page` uses for the site-wide header, and the fragment-vs-full-page
tests tell them apart by that element's absence.

Budget's inline-assign form carries the viewed month in a hidden
`assignMonth` field, so assigning while browsing a past or future month
assigns into *that* month, not silently back into the current one.
Transactions' six forms (three create, three edit) don't thread hidden
month/filter fields; instead, HTMX requests automatically send
`HX-Current-URL`, which `Api.Transactions.viewedContextFromCurrentUrl`
parses so every HTMX create, edit, delete, or clear action re-renders the
exact `?month=` and `?account=` view the user was looking at (falling
back cleanly to `localToday` + unfiltered register on non-JS form
submissions where `HX-Current-URL` is absent).

`/transactions?account=<id>` filters the register to one account (the
Accounts page links each account's name there); the filter rides along
on the Prev/Next links (`&account=<id>`) so navigating months while
filtered doesn't silently drop it. The register also gained the
missing **Account** column — every row now shows which account it
belongs to, filtered or not.

### Archiving, unarchiving, and entity guards

Accounts, category groups, and categories are never hard-deleted —
historical transactions and past monthly rollovers still reference
them, so "deleting" is soft-delete via a nullable `archived_at`
timestamp (`DECISIONS.md` §7, §11).

Archiving is **two-way** and **guarded** on both the UI and server
sides:

- **Confirmation & undo:** Every active account, category group, and
  category renders an `Archive` button gated by `hx-confirm` so a stray
  click doesn't immediately hide an entity; once archived, the same
  column switches to an `Unarchive` button (`Db.Account.unarchiveAccount`,
  `Db.Category.unarchiveCategoryGroup`, `Db.Category.unarchiveCategory`).
  Both `archive*` (`WHERE id = ? AND archived_at IS NULL`) and
  `unarchive*` (`WHERE id = ? AND archived_at IS NOT NULL`) are
  idempotent.
- **Preconditions before archiving:**
  - An **account** cannot be archived while `Domain.Budget.accountBalance`
    is non-zero **or** while any transaction on it is not yet
    `Reconciled` (`Api.Accounts.archiveAccountHandler` -> atomic
    `Db.Account.archiveAccountIfClean`). Hiding an account that still
    holds money or unreconciled rows would either leave funds invisible in
    entry pickers or permanently hide the `Reconcile` form
    (`reconcileCell`) before those rows were reconciled.
  - A **category** cannot be archived while its folded
    `Domain.Budget.available` balance is non-zero in the current month
    **or any future month** (`CategoryHasNonZeroBalance`) **or** while
    any active `RecurringRule` targets it (`CategoryHasActiveRecurringRules`),
    both checked atomically inside `Db.Budget.archiveCategoryIfClean`
    (`withImmediateTransactionE`, called by
    `Api.Categories.archiveCategoryHandler` using `monthsThrough` +
    `rolloverMonths` across all months `>= today` plus
    `Db.Category.hasActiveRecurringRules`), preventing stranded future
    assignments or orphaned recurring obligations. On `/budget`,
    archived categories with zero `Carried In`, `Assigned`, `Activity`,
    and `Available` are hidden from the table while remaining inside
    `rolloverMonths` so Invariant 1 holds across the entire ledger history.
  - A **category group** cannot be archived while any child category in
    it is still active (`Api.Categories.archiveCategoryGroupHandler` ->
    atomic `Db.Category.archiveCategoryGroupIfEmpty`).
- **Server-side guards against writing to archived entities:**
  - Creating a category inside an archived group is rejected atomically by
    `Db.Category.insertCategory` (`Left ArchivedCategoryGroup`) inside
    `withImmediateTransactionE`.
  - Assigning money to an archived category is rejected atomically by
    `Db.Assignment.setAssignmentIfActive` (called by
    `Api.Budget.assignHandler`).
  - Creating a new inflow, spending transaction, or transfer against an
    archived account (or an archived category on any split line) is
    rejected both at form validation in `Api.Transactions` and
    atomically inside `Db.Transaction.Write` (`requireActiveAccount`,
    `requireActiveCategory`). The spending create form also filters its
    account picker to **active on-budget accounts only**
    (`accountChoices True Nothing`), never offering `Tracking` accounts
    that would fail `CategorizedTransactionRequiresOnBudgetAccount`.
  - **Edit-form exception (`accountChoices` / `categoryChoices` &
    `movesOntoArchived*`):** Editing an *existing* historical
    transaction on a since-archived account or category appends that one
    entity (labelled `"(archived)"`) back into the edit form's `<select>`
    so opening and saving an edit never silently reassigns the
    transaction to a different active option — while `movesOntoArchivedAccount`,
    `movesOntoArchivedCategory`, and `movesOntoArchivedTransferAccount`
    still reject moving a transaction onto a *different*, newly chosen
    archived account or category.
- **First-run onboarding:** When no accounts or category groups/categories
  exist yet, `/accounts` and `/categories` render plain-English
  `onboardingBanner` prompts explaining what to create first instead of
  bare empty tables.

### Bank statement import (`/import`)

The ABN AMRO bank-statement importer (`Track C`) is structured around pure parsing, window-invariant SHA-256 deduplication, and stateless two-step preview → commit:

- **Pure parsers & `ImportHash` (`src/Domain/Import.hs`, `src/Domain/Import/Camt053.hs`, `src/Domain/Import/AbnTab.hs`, `src/Domain/Import/Csv.hs`):** `parseCamt053` (namespace-agnostic `xml-conduit`, `OPBD`/`PRCD`/`CLBD` balances, `BOOK` entries, single & batch `TxDtls`, direction-sensitive `RltdPties`, `<Amt Ccy="EUR">` validation on every entry/balance, `<DtTm>` fallback, `AddtlNtryInf` POS extraction), `parseAbnTab` (UTF-8 with total CP1252 fallback, 8-column validation, `startBal <> amt == endBal` integrity check, `/TRTP/`, `BEA`/`GEA`, and legacy descriptions), and `parseCsv` (`parseCsvRows` RFC 4180 tokenizer, `,`/`;` delimiter sniffing, `PresetGenericEuBank` preserving signed single-column amounts per `TG4-01` plus `Af/Bij` and `Credit/Debit`, and `PresetYnabRegister` using `rowFieldFromEnd` for ragged short rows) compute deterministic `camt053:v1:`, `camt053-fallback:v1:`, `abntab:v1:`, `csv:v1:`, and `ynab:v1:` hashes via `cryptohash-sha256` without `IO` or `Db`.
- **Account IBAN linking (`migrations/0003_account_iban.sql`, `Domain.Account.normalizeIban`, `Db.Account.setAccountIban`, `Api.Accounts`):** Optional normalized `accounts.iban` blocks mismatched statement uploads on `/import/preview` (`ibanConflict`, skipped for `FormatYnab` and IBAN-less `FormatCsv` per `TG4-02`) and pre-selects active, same-budget-status internal `Transfer -> <Account>` matches (`matchingAccount`).
- **Duplicate classification & atomic batch commit (`src/Domain/Import.hs`, `src/Db/Import.hs`, `src/Api/Import/Form.hs`, `src/Api/Import.hs`):** `GET /import` → `POST /import/preview` (pure `Domain.Import.classifyImportedRows`: `ExactDuplicate` by `import_hash`, `PossibleDuplicate` by signed amount within `±2` days) → `POST /import/commit` ($O(N \log N)$ first-key-wins `Api.Import.Form.resolveCommitBatch` using `Map.fromListWith (\_new old -> old)` + `IdMap` rejects invalid checked rows with `400` before touching SQLite, and `Db.Import.commitImportBatch` runs inside `withImmediateTransactionE` via `insertInflowInTx` / `insertSpendingInTx` / `insertTransferWithHashesInTx`, idempotently skipping already-hashed rows, hashing only `targetAccount`'s own leg on transfers, scoping `attachImportHash` to `WHERE id = ? AND account_id = ? AND kind = 'transfer' AND import_hash IS NULL`, and rolling back the entire batch on any `DomainError`).
- **Multipart CSRF, `Vault` cache & CSP-safe preview (`src/Api/Middleware.hs`, `src/Api/Import.hs`, `static/app.js`):** `Api.Middleware.checkFinalCsrf` validates `_csrf` inside `multipart/form-data` bodies using `replayBody` wrapped in `tryAny` (`403` on malformed multipart) and caches `(params, files)` on the WAI `Request` `vault` (`appMultipartVaultKey`), with `maxBodyBytesForPath` allowing `10 MiB` on `/import/preview` and `2 MiB` on `/import/commit`. `Api.Import` reads from `vault` first (or falls back to `tryAny (parseRequestBodyEx ...)` under `X-CSRF-Token`, returning `400` on parse failures), and `handleCommit` explicitly rejects any file part with `400` even on cached middleware parses. In `static/app.js`, `importPreview` (`applyToSamePayee`) fills matching-payee category `<select>`s without CSS selector interpolation.
- **Payee auto-categorization rules (`migrations/0008_payee_rules.sql`, `src/Domain/Import/Rules.hs`, `src/Db/PayeeRule.hs`):** Seals `PayeeRule` / `PayeeRuleAction` behind `mkPayeeRule` + read-only `HasField` instances; `findMatchingRule` deterministically skips archived rules and inactive targets ordered by `(priority ASC, specificity DESC, id ASC)`. `POST /import/preview` (`Db.Import.preparePreview`) applies matched active rules as default pre-selections in `Api.View.Import.previewTable` (`rowSelection` / `ruleSelection`) without overriding `AUDIT-14` IBAN internal transfers or violating `AUDIT-13`'s single-`selected` invariant; `POST /import/commit` (`criSaveRule`) runs `Db.PayeeRule.upsertPayeeRuleForPayeeTx` inside `commitOneRowAction` *after* target validation/write succeeds (`TG2-01`); `GET /import` and `/import/rules/:id/{archive,unarchive,delete}` run in one `withConn` checkout via `Db.Import.loadImportPageSnapshot` / `renderImportPageConn` (`TG2-02`) with `unarchivePayeeRule` guarding active targets inside `withImmediateTransactionE`.

### Historical reporting and zero-JS SVG charts (/reports)

- **Pure integer reporting engine (`src/Domain/Report.hs`):** `buildAccountSnapshots` (`sweepBalances` over per-account ascending deltas, supporting non-consecutive gap months), `buildNetWorthSeries` (including archived accounts per the Historical Truth Rule, partitioning `totalAssets` and `totalDebts`), `buildSpendingBreakdown` (on-budget `Categorized` lines with refund netting before group flooring), and `buildCashFlowSeries` (`OpeningBalancePolicy`: `IncludeOpeningBalances | ExcludeOpeningBalances` toggle filtering `"Opening Balance"` payees) all run strictly in `Cents` and integer `BasisPoints` (`allocateBasisPoints` largest-remainder allocation and `clampToInt64`-bounded `ratioBasisPoints`) with zero `Double`/`Float`.
- **Zero-JS inline SVG & handler (`src/Api/Svg.hs`, `src/Api/Reports.hs`, `src/Api/Money.hs`, `static/app.css`):** `Api.Svg` renders integer-scaled `<svg>` charts via `Lucid.Base` without inline `style="..."` attributes or extra Cabal dependencies, styled exclusively via semantic CSS classes in `static/app.css`. `GET /reports` loads `accounts`, `groups`, `categories`, and `transactions` inside a single `withConn` + `Db.Budget.loadReportsSnapshot` (`withReadSnapshot`) and renders KPI cards, the net-worth chart + account snapshot table, monthly spending breakdown, and cash-flow table.

### Recurring obligations & sinking funds (/recurring)

- **Orthogonal schedule & clean-ledger design (`migrations/0004_recurring_rules.sql`, `DECISIONS.md` §10/§13):** `recurring_rules` stores `name`, `payee_match`, `target_category_id` (`ON DELETE RESTRICT`), `amount` (`> 0`), `cadence` (`'monthly' | 'quarterly' | 'annual'`), `expected_day` (`1..31`), cadence-coupled `anchor_month`, `is_fixed_obligation`, and nullable `archived_at`. Rules never generate phantom/synthetic `transactions` rows.
- **Pure sinking-fund & funding engine (`src/Domain/Recurring.hs`):** `mkRecurringRule` / `validateRecurringInputs` / `mkRecurringSchedule` guard construction (`RecurringRule` sealed behind read-only `HasField` instances with `PositiveCents`, `DayOfMonth`, and algebraic `RecurringSchedule`, plus `RecurringRuleDraft` input records); `clampDayInMonth` clamps expected days `1..31` to calendar month length; `monthlyAccrualForMonth` slices quarterly (`3`) and annual (`12`) amounts with `Domain.Types.splitEvenly` so every consecutive `n`-month billing cycle sums to exact `rule.amount`; `baselineMonthlyAmount` (`fixedObligationMonthlyBaseline` / `discretionaryMonthlyBaseline`) performs pooled `Integer` ceiling division `ceil((12*M + 4*Q + A) / 12)`; `evaluateRecurringMonth` excludes archived-target rules and derives `StatusPaid` (case-insensitive non-blank `rule.payeeMatch` infix on a negative `Categorized` outflow line in the target category during `ym`), `StatusFunded` (category `cm.assigned >= sum(accruals)`), or `StatusDue`; and `computeFundingPlan` (`FundFixedOnly` / `FundAll`) computes an idempotent, non-reducing per-category target assignment map.
- **Atomic persistence & PRG HTTP layer (`src/Db/Recurring.hs`, `src/Db/Field.hs`, `src/Api/Recurring.hs`, `static/app.css`):** `Db.Recurring` provides CRUD via `RawRecurringRuleRow` / `assembleRecurringRule` (single-row `isActiveCategory` inside `withImmediateTransaction`), idempotent `archiveRecurringRule`, guarded `unarchiveRecurringRule` inside `withImmediateTransactionE` (`Left ArchivedTargetCategory` if target category is archived/missing), and atomic `applyFundingPlan` calling only `Db.Assignment.setAssignment`. `GET /recurring` runs via `Db.Recurring.loadRecurringSnapshot`; mutations use `csrfForm_` + `303 See Other` PRG redirects (or `400`/`404` `errorBanner` full-page responses) and pure-CSS status badges (`.badge-status`, `.badge-paid`, `.badge-funded`, `.badge-due`).

### Future projections & saved scenarios (/forecast)

- **Pure simulation engine (`src/Domain/Projection.hs`):** Runs read-only what-if simulations (`MonthlyRunway` 3–24m and `MultiYearNetWorth` 5–20y) over the historical ledger without ever mutating `transactions` or altering `Domain.Budget`/`Domain.Transaction`. Seals `ForecastEvent` and `AccountGrowthRate` behind smart constructors + read-only `HasField` instances; applies `today` + `Domain.Recurring.isPaidInMonth` current-month cut-offs (`TF1-01`), day-level `[startDate, endDate]` bounds (`TF1-04`), clamped day-31 schedules, `BasisPoints` monthly compounding (`applyMonthlyGrowth`), `emergencyRunwayTenths`, and `compareScenarios`.
- **Scenario storage (`migrations/0007_forecast_scenarios.sql`, `src/Db/Forecast.hs`):** Persists named scenarios, planned events (`idx_forecast_events_scenario_id`), per-account growth rates, and recurring rule overrides, with idempotent `ensureBaselineScenario`, atomic `cloneScenario`, foreign-key-checked `Either DomainError` writes (`UnknownScenarioId`, `UnknownRecurringRuleId`), scenario-scoped `deleteForecastEvent`, and single-transaction `ForecastSnapshot` (`loadForecastSnapshot` including `Db.Assignment.listAllAssignmentsTx`).
- **Thin HTTP/HTMX UI & continuation SVG (`src/Api/Forecast.hs`, `src/Api/View/Forecast.hs`, `src/Api/Svg.hs`, `frontend/css/forecast.css`):** Exposes `NamedRoutes ForecastRoutes` mounted at `/forecast`; loads `loadForecastSnapshot` first (cold-start Baseline seed only, `TF2-01`), suppresses self-comparison (`?compare=` == viewed scenario, `TF2-02`), renders validation errors in place via `422` (`Api.Monad.htmlStatus`) + `errorBanner` inside `#forecast-content` (`morph:outerHTML`, swapped via HTMX `responseHandling`, `AUDIT-45`), renders sibling `overdraftBanner` outside `.kpi-grid`, and anchors `continuationChart`'s `.chart-line-projected`/`.chart-line-compare` lines on the last actual net-worth vertex (`TF2-02`) with `parsePercentToBasisPoints` (`Domain.Money`).

### Ledger export, portable archive & GDPR erasure (`/export` & CLI)

- **Formula-safe CSV, versioned JSON & `.db` snapshot downloads (`src/Domain/Export.hs`, `src/Db/Export.hs`, `src/Api/Export.hs`, `src/Api/View/Export.hs`):** `GET /export` (linked from Tools nav + `⌘K` palette) exposes `GET /export/ledger.{csv,json}`, `GET /export/transactions.csv`, `GET /export/budget.csv` (`buildBudgetCsvRows` folding via `Domain.Budget.rolloverMonthsWith` + `effectivePolicy`), `GET /export/archive.json` (`ArchiveEnvelope`), and `GET /export/snapshot.db` (`application/vnd.sqlite3`, staged via `Db.Backup.backupTo` into `withSystemTempDirectory` and read strictly with `BS.readFile` per `T72-01`). `sanitizeCsvCell` prefixes a leading `'` before RFC 4180 quoting on any text cell starting with `=`, `+`, `-`, `@`, `\t`, or `\r` (excluding numeric euro amounts) to neutralize spreadsheet formula injection.
- **Lossless `BucktrackerArchiveV1` JSON archive, web restore & forensic GDPR erasure (`src/Domain/Archive.hs`, `src/Db/{Archive,Maintenance}.hs`, `src/Api/{Export,Multipart,Settings,Middleware,Monad}.hs`, `src/Cli.hs`, `app/Main.hs`):** `Domain.Archive` defines `ArchiveEnvelope` (`payloadSha256` SHA-256 over canonical JSON) and `LedgerArchiveV1` decoded exclusively through real smart constructors (`nonEmptyName`, `mkIban`, `validatePayee`, non-zero `TransferLeg`), plus pure `validateAndVerifyArchive` (unique positive IDs, FKs, mutual transfer counterparts, credit-card coupling, SQLite uniqueness pre-checks, and exact generalized conservation law via `Domain.Budget.rolloverMonthsWithDeltas`, `T71-02`/`T71-03`). `Db.Archive` provides single-`withReadTx` `exportLedgerArchive` (preserving `forecast_scenarios.archived_at`, sorted by `.id`) and atomic `restoreLedgerArchive` (`IntoEmpty` / `ReplaceWithBackup`); `Db.Maintenance.eraseAllLedgerData` brackets `PRAGMA secure_delete = ON` with `finally (PRAGMA secure_delete = OFF)`, deletes `accounts` before `categories`/`category_groups` (`T71-01`), then executes `VACUUM` + `PRAGMA wal_checkpoint(TRUNCATE)` (throwing `WalCheckpointBusy` if `busy /= 0`). Exposed via CLI (`--export-archive`, `--import-archive`, `--erase-ledger --confirm-erase`) and CSRF-protected web Danger Zones (`POST /export/restore-json` with `Servant.API.Vault` + `Api.Multipart.lookupMultipart`, `10 MiB` cap, and exact `"RESTORE"` phrase; `POST /settings/erase-ledger` with exact `"ERASE"` phrase; both returning real `400` on invalid input without touching SQLite).

## Where do I change X?

| I want to... | Touch these files |
|---|---|
| Change `/reports` math, SVG charts, KPI cards, or spending breakdown | `src/Domain/Report.hs` (`BasisPoints`, `buildAccountSnapshots`, `buildNetWorthSeries`, `buildSpendingBreakdown`, `OpeningBalancePolicy`, `buildCashFlowSeries`); `src/Api/Svg.hs` (pure-`Integer` SVG combinators); `src/Api/Reports.hs` (`GET /reports` handler via `Db.Budget.loadReportsPageSnapshot`) & `src/Api/View/Reports.hs` (Lucid views, `.reports-toolbar` with `role="button"`/`aria-pressed` opening-balance toggle, using `Api.View.Common.kpiCard`); `src/Api/Html.hs` (`ariaPressed_`); `frontend/css/{layout,charts}.css`; `test/{Domain/ReportSpec,Api/ReportsSpec}.hs` |
| Parse a new bank statement format, change `ImportHash` / `PayeeRule` matching rules, or edit `/import` preview/commit | `src/Domain/Import.hs`, `src/Domain/Import/{Camt053,AbnTab,Csv}.hs` (pure parsers & hashes), and `src/Domain/Import/Rules.hs` (`PayeeRule`, `findMatchingRule`); `migrations/0008_payee_rules.sql`; `src/Db/PayeeRule.hs` (CRUD, `unarchivePayeeRule`, `upsertPayeeRuleForPayeeTx`) & `src/Db/Import.hs` (`loadImportContext`, `loadImportPageSnapshot`, `preparePreview`, `classifyDuplicates`, `commitImportBatch` + `criSaveRule`); `src/Api/Import.hs` (`parseMultipartCached`, `parseStatement` `?csvFormat=`, upload/preview/commit/rules handlers via `renderImportPageConn`, `resolveCommitRow`, `ibanConflict`) & `src/Api/View/Import.hs` (Lucid views, `matchingAccount`, `rowSelection`, `payeeRulesSection`); `src/Api/Middleware.hs` (multipart CSRF, `Vault` cache, body caps); `static/app.js` (`importPreview`); `test/{Domain/ImportSpec,Domain/PayeeRuleSpec,Db/ImportSpec,Db/PayeeRuleSpec,Api/ImportSpec}.hs` |
| Change `/export` downloads, formula-injection sanitization, or web restore / GDPR erase | `src/Domain/Export.hs` (`sanitizeCsvCell`, `csvField`, `renderCsvDocument`, `transactionsToLedgerRows`, `buildBudgetCsvRows`, `buildLedgerExport`, `exportVersion`); `src/Domain/Archive.hs` (re-export facade over `src/Domain/Archive/{Types,Codec,Verify}.hs`, using `Domain.Validation.Validation`); `src/Domain/Budget.hs` (`rolloverMonthsWithDeltas`); `src/Db/Export.hs` (`ExportSnapshot`, `loadExportSnapshot`); `src/Db/Archive.hs` (`exportLedgerArchive`, `restoreLedgerArchive`); `src/Db/Backup.hs` (`backupTo`); `src/Db/Maintenance.hs` (`eraseAllLedgerData`, `WalCheckpointBusy`); `src/Api/Export.hs` (`CsvUtf8`, `JsonUtf8`, `Sqlite3`, `/export/{ledger,transactions,budget,archive,snapshot,restore-json}`) & `src/Api/Multipart.hs` (`lookupMultipart`) & `src/Api/View/Export.hs`; `src/Api/Settings.hs` (`POST /settings/erase-ledger`) & `src/Api/View/Settings.hs`; `src/Api/Middleware.hs` (`maxBodyBytesForPath`, `uploadParseOptions`); `src/Cli.hs` & `app/Main.hs` (`--export-archive`, `--import-archive`, `--erase-ledger --confirm-erase`); `test/{Domain/ExportSpec,Domain/ArchiveSpec,Db/ArchiveSpec,Api/ExportSpec,Api/SettingsSpec,Api/SecuritySpec,CliSpec}.hs` |
| Add a field to `Account` (or `Category`/`CategoryGroup`) | New numbered file in `migrations/` (the column); `src/Domain/Account.hs` / `src/Domain/Category.hs` (the `_acc*`/`_cg*`/`_cat*` field, read-only `HasField` instance, `mk*`, and named `*Fields` record for `unsafeReconstruct*` — e.g. `AccountFields`, `CategoryFields`, `CategoryGroupFields`); `src/Db/Field.hs` if it's a new scalar type; `src/Db/{Account,Category}.hs` (the `FromRow` instance, `SELECT`/`INSERT`, and `*WithId` `WriteTx` helper reused by `Db.Archive`); `src/Domain/Archive/{Codec,Verify}.hs`; `src/Api/Accounts.hs` (form decoding/handler) & `src/Api/View/Accounts.hs` (the HTML form field and table column) |
| Change what happens at month rollover (e.g. partial carry, a cap, Red Arrow Right) | `migrations/0010_category_rollover_policies.sql`; `src/Domain/Settings.hs` (`CategoryRolloverPolicy`, `OverspendPolicy`, `SurplusPolicy`/`mkSurplusPolicy`); `src/Domain/Category.hs` (`overspendOverride`, `surplusOverride`); `src/Domain/Budget.hs` (`effectivePolicy`, `rolloverCategoryMonthWith`, `rolloverMonthsWith`, `rolloverMonths`, `carriedDebtTotal`); `src/Db/Category.hs` (`setCategoryRolloverPolicy`) & `src/Db/Budget.hs` (`loadBudgetHistoryTx`, `archiveCategoryIfClean`); `src/Api/Budget.hs` (`POST /budget/categories/:id/policy`, `parseOverspendOverride`, `parseSurplusOverride`) & `src/Api/View/Budget.hs` (`categoryPolicyToggle`, `carriedDebtBanner`); `test/{Domain/BudgetSpec,Db/CategorySpec,Api/BudgetSpec}.hs` (`ALG-1` QuickCheck laws); `DECISIONS.md` §3/§5 |
| Change credit-card payment envelopes, auto-reservation math, or Dutch *Spaarpotjes* parity | `migrations/0001_initial.sql` (`credit_card` account type & `payment_category_id` FK) & `migrations/0003_category_group_role.sql` (`category_groups.is_savings_group` case-insensitive backfill); `src/Domain/Types.hs` (`AccountType = CreditCard`), `src/Domain/Account.hs` (`AccountKind = CreditCardAccount CategoryId`, `mkAccountKind`, computed `accountType`/`paymentCategoryId` `HasField` views), & `src/Domain/Category.hs` (`GroupRole = StandardGroup | SavingsGoalsGroup`, `inferGroupRoleFromName`); `src/Db/Account.hs` (`RawAccountRow`/`assembleAccount`, `insertAccount` atomic `"Credit Card Payments"` group + payment category provisioning), `src/Db/Category.hs`, `src/Db/Field.hs` (`ToField`/`FromField` `GroupRole`), & `src/Domain/Archive/Codec.hs` (backward-compatible `isSavingsGroup`); `src/Domain/Budget.hs` (`creditCardPaymentCategories`, `buildCreditCardLedger`, `creditCardEnvelopeDelta`, `rolloverMonthsWith` reservation + `TransferLeg` payoff settlement `SET4-01`, `savingsGroupParity` active-entity filter `SET4-03`); `src/Api/Budget.hs` (`GroupRole == SavingsGoalsGroup`, `isArchivedGroup` filter) & `src/Api/View/{Accounts,Budget}.hs` (`savingsParityBanner`); `test/{Domain/AccountSpec,Domain/CategorySpec,Domain/ArchiveSpec,Domain/BudgetSpec,Db/AccountSpec,Db/CategorySpec,Db/FieldSpec,Db/MigrationsSpec,Api/BudgetSpec,Api/TransactionsSpec}.hs` |
| Add a brand-new page/route (e.g. a Reports page) | New thin `src/Api/<Name>.hs` (routes, `ConnM`/`ActionM` handlers via `Api.Monad` (`withConnEnv`, `runConnMutation`, `db`/`dbE`, `askCsrfToken`) and `Api.Form` (`hoistMaybe`/`hoistEither`/`ensure`/`hoistDb`) + `Db.Transaction.loadAccountsStripSnapshot` + a single `Db.*` snapshot loader — zero SQLite imports in `Api.*`, typed `Capture` IDs) + `src/Api/View/<Name>.hs` (Lucid markup reusing `src/Api/View/Common.hs` (`pageWithStrip`/`pageOrFragmentWithStrip`) and `Api.Html.csrfForm_`); wire it into `RootApi`/`server` in `src/Api.hs`; add the nav link in `src/Api/Html.hs`'s consolidated `<nav>` (preserving exactly one `<nav>` element per page); new `test/Api/<Name>Spec.hs` |
| Change the persistent Accounts Strip, consolidated `<nav>`, or `+ Transaction` modal | `src/Api/Html.hs` (`pageShell` with `<html lang="en">`, single consolidated `<nav>` + `<details class="nav-more">` Tools menu + `#cmd-palette-btn` + `<dialog id="global-tx-dialog">`); `src/Api/View/Common.hs` (`RenderCtx { csrf, manifest, settings }`, `View = HtmlT (Reader RenderCtx) ()`, `runView`, `askCsrf`/`askManifest`/`askSettings`/`askLocale`, `RenderTarget`, `StripPlacement`, `ReturnTarget`, `accountsStripAside`, `accountsStripAsideWithBanner`, `pageWithStrip`, `pageOrFragmentWithStrip`, shared `reconcileForm`, `archiveToggleButton`); `src/Api/Accounts.hs` (`ReconcileForm.returnTo = "accounts-strip"`); `src/Api/Transactions.hs` (`GET /transactions/quick-add` -> `quickAddHandler`) & `src/Api/View/Transactions/Forms.hs` (`EntrySurface`, `AccountScope`, `quick-add-*-details` drawers); `static/app.min.{js,css}` |
| Change CSP, `Host`/`Origin` allowlists, CSRF rules, or HTTP body size limits | `src/Api/Middleware.hs` (`securityHeaders`, `hostAllowlistMiddleware`, `csrfAndBodyLimitMiddleware`, `maxBodyBytesForPath`); `src/Api/Html.hs` (`page`'s `<meta name="csrf-token">`, `csrfForm_`); `static/app.js` (`htmx:configRequest` listener); `test/Api/SecuritySpec.hs` |
| Add a new database table | New numbered file in `migrations/`; a new `src/Db/<Name>.hs` module (queries + a `FromRow` instance, following `src/Db/Assignment.hs` as the smallest example); flag for the Architect to update **this file** after commit (see `GEMINI.md`) |
| Add or update a vendored static asset (CSS/JS) | Drop the file in `static/`; it's already covered by the `static/*.css`/`static/*.js` globs in `package.yaml`'s `data-files` — no other wiring needed, it's served automatically at `/static/<filename>` |
| Add a forecast scenario, planned event, or projection rule (Track F, see `DECISIONS.md` §10 & `docs/phases/track-f-projections-spec.md`) | `migrations/0001_initial.sql` (`forecast_scenarios`/`forecast_events`); **pure** `src/Domain/Projection.hs` (no `IO`, reuses `Domain.Recurring.{RecurringRule,isPaidInMonth,clampDayInMonth}` and `Domain.Budget.rolloverMonthsWith`); `src/App/LedgerService.hs` (`simulateForecastWithSettings` applying `Domain.Budget.rolloverPolicyIn`); `src/Db/Forecast.hs` (`ForecastSnapshot`, `ensureBaselineScenario`, `cloneScenario`); `src/Api/Forecast.hs` (`ForecastRoutes`) + `src/Api/View/Forecast.hs` (`ForecastPageView`, `chartSection`, `breakdownSection`) + `src/Api/Svg.hs` (`continuationChart`) + `src/Domain/Money.hs` (`parsePercentToBasisPoints`) + `frontend/css/forecast.css`; `test/{Domain/ProjectionSpec,Db/ForecastSpec,Api/ForecastSpec,Api/MoneySpec}.hs`. Never make `Domain.Transaction`/`Domain.Budget` aware of future data — keep the ledger strictly historical |
| Change recurring obligations, sinking-fund accruals, `/recurring` status, or one-click funding | `migrations/0001_initial.sql`; `src/Domain/Recurring.hs` (`RecurringRule`, `ObligationKind`, `clampDayInMonth` taking `DayOfMonth`, `monthlyAccrualForMonth`, `fixedObligationMonthlyBaseline`, `evaluateRecurringMonth`, `computeFundingPlan`); `src/Db/Recurring.hs` (CRUD, `applyFundingPlan`) & `src/Db/Budget.hs` (`loadBudgetHistory`); `src/Db/Field.hs` (`RecurringRuleId`, `RecurringCadence`); `src/Api/Recurring.hs` (`/recurring` routes & PRG handlers) & `src/Api/View/Recurring.hs` (Lucid views, `editRuleForm`); `static/app.css` (`.badge-*`, `.rule-payee-subtitle`); `test/{Domain,Db,Api}/RecurringSpec.hs` |
| Change a validation rule (e.g. a name's, payee's, IBAN's, or date's bounds) | `src/Domain/Validation.hs` (`NonEmptyName`/`nonEmptyName` — trimmed, `<= 80` chars, no control chars; sealed `PayeeText`/`mkPayeeText`/`validatePayee` — trimmed, `<= 160` chars, no control chars; sealed `BoundedDay`/`mkBoundedDay`/`validateDayBounds` — `[1900, 2200]`; sealed `Sha256Hex`/`mkSha256Hex` — lowercase 64-hex); `src/Domain/Iban.hs` (`Iban`, `mkIban`, `normalizeIbanText`, re-exported by `Domain.Types`) & `src/Domain/Account.hs` (`parseOptionalIban`); `src/Domain/Import/Rules.hs` (sealed `PayeePattern` `<= 120` chars); `src/Domain/Webhook.hs` (sealed `WebhookUrl`/`mkWebhookUrl`) |
| Add a new kind of domain error | `src/Domain/Error.hs` (`DomainError`); whichever `Domain`/`Db` function should raise it (surfaced automatically as `ErrDomain` via `Api.Monad.dbE` in `ActionM = ExceptT AppError ConnM`); `src/Api/Error.hs` (`domainErrorText`, `appErrorText`, and total `domainErrorStatus` mapping `404`/`409`/`422` for `/api/v1/*` via `Api.Auth.Token.hoistDomainError` — exhaustive under `-Werror`, zero wildcards) |
| Change corrupt-row detection or SQLite pragmas, transaction locking, SQL tracing, pool size, or backup behavior | `src/Db/Error.hs` (`CorruptDatabaseRow { table, rowId, detail }`, `requireRight`, `requireJust` — thrown by every `Db.*` `Raw*Row` assembler with zero silent fallbacks and zero orphan `FromRow`s); `src/Db/Handle.hs` (opaque `DbPool`/`DbConn` boundary, `wrapDbConn`/`unwrapDbConn` HLint-locked); `src/Db/Exec.hs` (sole `sqlite-simple` execution leaf honoring `BUCKTRACKER_SQL_TRACE_MS`, re-exported by `src/Db/Sql.hs`, verified by `test/Db/SqlTraceSpec.hs`); `src/Db/Sql.hs` (`ReadTx`-scoped `queryRead*`/`isActiveCategoryTx` and `WriteTx`-scoped `executeWrite*`/`lastInsertRowIdWrite`/`changesWrite`/`archiveByIdWrite`/`requireActiveCategoryTx` — sole non-`Db.Tx` module allowed to unwrap `readTxConn`/`writeTxConn` per `.hlint.yaml`); `src/Db/Pool.hs` (`openConfigured` pragma order including `cache_size = -16000`, single-stripe `createPool` max 4 conns + `hasPendingUpgrade` pre-migration auto-backup, `closePool` `PRAGMA optimize` + WAL `TRUNCATE` checkpoint, `openExistingForMaintenance` `MaintenanceMode` non-mutating CLI opener enforcing `PRAGMA foreign_keys = ON`, and pool-level `withReadTx`/`withWriteTx`/`withWriteTxE`/`writeAsRead`); `src/Db/Migrations.hs` (`STRICT, WITHOUT ROWID` `schema_migrations`, canonical v1 `migrations/0001_initial.sql`, `REQUIRES-FOREIGN-KEYS-OFF` `finally` rebuild guard); `src/Db/Tx.hs` (`DbConn`-backed opaque `ReadTx`/`WriteTx` capability tokens, `withReadTx`/`withWriteTx`/`withWriteTxE`/`writeAsRead`, raw `withImmediateTransaction*`/`withReadSnapshot` HLint-locked to `Db.Tx`/`Db.Migrations`/`Db.TxSpec`); `src/Db/Backup.hs` (UUID `.tmp`-staged 100-page chunked online backup + `PRAGMA integrity_check(10)` + collision-safe `createTimestampedBackup`/`pruneBackups`/`mkSerializedBackupAction`); `src/Api/Monad.hs` (`HasAppEnv` / `ConnEnv` embedding `AppEnv`, `appCreateBackup`, `MonadReader ConnEnv`-scoped `db`/`dbE`, `htmlStatus`, `RestoreFailureStatus`); `src/Api/Accounts.hs` (`POST /accounts/backup` running `appCreateBackup` outside `withConnEnv`); `app/Main.hs` (`bracket` `DbPool` lifecycle + `--init-db`/`--integrity-check`/`--backup [DEST]` CLI flags + Warp `setOnExceptionResponse`) |
| Change an env var, its default, or the port | `src/Config.hs` (`parseEnvConfig`, `readConfigEnv`, `parsePort` `1..65535`, `parseSqlTraceMs` `1..86400000`, `validateDbPath` via `Domain.Parse.parseStrictInt`) & `src/Cli.hs` (`resolveConfig`, skipping `BUCKTRACKER_PORT` validation for non-`Serve` commands and overridden flags); then update `CLAUDE.md`'s "Config" line, `README.md`, and `docs/RUNBOOK.md` |
| Change how enums, entity IDs, or trusted DB/archive reconstruction work | `src/Domain/Codec.hs` (`TextEnum` with 0-arity `textEnumInverseMap` CAF, `AsTextEnum`, `AsPositiveId`); `src/Domain/Id.hs` (all 11 entity IDs sealed — no raw constructors exported; `IdKey`, `mkPositiveId`, `idKeyInt64`, HLint-locked `unsafeSyntheticId`); `src/Domain/Transaction.hs` (read-only `pattern TransferLeg`, `mkTransferPair` enforcing date bounds); `src/Domain/Internal/Reconstruct.hs` (sole module exporting `*Fields` / `unsafeReconstruct*` / `unsafeMkTransferLeg`, HLint-locked to `Db.*`, `Domain.Archive.Codec`, and test fixtures); `src/Db/Field.hs` (`ToField`/`FromField` validating positive keys via `mkPositiveId`), `src/Api/Form.hs` (`ToHttpApiData`/`FromHttpApiData`), `src/Api/View/Common.hs` (`idKeyText`), `src/Domain/Archive/Codec.hs`; `test/{Domain/CodecSpec,Domain/IdSpec,Db/FieldSpec}.hs` |
| Change how euros or integers/dates are parsed/formatted | `src/Domain/Parse.hs` (`parseBoundedInteger`, `parseStrictInt`, `parseStrictInt64`, `parseIsoDashedDate` preventing `Int64` modular wraparound); `src/Domain/Money.hs` (`parseScaledDecimal2`, `parseSignedEuros`/`parseNonZeroSignedEuros`/`parsePositiveEuros`/`parsePercentToBasisPoints`/`centsToEuroText`/`basisPointsToPercentText`, shared by every module — DECISIONS.md §12). Which euro parser encodes that field's legal range (e.g. reconcile statement balance or budget assignment via `parseSignedEuros`, split line/inflow via `parseNonZeroSignedEuros`, transfer via `parsePositiveEuros`) |
| Add or remove a split line, or change how many a transaction can have | `src/Api/Transactions.hs` — `NewSpendingForm`'s `FromForm` instance (`lookupAll "lineCategoryId"`/`"lineAmount"`) collects `lineCategoryId`/`lineAmount` pairs (`validateSpendingForm` rejects unequal counts and caps at `<= 50` split lines); `parseSplitLines` parses them; `src/Api/View/Transactions/Forms.hs` renders `splitLineRow`. Client-side add/remove rows: `static/app.js`'s `splitEditor` Alpine component |
| Change what deleting/editing a transaction allows or blocks | `src/Db/Transaction.hs` public facade (guard-bypassing `insert*InTx` / `reconcileAccount` unexported) -> internal `src/Db/Transaction/{Row,Query,Write,Edit}.hs` (HLint-locked to `Db.*` + specs) — `withReplaceable` (over `withWriteTxE` + `transferSiblingsOf` lock check), `deleteTransaction`, `updateInflow`/`updateSpending` (returning `(old, new)` atomically inside `WriteTx` for `App.LedgerService`), `updateTransfer` (`preservedImportHash`, `expectInflow`/`expectCategorized`/`expectTransferLeg`, in-tx `requireActiveAccountTx`/`requireActiveCategoryTx`); `src/Api/View/Transactions.hs` (`isLockedTransaction`) & `src/Api/Transactions.hs` (`movesOntoArchived*`); `src/Domain/Error.hs` (`CannotModifyReconciledTransaction`, `TransactionKindMismatch`, `UnknownAccountId`, `ArchivedAccount`, `ArchivedCategory`); `test/Db/TransactionSpec.hs` |
| Change month navigation, the local-date default, or add it to a new page | `src/Api/Monad.hs` (`MonadIO`-polymorphic `localToday`, `resolveViewedMonth` — shared by every page with a `?month=`); `src/Domain/Types.hs` (`mkYearMonth` `[1900, 2200]` year bound, `yearMonthToText`/`parseYearMonth`); `src/Domain/Parse.hs` (`parseIsoDashedDate`); `src/Api/View/Common.hs` (`monthNav`, `monthNavWithSuffix` — deliberately a `<ul>`, never a `<nav>` — see "Month navigation, local dates, and the account filter") |
| Change search, account/category/status/date/amount filtering, pagination, or triage bar on `/transactions` | `src/Domain/Transaction/Filter.hs` (`StatusFilter`, `TransactionFilter`, `FilteredPage`, `matchesFilter`, `paginateMatches`, `hasCrossMonthFacet`, `resolveMonthScope`, `normalizeQueryText`, `validateFilterRanges` — shared across HTML `/transactions`, `/api/v1/transactions`, and `--mcp` `query_transactions`); `src/Api/Transactions.hs` (`TransactionsRoutes.list` `?month=`/`?account=`/`?category=`/`?status=`/`?q=`/`?from=`/`?to=`/`?min=`/`?max=`/`?page=`, `buildTransactionFilter`, `viewedContextFromCurrentUrl`, single-snapshot `loadBudgetHistory` setting `siblingCtx` to `allTxs` during global searches for `isLockedTransaction`, pure `PostWriteNudge` & `TriageSummary`); `src/Api/View/Transactions.hs` (`TriageSummary`, compact 1-row `.filter-toolbar-primary` + auto-opening `<details class="filter-more">` with no hidden `month` per `TG1-01`, `filterQuerySuffix` with `encodeQueryValue`, `activeFiltersBanner` via `UX4-05`, `paginationLinks` preserving `month=` only when `monthScope == Just _`, `triageBar`, `table.ledger-table`); `src/Api/View/Nudge.hs` (`PostWriteNudge`, `renderPostWriteNudge`); `src/Api/View/Transactions/Forms.hs` (`emptyGuardBanner` `data-empty-guard`, `accountChoices` Checking-first on create); `frontend/css/transactions.css`; `frontend/ts/app.ts` (`payeeCategoryMemory` `bt:lastCategoryByPayee`, CSP-safe); linked from `src/Api/View/Accounts.hs` (`accountRow`) & `src/Api/View/Budget.hs` (`activityCell`); `test/{Domain/TransactionFilterSpec,Api/View/NudgeSpec,Api/TransactionsSpec,Api/SecuritySpec}.hs` |
| Change `/budget` layout, inline category management, move-money, quick-budget helpers, or Payday/Overspending loops | `src/Domain/Budget.hs` (`CopyAssignmentMode`, `copyAssignmentsFromPreviousMonth`, `CoverOverspentPlan`, `coverOverspentPlan`, `MoveSource`, `planMoveMoney`) & `src/Domain/Error.hs` (`MoveRequiresDistinctCategories`); `src/Db/Assignment.hs` (`requireActiveCategory` via `UX4-06`, `setAssignmentsBatchIfActive`, `moveAssignment`); `src/Api/Budget.hs` (`budget/groups*` & `budget/categories*` CRUD/rename/reorder/archive/unarchive routes, `POST /budget/copy-previous` with `copyMode=overwrite`, `POST /budget/cover-overspent`, `POST /budget/fund-recurring` preserving `?month=` via hidden `returnMonth` fields, single-checkout `POST /budget/move` `moveMoneyHandler` with allowlisted `moveReturnTo == Just "/transactions"` redirect); `src/Api/View/Budget.hs` (`rtaBar` `.rta-positive`/`.rta-zero`/`.rta-overassigned`, `copyPreviousOverwriteForm`, `coverOverspentForm`, `<details class="manage-categories-drawer">`, `table.ledger-table`, inline `.row-actions`, `activityCell` `/transactions?category=...` deep-link, semantic `.avail-pill` `avail-pos`/`avail-zero`/`avail-neg` + inline `coverDrawer`, `overspendingNudgeBanner`, display cells via `formatMoney locale` while keeping `assignedCell` ungrouped per `SET1-01`); `static/app.css` (`:root` tokens, sticky `.rta-bar`/`.ledger-table thead th`, `.avail-pill`, progressive `.row-actions`); `src/Api/View/Common.hs` (`paydayCtaIfPositive` / `paydayCtaBanner`) wired into `Api.Transactions` (`createInflowHandler`/`renderInflowOutcome`, `renderSpendingOutcome`/`overspendingNudgeFor`) and `Api.Import` (`handleCommit`, single `loadBudgetHistory` snapshot, skipped when `imported == 0`); `test/{Domain/BudgetSpec,Api/BudgetSpec,Api/SecuritySpec}.hs` |
| Change ledger command orchestration, 1-snapshot writes, or cross-surface parity (HTML, `/api/v1`, imports, `--mcp`) | `src/App/LedgerService.hs` (`LedgerEnv`, `record{Inflow,Spending,Transfer}`, `edit{Inflow,Spending,Transfer}` re-validating `mkBoundedDay`/`mkPayeeText` at the command seam, `deleteTransaction`, `commitImportBatchWithWebhooks`, `syncExternalImport`, `moveBudgetMoney`, `coverOverspent`, `registerPage`, `queryRegister`, `simulateForecastWithSettings`); `src/Domain/EnvelopeEvents.hs` (`LedgerChange`, `envelopeEvents`, `lowEnvelopeThreshold`); `src/Domain/Budget.hs` (`rolloverPolicyIn`, `budgetHistory`, `overspentAmong`, `parseMoveSource`, `parseMoveSourceOrId` — legacy policy-oblivious rollover wrappers removed from production exports); `src/Api/Monad.hs` (`askLedgerEnv`, `ledger`); `test/{App/LedgerServiceSpec,App/LedgerStateMachineSpec,Api/ParitySpec,Domain/EnvelopeEventsSpec,Db/SqlTraceSpec}.hs` |
| Change `/api/v1/*` plugin REST endpoints, scoped `bt_pat_` Bearer tokens, or `/api/v1/openapi.json` | `migrations/0002_api_tokens_and_webhooks.sql`; `src/Domain/ApiToken.hs` (`TokenScope` `TextEnum`, `ApiToken`, `hashToken`) & `src/Db/ApiToken.hs` (`insertApiToken` validating `nonEmptyName`, non-empty `scopes`, and lowercase 64-hex `token_sha256` inside `withWriteTxE`, `listApiTokens`/`listApiTokensTx`, `revokeApiToken`, `authenticateToken`); `src/Api/Auth/Token.hs` (`generateRawToken`, case-insensitive `extractBearerToken`, `requireScope`, `unauthorized` with `WWW-Authenticate: Bearer`, `V1M`, `runV1`, `jsonError`); `src/Api/Middleware.hs` (`isApiV1Path` unconditional CSRF bypass keeping body-size cap, `maxBodyBytesForPath`, `maybeSetCsrfCookie`); `src/Api/V1.hs` (`V1Api`, `v1Server`, complete `openApiDocument` with `BearerAuth`, `security`, query/path `parameters`, `requestBody` schemas & codec-verified examples, delegating writes/queries to `App.LedgerService`) & `src/Api/V1/Dto.hs` (`HasCodec` DTOs via `autodocodec` + `autodocodec-openapi3` + `toTransactionsPageDto` / `to*Dto` helpers); `src/Api/Settings.hs` & `src/Api/View/Settings.hs` (`/settings/tokens`); `test/{Api/V1Spec,Api/ParitySpec,Api/SecuritySpec,Db/ApiTokenSpec,Domain/CodecSpec,Db/MigrationsSpec}.hs` |
| Change `HTML`+`JSON` content negotiation (`PageResponse a`) or honest `422`/`400`/`503` mutation error responses | `src/Api/Response.hs` (`PageResponse`, `RenderHtmlPage`, `RenderMode`, `FlashBanner`, `ToHtml` via `relaxHtmlT`, `ToJSON` omitting `csrf`/`renderMode`, `PageOutcome`, `respondOutcome`); `src/Api/Monad.hs` (`htmlStatus`, `RestoreFailureStatus` `400`/`422`/`503`); `src/Api/Html.hs` (`htmx-config` `responseHandling` swapping `422`); `src/Api/{Accounts,Budget,Categories,Transactions,Reports,Recurring,Forecast,Settings,Import,Export}.hs` (zero `200` error responses); `src/Api/V1/Dto.hs` (shared `to*Dto` + `CategoriesResponseDto` projections); `test/Api/Setup.hs` (`expectJsonEnvelope`) & `test/Api/{Accounts,Budget,Categories,Transactions,Reports,Recurring,Forecast,Settings,Import,Export}Spec.hs` |
| Change the local `--mcp` stdio JSON-RPC server or its AI copilot tools | `src/Cli.hs` (`McpWriteMode`, `McpServer`, `--mcp` / `--allow-writes`); `app/Main.hs` (`runMcpServer`, UTF-8 + `LineBuffering`, `stderr`-only logs, no Warp, running `withWebhookWorker` under `McpAllowWrites` with shutdown drain); `src/Api/Mcp.hs` (`McpEnv`, `handleRpcLine`, `runMcpStdio`, `tryAny`-guarded `dispatchToolCall` returning `-32603` on unexpected exceptions, `readToolSpecs`, `writeToolSpecs` gated by `McpWriteMode`, routing writes/queries through `App.LedgerService` and `Api.V1.Dto`); `test/{Api/McpSpec,Api/ParitySpec,CliSpec}.hs` |
| Change outgoing HMAC-SHA256 webhooks, SSRF URL rules, retry worker, envelope-event rules, or `/settings/webhooks` UI | `migrations/0002_api_tokens_and_webhooks.sql`; `src/Domain/Webhook.hs` (`WebhookEventType` `TextEnum`, sealed `Webhook`, `WebhookUrl`/`mkWebhookUrl`/`validateWebhookUrl` blocking IPv4 private/loopback/`0.0.0.0/8`/metadata, pathless `?`/`#` authorities, and bracketed IPv6 literals, `mkWebhook`, lowercase-hex `Sha256Hex`, `signWebhookPayload`, `WebhookEvent`); `src/Domain/EnvelopeEvents.hs` (`envelopeEvents` worse-only diffing with lazy pre-change refold, overflow-free `lowEnvelopeThreshold` `< 20%` goal); `src/App/LedgerService.hs` (sole post-commit dispatch seam across HTML, `/api/v1`, imports & `--mcp`); `src/Db/Webhook.hs` (`listWebhooks`, `listEnabledWebhooksForEvent`, `insertWebhook`, `setWebhookEnabled`, `deleteWebhook`); `src/Infra/Webhook.hs` (`WebhookDispatcher`, `withDrainingWorker` / `withWebhookWorker` with `2s` STM shutdown drain, `configureWebhookRequest` with `redirectCount = 0`, `deliverToWebhook` failing fast on permanent `3xx`/`4xx`, `productionBackoffDelaysMicros`); `src/Api/Monad.hs` (`appWebhookDispatcher`, `askLedgerEnv`, `ledger`); `src/Api/Settings.hs` & `src/Api/View/Settings.hs`; `app/Main.hs`; `test/{Domain/WebhookSpec,Domain/EnvelopeEventsSpec,Db/WebhookSpec,Infra/WebhookSpec,Api/ParitySpec,Api/SecuritySpec,Domain/CodecSpec,Db/FieldSpec,Api/FormSpec}.hs` |
| Change user themes, accents, density, `nl-NL` number formatting, default landing page, or `/settings` | `migrations/0001_initial.sql` (`user_settings`); `src/Domain/Settings.hs` (`ThemeMode`, `AccentPalette`, `UiDensity`, `NumberLocale`, `DefaultLanding`, `OverspendPolicy`, `SurplusPolicy`/`mkSurplusPolicy`, `UserSettings`, `formatMoney` — wired across all display-only Euro figures in `Api.View.*` while keeping editable `<input>`s ungrouped); `src/Db/Settings.hs` (`getUserSettings`, `updateUserSettings`); `src/Api/Settings.hs` (`SettingsRoutes`, `SET1-02`), `src/Api/View/Settings.hs` (`SettingsPageView`, zero-JS segmented radio pills with `data-swatch` accent previews and live `formatMoney` locale previews, `.form-card` desktop width caps, redacted `OneTimeSecret`, `data-token-status`/`data-webhook-status`, full-page POST per `SET1-03`), `src/Api/Html.hs` (`pageShell` emitting `lang="en"` + `data-theme`/`data-accent`/`data-density`), `src/Api.hs` (`rootHandler` redirecting to `defaultLanding`), `frontend/css/{layout,themes}.css`; `test/{Domain/SettingsSpec,Db/SettingsSpec,Api/SettingsSpec,Api/TransactionsSpec,Api/ReportsSpec,Api/ImportSpec,Api/SecuritySpec}.hs` |
| Change category targets / goals or *"Fund Underfunded"* on `/budget` | Standalone 1:1 `migrations/0011_category_goals.sql`; pure `src/Domain/Goal.hs` (`GoalKind`, `CategoryGoal`, `mkCategoryGoal`, `goalUnderfunded`, `fundUnderfundedGoals` composing with `Domain.Recurring.monthlyAccrualForMonth` via `max` without mutating recurring logic); `src/Db/Goal.hs` (`loadCategoryGoals`, `setCategoryGoal` with `requireActiveCategory`, `deleteCategoryGoal`) & `src/Db/Field.hs` (`GoalKind` `TextEnum`); `src/Api/Budget.hs` (`POST /budget/categories/:id/goal` clearing stale year/month for non-`TargetByMonth` per `SET3-01`, `POST /budget/fund-underfunded`) & `src/Api/View/Budget.hs` (`goalToggle`, `goalProgressPill`); `test/{Domain/GoalSpec,Db/GoalSpec,Db/FieldSpec,Api/BudgetSpec,Api/SecuritySpec}.hs` |
| Change what archiving/unarchiving an account, category, or group allows or blocks | `src/Db/Account.hs` (`archiveAccountIfClean`, `unarchiveAccount`; raw `archiveAccount` sealed in `Db.Account.Internal`); `src/Db/Category.hs` (`archiveCategoryGroupIfEmpty`, `unarchiveCategoryGroup`, `hasActiveRecurringRules`/`hasActiveRecurringRulesTx`, `unarchiveCategory`, `insertCategory`'s `ArchivedCategoryGroup` check; raw `archiveCategory`/`archiveCategoryGroup` sealed in `Db.Category.Internal`); `src/Db/Budget.hs` (`archiveCategoryIfClean`); `src/Db/Assignment.hs` (`setAssignmentIfActive`, `setAssignmentsBatchIfActive`); `src/Db/Recurring.hs` (`unarchiveRecurringRule` `ArchivedTargetCategory` guard); `src/Api/Accounts.hs` (`archiveAccountHandler`, `unarchiveAccountHandler`) & `src/Api/View/Accounts.hs` (`reconcileCell`); `src/Api/Categories.hs` (`archiveCategoryGroupHandler`, `archiveCategoryHandler`); `src/Api/Budget.hs` (`assignHandler`, `/budget/groups*`, `/budget/categories*`) & `src/Api/View/Budget.hs` (`isVisible`, `manageCategoriesDrawer`, `.row-actions`); `src/Api/View/Common.hs` (`archiveToggleButton`); `src/Api/Transactions.hs` (`create*Handler`, `movesOntoArchived*`) & `src/Api/View/Transactions/Forms.hs` (`accountChoices`, `categoryChoices`) |

# Welcome to Bucktracker

This is the guide we wished we'd had on day one. It's long on purpose —
read it once, top to bottom, before you touch any code. After that,
it's a reference: the headings below are built to be jumped back into.

It does **not** replace the project's other docs — it's the map that
tells you which of them to open and why:

- **[`ARCHITECTURE.md`](../../ARCHITECTURE.md)** is the precise,
  current "how it fits together, and where to change it" reference.
  This guide quotes it a lot, but when the two ever disagree, trust
  `ARCHITECTURE.md` — it's updated every time the system changes;
  this guide is maintained alongside major milestones as a teaching map,
  while `ARCHITECTURE.md` stays the line-by-line source of truth.
- **[`DECISIONS.md`](../../DECISIONS.md)** is *why* each choice was
  made, written down **before** the code existed, with running notes
  on what's still open.
- **[`CLAUDE.md`](../../CLAUDE.md)** and **[`GEMINI.md`](../../GEMINI.md)**
  are the two-model collaboration rules — covered in
  [Section 9](#9-how-we-work).
- **[`docs/README.md`](../README.md)** is the governance index: it
  tells you which doc in `docs/` is for what.

Everything in this guide was checked against the actual source while
it was written, not recalled from memory — every function name, file
path, and number below exists in the codebase as of this writing. If
you ever find a mismatch, the code wins; that's always true in this
project (see [Section 9](#9-how-we-work)).

## Table of contents

1. [What Bucktracker is, and the mental model you need first](#1-what-bucktracker-is-and-the-mental-model-you-need-first)
2. [Why these tools — the reasoning, not just the list](#2-why-these-tools--the-reasoning-not-just-the-list)
3. [The three-layer architecture, walked through one click at a time](#3-the-three-layer-architecture-walked-through-one-click-at-a-time)
4. [A tour of every directory](#4-a-tour-of-every-directory)
5. [The idea that explains 80% of this codebase: illegal states, unrepresentable](#5-the-idea-that-explains-80-of-this-codebase-illegal-states-unrepresentable)
6. [Money as integer cents — the rules, with worked examples](#6-money-as-integer-cents--the-rules-with-worked-examples)
7. [The Db layer: SQLite, WAL, pools, and transactions](#7-the-db-layer-sqlite-wal-pools-and-transactions)
8. [The frontend: server-rendered HTML with no build step](#8-the-frontend-server-rendered-html-with-no-build-step)
9. [How we work](#9-how-we-work)
10. [Testing philosophy, and how to run things](#10-testing-philosophy-and-how-to-run-things)
11. [Your first week: a concrete plan](#11-your-first-week-a-concrete-plan)
12. [Where we are, and where we're going](#12-where-we-are-and-where-were-going)
13. [Document map](#13-document-map)

---

## 1. What Bucktracker is, and the mental model you need first

Bucktracker is a personal **zero-based / envelope budgeting** app — a
self-hosted alternative to YNAB (You Need A Budget). It runs entirely
on your own machine (`127.0.0.1`, no cloud, no account, no auth), and
it's built in Haskell with Servant, Lucid, SQLite, HTMX and Alpine.js.

Before any of the code will make sense, you need the *budgeting*
mental model it implements, because almost every interesting piece of
logic in `src/Domain/` exists to enforce one of these rules:

**Every euro has a job.** Money doesn't belong to a category until you
put it there. When income arrives, it's not automatically "available
to spend everywhere" — it lands in a pool called **Ready to Assign**
(RTA), and you move it from there into categories (Groceries, Rent,
Dining Out, ...) yourself.

> Your salary of **€2,000** lands in Checking in November. You haven't
> assigned anything yet, so **Ready to Assign = €2,000**. You assign
> €200 to Groceries and €50 to Dining Out. Those two amounts leave the
> pool: **Ready to Assign = €2,000 − €200 − €50 = €1,750.**

**Every category carries its own balance, month to month.** A
category's `available` balance is simply what was carried in, plus
what you assigned this month, plus this month's activity (spending is
negative, refunds are positive):

```
available = carriedIn + assigned + activity
```

> **Groceries, November:** assigned €200, spent €150 (activity is
> `-€150`), nothing carried in yet. Available = €0 + €200 − €150 =
> **€50 left over.**

**At the turn of the month, that balance either carries forward, or
gets reset and the hole gets patched from Ready to Assign.** This is
the one rule every envelope-budgeting app lives or dies by, and it's
the single most load-bearing function in the whole codebase
(`Domain.Budget.rolloverCategoryMonth`):

- If `available >= 0` (you didn't overspend): the whole amount carries
  forward unchanged. Groceries' €50 becomes **December's `carriedIn`**
  for Groceries — it's still "Groceries money", not dumped back into
  Ready to Assign.
- If `available < 0` (you overspent): the category resets to **€0** —
  it can never carry a debt forward — and the *entire shortfall* comes
  straight out of Ready to Assign instead.

  > **Dining Out, November:** assigned €50, spent €80. Available = €0
  > + €50 − €80 = **−€30**. December's `carriedIn` for Dining Out is
  > **€0**, and that −€30 is deducted from Ready to Assign immediately
  > — overspending in one envelope is never invisible; something pays
  > for it right away.

Either way, **no money is created or destroyed** —
`rolloverCarry <> rolloverRtaAdjustment == available` always holds,
and it's QuickCheck-tested in `test/Domain/BudgetSpec.hs`, not just
written in a comment.

**Moving your own money between your own accounts is neither income
nor an expense.** A transfer from Checking to Savings never touches a
category or Ready to Assign — it's two linked rows, one `-€300`, one
`+€300`, that always sum to zero by construction (more on this in
[Section 5](#5-the-idea-that-explains-80-of-this-codebase-illegal-states-unrepresentable)).

Once that mental model is solid, go click around a running instance
for five minutes before reading another line of code — budget a fake
salary, spend some of it, overspend one category on purpose, and watch
what the Budget page does at the start of the next month. See
[Section 11](#11-your-first-week-a-concrete-plan) for exactly how.

---

## 2. Why these tools — the reasoning, not just the list

Every technical choice here was written down *before* the code existed
(`DECISIONS.md` is older than most of `src/`), and each one solves a
specific problem rather than being "the thing we happen to like":

| Choice | What problem it solves |
|---|---|
| **Haskell, total functions only** | This is a personal-finance app. A crash from `head []` or `fromJust Nothing` on a genuinely rare input is not an acceptable failure mode for something tracking someone's money. `CLAUDE.md` bans `head`, `tail`, `fromJust`, `read`, `error`, `undefined`, `(!!)` in production code — invariants get enforced by smart constructors and total functions instead, so the *type checker* catches what a runtime exception would otherwise hide until it's too late. |
| **`Cents` as `Int64`, never `Double`/`Float`** | Floating-point currency math is a famous, well-documented source of real-world accounting bugs (rounding error that silently loses or gains fractions of a cent). Storing and computing everything as whole integer cents makes "is this split exactly right?" a question with an exact answer, always. See [Section 6](#6-money-as-integer-cents--the-rules-with-worked-examples). |
| **SQLite via `sqlite-simple`, hand-written migrations, no ORM** | This is a single-user, local-first app — there's no multi-tenant scaling problem to solve, and an ORM (`persistent`/`beam`) buys abstraction this project doesn't need at the cost of visibility into exactly what SQL runs. Plain, numbered `.sql` files are reviewable in a diff the way generated schema code isn't. |
| **Servant, with `ReaderT AppEnv Handler`** | Servant encodes each route's shape (method, path, body type, response type) in the *type*, so a route that doesn't type-check doesn't compile — there's no separate routing table that can drift from the handlers. Running handlers in `ReaderT AppEnv Handler` (via `hoistServer`) means a handler can be tested by constructing its own `AppEnv` and calling it directly — no running server required (`test/Api/*`). |
| **Lucid + HTMX + Alpine (`@alpinejs/csp`) + Pico CSS, zero npm/JS build step** | The server stays the one source of truth for data and HTML. HTMX lets a plain HTML form behave like a SPA (swap a fragment instead of reloading the page) without writing any client-side routing or state management; Alpine is reached for *only* for ephemeral, local UI state (a live split-remainder preview, a reconcile-difference preview) that would be wasteful to round-trip to the server for every keystroke. No Node, no bundler, no CDN — the app works fully offline, and there is no build step to keep in sync with the server. |
| **No auth in v0.1, loopback-only (`127.0.0.1`)** | This is a personal tool you run on your own machine. A login system would be real engineering work solving a problem that doesn't exist yet. The trade-off is explicit and documented, not accidental: binding strictly to loopback keeps LAN neighbors out, but **does not** protect against a malicious page open in the *same* browser on the *same* machine — which is exactly why the CSRF/CSP middleware in [Section 3](#3-the-three-layer-architecture-walked-through-one-click-at-a-time) still exists despite there being no login at all. |
| **A connection pool (`resource-pool`) even though SQLite is single-writer** | Counter-intuitive at first glance — doesn't help writes (SQLite only ever has one writer regardless). It helps *concurrent reads* (multiple open browser tabs, or HTMX requests arriving close together) not have to queue behind a write, especially combined with WAL mode, where readers are never blocked by an active writer. See `DECISIONS.md` §7's "Implementation note" for the exact reasoning. |

The throughline: **every choice optimizes for "correct and legible to
read later" over "impressive" or "scalable to a problem we don't
have."** Keep that lens on when you're deciding how to implement
something new here — it'll usually point you at the simpler option.

---

## 3. The three-layer architecture, walked through one click at a time

Three layers, each only allowed to know about the one below it:

```
 Browser (HTMX)
      |  HTML form POST / GET
      v
 src/Api/     <- Servant routes + handlers. HTTP in, HTML out. Thin.
      |  calls into
      v
 src/Domain/  <- Pure business logic. No IO, no SQL, no HTTP. The
      |           actual "budgeting app" lives here.
      | (Api also calls Db directly for persistence — Domain never does)
      v
 src/Db/      <- SQLite queries. Talks to Domain's types, never the
                  other way around.
```

**The rule that matters: `Domain/` never imports `Api/` or `Db/`.**
You can read and understand the entire budgeting engine
(`src/Domain/`) with no database and no web server in the picture at
all — which is exactly how it's tested: `test/Domain/*Spec.hs` is pure
QuickCheck properties, zero I/O. `Api/` is the *only* layer that talks
to both `Domain/` and `Db/`; its job is to glue them together for one
HTTP request and otherwise do as little as possible itself.

### A concrete request, start to finish: clicking "Add expense"

This is the single most useful thing to trace with your own eyes
before writing any code here. Open these files side by side and follow
along (the full version, with every file:line reference, lives in
`ARCHITECTURE.md`'s "Request lifecycle" section — this is the
abridged, teaching version):

1. **The form, in `src/Api/Transactions.hs`.** The spending form
   carries `hx-post="/transactions/spending"
   hx-target="#transactions-content" hx-swap="outerHTML"`. HTMX
   intercepts the submit and does an ordinary HTML form `POST` — the
   *only* "magic" it performs is taking whatever HTML comes back and
   swapping it into `#transactions-content` instead of navigating to a
   new page. No JSON, no client framework.

2. **Servant routes it, by type.** Somewhere in `Api/Transactions.hs`
   there's a route like:

   ```haskell
   Header "HX-Request" Text
     :> "transactions" :> "spending"
     :> ReqBody '[FormUrlEncoded] NewSpendingForm
     :> Post '[HTML] (Html ())
   ```

   Servant matches the URL and method, decodes the form's `name="..."`
   fields into a `NewSpendingForm` record via `FromForm`, and hands
   the handler the `HX-Request` header as a `Maybe Text` (HTMX always
   sends `HX-Request: true`; a plain browser `<form>` submission —
   HTMX failed to load, or JS is off — never sends it at all. That one
   header is what `Api.Html.pageOrFragment` later uses to decide
   whether to return a bare fragment or a full page).

3. **The handler validates — HTTP-shaped, not business-rule-shaped.**
   The handler turns `Text` form fields into real types: an
   `AccountId`, some `CategoryId`s, a `Day`, a trimmed/length-checked
   payee (`Domain.Validation.validatePayee`), and `Cents` amounts —
   using small *total* parsers
   (`Api.Money.parseNonZeroSignedEuros`, `parseIsoDate`), never
   `Prelude.read`, which can crash on bad input. It checks the account
   and categories actually exist and aren't archived. Anything wrong
   here short-circuits straight to an error message; **the database is
   never touched.**

4. **The Db layer does the real write.** Using the one `Connection`
   the handler borrowed via `Api.Monad.withConn`, it calls
   `Db.Transaction.insertSpending`, which checks the account is
   on-budget (a `Categorized` transaction on a `Tracking` account
   would silently corrupt the budget-balances invariant — see
   [Section 5](#5-the-idea-that-explains-80-of-this-codebase-illegal-states-unrepresentable))
   and runs the `INSERT`s into `transactions` and `transaction_lines`
   atomically inside `Db.Tx.withImmediateTransaction`.

5. **Success re-renders — fragment or full page, from the exact same
   function.** On that same connection, the handler re-reads the
   current month's data straight back out of `Db.*` and builds the
   updated `#transactions-content` value with ordinary Lucid
   combinators (`table_`, `tr_`, `td_`, ...) — there's no diffing, no
   templating language, it's just Haskell building a tree of HTML.
   That value, plus the `HX-Request` header from step 2, goes to
   `Api.Html.pageOrFragment`: an HTMX request gets just the fragment
   back; a plain browser request gets it wrapped in a full page
   instead (every `<form>` also has a real `method="post" action=...`
   pair, so a non-JS submission is a genuine page navigation, not a
   dead click).

6. **HTMX swaps it in.** The new expense's row appears in the table.
   No full page reload.

Every other page (`Api.Accounts`, `Api.Categories`, `Api.Budget`)
follows this exact shape: parse the form → ask `Domain`/`Db` to do the
real work → re-render through `pageOrFragment`, on success *or* on a
validation error (so the error banner and the unchanged table render
together, not a separate error page).

### The part you don't see: security middleware on every request

Because there's no login, and binding to `127.0.0.1` only keeps *other
machines* out (not a malicious page open in the same browser), every
request — before it reaches a single handler — passes through
`Api.Middleware.securityMiddleware`, wired once inside `Api.application`
so both `app/Main.hs` and every `test/Api/*` spec run the identical
stack:

1. Strict security response headers on every status code (CSP,
   `X-Content-Type-Options`, `Referrer-Policy`, `X-Frame-Options`).
2. A `Host` header allowlist (`localhost`/`127.0.0.1`, with or without
   the port) — rejects anything else with `403` before touching
   cookies or SQLite at all. This is the DNS-rebinding defense.
3. A stateless, per-boot CSRF token: `app/Main.hs` generates one
   256-bit secret at startup; mutating requests must present it either
   as an `X-CSRF-Token` header (HTMX requests, sent automatically by
   `static/app.js`) or a hidden `_csrf` form field (non-JS
   progressive-enhancement submissions, via `Api.Html.csrfForm_`).
4. A streaming request body size cap, so a request can't exhaust
   memory before validation even gets a chance to reject it.

If you're adding a new mutating route, this is the thing to remember:
**you don't have to think about CSRF or body size per-route** — it's
already handled once, centrally, for every route in `RootApi`. You
only need `Api.Html.csrfForm_` instead of bare `form_` on any `<form>`
that `POST`s.

---

## 4. A tour of every directory

```
app/Main.hs          Entry point: loads Config, opens the connection
                      pool inside `bracket`, handles --integrity-check
                      / --backup CLI flags, starts Warp on 127.0.0.1.
src/Config.hs        Loads BUCKTRACKER_PORT and BUCKTRACKER_DB_PATH via
                      `envparse` with a platform-independent XDG default.

src/Api/              <- Servant routes + handlers. HTTP in, HTML out.
  Api.hs                 RootApi: the combined route type, and `application`.
  Api/Html.hs            Shared page layout + HTMX/Alpine attribute helpers.
  Api/Middleware.hs      The security middleware stack (Section 3).
  Api/Monad.hs           AppM, AppEnv, withConn, localToday.
  Api/Money.hs           Euro string <-> Cents parsing/formatting.
  Api/Accounts.hs        /accounts routes + handlers.
  Api/Categories.hs      /categories routes + handlers.
  Api/Transactions.hs    /transactions routes + handlers (the biggest one).
  Api/Budget.hs          /budget routes + handlers.
  Api/Recurring.hs       /recurring routes + PRG handlers & one-click funding.
  Api/Import.hs          /import upload, preview & batch commit.
  Api/Reports.hs         /reports zero-JS KPI cards, SVG charts & tables.
  Api/Svg.hs             Pure-Integer Lucid SVG combinators (reused by Track F).

src/Domain/           <- Pure business logic. No IO, no SQL, no HTTP.
  Domain.hs               Re-exports every submodule for Api/Db to import.
  Domain/Types.hs         Cents, YearMonth, every ID newtype, enums.
  Domain/Error.hs         DomainError — every way a domain op can fail.
  Domain/Validation.hs    nonEmptyName, validatePayee.
  Domain/Account.hs       Account + mkAccount.
  Domain/Category.hs      CategoryGroup, Category + their smart constructors.
  Domain/Transaction.hs   Transaction, Categorization, the three invariants.
  Domain/Budget.hs        The whole money engine: rollover, Ready to Assign.
  Domain/Recurring.hs     Sinking-fund accruals, baselines, status & funding plans.
  Domain/Import.hs        Shared importer types & window-invariant ImportHash.
  Domain/Import/          CAMT.053 XML & ABN AMRO .TAB pure statement parsers.
  Domain/Report.hs        Pure reporting series & integer BasisPoints math.

src/Db/               <- SQLite queries. Talks to Domain's types.
  Db/Pool.hs              Connection pool, pragmas, pre-migration backups.
  Db/Tx.hs                withImmediateTransaction / withReadSnapshot.
  Db/Migrations.hs        Applies migrations/*.sql, tracks what ran.
  Db/Field.hs             FromField/ToField bridges for the newtypes.
  Db/Backup.hs            Online backup API + integrity_check.
  Db/Account.hs           Accounts: insert/list/archive/unarchive.
  Db/Category.hs          Categories & groups: same shape as Db/Account.hs.
  Db/Assignment.hs        The smallest Db module — read this one first.
  Db/Recurring.hs         Recurring rules CRUD + atomic applyFundingPlan.
  Db/Transaction.hs       The biggest: insert/update/delete/reconcile.
  Db/Import.hs            Duplicate classification & atomic commitImportBatch.

migrations/           Numbered, hand-written .sql files. Never edited
                       once merged — a schema change is always a new file.

static/               Vendored, pinned CSS/JS. No npm, no bundler.
  pico.min.css, htmx.min.js, alpine-csp.min.js   Third-party, vendored.
  app.css, app.js                                 Ours.

test/                 hspec + QuickCheck. Mirrors src/'s structure.
  Domain/*Spec.hs         Pure property tests, no I/O. Gen.hs holds the
                          shared Arbitrary instances and generators.
  Db/*Spec.hs             Fresh in-memory SQLite per test.
  Api/*Spec.hs            hspec-wai, full middleware stack, in-memory DB.
  fixtures/               Synthetic, anonymized bank-statement fixtures.
```

**If you only remember one navigation trick:** a module's test file
has almost the same name, one directory over —
`src/Domain/Budget.hs` ↔ `test/Domain/BudgetSpec.hs`,
`src/Db/Transaction.hs` ↔ `test/Db/TransactionSpec.hs`. When you're
trying to understand what a function is *supposed* to guarantee, its
spec file is often clearer than the implementation, because the tests
state the invariant as a property instead of as code that merely
happens to satisfy it.

**Start reading in this order**, smallest and most self-contained
first: `src/Domain/Types.hs` → `src/Domain/Transaction.hs` →
`src/Domain/Budget.hs` → `src/Db/Assignment.hs` (the smallest `Db`
module, ~40 lines) → `src/Api/Budget.hs`. By the time you've read
those five files, you've seen one complete vertical slice of the
whole app, end to end.

---

## 5. The idea that explains 80% of this codebase: illegal states, unrepresentable

Wherever possible, the types here make a wrong value **impossible to
construct**, instead of validating it after the fact. Once you
recognize this pattern you'll see it everywhere, and it'll change how
you read (and write) the rest of the code.

**A split's lines can never be empty.** `Domain.Transaction`:

```haskell
data Categorization
  = Categorized (NonEmpty TransactionLine)
  | Inflow Cents
  | TransferLeg TransferId AccountId Cents
```

"A split with zero lines" doesn't type-check — there's nothing to
validate, because `NonEmpty` guarantees at least one element at
compile time. This single line of code *is* invariant 5 ("every
non-transfer transaction has exactly one category, or is a split").

**A split's total can never drift from its lines.** There's no
separate `txAmount` field anyone could forget to update:

```haskell
transactionAmount :: Transaction -> Cents
transactionAmount tx = case txCategorization tx of
  Categorized ls         -> mconcat (map tlAmount (toList ls))
  Inflow amount          -> amount
  TransferLeg _ _ amount -> amount
```

A €64.30 receipt split as €40.00 → Groceries and €24.30 → Household
Supplies is always, mathematically, €64.30 — there's no second number
for the two lines to disagree with.

**A transfer's two legs can never sum to anything but zero.**
`mkTransferPair` builds the second leg as the literal `negateCents` of
the first:

```haskell
mkTransferPair tid (fromTxId, fromAcc) (toTxId, toAcc) day status amount
  | fromAcc == toAcc    = Left TransferRequiresDistinctAccounts
  | amount <= zeroCents = Left TransferAmountMustBePositive
  | otherwise = Right
      ( Transaction fromTxId fromAcc day "Transfer" status
          (TransferLeg tid toAcc (negateCents amount)) Nothing
      , Transaction toTxId toAcc day "Transfer" status
          (TransferLeg tid fromAcc amount) Nothing
      )
```

Moving €300 from Checking to Savings: Checking's leg is *literally*
"the other leg's amount, negated" — there's no code path where the two
legs could independently drift apart, because the second number was
never independently chosen.

**You cannot pass an `AccountId` where a `CategoryId` is expected.**
Every ID is a `newtype` around `Int64`:

```haskell
newtype AccountId  = AccountId Int64
newtype CategoryId = CategoryId Int64
```

Mixing them up is a compile error, not a 3 a.m. production bug where
someone's grocery spending silently landed against the wrong account.

**Some types don't even export their own constructor.** `YearMonth`,
`Account`, `CategoryGroup`, and `Category` can only be built from
outside `Domain/` through a smart constructor that validates as it
goes:

```haskell
mkYearMonth :: Int -> Int -> Either DomainError YearMonth
mkYearMonth y m
  | m < 1 || m > 12       = Left (InvalidMonth m)
  | y < 1900 || y > 2200  = Left (InvalidYear y)
  | otherwise             = Right (YearMonth y m)
```

Once you have a `YearMonth` at all, `ymMonth` is *guaranteed* to be in
`[1,12]` — nothing downstream ever needs to re-check that, because
there's no way to have gotten a `YearMonth` without going through this
function. (The *one* exception: `Db.Account`/`Db.Category`'s
`FromRow` instances need to rebuild a value from a database row that
was already validated once, at insert time — re-validating a name on
every single read would be wasted work. For that one case, there's a
second, clearly-named escape hatch: `unsafeReconstructAccount`,
`unsafeReconstructCategory`, etc. — deliberately named for
grep-ability, so it's always obvious at a glance which values skipped
validation on purpose and why.)

**When a rule genuinely can't be a type** (e.g. "the two legs of a
transfer must be on *different* accounts" — that's a relationship
between two values, not a shape either value could have on its own),
it becomes a `DomainError` — a plain, closed, structural value in
`src/Domain/Error.hs`:

```haskell
data DomainError
  = EmptyName Text
  | InvalidMonth Int
  | InvalidYear Int
  | TransferRequiresDistinctAccounts
  | TransferRequiresMatchingBudgetStatus
  | CategorizedTransactionRequiresOnBudgetAccount
  | CannotModifyReconciledTransaction
  | ArchivedCategoryGroup
  | TransactionKindMismatch
  | InvalidCharacters Text
  | NameTooLong Text Int
  | TransferAmountMustBePositive
```

Never an exception, never a silent default — every one of these is a
plain `Either DomainError a` value the `Api` layer pattern-matches on
and turns into an on-page error message. If you ever find yourself
wanting to add a `throw`/`error` somewhere in `Domain/` or `Db/`, stop:
the answer is almost always "add a new `DomainError` constructor
instead", and `src/Domain/Error.hs` is genuinely the right first file
to open.

---

## 6. Money as integer cents — the rules, with worked examples

`Domain.Types.Cents` is a `newtype` around `Int64`. Deliberately **no
`Num` instance** — so "cents times cents" (which would be a nonsense
unit, squared euros) simply doesn't compile. Addition goes through the
`Monoid` instance (`<>`/`mconcat`), and there's exactly one
multiplication function, `scaleCents`, for the one case that's
legitimate ("save for N months ahead"):

```haskell
newtype Cents = Cents Int64

instance Semigroup Cents where
  Cents a <> Cents b = Cents (a + b)

instance Monoid Cents where
  mempty = Cents 0

scaleCents :: Int64 -> Cents -> Cents
scaleCents factor (Cents c) = Cents (factor * c)
```

**Splitting a receipt without losing or inventing a cent.** A split
transaction's lines don't always divide evenly — splitting €10.00
(1000 cents) three ways doesn't give you three equal numbers.
`splitEvenly` puts the remainder on the *first* lines, and the sum is
always, exactly, the original amount:

```haskell
splitEvenly (cents 1000) 3  ==  cents 334 :| [cents 333, cents 333]
--                              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ sums back to exactly 1000, not 999 or 1001
```

This isn't just a happy coincidence of the algorithm — it's a
QuickCheck property in `test/Domain/TypesSpec.hs`:
`mconcat (toList (splitEvenly amount n)) == amount`, checked for every
`amount` and `n` the property-test generator can throw at it,
including negative amounts (a refund split the same way distributes
*negative* cents onto the first lines, never flipping the sign) and
zero (every line comes out zero).

**A typed negative amount means "the opposite of this field's usual
sign", and that's deliberate, reused convention — not three separate
features.** A spending line is normally negative (an expense); typing
a *negative* number into that field (`-15.00`) produces a **positive**
stored amount (`+€15`) — a refund or credit against that category,
using the exact same `negateCents` convention that turns a typed
`40.00` into a stored `-€40` for an ordinary expense. An inflow is
normally positive (income); a *negative* inflow is an **opening
balance correction**. A transfer's amount, by contrast, is always
entered strictly positive (and stored as `-amount` on the outgoing leg
and `+amount` on the incoming leg) — its direction is already chosen by
which account is "from" and which is "to", so letting the amount's sign
*also* mean something would be two conflicting ways to say the same
thing. (This exact rule — a transfer's amount must be strictly positive
— is `TransferAmountMustBePositive`, enforced in `mkTransferPair`.)

**Why this all matters in practice:** none of the arithmetic above
ever touches a `Double`. If you ever catch yourself about to write
`fromIntegral cents / 100.0` to display a euro amount, stop — the
euro-formatting helpers already exist in `Api.Money`
(`centsToEuroText` and friends), and they stay in integer arithmetic
the whole way. The one place JavaScript handles amounts at all is as a
**live preview** in the browser, in `static/app.js`
(`parseEuroCents`/`formatEuroCents`) — and even there, it parses strings
directly into integer cents internally and never does floating-point
addition; see `DECISIONS.md` §12 for why that boundary is
non-negotiable.

---

## 7. The Db layer: SQLite, WAL, pools, and transactions

A few things that look unusual if you haven't worked with SQLite
before, and why they're done this way:

**WAL mode, not the SQLite default.** `Db.Pool.createPool` sets
`PRAGMA journal_mode = WAL` once, on a single borrowed connection,
before the pool hands out any others. In WAL mode, readers are never
blocked by an active writer — relevant here because multiple browser
tabs/HTMX requests can genuinely overlap even though SQLite itself is
always single-writer underneath. The trade-off: WAL mode leaves
`.db-wal` and `.db-shm` sidecar files next to the main `.db` file while
the app is running — **never copy or delete the `.db` file alone while
those exist**; see `docs/RUNBOOK.md` for the exact backup/restore
procedure that handles this correctly.

**Two different kinds of transaction, used on purpose.** `Db.Tx`
exposes two wrappers, not SQLite's bare `withTransaction`:

- `withImmediateTransaction` (`BEGIN IMMEDIATE`) — for every write.
  SQLite's *default* `BEGIN DEFERRED` only takes a read lock up front
  and discovers it needs the write lock the moment the first `INSERT`
  actually runs — which can produce a late `SQLITE_BUSY` failure deep
  inside a multi-statement write. `BEGIN IMMEDIATE` takes the write
  lock immediately, so a would-be conflict fails fast and clearly,
  right at the start.
- `withReadSnapshot` (`BEGIN DEFERRED`) — for a page render that reads
  several tables and needs them to be *mutually consistent* (e.g. "the
  budget page's accounts, categories, and transactions must all
  reflect the same point in time," not three separately-fetched
  queries each possibly interleaved with someone else's write).

**Migrations are plain, numbered, hand-written `.sql` files** —
`migrations/0001_initial.sql`, `migrations/0002_...sql`, and so on.
`Db.Migrations.runMigrations` applies whatever hasn't run yet,
tracked in a `schema_migrations` table, automatically on every
startup — there's no separate "seed the database" step to remember.
They're installed via Cabal `data-files` (the same mechanism
`static/*.css`/`static/*.js` use) and located at runtime through the
generated `Paths_bucktracker` module, which is why `migrations/*.sql`
and `static/*.{css,js}` both appear in `package.yaml`'s `data-files`
list rather than being read as plain relative paths.

**A migration never gets edited once it's merged.** If a schema needs
to change further, that's always a *new*, higher-numbered file — the
same discipline as a `git` history: you don't rewrite the past, you
add to it. (And because an existing database might already be
mid-upgrade when a new migration ships, `Db.Pool.createPool`
automatically takes a verified `backups/pre-migration-*.db` snapshot
*before* applying any pending migration to an already-initialized
database — see `docs/RUNBOOK.md` §2.)

**The smallest real example to read first:** `src/Db/Assignment.hs` is
~40 lines and shows the whole pattern — a `FromRow` instance, a plain
`SELECT`, and an "upsert" via SQLite's
`INSERT ... ON CONFLICT ... DO UPDATE`:

```haskell
setAssignment :: Connection -> CategoryId -> YearMonth -> Cents -> IO ()
setAssignment conn cid ym amount =
  execute conn
    "INSERT INTO assignments (category_id, year, month, amount) VALUES (?, ?, ?, ?) \
    \ON CONFLICT (category_id, year, month) DO UPDATE SET amount = excluded.amount"
    (cid, ymYear ym, ymMonth ym, amount)
```

Once this one makes sense, `src/Db/Transaction.hs` (the biggest `Db`
module, handling inserts/updates/deletes/reconciliation for all three
kinds of `Categorization`) is just more of the same pattern, repeated
with more cases.

---

## 8. The frontend: server-rendered HTML with no build step

There is no `npm install`, no bundler, no JSX, and no client-side
router anywhere in this project. The server renders real HTML; HTMX
makes clicking feel instant by swapping fragments instead of reloading
the page; Alpine handles the handful of things that genuinely need to
happen *before* a server round-trip could ever feel instant.

**Three vendored libraries, checked into `static/`, never a CDN:**
Pico CSS (semantic-HTML styling — target `<table>`, `<form>`,
`<header>` directly, no utility-class soup), HTMX (the fragment-swap
behavior), and the `@alpinejs/csp` build of Alpine (a Content-Security-
Policy–safe build that can't `eval` arbitrary inline JS expressions —
see below). All three, plus our own `static/app.js` and
`static/app.css`, are served at `/static/*`, work completely offline,
and need no network access at all once `stack build` has run once.

**The one Alpine rule that matters, and why.** The page sets
`script-src 'self'; style-src 'self'` in its Content-Security-Policy —
no inline scripts, no inline `<style>` or `style="..."` attributes
(HTMX's boot-time indicator style injection is disabled via
`<meta name="htmx-config">` and supplied in `static/app.css` instead),
and (because of the CSP Alpine build) no `eval`'d expressions either. That means an `x-data="..."` attribute can **never** contain a
dynamically interpolated server value — `x-data="{ value: '<%=
someUserInput %>' }"` is exactly the kind of thing a CSP is designed to
make impossible, and also exactly the kind of thing that's tempting to
write if you don't know the rule going in. Instead, every Alpine
component takes **no arguments at all** in its `x-data="..."` call,
and reads whatever server-rendered starting value it needs off a
`data-*` attribute:

```html
<!-- Wrong: never do this -->
<div x-data="{ value: '50.00' }">

<!-- Right: a fixed call, server data via data-* -->
<div x-data="inlineAssign()" data-initial-value="50.00">
```

```javascript
// static/app.js
Alpine.data('inlineAssign', () => ({
  value: '',
  init() {
    this.value = this.$el.dataset.initialValue;
  },
  // ...
}));
```

The three real Alpine components in this codebase —
`inlineAssign` (the Budget page's click-to-edit "Assigned" cell),
`splitEditor` (add/remove split lines, with a live "Unallocated: €X"
preview), and `reconcileCalc` (a live "Cleared − Statement =
Difference" preview) — all follow this exact shape, and all three are
strictly previews: the actual persisted numbers are still computed
server-side, independently, from whatever the form actually submits.
If you're adding a fourth, copy one of these three rather than
starting from Alpine's own docs — the vanilla Alpine examples out
there assume the non-CSP build and inline object literals, which won't
work here.

**Progressive enhancement, not a hard JS dependency.** Every mutating
`<form>` has a real `method="post" action="..."` in addition to its
`hx-post`, so if HTMX fails to load, is blocked, or JS is off
entirely, the form still works as an ordinary page navigation — it
just gets a full page back (via `Api.Html.pageOrFragment`) instead of
a swapped fragment. Nothing in this app is HTMX-or-nothing.

---

## 9. How we work

Bucktracker is built through a three-role collaboration loop, and
understanding it will save you from being confused the first time you
see a change show up in `docs/` or `ARCHITECTURE.md` that wasn't made
through the usual code-review path.

| Role | Actor | Owns |
|---|---|---|
| **Product Owner** | Justin | Product vision, scope, UX priorities, and final sign-off on each milestone. |
| **Architect** | Carbon / Gemini (`GEMINI.md`) | All Markdown specs (`docs/**`), adversarial audits, `ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, `README.md`, `.github/workflows/*`, and synthetic test fixtures (`test/fixtures/*`). Never touches `.hs`, `.js`, `.css`, or build manifests. |
| **Developer** | Claude (`CLAUDE.md`) | Executable code (`src/**`, `app/**`), SQL migrations, tests (`test/**/*.hs`), vendored/local static assets (`static/**`), and build manifests (`package.yaml`, `stack.yaml`). Never touches Markdown docs unless a prompt *explicitly* asks it to for that specific task. |

This is a strict **file-ownership firewall**, not a suggestion — it
exists to avoid duplicated token spend, avoid two concurrent sessions
colliding on the same files, and make sure every line of code gets
reviewed by something that didn't write it.

**The milestone loop** a feature actually goes through:

```
  1. Spec        Architect + PO lock down an engineering spec
                 (docs/phases/*) and any fixtures (test/fixtures/*)
       |
       v
  2. Build       Developer implements code + tests, in atomic commits,
                 running `stack test --fast` once per completed step
       |
       v
  3. Audit       Architect runs an adversarial review (docs/reviews/*)
                 -> Developer resolves the resulting AUDIT-NN tickets
       |
       v
  4. Docs/Gate   Architect updates ARCHITECTURE.md, DECISIONS.md,
                 CHANGELOG.md, and docs/handoffs/*
       |
       v
  5. Sign-Off    Product Owner decides Go / No-Go, advances to the
                 next Track
```

**What that means day to day, concretely:**

- A **spec** in `docs/phases/` (e.g. `track-b-spec.md`,
  `track-c-abn-amro-import-spec.md`) locks down exact type signatures,
  SQL/pragma rules, edge cases, and the QuickCheck properties a Track
  needs to satisfy *before* implementation starts — the goal is that
  the Developer can write code in a single pass without exploratory
  redesign.
- An **audit** in `docs/reviews/` (e.g.
  `2026-11-27-post-track-a-audit.md`) is a point-in-time, read-only,
  adversarial pass over committed code, hunting specifically for
  invariant bypasses, `Int64` boundary traps, SQLite race conditions,
  and CSP/XSS/CSRF gaps — its output is a numbered list of concrete
  `AUDIT-NN` tickets with exact `file:line` locations, which is why
  you'll see `AUDIT-01`, `AUDIT-08`, etc. referenced directly in code
  comments throughout `src/` — they're not decorative, they're a
  pointer back to the exact finding that motivated that line.
- A **handoff** in `docs/handoffs/` (using `TEMPLATE.md`) is the
  closing note for a Track: what shipped, what tests passed, what's
  deliberately left open.

**Token/execution discipline that shapes how commits look:** reads are
targeted to the files a spec/ticket actually names (not a sweep of the
whole repo to "get oriented" every time); a full step or ticket batch
gets implemented *before* running the test suite once, with
`stack test --fast --test-arguments="--format=progress"` as the
default (switching to `--format=specdoc` or `-m "<pattern>"` only when
actively diagnosing a failure); commits land atomically per completed
step; and the Developer never runs `stack build` on its own before
`stack test`, since `stack test` already builds the library, the
executable, and the tests in one pass.

**The source of truth is always the code, never the doc.** `DECISIONS.md`
§8 is a running backlog of findings from an external review — some of
those items are already fixed in the code even though the backlog
entry hasn't been struck through yet; a few genuinely are still open.
Before you rely on anything a doc says is "still true," grep the
actual source for the function or behavior it's describing. This
project's docs are kept unusually close to the code (that's the whole
point of the Architect role), but "unusually close" is not "always
perfectly current" — treat every doc, including this one, as a map,
and the code as the territory.

---

## 10. Testing philosophy, and how to run things

**`Domain/` is tested with property-based tests, not examples, because
the thing being guaranteed is a law, not a single input/output pair.**
`test/Domain/BudgetSpec.hs` doesn't just check "€200 assigned, €150
spent gives €50 available" — it checks, for *every* `CategoryMonth`
QuickCheck can generate:

```haskell
it "never loses or creates money: carry <> rtaAdjustment == available" $
  property $ \cm ->
    let r = rolloverCategoryMonth cm
    in rolloverCarry r <> rolloverRtaAdjustment r == available cm
```

If that property ever fails, QuickCheck doesn't just tell you *that*
it failed — it shrinks the failing input down to the smallest
`CategoryMonth` that still reproduces it, which is usually far more
useful for debugging than a single worked example would have been.

**The generators matter as much as the properties.**
`test/Domain/Gen.hs` is worth reading on its own: `genCents` is
deliberately *weighted* toward `zeroCents` and the `±1` cent boundary
rather than sampling uniformly across the whole `Int64` range, because
those are exactly the values most likely to expose an off-by-one in
rounding or rollover arithmetic — a uniform generator would spend most
of its budget on large, boring numbers that never stress the
interesting edge. `genWorld`/`genMultiMonthWorld` build whole
internally-consistent ledgers (accounts + categories + assignments +
transactions, every reference valid) so the ledger-wide invariant
(`budgetBalancesAccounts`) can be checked against something that looks
like real data, not an arbitrary disconnected transaction.

**`Db/` tests get a fresh in-memory SQLite connection per test,
migrations run against it each time.** Slightly more overhead than
sharing one connection across a test file, but it means no test can
possibly leak state into another — full isolation, deliberately traded
for a small amount of speed.

**`Api/` tests use `hspec-wai` against the exact same middleware stack
the real server runs** (`Api.application`, not a bypassed test-only
variant), so a `test/Api/SecuritySpec.hs` failure is a genuine
regression in what a real HTTP client would experience, not a gap
between test and production configuration.

**Running things:**

```sh
stack test --fast --test-arguments="--format=progress"      # the normal way
stack test --fast --ghc-options="-Werror"                   # exactly what CI runs
hlint src app test                                          # CI lint gate (HLint 3.10, fail-on: warning)
stack test --fast --test-arguments="--format=specdoc"       # readable output, while debugging
stack test --fast --test-arguments='-m "rolloverCategoryMonth"'  # one describe/it block
```

Never run a bare `stack build` before `stack test` — `stack test`
already builds the library, the executable, and the test suite in one
pass, so a separate build step is pure wasted time.

---

## 11. Your first week: a concrete plan

A reading list alone won't make this codebase feel familiar — you need
to have *run* it and *broken something on purpose* at least once. In
order:

1. **Read [Section 1](#1-what-bucktracker-is-and-the-mental-model-you-need-first)
   again**, out loud if it helps, until the Ready-to-Assign/rollover
   example makes sense without re-reading it.

2. **Run it, and budget a fake month by hand.** `stack run` (point
   `BUCKTRACKER_DB_PATH` at a scratch file first — see
   `docs/RUNBOOK.md` §4, "Running an Isolated Scratch / Demo Ledger" —
   so you're never at risk of touching real data). Create a Checking
   account, add an opening-balance inflow, create a couple of category
   groups and categories, assign money to them, record a few
   transactions including a split and a transfer, and **deliberately
   overspend one category on purpose.** Then change the viewed month
   forward one and watch what the Budget page does to that overspent
   category and to Ready to Assign. This single exercise will make
   [Section 1](#1-what-bucktracker-is-and-the-mental-model-you-need-first)
   permanently intuitive in a way reading never will.

3. **Read `ARCHITECTURE.md` end to end once**, specifically its
   "Request lifecycle" and "The Money Engine" sections (this guide's
   Sections 3 and 1 are the teaching versions of those two). Then
   bookmark its "Where do I change X?" table — you will come back to
   it constantly.

4. **Read the five files in the order given in
   [Section 4](#4-a-tour-of-every-directory)**: `Domain/Types.hs` →
   `Domain/Transaction.hs` → `Domain/Budget.hs` → `Db/Assignment.hs` →
   `Api/Budget.hs`. That's one complete vertical slice, small modules
   first.

5. **Pick one row out of `ARCHITECTURE.md`'s "Where do I change X?"
   table and actually go open every file it names**, even though
   you're not changing anything yet. Treat it as a scavenger hunt. Do
   this for two or three rows that sound interesting to you
   specifically — the table is deliberately organized by *task*, not
   by file, so it's a good way to see how one feature's code is spread
   across `Domain`/`Db`/`Api` in practice.

6. **Run the full test suite, then open and read
   `test/Domain/BudgetSpec.hs` and `test/Domain/Gen.hs` in full.** Pay
   attention to the properties' *names* (`"never loses or creates
   money"`, `"carry is never negative"`) — they're written as plain-
   English statements of the invariant on purpose, readable without
   the surrounding Haskell.

7. **Read `DECISIONS.md` once, start to finish, skimming the sections
   that don't interest you yet.** It's the only place that explains
   *why* — the code and `ARCHITECTURE.md` only tell you *what* and
   *how*.

8. **Grep for one `AUDIT-NN` reference you find interesting** (e.g.
   `AUDIT-08`) across `src/` and `docs/reviews/` — read the original
   finding in the review file, then read every line of code it
   touched. This is the fastest way to understand how seriously
   "defense in depth" is taken here: you'll usually find the same rule
   enforced at two or three different layers (a parser rejecting it,
   `Domain` rejecting it again, `Db` rejecting it a third time) rather
   than trusted to be caught exactly once.

By the end of this list you will have touched every layer, run the
app, broken the budget math on purpose and watched it recover
correctly, and read the reasoning behind the two or three decisions
you're most likely to bump into early. That's the whole goal.

---

## 12. Where we are, and where we're going

**Shipped (`v0.1.1`, current `main`):**

- **Phase 1 (MVP):** Accounts (on-budget & tracking), two-level
  categories, manual transactions (splits, transfers, inflows), the
  full monthly budget engine with rollover/overspending reset,
  reconciliation, and a Lucid+HTMX UI for all of it.
- **Track A — Frontend & UX foundation:** vendored zero-build-step
  static assets, Pico CSS, the three Alpine micro-interactions
  described in [Section 8](#8-the-frontend-server-rendered-html-with-no-build-step),
  inline `/budget` editing, archive/unarchive with guards, first-run
  onboarding prompts.
- **Track B — Hardening (the `v0.1.0` release gate):** the full
  security middleware stack ([Section 3](#3-the-three-layer-architecture-walked-through-one-click-at-a-time)),
  SQLite WAL concurrency + online backups + `--integrity-check`/
  `--backup` CLI flags, and a zero-warning `-Werror` CI pipeline.
- **`v0.1.1` UI & UX polish:** horizontal month navigation, dark-mode-
  aware banners, compact per-row actions, unframed `Edit >` buttons,
  and the `:has()`-based inline edit sub-row.
- **Track C — ABN AMRO bank statement import (`/import`):** pure
  `CAMT.053` (ISO 20022 XML) and ABN AMRO `.TAB`/`.TXT` parsers
  (`Domain.Import.*`), window-invariant SHA-256 `ImportHash`
  deduplication, optional `accounts.iban` matching (`0003_account_iban.sql`),
  stateless preview → atomic batch commit (`Db.Import.commitImportBatch`),
  multipart CSRF verification, and CSP-safe `applyToSamePayee` fill-down
  (`79c8bc9`, `d005635`).
- **Track D — Reporting (`/reports`):** zero-JS, inline-SVG Net-Worth,
  Monthly Spending, and Cash-Flow views (`Domain.Report`, `Api.Svg`,
  `Api.Reports`, `Api.Money.basisPointsToPercentText`), strict integer
  `BasisPoints` largest-remainder math, Historical Truth preservation for
  archived accounts, single-snapshot DB reads, and zero-inline-style CSP
  compliance (`8395816`).
- **Track E — Recurring obligations & sinking funds (`/recurring`):**
  targets each recurring item's *natural* budget category (Netflix
  under Entertainment, rent under Housing — never a catch-all
  "Subscriptions" group) with an orthogonal `is_fixed_obligation` flag
  separating non-negotiable bills from cancellable subscriptions,
  cycle-exact `splitEvenly` sinking-fund accruals, pooled ceiling
  monthly baselines, `StatusPaid`/`StatusFunded`/`StatusDue` evaluation,
  and an atomic, idempotent one-click "Fund Recurring" action writing
  standard `assignments` rows (`311b299`).
- **Record Encapsulation (`AUDIT-16`..`AUDIT-19`) & Post-Track-E 3-Wave Hardening (`AUDIT-20`..`AUDIT-35`):**
  sealed all invariant-guarded domain entities (plus `PositiveCents`,
  `DayOfMonth`, `MonthOfYear`, `Iban`, `NonEmptyName`, algebraic
  `RecurringSchedule`, `RecurringRuleDraft`, and `[1900, 2200]`-clamped
  `dayToYearMonth`) with read-only `GHC.Records.HasField` instances and
  `OverloadedRecordDot` (`NoFieldSelectors`), added `Domain.Parse`/
  `Domain.Money` overflow-safe parsers, hardened `Db.Tx` (`safe-exceptions`
  `tryAny`, `COMMIT` rollback protection, `withImmediateTransactionE`,
  `ReadTx`/`WriteTx`), split `Db.Transaction` into `Row`/`Query`/`Write`/
  `Edit` with in-transaction entity checks, eliminated silent
  `/import/commit` row drops, added `Vault`-cached single-parse multipart
  handling + `Web.Cookie.parseCookies` + Warp error sanitization, isolated
  `--integrity-check`/`--backup` via `openExistingForMaintenance` +
  `--init-db` (`9e1b1da`, `10ce552`), decomposed every `Api.*` page into
  `Api.View.*` partials backed by `Api.Error`, `Api.Form`,
  `Api.View.Common`, `Db.Budget.loadBudgetHistory`, flat `ExceptT`
  validators, typed `Capture` IDs, and repository-wide `.hlint.yaml`
  enforcement (`51ac37e`), hardened `Camt053`/`Domain.Report` totality
  with zero `Map.!`, sped up `rolloverMonths`/`buildNetWorthSeries`/
  `buildAccountSnapshots`/scoped `fetchLinesGrouped`, added `0005`
  trigger-based schema check constraints, added `async` WAL concurrency/
  importer PBT/XSS tests, and united category archiving atomically in
  `Db.Budget.archiveCategoryIfClean` (`520` tests, `e9dc06a`).
- **Storage Decoupling Level 1 (`DECOUPLE-01`..`DECOUPLE-03`):** hid
  `Database.SQLite.Simple.Connection` behind opaque `Db.Handle`
  (`DbPool`/`DbConn`), moved every handler-level `withReadSnapshot` block
  into `Db.*` snapshot loaders, replaced `appDbPath`/`appBackupLock` on
  `AppEnv` with `appCreateBackup :: Maybe (IO (Either Text FilePath))`
  via `Db.Backup.mkSerializedBackupAction` (running strictly outside
  `withConn`), and locked down `.hlint.yaml` against SQLite/`Db.Tx`/
  `unwrapDbConn` imports outside `Db.*` (`80f6bff`, `6ee49f4`).
- **MTL `Has*` `ReaderT` / `ExceptT` Pattern (Option B, `MTL-01`..`03`):**
  added `HasCsrfToken`, `HasCreateBackup`, `HasDbConn`, `ConnEnv` / `ConnM`
  / `ActionM`, `db` / `dbE`, `withConnEnv`, `runConnMutation`,
  `MonadIO`-polymorphic `localToday` / `resolveViewedMonth`, and shared
  `Api.Form.hoistDb` (`MonadError`-generalized `hoistMaybe` /
  `hoistEither` / `ensure`), eliminating all duplicated `runMutation` /
  `hoistDb` helpers and avoidable `liftIO` / `conn` / `csrf` threading
  across `Api.*` while keeping `src/Db/*` concrete `IO` (`532` tests,
  `46ba92f`).
- **Track UX — UX Cohesion, Ergonomics & Happy-Flow Polish (`Steps UX-1`..`UX-6`):**
  consolidated top `<nav>` + `Tools` disclosure, persistent
  `<aside id="accounts-strip">` with OOB HTMX updates and inline
  Reconcile, global `+ Transaction` `<dialog>`/`n`, `/budget` inline
  group/category CRUD (`0006_ux_ordering_and_reconciled_at.sql`), Payday
  Allocation loop (Inflow CTA + `Copy Last Month` + `Fund Recurring` +
  sticky `.rta-bar`), Daily Check-In triage pills (`triage-uncleared`/
  `triage-overspent`/`triage-rta`), clickable `/budget` Activity links,
  contextual overspending nudge + pure `planMoveMoney` + atomic
  `POST /budget/move`, `:root` CSS design tokens/pills/sticky headers/
  progressive `.row-actions`, Checking-first defaults, and CSP-safe
  `payeeCategoryMemory` (`localStorage`) (`632` tests, `0` warnings
  under `-Werror`, `0` HLint hints; merged through `88d4e9f`/`768b8e5`).

- **Codebase Modernization (`MOD-1`..`MOD-4`):** GHC 9.10 extensions,
  algebraic `Domain` (`groups`/`torsor`, `IdMap`, packed `YearMonth`),
  two-tier `ReadTx`/`WriteTx` `Db` (`CorruptRow` fix, `Db.Sql`), typed
  `Api.Import` (`VaultMultipart`) + `NamedRoutes` + `*PageView`,
  `Idiomorph` morphing, `AssetManifest` + `gzip`, `esbuild` +
  `lightningcss` TypeScript/CSS pipeline + `static/frontend.sha256`
  staleness gate, native `popover="auto"` menus, and `⌘K` command
  palette (`703` tests).
- **Profiling & 10-Year Stress Benchmarks:** `-eventlog`,
  `Infra.Trace.withSpanIO`, `BUCKTRACKER_SQL_TRACE_MS`, `QueryPlanSpec`,
  and deterministic `1y`/`5y`/`10y` (`50k` txs) `tasty-bench` +
  `http (gzip)` untouched baseline (`719` tests, `14/14` bench).
- **Track F — Future Projections & Saved Scenarios (`/forecast`):** pure
  `Domain.Projection` scenario engine (`3m..24m` runway & `5y..20y`
  compounding in integer `BasisPoints`), `0007_forecast_scenarios.sql` +
  `Db.Forecast` (`ForecastSnapshot`, atomic clone), `Api.Forecast` +
  `Api.Svg.continuationChart` (`848` tests).
- **Track G — Daily-Driver Polish (`/transactions`, `/import`, `/budget`, `/export`):**
  multi-facet global `/transactions` search + pagination (`TG1-01`),
  persistent `payee_rules` (`0008_payee_rules.sql`, `TG2-01`..`02`),
  *Cover Overspent* / *Overwrite* quick-budget helpers, Generic EU &
  YNAB CSV importers + CAMT.053 (`TG4-01`..`02`), and formula-safe
  `/export/ledger.{csv,json}` (`1,010` tests).
- **Track 6 — User Settings, Rollover Algebra, Goals & Credit-Card Envelopes (`Steps SET-1`..`SET-4`):**
  `/settings` theme/accent/density/`nl-NL` locale (`0009`), configurable
  Jordan-split rollover (`0010`, `ALG-1`), category targets/goals +
  *"Fund Underfunded"* (`0011`, `GOAL-1`), `CreditCard` payment
  envelopes (`0012`) integrated directly inside `rolloverMonthsWith`,
  and Dutch *Spaarpotjes* parity (`1,175` passing tests).
- **Track 7 (`T7-1` + `T7-2`) & Hardening Wave 4 (`AUDIT-36`–`AUDIT-40`):**
  lossless `Domain.Archive.{Types,Codec,Verify}` (`LedgerArchiveV1`,
  SHA-256 checksum, `validateAndVerifyArchive` over zero-dep `Validation`),
  `Db.Archive`, `Db.Maintenance` (`PRAGMA secure_delete = ON` + `VACUUM`),
  CLI & web `/export` portability + GDPR erase UI, `MaintenanceMode` +
  `PRAGMA foreign_keys = ON`, `GHC2024` + `.hlint.yaml` sync, bounded
  `YearMonth` shifts + `quickcheck-classes-base` law suite (`torsor`/
  `envparse`/`transformers` pruned), `Domain.Codec` (`TextEnum` 0-arity CAF
  + `AsPositiveId`), $O(N \log N)$ first-key-wins `resolveCommitBatch`,
  `ReadTx`/`WriteTx` + 4-query bulk `Db.Forecast` + atomic `/budget` batches
  + `HasAppEnv`, named `*Fields` reconstruction, pointwise `IdMap` /
  `MonoidalMap`, and structured `AppError` in `ActionM` (`1,371` passing tests).

- **Track 8 — Canonical SQLite v1 Schema Squash (`migrations/0001_initial.sql`):**
  folded `0001..0012` into one `STRICT` / `WITHOUT ROWID` / native-`CHECK`
  baseline schema aligned 1:1 with `Domain.Codec.TextEnum`, added
  `PRAGMA cache_size = -16000` + `PRAGMA optimize`, `--reset-db --yes-i-am-sure`,
  and verified zero `USE TEMP B-TREE` / covering-index plans (`1,407`
  passing tests; ready for real personal ledger import).

- **Track 9 — Content-Negotiated JSON, `/api/v1` Plugin API, Signed Webhooks & `--mcp`:**
  shipped `PageResponse a` (`ToHtml` + `ToJSON` omitting `csrf`, `422` `UVerb`
  over `AppError`), scoped `bt_pat_` Bearer PATs, OpenAPI 3.0, `/api/v1/*`,
  `/settings/tokens`, `bucktracker-exe --mcp` (stdio JSON-RPC with
  `--allow-writes` gate), and outgoing HMAC-SHA256 signed webhooks
  (`Domain.Webhook`, `Db.Webhook`, `Infra.Webhook` bounded `TBQueue` +
  `withAsync` worker with `redirectCount = 0` SSRF protection, and
  `/settings/webhooks`, `1,528` passing tests; followed by `AccountKind`
  plain-ADT refactor to `1,535` tests).

- **Hardening Wave 5 (`AUDIT-41`–`AUDIT-48` Complete — `1,817` tests):**
  aligned `/forecast` & MCP rollover policies, closed 7 Archive verifier
  holes + SQLite `ARCH-1` `ioProperty`, made `--mcp` / `/api/v1` / IBAN /
  maintenance / webhooks crash-proof, closed all QuickCheck law gaps +
  upgraded `Domain.Gen` + universal `Db.Exec` SQL tracing + hot-path perf
  (`parseCsvRows` & `?q=Transfer`), unified all four write/query surfaces
  behind `App.LedgerService` + pure `Domain.EnvelopeEvents` with verified
  1-snapshot writes, `EnvelopeLowEvent`, and complete OpenAPI 3.0, unified
  `Db.Error.CorruptDatabaseRow` (zero orphan `FromRow`s) + total HTTP
  error-status mapping (`404`/`409`/`422`, zero `200` error responses),
  hardened views with pure `PostWriteNudge`/`TriageSummary`, explicit
  `GroupRole` (`migrations/0003_category_group_role.sql`), redacted
  `OneTimeSecret`, sum-typed view flags, full `nl-NL` display formatting,
  Lighthouse A11y `96 -> 100`, completed full `ReadTx`/`WriteTx`
  capability lockdown (`Db.Pool`, `Db.Sql` `WriteTx` runners, atomic
  `Db.Transaction.Edit`, 1-snapshot `GET` pages), sealed all 11 entity
  IDs + `TransferLeg` + `PayeeText`/`BoundedDay`/`Sha256Hex`/`WebhookUrl`/
  `PayeePattern`/`ObligationKind`, locked `Domain.Internal.Reconstruct`
  and all capability boundaries permanently in `.hlint.yaml`, and added
  an 11-command stateful QuickCheck SQLite fuzzer (`LedgerStateMachineSpec`,
  `1,817` passing tests, `0` HLint hints).

**Planned next, in order:**

- **Post-Wave-5 Polish & Hygiene:** Desktop UX & toolbar polish (starting
  with the lean `HtmlT (Reader RenderCtx) ()` view seam) and Haddock
  warning cleanup + `-Winvalid-haddock` gate (see
  [`docs/ROADMAP.md`](../ROADMAP.md)).

- **Storage Decoupling Level 2 (`DECOUPLE-04`..`DECOUPLE-08` — Postgres
  & Multi-User Seam):** replace direct `Db.*` calls in `Api.*` with a
  request-scoped `Store.Ledger.LedgerStore` record-of-functions handle
  and `MaintenanceOps`, isolating SQLite under `Db.Sqlite` after Track
  G completes. Spec:
  [`storage-decoupling-level2-spec.md`](../phases/storage-decoupling-level2-spec.md).
- **Track H — Browser E2E, Accessibility, Observability & Container Ops.**
  Headless Playwright E2E smoke tests in CI, HTMX focus/`aria-live`
  polish, structured zero-PII JSON `Logger`, `SIGTERM`/`GET /healthz`,
  and Stage 1 Ubuntu + Docker Compose + Caddy packaging. Spec:
  [`track-h-e2e-a11y-ops-spec.md`](../phases/track-h-e2e-a11y-ops-spec.md).
- **Track I — PostgreSQL (`hasql`), Multi-User Auth & Public SaaS.**
  Explicit-SQL `hasql` backend with composite-FK tenant isolation,
  Google OIDC + Argon2id accounts over unified sessions + per-session
  CSRF, transactional email handle, rate limits, GDPR export/delete,
  and Stage 3 SaaS Compose. Spec:
  [`track-i-postgres-multiuser-saas-spec.md`](../phases/track-i-postgres-multiuser-saas-spec.md).

**Deliberately out of scope for now** (and why): multi-currency (EUR
only — a `Currency` field would be real work with zero current demand
from the single user this app serves), multi-user/auth (this is a
personal tool, not a product), and a mobile app (the server-rendered
UI already works fine on a phone browser; a native app would be a
second UI to keep in sync with no corresponding new capability).

If you want the full, unabridged version of any of the above —
including the backlog of smaller known rough edges this project
tracks openly rather than hiding (`DECISIONS.md` §8's `M-`/`L-`
items) — that's exactly what `DECISIONS.md` and `docs/phases/*` are
for. This guide tells you *that* they exist and roughly what's in
them; it deliberately doesn't try to be a second copy of their detail,
because a second copy is a second thing that can go stale.

---

## 13. Document map

| You want to... | Read |
|---|---|
| Get the big picture before touching code | This guide, start to finish |
| Understand *how* the system works right now, precisely, with exact file:line pointers | [`ARCHITECTURE.md`](../../ARCHITECTURE.md) — especially "Where do I change X?" |
| Understand *why* a choice was made | [`DECISIONS.md`](../../DECISIONS.md) |
| Know the coding standards and the Developer's file ownership | [`CLAUDE.md`](../../CLAUDE.md) |
| Know the Architect's file ownership and operating cadence | [`GEMINI.md`](../../GEMINI.md) |
| See the ordered execution queue & track dependencies | [`docs/ROADMAP.md`](../ROADMAP.md) |
| See the governance workflow and a map of everything else in `docs/` | [`docs/README.md`](../README.md) |
| Back up, restore, or sanity-check the database | [`docs/RUNBOOK.md`](../RUNBOOK.md) |
| See what's planned for an upcoming Track in full engineering detail | [`docs/phases/`](../phases/) |
| See a point-in-time adversarial audit and its resolved tickets | [`docs/reviews/`](../reviews/) |
| See what shipped at the end of a Track, and what was deliberately left open | [`docs/handoffs/`](../handoffs/) |
| Get the quickstart commands and config table | [`README.md`](../../README.md) |

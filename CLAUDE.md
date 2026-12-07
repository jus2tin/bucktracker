# Project: Bucktracker
Personal zero-based / envelope budget and money tracker (YNAB alternative) built in Haskell with Servant.

## Language
This is an English-language project: code, identifiers, comments, commit messages, and PR descriptions are all written in English, regardless of what language the conversation driving the work happens to be in.

## Two-Model File-Ownership Firewall (Strict)

Bucktracker uses an explicit two-model workflow: **Claude (Developer)** writes all executable code, tests, static assets, and build manifests; **Carbon / Gemini (Architect — see `GEMINI.md`)** owns all Markdown specifications, audits, architecture/decision docs, release notes, CI workflows, and synthetic fixtures.

### Claude's Owned Paths
- `src/**` — Domain, Database, API, and Config Haskell modules.
- `app/**` — Executable entry point (`app/Main.hs`).
- `migrations/*.sql` — Numbered SQLite schema migrations.
- `test/**/*.hs` — All `hspec` / `QuickCheck` specs (`*Spec.hs`), test harnesses (`Setup.hs`), and generators (`Gen.hs`).
- `static/**` — Vendored and local `.css` / `.js` assets (`app.js`, `app.css`, `pico.min.css`, `htmx.min.js`, `alpine-csp.min.js`).
- `package.yaml` (plus hpack-generated `bucktracker.cabal`) and `stack.yaml`. *(Whenever you add or remove a language extension in `package.yaml`, flag `.hlint.yaml`'s `arguments:` list in your status update so Carbon keeps HLint's parser extensions in sync.)*

### Forbidden Paths (Hands Off Unless Explicitly Prompted)
- **Do NOT create or edit Markdown documentation or Architect CI/lint config:** `docs/**`, `CHANGELOG.md`, `DECISIONS.md`, `ARCHITECTURE.md`, `README.md`, `GEMINI.md`, `.github/workflows/*`, or `.hlint.yaml` unless a prompt explicitly asks you to.
- Carbon updates `ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, and `docs/handoffs/*` after your commits. Read `docs/phases/*` (specs), `docs/reviews/*` (audit tickets), `ARCHITECTURE.md`, and `DECISIONS.md` as read-only inputs.

## Tech Stack & Libraries
- **Build tool:** Stack, resolver `lts-24.68` (GHC 9.10.3).
- **Web framework:** Servant (`servant-server`, `warp`).
- **Database:** SQLite via `sqlite-simple` — hand-written, numbered `.sql` migrations and explicit `FromRow`/`ToRow` instances. No `persistent`/`beam`/`selda`, no TemplateHaskell.
- **JSON:** `aeson` (use `Generic` + `DerivingVia` or explicit instances, no `TemplateHaskell`).
- **Record Access & Encapsulation (`OverloadedRecordDot`):** Built into GHC 9.10 (zero extra dependencies, zero TemplateHaskell). Enable `OverloadedRecordDot` in `default-extensions`, and use module-local `{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}` in `Domain.*` to eliminate prefix-soup accessors while keeping TemplateHaskell strictly forbidden across the repo.
- **Frontend:** Servant + Lucid + HTMX + Pico CSS + Alpine.js (`@alpinejs/csp`). Server-rendered semantic HTML with locally vendored static assets (`static/`, served via `/static/*`), no npm/JS build step. Alpine.js is strictly for ephemeral local UI micro-interactions (integer-cents previews, dynamic split rows, inline-edit/drawer toggles, shortcuts) — never persistent state, never dynamic string interpolation inside `x-*` attributes (use `data-*` attributes instead), and never floating-point currency math (see `DECISIONS.md` §12).
- **Auth:** No auth in v0.1 (binds to `127.0.0.1` loopback only). Handlers run in `ReaderT AppEnv Handler` (via `hoistServer`) so they're testable without a running server.
- **Config:** Env vars. Defaults: port `8080`, SQLite path `%APPDATA%\bucktracker\bucktracker.db` on Windows (XDG data dir elsewhere).
- **Text & Time:** Always `Data.Text` (strict) and `Data.Time` (`UTCTime` / `Day`). No `String` except at the edges for CLI/config.

## Architecture & Directory Structure
- `app/Main.hs`: Entry point, loads config, sets up the DB connection pool and starts the Warp server.
- `src/Api/`: Servant API type definitions and route handlers (keep thin, HTTP translation only).
- `src/Domain/`: Pure business logic, domain types, validation and calculations (no `IO` or DB calls).
- `src/Db/`: Database queries and schema definitions.
- `test/`: `hspec` + `QuickCheck` tests (`test/**/*Spec.hs`), plus read-only golden fixtures in `test/fixtures/`.
- `docs/`: Architect-owned specs (`docs/phases/*`), adversarial audit tickets (`docs/reviews/*`), handoffs (`docs/handoffs/*`), and runbook (`docs/RUNBOOK.md`).

## Coding Standards (Strict)
- **Total functions only:** NEVER use `head`, `tail`, `fromJust`, `read`, or `error` in production code. Use pattern matching, `Maybe`, `Either`, or `NonEmpty`.
- **Type safety:** Use `newtype` wrappers for IDs (`AccountId`, `CategoryId`, `CategoryGroupId`, `TransactionId`, `TransferId`) and money amounts (`Cents` as `Int64`, NEVER `Double` or `Float` for currency). Make illegal states unrepresentable wherever possible (e.g. `NonEmpty` for split lines) instead of validating them.
- **Invariant Encapsulation & Record Dot Access:** On smart-constructor-guarded domain types (`mk*`, `validate*`, `unsafeReconstruct*`), NEVER export raw constructors `(..)` or raw record field selectors (exporting field labels leaks unvalidated record-update syntax `r { field = ... }`). Keep internal fields `_`-prefixed and unexported with `NoFieldSelectors`, expose explicit read-only `GHC.Records.HasField` instances (`rule.amount`, `acc.name`, `tx.id`) for invariant-bearing types, and use `DuplicateRecordFields` + `NoFieldSelectors` with unprefixed fields on pure non-invariant DTO, budget-view, report, and import records instead of prefix-soup accessors (`rr*`, `acc*`, `cat*`, `tx*`, etc.).
- **Language extensions:** `language: GHC2021` + `default-extensions`: `OverloadedStrings`, `StrictData`, `DeriveGeneric`, `DataKinds`, `TypeOperators`, `DerivingStrategies`, `DerivingVia`, `DeriveAnyClass`, `OverloadedRecordDot` (in `package.yaml`).
- **Compiler flags:** `-Wall -Wmissing-export-lists -Wunused-packages -Werror` both locally and in CI (zero warnings permitted).
- **Error handling:** Keep `ServantError` strictly in the API layer (`Api.*`, alongside `ExceptT Text IO` for flat form/handler pipelines); in `Domain.*`, return pure `Either DomainError a` (see `src/Domain/Error.hs`) or use pure `ExceptT DomainError Identity` / `MaybeT` (`hoistEither`, `hoistMaybe`) to flatten validation pipelines (and plain total functions where invalid inputs are impossible); in `Db.*`, use `ExceptT DomainError IO` (`withImmediateTransactionE` / `withWriteTxE`) for transactional writes (`D-1A` / `D-2A`).
- **In-code Haddock comments:** Every exported function in `src/Domain/` and `src/Db/` gets a Haddock comment (`-- |`) explaining *why* it exists and any invariant it upholds — not what it does (the type signature + name already say that).
- **Module Size & Comment Discipline:** Keep concepts simple, cohesive, and contained (e.g., views in `Api.View.*`, thin HTTP handlers, flat `ExceptT` validation). Any LOC targets mentioned in tickets (~150–250 LOC) are soft structural guidelines only — **never** trim meaningful "why" comments, invariant rationale, or Haddocks to shorten a file (only drop genuinely redundant or stale prose). Prefer a larger well-commented file over a stripped-down short one; if a well-structured module still runs large, keep the good comments and flag it in your status update as a candidate for a future planned refactor.

## Execution, Build & Token Hygiene
- **Direct spec/ticket execution:** Execute assigned `docs/phases/*` steps and `docs/reviews/*` `AUDIT-NN` tickets directly into atomic commits.
- **Empirical Testing Discipline (Mandatory):**
  - **Red-Green Proof Before Fixes & New Invariants:** For every bug fix or new invariant, write the regression/invariant test *first* against the unpatched code, run `stack test`, and include the actual failing test output in your status report before applying the fix. A test that passes before the fix is invalid and must be rewritten.
  - **Implement Against Spec-First Assertions:** Implement tests directly against the concrete positive and negative test cases defined in `docs/phases/*` (exact inputs, persisted DB state, rendered HTML/DOM hooks, HTTP status/headers, invalid/CSRF/boundary rejections). Never mock the behavior under test, assert only superficial `isRight`/`200` without verifying outcomes, or duplicate implementation logic into the assertion.
  - **Post-Implementation Mutation Spot-Check:** Before declaring a wave complete, run at least one temporary mutation check on a critical invariant (e.g., breaking a ledger check, omitting a CSS/DOM hook, or leaving `static/frontend.sha256` stale), run `stack test` to confirm it fails loudly, revert the mutation cleanly, and report what was checked.
  - **QuickCheck Lawfulness for Non-Derived Type Class Instances:** Every hand-written (non-derived) type class instance with algebraic, bijection, or codec round-trip laws (`Eq`, `Ord`, `Semigroup`, `Monoid`, `Group`, `Abelian`, `Additive`, `Torsor`, `IdKey`, `TextEnum`, `FromHttpApiData`/`ToHttpApiData`, `FromField`/`ToField`, `FromJSON`/`ToJSON`) must have QuickCheck law/round-trip property tests in `test/`. Never commit a new non-derived lawful instance without QuickCheck law coverage.
  - **Optimization PR Gate (`stack test` + `stack bench`):** Any optimization PR must pass full `stack test --fast --ghc-options="-Werror"` (preserving all smart-constructor invariants and exact integer-cent math) AND show a statistically significant win in `stack bench` (using pinned 10k–50k realistic datasets, end-to-end HTTP+Lucid+`gzip` paths, and `nf`/`nfIO` evaluation to prevent GHC dead-code elimination) — never trade correctness or clarity for ~2% noise. Justify every new performance pragma (`INLINE`, `INLINABLE`, `SPECIALIZE`, `UNPACK`) with `-ddump-simpl` (GHC Core) or concrete `tasty-bench` `+RTS -T` allocated-bytes reductions (not wall-clock nanoseconds alone), or omit it.
- **Single-pass test & lint verification (mandatory pre-commit gate):** Before every commit, run `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"` **and** `hlint src/ app/ test/` (zero warnings, matching `.github/workflows/ci.yml`). Never run `stack build` separately beforehand (`stack test` already builds library, executable, and tests). Switch to `--format=specdoc` or `-m "<pattern>"` only when diagnosing a failure.
- **Formatter (optional):** `ormolu --mode inplace src/`.
- **Targeted reads:** Use `offset`/`limit` line ranges on large modules rather than re-reading whole files repeatedly.
- **Concise status updates:** Keep chat responses brief and factual (what changed, test count/status, commit hash, and any architectural change Carbon should reflect in `ARCHITECTURE.md`).
- **Git commits vs. merges/pushes:** Commit your completed steps atomically on the active branch, then stop — Carbon handles post-commit audit, doc sync, merging into `main`, branch cleanup, and `git push` after Product Owner sign-off (unless a prompt explicitly asks you to push).
- **Fresh sessions per Track:** `/compact` or start a fresh session at Track boundaries.

## Domain Rules (Bucktracker)
Summary — full detail and edge cases live in `DECISIONS.md` §3-5.

- All amounts are stored and calculated in whole cents (`Int64`), always EUR.
- **Accounts:** `OnBudget` (Checking/Savings/Cash) vs. `Tracking`. Opening balance = an `Inflow` transaction into Ready to Assign, not a separate field.
- **Categories:** two levels (`CategoryGroup -> Category`), period = calendar month.
- **Month rollover:** a positive category balance carries forward; a negative balance resets to 0 and is deducted from the next month's Ready to Assign.
- **Transactions:** expenses negative / income positive. Every transaction is `Categorized` (one or more categories, via `NonEmpty`), `Inflow` (uncategorized, goes to Ready to Assign), or one half of a `Transfer` (two legs, shared `TransferId`, sum = 0, no category impact).
- **Status:** `Uncleared | Cleared | Reconciled`; reconciliation is a pure comparison, not a separate type.
- **Payee:** free-form `Text` on the transaction in v0.1, no separate table.
- **5 hard invariants** (QuickCheck in `test/Domain/`): see `DECISIONS.md` §5.

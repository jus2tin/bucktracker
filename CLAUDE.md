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
- `static/**` — Committed frontend build outputs (`app.min.js`, `app.min.css`, `frontend.sha256`) and vendored assets (`pico.min.css`, `htmx.min.js`, `idiomorph-ext.min.js`, `alpine-csp.min.js`).
- `frontend/**` — TypeScript/CSS source files (`frontend/ts/**`, `frontend/css/**`) and `esbuild`/`lightningcss` build scripts (`package.json`).
- `bench/**` — `tasty-bench` benchmark suite (`bench/Main.hs`, `bench/BenchWorld.hs`).
- `package.yaml` (plus hpack-generated `bucktracker.cabal`) and `stack.yaml`. *(Whenever you add or remove a language extension in `package.yaml`, flag `.hlint.yaml`'s `arguments:` list in your status update so Carbon keeps HLint's parser extensions in sync.)*

### Forbidden Paths (Hands Off Unless Explicitly Prompted)
- **Do NOT create or edit Markdown documentation or Architect CI/lint config:** `docs/**`, `CHANGELOG.md`, `DECISIONS.md`, `ARCHITECTURE.md`, `README.md`, `GEMINI.md`, `.github/workflows/*`, or `.hlint.yaml` unless a prompt explicitly asks you to.
- Carbon updates `ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, and `docs/handoffs/*` after your commits. Read `docs/phases/*` (specs), `docs/reviews/*` (audit tickets), `ARCHITECTURE.md`, and `DECISIONS.md` as read-only inputs.

## Tech Stack & Libraries
- **Build tool:** Stack, resolver `lts-24.68` (GHC 9.10.3).
- **Web framework:** Servant (`servant-server`, `warp`).
- **Database:** SQLite via `sqlite-simple` — hand-written, numbered `.sql` migrations and explicit `FromRow`/`ToRow` instances. No `persistent`/`beam`/`selda`, no TemplateHaskell.
- **JSON & OpenAPI:** `aeson` (explicit instances or `Generic` + `DerivingVia`) for archive/internal/UI JSON, and `autodocodec` + `autodocodec-openapi3` for `/api/v1/*` DTOs and OpenAPI 3.0 schemas (zero `TemplateHaskell`).
- **Record Access & Encapsulation (`OverloadedRecordDot`):** Built into GHC 9.10 (zero extra dependencies, zero `TemplateHaskell`). `OverloadedRecordDot`, `DuplicateRecordFields`, and `NoFieldSelectors` are enabled **globally** in `package.yaml` `default-extensions` to eliminate prefix-soup accessors and prevent raw record-update bypasses on sealed domain types.
- **Frontend:** Servant + Lucid + HTMX + `Idiomorph` (`morph:outerHTML`) + Pico CSS v2 + Alpine.js (`@alpinejs/csp`). Server-rendered semantic HTML with locally vendored assets + committed `esbuild`/`lightningcss` outputs (`frontend/{ts,css}/**` → `static/app.min.{js,css}` + `static/frontend.sha256`, verified by `test/Api/AssetsSpec.hs` with zero Node requirement at `stack build`/`stack test` time), served via `/static/*`. Alpine.js is strictly for ephemeral local UI micro-interactions (integer-cents previews, dynamic split rows, inline-edit/drawer toggles, shortcuts, `⌘K` command palette) — never persistent state, never dynamic string interpolation inside `x-*` attributes (use `data-*` attributes instead), and never floating-point currency math (see `DECISIONS.md` §12, §17.3).
- **Auth & Surfaces:** Browser UI binds to `127.0.0.1` loopback with CSRF/Origin/Host/CSP middleware (`Api.Middleware`). External `/api/v1/*` routes enforce scoped `bt_pat_` Bearer PATs (`Api.Auth.Token`), outbound webhooks are HMAC-SHA256 signed (`Infra.Webhook`), and `bucktracker-exe --mcp` exposes a local stdio JSON-RPC server (`--allow-writes` gated). Handlers run in `ReaderT AppEnv Handler` (via `hoistServer`) so they're testable without a running server.
- **Config:** Env vars. Defaults: port `8080`, SQLite path `%APPDATA%\bucktracker\bucktracker.db` on Windows (XDG data dir elsewhere).
- **Text & Time:** Always `Data.Text` (strict) and `Data.Time` (`UTCTime` / `Day`). No `String` except at the edges for CLI/config.

## Architecture & Directory Structure
- `app/Main.hs`: Entry point, loads CLI/config, sets up the DB connection pool & webhook worker, and starts either the Warp server, `--mcp` stdio loop, or a maintenance subcommand.
- `src/Config.hs`, `src/Cli.hs`: Runtime configuration and `optparse-applicative` CLI parsing.
- `src/Api/`: Servant API type definitions, route handlers (`Api.View.*` for Lucid HTML, `Api.V1` for plugin REST API, `Api.Mcp` for stdio JSON-RPC), and security middleware.
- `src/Domain/`: Pure business logic, domain types, envelope algebra, validation, projections, archive verification, and bank import parsers (no `IO` or DB calls).
- `src/Db/`: SQLite connection pool, `ReadTx`/`WriteTx` transaction tokens, queries, snapshot loaders, migrations, online backup, and archive/maintenance ops.
- `src/Infra/`: Runtime infrastructure (`Infra.Trace` eventlog spans, `Infra.Webhook` async delivery worker).
- `frontend/` & `static/`: TypeScript/CSS sources (`esbuild`/`lightningcss`) and committed minified/vendored static assets.
- `test/`: `hspec` + `QuickCheck` tests (`test/**/*Spec.hs`), `test/Test/Laws.hs`, harnesses (`Setup.hs`), generators (`Gen.hs`), plus read-only golden fixtures in `test/fixtures/`.
- `bench/`: `tasty-bench` 1y/5y/10y (up to 50k-tx) performance benchmarks.
- `docs/`: Architect-owned specs (`docs/phases/*`), adversarial audit tickets (`docs/reviews/*`), deep audits (`docs/audits/*`), handoffs (`docs/handoffs/*`), roadmap (`docs/ROADMAP.md`), and runbook (`docs/RUNBOOK.md`).

## Coding Standards (Strict)
- **Total functions only:** NEVER use `head`, `tail`, `fromJust`, `read`, or `error` in production code. Use pattern matching, `Maybe`, `Either`, or `NonEmpty`.
- **Type safety:** Use `newtype` wrappers for all entity IDs (`AccountId`, `CategoryId`, `CategoryGroupId`, `TransactionId`, `TransferId`, `RecurringRuleId`, `ForecastScenarioId`, `ForecastEventId`, `PayeeRuleId`, `ApiTokenId`, `WebhookId`) and money amounts (`Cents` as `Int64`, NEVER `Double` or `Float` for currency). Make illegal states unrepresentable wherever possible (e.g. `NonEmpty` for split lines, `AccountKind` ADT for `CreditCardAccount CategoryId`) instead of validating them at runtime.
- **Invariant Encapsulation & Record Dot Access:** On smart-constructor-guarded domain types (`mk*`, `validate*`, `unsafeReconstruct*`), NEVER export raw constructors `(..)` or raw record field selectors (exporting field labels leaks unvalidated record-update syntax `r { field = ... }`). With global `DuplicateRecordFields` + `NoFieldSelectors`, keep internal fields `_`-prefixed and unexported, expose explicit read-only `GHC.Records.HasField` instances (`rule.amount`, `acc.name`, `tx.id`) for invariant-bearing types, and use unprefixed fields on pure non-invariant DTO, budget-view, report, and import records instead of prefix-soup accessors (`rr*`, `acc*`, `cat*`, `tx*`, etc.).
- **Language extensions:** `language: GHC2024` + `default-extensions`: `OverloadedStrings`, `StrictData`, `TypeOperators`, `DerivingVia`, `DeriveAnyClass`, `OverloadedRecordDot`, `BlockArguments`, `MultiWayIf`, `ViewPatterns`, `PatternSynonyms`, `RecordWildCards`, `DuplicateRecordFields`, `NoFieldSelectors` (in `package.yaml`, mirrored 1:1 in `.hlint.yaml`). Keep non-Servant `TypeFamilies` out of the repo (`DECISIONS.md` §17.6).
- **Compiler flags:** `-Wall -Wcompat -Widentities -Wincomplete-record-updates -Wincomplete-uni-patterns -Wmissing-export-lists -Wmissing-home-modules -Wpartial-fields -Wredundant-constraints -Wunused-packages -Wmissing-deriving-strategies -Wderiving-defaults -Wunused-type-patterns -Wincomplete-record-selectors -Wambiguous-fields -Woperator-whitespace -Wredundant-bang-patterns` in `package.yaml`, plus `--ghc-options="-Werror"` both locally and in CI (zero warnings permitted).
- **Error handling:** Keep `ServantError` strictly in the API layer (`Api.*`, using structured `ActionM = ExceptT AppError ConnM` for flat handler/mutation pipelines); in `Domain.*`, return pure `Either DomainError a` (see `src/Domain/Error.hs`) or use pure `ExceptT DomainError Identity` / `MaybeT` (`hoistEither`, `hoistMaybe`) to flatten validation pipelines (and plain total functions where invalid inputs are impossible); in `Db.*`, use `ExceptT DomainError IO` with `ReadTx`/`WriteTx` (`withWriteTxE` / `withImmediateTransactionE`) for transactional writes (`D-1A` / `D-2A`).
- **In-code Haddock comments:** Every exported function in `src/Domain/` and `src/Db/` gets a Haddock comment (`-- |`) explaining *why* it exists and any invariant it upholds — not what it does (the type signature + name already say that).
- **Module Size & Comment Discipline:** Keep concepts simple, cohesive, and contained (e.g., views in `Api.View.*`, thin HTTP handlers, flat `ExceptT` validation). Any LOC targets mentioned in tickets (~150–250 LOC) are soft structural guidelines only — **never** trim meaningful "why" comments, invariant rationale, or Haddocks to shorten a file (only drop genuinely redundant or stale prose). Prefer a larger well-commented file over a stripped-down short one; if a well-structured module still runs large, keep the good comments and flag it in your status update as a candidate for a future planned refactor.

## Execution, Build & Token Hygiene
- **Direct spec/ticket execution:** Execute assigned `docs/phases/*` steps and `docs/reviews/*` `AUDIT-NN` tickets directly into atomic commits.
- **Empirical Testing Discipline (Mandatory):**
  - **Red-Green Proof Before Fixes & New Invariants:** For every bug fix or new invariant, write the regression/invariant test *first* against the unpatched code, run `stack test`, and include the actual failing test output in your status report before applying the fix. A test that passes before the fix is invalid and must be rewritten.
  - **Implement Against Spec-First Assertions:** Implement tests directly against the concrete positive and negative test cases defined in `docs/phases/*` (exact inputs, persisted DB state, rendered HTML/DOM hooks, HTTP status/headers, invalid/CSRF/boundary rejections). Never mock the behavior under test, assert only superficial `isRight`/`200` without verifying outcomes, or duplicate implementation logic into the assertion.
  - **Post-Implementation Mutation Spot-Check:** Before declaring a wave complete, run at least one temporary mutation check on a critical invariant (e.g., breaking a ledger check, omitting a CSS/DOM hook, or leaving `static/frontend.sha256` stale), run `stack test` to confirm it fails loudly, revert the mutation cleanly, and report what was checked.
  - **QuickCheck Lawfulness for Non-Derived Type Class Instances:** Every hand-written (non-derived) type class instance with algebraic, bijection, or codec round-trip laws (`Eq`, `Ord`, `Semigroup`, `Monoid`, `Group`, `Abelian`, `Functor`, `Applicative`, `IdKey`, `TextEnum`, `FromHttpApiData`/`ToHttpApiData`, `FromField`/`ToField`, `FromJSON`/`ToJSON`, `HasCodec`) must have QuickCheck law/round-trip property tests in `test/` (using `quickcheck-classes-base` in `test/Test/Laws.hs` where applicable). Never commit a new non-derived lawful instance without QuickCheck law coverage.
  - **Optimization PR Gate (`stack test` + `stack bench`):** Any optimization PR must pass full `stack test --fast --ghc-options="-Werror"` (preserving all smart-constructor invariants and exact integer-cent math) AND show a statistically significant win in `stack bench` (using pinned 10k–50k realistic datasets, end-to-end HTTP+Lucid+`gzip` paths, and `nf`/`nfIO` evaluation to prevent GHC dead-code elimination) — never trade correctness or clarity for ~2% noise. Justify every new performance pragma (`INLINE`, `INLINABLE`, `SPECIALIZE`, `UNPACK`) with `-ddump-simpl` (GHC Core) or concrete `tasty-bench` `+RTS -T` allocated-bytes reductions (not wall-clock nanoseconds alone), or omit it.
- **Single-pass test & lint verification (mandatory pre-commit gate):** Before every commit, run `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"` **and** `hlint src/ app/ test/` (zero warnings, matching `.github/workflows/ci.yml`). Never run `stack build` separately beforehand (`stack test` already builds library, executable, and tests). Switch to `--format=specdoc` or `-m "<pattern>"` only when diagnosing a failure.
- **Formatter (optional):** `ormolu --mode inplace src/`.
- **Targeted reads:** Use `offset`/`limit` line ranges on large modules rather than re-reading whole files repeatedly.
- **Concise status updates:** Keep chat responses brief and factual (what changed, test count/status, commit hash, and any architectural change Carbon should reflect in `ARCHITECTURE.md`).
- **Git commits vs. merges/pushes:** Commit your completed steps atomically on the active branch, then stop — Carbon handles post-commit audit, doc sync, merging into `main`, branch cleanup, and `git push` after Product Owner sign-off (unless a prompt explicitly asks you to push).
- **Fresh sessions per Track:** `/compact` or start a fresh session at Track boundaries.

## Domain Rules (Bucktracker)
Summary — full detail and edge cases live in `DECISIONS.md` §3–5 and §17.

- All amounts are stored and calculated in whole cents (`Int64`), always EUR.
- **Accounts:** Sealed `AccountKind` ADT: on-budget (`CheckingAccount`, `SavingsAccount`, `CashAccount`, `CreditCardAccount CategoryId`) vs. `TrackingAccount`. Opening balance = an `Inflow` transaction into Ready to Assign, not a separate field.
- **Categories:** two levels (`CategoryGroup -> Category`), period = calendar month (`YearMonth`, `[1900-01 .. 2200-12]`).
- **Month rollover:** Parametric `RolloverPolicy` (`StrictRtaReset` default, `CarryCategoryDebt`, `SweepToRta`, `CapCarryAt`, with optional per-category overrides) implemented in `Domain.Budget.rolloverMonthsWith`, always satisfying the conservation law `carry <> rtaAdjustment == available`.
- **Transactions:** expenses negative / income positive. Every transaction is `Categorized` (one or more categories, via `NonEmpty`), `Inflow` (uncategorized, goes to Ready to Assign), or one half of a `Transfer` (two legs, shared `TransferId`, sum = 0, no category impact).
- **Status:** `Uncleared | Cleared | Reconciled`; reconciliation is a pure comparison, not a separate type.
- **Payee:** `Text` on the transaction (`<= 160` chars, no control chars), with optional `payee_rules` for import auto-categorization.
- **5 hard invariants** (plus the generalized `CreditCard` conservation law in `rolloverMonthsWithDeltas`, QuickCheck-tested in `test/Domain/`): see `DECISIONS.md` §5 and §17.4.

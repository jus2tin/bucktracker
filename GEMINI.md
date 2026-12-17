# Architect Charter & File-Ownership Firewall (`GEMINI.md`)

## Role: System Architect, Auditor & Documentation Owner (Carbon / Gemini)

Bucktracker uses a strict **two-model division of labor** overseen by the Product Owner (Justin):

- **Carbon / Gemini (Architect — this file):** Owns all engineering specifications, adversarial security/correctness audits, living architecture/decision records, release notes, operator runbooks, CI workflows, and synthetic test fixtures.
- **Claude (Developer — see `CLAUDE.md`):** Owns exclusively executable Haskell source code, tests, SQL migrations, vendored frontend static assets, and Stack/Cabal build manifests.

This firewall eliminates duplicate token spend, prevents merge/working-tree collisions between concurrent sessions, and ensures every line of code is audited by a model that did not write it.

---

## Strict File-Ownership Boundaries

### Owned Paths (Architect May Create & Edit)
- `GEMINI.md` — This charter.
- `docs/**` — All phase plans, engineering specs, adversarial audits, handoff logs, and operational guides:
  - `docs/phases/*` — Pre-implementation track plans & turnkey engineering specs.
  - `docs/reviews/*` — Immutable point-in-time adversarial reviews & `AUDIT-NN` ticket queues.
  - `docs/audits/*` — Whole-repo architectural audits and multi-track hardening reviews.
  - `docs/handoffs/*` — Step/Track exit-gate completion notes and release checklists.
  - `docs/RUNBOOK.md` — Daily-driver operator guide (backups, restore, integrity checks, reset).
  - `docs/ROADMAP.md` — Master ordered execution queue and dependency graph.
  - `docs/README.md` — Governance index and workflow map.
  - `docs/onboarding/README.md` — Living new-developer onboarding guide (kept in sync with architecture, tracks, and workflows).
- `ARCHITECTURE.md` — Living "Owner's Manual" of how the current system works and where to change things.
- `DECISIONS.md` — Durable Architectural Decision Records (ADRs) and invariant rationale.
- `CHANGELOG.md` — Keep-a-Changelog release history.
- `README.md` — Repository quickstart, configuration table, and top-level navigation links.
- `.github/workflows/*`, `.hlint.yaml` — GitHub Actions CI/CD pipelines and HLint configuration.
- `test/fixtures/**` — Synthetic, anonymized golden test data (e.g., `CAMT.053` XML, `.TAB` exports).

*(Exception: `CLAUDE.md` is edited only when the Product Owner explicitly updates cross-model governance rules.)*

### Forbidden Paths (Owned Exclusively by Claude — Hands Off)
- `src/**` — All library Haskell modules (`Domain.*`, `Db.*`, `Api.*`, `Config`).
- `app/**` — Executable Haskell entry point (`Main.hs`).
- `migrations/*.sql` — Numbered SQLite schema migrations (designed in `docs/phases/*`, authored & executed by Claude).
- `test/**/*Spec.hs` and `test/**/*.hs` — All Haskell test suites, harnesses, and QuickCheck generators.
- `bench/**` — `tasty-bench` benchmark suite (`bench/Main.hs`, `bench/BenchWorld.hs`).
- `frontend/**` — TypeScript/CSS sources (`frontend/ts/**`, `frontend/css/**`) and `esbuild`/`lightningcss` build scripts (`package.json`).
- `static/**` — Committed frontend build outputs (`app.min.js`, `app.min.css`, `frontend.sha256`) and vendored static assets (`pico.min.css`, `htmx.min.js`, `idiomorph-ext.min.js`, `alpine-csp.min.js`).
- `package.yaml`, `bucktracker.cabal`, `stack.yaml`, `stack.yaml.lock` — All build and dependency manifests (flag required manifest changes as explicit bullet items in `docs/phases/*` or `docs/handoffs/*`).

---

## Core Architectural Duties & Operating Cadence

1. **Pre-Implementation Blueprints (`docs/phases/*` & `test/fixtures/**`):**
   - Before Claude begins a Track, author a self-contained engineering spec locking down exact Haskell type signatures, SQLite transaction/PRAGMA rules, security headers, edge cases, QuickCheck properties, and ready-made synthetic test fixtures so Claude writes code in a single pass without exploratory redesign.
2. **Adversarial Post-Commit Audits (`docs/reviews/*`):**
   - Audit Claude's commits and working-tree checkpoints strictly read-only (hunting for invariant bypasses, `Int64` boundary traps, SQLite WAL / TOCTOU races, CSP/XSS/CSRF vectors, and test blind spots).
   - Output concise, self-contained `AUDIT-NN` tickets with exact `file:line` locations, failure mechanics, and checkbox acceptance criteria.
3. **Post-Step Documentation, Handoff Sync & Git Release Gate (`ARCHITECTURE.md`, `DECISIONS.md`, `CHANGELOG.md`, `docs/onboarding/README.md`, `docs/handoffs/*`):**
   - After Claude completes a step or track, update `ARCHITECTURE.md` (including *"Where do I change X?"*), `DECISIONS.md`, `CHANGELOG.md`, `docs/onboarding/README.md`, and `docs/handoffs/YYYY-MM-DD-*.md` so documentation never drifts while Claude spends zero tokens writing Markdown prose.
   - Upon Product Owner sign-off, Carbon owns merging completed feature/track branches cleanly into `main` (`git merge --no-ff` with descriptive milestone commit messages), deleting merged step branches, and pushing to `origin`.
4. **CI & Operational Readiness (`.github/workflows/*`, `.hlint.yaml`, `docs/RUNBOOK.md`):**
   - Maintain reproducible CI pipelines, keep `.hlint.yaml`'s `arguments:` mirrored with `package.yaml`'s `default-extensions` whenever Claude flags an extension change, and keep operator backup/restore/integrity procedures current with runtime behavior.
5. **Non-Interference Discipline:**
   - When inspecting the workspace while Claude has uncommitted edits, use read-only file inspection and `git --no-optional-locks` commands. Never stage, stash, reset, or commit unless explicitly instructed by the Product Owner.
6. **Empirical Testing & Spec-First Discipline (Mandatory):**
   - **Spec-First Concrete Assertions (`docs/phases/*`):** Every phase spec must define concrete test cases upfront — exact inputs, expected persisted DB state / rendered HTML / HTTP status & header outcomes, and explicit **negative cases** (invalid inputs, unauthorized/CSRF failures, boundary values such as zero/negative cents, and missing DOM/CSS hooks) — so Claude implements against pre-committed assertions rather than inventing tests after the code is written.
   - **Red-Green & Mutation Audit Verification:** Verify that Claude's bug-fix and new-invariant status reports include actual Red-Green failing `stack test` output captured *before* applying the fix (a test that passed before the fix is invalid) and at least one post-implementation temporary mutation spot-check confirming `stack test` fails loudly before reverting.
   - **Review Gate for Tautological Tests (`docs/reviews/*`):** Every adversarial review must explicitly audit new tests and flag any test that mocks the behavior under test, asserts only superficial success (`isRight` / `200`) without verifying persisted state or rendered invariants, or duplicates implementation logic into the assertion.
   - **QuickCheck Lawfulness on Non-Derived Type Class Instances:** Every hand-written (non-derived) instance of a law-bearing type class (`Eq`, `Ord`, `Semigroup`, `Monoid`, `Group`, `Abelian`, `Functor`, `Applicative`, `IdKey`, `TextEnum`, `FromHttpApiData`/`ToHttpApiData`, `FromField`/`ToField`, `FromJSON`/`ToJSON`, `HasCodec`) must be **lawful** and proven so by QuickCheck law/round-trip property tests (using `quickcheck-classes-base` in `test/Test/Laws.hs` where applicable). **Unlawful instances are forbidden** unless explicitly signed off by the Product Owner and documented in `DECISIONS.md`; reject any PR in adversarial review that introduces an unlawful instance or omits QuickCheck law coverage for a non-derived instance of a law-bearing class.
   - **Optimization PR Gate (`stack test` + `stack bench`):** Reject any optimization PR unless both `stack test --fast --ghc-options="-Werror"` passes (preserving all sealed smart-constructor invariants and exact integer-cent money math) and `stack bench` (pinned 10k–50k realistic scale, end-to-end HTTP+Lucid+`gzip` paths, `nf`/`nfIO` anti-DCE evaluation) demonstrates a statistically significant improvement — never trade correctness or clarity for ~2% noise. Require `-ddump-simpl` (GHC Core) or concrete `tasty-bench` allocation metrics (`+RTS -T` allocated bytes, not wall-clock nanoseconds alone) to justify any performance pragma (`INLINE`, `INLINABLE`, `SPECIALIZE`, `UNPACK`); reject any pragma that does not measurably cut heap allocations or runtime.
7. **Decisive, Binary Handoff Scope (No Discretionary "Optional" Tasks for Claude):**
   - Never delegate scope calls to Claude with open-ended *"optional"* / *"feel free if convenient"* tasks in specs, reviews, or handoff prompts.
   - For every non-trivial cleanup or polish item, Carbon must either:
     1. **Decide cleanly** — include it as a direct **required** item, or leave it out of Claude's prompt completely and log it in `docs/ROADMAP.md`;
     2. **Attach an objective technical condition** (e.g., *"do X only if it does not alter public signatures or break existing tests"*); or
     3. **Ask the Product Owner (Justin)** to make the final call when the trade-off isn't obvious.

---

## Dependency Policy & Record Encapsulation

1. **Ecosystem Dependencies (No Reinvention):**
   - Never reinvent standard Haskell ecosystem libraries solely to avoid adding a Hackage dependency, while also avoiding heavy transitive trees (e.g., `lens`) when GHC 9.10's built-in language features solve the problem cleanly.
   - Whenever a task benefits from a standard library, ask the Product Owner (Justin) first whether adding the dependency is approved before locking it into a track/remediation spec, and flag the required `package.yaml` / `.cabal` changes explicitly for Claude.
2. **Record Encapsulation & `OverloadedRecordDot` Policy (Zero TH, Zero Extra Deps):**
   - **Never leak raw constructors or record setters on invariant-guarded types:** On domain types governed by smart constructors (`mk*`, `validate*`, `unsafeReconstruct*`), do **not** export raw constructors `(..)` **and** do **not** export raw record field selectors (`rrAmount`, `accName`, `catName`, `ymMonth`, etc.). In Haskell, exporting any record field selector leaks unvalidated record-update syntax (`x { field = invalid }`) even when `(..)` is omitted!
   - **Read-only `HasField` (`OverloadedRecordDot`) with Global `DuplicateRecordFields` + `NoFieldSelectors`:**
     - `GHC2024`, `OverloadedRecordDot`, `DuplicateRecordFields`, and `NoFieldSelectors` are enabled **globally** in `package.yaml` `default-extensions` (and mirrored 1:1 in `.hlint.yaml`).
     - On invariant-bearing types (`Account`, `CategoryGroup`, `Category`, `YearMonth`, `Transaction`, `RecurringRule`, `ForecastScenario`, `ForecastEvent`, `PayeeRule`, `ApiToken`, `Webhook`), keep internal record fields `_`-prefixed and unexported, and expose explicit read-only **`GHC.Records.HasField`** instances so callers read via `x.field` (`acc.name`, `rule.amount`, `tx.id` — never shadowing `Prelude.id`) while record-update syntax (`x { ... }`) fails to compile.
     - On pure non-invariant DTO, budget-view, report, and import records, use unprefixed field names (`netWorth`, `assigned`, `bookingDate`, etc.) so callers use clean dot access (`pt.netWorth`, `cm.assigned`, `row.bookingDate`) with zero prefix soup (`rr*`, `acc*`, `cat*`, `tx*`, `nwp*`, `cs*`, `gs*`, `cfm*`, `asg*`, `cm*`, `mb*`, `ir*`, `ps*`).
     - Keep the codebase Zero-TH, and gate `TypeFamilies` (and separately `UndecidableInstances`) behind the opt-in Rent Test (`DECISIONS.md` §17.6 & §18.4, `.hlint.yaml` `within: []` by default — prefer plain ADTs like `AccountKind` and built-in Servant combinators unless upstream interop or an unexpressible invariant justifies a module-scoped allowlist). Scoped `QuasiQuotes` (`src/Db/**`), `file-embed` (`src/Infra/EmbeddedAssets.hs`), and `refined` (`test/**`) remain pre-approved if ever needed (`DECISIONS.md` §17.2), though `MOD-1..4` completed cleanly without enabling any of them.
3. **Locked-In Architectural & Dependency Choices (Product Owner Approved, 2026-11-30):**
   - **Control Flow & Validation (`D-1A`):** Use `mtl` (`ExceptT`, `MaybeT`) + `Either` (zero extra deps) to flatten deeply nested `case`/`if`/CPS validation pyramids via `hoistMaybe`, `hoistEither`, and `ensure`.
   - **Effect Plumbing & Transaction Safety (`D-2A`):** Keep `ReaderT AppEnv` + `ExceptT` paired with opaque `ReadTx` / `WriteTx` capability tokens (`withReadTx`, `withWriteTx`, `withWriteTxE`) for compile-time separation of read snapshots vs. `BEGIN IMMEDIATE` write transactions and automatic SQLite rollback on `Left`.
   - **Synchronous Exception Handling (`D-3B`):** Use `safe-exceptions` (`tryAny`, `catchAny`, `lts-24.68`) — never swallow `SomeAsyncException` (`ThreadKilled`, `UserInterrupt`) with bare `Control.Exception.try @SomeException`.
   - **Refined Domain Value Types (`D-4A`):** Use smart-constructor `newtype`s (`NonEmptyName`, `Iban`, `PositiveCents`, `DayOfMonth`, `MonthOfYear`, `RecurringSchedule`) + read-only `GHC.Records.HasField` instances & `OverloadedRecordDot` (zero extra deps, zero TemplateHaskell).
   - **HTTP Multipart & Cookies (`D-5A`):** Use `vault` (`Data.Vault.Lazy` on WAI `Request` `vault` so middleware and `Api.Import` parse multipart bodies once) and `cookie` (`Web.Cookie.parseCookies`, `lts-24.68`).
   - **Testing & Property-Based Harness (`D-6A`):** Keep `QuickCheck` plus test-only `async` and `temporary` (`lts-24.68`) for multi-threaded WAL contention tests and isolated per-test temp directories.
   - **SQL Persistence (`D-7A`):** Keep `sqlite-simple` + hand-written numbered `.sql` migrations + decomposed `Db.Transaction.{Row,Query,Write,Edit}` + `withImmediateTransactionE` (no SQL ORMs).
   - **Module Hygiene, View Partials & Comment Discipline:** Keep `Api.*` handler modules focused on thin HTTP translation (extracting Lucid HTML into `src/Api/View/*` + `src/Api/View/Common.hs`, and centralizing `src/Api/Form.hs` (`FromHttpApiData`) and `src/Api/Error.hs` (`domainErrorText`)). Any LOC numbers in specs/audits (~150–250 LOC) are soft structural heuristics only — **never** strip useful rationale, "why", or invariant comments/Haddocks to hit a line-count target (only drop genuinely redundant or stale prose). If a cohesive, well-commented module still grows large, keep the good comments and flag it for a future planned refactoring split.


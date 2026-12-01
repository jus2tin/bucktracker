# Handoff: MTL `Has*` `ReaderT` / `ExceptT` Pattern (Option B, `MTL-01`–`MTL-03`)

- **Date:** 2026-12-01
- **Branch:** `refactor/mtl-has-reader-pattern` → merged `--no-ff` to `main`
- **Implementation Commit:** `46ba92f`
- **Specification:** [`docs/phases/mtl-has-reader-pattern-spec.md`](../phases/mtl-has-reader-pattern-spec.md)
- **Owner Summary:** Code by Claude; Spec, Audit & Doc Sync by Carbon (Gemini); Release Sign-Off by Justin (PO).

---

## 1. What Shipped

1. **`src/Api/Monad.hs` (`MTL-01`):**
   - Added minimal, `lens`-free capability classes `HasCsrfToken`, `HasCreateBackup`, and `HasDbConn` with instances for `AppEnv` (`HasCsrfToken`, `HasCreateBackup`) and request-scoped `ConnEnv` (`HasDbConn`, `HasCsrfToken`, `HasCreateBackup`).
   - Added `ConnM = ReaderT ConnEnv IO`, `ActionM = ExceptT Text ConnM`, polymorphic accessors `askCsrfToken`, `askCreateBackup`, `askDbConn`, single-line Db combinators `db` and `dbE`, single-checkout runner `withConnEnv`, and shared mutation entry point `runConnMutation`.
   - Generalized `localToday` and `resolveViewedMonth` to `MonadIO m =>` (zero manual `liftIO` in handlers while remaining usable in plain `IO`). Kept `withConn` exported for `Api.Import` (raw WAI) and tests.
2. **`src/Api/Form.hs` (`MTL-01`):**
   - Generalized `hoistMaybe`, `hoistEither`, and `ensure` from concrete `ExceptT e m` to `MonadError e m`.
   - Added shared `hoistDb :: (MonadIO m, MonadError Text m) => (DomainError -> Text) -> IO (Either DomainError a) -> m a`.
3. **Servant Handler Migration (`MTL-02`):**
   - Migrated `Api.{Accounts,Budget,Categories,Transactions,Reports,Recurring}` onto `ConnM` / `ActionM` / `withConnEnv` / `runConnMutation` / `db` / `dbE`, deleting every local `hoistDb`, `runMutation`, and `runTransactionMutation` duplicate plus explicit `conn` / `csrf` / `canBackUp` threading and avoidable `liftIO` calls.
   - Preserved `Api.Accounts.createBackupHandler`'s ordering invariant (`liftIO (sequence maybeCreateBackup)` executes strictly *before* `withConnEnv`), kept `src/Db/*` returning concrete `IO`, and left raw WAI `Api.Import` untouched.
4. **Unit Tests (`MTL-03`, `test/Api/MonadSpec.hs`):**
   - Added 12 focused unit tests covering `Has*` lookups (`askCsrfToken`, `askCreateBackup`, `askDbConn`), `db` / `dbE` over `ConnEnv`, `Api.Form.hoistDb` (`Right` pass-through + generic/custom `DomainError` mapping), and `runConnMutation` `Left`/`Right` routing + same-checkout visibility over a real pooled `AppEnv` (`servant-server` added to `package.yaml` test dependencies — already a library dependency, zero new Hackage packages).

---

## 2. Verification

- `stack test --fast --ghc-options="-Werror" --test-arguments="--format=progress"` → **532 examples, 0 failures, 0 compiler warnings** (`520` pre-existing + `12` in `test/Api/MonadSpec.hs`).
- `hlint src/ app/ test/` → **No hints** (exit code `0`).
- `git grep` across `src/Api/`: zero remaining `runMutation` / `runTransactionMutation` / local `hoistDb` / `askDbConn` duplicates; only `Api.Accounts.createBackupHandler` (intentional out-of-pool backup), `Api.Monad`, `Api.Form`, and raw WAI `Api.Import` reference `liftIO`.

---

## 3. Next Up (Locked Execution Order)

1. **Track UX (`Steps UX-1`..`UX-5`):** [`docs/phases/phase-02-hardening-and-forecasting.md`](../phases/phase-02-hardening-and-forecasting.md) — start with **Step UX-1** (`migrations/0006_ux_ordering_and_reconciled_at.sql`, category ordering/rename & `last_reconciled_at` persistence).
2. **Track F (`/forecast`):** [`docs/phases/track-f-projections-spec.md`](../phases/track-f-projections-spec.md).
3. **Track G (Daily-Driver Polish):** [`docs/phases/track-g-daily-driver-polish-spec.md`](../phases/track-g-daily-driver-polish-spec.md).

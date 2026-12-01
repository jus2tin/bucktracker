# Engineering Specification — MTL `Has*` `ReaderT` / `ExceptT` Pattern (Option B)

- **Date:** 2026-12-01
- **Status:** ✅ **Complete** (implemented in commit `46ba92f`; release gate merged 2026-12-01; see [`2026-12-01-mtl-has-reader-pattern.md`](../handoffs/2026-12-01-mtl-has-reader-pattern.md))
- **Author:** Carbon / Gemini (Architect), for Justin (Product Owner) & Claude (Developer)
- **Sequencing Gate:** Execute **immediately after Storage Decoupling Level 1 (`6ee49f4`)** and **strictly before Track UX (`Steps UX-1`..`UX-5`)** and **Track F (`/forecast`)**, so Track UX's new handlers (`POST /budget/copy-previous`, `POST /budget/move`, inline category management, and `/budget` category creation/reordering) are written once against shared `ConnM` / `ActionM` / `hoistDb` combinators.
- **Prerequisites:** [`storage-decoupling-level1-spec.md`](storage-decoupling-level1-spec.md) ✅ complete (`80f6bff`, `6ee49f4`).

---

## 1. Motivation & Design Choice (Option B)

Storage Decoupling Level 1 hid SQLite behind opaque `Db.Handle` (`DbPool`, `DbConn`) and consolidated page snapshots in `Db.*`, leaving zero SQLite imports in `src/Api/*`. Inspecting `src/Api/*` immediately afterward shows remaining cross-handler plumbing duplication:

1. **Duplicated `hoistDb`:** Identical `hoistDb :: (DomainError -> Text) -> IO (Either DomainError a) -> ExceptT Text IO a` helpers exist in `Api.Accounts`, `Api.Categories`, and `Api.Transactions` (and inlined `hoistEither . first domainErrorText` in `Api.Budget`).
2. **Duplicated `runMutation` / `runTransactionMutation`:** Four modules (`Api.Accounts`, `Api.Budget`, `Api.Categories`, `Api.Transactions`) duplicate the `csrf <- askCsrfToken; withConn $ \conn -> runExceptT (action conn) >>= ...` wrapper.
3. **Manual capability & `liftIO` threading:** `renderFragment` / `renderPage` and mutation helpers pass `DbConn`, `CsrfToken`, and `canBackUp` (`Bool`) explicitly down every call chain and wrap almost every `Db.*` / `localToday` / `resolveViewedMonth` call in `liftIO`.

**Why Option B (`Has*` typeclasses over concrete `ReaderT ConnEnv IO` + `ExceptT Text`), and why NOT Option A or Option C:**
- **Over concrete-only Option A:** Track UX, Track F (`/forecast`), Level 2 (`Store.Ledger.LedgerStore`), Track H (`Logger`), and Track I (`EmailSender`) all add new capabilities to `AppEnv` / `ConnEnv`. Writing `HasCsrfToken`, `HasCreateBackup`, and `HasDbConn` now costs ~15 lines of plain Haskell, lets helpers ask only for the capabilities they read (swap `HasDbConn` -> `HasLedgerStore` in Level 2, add `HasLogger` in Track H), and keeps handlers testable without spinning up unrelated subsystems.
- **Over full tagless-final Option C (`MonadLedger` / custom effect mtl stacks):** Avoids $N \times M$ transformer lifting boilerplate, avoids extra Hackage packages, and keeps `TemplateHaskell` strictly forbidden across the repository.

> [!NOTE]
> **Intentional Boundary — Keep `src/Db/*` Returning Concrete `IO`:**
> Do **not** generalize `src/Db/*` signatures from `IO` to `MonadIO m =>`. Inside `Db.*`, keeping `IO` + `liftIO` inside `withImmediateTransactionE` (`ExceptT DomainError IO`) blocks avoids `sqlite-simple` `FromRow`/`Only` type-inference ambiguity, cleanly highlights raw SQLite I/O vs. pure invariant guards, and keeps Level 2's future `Store.Ledger.LedgerStore` record-of-functions simple (`IO` return types, zero `RankNTypes`). Only `src/Api/*` eliminates manual `liftIO` boilerplate (via `db`, `dbE`, and `MonadIO`-polymorphic `localToday` / `resolveViewedMonth`).

---

## 2. Exact `Api.Monad` & `Api.Form` Specification

### 2.1 Tiny `Has*` Typeclasses & `ConnEnv` (`src/Api/Monad.hs`)

Keep typeclasses minimal, concrete, and `lens`-free (no `FunctionalDependencies` unless strictly needed; explicit `get*` field accessors work cleanly with `asks`):

```haskell
-- | Environment capabilities readable by 'AppM', 'ConnM', and 'ActionM'.
class HasCsrfToken env where
  getCsrfToken :: env -> CsrfToken

class HasCreateBackup env where
  getCreateBackup :: env -> Maybe (IO (Either Text FilePath))

class HasDbConn env where
  getDbConn :: env -> DbConn
```

Instances on `AppEnv` and a new request-scoped `ConnEnv`:

```haskell
instance HasCsrfToken AppEnv where
  getCsrfToken = appCsrfToken

instance HasCreateBackup AppEnv where
  getCreateBackup = appCreateBackup

-- | Single-connection request context created once per HTTP request by
-- 'withConnEnv' (preserving Track B §1.4's one-pool-checkout rule).
data ConnEnv = ConnEnv
  { connDb           :: DbConn
  , connCsrfToken    :: CsrfToken
  , connCreateBackup :: Maybe (IO (Either Text FilePath))
  }

instance HasDbConn ConnEnv where
  getDbConn = connDb

instance HasCsrfToken ConnEnv where
  getCsrfToken = connCsrfToken

instance HasCreateBackup ConnEnv where
  getCreateBackup = connCreateBackup

type ConnM = ReaderT ConnEnv IO
type ActionM = ExceptT Text ConnM
```

Polymorphic capability accessors (work seamlessly in `AppM`, `ConnM`, `ActionM`, or any custom `ReaderT` test env):

```haskell
askCsrfToken :: (MonadReader env m, HasCsrfToken env) => m CsrfToken
askCsrfToken = asks getCsrfToken

askCreateBackup :: (MonadReader env m, HasCreateBackup env) => m (Maybe (IO (Either Text FilePath)))
askCreateBackup = asks getCreateBackup

askDbConn :: (MonadReader env m, HasDbConn env) => m DbConn
askDbConn = asks getDbConn

-- | Run a plain @Db.*@ query or action against the checked-out 'DbConn'
-- without repeating @askDbConn@ + @liftIO@ at every handler call site.
-- Maps 1:1 to a future @withStore@ combinator in Level 2.
db :: (MonadIO m, MonadReader env m, HasDbConn env) => (DbConn -> IO a) -> m a
db f = askDbConn >>= liftIO . f

-- | Run a fallible @Db.*@ action returning @IO (Either DomainError a)@
-- against the checked-out 'DbConn', mapping 'DomainError' into the active
-- @MonadError Text@ stack via @toText@.
dbE
  :: (MonadIO m, MonadReader env m, HasDbConn env, MonadError Text m)
  => (DomainError -> Text)
  -> (DbConn -> IO (Either DomainError a))
  -> m a
dbE toText f = do
  conn <- askDbConn
  result <- liftIO (f conn)
  either throwError pure (first toText result)

-- | Generalize clock helpers to 'MonadIO' so callers in 'AppM', 'ConnM',
-- 'ActionM', or plain 'IO' call them directly without manual 'liftIO'.
localToday :: MonadIO m => m Day
localToday = liftIO (localDay . zonedTimeToLocalTime <$> getZonedTime)

resolveViewedMonth :: MonadIO m => Maybe Text -> m YearMonth
resolveViewedMonth monthParam = case monthParam >>= parseYearMonth of
  Just ym -> pure ym
  Nothing -> dayToYearMonth <$> localToday
```

*(Note: Putting `dbE` right inside `Api.Monad` — importing `Domain.Error (DomainError)` and `Data.Bifunctor (first)` — or having it delegate to `Api.Form.hoistDb` works equally well; avoid an `Api.Monad` ↔ `Api.Form` import cycle by keeping `dbE` self-contained in `Api.Monad`, since `Api.Form` does not import `Api.Monad`.)*

Single-checkout runners in `src/Api/Monad.hs`:

```haskell
-- | Checks out exactly one 'DbConn' from 'appPool' for the duration
-- of @action@, packing it alongside CSRF/backup capabilities into 'ConnEnv'.
withConnEnv :: ConnM a -> AppM a
withConnEnv action = do
  env <- ask
  liftIO $ withDbConn (appPool env) $ \conn ->
    runReaderT action ConnEnv
      { connDb = conn
      , connCsrfToken = appCsrfToken env
      , connCreateBackup = appCreateBackup env
      }

-- | Shared entry point for HTMX/HTML mutations running inside one
-- 'withConnEnv' checkout with linear 'ExceptT Text' error short-circuiting.
runConnMutation :: (Either Text a -> ConnM b) -> ActionM a -> AppM b
runConnMutation onOutcome action =
  withConnEnv (runExceptT action >>= onOutcome)
```

*(Note: Keep `withConn :: (DbConn -> IO a) -> AppM a` exported if `Api.Import` (raw WAI `Application`) or `test/Api/` setups still borrow a `DbConn` directly.)*

> [!WARNING]
> **Critical Pool-Checkout Deadlock Invariant (`6ee49f4`):**
> `Api.Accounts.createBackupHandler` MUST continue running `askCreateBackup` (`liftIO (sequence maybeAction)`) **strictly outside** `withConnEnv` / `withConn`, before borrowing the handler's rendering `DbConn`. Running `mkSerializedBackupAction` while inside `withConnEnv` would hold two connections simultaneously from the 4-connection pool (`Db.Backup` checks out its own read connection internally) and deadlock under 4 concurrent `/accounts/backup` requests.

### 2.2 Generalized `ExceptT` / `MonadError` Helpers & `hoistDb` (`src/Api/Form.hs`)

Generalize the existing `src/Api/Form.hs` combinators from concrete `ExceptT e m` to `(MonadError e m)` and add `hoistDb`:

```haskell
hoistMaybe :: MonadError e m => e -> Maybe a -> m a
hoistMaybe e = maybe (throwError e) pure

hoistEither :: MonadError e m => Either e a -> m a
hoistEither = either throwError pure

ensure :: MonadError e m => e -> Bool -> m ()
ensure e cond = unless cond (throwError e)

-- | Lift a 'Db.*' mutation/query returning @IO (Either DomainError a)@
-- into any @MonadError Text@ stack (e.g. 'ActionM' or 'ExceptT Text IO'),
-- mapping 'DomainError' via @toText@ ('Api.Error.domainErrorText' or a
-- route-specific override).
hoistDb :: (MonadIO m, MonadError Text m) => (DomainError -> Text) -> IO (Either DomainError a) -> m a
hoistDb toText action = liftIO action >>= hoistEither . first toText
```

*(Because `ExceptT e m` has `instance Monad m => MonadError e (ExceptT e m)` in `mtl`, generalizing `hoistMaybe` / `hoistEither` / `ensure` is 100% source-compatible with existing `ExceptT` callers including `Api.Import` and tests.)*

---

## 3. Implementation Plan (`MTL-01`–`MTL-03`)

- **`MTL-01` (`Api.Monad` & `Api.Form` Foundation):**
  1. Add `HasCsrfToken`, `HasCreateBackup`, `HasDbConn`, `ConnEnv`, `ConnM`, `ActionM`, `askDbConn`, `db`, `dbE`, `withConnEnv`, and `runConnMutation` to `src/Api/Monad.hs`, make `askCsrfToken`/`askCreateBackup` polymorphic via `MonadReader` + `Has*`, and generalize `localToday`/`resolveViewedMonth` to `MonadIO`.
  2. Generalize `hoistMaybe`/`hoistEither`/`ensure` to `MonadError` and export shared `hoistDb` from `src/Api/Form.hs`.

- **`MTL-02` (Migrate Servant API Handler Modules):**
  Migrate each module below onto `ConnM` / `ActionM` / `withConnEnv` / `runConnMutation` / `db` / `dbE` / `Api.Form.hoistDb` (and direct `localToday`/`resolveViewedMonth` without `liftIO`):
  1. **`Api.Accounts`:** Delete local `runMutation` and `hoistDb`; rewrite `renderFragment` in `ConnM` (or `(MonadIO m, MonadReader env m, HasDbConn env, HasCsrfToken env, HasCreateBackup env) => Maybe Text -> Maybe Text -> Maybe Text -> m (Html ())`), dropping explicit `conn`/`csrf`/`canBackUp` args; replace `liftIO (Db.*)` calls with `db` / `dbE`; use `runConnMutation (either ...)` in a thin module-local `renderOutcome` (keeping `createBackupHandler` running `maybeCreateBackup` strictly *before* `withConnEnv`, so `liftIO (sequence maybeCreateBackup)` remains intentionally explicit there).
  2. **`Api.Budget`:** Delete local `runMutation`; use `withConnEnv`, `runConnMutation`, `db`, `dbE domainErrorText`, and `resolveViewedMonth` without `liftIO`.
  3. **`Api.Categories`:** Delete local `runMutation` and `hoistDb`; use `withConnEnv`, `runConnMutation`, `db`, `dbE`, and `localToday` without `liftIO`.
  4. **`Api.Transactions`:** Delete local `runTransactionMutation` and `hoistDb`; rewrite `listTransactionsHandler`, `renderFragment`, `withError`, `renderDefault`, and all create/edit/toggle/delete handlers over `withConnEnv` / `runConnMutation` / `db` / `dbE` / `localToday` without `liftIO`.
  5. **`Api.Reports`:** Rewrite `reportsHandler` using `withConnEnv`, `db Db.loadReportsSnapshot`, `askCsrfToken`, and `resolveViewedMonth` (zero `liftIO`, zero explicit `conn`/`csrf` plumbing).
  6. **`Api.Recurring`:** Rewrite `renderPage` in `ConnM` (`db`, `askCsrfToken`) and use `withConnEnv` + `db`/`resolveViewedMonth` cleanly (preserving exact `303 See Other`, `400`, and `404` status codes + `errorBanner` bodies; PRG helpers `htmlError`/`redirectTo` remain explicit because Servant's `HTML` instance requires returning via `throwError`).
  7. **`Api.Import`:** Stays a raw WAI `Application` (runs via `runAppM` only on top-level `Request -> ...` or `withDbConn`); optionally reuse `Api.Form.hoistDb` if helpful inside `ExceptT Text IO` blocks, without forcing Servant `AppM` onto raw WAI streaming. Keep `src/Db/*` signatures returning concrete `IO` (do not generalize `Db.*` to `MonadIO`).

  > [!NOTE]
  > **Comment Discipline (`GEMINI.md`):** Preserve all existing rationale, domain invariant, and security comments/Haddocks across `src/Api/*` — do not strip helpful prose to compress line counts.

- **`MTL-03` (Targeted Tests & Boundary Verification):**
  1. Add focused tests (in `test/Api/MonadSpec.hs` or existing `test/Api/*Spec.hs` discovered by `hspec-discover`) verifying:
     - `Has*` capability lookups (`askCsrfToken`, `askCreateBackup`, `askDbConn`) and `db`/`dbE` work over `ConnEnv` (and custom test env records if desired).
     - `Api.Form.hoistDb` translates `Left DomainError` via the supplied formatter and passes `Right a` cleanly.
     - `runConnMutation` routes `Left Text` and `Right a` into the outcome callback within one `ConnEnv` checkout.
  2. Verify zero behavior, status code, CSRF, or HTML regressions across the full existing test suite.

---

## 4. Acceptance Criteria

- [x] Zero local `hoistDb`, `runMutation`, or `runTransactionMutation` duplicates remain in `src/Api/**`.
- [x] Zero avoidable `liftIO` / manual `DbConn` / `CsrfToken` threading remains across `Api.{Accounts,Budget,Categories,Transactions,Reports,Recurring}` (preserving `createBackupHandler`'s intentional `liftIO (sequence maybeCreateBackup)` outside `withConnEnv`, and `Api.Import` as raw WAI).
- [x] `src/Db/*` continues returning concrete `IO` (zero `MonadIO`-generalized repository functions).
- [x] `Api.Accounts.createBackupHandler` still executes `maybeCreateBackup` strictly *before* checking out `ConnEnv` / `DbConn` (never holding two pool slots simultaneously).
- [x] Zero new Hackage dependencies in `package.yaml` and zero `TemplateHaskell` anywhere in the repo.
- [x] All `hspec` + `QuickCheck` tests pass under `stack test --fast --ghc-options="-Werror"`.
- [x] `hlint src/ app/ test/` exits with `0` (`No hints`).

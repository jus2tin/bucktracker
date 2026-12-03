-- | Track C's bank-statement importer: @GET \/import@ (upload form),
-- @POST \/import\/preview@ (parse + classify, never writes), and
-- @POST \/import\/commit@ (the only write — a single
-- 'Db.Import.commitImportBatch' transaction, AUDIT-10). Mounted as a
-- single raw WAI 'Application' (@"import" :> 'Raw'@) rather than
-- three typed Servant routes, so the file upload can be parsed with
-- @wai-extra@'s 'parseRequestBodyEx' directly (the spec's explicit
-- alternative to pulling in @servant-multipart@) — it still passes
-- through 'Api.Middleware.securityMiddleware' like every other route,
-- since that wraps the whole 'Application' in "Api", not just the
-- typed Servant routes. All Lucid rendering lives in 'Api.View.Import'
-- (AUDIT-28).
--
-- Stateless like every other page here: nothing about a preview is
-- kept server-side between @\/preview@ and @\/commit@ — every row's
-- date\/amount\/payee\/hash\/chosen action round-trips through hidden
-- form fields, the same way the rest of Bucktracker never needs a
-- session. @\/commit@ re-validates every one of those fields itself
-- (payee, non-zero amount, and that the chosen category\/transfer
-- target still exists and is still active) rather than trusting
-- whatever the preview page rendered minutes ago (AUDIT-10).
--
-- 'handlePreview'\/'handleCommit' are each written as a flat
-- 'ExceptT' @'Response' IO@ chain (AUDIT-28): every early exit
-- (a validation failure, a missing field, an archived target) is a
-- fully-built error 'Response' thrown with 'Control.Monad.Except.throwError'
-- instead of another level of nested @case@, and the handler's final
-- line is just @either id id <$> runExceptT ...@ — the one place that
-- collapses "early exit" and "success" back into the same 'Response'.
module Api.Import
  ( ImportApi
  , importServer
  ) where

import Control.Exception.Safe (tryAny)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Either (lefts)
import Data.Int (Int64)
import Data.List (find, nub, sortOn)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Vault.Lazy as Vault
import Lucid (Html, renderBS)
import Network.HTTP.Types (Status, status200, status400, status404)
import Network.Wai
  ( Request
  , Response
  , pathInfo
  , requestMethod
  , responseLBS
  , vault
  )
import Network.Wai.Parse
  ( File
  , FileInfo (fileContent)
  , Param
  , ParseRequestBodyOptions
  , defaultParseRequestBodyOptions
  , lbsBackEnd
  , parseRequestBodyEx
  , setMaxRequestFileSize
  , setMaxRequestNumFiles
  )
import Servant hiding (Param)

import Api.Error (domainErrorText)
import Api.Monad (AppEnv (appCsrfToken, appMultipartVaultKey, appPool), AppM)
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Db.Import (CommitAction (..), CommitRowInput (..), loadImportContext, preparePreview, commitImportBatch)
import Db.Handle (DbConn, withDbConn)
import Db.Transaction (AccountStripItem)
import Api.View.Budget (overspendingNudgeBanner)
import Api.View.Common (paydayCtaIfPositive)
import Api.View.Import (previewTable, uploadForm, wrapPage)
import Domain.Account (Account, isArchived, sameBudgetStatus)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available, budgetFor)
import Domain.Category (Category, isArchivedCategory)
import Domain.Import
  ( ImportParseError (..)
  , ParsedStatement (..)
  , StatementFormat (..)
  , normalizeAccountDigits
  , normalizeAccountId
  )
import Domain.Import.AbnTab (parseAbnTab)
import Domain.Import.Camt053 (parseCamt053)
import Domain.Money (parseSignedEuros)
import Domain.Parse (parseIsoDashedDate, parseStrictInt, parseStrictInt64)
import Domain.Types
  ( AccountId (AccountId)
  , CategoryId (CategoryId)
  , ImportHash (ImportHash)
  , TransactionId (TransactionId)
  , YearMonth
  , dayToYearMonth
  , ibanToText
  , zeroCents
  )
import Domain.Validation (validatePayee)

type ImportApi = "import" :> Raw

importServer :: AppEnv -> Tagged AppM Application
importServer env = Tagged (importApplication env)

-- | A plain WAI 'Application', not 'AppM': this branch is a Servant
-- 'Raw' endpoint, so there's no per-request 'Api.Monad.withConn'
-- plumbing to reuse — every handler below borrows its own 'DbConn'
-- straight off 'appPool' instead (mirroring what 'Api.Monad.withConn'
-- does under the hood, just without the 'AppM' wrapper around it).
importApplication :: AppEnv -> Application
importApplication env req reply = case (requestMethod req, pathInfo req) of
  (m, []) | m == "GET" -> withConn' (handleShowForm env req) >>= reply
  (m, ["preview"]) | m == "POST" -> withConn' (handlePreview env req) >>= reply
  (m, ["commit"]) | m == "POST" -> withConn' (handleCommit env req) >>= reply
  _ -> reply notFound
  where
    withConn' = withDbConn (appPool env)

notFound :: Response
notFound = responseLBS status404 [("Content-Type", "text/plain; charset=utf-8")] "Not Found"

htmlResponse :: Html () -> Response
htmlResponse = htmlResponseStatus status200

-- | Like 'htmlResponse', but under a caller-chosen status — AUDIT-23:
-- an invalid \/import\/commit submission (whether rejected before
-- ever calling 'Db.Import.commitImportBatch', or because that batch
-- itself rolled back) is a client error, not the bare @200@ a
-- cheerful "row(s) imported" success deserves.
htmlResponseStatus :: Status -> Html () -> Response
htmlResponseStatus status html = responseLBS status [("Content-Type", "text/html; charset=utf-8")] (renderBS html)

-- | AUDIT-12: explicit caps, not just whatever @wai-extra@ defaults
-- to — one file, at most 10 MiB (matching
-- 'Api.Middleware.maxBodyBytesForPath'\'s own @\/import\/preview@
-- limit, so the multipart parser's own cap is never the *looser* of
-- the two).
previewParseOptions :: ParseRequestBodyOptions
previewParseOptions = setMaxRequestNumFiles 1 (setMaxRequestFileSize (10 * 1024 * 1024) defaultParseRequestBodyOptions)

-- | AUDIT-12: @\/import\/commit@ never takes a file upload (every
-- field round-trips as plain multipart text fields) — reject any file
-- part outright, rather than silently accepting and ignoring one.
commitParseOptions :: ParseRequestBodyOptions
commitParseOptions = setMaxRequestNumFiles 0 defaultParseRequestBodyOptions

-- | Reads 'Api.Middleware.checkFinalCsrf''s own cached multipart parse
-- out of the request's 'Vault.Vault' when it's there (AUDIT-24: the
-- non-JS, no-@X-CSRF-Token@ path already had to parse this exact body
-- in full just to find its @_csrf@ field) — otherwise parses it fresh
-- here (the @X-CSRF-Token@ header path, which never touches the body
-- at all), wrapped in 'tryAny' so a malformed multipart boundary\/
-- header surfaces as a caught 'Left', never an unhandled @500@
-- (AUDIT-24; mirrors the @try@ 'Api.Middleware.checkFinalCsrf' already
-- had around its own parse).
parseMultipartCached
  :: AppEnv -> Request -> ParseRequestBodyOptions -> IO (Either Text ([Param], [File LBS.ByteString]))
parseMultipartCached env req opts = case Vault.lookup (appMultipartVaultKey env) (vault req) of
  Just cached -> pure (Right cached)
  Nothing -> either (const (Left "Could not read this upload; it may be malformed or too large.")) Right <$> tryAny (parseRequestBodyEx opts lbsBackEnd req)

-- * GET /import

handleShowForm :: AppEnv -> Request -> DbConn -> IO Response
handleShowForm env req conn = do
  accounts <- loadImportContext conn
  stripItems <- Db.loadAccountsStripSnapshot conn
  pure (htmlResponse (wrapPage env req stripItems mempty Nothing Nothing (uploadForm (appCsrfToken env) accounts Nothing)))

parseStatement :: LBS.ByteString -> Either ImportParseError ParsedStatement
parseStatement bytes
  | looksLikeXml bytes = parseCamt053 bytes
  | otherwise = parseAbnTab bytes

looksLikeXml :: LBS.ByteString -> Bool
looksLikeXml bytes = "<?xml" `LBS8.isPrefixOf` trimmed || "<Document" `LBS8.isPrefixOf` trimmed
  where
    trimmed = LBS8.dropWhile (`elem` (" \t\r\n" :: String)) bytes

-- | If the target account already has a linked IBAN, the uploaded
-- statement's own account identifier must match it — otherwise this
-- is almost certainly the wrong account (e.g. importing Savings'
-- statement onto Checking by mistake), per §4.1.
ibanConflict :: Account -> ParsedStatement -> Maybe Text
ibanConflict acc stmt = do
  accountIban <- acc.iban
  let normalize = case stmt.format of
        FormatCamt053 -> normalizeAccountId
        FormatAbnAmroTab -> normalizeAccountDigits
  if normalize stmt.accountRef == normalize (ibanToText accountIban)
    then Nothing
    else
      Just
        (acc.name <> " is linked to a different IBAN than this statement (" <> stmt.accountRef <> "). Nothing was imported.")

-- * POST /import/preview

handlePreview :: AppEnv -> Request -> DbConn -> IO Response
handlePreview env req conn = do
  accounts <- loadImportContext conn
  stripItems <- Db.loadAccountsStripSnapshot conn
  either id id <$> runExceptT (previewSteps env req conn accounts stripItems)

-- | 'handlePreview''s body, as a flat early-exit chain — see the
-- module header. Never writes anything (the module header's own
-- "stateless... preview, never writes"), so @stripItems@ fetched once
-- up front in 'handlePreview' stays accurate for every branch here.
previewSteps :: AppEnv -> Request -> DbConn -> [Account] -> [AccountStripItem] -> ExceptT Response IO Response
previewSteps env req conn accounts stripItems = do
  parsed <- liftIO (parseMultipartCached env req previewParseOptions)
  (params, files) <- either (throwError . htmlResponseStatus status400 . errorForm . Just) pure parsed
  aid <-
    maybe (throwError (htmlResponse (errorForm (Just "Choose a target account.")))) pure
      (lookupParam "targetAccountId" params >>= parseAccountIdText)
  acc <- maybe (throwError (htmlResponse (errorForm (Just "Choose a target account.")))) pure (lookupAccount aid accounts)
  when
    (isArchived acc)
    (throwError (htmlResponse (errorForm (Just "This account is archived and can no longer receive imports."))))
  fileInfo <- maybe (throwError (htmlResponse (errorForm (Just "Choose a file to upload.")))) pure (lookup "statementFile" files)
  stmt <-
    either
      (throwError . htmlResponse . wrapPage env req stripItems mempty Nothing Nothing . uploadForm (appCsrfToken env) accounts . Just)
      pure
      (parseStatement (fileContent fileInfo))
  case ibanConflict acc stmt of
    Just msg -> throwError (htmlResponse (errorForm (Just msg)))
    Nothing -> do
      (categories, classified) <- liftIO (preparePreview conn aid stmt.rows)
      pure (htmlResponse (wrapPage env req stripItems mempty Nothing Nothing (previewTable (appCsrfToken env) acc accounts categories classified)))
  where
    errorForm msg = wrapPage env req stripItems mempty msg Nothing (uploadForm (appCsrfToken env) accounts Nothing)

-- * POST /import/commit

-- | The upper bound on how many rows a single commit will ever
-- process (AUDIT-10) — large enough for a genuine 18-month statement
-- (hundreds, maybe low thousands of rows), small enough that a
-- crafted @rowCount@ can't turn one request into millions of wasted
-- lookups.
maxCommitRows :: Int
maxCommitRows = 5000

handleCommit :: AppEnv -> Request -> DbConn -> IO Response
handleCommit env req conn = do
  accounts <- loadImportContext conn
  categories <- Db.listCategories conn
  stripItems <- Db.loadAccountsStripSnapshot conn
  either id id <$> runExceptT (commitSteps env req conn accounts categories stripItems)

-- | 'handleCommit''s body, as a flat early-exit chain — see the module
-- header. @invalidSubmission@ (a malformed or unrecognizable
-- submission shape: a missing/unparseable field, an unknown or
-- archived target account) always renders at a plain @200@, matching
-- this page's own long-standing convention of reserving @400@ for a
-- submission that *did* parse but whose row-level contents fail
-- re-validation (AUDIT-23) or whose batch write itself rolls back.
-- @stripItems@ is this request's *pre-commit* snapshot, accurate for
-- every early-exit branch below (none of which have written anything
-- yet) — the one success branch re-fetches a fresh one after
-- 'commitImportBatch' actually runs, since that's the one path here
-- that changes account balances.
commitSteps :: AppEnv -> Request -> DbConn -> [Account] -> [Category] -> [AccountStripItem] -> ExceptT Response IO Response
commitSteps env req conn accounts categories stripItems = do
  parsed <- liftIO (parseMultipartCached env req commitParseOptions)
  (params, files) <- either (throwError . htmlResponseStatus status400 . errorForm . Just) pure parsed
  -- AUDIT-24/AUDIT-12: 'parseMultipartCached' may return a parse the
  -- CSRF middleware cached in the Vault under its own, more
  -- permissive 'Api.Middleware.csrfMultipartParseOptions' (up to one
  -- file, for /import/preview's benefit) rather than this handler's
  -- own 'commitParseOptions' (zero files) — a cached parse already
  -- containing a file part would otherwise reach here unchecked.
  -- Defense in depth: reject any file part on this route explicitly,
  -- regardless of which options actually parsed the body.
  unless
    (null files)
    (throwError (htmlResponseStatus status400 (errorForm (Just "This form does not accept file uploads."))))
  let invalidSubmission = htmlResponse (errorForm (Just "Invalid import submission."))
  aid <- maybe (throwError invalidSubmission) pure (lookupParam "targetAccountId" params >>= parseAccountIdText)
  rowCount <- maybe (throwError invalidSubmission) pure (lookupParam "rowCount" params >>= parseIntParam)
  targetAccount <- maybe (throwError invalidSubmission) pure (lookupAccount aid accounts)
  when (isArchived targetAccount) (throwError invalidSubmission)
  let resolved = [resolveCommitRow targetAccount accounts categories params i | i <- [0 .. rowCount - 1]]
      invalidRows = lefts resolved
      inputs = [r | Right (Just r) <- resolved]
  -- AUDIT-23: a checked-but-invalid row (an unselected category, an
  -- archived target, ...) used to be silently dropped here, so "OK: N
  -- row(s) imported" could quietly undercount what the user actually
  -- asked for. Any such row now aborts the whole commit — before
  -- 'commitImportBatch' ever runs — with a 400 naming every offending
  -- row.
  unless
    (null invalidRows)
    (throwError (htmlResponseStatus status400 (errorForm (Just (invalidRowsMessage invalidRows)))))
  result <- liftIO (commitImportBatch conn targetAccount.id inputs)
  case result of
    -- AUDIT-23: commitImportBatch itself rolls back the *entire* batch
    -- on any DomainError (e.g. a concurrent archive mid-batch) instead
    -- of silently discarding just that one row's write.
    Left domainErr -> throwError (htmlResponseStatus status400 (errorForm (Just ("Could not import: " <> domainErrorText domainErr <> " Nothing was imported."))))
    Right (imported, skipped) -> do
      -- The one write in this whole handler: re-fetch the strip so its
      -- balances/uncleared counts reflect what was just imported,
      -- rather than the pre-commit snapshot every earlier branch used.
      freshStripItems <- liftIO (Db.loadAccountsStripSnapshot conn)
      -- Track UX Step UX-3's Payday Allocation CTA: only worth
      -- checking at all when at least one committed row actually had
      -- inflow impact (an Inflow, or a positive categorized line) —
      -- the CTA below re-checks the *real* Ready to Assign anyway, so
      -- this is just "is it worth asking". Uses the *latest* such
      -- row's own month, picked with a total 'foldl'' rather than
      -- partial 'Prelude.maximum' (CLAUDE.md "Total functions only").
      --
      -- Track UX Step UX-4's Contextual Overspending Nudge: grouped by
      -- affected month, since one statement can span more than one
      -- (each committed row's own 'Domain.Types.YearMonth' is just
      -- 'dayToYearMonth' of its own date). Skipped entirely when
      -- @imported == 0@ (every checked row was a duplicate, already
      -- imported) — nothing actually changed this batch, so nudging
      -- about an overspend that predates it would be stale noise on a
      -- re-upload.
      --
      -- UX4-03: both used to each run their own 'Db.loadBudgetHistory'
      -- (the nudge once *per touched month*, on top of that) — up to 4
      -- separate full-ledger snapshots for one commit. One call here,
      -- at whichever touched\/qualifying month is latest, is enough:
      -- 'Domain.Budget.monthsThrough' already folds every month with
      -- any assignment\/transaction activity into the one
      -- @[MonthlyBudget]@ regardless of which single month it's asked
      -- for, so 'paydayCtaIfPositive' and every month's own
      -- 'overspendingNudgeBanner' can all read out of that same list.
      let qualifyingDays = [row.criDay | row <- inputs, hasInflowImpact row]
          touchedByMonth = if imported == 0 then [] else touchedCategoriesByMonth inputs
          candidateYms = map dayToYearMonth qualifyingDays ++ map fst touchedByMonth
      (cta, nudge) <- case candidateYms of
        [] -> pure (mempty, mempty)
        (y : ys) -> do
          (_, _, budgetCategories, budgets, _) <- liftIO (Db.loadBudgetHistory conn (foldl' max y ys))
          let ctaHtml = case qualifyingDays of
                [] -> mempty
                (d : ds) -> paydayCtaIfPositive (dayToYearMonth (foldl' max d ds)) budgets
              nudgeHtml = mconcat (map (nudgeBannerForTouchedMonth env budgetCategories budgets) touchedByMonth)
          pure (ctaHtml, nudgeHtml)
      pure
        ( htmlResponse
            ( wrapPage
                env
                req
                freshStripItems
                (cta <> nudge)
                Nothing
                (Just (summaryText imported skipped))
                (uploadForm (appCsrfToken env) accounts Nothing)
            )
        )
  where
    errorForm msg = wrapPage env req stripItems mempty msg Nothing (uploadForm (appCsrfToken env) accounts Nothing)

-- | Whether a committed row raises Ready to Assign once written — a
-- true inflow always does ('Domain.Budget.accountInflows'); a
-- positive-amount categorized line is kept too (still money landing in
-- the account, even though a 'Domain.Transaction.Categorized'
-- transaction's own amount never touches Ready to Assign directly) —
-- 'Api.View.Common.paydayCtaIfPositive' re-checks the real figure
-- afterwards regardless, so this only ever decides whether it's even
-- worth looking.
hasInflowImpact :: CommitRowInput -> Bool
hasInflowImpact row = row.criAmount > zeroCents && case row.criAction of
  CommitInflow      -> True
  CommitCategory {} -> True
  CommitTransfer {} -> False

-- | Every month a committed 'CommitCategory' row touched, paired with
-- the (deduplicated) 'CategoryId's it touched in that month —
-- 'nudgeBannerForTouchedMonth''s own grouping key.
touchedCategoriesByMonth :: [CommitRowInput] -> [(YearMonth, [CategoryId])]
touchedCategoriesByMonth inputs =
  [ (ym, nub [cid | (m, cid) <- touchedRows, m == ym])
  | ym <- nub (map fst touchedRows)
  ]
  where
    touchedRows = [(dayToYearMonth row.criDay, cid) | row <- inputs, CommitCategory cid <- [row.criAction]]

-- | One month's Contextual Overspending Nudge (Track UX Step UX-4,
-- 'Api.Transactions.overspendingNudgeFor') for an import commit: one
-- banner per still-active, now-overspent touched category in that
-- month, worst shortfall first, exactly like the register's own
-- version — just driven by 'commitImportBatch''s own just-written rows
-- instead of one freshly-submitted split, and purely from the one
-- @[MonthlyBudget]@ 'commitSteps' already loaded (UX4-03) rather than
-- its own separate 'Db.loadBudgetHistory' read per touched month.
nudgeBannerForTouchedMonth :: AppEnv -> [Category] -> [MonthlyBudget] -> (YearMonth, [CategoryId]) -> Html ()
nudgeBannerForTouchedMonth env categories budgets (ym, cids) =
  overspendingNudgeBanner (appCsrfToken env) ym "" categories viewedBudget overspent
  where
    viewedBudget = budgetFor ym budgets
    overspent =
      sortOn
        snd
        [ (cat, available cm)
        | cid <- cids
        , cat <- mapMaybe (\c -> if c.id == cid then Just c else Nothing) categories
        , not (isArchivedCategory cat)
        , cm <- mapMaybe (\m -> if m.categoryId == cid then Just m else Nothing) viewedBudget.categoryMonths
        , available cm < zeroCents
        ]

summaryText :: Int -> Int -> Text
summaryText imported 0 = Text.pack (show imported) <> " row(s) imported."
summaryText imported skipped =
  Text.pack (show imported) <> " row(s) imported (" <> Text.pack (show skipped) <> " already imported, skipped)."

-- | One 1-based row number and a short, specific reason it failed
-- re-validation — e.g. @(3, "missing category selection")@.
invalidRowsMessage :: [(Int, Text)] -> Text
invalidRowsMessage errs =
  "Could not import: nothing was imported. " <> Text.intercalate "; " (map rowMessage errs) <> "."
  where
    rowMessage (rowNum, reason) = "Row " <> Text.pack (show rowNum) <> ": " <> reason

-- | Re-validates and resolves one posted row into a
-- 'Db.Import.CommitRowInput' (AUDIT-10 — every check here runs again
-- at commit time, never trusting what the preview page rendered
-- minutes earlier): @Right Nothing@ for a row that wasn't even
-- checked (silently skipped, same as always); @Left (rowNum, reason)@
-- for a row that *was* checked but is malformed, missing its category
-- selection, or names an invalid\/archived target (AUDIT-23 — this
-- used to be silently dropped as 'Nothing', indistinguishable from an
-- unchecked row); @Right (Just input)@ once it's fully valid.
resolveCommitRow :: Account -> [Account] -> [Category] -> [Param] -> Int -> Either (Int, Text) (Maybe CommitRowInput)
resolveCommitRow targetAccount accounts categories params i
  | not selected = Right Nothing
  | otherwise = either (Left . (,) (i + 1)) (Right . Just) checked
  where
    field suffix = lookupParam (fieldName suffix) params
    selected = field "selected" == Just "on"
    fieldName suffix = "row" <> Text.pack (show i) <> "_" <> suffix

    checked :: Either Text CommitRowInput
    checked = do
      day <- maybe (Left "missing or invalid date") Right (field "date" >>= parseIsoDashedDate)
      amount <- maybe (Left "missing or invalid amount") Right (field "amount" >>= parseSignedEuros)
      when (amount == zeroCents) (Left "amount must not be zero")
      rawPayee <- maybe (Left "missing payee") Right (field "payee")
      payee <- either (const (Left "invalid payee")) Right (validatePayee rawPayee)
      hashRaw <- maybe (Left "missing row hash") Right (field "hash")
      actionText <- maybe (Left "missing action") Right (field "action")
      action <- resolveAction actionText
      pure (CommitRowInput day amount payee (ImportHash hashRaw) action)

    resolveAction :: Text -> Either Text CommitAction
    resolveAction actionText
      | actionText == "inflow" = Right CommitInflow
      | Just catIdText <- Text.stripPrefix "category:" actionText =
          case parseInt64Text catIdText >>= (\cid -> find ((== cid) . (.id)) categories) . CategoryId of
            Just cat | not (isArchivedCategory cat) -> Right (CommitCategory cat.id)
            _ -> Left "selected category no longer exists or is archived"
      | Just otherIdText <- Text.stripPrefix "transfer:" actionText =
          case parseAccountIdText otherIdText >>= \otherId -> lookupAccount otherId accounts of
            Just otherAcc
              | otherAcc.id /= targetAccount.id && not (isArchived otherAcc) && sameBudgetStatus otherAcc targetAccount ->
                  -- Only ever carries a real id when "Domain.Import"'s
                  -- own duplicate classification already matched this
                  -- exact row against an existing transaction on
                  -- *this* account during preview (see
                  -- 'Db.Import.possibleMatch') — a forged id that
                  -- doesn't actually meet AUDIT-11's scoped WHERE
                  -- clause (same account, still a transfer, still
                  -- unhashed) is safely rejected there, not here.
                  Right (CommitTransfer otherAcc.id (field "existingId" >>= parseTransactionIdParam))
            _ -> Left "selected transfer target no longer exists, is archived, or isn't a valid transfer target"
      | actionText == "" = Left "missing category selection"
      | otherwise = Left "invalid action"

-- * Small, shared parsers (no 'Prelude.read')

lookupParam :: Text -> [Param] -> Maybe Text
lookupParam key params = decodeUtf8Lenient <$> lookup (TextEncoding.encodeUtf8 key) params

decodeUtf8Lenient :: BS.ByteString -> Text
decodeUtf8Lenient = TextEncoding.decodeUtf8With TextEncodingError.lenientDecode

parseAccountIdText :: Text -> Maybe AccountId
parseAccountIdText t = AccountId <$> parseStrictInt64 1 maxBound t

parseTransactionIdParam :: Text -> Maybe TransactionId
parseTransactionIdParam t
  | Text.null t = Nothing
  | otherwise = TransactionId <$> parseStrictInt64 1 maxBound t

parseIntParam :: Text -> Maybe Int
parseIntParam = parseStrictInt 0 maxCommitRows

parseInt64Text :: Text -> Maybe Int64
parseInt64Text = parseStrictInt64 1 maxBound

lookupAccount :: AccountId -> [Account] -> Maybe Account
lookupAccount aid = find ((== aid) . (.id))

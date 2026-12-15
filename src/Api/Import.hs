{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Track C's bank-statement importer: @GET \/import@ (upload form),
-- @POST \/import\/preview@ (parse + classify, never writes), and
-- @POST \/import\/commit@ (the only write — a single
-- 'Db.Import.commitImportBatch' transaction, AUDIT-10). Typed Servant
-- routes (MOD-3b), running in 'AppM' and sharing
-- 'Api.View.Common.pageOrFragmentWithStrip' like every other page —
-- @\/import\/preview@\/@\/import\/commit@'s multipart bodies go through
-- 'VaultMultipart' below instead of @servant-multipart@ (the spec's
-- explicit alternative), which still passes through every request via
-- 'Api.Middleware.securityMiddleware' exactly as before, since that
-- wraps the whole Servant 'Network.Wai.Application' in "Api", not just
-- some of its routes. All Lucid rendering lives in 'Api.View.Import'
-- (AUDIT-28); commit-row parsing\/validation lives in 'Api.Import.Form'.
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
-- 'previewSteps'\/'commitSteps' are each written as a flat 'ExceptT'
-- early-exit chain (AUDIT-28): every early exit (a validation failure,
-- a missing field, an archived target) is a fully-rendered alternative
-- 'Lucid.Html' thrown with 'Control.Monad.Except.throwError' instead of
-- another level of nested @case@, and each top-level handler's final
-- line just collapses "early exit" and "success" back into one 'Html'
-- (and, for 'commitSteps' only — the one path that can genuinely fail
-- with a non-200 status — one status code to go with it).
module Api.Import
  ( ImportApi
  , importServer
  , VaultMultipart
  , MultipartVaultKey (..)
  ) where

import Control.Monad (when)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Control.Exception.Safe (tryAny)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Vault.Lazy as Vault
import GHC.TypeLits (KnownNat, Nat, natVal)
import Lucid (Html, renderBS)
import Network.HTTP.Types (hContentType)
import Network.Wai (Request, vault)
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
import Servant.HTML.Lucid (HTML)
import Servant.Server.Internal (DelayedIO, addBodyCheck, delayedFailFatal, withRequest)

import Api.Assets (AssetManifest)
import Api.Error (domainErrorText)
import Api.Form (hoistMaybe, parsePositiveAccountId)
import Api.Import.Form (invalidRowsMessage, lookupAccount, lookupParam, parseIntParam, resolveCommitBatch)
import Api.Monad (AppM, askAssetManifest, askCsrfToken, askWebhookDispatcher, localToday, withConn)
import Api.Nudge (overspendingBannerFor)
import Api.View.Nudge (paydayCtaIfPositive)
import Api.View.Import (payeeRulesSection, previewTable, uploadForm, wrapPage)
import qualified Db.Budget as Db
import qualified Db.Category as Db
import Db.Handle (DbConn)
import qualified Db.PayeeRule as PayeeRule
import qualified Db.Settings as Db
import qualified Db.Transaction as Db
import Db.Import
  ( CommitAction (..)
  , CommitRowInput (..)
  , commitImportBatch
  , loadImportContext
  , loadImportPageSnapshot
  , preparePreview
  )
import Api.Middleware (CsrfToken)
import Domain.Account (Account, buildAccountsStrip, isArchived)
import Domain.Budget (MonthlyBudget)
import Domain.Category (Category)
import Domain.Id (fromListId, fromListIdSet)
import Domain.Import
  ( ImportParseError (..)
  , ParsedStatement (..)
  , StatementFormat (..)
  , normalizeAccountDigits
  , normalizeAccountId
  )
import Domain.Import.AbnTab (parseAbnTab)
import Domain.Import.Camt053 (parseCamt053)
import qualified Domain.Import.Csv as Csv
import Domain.Import.Rules (findMatchingRule)
import Domain.Types (CategoryId, PayeeRuleId, YearMonth, dayToYearMonth, ibanToText, mkIban, zeroCents)
import Domain.Webhook (WebhookEvent (ImportSyncCompletedEvent))
import Infra.Webhook (WebhookDispatcher (dispatchWebhookEvent))

type ImportApi =
  "import" :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "import" :> "preview" :> VaultMultipart 1 10 :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "import" :> "commit" :> VaultMultipart 0 10 :> Post '[HTML] (Html ())
    :<|> "import" :> "rules" :> Capture "id" PayeeRuleId :> "archive" :> Post '[HTML] (Html ())
    :<|> "import" :> "rules" :> Capture "id" PayeeRuleId :> "unarchive" :> Post '[HTML] (Html ())
    :<|> "import" :> "rules" :> Capture "id" PayeeRuleId :> "delete" :> Post '[HTML] (Html ())

importServer :: ServerT ImportApi AppM
importServer =
  importShowFormHandler
    :<|> importPreviewHandler
    :<|> importCommitHandler
    :<|> archivePayeeRuleHandler
    :<|> unarchivePayeeRuleHandler
    :<|> deletePayeeRuleHandler

-- * The 'VaultMultipart' combinator
--
-- A small, clean 'HasServer' combinator (MOD-3b) reading
-- 'Api.Monad.appMultipartVaultKey'\'s cached parse back out of the WAI
-- 'Request'\'s 'Vault.Vault' when 'Api.Middleware.checkFinalCsrf'
-- already put one there (AUDIT-24: the non-JS, no-@X-CSRF-Token@ path
-- already had to parse this exact body in full just to find its
-- @_csrf@ field), otherwise parsing it fresh — either way enforcing
-- @maxFiles@\/@maxFileSizeMiB@'s own cap even against an already-cached
-- parse (AUDIT-12\/AUDIT-24: @\/import\/commit@'s own 0-file cap must
-- still reject a file part that only reached it through the CSRF
-- middleware's own, more permissive cached parse). The actual
-- 'Vault.Key' value is a runtime 'AppEnv' field generated once at boot
-- (@app\/Main.hs@), not a type, so it travels through this combinator
-- via Servant's 'Context' instead — 'MultipartVaultKey' is the
-- 'Context' entry "Api" wraps it in.
data VaultMultipart (maxFiles :: Nat) (maxFileSizeMiB :: Nat)

-- | The 'Context' entry carrying 'Api.Monad.appMultipartVaultKey' down
-- to every 'VaultMultipart' route — see its own Haddock.
newtype MultipartVaultKey = MultipartVaultKey (Vault.Key ([Param], [File LBS.ByteString]))

instance
  ( HasServer api context
  , HasContextEntry context MultipartVaultKey
  , KnownNat maxFiles
  , KnownNat maxFileSizeMiB
  )
  => HasServer (VaultMultipart maxFiles maxFileSizeMiB :> api) context
  where
  type ServerT (VaultMultipart maxFiles maxFileSizeMiB :> api) m =
    ([Param], [File LBS.ByteString]) -> ServerT api m

  route Proxy context subserver =
    route (Proxy :: Proxy api) context (addBodyCheck subserver ctCheck bodyCheck)
    where
      MultipartVaultKey vaultKey = getContextEntry context
      maxFilesInt = fromInteger (natVal (Proxy :: Proxy maxFiles))
      maxFileBytes = fromInteger (natVal (Proxy :: Proxy maxFileSizeMiB)) * 1024 * 1024
      opts = setMaxRequestNumFiles maxFilesInt (setMaxRequestFileSize maxFileBytes defaultParseRequestBodyOptions)

      ctCheck :: DelayedIO ()
      ctCheck = pure ()

      bodyCheck :: () -> DelayedIO ([Param], [File LBS.ByteString])
      bodyCheck () = withRequest $ \req -> do
        parsed <- liftIO (extractMultipart vaultKey opts req)
        case parsed of
          Just result@(_, files)
            | length files <= maxFilesInt
            , all (\(_, f) -> LBS.length (fileContent f) <= maxFileBytes) files ->
                pure result
          _ ->
            delayedFailFatal
              err400
                { errBody = "Could not read this upload; it may be malformed or too large."
                , errHeaders = [(hContentType, "text/plain; charset=utf-8")]
                }

  hoistServerWithContext Proxy pc nt s =
    hoistServerWithContext (Proxy :: Proxy api) pc nt . s

-- | Reads the CSRF middleware's own cached parse out of the vault when
-- it's there, otherwise parses fresh under @opts@ — wrapped in
-- 'tryAny' so a malformed multipart boundary\/header surfaces as a
-- caught 'Nothing' ('Servant.Server.Internal.delayedFailFatal'\'s own
-- @400@), never an unhandled @500@ (AUDIT-12; mirrors the @try@
-- 'Api.Middleware.checkFinalCsrf' already had around its own parse).
extractMultipart
  :: Vault.Key ([Param], [File LBS.ByteString]) -> ParseRequestBodyOptions -> Request -> IO (Maybe ([Param], [File LBS.ByteString]))
extractMultipart key opts req = case Vault.lookup key (vault req) of
  Just cached -> pure (Just cached)
  Nothing -> either (const Nothing) Just <$> tryAny (parseRequestBodyEx opts lbsBackEnd req)

-- * GET /import

importShowFormHandler :: AppM (Html ())
importShowFormHandler = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  withConn (\conn -> renderImportPageConn manifest csrf conn Nothing)

-- | `TG2-02`: the actual page render, run on a 'DbConn' the caller has
-- *already* checked out of the pool — never checks one out itself, so
-- every caller below gets exactly one 'withConn' per request (Track B
-- §1.4's single-checkout invariant) instead of one for its own
-- mutation and a second, separate one for this render. Reads
-- 'Db.Import.loadImportPageSnapshot''s one consistent
-- 'Db.Tx.withReadTx' snapshot (accounts, every transaction, every
-- category, every payee rule) rather than three independent,
-- uncoordinated queries that could each observe a different point in
-- time.
renderImportPageConn :: AssetManifest -> CsrfToken -> DbConn -> Maybe Text -> IO (Html ())
renderImportPageConn manifest csrf conn err = do
  (settings, accounts, txs, categories, rules) <- loadImportPageSnapshot conn
  let stripItems = buildAccountsStrip accounts txs
      content = uploadForm csrf accounts Nothing >> payeeRulesSection csrf categories accounts rules
  pure (wrapPage manifest csrf settings Nothing stripItems mempty err Nothing content)

-- | Idempotent no-op on an unknown id (mirrors
-- 'Api.Recurring.archiveRecurringHandler').
archivePayeeRuleHandler :: PayeeRuleId -> AppM (Html ())
archivePayeeRuleHandler rid = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  withConn $ \conn -> do
    PayeeRule.archivePayeeRule conn rid
    renderImportPageConn manifest csrf conn Nothing

-- | Unlike 'archivePayeeRuleHandler', this has a real failure case
-- (mirrors 'Api.Recurring.unarchiveRecurringHandler'): 'Db.PayeeRule.unarchivePayeeRule'
-- rejects unarchiving onto a target category\/account that's itself
-- archived or missing.
unarchivePayeeRuleHandler :: PayeeRuleId -> AppM (Html ())
unarchivePayeeRuleHandler rid = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  withConn $ \conn -> do
    result <- PayeeRule.unarchivePayeeRule conn rid
    renderImportPageConn manifest csrf conn (either (Just . domainErrorText) (const Nothing) result)

deletePayeeRuleHandler :: PayeeRuleId -> AppM (Html ())
deletePayeeRuleHandler rid = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  withConn $ \conn -> do
    PayeeRule.deletePayeeRule conn rid
    renderImportPageConn manifest csrf conn Nothing

-- | Dispatches a @\/import\/preview@ upload to the right pure parser —
-- CAMT.053 auto-detected by sniffing for an XML prolog\/@\<Document@
-- element, a CSV (Track G Step G-4) either forced by @csvFormatHint@
-- (the upload form's own format-selector radio: @Just "generic"@\/
-- @Just "ynab"@) or auto-detected by its header row
-- ('Domain.Import.Csv.detectCsvPreset'), and everything else falling
-- back to the original ABN AMRO @.TAB@ parser — unchanged from before
-- Step G-4, so neither existing auto-detection path is disturbed by
-- the new one slotting in between them.
parseStatement :: Maybe Text -> LBS.ByteString -> Either ImportParseError ParsedStatement
parseStatement csvFormatHint bytes
  | looksLikeXml bytes = parseCamt053 bytes
  | Just preset <- explicitCsvPreset csvFormatHint = Csv.parseCsv preset bytes
  | Just preset <- Csv.detectCsvPreset bytes = Csv.parseCsv preset bytes
  | otherwise = parseAbnTab bytes

explicitCsvPreset :: Maybe Text -> Maybe Csv.CsvPreset
explicitCsvPreset (Just "generic") = Just Csv.PresetGenericEuBank
explicitCsvPreset (Just "ynab") = Just Csv.PresetYnabRegister
explicitCsvPreset _ = Nothing

looksLikeXml :: LBS.ByteString -> Bool
looksLikeXml bytes = "<?xml" `LBS8.isPrefixOf` trimmed || "<Document" `LBS8.isPrefixOf` trimmed
  where
    trimmed = LBS8.dropWhile (`elem` (" \t\r\n" :: String)) bytes

-- | If the target account already has a linked IBAN, the uploaded
-- statement's own account identifier must match it — otherwise this
-- is almost certainly the wrong account (e.g. importing Savings'
-- statement onto Checking by mistake), per §4.1.
ibanConflict :: Account -> ParsedStatement -> Maybe Text
ibanConflict acc stmt = case stmt.format of
  -- TG4-02: a YNAB "Account" column is always free text (e.g.
  -- "Checking"), never an IBAN — comparing it against a linked
  -- account's real IBAN rejected every YNAB upload unconditionally.
  FormatYnab -> Nothing
  FormatCsv
    -- A Generic CSV's own account column is usually already an IBAN
    -- (ING NL's "Rekening"), but it can also be blank or free text
    -- (no "Rekening"/"account"/"iban" header at all) — only enforce
    -- the mismatch check when stmt.accountRef actually parses as an
    -- IBAN in the first place.
    | Nothing <- mkIban stmt.accountRef -> Nothing
  _ -> checkIbanMatch
  where
    -- Only ever reached for FormatCamt053, FormatAbnAmroTab, or a
    -- FormatCsv row whose own accountRef already parsed as a real IBAN
    -- (the outer case above sends every other case straight to
    -- Nothing) — never FormatYnab, whose "Account" column is always
    -- free text.
    checkIbanMatch = do
      accountIban <- acc.iban
      let normalize = case stmt.format of
            FormatAbnAmroTab -> normalizeAccountDigits
            _ -> normalizeAccountId
      if normalize stmt.accountRef == normalize (ibanToText accountIban)
        then Nothing
        else
          Just
            (acc.name <> " is linked to a different IBAN than this statement (" <> stmt.accountRef <> "). Nothing was imported.")

-- * POST /import/preview

importPreviewHandler :: Maybe Text -> ([Param], [File LBS.ByteString]) -> AppM (Html ())
importPreviewHandler hx multipart = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  either id id <$> runExceptT (previewSteps manifest csrf hx multipart)

-- | 'importPreviewHandler''s body, as a flat early-exit chain — see the
-- module header. Never writes anything (the module header's own
-- "stateless... preview, never writes"), so @stripItems@ fetched once
-- up front stays accurate for every branch here.
previewSteps :: AssetManifest -> CsrfToken -> Maybe Text -> ([Param], [File LBS.ByteString]) -> ExceptT (Html ()) AppM (Html ())
previewSteps manifest csrf hx (params, files) = do
  result <- lift (withConn (runPreviewSteps manifest csrf hx params files))
  either throwError pure result

-- | 'previewSteps''s body, inside the single pool checkout
-- 'previewSteps' now makes (AUDIT-39 -- this used to be 2 separate
-- 'withConn' checkouts: one for @(accounts, stripItems, settings)@,
-- a second, further down, for 'preparePreview'). Every validation step
-- in between (resolving @aid@, the archived-account check, parsing the
-- uploaded file) needs no database access of its own, so nothing here
-- actually depended on being split across two checkouts in the first
-- place.
runPreviewSteps
  :: AssetManifest -> CsrfToken -> Maybe Text -> [Param] -> [File LBS.ByteString] -> DbConn -> IO (Either (Html ()) (Html ()))
runPreviewSteps manifest csrf hx params files conn = runExceptT $ do
  accounts <- liftIO (loadImportContext conn)
  stripItems <- liftIO (Db.loadAccountsStripSnapshot conn)
  settings <- liftIO (Db.getUserSettings conn)
  let errorForm msg = wrapPage manifest csrf settings hx stripItems mempty msg Nothing (uploadForm csrf accounts Nothing)
      reparseErrorPage parseErr = wrapPage manifest csrf settings hx stripItems mempty Nothing Nothing (uploadForm csrf accounts (Just parseErr))
  aid <- hoistMaybe (errorForm (Just "Choose a target account.")) (lookupParam "targetAccountId" params >>= parsePositiveAccountId)
  acc <- hoistMaybe (errorForm (Just "Choose a target account.")) (lookupAccount aid accounts)
  when (isArchived acc) (throwError (errorForm (Just "This account is archived and can no longer receive imports.")))
  fileInfo <- hoistMaybe (errorForm (Just "Choose a file to upload.")) (lookup "statementFile" files)
  let csvFormatHint = lookupParam "csvFormat" params
  stmt <- either (throwError . reparseErrorPage) pure (parseStatement csvFormatHint (fileContent fileInfo))
  case ibanConflict acc stmt of
    Just msg -> throwError (errorForm (Just msg))
    Nothing -> do
      (categories, rules, classified) <- liftIO (preparePreview conn aid stmt.rows)
      let activeCategoryIds = fromListIdSet [c.id | c <- categories]
          activeAccountIds = fromListIdSet [a.id | a <- accounts, not (isArchived a)]
          payeeDefault payee = (.action) <$> findMatchingRule activeCategoryIds activeAccountIds payee rules
      pure (wrapPage manifest csrf settings hx stripItems mempty Nothing Nothing (previewTable csrf acc accounts categories payeeDefault classified))

-- * POST /import/commit

importCommitHandler :: Maybe Text -> ([Param], [File LBS.ByteString]) -> AppM (Html ())
importCommitHandler hx multipart = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  dispatcher <- askWebhookDispatcher
  outcome <- runExceptT (commitSteps manifest csrf dispatcher hx multipart)
  case outcome of
    Right html -> pure html
    Left (200, html) -> pure html
    Left (code, html) ->
      throwError
        err400
          { errHTTPCode = code
          , errBody = renderBS html
          , errHeaders = [(hContentType, "text/html; charset=utf-8")]
          }

-- | 'importCommitHandler''s body, as a flat early-exit chain — see the
-- module header. @invalidSubmission@ (a malformed or unrecognizable
-- submission shape: a missing/unparseable field, an unknown or
-- archived target account) always renders at a plain @200@, matching
-- this page's own long-standing convention of reserving @400@ for a
-- submission that *did* parse but whose row-level contents fail
-- re-validation (AUDIT-23) or whose batch write itself rolls back.
-- @stripItems@ is this request's *pre-commit* snapshot, accurate for
-- every early-exit branch below (none of which have written anything
-- yet) — the one success branch re-fetches a fresh one (folded into
-- the same 'Db.Budget.loadBudgetHistory' read the CTA\/nudge banners
-- already need, MOD-3b — matching 'Api.Transactions') after
-- 'commitImportBatch' actually runs, since that's the one path here
-- that changes account balances.
commitSteps :: AssetManifest -> CsrfToken -> WebhookDispatcher -> Maybe Text -> ([Param], [File LBS.ByteString]) -> ExceptT (Int, Html ()) AppM (Html ())
commitSteps manifest csrf dispatcher hx (params, _files) = do
  result <- lift (withConn (runCommitSteps manifest csrf dispatcher hx params))
  either throwError pure result

-- | 'commitSteps''s body, inside the single pool checkout 'commitSteps'
-- now makes (AUDIT-39 -- this used to be 3 separate 'withConn'
-- checkouts: the initial account\/category\/strip\/settings read,
-- 'commitImportBatch''s own write, and a third, conditional read for
-- the success path's fresh strip\/CTA\/nudge banners). All three now
-- run sequentially against the one connection 'commitSteps' borrows
-- once.
runCommitSteps
  :: AssetManifest -> CsrfToken -> WebhookDispatcher -> Maybe Text -> [Param] -> DbConn -> IO (Either (Int, Html ()) (Html ()))
runCommitSteps manifest csrf dispatcher hx params conn = runExceptT $ do
  accounts <- liftIO (loadImportContext conn)
  categories <- liftIO (Db.listCategories conn)
  stripItems <- liftIO (Db.loadAccountsStripSnapshot conn)
  settings <- liftIO (Db.getUserSettings conn)
  let errorForm msg = wrapPage manifest csrf settings hx stripItems mempty msg Nothing (uploadForm csrf accounts Nothing)
      invalidSubmission = (200, errorForm (Just "Invalid import submission."))
  aid <- maybe (throwError invalidSubmission) pure (lookupParam "targetAccountId" params >>= parsePositiveAccountId)
  rowCount <- maybe (throwError invalidSubmission) pure (lookupParam "rowCount" params >>= parseIntParam)
  targetAccount <- maybe (throwError invalidSubmission) pure (lookupAccount aid accounts)
  when (isArchived targetAccount) (throwError invalidSubmission)
  let accountsById = fromListId [(a.id, a) | a <- accounts]
      categoriesById = fromListId [(c.id, c) | c <- categories]
  -- AUDIT-23: a checked-but-invalid row (an unselected category, an
  -- archived target, ...) used to be silently dropped here, so "OK: N
  -- row(s) imported" could quietly undercount what the user actually
  -- asked for. Any such row now aborts the whole commit — before
  -- 'commitImportBatch' ever runs — with a 400 naming every offending
  -- row.
  inputs <- case resolveCommitBatch targetAccount accountsById categoriesById params rowCount of
    Left invalidRows -> throwError (400, errorForm (Just (invalidRowsMessage invalidRows)))
    Right inputs -> pure inputs
  result <- liftIO (commitImportBatch conn targetAccount.id inputs)
  case result of
    -- AUDIT-23: commitImportBatch itself rolls back the *entire* batch
    -- on any DomainError (e.g. a concurrent archive mid-batch) instead
    -- of silently discarding just that one row's write.
    Left domainErr -> throwError (400, errorForm (Just ("Could not import: " <> domainErrorText domainErr <> " Nothing was imported.")))
    Right (imported, skipped) -> liftIO $ do
      -- Track 9 Step API-3 (§4): strictly after 'commitImportBatch''s
      -- own transaction has already committed above — never allowed to
      -- fail or roll back this response (see 'Infra.Webhook''s module
      -- header).
      dispatcher.dispatchWebhookEvent (ImportSyncCompletedEvent targetAccount.id imported skipped)
      -- Track UX Step UX-3's Payday Allocation CTA: only worth checking
      -- at all when at least one committed row actually had inflow
      -- impact (an Inflow, or a positive categorized line) — the CTA
      -- below re-checks the *real* Ready to Assign anyway, so this is
      -- just "is it worth asking".
      --
      -- Track UX Step UX-4's Contextual Overspending Nudge: grouped by
      -- affected month, since one statement can span more than one.
      -- Skipped entirely when @imported == 0@ (every checked row was a
      -- duplicate, already imported) — nothing actually changed this
      -- batch, so nudging about an overspend that predates it would be
      -- stale noise on a re-upload.
      today <- localToday
      let qualifyingDays = [row.criDay | row <- inputs, hasInflowImpact row]
          touchedByMonth = if imported == 0 then [] else touchedCategoriesByMonth inputs
          candidateYms = map dayToYearMonth qualifyingDays ++ map fst touchedByMonth
          targetYm = foldl' max (dayToYearMonth today) candidateYms
      -- MOD-3b: one 'Db.Budget.loadBudgetHistorySnapshot' read instead
      -- of this success path's old separate 'Db.loadAccountsStripSnapshot'
      -- plus a conditional second read, both now against the same
      -- already-held connection (AUDIT-39) rather than a fresh
      -- 'withConn' checkout — the fresh strip is derived purely via
      -- 'Domain.Account.buildAccountsStrip' from that same snapshot's
      -- accounts\/transactions, matching 'Api.Transactions.renderFragmentWithCta'.
      freshHistory <- Db.loadBudgetHistorySnapshot conn targetYm
      let freshAccounts = freshHistory.accounts
          budgetCategories = freshHistory.categories
          budgets = freshHistory.budgets
          freshTxs = freshHistory.transactions
          freshStripItems = buildAccountsStrip freshAccounts freshTxs
          ctaHtml = case qualifyingDays of
            [] -> mempty
            (d : ds) -> paydayCtaIfPositive (dayToYearMonth (foldl' max d ds)) budgets
          nudgeHtml = foldMap (nudgeBannerForTouchedMonth csrf budgetCategories budgets) touchedByMonth
      pure
        ( wrapPage
            manifest
            csrf
            settings
            hx
            freshStripItems
            (ctaHtml <> nudgeHtml)
            Nothing
            (Just (summaryText imported skipped))
            (uploadForm csrf freshAccounts Nothing)
        )

-- | Whether a committed row raises Ready to Assign once written — a
-- true inflow always does ('Domain.Budget.accountInflows'); a
-- positive-amount categorized line is kept too (still money landing in
-- the account, even though a 'Domain.Transaction.Categorized'
-- transaction's own amount never touches Ready to Assign directly) —
-- 'Api.View.Nudge.paydayCtaIfPositive' re-checks the real figure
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
-- 'Api.Nudge.overspendingBannerFor') for an import commit: one banner
-- per still-active, now-overspent touched category in that month,
-- worst shortfall first, exactly like the register's own version —
-- just driven by 'commitImportBatch''s own just-written rows instead
-- of one freshly-submitted split, and purely from the one
-- @[MonthlyBudget]@ 'commitSteps' already loaded (UX4-03) rather than
-- its own separate 'Db.loadBudgetHistory' read per touched month.
nudgeBannerForTouchedMonth :: CsrfToken -> [Category] -> [MonthlyBudget] -> (YearMonth, [CategoryId]) -> Html ()
nudgeBannerForTouchedMonth csrf categories budgets (ym, cids) =
  overspendingBannerFor csrf "" cids categories budgets ym

summaryText :: Int -> Int -> Text
summaryText imported 0 = Text.pack (show imported) <> " row(s) imported."
summaryText imported skipped =
  Text.pack (show imported) <> " row(s) imported (" <> Text.pack (show skipped) <> " already imported, skipped)."

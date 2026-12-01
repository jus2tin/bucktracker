-- | Track C's bank-statement importer: @GET \/import@ (upload form),
-- @POST \/import\/preview@ (parse + classify, never writes), and
-- @POST \/import\/commit@ (the only write — now a single
-- 'Db.Import.commitImportBatch' transaction, AUDIT-10). Mounted as a
-- single raw WAI 'Application' (@"import" :> 'Raw'@) rather than
-- three typed Servant routes, so the file upload can be parsed with
-- @wai-extra@'s 'parseRequestBodyEx' directly (the spec's explicit
-- alternative to pulling in @servant-multipart@) — it still passes
-- through 'Api.Middleware.securityMiddleware' like every other route,
-- since that wraps the whole 'Application' in "Api", not just the
-- typed Servant routes.
--
-- Stateless like every other page here: nothing about a preview is
-- kept server-side between @\/preview@ and @\/commit@ — every row's
-- date\/amount\/payee\/hash\/chosen action round-trips through hidden
-- form fields, the same way the rest of Bucktracker never needs a
-- session. @\/commit@ re-validates every one of those fields itself
-- (payee, non-zero amount, and that the chosen category\/transfer
-- target still exists and is still active) rather than trusting
-- whatever the preview page rendered minutes ago (AUDIT-10).
module Api.Import
  ( ImportApi
  , importServer
  ) where

import Control.Exception.Safe (tryAny)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Int (Int64)
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Vault.Lazy as Vault
import Database.SQLite.Simple (Connection)
import Lucid
import Lucid.Base (makeAttribute)
import Network.HTTP.Types (Status, status200, status400, status404)
import Network.Wai
  ( Request
  , Response
  , pathInfo
  , requestHeaders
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

import Api.Html (csrfForm_, errorBanner, page, successBanner, xData_, xOn_)
import Api.Middleware (CsrfToken)
import Api.Monad (AppEnv (appCsrfToken, appMultipartVaultKey, appPool), AppM)
import Api.Money (centsToEuroText)
import qualified Db.Account as Db
import qualified Db.Category as Db
import Db.Import (CommitAction (..), CommitRowInput (..), classifyDuplicates, commitImportBatch)
import qualified Db.Pool as Pool
import Domain.Account (Account, isArchived, isOnBudget, sameBudgetStatus)
import Domain.Category (Category, isArchivedCategory)
import Domain.Import
  ( DuplicateStatus (..)
  , ImportParseError (..)
  , ImportedRow (..)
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
  , zeroCents
  )
import Domain.Validation (validatePayee)

type ImportApi = "import" :> Raw

importServer :: AppEnv -> Tagged AppM Application
importServer env = Tagged (importApplication env)

-- | A plain WAI 'Application', not 'AppM': this branch is a Servant
-- 'Raw' endpoint, so there's no per-request 'Api.Monad.withConn'
-- plumbing to reuse — every handler below borrows its own
-- 'Connection' straight off 'appPool' instead (mirroring what
-- 'Api.Monad.withConn' does under the hood, just without the 'AppM'
-- wrapper around it).
importApplication :: AppEnv -> Application
importApplication env req reply = case (requestMethod req, pathInfo req) of
  (m, []) | m == "GET" -> withConn' (handleShowForm env req) >>= reply
  (m, ["preview"]) | m == "POST" -> withConn' (handlePreview env req) >>= reply
  (m, ["commit"]) | m == "POST" -> withConn' (handleCommit env req) >>= reply
  _ -> reply notFound
  where
    withConn' = Pool.withConnection (appPool env)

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

isHxRequest :: Request -> Bool
isHxRequest req = lookup "HX-Request" (requestHeaders req) == Just "true"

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

handleShowForm :: AppEnv -> Request -> Connection -> IO Response
handleShowForm env req conn = do
  accounts <- Db.listAccounts conn
  pure (htmlResponse (wrapPage env req Nothing Nothing (uploadForm (appCsrfToken env) accounts Nothing)))

wrapPage :: AppEnv -> Request -> Maybe Text -> Maybe Text -> Html () -> Html ()
wrapPage env req err successMsg content
  | isHxRequest req = fragment
  | otherwise = page (appCsrfToken env) "Import" fragment
  where
    fragment = div_ [id_ "import-content"] $ do
      errorBanner err
      successBanner successMsg
      content

-- | Only active (non-archived) accounts are offered as an import
-- target (AUDIT-10) — an archived account is meant to be a dead end
-- for new activity, same as it already is for new transactions\/
-- assignments elsewhere.
uploadForm :: CsrfToken -> [Account] -> Maybe ImportParseError -> Html ()
uploadForm csrf accounts parseErr = do
  maybe mempty (errorBanner . Just . parseErrorMessage) parseErr
  csrfForm_
    csrf
    [method_ "post", action_ "/import/preview", enctype_ "multipart/form-data"]
    $ div_ [class_ "form-grid"] $ do
      select_ [name_ "targetAccountId"] (mapM_ accountOption (filter (not . isArchived) accounts))
      input_ [type_ "file", name_ "statementFile", accept_ ".xml,.tab,.txt"]
      button_ [type_ "submit"] "Preview import"
  where
    accountOption :: Account -> Html ()
    accountOption acc = option_ [value_ (idText acc.id)] (toHtml acc.name)

parseErrorMessage :: ImportParseError -> Text
parseErrorMessage err = case err of
  UnsupportedCurrency ccy -> "This statement uses currency " <> ccy <> ", not EUR."
  MalformedXml msg -> "Could not read this CAMT.053 file: " <> msg
  MissingAccountId -> "Could not find an account/IBAN identifier in this statement."
  InvalidTabColumnCount lineNum n ->
    "Line " <> Text.pack (show lineNum) <> " has " <> Text.pack (show n) <> " columns, expected 8."
  InconsistentRowBalances lineNum ->
    "Line " <> Text.pack (show lineNum) <> "'s running balance doesn't add up — this file may be corrupted."
  InvalidTabDate lineNum field' -> "Line " <> Text.pack (show lineNum) <> " has an invalid date: " <> field'
  InvalidTabAmount lineNum field' -> "Line " <> Text.pack (show lineNum) <> " has an invalid amount: " <> field'
  EmptyStatement -> "This file has no transaction rows to import."

-- * POST /import/preview

handlePreview :: AppEnv -> Request -> Connection -> IO Response
handlePreview env req conn = do
  accounts <- Db.listAccounts conn
  parsed <- parseMultipartCached env req previewParseOptions
  case parsed of
    Left reason ->
      pure (htmlResponseStatus status400 (wrapPage env req (Just reason) Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
    Right (params, files) -> do
      let noFile = pure (htmlResponse (wrapPage env req (Just "Choose a file to upload.") Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
          noAccount = pure (htmlResponse (wrapPage env req (Just "Choose a target account.") Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
          archivedAccountErr =
            pure (htmlResponse (wrapPage env req (Just "This account is archived and can no longer receive imports.") Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
      case lookupParam "targetAccountId" params >>= parseAccountIdText of
        Nothing -> noAccount
        Just aid -> case lookupAccount aid accounts of
          Nothing -> noAccount
          Just acc
            | isArchived acc -> archivedAccountErr
            | otherwise -> case lookup "statementFile" files of
                Nothing -> noFile
                Just fileInfo -> case parseStatement (fileContent fileInfo) of
                  Left parseErr -> pure (htmlResponse (wrapPage env req Nothing Nothing (uploadForm (appCsrfToken env) accounts (Just parseErr))))
                  Right stmt -> case ibanConflict acc stmt of
                    Just msg -> pure (htmlResponse (wrapPage env req (Just msg) Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
                    Nothing -> do
                      classified <- classifyDuplicates conn aid (stmt.rows)
                      categories <- filter (not . isArchivedCategory) <$> Db.listCategories conn
                      pure (htmlResponse (wrapPage env req Nothing Nothing (previewTable (appCsrfToken env) acc accounts categories classified)))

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
  if normalize (stmt.accountRef) == normalize accountIban
    then Nothing
    else
      Just
        (acc.name <> " is linked to a different IBAN than this statement (" <> stmt.accountRef <> "). Nothing was imported.")

previewTable :: CsrfToken -> Account -> [Account] -> [Category] -> [(ImportedRow, DuplicateStatus)] -> Html ()
previewTable csrf targetAccount otherAccounts categories classified =
  csrfForm_ csrf [method_ "post", action_ "/import/commit", xData_ "importPreview()"] $ do
    input_ [type_ "hidden", name_ "targetAccountId", value_ (idText targetAccount.id)]
    input_ [type_ "hidden", name_ "rowCount", value_ (Text.pack (show (length submittable)))]
    div_ [class_ "table-wrapper"] $
      table_ $ do
        thead_ $
          tr_ $ do
            th_ ""
            th_ "Date"
            th_ [class_ "amount"] "Amount"
            th_ "Payee"
            th_ "Action"
        tbody_ $ do
          mapM_ (duplicateRow . fst) duplicates
          mapM_ (uncurry previewRow) (zip [0 ..] submittable)
    button_ [type_ "submit"] "Import selected rows"
  where
    (duplicates, submittable) = (filter isExactDuplicate classified, filter (not . isExactDuplicate) classified)
    isExactDuplicate (_, status) = status == ExactDuplicate

    duplicateRow :: ImportedRow -> Html ()
    duplicateRow row = tr_ [class_ "import-row-duplicate"] $ do
      td_ ""
      td_ (toHtml (show (row.bookingDate)))
      td_ [class_ "amount"] (toHtml (centsToEuroText (row.amount)))
      td_ (toHtml (row.suggestedPayee))
      td_ "Already imported — skipped"

    previewRow :: Int -> (ImportedRow, DuplicateStatus) -> Html ()
    previewRow i (row, status) = tr_ $ do
      td_ (input_ ([type_ "checkbox", name_ (fieldName i "selected"), value_ "on"] ++ [checked_ | isNewEntry status]))
      td_ (hiddenAnd (fieldName i "date") (Text.pack (show (row.bookingDate))) (toHtml (show (row.bookingDate))))
      td_ [class_ "amount"] (hiddenAnd (fieldName i "amount") (centsToEuroText (row.amount)) (toHtml (centsToEuroText (row.amount))))
      td_ (hiddenAnd (fieldName i "payee") (row.suggestedPayee) (toHtml (row.suggestedPayee)))
      td_ $ do
        input_ [type_ "hidden", name_ (fieldName i "hash"), value_ (hashText (row.importHash))]
        input_ [type_ "hidden", name_ (fieldName i "existingId"), value_ (existingIdText status)]
        if isOnBudget targetAccount
          then actionSelect i row
          else input_ [type_ "hidden", name_ (fieldName i "action"), value_ "inflow"]
        possibleDuplicateNote status

    isNewEntry :: DuplicateStatus -> Bool
    isNewEntry NewEntry = True
    isNewEntry _ = False

    existingIdText :: DuplicateStatus -> Text
    existingIdText (PossibleDuplicate (TransactionId tid) _ _) = Text.pack (show tid)
    existingIdText _ = ""

    possibleDuplicateNote :: DuplicateStatus -> Html ()
    possibleDuplicateNote (PossibleDuplicate _ day payee) =
      p_ ("Matches existing " <> toHtml payee <> " on " <> toHtml (show day))
    possibleDuplicateNote _ = mempty

    -- | AUDIT-13: at most one @\<option\>@ ever carries @selected=""@
    -- — the matched transfer target, the "Inflow" option, or (when
    -- neither applies and the amount is negative) a disabled
    -- placeholder forcing an explicit category choice. Categories
    -- themselves are never auto-selected, so @mapM_ categoryOption@
    -- below can never add a second @selected@ to the same @\<select\>@.
    actionSelect :: Int -> ImportedRow -> Html ()
    actionSelect i row = select_ [name_ (fieldName i "action"), dataPayee_ (row.suggestedPayee), xOn_ "change" "applyToSamePayee($event)"] $ do
      case matchingAccount row of
        Just other ->
          option_ [value_ ("transfer:" <> idText other.id), selected_ ""] (toHtml ("Transfer -> " <> other.name))
        Nothing -> mempty
      let noTransferMatch = isNothing (matchingAccount row)
      if row.amount > zeroCents
        then option_ ([value_ "inflow"] ++ [selected_ "" | noTransferMatch]) "Inflow (Ready to Assign)"
        else mempty
      when (noTransferMatch && row.amount <= zeroCents) $
        option_ [value_ "", selected_ "", disabled_ ""] "-- Choose a category --"
      mapM_ categoryOption categories

    categoryOption :: Category -> Html ()
    categoryOption cat = option_ [value_ ("category:" <> categoryIdText cat.id)] (toHtml cat.name)

    -- | AUDIT-14: a counterparty-IBAN match only pre-selects
    -- "Transfer -> ..." when the other account is genuinely a usable
    -- transfer target — not @targetAccount@ itself, not archived, and
    -- the same on-budget\/tracking status (the same rule
    -- 'Db.Transaction.insertTransfer' enforces at write time, checked
    -- here too so the UI never pre-selects something commit would
    -- just as silently reject).
    matchingAccount :: ImportedRow -> Maybe Account
    matchingAccount row = do
      iban <- row.counterpartyIban
      let normalized = normalizeAccountId iban
      find
        (\acc -> acc.iban == Just normalized && acc.id /= targetAccount.id && not (isArchived acc) && sameBudgetStatus acc targetAccount)
        otherAccounts

    hiddenAnd :: Text -> Text -> Html () -> Html ()
    hiddenAnd fieldNm val displayed = do
      input_ [type_ "hidden", name_ fieldNm, value_ val]
      displayed

    fieldName :: Int -> Text -> Text
    fieldName i suffix = "row" <> Text.pack (show i) <> "_" <> suffix

hashText :: ImportHash -> Text
hashText (ImportHash t) = t

-- | @data-payee@ — the raw payee text the Alpine @applyToSamePayee@
-- component (@static\/app.js@) reads off the changed @\<select\>@ to
-- find every *other* row's select sharing the same payee, so it never
-- needs a dynamically interpolated @x-on@ expression (DECISIONS.md
-- §12; AUDIT-06.1-style).
dataPayee_ :: Text -> Attribute
dataPayee_ = makeAttribute "data-payee"

idText :: AccountId -> Text
idText (AccountId i) = Text.pack (show i)

categoryIdText :: CategoryId -> Text
categoryIdText (CategoryId i) = Text.pack (show i)

-- * POST /import/commit

-- | The upper bound on how many rows a single commit will ever
-- process (AUDIT-10) — large enough for a genuine 18-month statement
-- (hundreds, maybe low thousands of rows), small enough that a
-- crafted @rowCount@ can't turn one request into millions of wasted
-- lookups.
maxCommitRows :: Int
maxCommitRows = 5000

handleCommit :: AppEnv -> Request -> Connection -> IO Response
handleCommit env req conn = do
  accounts <- Db.listAccounts conn
  categories <- Db.listCategories conn
  parsed <- parseMultipartCached env req commitParseOptions
  case parsed of
    Left reason ->
      pure (htmlResponseStatus status400 (wrapPage env req (Just reason) Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
    -- AUDIT-24/AUDIT-12: 'parseMultipartCached' may return a parse the
    -- CSRF middleware cached in the Vault under its own, more
    -- permissive 'Api.Middleware.csrfMultipartParseOptions' (up to one
    -- file, for /import/preview's benefit) rather than this handler's
    -- own 'commitParseOptions' (zero files) — a cached parse already
    -- containing a file part would otherwise reach here unchecked.
    -- Defense in depth: reject any file part on this route explicitly,
    -- regardless of which options actually parsed the body.
    Right (_params, files) | not (null files) ->
      pure (htmlResponseStatus status400 (wrapPage env req (Just "This form does not accept file uploads.") Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
    Right (params, _files) -> handleCommitParsed env req conn accounts categories params

-- | 'handleCommit''s body once the request's fields have been parsed
-- (whether freshly or from the 'Vault.Vault' cache) — split out purely
-- so that parse step's own 'Left' branch doesn't have to share this
-- one's indentation.
handleCommitParsed :: AppEnv -> Request -> Connection -> [Account] -> [Category] -> [Param] -> IO Response
handleCommitParsed env req conn accounts categories params = do
  let invalidSubmission = htmlResponse (wrapPage env req (Just "Invalid import submission.") Nothing (uploadForm (appCsrfToken env) accounts Nothing))
  case (lookupParam "targetAccountId" params >>= parseAccountIdText, lookupParam "rowCount" params >>= parseIntParam) of
    (Just aid, Just rowCount)
      | rowCount < 0 || rowCount > maxCommitRows -> pure invalidSubmission
      | Just targetAccount <- lookupAccount aid accounts, not (isArchived targetAccount) -> do
          let resolved = [resolveCommitRow targetAccount accounts categories params i | i <- [0 .. rowCount - 1]]
              invalidRows = [err | Left err <- resolved]
              inputs = [r | Right (Just r) <- resolved]
          -- AUDIT-23: a checked-but-invalid row (an unselected
          -- category, an archived target, ...) used to be silently
          -- dropped here, so "OK: N row(s) imported" could quietly
          -- undercount what the user actually asked for. Any such row
          -- now aborts the whole commit — before 'commitImportBatch'
          -- ever runs — with a 400 naming every offending row.
          if not (null invalidRows)
            then
              pure
                ( htmlResponseStatus
                    status400
                    (wrapPage env req (Just (invalidRowsMessage invalidRows)) Nothing (uploadForm (appCsrfToken env) accounts Nothing))
                )
            else do
              result <- commitImportBatch conn targetAccount.id inputs
              case result of
                -- AUDIT-23: commitImportBatch itself now rolls back
                -- the *entire* batch on any DomainError (e.g. a
                -- concurrent archive mid-batch) instead of silently
                -- discarding just that one row's write.
                Left _ ->
                  pure
                    ( htmlResponseStatus
                        status400
                        (wrapPage env req (Just "Could not import: nothing was imported. Please try again.") Nothing (uploadForm (appCsrfToken env) accounts Nothing))
                    )
                Right (imported, skipped) ->
                  pure
                    ( htmlResponse
                        (wrapPage env req Nothing (Just (summaryText imported skipped)) (uploadForm (appCsrfToken env) accounts Nothing))
                    )
      | otherwise -> pure invalidSubmission
    _ -> pure invalidSubmission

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
          case CategoryId <$> parseInt64Text catIdText >>= \cid -> find ((== cid) . (.id)) categories of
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

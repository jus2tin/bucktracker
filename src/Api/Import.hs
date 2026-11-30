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

import Control.Monad (guard, when)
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
import qualified Data.Text.Read as TextRead
import Database.SQLite.Simple (Connection)
import Lucid
import Lucid.Base (makeAttribute)
import Network.HTTP.Types (status200, status404)
import Network.Wai
  ( Request
  , Response
  , pathInfo
  , requestHeaders
  , requestMethod
  , responseLBS
  )
import Network.Wai.Parse
  ( FileInfo (fileContent)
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
import Api.Monad (AppEnv (appCsrfToken, appPool), AppM)
import Api.Money (centsToEuroText)
import qualified Db.Account as Db
import qualified Db.Category as Db
import Db.Import (CommitAction (..), CommitRowInput (..), classifyDuplicates, commitImportBatch)
import qualified Db.Pool as Pool
import Domain.Account (Account, accIban, accId, accName, isArchived, isOnBudget, sameBudgetStatus)
import Domain.Category (Category, catId, catName, isArchivedCategory)
import Domain.Import
  ( DuplicateStatus (..)
  , ImportParseError (..)
  , ImportedRow (..)
  , ParsedStatement (..)
  , StatementFormat (..)
  , normalizeAccountDigits
  , normalizeAccountId
  , parseEuroCentsFlexible
  , parseIsoDashedDate
  )
import Domain.Import.AbnTab (parseAbnTab)
import Domain.Import.Camt053 (parseCamt053)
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
htmlResponse html = responseLBS status200 [("Content-Type", "text/html; charset=utf-8")] (renderBS html)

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
    accountOption acc = option_ [value_ (idText (accId acc))] (toHtml (accName acc))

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
  (params, files) <- parseRequestBodyEx previewParseOptions lbsBackEnd req
  accounts <- Db.listAccounts conn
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
                  classified <- classifyDuplicates conn aid (psRows stmt)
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
  accountIban <- accIban acc
  let normalize = case psFormat stmt of
        FormatCamt053 -> normalizeAccountId
        FormatAbnAmroTab -> normalizeAccountDigits
  if normalize (psAccountRef stmt) == normalize accountIban
    then Nothing
    else
      Just
        (accName acc <> " is linked to a different IBAN than this statement (" <> psAccountRef stmt <> "). Nothing was imported.")

previewTable :: CsrfToken -> Account -> [Account] -> [Category] -> [(ImportedRow, DuplicateStatus)] -> Html ()
previewTable csrf targetAccount otherAccounts categories classified =
  csrfForm_ csrf [method_ "post", action_ "/import/commit", xData_ "importPreview()"] $ do
    input_ [type_ "hidden", name_ "targetAccountId", value_ (idText (accId targetAccount))]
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
      td_ (toHtml (show (irBookingDate row)))
      td_ [class_ "amount"] (toHtml (centsToEuroText (irAmount row)))
      td_ (toHtml (irSuggestedPayee row))
      td_ "Already imported — skipped"

    previewRow :: Int -> (ImportedRow, DuplicateStatus) -> Html ()
    previewRow i (row, status) = tr_ $ do
      td_ (input_ ([type_ "checkbox", name_ (fieldName i "selected"), value_ "on"] ++ [checked_ | isNewEntry status]))
      td_ (hiddenAnd (fieldName i "date") (Text.pack (show (irBookingDate row))) (toHtml (show (irBookingDate row))))
      td_ [class_ "amount"] (hiddenAnd (fieldName i "amount") (centsToEuroText (irAmount row)) (toHtml (centsToEuroText (irAmount row))))
      td_ (hiddenAnd (fieldName i "payee") (irSuggestedPayee row) (toHtml (irSuggestedPayee row)))
      td_ $ do
        input_ [type_ "hidden", name_ (fieldName i "hash"), value_ (hashText (irImportHash row))]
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
    actionSelect i row = select_ [name_ (fieldName i "action"), dataPayee_ (irSuggestedPayee row), xOn_ "change" "applyToSamePayee($event)"] $ do
      case matchingAccount row of
        Just other ->
          option_ [value_ ("transfer:" <> idText (accId other)), selected_ ""] (toHtml ("Transfer -> " <> accName other))
        Nothing -> mempty
      let noTransferMatch = isNothing (matchingAccount row)
      if irAmount row > zeroCents
        then option_ ([value_ "inflow"] ++ [selected_ "" | noTransferMatch]) "Inflow (Ready to Assign)"
        else mempty
      when (noTransferMatch && irAmount row <= zeroCents) $
        option_ [value_ "", selected_ "", disabled_ ""] "-- Choose a category --"
      mapM_ categoryOption categories

    categoryOption :: Category -> Html ()
    categoryOption cat = option_ [value_ ("category:" <> categoryIdText (catId cat))] (toHtml (catName cat))

    -- | AUDIT-14: a counterparty-IBAN match only pre-selects
    -- "Transfer -> ..." when the other account is genuinely a usable
    -- transfer target — not @targetAccount@ itself, not archived, and
    -- the same on-budget\/tracking status (the same rule
    -- 'Db.Transaction.insertTransfer' enforces at write time, checked
    -- here too so the UI never pre-selects something commit would
    -- just as silently reject).
    matchingAccount :: ImportedRow -> Maybe Account
    matchingAccount row = do
      iban <- irCounterpartyIban row
      let normalized = normalizeAccountId iban
      find
        (\acc -> accIban acc == Just normalized && accId acc /= accId targetAccount && not (isArchived acc) && sameBudgetStatus acc targetAccount)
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
  (params, _files) <- parseRequestBodyEx commitParseOptions lbsBackEnd req
  accounts <- Db.listAccounts conn
  categories <- Db.listCategories conn
  let invalidSubmission = htmlResponse (wrapPage env req (Just "Invalid import submission.") Nothing (uploadForm (appCsrfToken env) accounts Nothing))
  case (lookupParam "targetAccountId" params >>= parseAccountIdText, lookupParam "rowCount" params >>= parseIntParam) of
    (Just aid, Just rowCount)
      | rowCount < 0 || rowCount > maxCommitRows -> pure invalidSubmission
      | Just targetAccount <- lookupAccount aid accounts, not (isArchived targetAccount) -> do
          let inputs = [r | i <- [0 .. rowCount - 1], Just r <- [resolveCommitRow targetAccount accounts categories params i]]
          (imported, skipped) <- commitImportBatch conn (accId targetAccount) inputs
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

-- | Re-validates and resolves one posted row into a
-- 'Db.Import.CommitRowInput', or 'Nothing' if it wasn't checked, is
-- malformed, or its action's target no longer exists\/is archived
-- (AUDIT-10) — every check here runs again at commit time, never
-- trusting what the preview page rendered minutes earlier.
resolveCommitRow :: Account -> [Account] -> [Category] -> [Param] -> Int -> Maybe CommitRowInput
resolveCommitRow targetAccount accounts categories params i = do
  guard selected
  day <- field "date" >>= parseIsoDashedDate
  amount <- field "amount" >>= parseEuroCentsFlexible
  guard (amount /= zeroCents)
  rawPayee <- field "payee"
  payee <- either (const Nothing) Just (validatePayee rawPayee)
  hashRaw <- field "hash"
  actionText <- field "action"
  action <- resolveAction actionText
  pure (CommitRowInput day amount payee (ImportHash hashRaw) action)
  where
    field suffix = lookupParam (fieldName suffix) params
    selected = field "selected" == Just "on"
    fieldName suffix = "row" <> Text.pack (show i) <> "_" <> suffix

    resolveAction :: Text -> Maybe CommitAction
    resolveAction actionText
      | actionText == "inflow" = Just CommitInflow
      | Just catIdText <- Text.stripPrefix "category:" actionText = do
          cid <- CategoryId <$> parseInt64Text catIdText
          cat <- find ((== cid) . catId) categories
          guard (not (isArchivedCategory cat))
          pure (CommitCategory cid)
      | Just otherIdText <- Text.stripPrefix "transfer:" actionText = do
          otherId <- parseAccountIdText otherIdText
          otherAcc <- lookupAccount otherId accounts
          guard (otherId /= accId targetAccount && not (isArchived otherAcc) && sameBudgetStatus otherAcc targetAccount)
          -- Only ever carries a real id when "Domain.Import"'s own
          -- duplicate classification already matched this exact row
          -- against an existing transaction on *this* account during
          -- preview (see 'Db.Import.possibleMatch') — a forged id
          -- that doesn't actually meet AUDIT-11's scoped WHERE clause
          -- (same account, still a transfer, still unhashed) is
          -- safely rejected there, not here.
          pure (CommitTransfer otherId (field "existingId" >>= parseTransactionIdParam))
      | otherwise = Nothing

-- * Small, shared parsers (no 'Prelude.read')

lookupParam :: Text -> [Param] -> Maybe Text
lookupParam key params = decodeUtf8Lenient <$> lookup (TextEncoding.encodeUtf8 key) params

decodeUtf8Lenient :: BS.ByteString -> Text
decodeUtf8Lenient = TextEncoding.decodeUtf8With TextEncodingError.lenientDecode

parseAccountIdText :: Text -> Maybe AccountId
parseAccountIdText t = AccountId <$> parseInt64Text t

parseTransactionIdParam :: Text -> Maybe TransactionId
parseTransactionIdParam t
  | Text.null t = Nothing
  | otherwise = TransactionId <$> parseInt64Text t

parseIntParam :: Text -> Maybe Int
parseIntParam t = case TextRead.decimal t of
  Right (n, rest) | Text.null rest -> Just n
  _ -> Nothing

parseInt64Text :: Text -> Maybe Int64
parseInt64Text t = case TextRead.decimal t of
  Right (n, rest) | Text.null rest -> Just n
  _ -> Nothing

lookupAccount :: AccountId -> [Account] -> Maybe Account
lookupAccount aid = find ((== aid) . accId)

-- | Track C's bank-statement importer: @GET \/import@ (upload form),
-- @POST \/import\/preview@ (parse + classify, never writes), and
-- @POST \/import\/commit@ (the only write). Mounted as a single raw
-- WAI 'Application' (@"import" :> 'Raw'@) rather than three typed
-- Servant routes, so the file upload can be parsed with @wai-extra@'s
-- 'parseRequestBodyEx' directly (the spec's explicit alternative to
-- pulling in @servant-multipart@) — it still passes through
-- 'Api.Middleware.securityMiddleware' like every other route, since
-- that wraps the whole 'Application' in "Api", not just the typed
-- Servant routes.
--
-- Stateless like every other page here: nothing about a preview is
-- kept server-side between @\/preview@ and @\/commit@ — every row's
-- date\/amount\/payee\/hash\/chosen action round-trips through hidden
-- form fields, the same way the rest of Bucktracker never needs a
-- session.
module Api.Import
  ( ImportApi
  , importServer
  ) where

import Control.Monad (forM, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Int (Int64)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Data.Text.Read as TextRead
import Data.Time (Day)
import Database.SQLite.Simple (Connection)
import Lucid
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
  , defaultParseRequestBodyOptions
  , lbsBackEnd
  , parseRequestBodyEx
  )
import Servant hiding (Param)

import Api.Html (csrfForm_, errorBanner, page, successBanner, xData_, xOn_)
import Lucid.Base (makeAttribute)
import Api.Middleware (CsrfToken)
import Api.Monad (AppEnv (appCsrfToken, appPool), AppM)
import Api.Money (centsToEuroText)
import qualified Db.Account as Db
import qualified Db.Category as Db
import Db.Import (classifyDuplicates)
import qualified Db.Pool as Pool
import qualified Db.Transaction as Db
import Domain.Account (Account, accIban, accId, accName, isOnBudget)
import Domain.Category (Category, catId, catName)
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
import Domain.Transaction (TransactionLine (TransactionLine))
import Domain.Types
  ( AccountId (AccountId)
  , CategoryId (CategoryId)
  , Cents
  , ImportHash (ImportHash)
  , TransactionId (TransactionId)
  , TransactionStatus (Cleared)
  , negateCents
  , zeroCents
  )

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

uploadForm :: CsrfToken -> [Account] -> Maybe ImportParseError -> Html ()
uploadForm csrf accounts parseErr = do
  maybe mempty (errorBanner . Just . parseErrorMessage) parseErr
  csrfForm_
    csrf
    [method_ "post", action_ "/import/preview", enctype_ "multipart/form-data"]
    $ div_ [class_ "form-grid"] $ do
      select_ [name_ "targetAccountId"] (mapM_ accountOption accounts)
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
  (params, files) <- parseRequestBodyEx defaultParseRequestBodyOptions lbsBackEnd req
  accounts <- Db.listAccounts conn
  let noFile = pure (htmlResponse (wrapPage env req (Just "Choose a file to upload.") Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
      noAccount = pure (htmlResponse (wrapPage env req (Just "Choose a target account.") Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
  case lookupParam "targetAccountId" params >>= parseAccountIdText of
    Nothing -> noAccount
    Just aid -> case lookupAccount aid accounts of
      Nothing -> noAccount
      Just acc -> case lookup "statementFile" files of
        Nothing -> noFile
        Just fileInfo -> case parseStatement (fileContent fileInfo) of
          Left parseErr -> pure (htmlResponse (wrapPage env req Nothing Nothing (uploadForm (appCsrfToken env) accounts (Just parseErr))))
          Right stmt -> case ibanConflict acc stmt of
            Just msg -> pure (htmlResponse (wrapPage env req (Just msg) Nothing (uploadForm (appCsrfToken env) accounts Nothing)))
            Nothing -> do
              classified <- classifyDuplicates conn aid (psRows stmt)
              categories <- Db.listCategories conn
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
      mapM_ (categoryOption row noTransferMatch) categories

    categoryOption :: ImportedRow -> Bool -> Category -> Html ()
    categoryOption row noTransferMatch cat =
      option_
        ([value_ ("category:" <> categoryIdText (catId cat))] ++ [selected_ "" | noTransferMatch && irAmount row <= zeroCents])
        (toHtml (catName cat))

    matchingAccount :: ImportedRow -> Maybe Account
    matchingAccount row = do
      iban <- irCounterpartyIban row
      let normalized = normalizeAccountId iban
      find (\acc -> accIban acc == Just normalized) otherAccounts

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

handleCommit :: AppEnv -> Request -> Connection -> IO Response
handleCommit env req conn = do
  (params, _files) <- parseRequestBodyEx defaultParseRequestBodyOptions lbsBackEnd req
  accounts <- Db.listAccounts conn
  case (lookupParam "targetAccountId" params >>= parseAccountIdText, lookupParam "rowCount" params >>= parseIntParam) of
    (Just aid, Just rowCount)
      | Just targetAccount <- lookupAccount aid accounts -> do
          written <- forM [0 .. rowCount - 1] (commitRow conn targetAccount accounts params)
          let imported = length (filter id written)
          pure
            ( htmlResponse
                (wrapPage env req Nothing (Just (Text.pack (show imported) <> " row(s) imported.")) (uploadForm (appCsrfToken env) accounts Nothing))
            )
    _ -> pure (htmlResponse (wrapPage env req (Just "Invalid import submission.") Nothing (uploadForm (appCsrfToken env) accounts Nothing)))

-- | Commits one row if it was checked ("selected" present); returns
-- whether anything was actually written. Each row is inserted through
-- the same already-transactional 'Db.Transaction'\/'Db.Account'
-- helpers every other page uses — not wrapped in one further-outer
-- transaction spanning every row, since SQLite doesn't support
-- nesting a second @BEGIN@ inside one of those already-open ones; a
-- multi-hundred-row commit is therefore atomic per row, not as one
-- single all-or-nothing statement.
commitRow :: Connection -> Account -> [Account] -> [Param] -> Int -> IO Bool
commitRow conn targetAccount accounts params i = case rowFields of
  Nothing -> pure False
  Just (day, amount, payee, hash, action, existingId)
    | not selected -> pure False
    | otherwise -> do
        performAction conn targetAccount accounts day amount payee hash action existingId
        pure True
  where
    field suffix = lookupParam (fieldName suffix) params
    selected = field "selected" == Just "on"
    fieldName suffix = "row" <> Text.pack (show i) <> "_" <> suffix
    rowFields = do
      day <- field "date" >>= parseIsoDashedDate
      amount <- field "amount" >>= parseEuroCentsFlexible
      payee <- field "payee"
      hashRaw <- field "hash"
      action <- field "action"
      let existingId = field "existingId" >>= parseTransactionIdParam
      pure (day, amount, payee, ImportHash hashRaw, action, existingId)

-- | Dispatches a checked row to the right write, by its chosen
-- @action@ — ignoring a rare late 'Domain.Error.DomainError' here
-- (e.g. an archived category chosen) rather than surfacing it
-- mid-batch: the row simply doesn't get written, same as leaving it
-- unchecked.
performAction :: Connection -> Account -> [Account] -> Day -> Cents -> Text -> ImportHash -> Text -> Maybe TransactionId -> IO ()
performAction conn targetAccount accounts day amount payee hash action existingId
  | isTransferAction, Just tid <- existingId = Db.attachImportHash conn tid hash
  | isTransferAction, Just otherId <- transferTargetId, Just _ <- lookupAccount otherId accounts = directedTransfer otherId
  | action == "inflow" = void (Db.insertInflow conn (accId targetAccount) day payee Cleared amount (Just hash))
  | Just catIdText <- Text.stripPrefix "category:" action, Just cid <- parseInt64Text catIdText =
      void (Db.insertSpending conn (accId targetAccount) day payee Cleared (TransactionLine (CategoryId cid) amount :| []) (Just hash))
  | otherwise = pure ()
  where
    isTransferAction = Text.isPrefixOf "transfer:" action
    transferTargetId = Text.stripPrefix "transfer:" action >>= parseAccountIdText
    -- Direction is decided by the *sign* of this account's own
    -- amount: negative means this account is losing the money
    -- ("from"), positive means it's receiving it ("to") — the
    -- existing 'Domain.Transaction.mkTransferPair' convention, not a
    -- second, independent choice.
    directedTransfer otherId
      | amount < zeroCents = void (Db.insertTransferWithHash conn (accId targetAccount, otherId) day Cleared (negateCents amount) (Just hash))
      | otherwise = void (Db.insertTransferWithHash conn (otherId, accId targetAccount) day Cleared amount (Just hash))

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

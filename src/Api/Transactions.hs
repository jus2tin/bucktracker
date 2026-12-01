-- | Routes and handlers for transactions: HTTP translation only
-- (CLAUDE.md "Architecture") — the real logic lives in
-- 'Db.Transaction'/'Domain.Transaction', and all Lucid rendering lives
-- in 'Api.View.Transactions'/'Api.View.Transactions.Forms' (AUDIT-27).
--
-- A split line's amount is *signed*: a positive amount is the usual
-- expense portion, a negative one is a refund/credit against that
-- category — the same 'negateCents' that turns a typed @40.00@ into a
-- stored @-€40@ turns a typed @-15.00@ into a stored @+€15@, so
-- refunds needed no change to that convention, only to the parser
-- accepting a sign at all. An inflow's amount is signed too (negative
-- = an opening-balance correction, still never zero); a transfer's
-- stays strictly positive (the direction is already chosen by which
-- account is "from"/"to"). A mutating action always returns to the
-- default view (today's month, no filter) rather than threading the
-- viewed month/filter back through every form.
--
-- An edit form always keeps showing a transaction's *existing*
-- account/category even if it's since been archived
-- ('Api.View.Transactions.Forms.accountChoices'\/'categoryChoices'),
-- but may never *move* it onto a *different*, newly chosen archived
-- one — 'movesOntoArchivedAccount'\/'movesOntoArchivedCategory'\/
-- 'movesOntoArchivedTransferAccount' (AUDIT-03.3) compare the posted
-- id(s) against the transaction's pre-edit id(s), not just against the
-- active-only picker a create form offers.
module Api.Transactions
  ( TransactionsApi
  , transactionsServer
  ) where

import Control.Monad (void)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty ((:|)), toList)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Database.SQLite.Simple (Connection)
import GHC.Generics (Generic)
import Lucid (Html)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (domainErrorText)
import Api.Form (ensure, hoistEither, hoistMaybe)
import Api.Html (pageOrFragment)
import Api.Middleware (CsrfToken)
import Api.Monad (AppM, askCsrfToken, localToday, resolveViewedMonth, withConn)
import Api.Money (parseNonZeroSignedEuros, parsePositiveEuros)
import qualified Db.Account as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Db.Tx (withReadSnapshot)
import Api.View.Transactions (transactionsContent)
import Domain.Account (Account, isArchived)
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (..))
import Domain.Parse (parseIsoDashedDate, parseStrictInt64)
import Domain.Transaction
  ( Categorization (Categorized, TransferLeg)
  , Transaction
  , TransactionLine (..)
  )
import Domain.Validation (validatePayee)
import Domain.Types
  ( AccountId (AccountId)
  , CategoryId (CategoryId)
  , Cents
  , TransactionId
  , TransactionStatus (Uncleared)
  , YearMonth
  , dayToYearMonth
  , negateCents
  )
import Web.FormUrlEncoded (Form, FromForm (fromForm), lookupAll, parseUnique)

type TransactionsApi =
  "transactions" :> QueryParam "month" Text :> QueryParam "account" Text :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> "inflow" :> ReqBody '[FormUrlEncoded] NewInflowForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> "spending" :> ReqBody '[FormUrlEncoded] NewSpendingForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> "transfer" :> ReqBody '[FormUrlEncoded] NewTransferForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" TransactionId :> "clear" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" TransactionId :> "delete" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" TransactionId :> "edit-inflow" :> ReqBody '[FormUrlEncoded] NewInflowForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" TransactionId :> "edit-spending" :> ReqBody '[FormUrlEncoded] NewSpendingForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" TransactionId :> "edit-transfer" :> ReqBody '[FormUrlEncoded] NewTransferForm :> Post '[HTML] (Html ())

-- | Fields are prefixed so the three forms on one page never collide
-- on a shared @name@ attribute — 'FromForm' parses by field name.
data NewInflowForm = NewInflowForm
  { inflowAccountId :: Text
  , inflowDate      :: Text
  , inflowPayee     :: Text
  , inflowAmount    :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | A manual 'FromForm' instance instead of 'Generic' deriving:
-- @lineCategoryId@/@lineAmount@ each repeat once per split line
-- ('lookupAll' collects every value under that key, in submission
-- order).
data NewSpendingForm = NewSpendingForm
  { spendingAccountId :: Text
  , spendingDate      :: Text
  , spendingPayee     :: Text
  , spendingLineCategoryIds :: [Text]
  , spendingLineAmounts     :: [Text]
  }

instance FromForm NewSpendingForm where
  fromForm :: Form -> Either Text NewSpendingForm
  fromForm f =
    NewSpendingForm
      <$> parseUnique "spendingAccountId" f
      <*> parseUnique "spendingDate" f
      <*> parseUnique "spendingPayee" f
      <*> pure (lookupAll "lineCategoryId" f)
      <*> pure (lookupAll "lineAmount" f)

data NewTransferForm = NewTransferForm
  { transferFromAccountId :: Text
  , transferToAccountId   :: Text
  , transferDate          :: Text
  , transferAmount        :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

transactionsServer :: ServerT TransactionsApi AppM
transactionsServer =
  listTransactionsHandler
    :<|> createInflowHandler
    :<|> createSpendingHandler
    :<|> createTransferHandler
    :<|> toggleClearedHandler
    :<|> deleteTransactionHandler
    :<|> editInflowHandler
    :<|> editSpendingHandler
    :<|> editTransferHandler

-- | One pool checkout per request (Track B §1.4): 'renderFragment'
-- folds its several reads into one 'withReadSnapshot'.
listTransactionsHandler :: Maybe Text -> Maybe Text -> AppM (Html ())
listTransactionsHandler monthParam accountParam = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    ym <- resolveViewedMonth monthParam
    let accountFilter = accountParam >>= parseAccountFilterText
    renderFragment conn csrf Nothing ym accountFilter Nothing

-- | @""@ (no @?account=@, or the "clear filter" link) means "no
-- filter" — a bad id is treated the same way, since this only ever
-- narrows what's already shown.
parseAccountFilterText :: Text -> Maybe AccountId
parseAccountFilterText t
  | Text.null (Text.strip t) = Nothing
  | otherwise = parseAccountId t

-- | Every mutating handler's single entry point (AUDIT-27): borrows
-- the CSRF token and pool connection exactly once, runs @action@ as
-- one flat 'ExceptT' instead of the nested CPS pyramid this used to
-- be, and routes 'Left'/'Right' to 'withError'/'renderDefault'.
runTransactionMutation :: Maybe Text -> (Connection -> ExceptT Text IO ()) -> AppM (Html ())
runTransactionMutation hx action = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    result <- runExceptT (action conn)
    case result of
      Left msg -> withError conn csrf hx msg
      Right () -> renderDefault conn csrf hx

-- | Lifts a database mutation's 'Either' 'DomainError' into 'ExceptT',
-- translating the error with @toText@ ('Api.Error.domainErrorText',
-- or a handler-local override where this page's existing wording for
-- a constructor differs from the generic one).
hoistDb :: (DomainError -> Text) -> IO (Either DomainError a) -> ExceptT Text IO a
hoistDb toText action = do
  result <- liftIO action
  hoistEither (first toText result)

-- | "Cannot <verb> a reconciled transaction." — the one
-- 'DomainError' constructor whose wording differs per call site
-- (edit vs. delete); everything else takes 'domainErrorText' as-is.
reconciledErrorText :: Text -> DomainError -> Text
reconciledErrorText verb CannotModifyReconciledTransaction = "Cannot " <> verb <> " a reconciled transaction."
reconciledErrorText _ err = domainErrorText err

-- | Fetches all accounts and checks every id in @aids@ is one of
-- them — the one existence check 'validateInflowForm'\/
-- 'validateSpendingForm'\/'validateTransferForm' otherwise each
-- repeated with a slightly different shape (one id, or a transfer's
-- two).
knownAccounts :: Connection -> [AccountId] -> ExceptT Text IO [Account]
knownAccounts conn aids = do
  accounts <- liftIO (Db.listAccounts conn)
  ensure "Unknown account." (all (\aid -> any ((== aid) . (.id)) accounts) aids)
  pure accounts

-- | Parses and validates an inflow form's fields; returns the fetched
-- accounts alongside the parsed values so 'createInflowHandler'\/
-- 'editInflowHandler' can run their own further archived-account
-- check on top without a second query.
validateInflowForm :: Connection -> NewInflowForm -> ExceptT Text IO ([Account], AccountId, Day, Text, Cents)
validateInflowForm conn form = do
  aid <- hoistMaybe "Unknown account." (parseAccountId (inflowAccountId form))
  day <- hoistMaybe "Invalid date." (parseIsoDashedDate (inflowDate form))
  amt <- hoistMaybe "Invalid amount." (parseNonZeroSignedEuros (inflowAmount form))
  payee <- either (const (throwError "Invalid payee.")) pure (validatePayee (inflowPayee form))
  accounts <- knownAccounts conn [aid]
  pure (accounts, aid, day, payee, amt)

createInflowHandler :: Maybe Text -> NewInflowForm -> AppM (Html ())
createInflowHandler hx form = runTransactionMutation hx $ \conn -> do
  (accounts, aid, day, payee, amt) <- validateInflowForm conn form
  ensure "Cannot add a transaction to an archived account." (not (maybe False isArchived (find ((== aid) . (.id)) accounts)))
  void (hoistDb domainErrorText (Db.insertInflow conn aid day payee defaultStatus amt Nothing))

editInflowHandler :: Maybe Text -> TransactionId -> NewInflowForm -> AppM (Html ())
editInflowHandler hx txId' form = runTransactionMutation hx $ \conn -> do
  (accounts, aid, day, payee, amt) <- validateInflowForm conn form
  existing <- liftIO (Db.getTransaction conn txId')
  ensure "Cannot move a transaction onto an archived account." (not (maybe False (movesOntoArchivedAccount accounts aid) existing))
  void (hoistDb (reconciledErrorText "edit") (Db.updateInflow conn txId' aid day payee amt))

-- | True when @aid@ differs from @existing@'s current account and is
-- itself archived (AUDIT-03.3) — see the module header.
movesOntoArchivedAccount :: [Account] -> AccountId -> Transaction -> Bool
movesOntoArchivedAccount accounts aid existing =
  aid /= existing.accountId && maybe False isArchived (find ((== aid) . (.id)) accounts)

-- | Parses and validates a spending (split) form's fields; returns
-- the fetched accounts\/categories alongside the parsed values — same
-- reasoning as 'validateInflowForm'.
validateSpendingForm
  :: Connection -> NewSpendingForm -> ExceptT Text IO ([Account], [Category], AccountId, Day, Text, NonEmpty TransactionLine)
validateSpendingForm conn form = do
  aid <- hoistMaybe "Unknown account." (parseAccountId (spendingAccountId form))
  day <- hoistMaybe "Invalid date." (parseIsoDashedDate (spendingDate form))
  -- AUDIT-03.4: a crafted POST submitting unequal numbers of
  -- lineCategoryId/lineAmount fields would otherwise have 'zip'
  -- silently drop whichever trailing fields don't pair up.
  ensure "Mismatched category/amount fields." (length (spendingLineCategoryIds form) == length (spendingLineAmounts form))
  ensure "Too many split lines (maximum 50)." (length (spendingLineCategoryIds form) <= 50)
  parsedLines <- hoistEither (parseSplitLines (zip (spendingLineCategoryIds form) (spendingLineAmounts form)))
  lines' <- case parsedLines of
    [] -> throwError "A split needs at least one line."
    (line1 : restLines) -> pure (line1 :| restLines)
  payee <- either (const (throwError "Invalid payee.")) pure (validatePayee (spendingPayee form))
  accounts <- knownAccounts conn [aid]
  categories <- liftIO (Db.listCategories conn)
  ensure "Unknown category." (all (\l -> any ((== l.categoryId) . (.id)) categories) (toList lines'))
  pure (accounts, categories, aid, day, payee, lines')

createSpendingHandler :: Maybe Text -> NewSpendingForm -> AppM (Html ())
createSpendingHandler hx form = runTransactionMutation hx $ \conn -> do
  (accounts, categories, aid, day, payee, lines') <- validateSpendingForm conn form
  ensure "Cannot add a transaction to an archived account." (not (maybe False isArchived (find ((== aid) . (.id)) accounts)))
  ensure "Cannot categorize a transaction against an archived category." (not (any (isArchivedLine categories) (toList lines')))
  void (hoistDb domainErrorText (Db.insertSpending conn aid day payee defaultStatus lines' Nothing))

editSpendingHandler :: Maybe Text -> TransactionId -> NewSpendingForm -> AppM (Html ())
editSpendingHandler hx txId' form = runTransactionMutation hx $ \conn -> do
  (accounts, categories, aid, day, payee, lines') <- validateSpendingForm conn form
  existing <- liftIO (Db.getTransaction conn txId')
  ensure "Cannot move a transaction onto an archived account." (not (maybe False (movesOntoArchivedAccount accounts aid) existing))
  ensure
    "Cannot categorize a transaction against a newly chosen archived category."
    (not (maybe False (movesOntoArchivedCategory categories lines') existing))
  void (hoistDb (reconciledErrorText "edit") (Db.updateSpending conn txId' aid day payee lines'))

-- | Same reasoning as 'movesOntoArchivedAccount', but per split line's
-- category.
movesOntoArchivedCategory :: [Category] -> NonEmpty TransactionLine -> Transaction -> Bool
movesOntoArchivedCategory categories newLines existing = case existing.categorization of
  Categorized oldLines ->
    any
      (\l -> l.categoryId `notElem` map (.categoryId) (toList oldLines) && archivedCat l.categoryId)
      (toList newLines)
  _ -> False
  where
    archivedCat cid = maybe False isArchivedCategory (find ((== cid) . (.id)) categories)

-- | Whether a split line's category is archived; 'Nothing' (unknown
-- category) is unreachable here since 'validateSpendingForm' already
-- checked existence.
isArchivedLine :: [Category] -> TransactionLine -> Bool
isArchivedLine categories l = maybe False isArchivedCategory (find ((== l.categoryId) . (.id)) categories)

-- | Parses and validates a transfer form's fields; returns the
-- fetched accounts alongside the parsed values — same reasoning as
-- 'validateInflowForm'.
validateTransferForm :: Connection -> NewTransferForm -> ExceptT Text IO ([Account], AccountId, AccountId, Day, Cents)
validateTransferForm conn form = do
  fromAid <- hoistMaybe "Unknown account." (parseAccountId (transferFromAccountId form))
  toAid <- hoistMaybe "Unknown account." (parseAccountId (transferToAccountId form))
  day <- hoistMaybe "Invalid date." (parseIsoDashedDate (transferDate form))
  amt <- hoistMaybe "Invalid amount." (parsePositiveEuros (transferAmount form))
  accounts <- knownAccounts conn [fromAid, toAid]
  pure (accounts, fromAid, toAid, day, amt)

createTransferHandler :: Maybe Text -> NewTransferForm -> AppM (Html ())
createTransferHandler hx form = runTransactionMutation hx $ \conn -> do
  (accounts, fromAid, toAid, day, amt) <- validateTransferForm conn form
  ensure
    "Cannot add a transaction to an archived account."
    (not (any (\acc -> acc.id `elem` [fromAid, toAid] && isArchived acc) accounts))
  void (hoistDb domainErrorText (Db.insertTransfer conn (fromAid, toAid) day defaultStatus amt))

editTransferHandler :: Maybe Text -> TransactionId -> NewTransferForm -> AppM (Html ())
editTransferHandler hx txId' form = runTransactionMutation hx $ \conn -> do
  (accounts, fromAid, toAid, day, amt) <- validateTransferForm conn form
  existing <- liftIO (Db.getTransaction conn txId')
  ensure
    "Cannot move a transfer onto an archived account."
    (not (maybe False (movesOntoArchivedTransferAccount accounts fromAid toAid) existing))
  void (hoistDb (reconciledErrorText "edit") (Db.updateTransfer conn txId' (fromAid, toAid) day amt))

-- | Same reasoning as 'movesOntoArchivedAccount', but either side of a
-- transfer's two accounts.
movesOntoArchivedTransferAccount :: [Account] -> AccountId -> AccountId -> Transaction -> Bool
movesOntoArchivedTransferAccount accounts fromAid toAid existing = case existing.categorization of
  TransferLeg _ counterpartAcc _ ->
    let oldAccs = [existing.accountId, counterpartAcc]
    in any (\aid -> aid `notElem` oldAccs && archivedAcc aid) [fromAid, toAid]
  _ -> False
  where
    archivedAcc aid = maybe False isArchived (find ((== aid) . (.id)) accounts)

-- | Toggles Uncleared <-> Cleared (the first step of reconciling; the
-- account-wide second step lives on Api.Accounts). A no-op on an
-- unknown id or an already-Reconciled transaction.
toggleClearedHandler :: Maybe Text -> TransactionId -> AppM (Html ())
toggleClearedHandler hx txId' = runTransactionMutation hx $ \conn -> liftIO (Db.setTransactionCleared conn txId')

-- | Deletes a transaction (both legs, for a transfer). Blocked
-- server-side on an already-'Reconciled' transaction; the page itself
-- never renders a Delete button for one, so this is defense in depth.
deleteTransactionHandler :: Maybe Text -> TransactionId -> AppM (Html ())
deleteTransactionHandler hx txId' = runTransactionMutation hx $ \conn ->
  void (hoistDb (reconciledErrorText "delete") (Db.deleteTransaction conn txId'))

defaultStatus :: TransactionStatus
defaultStatus = Uncleared

-- | Every mutating handler's error path — always re-renders the
-- default view (today's month, no account filter).
withError :: Connection -> CsrfToken -> Maybe Text -> Text -> IO (Html ())
withError conn csrf hx msg = do
  today <- localToday
  renderFragment conn csrf hx (dayToYearMonth today) Nothing (Just msg)

-- | Every mutating handler's success path — see 'withError'.
renderDefault :: Connection -> CsrfToken -> Maybe Text -> IO (Html ())
renderDefault conn csrf hx = do
  today <- localToday
  renderFragment conn csrf hx (dayToYearMonth today) Nothing Nothing

-- | Renders the register, for both a freshly-viewed @?month=@/
-- @?account=@ and a mutation's default-view re-render, always on the
-- one borrowed 'Connection' — a plain request gets a full page back,
-- an HTMX request gets just the @#transactions-content@ fragment (see
-- 'Api.Html.pageOrFragment'). The reads share one 'withReadSnapshot'
-- (Track B §1.4) so the register and its pickers never disagree.
renderFragment :: Connection -> CsrfToken -> Maybe Text -> YearMonth -> Maybe AccountId -> Maybe Text -> IO (Html ())
renderFragment conn csrf hx ym accountFilter err = withReadSnapshot conn $ do
  today <- localToday
  transactionsInMonth <- Db.listTransactionsInMonth conn ym
  let transactions = maybe transactionsInMonth (\aid -> filter ((== aid) . (.accountId)) transactionsInMonth) accountFilter
  accounts <- Db.listAccounts conn
  categories <- Db.listCategories conn
  pure
    ( pageOrFragment
        csrf
        hx
        "Transactions"
        (transactionsContent csrf err today ym accountFilter accounts categories transactionsInMonth transactions)
    )

-- | Parses a decimal id out of an HTML @\<select\>@'s value, total and
-- without 'Prelude.read'.
parseAccountId :: Text -> Maybe AccountId
parseAccountId t = AccountId <$> parseStrictInt64 1 maxBound t

parseCategoryId :: Text -> Maybe CategoryId
parseCategoryId t = CategoryId <$> parseStrictInt64 1 maxBound t

-- | Parses every (category, amount) pair the split editor submitted;
-- the amount is *signed* (a negative line is a refund/credit).
parseSplitLines :: [(Text, Text)] -> Either Text [TransactionLine]
parseSplitLines = traverse parseOneLine
  where
    parseOneLine (catText, amtText) = case parseCategoryId catText of
      Nothing -> Left "Unknown category."
      Just cid -> case parseNonZeroSignedEuros amtText of
        Nothing -> Left "Invalid amount."
        Just amt -> Right (TransactionLine cid (negateCents amt))

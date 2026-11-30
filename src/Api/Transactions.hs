-- | Routes and handlers for transactions: keep thin, HTTP translation
-- only (CLAUDE.md "Architecture") — the real logic already lives in
-- 'Db.Transaction'/'Domain.Transaction'.
--
-- The spending form supports a genuine arbitrary-length split
-- (@1..N@ lines — already supported end-to-end by
-- 'Db.Transaction.insertSpending'/'Domain.Transaction', just not
-- reachable from the UI until now): 'NewSpendingForm' has a manual
-- 'FromForm' instance collecting every @lineCategoryId@/@lineAmount@
-- pair via 'lookupAll' rather than deriving fixed-name fields, and the
-- page adds/removes rows client-side (@static/app.js@'s @splitEditor@)
-- without a server round-trip. A line's amount is *signed*: a positive
-- amount is the usual expense portion, a negative one is a refund/
-- credit against that category (Architect review S-2.3) — the same
-- 'negateCents' that turns a typed @40.00@ into a stored @-€40@ turns a
-- typed @-15.00@ into a stored @+€15@, so refunds needed no change to
-- that convention, only to the parser accepting a sign at all.
--
-- 'NewInflowForm's amount is signed too (negative = an opening-balance
-- correction; still rejects exactly zero, Architect review S-2.4); a
-- transfer's amount stays strictly positive — the direction is already
-- chosen by which account is "from" and which is "to".
--
-- The register shows whichever month @?month=YYYY-MM@ names (default:
-- today's *local* calendar month — see 'Api.Monad.localToday', Track A
-- Step 5, S-4), optionally filtered to one account via @?account=<id>@.
-- A mutating action (create/edit/delete/clear) always returns to the
-- default view (today's month, no filter) rather than threading the
-- viewed month/filter back through every form — a deliberate v0.1
-- simplification: creating a transaction while browsing March and
-- landing back on the current month afterward is a minor rough edge,
-- not a correctness issue, and avoids two more hidden fields on every
-- one of the six forms on this page.
--
-- Archived accounts/categories (Track A Step 6, DECISIONS.md §11) are
-- rejected server-side on every *create* ('withValidInflow'\/
-- 'withValidSpending'\/'withValidTransfer' hand their fetched
-- @[Account]@\/@[Category]@ to the caller precisely so each create
-- handler can add that check on top). An edit form still needs to show
-- the transaction's *current* account/category even if it's since been
-- archived or (for spending) is the "wrong" budget type —
-- 'accountChoices'\/'categoryChoices' append that one entity back on if
-- the active-only filter would otherwise have dropped it, so a
-- @\<select\>@ never silently loses its selected option and reassigns
-- the transaction on save — but an edit may only ever *keep* an
-- existing archived account/category, never move the transaction onto
-- a *different*, newly chosen one: 'movesOntoArchivedAccount'\/
-- 'movesOntoArchivedCategory'\/'movesOntoArchivedTransferAccount' (AUDIT-03.3)
-- compare the posted id(s) against the transaction's id(s) *before*
-- this edit, not just against the active-only picker a create form
-- offers.
module Api.Transactions
  ( TransactionsApi
  , transactionsServer
  ) where

import Control.Monad (unless)
import Data.Int (Int64)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty ((:|)), toList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Read as TextRead
import Data.Time (Day, fromGregorianValid)
import Database.SQLite.Simple (Connection)
import GHC.Generics (Generic)
import Lucid
import Lucid.Base (makeAttribute)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Html
  ( ariaLabel_
  , csrfForm_
  , errorBanner
  , hxConfirm_
  , hxPost_
  , hxSwap_
  , hxTarget_
  , pageOrFragment
  , xData_
  , xModel_
  , xOn_
  , xRef_
  , xText_
  )
import Api.Middleware (CsrfToken)
import Api.Monad (AppM, askCsrfToken, localToday, resolveViewedMonth, withConn)
import Api.Money (centsToEuroText, parseNonZeroSignedEuros, parsePositiveEuros)
import qualified Db.Account as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Db.Tx (withReadSnapshot)
import Domain.Account (Account, isArchived, isOnBudget)
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (..))
import Domain.Transaction
  ( Categorization (Categorized, Inflow, TransferLeg)
  , Transaction
  , TransactionLine (..)
  , transactionAmount
  )
import Domain.Validation (validatePayee)
import Domain.Types
  ( AccountId (AccountId)
  , CategoryId (CategoryId)
  , Cents
  , TransactionId (TransactionId)
  , TransactionStatus (Reconciled, Uncleared)
  , YearMonth
  , dayToYearMonth
  , negateCents
  , nextYearMonth
  , prevYearMonth
  , transactionStatusToText
  , yearMonthToText
  , zeroCents
  )
import Web.FormUrlEncoded (Form, FromForm (fromForm), lookupAll, parseUnique)

type TransactionsApi =
  "transactions" :> QueryParam "month" Text :> QueryParam "account" Text :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> "inflow" :> ReqBody '[FormUrlEncoded] NewInflowForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> "spending" :> ReqBody '[FormUrlEncoded] NewSpendingForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> "transfer" :> ReqBody '[FormUrlEncoded] NewTransferForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" Int64 :> "clear" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" Int64 :> "delete" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" Int64 :> "edit-inflow" :> ReqBody '[FormUrlEncoded] NewInflowForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" Int64 :> "edit-spending" :> ReqBody '[FormUrlEncoded] NewSpendingForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "transactions" :> Capture "id" Int64 :> "edit-transfer" :> ReqBody '[FormUrlEncoded] NewTransferForm :> Post '[HTML] (Html ())

-- | Each form's fields are prefixed so the three forms on one page
-- never collide on a shared @name@ attribute (they share the page, not
-- a record) — 'FromForm' parses by field name.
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
-- order), rather than the fixed @spendingCategoryIdN@/@spendingAmountN@
-- field names the old 3-slot form used. Pairing them back up by
-- position (see 'parseSplitLines') relies on the page always emitting
-- a line's two inputs together, which @splitLineHtml@ does.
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

-- | Exactly one pool checkout per request (Track B §1.4): resolving
-- @?month=@/@?account=@ touches no database at all, and 'renderFragment'
-- folds its own several reads into one 'withReadSnapshot' on the single
-- 'Connection' 'withConn' borrows here.
listTransactionsHandler :: Maybe Text -> Maybe Text -> AppM (Html ())
listTransactionsHandler monthParam accountParam = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    ym <- resolveViewedMonth monthParam
    let accountFilter = accountParam >>= parseAccountFilterText
    renderFragment conn csrf Nothing ym accountFilter Nothing

-- | @""@ (an absent @?account=@, or the hidden "clear filter" link's
-- empty value) means "no filter" — a bad id is treated the same way,
-- not as an error: this only ever narrows what's already shown, so
-- there's nothing to validate strictly against.
parseAccountFilterText :: Text -> Maybe AccountId
parseAccountFilterText t
  | Text.null (Text.strip t) = Nothing
  | otherwise = parseAccountId t

-- | Parses and validates an inflow form's fields, then hands them
-- (along with the accounts just fetched to validate @aid@) to @go@ —
-- shared by 'createInflowHandler' and 'editInflowHandler', which
-- otherwise differ only in calling 'Db.insertInflow' or
-- 'Db.updateInflow', and in whether archived accounts are rejected (see
-- the module header).
withValidInflow
  :: Connection
  -> CsrfToken
  -> Maybe Text
  -> NewInflowForm
  -> ([Account] -> AccountId -> Day -> Text -> Cents -> IO (Html ()))
  -> IO (Html ())
withValidInflow conn csrf hx form go = case parseAccountId (inflowAccountId form) of
  Nothing -> withError conn csrf hx "Unknown account."
  Just aid -> case parseIsoDate (inflowDate form) of
    Nothing -> withError conn csrf hx "Invalid date."
    Just day -> case parseNonZeroSignedEuros (inflowAmount form) of
      Nothing -> withError conn csrf hx "Invalid amount."
      Just amt -> case validatePayee (inflowPayee form) of
        Left _ -> withError conn csrf hx "Invalid payee."
        Right payee -> do
          accounts <- Db.listAccounts conn
          if not (any ((== aid) . (.id)) accounts)
            then withError conn csrf hx "Unknown account."
            else go accounts aid day payee amt

createInflowHandler :: Maybe Text -> NewInflowForm -> AppM (Html ())
createInflowHandler hx form = do
  csrf <- askCsrfToken
  withConn $ \conn -> withValidInflow conn csrf hx form $ \accounts aid day payee amt ->
    case find ((== aid) . (.id)) accounts of
      Just acc | isArchived acc -> withError conn csrf hx "Cannot add a transaction to an archived account."
      _ -> do
        _ <- Db.insertInflow conn aid day payee defaultStatus amt Nothing
        renderDefault conn csrf hx

editInflowHandler :: Maybe Text -> Int64 -> NewInflowForm -> AppM (Html ())
editInflowHandler hx rawId form = do
  csrf <- askCsrfToken
  withConn $ \conn -> withValidInflow conn csrf hx form $ \accounts aid day payee amt -> do
    let txId' = TransactionId rawId
    existing <- Db.getTransaction conn txId'
    if maybe False (movesOntoArchivedAccount accounts aid) existing
      then withError conn csrf hx "Cannot move a transaction onto an archived account."
      else do
        result <- Db.updateInflow conn txId' aid day payee amt
        case result of
          Left CannotModifyReconciledTransaction -> withError conn csrf hx "Cannot edit a reconciled transaction."
          Left TransactionKindMismatch -> withError conn csrf hx "This is no longer that kind of transaction; refresh and try again."
          Left _ -> withError conn csrf hx "Could not update transaction."
          Right _ -> renderDefault conn csrf hx

-- | True when @aid@ differs from @existing@'s current account and is
-- itself archived (AUDIT-03.3): an edit form always keeps showing a
-- transaction's *existing* account even if it's since been archived
-- (see the module header), but a crafted POST must not be able to move
-- it onto a *different*, newly chosen archived one.
movesOntoArchivedAccount :: [Account] -> AccountId -> Transaction -> Bool
movesOntoArchivedAccount accounts aid existing =
  aid /= existing.accountId && maybe False isArchived (find ((== aid) . (.id)) accounts)

-- | Parses and validates a spending (split) form's fields, then hands
-- them (along with the accounts/categories just fetched to validate
-- them) to @go@ — shared by 'createSpendingHandler' and
-- 'editSpendingHandler', which otherwise differ as described in the
-- module header.
withValidSpending
  :: Connection
  -> CsrfToken
  -> Maybe Text
  -> NewSpendingForm
  -> ([Account] -> [Category] -> AccountId -> Day -> Text -> NonEmpty TransactionLine -> IO (Html ()))
  -> IO (Html ())
withValidSpending conn csrf hx form go = case parseAccountId (spendingAccountId form) of
  Nothing -> withError conn csrf hx "Unknown account."
  Just aid -> case parseIsoDate (spendingDate form) of
    Nothing -> withError conn csrf hx "Invalid date."
    -- AUDIT-03.4: a crafted POST submitting unequal numbers of
    -- lineCategoryId/lineAmount fields would otherwise have 'zip'
    -- silently drop whichever trailing fields don't pair up.
    Just _day | length (spendingLineCategoryIds form) /= length (spendingLineAmounts form) ->
      withError conn csrf hx "Mismatched category/amount fields."
    Just _day | length (spendingLineCategoryIds form) > 50 ->
      withError conn csrf hx "Too many split lines (maximum 50)."
    Just day ->
      case parseSplitLines (zip (spendingLineCategoryIds form) (spendingLineAmounts form)) of
        Left err -> withError conn csrf hx err
        Right [] -> withError conn csrf hx "A split needs at least one line."
        Right (line1 : restLines) -> case validatePayee (spendingPayee form) of
          Left _ -> withError conn csrf hx "Invalid payee."
          Right payee -> do
            let lines' = line1 :| restLines
            accounts <- Db.listAccounts conn
            categories <- Db.listCategories conn
            if not (any ((== aid) . (.id)) accounts)
              then withError conn csrf hx "Unknown account."
              else
                if not (all (\l -> any ((== l.categoryId) . (.id)) categories) (toList lines'))
                  then withError conn csrf hx "Unknown category."
                  else go accounts categories aid day payee lines'

createSpendingHandler :: Maybe Text -> NewSpendingForm -> AppM (Html ())
createSpendingHandler hx form = do
  csrf <- askCsrfToken
  withConn $ \conn -> withValidSpending conn csrf hx form $ \accounts categories aid day payee lines' ->
    case find ((== aid) . (.id)) accounts of
      Just acc | isArchived acc -> withError conn csrf hx "Cannot add a transaction to an archived account."
      _
        | any (isArchivedLine categories) (toList lines') ->
            withError conn csrf hx "Cannot categorize a transaction against an archived category."
        | otherwise -> do
            result <- Db.insertSpending conn aid day payee defaultStatus lines' Nothing
            case result of
              Left CategorizedTransactionRequiresOnBudgetAccount ->
                withError conn csrf hx "Categorized transactions are not allowed on tracking accounts."
              Left _ -> withError conn csrf hx "Could not create transaction."
              Right _ -> renderDefault conn csrf hx

editSpendingHandler :: Maybe Text -> Int64 -> NewSpendingForm -> AppM (Html ())
editSpendingHandler hx rawId form = do
  csrf <- askCsrfToken
  withConn $ \conn -> withValidSpending conn csrf hx form $ \accounts categories aid day payee lines' -> do
    let txId' = TransactionId rawId
    existing <- Db.getTransaction conn txId'
    if maybe False (movesOntoArchivedAccount accounts aid) existing
      then withError conn csrf hx "Cannot move a transaction onto an archived account."
      else if maybe False (movesOntoArchivedCategory categories lines') existing
        then withError conn csrf hx "Cannot categorize a transaction against a newly chosen archived category."
        else do
          result <- Db.updateSpending conn txId' aid day payee lines'
          case result of
            Left CategorizedTransactionRequiresOnBudgetAccount ->
              withError conn csrf hx "Categorized transactions are not allowed on tracking accounts."
            Left CannotModifyReconciledTransaction -> withError conn csrf hx "Cannot edit a reconciled transaction."
            Left TransactionKindMismatch -> withError conn csrf hx "This is no longer that kind of transaction; refresh and try again."
            Left _ -> withError conn csrf hx "Could not update transaction."
            Right _ -> renderDefault conn csrf hx

-- | Same reasoning as 'movesOntoArchivedAccount' (AUDIT-03.3), but for
-- each split line's category: a line keeping one of the transaction's
-- *existing* categories is fine even if archived; a line naming a
-- *different*, newly chosen archived category is not.
movesOntoArchivedCategory :: [Category] -> NonEmpty TransactionLine -> Transaction -> Bool
movesOntoArchivedCategory categories newLines existing = case existing.categorization of
  Categorized oldLines ->
    any
      (\l -> l.categoryId `notElem` map (.categoryId) (toList oldLines) && archivedCat l.categoryId)
      (toList newLines)
  _ -> False
  where
    archivedCat cid = maybe False isArchivedCategory (find ((== cid) . (.id)) categories)

-- | Whether a split line's category is archived — 'createSpendingHandler'\'s
-- own guard against new spending landing on one (the existence check
-- already happened in 'withValidSpending', so 'Nothing' here is
-- unreachable, not a silent pass).
isArchivedLine :: [Category] -> TransactionLine -> Bool
isArchivedLine categories l = maybe False isArchivedCategory (find ((== l.categoryId) . (.id)) categories)

-- | Parses and validates a transfer form's fields, then hands them
-- (along with the accounts just fetched to validate them) to @go@ —
-- shared by 'createTransferHandler' and 'editTransferHandler'.
withValidTransfer
  :: Connection
  -> CsrfToken
  -> Maybe Text
  -> NewTransferForm
  -> ([Account] -> AccountId -> AccountId -> Day -> Cents -> IO (Html ()))
  -> IO (Html ())
withValidTransfer conn csrf hx form go = case parseAccountId (transferFromAccountId form) of
  Nothing -> withError conn csrf hx "Unknown account."
  Just fromAid -> case parseAccountId (transferToAccountId form) of
    Nothing -> withError conn csrf hx "Unknown account."
    Just toAid -> case parseIsoDate (transferDate form) of
      Nothing -> withError conn csrf hx "Invalid date."
      Just day -> case parsePositiveEuros (transferAmount form) of
        Nothing -> withError conn csrf hx "Invalid amount."
        Just amt -> do
          accounts <- Db.listAccounts conn
          if not (all (`elem` map (.id) accounts) [fromAid, toAid])
            then withError conn csrf hx "Unknown account."
            else go accounts fromAid toAid day amt

createTransferHandler :: Maybe Text -> NewTransferForm -> AppM (Html ())
createTransferHandler hx form = do
  csrf <- askCsrfToken
  withConn $ \conn -> withValidTransfer conn csrf hx form $ \accounts fromAid toAid day amt ->
    if any (\acc -> acc.id `elem` [fromAid, toAid] && isArchived acc) accounts
      then withError conn csrf hx "Cannot add a transaction to an archived account."
      else do
        result <- Db.insertTransfer conn (fromAid, toAid) day defaultStatus amt
        case result of
          Left TransferRequiresDistinctAccounts -> withError conn csrf hx "A transfer needs two different accounts."
          Left TransferRequiresMatchingBudgetStatus ->
            withError conn csrf hx "Cannot transfer between an on-budget and a tracking account."
          Left _ -> withError conn csrf hx "Could not create transfer."
          Right _ -> renderDefault conn csrf hx

editTransferHandler :: Maybe Text -> Int64 -> NewTransferForm -> AppM (Html ())
editTransferHandler hx rawId form = do
  csrf <- askCsrfToken
  withConn $ \conn -> withValidTransfer conn csrf hx form $ \accounts fromAid toAid day amt -> do
    let txId' = TransactionId rawId
    existing <- Db.getTransaction conn txId'
    if maybe False (movesOntoArchivedTransferAccount accounts fromAid toAid) existing
      then withError conn csrf hx "Cannot move a transfer onto an archived account."
      else do
        result <- Db.updateTransfer conn txId' (fromAid, toAid) day amt
        case result of
          Left TransferRequiresDistinctAccounts -> withError conn csrf hx "A transfer needs two different accounts."
          Left TransferRequiresMatchingBudgetStatus ->
            withError conn csrf hx "Cannot transfer between an on-budget and a tracking account."
          Left CannotModifyReconciledTransaction -> withError conn csrf hx "Cannot edit a reconciled transaction."
          Left TransactionKindMismatch -> withError conn csrf hx "This is no longer that kind of transaction; refresh and try again."
          Left _ -> withError conn csrf hx "Could not update transfer."
          Right _ -> renderDefault conn csrf hx

-- | Same reasoning as 'movesOntoArchivedAccount' (AUDIT-03.3), but for
-- a transfer's two accounts: either side keeping one of the transfer's
-- *existing* two accounts is fine even if archived; naming a
-- *different*, newly chosen archived account on either side is not.
movesOntoArchivedTransferAccount :: [Account] -> AccountId -> AccountId -> Transaction -> Bool
movesOntoArchivedTransferAccount accounts fromAid toAid existing = case existing.categorization of
  TransferLeg _ counterpartAcc _ ->
    let oldAccs = [existing.accountId, counterpartAcc]
    in any (\aid -> aid `notElem` oldAccs && archivedAcc aid) [fromAid, toAid]
  _ -> False
  where
    archivedAcc aid = maybe False isArchived (find ((== aid) . (.id)) accounts)

-- | Toggles one transaction between Uncleared and Cleared from the
-- register — the first step of reconciling (the second, account-wide
-- step lives on the Accounts page, see Api.Accounts). A no-op on an
-- unknown id or an already-Reconciled transaction
-- (Domain.Types.toggleCleared).
toggleClearedHandler :: Maybe Text -> Int64 -> AppM (Html ())
toggleClearedHandler hx rawId = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    Db.setTransactionCleared conn (TransactionId rawId)
    renderDefault conn csrf hx

-- | Deletes a transaction (both legs, for a transfer) via
-- 'Db.deleteTransaction'. Blocked server-side on an already-'Reconciled'
-- transaction; the page itself never renders a Delete button for one
-- (see 'deleteButton'), so this is defense in depth, not the only
-- guard.
deleteTransactionHandler :: Maybe Text -> Int64 -> AppM (Html ())
deleteTransactionHandler hx rawId = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    result <- Db.deleteTransaction conn (TransactionId rawId)
    case result of
      Left CannotModifyReconciledTransaction -> withError conn csrf hx "Cannot delete a reconciled transaction."
      Left _ -> withError conn csrf hx "Could not delete transaction."
      Right () -> renderDefault conn csrf hx

defaultStatus :: TransactionStatus
defaultStatus = Uncleared

-- | Every mutating handler's error path. Always re-renders the default
-- view (today's month, no account filter) — see the module header for
-- why a mutation doesn't thread the viewed month/filter back through.
withError :: Connection -> CsrfToken -> Maybe Text -> Text -> IO (Html ())
withError conn csrf hx msg = do
  today <- localToday
  renderFragment conn csrf hx (dayToYearMonth today) Nothing (Just msg)

-- | Every mutating handler's success path — see 'withError'.
renderDefault :: Connection -> CsrfToken -> Maybe Text -> IO (Html ())
renderDefault conn csrf hx = do
  today <- localToday
  renderFragment conn csrf hx (dayToYearMonth today) Nothing Nothing

-- | The one place that actually renders the register, for both a
-- freshly-viewed @?month=@/@?account=@ (via 'listTransactionsHandler')
-- and a mutation's default-view re-render ('withError'/'renderDefault'),
-- always on the one 'Connection' the request already borrowed. A plain
-- (non-HTMX) request gets a full page back — the progressive-
-- enhancement fallback for when HTMX didn't load — an HTMX request
-- gets just the @#transactions-content@ fragment it's about to swap in
-- (hx-swap="outerHTML"); see 'Api.Html.pageOrFragment'. The several
-- reads below share one 'withReadSnapshot' (Track B §1.4), so the
-- register, its account/category pickers, and the account filter can
-- never disagree with each other from two different points in time.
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

-- | @allTxsInMonth@ is deliberately *not* narrowed by @accountFilter@
-- (unlike @transactions@, the rows actually rendered): a transfer's two
-- legs share the same date, so both are always in the same month, but
-- filtering to one account would otherwise drop the very row
-- 'isLockedTransaction' needs to see to catch a part-reconciled
-- transfer (AUDIT-02.4).
transactionsContent
  :: CsrfToken
  -> Maybe Text
  -> Day
  -> YearMonth
  -> Maybe AccountId
  -> [Account]
  -> [Category]
  -> [Transaction]
  -> [Transaction]
  -> Html ()
transactionsContent csrf err today ym accountFilter accounts categories allTxsInMonth transactions =
  div_ [id_ "transactions-content"] $ do
    errorBanner err
    monthNav ym accountFilter
    accountFilterBanner accounts accountFilter
    div_ [class_ "entry-toolbar"] $ do
      newSpendingForm csrf today accounts categories
      newInflowForm csrf today accounts
      newTransferForm csrf today accounts
    transactionsTable csrf accounts categories allTxsInMonth transactions

-- | @\<- Prev | YYYY-MM | Next -\>@, each a plain link to
-- @\/transactions?month=YYYY-MM@ (carrying the account filter along, if
-- one is active) — no JS needed, a full page load either way. A plain
-- @\<ul\>@, not a @\<nav\>@: see Api.Budget's identical reasoning.
monthNav :: YearMonth -> Maybe AccountId -> Html ()
monthNav ym accountFilter =
  ul_ [class_ "month-nav"] $ do
    li_ (a_ [href_ (monthLink (prevYearMonth ym))] "<- Prev")
    li_ (toHtml (yearMonthToText ym))
    li_ (a_ [href_ (monthLink (nextYearMonth ym))] "Next ->")
  where
    monthLink m = "/transactions?month=" <> yearMonthToText m <> accountQuerySuffix accountFilter
    accountQuerySuffix Nothing = ""
    accountQuerySuffix (Just (AccountId i)) = "&account=" <> Text.pack (show i)

accountFilterBanner :: [Account] -> Maybe AccountId -> Html ()
accountFilterBanner _ Nothing = mempty
accountFilterBanner accounts (Just aid) =
  p_ $ do
    toHtml ("Showing: " <> accountNameFor accounts aid <> " ")
    a_ [href_ "/transactions"] "[show all accounts]"

-- | Accounts offered in a picker: active accounts (also on-budget-only,
-- for the spending form's @onBudgetOnly@), plus — if @selected@ names
-- one the active-only filter would otherwise have dropped (an edit
-- form, showing a since-archived account) — that one account too, so
-- the @\<select\>@ never loses its currently-selected option and
-- silently reassigns the transaction to whatever's first in the list on
-- save. See the module header.
accountChoices :: Bool -> Maybe AccountId -> [Account] -> [Account]
accountChoices onBudgetOnly selected accounts = eligible ++ extra
  where
    eligible = filter (\a -> not (isArchived a) && (not onBudgetOnly || isOnBudget a)) accounts
    extra = case selected >>= \aid -> find ((== aid) . (.id)) accounts of
      Just acc | acc.id `notElem` map (.id) eligible -> [acc]
      _ -> []

-- | Categories offered in a picker: active categories, plus — same
-- reasoning as 'accountChoices' — whichever one is currently selected,
-- even if it's since been archived.
categoryChoices :: Maybe CategoryId -> [Category] -> [Category]
categoryChoices selected categories = eligible ++ extra
  where
    eligible = filter (not . isArchivedCategory) categories
    extra = case selected >>= \cid -> find ((== cid) . (.id)) categories of
      Just cat | cat.id `notElem` map (.id) eligible -> [cat]
      _ -> []

-- | @selected@ pre-selects an option — used by the edit forms to show
-- the transaction's current account; 'Nothing' (the create forms) just
-- leaves the browser's own default (the first option) in place. An
-- archived account stays labelled as such, since 'accountChoices' can
-- surface one here that no longer appears anywhere else on the page.
accountOption :: Maybe AccountId -> Account -> Html ()
accountOption selected acc =
  option_ (value_ (idText acc.id) : [selected_ "" | selected == Just acc.id]) (toHtml label)
  where
    idText (AccountId i) = Text.pack (show i)
    label = acc.name <> (if isArchived acc then " (archived)" else "")

-- | @data-archived-extra@ marks an archived category's @\<option\>@
-- (AUDIT-06.2): when the split editor's @addLine()@ clones the last
-- row (@static/app.js@), it strips any option carrying this attribute
-- from the clone, so a *new* split line never silently inherits a
-- since-archived category just because it happened to be the last
-- row's current selection.
categoryOption :: Maybe CategoryId -> Category -> Html ()
categoryOption selected cat =
  option_
    ( value_ (idText cat.id)
        : [selected_ "" | selected == Just cat.id]
        ++ [dataArchivedExtra_ "" | isArchivedCategory cat]
    )
    (toHtml label)
  where
    idText (CategoryId i) = Text.pack (show i)
    label = cat.name <> (if isArchivedCategory cat then " (archived)" else "")

dataArchivedExtra_ :: Text -> Attribute
dataArchivedExtra_ = makeAttribute "data-archived-extra"

-- | Wrapped in @\<details\>@ (id @new-inflow-details@, targeted by the
-- @i@ keyboard shortcut in @static/app.js@) rather than a
-- @\<dialog\>@: plain, native, no JS needed for open/close, no focus-
-- trap to get wrong — "lightweight ... drawers" was explicitly offered
-- as the plan's simpler alternative (Track A Step 4).
newInflowForm :: CsrfToken -> Day -> [Account] -> Html ()
newInflowForm csrf today accounts =
  details_ [id_ "new-inflow-details", class_ "entry-drawer", name_ "entry-drawer"] $ do
    summary_ [role_ "button", class_ "secondary outline"] ("+ New Inflow " <> kbd_ "i")
    csrfForm_
      csrf
      [ method_ "post"
      , action_ "/transactions/inflow"
      , hxPost_ "/transactions/inflow"
      , hxTarget_ "#transactions-content"
      , hxSwap_ "outerHTML"
      ]
      $ do
        div_ [class_ "form-grid"] $ do
          select_ [name_ "inflowAccountId"] (mapM_ (accountOption Nothing) (accountChoices False Nothing accounts))
          input_ [type_ "date", name_ "inflowDate", value_ (dayText today)]
          input_ [type_ "text", name_ "inflowPayee", placeholder_ "Payee"]
          input_ [type_ "text", name_ "inflowAmount", placeholder_ "0.00 (negative = opening balance correction)"]
        button_ [type_ "submit"] "Add inflow"

-- | The same shape as 'newInflowForm', pre-filled and pointed at the
-- @edit-inflow@ route instead of @inflow@ — the "Edit" control inside
-- 'editControls'.
editInflowForm :: CsrfToken -> [Account] -> Transaction -> Cents -> Html ()
editInflowForm csrf accounts tx amt =
  csrfForm_
    csrf
    [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#transactions-content", hxSwap_ "outerHTML"]
    $ do
      div_ [class_ "form-grid"] $ do
        select_ [name_ "inflowAccountId"] (mapM_ (accountOption (Just tx.accountId)) (accountChoices False (Just tx.accountId) accounts))
        input_ [type_ "date", name_ "inflowDate", value_ (dayText tx.date)]
        input_ [type_ "text", name_ "inflowPayee", value_ tx.payee]
        input_ [type_ "text", name_ "inflowAmount", value_ (centsToEuroText amt)]
      button_ [type_ "submit"] "Save"
  where
    routePath = "/transactions/" <> transactionIdText tx.id <> "/edit-inflow"

-- | The split editor: starts with one line, grows/shrinks via plain
-- DOM cloning in the Alpine @splitEditor@ component
-- (@static/app.js@) — no @x-for@/@\<template\>@, just
-- @lines.lastElementChild.cloneNode(true)@, which sidesteps relying on
-- more elaborate templating support from the vendored Alpine CSP
-- build. Every line's two inputs share the same @name@ attributes
-- (@lineCategoryId@\/@lineAmount@) regardless of how many lines exist
-- — 'lookupAll' on the server collects all of them, so no per-row
-- indexed naming is needed. The "Receipt total" field is never
-- submitted (no @name@ attribute): it only feeds the live client-side
-- "Unallocated" calculation, which Haskell never trusts — it still
-- derives @transactionAmount@ strictly from whatever lines actually
-- arrive (invariant 3).
-- | Wrapped in @\<details\>@ (id @new-expense-details@, the @n@
-- keyboard shortcut) — see 'newInflowForm'.
newSpendingForm :: CsrfToken -> Day -> [Account] -> [Category] -> Html ()
newSpendingForm csrf today accounts categories =
  details_ [id_ "new-expense-details", class_ "entry-drawer", name_ "entry-drawer"] $ do
    summary_ [role_ "button", class_ "outline"] ("+ New Expense " <> kbd_ "n")
    csrfForm_
      csrf
      [ method_ "post"
      , action_ "/transactions/spending"
      , hxPost_ "/transactions/spending"
      , hxTarget_ "#transactions-content"
      , hxSwap_ "outerHTML"
      , xData_ "splitEditor()"
      ]
      $ do
        div_ [class_ "form-grid"] $ do
          select_ [name_ "spendingAccountId"] (mapM_ (accountOption Nothing) (accountChoices True Nothing accounts))
          input_ [type_ "date", name_ "spendingDate", value_ (dayText today)]
          input_ [type_ "text", name_ "spendingPayee", placeholder_ "Payee"]
          input_
            [ type_ "text"
            , xModel_ "receiptTotal"
            , xOn_ "input" "recalc()"
            , placeholder_ "Receipt total (optional)"
            ]
        div_ [xRef_ "lines"] (splitLineRow categories Nothing)
        button_ [type_ "button", class_ "secondary outline btn-sm", xOn_ "click" "addLine()"] "+ Add split line"
        p_ [xText_ "remainingLabel"] ""
        button_ [type_ "submit"] "Add expense"

-- | The same shape as 'newSpendingForm', pre-filled (one row per
-- existing split line) and pointed at @edit-spending@ instead of
-- @spending@.
editSpendingForm :: CsrfToken -> [Account] -> [Category] -> Transaction -> NonEmpty TransactionLine -> Html ()
editSpendingForm csrf accounts categories tx lines' =
  csrfForm_
    csrf
    [ method_ "post"
    , action_ routePath
    , hxPost_ routePath
    , hxTarget_ "#transactions-content"
    , hxSwap_ "outerHTML"
    , xData_ "splitEditor()"
    ]
    $ do
      div_ [class_ "form-grid"] $ do
        select_ [name_ "spendingAccountId"] (mapM_ (accountOption (Just tx.accountId)) (accountChoices True (Just tx.accountId) accounts))
        input_ [type_ "date", name_ "spendingDate", value_ (dayText tx.date)]
        input_ [type_ "text", name_ "spendingPayee", value_ tx.payee]
        input_
          [ type_ "text"
          , xModel_ "receiptTotal"
          , xOn_ "input" "recalc()"
          , placeholder_ "Receipt total (optional)"
          ]
      div_ [xRef_ "lines"] $
        mapM_ (\l -> splitLineRow categories (Just (l.categoryId, negateCents l.amount))) (toList lines')
      button_ [type_ "button", class_ "secondary outline btn-sm", xOn_ "click" "addLine()"] "+ Add split line"
      p_ [xText_ "remainingLabel"] ""
      button_ [type_ "submit"] "Save"
  where
    routePath = "/transactions/" <> transactionIdText tx.id <> "/edit-spending"

-- | @prefill@ is @(category, typed amount)@ — note this is the amount
-- as the user *typed* it (positive = expense), the negation of the
-- stored, already-negated line amount — so an edit form shows the same
-- figure a fresh entry would have asked for, not the sign-flipped
-- stored one.
splitLineRow :: [Category] -> Maybe (CategoryId, Cents) -> Html ()
splitLineRow categories prefill =
  div_ [class_ "split-line"] $ do
    select_ [name_ "lineCategoryId"] (mapM_ (categoryOption (fst <$> prefill)) (categoryChoices (fst <$> prefill) categories))
    input_
      ( [type_ "text", name_ "lineAmount", placeholder_ "0.00 (negative = refund)", xOn_ "input" "recalc()"]
          ++ maybe [] (\(_, amt) -> [value_ (centsToEuroText amt)]) prefill
      )
    button_ [type_ "button", class_ "secondary outline btn-sm", xOn_ "click" "removeLine($event)"] "Remove"

-- | Wrapped in @\<details\>@ (id @new-transfer-details@, the @t@
-- keyboard shortcut) — see 'newInflowForm'.
newTransferForm :: CsrfToken -> Day -> [Account] -> Html ()
newTransferForm csrf today accounts =
  details_ [id_ "new-transfer-details", class_ "entry-drawer", name_ "entry-drawer"] $ do
    summary_ [role_ "button", class_ "secondary outline"] ("+ New Transfer " <> kbd_ "t")
    csrfForm_
      csrf
      [ method_ "post"
      , action_ "/transactions/transfer"
      , hxPost_ "/transactions/transfer"
      , hxTarget_ "#transactions-content"
      , hxSwap_ "outerHTML"
      ]
      $ do
        div_ [class_ "form-grid"] $ do
          select_ [name_ "transferFromAccountId"] (mapM_ (accountOption Nothing) (accountChoices False Nothing accounts))
          select_ [name_ "transferToAccountId"] (mapM_ (accountOption Nothing) (accountChoices False Nothing accounts))
          input_ [type_ "date", name_ "transferDate", value_ (dayText today)]
          input_ [type_ "number", step_ "0.01", min_ "0", name_ "transferAmount", placeholder_ "0.00"]
        button_ [type_ "submit"] "Add transfer"

-- | The same shape as 'newTransferForm', pre-filled and pointed at
-- @edit-transfer@ instead of @transfer@. @counterpartAcc@/@legAmount@
-- come from whichever leg's "Edit" was clicked (see 'editControls');
-- the stored sign tells us which side is "from" (negative — this leg
-- loses money) and which is "to" (positive), since both legs of the
-- *same* transfer get replaced together either way (there's no single
-- "the" leg being edited independently of the other).
editTransferForm :: CsrfToken -> [Account] -> Transaction -> AccountId -> Cents -> Html ()
editTransferForm csrf accounts tx counterpartAcc legAmount =
  csrfForm_
    csrf
    [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#transactions-content", hxSwap_ "outerHTML"]
    $ do
      div_ [class_ "form-grid"] $ do
        select_ [name_ "transferFromAccountId"] (mapM_ (accountOption (Just fromAccId)) (accountChoices False (Just fromAccId) accounts))
        select_ [name_ "transferToAccountId"] (mapM_ (accountOption (Just toAccId)) (accountChoices False (Just toAccId) accounts))
        input_ [type_ "date", name_ "transferDate", value_ (dayText tx.date)]
        input_ [type_ "number", step_ "0.01", min_ "0", name_ "transferAmount", value_ (centsToEuroText absAmount)]
      button_ [type_ "submit"] "Save"
  where
    routePath = "/transactions/" <> transactionIdText tx.id <> "/edit-transfer"
    (fromAccId, toAccId, absAmount)
      | legAmount < zeroCents = (tx.accountId, counterpartAcc, negateCents legAmount)
      | otherwise = (counterpartAcc, tx.accountId, legAmount)

transactionsTable :: CsrfToken -> [Account] -> [Category] -> [Transaction] -> [Transaction] -> Html ()
transactionsTable csrf accounts categories allTxsInMonth transactions =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Transactions register"] $
    table_ $ do
      thead_ $
        tr_ $ do
          th_ "Date"
          th_ "Account"
          th_ "Payee"
          th_ "Category"
          th_ [class_ "amount"] "Amount"
          th_ "Status"
          th_ [class_ "actions-col"] ""
      tbody_ (mapM_ (transactionRow csrf accounts categories allTxsInMonth) transactions)

transactionRow :: CsrfToken -> [Account] -> [Category] -> [Transaction] -> Transaction -> Html ()
transactionRow csrf accounts categories allTxsInMonth tx = do
  tr_ [class_ "tx-row"] $ do
    td_ (toHtml (dayText tx.date))
    td_ (toHtml (accountNameFor accounts tx.accountId))
    td_ (toHtml tx.payee)
    td_ (toHtml (categorizationText accounts categories tx.categorization))
    td_ [class_ "amount"] (toHtml (centsToEuroText (transactionAmount tx)))
    td_ (statusBadge tx.status)
    td_ [class_ "actions-cell"] $
      div_ [class_ "row-actions"] $ do
        clearButton csrf tx
        editToggle allTxsInMonth tx
        deleteButton csrf allTxsInMonth tx
  unless (isLockedTransaction allTxsInMonth tx) $
    tr_ [class_ "tx-edit-row"] $
      td_ [colspan_ "7"] $
        div_ [class_ "edit-panel"] $
          case tx.categorization of
            Inflow amt -> editInflowForm csrf accounts tx amt
            TransferLeg _ counterpartAcc amt -> editTransferForm csrf accounts tx counterpartAcc amt
            Categorized ls -> editSpendingForm csrf accounts categories tx ls

-- | The status column's badge — the lowercase 'transactionStatusToText'
-- string, wrapped so it can be styled, but never changed as text
-- content (tests match on the exact lowercase word).
statusBadge :: TransactionStatus -> Html ()
statusBadge status = span_ [class_ ("status-badge status-" <> statusText)] (toHtml statusText)
  where
    statusText = transactionStatusToText status

-- | Lets the register mark a transaction as seen on the bank statement
-- (Uncleared <-> Cleared, see Domain.Types.toggleCleared) — the first
-- step toward reconciling. No button once a transaction is
-- Reconciled: that status only changes via Api.Accounts' account-wide
-- reconcile action, never a single click here.
clearButton :: CsrfToken -> Transaction -> Html ()
clearButton csrf tx
  | tx.status == Reconciled = mempty
  | otherwise =
      let routePath = "/transactions/" <> transactionIdText tx.id <> "/clear"
      in csrfForm_ csrf [method_ "post", action_ routePath] $
           button_
             [ type_ "submit"
             , class_ "secondary outline btn-sm"
             , hxPost_ routePath
             , hxTarget_ "#transactions-content"
             , hxSwap_ "outerHTML"
             ]
             (if tx.status == Uncleared then "Clear" else "Unclear")

-- | True once a transaction can no longer be edited/deleted: either it
-- is itself 'Reconciled', or (AUDIT-02.4) it's one leg of a transfer
-- whose *other* leg already is — 'Db.deleteTransaction'/'Db.updateTransfer'
-- already enforce that server-side (deleting or replacing one leg
-- always touches both), so this just keeps the register from offering
-- a control that can only ever fail.
isLockedTransaction :: [Transaction] -> Transaction -> Bool
isLockedTransaction allTxsInMonth tx
  | tx.status == Reconciled = True
  | otherwise = case tx.categorization of
      TransferLeg transferId _ _ -> any (isReconciledSiblingOf transferId tx) allTxsInMonth
      _ -> False
  where
    isReconciledSiblingOf transferId this other =
      other.id /= this.id
        && other.status == Reconciled
        && case other.categorization of
             TransferLeg otherTransferId _ _ -> otherTransferId == transferId
             _ -> False

-- | A per-row @\<details\>@ (containing only its @\<summary\>@ — the
-- actual edit form lives in the companion @tr.tx-edit-row@ 'transactionRow'
-- emits right after this one, so toggling this never changes the
-- row's column widths) that reveals that companion row purely via the
-- @tr.tx-row:has(details.edit-toggle[open]) + tr.tx-edit-row@ CSS rule
-- (@static/app.css@) — the plan's "inline row" alternative to a
-- @\<dialog\>@ (Track A Step 5), same reasoning as the entry drawers in
-- Step 4. Nothing renders here once 'isLockedTransaction': there's
-- nothing a submit could do but fail server-side anyway (see
-- 'Db.updateInflow' and friends).
editToggle :: [Transaction] -> Transaction -> Html ()
editToggle allTxsInMonth tx
  | isLockedTransaction allTxsInMonth tx = mempty
  | otherwise =
      details_ [id_ ("edit-details-" <> transactionIdText tx.id), class_ "edit-toggle"] $
        summary_ [role_ "button", class_ "secondary outline btn-sm"] "Edit"

-- | No button once 'isLockedTransaction' — the server-side guard in
-- 'Db.deleteTransaction' is the real enforcement
-- ('CannotModifyReconciledTransaction'), this is just not offering a
-- control that can only ever fail.
deleteButton :: CsrfToken -> [Transaction] -> Transaction -> Html ()
deleteButton csrf allTxsInMonth tx
  | isLockedTransaction allTxsInMonth tx = mempty
  | otherwise =
      let routePath = "/transactions/" <> transactionIdText tx.id <> "/delete"
      in csrfForm_ csrf [method_ "post", action_ routePath] $
           button_
             [ type_ "submit"
             , class_ "outline btn-sm btn-danger"
             , hxPost_ routePath
             , hxTarget_ "#transactions-content"
             , hxSwap_ "outerHTML"
             , hxConfirm_ "Delete this transaction? This cannot be undone."
             ]
             "Delete"

transactionIdText :: TransactionId -> Text
transactionIdText (TransactionId i) = Text.pack (show i)

-- | An HTML @\<input type="date"\>@ value (@"YYYY-MM-DD"@) — 'Day's
-- 'Show' instance already renders that, so there's no separate format
-- string to keep in sync with 'parseIsoDate'.
dayText :: Day -> Text
dayText = Text.pack . show

-- | A single-line 'Categorized' split shows just its category name —
-- the row's own @Amount@ column already shows the figure, so repeating
-- it would be redundant. A 2+-line split instead shows each line's own
-- signed euro amount, since the @Amount@ column there is only the sum:
-- multiple lines may legally target the *same* category (e.g. two
-- separate items on one receipt, Product Owner decision), so the
-- category name alone would otherwise make a two-line split
-- indistinguishable from a one-line one.
categorizationText :: [Account] -> [Category] -> Categorization -> Text
categorizationText _ categories (Categorized (l :| [])) =
  categoryNameFor categories l.categoryId
categorizationText _ categories (Categorized ls) =
  Text.intercalate
    ", "
    [ categoryNameFor categories l.categoryId <> " (" <> centsToEuroText l.amount <> ")"
    | l <- toList ls
    ]
categorizationText _ _ (Inflow _) = "Ready to Assign"
categorizationText accounts _ (TransferLeg _ counterpartAcc _) = "Transfer: " <> accountNameFor accounts counterpartAcc

accountNameFor :: [Account] -> AccountId -> Text
accountNameFor accounts aid = case filter ((== aid) . (.id)) accounts of
  (a : _) -> a.name
  []      -> "—"

categoryNameFor :: [Category] -> CategoryId -> Text
categoryNameFor categories cid = case filter ((== cid) . (.id)) categories of
  (c : _) -> c.name
  []      -> "—"

-- | Parses a decimal id out of an HTML @\<select\>@'s value, total and
-- without 'Prelude.read' (CLAUDE.md "Total functions only").
parseAccountId :: Text -> Maybe AccountId
parseAccountId t = AccountId <$> parseInt64 t

parseCategoryId :: Text -> Maybe CategoryId
parseCategoryId t = CategoryId <$> parseInt64 t

-- | Parses every (category, amount) pair the split editor submitted,
-- in order, short-circuiting on the first invalid one. The amount is
-- *signed* (via 'Api.Money.parseNonZeroSignedEuros', not
-- 'Api.Money.parsePositiveEuros'): a negative line is a refund/credit
-- against that category — see the module header.
parseSplitLines :: [(Text, Text)] -> Either Text [TransactionLine]
parseSplitLines = traverse parseOneLine
  where
    parseOneLine (catText, amtText) = case parseCategoryId catText of
      Nothing -> Left "Unknown category."
      Just cid -> case parseNonZeroSignedEuros amtText of
        Nothing -> Left "Invalid amount."
        Just amt -> Right (TransactionLine cid (negateCents amt))

parseInt64 :: Text -> Maybe Int64
parseInt64 t = case TextRead.decimal t of
  Right (n, rest) | Text.null rest -> Just n
  _                                -> Nothing

-- | Parses an HTML @\<input type="date"\>@ value (@"YYYY-MM-DD"@),
-- total and without 'Data.Time.Format.parseTimeM' (which can throw).
-- Bounds the year to @[1900,2200]@, matching 'Domain.Types.mkYearMonth'
-- (AUDIT-01): 'Data.Time.fromGregorianValid' otherwise happily accepts
-- an astronomically large year (e.g. @"99999999-01-01"@), which would
-- then make 'Domain.Budget.monthsThrough'/'rolloverMonths' fold over
-- billions of months the moment that transaction's month is reached.
parseIsoDate :: Text -> Maybe Day
parseIsoDate t = case Text.splitOn "-" t of
  [y, m, d] -> do
    y' <- parseInt64 y
    m' <- parseInt64 m
    d' <- parseInt64 d
    if y' < 1900 || y' > 2200
      then Nothing
      else fromGregorianValid (fromIntegral y') (fromIntegral m') (fromIntegral d')
  _ -> Nothing

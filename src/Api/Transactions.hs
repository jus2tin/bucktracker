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

import Control.Monad (join, void)
import Control.Monad.IO.Class (MonadIO)
import qualified Data.ByteString as BS
import Data.List (find, nub, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)), toList)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import Data.Time (Day)
import Lucid (Html)
import Network.HTTP.Types.URI (Query, parseQuery)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (domainErrorText)
import Api.Form (ensure, hoistEither, hoistMaybe)
import Api.Middleware (CsrfToken)
import Api.Monad (ActionM, AppM, ConnM, askCsrfToken, db, dbE, localToday, resolveViewedMonth, runConnMutation, withConnEnv)
import Api.Money (parseNonZeroSignedEuros, parsePositiveEuros)
import qualified Db.Account as Db
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Api.View.Budget (overspendingNudgeBanner)
import Api.View.Common (accountsStripAside, pageOrFragmentWithStrip, paydayCtaIfPositive)
import Api.View.Transactions (TransactionFilters (..), quickAddPanel, transactionsContent, triageBar)
import Domain.Account (Account, buildAccountsStrip, isArchived)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available, budgetFor)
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
  , parseYearMonth
  , transactionStatusFromText
  , zeroCents
  )
import Web.FormUrlEncoded (Form, FromForm (fromForm), lookupAll, parseUnique)

type TransactionsApi =
  "transactions"
    :> QueryParam "month" Text
    :> QueryParam "account" Text
    :> QueryParam "category" CategoryId
    :> QueryParam "status" Text
    :> Get '[HTML] (Html ())
    :<|> "transactions" :> "quick-add" :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> Header "HX-Current-URL" Text :> "transactions" :> "inflow" :> ReqBody '[FormUrlEncoded] NewInflowForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> Header "HX-Current-URL" Text :> "transactions" :> "spending" :> ReqBody '[FormUrlEncoded] NewSpendingForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> Header "HX-Current-URL" Text :> "transactions" :> "transfer" :> ReqBody '[FormUrlEncoded] NewTransferForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> Header "HX-Current-URL" Text :> "transactions" :> Capture "id" TransactionId :> "clear" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> Header "HX-Current-URL" Text :> "transactions" :> Capture "id" TransactionId :> "delete" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> Header "HX-Current-URL" Text :> "transactions" :> Capture "id" TransactionId :> "edit-inflow" :> ReqBody '[FormUrlEncoded] NewInflowForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> Header "HX-Current-URL" Text :> "transactions" :> Capture "id" TransactionId :> "edit-spending" :> ReqBody '[FormUrlEncoded] NewSpendingForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> Header "HX-Current-URL" Text :> "transactions" :> Capture "id" TransactionId :> "edit-transfer" :> ReqBody '[FormUrlEncoded] NewTransferForm :> Post '[HTML] (Html ())

-- | Fields are prefixed so the three forms on one page never collide
-- on a shared @name@ attribute — 'FromForm' parses by field name (and
-- so three records could never share one literal field name without
-- 'DuplicateRecordFields', which this module doesn't enable). Each
-- form's own @*QuickAddSource@ (Track UX Step UX-2) is a manual parse
-- of the one, shared HTML hidden-field name @quickAddSource@ (see
-- 'Api.View.Transactions.Forms.quickAddHiddenField') — present, holding
-- @"quick-add"@, only when this came from the global @+Transaction@
-- dialog's quick-add panel rather than the @\/transactions@ toolbar;
-- see 'withError'\/'renderDefault'.
data NewInflowForm = NewInflowForm
  { inflowAccountId      :: Text
  , inflowDate           :: Text
  , inflowPayee          :: Text
  , inflowAmount         :: Text
  , inflowQuickAddSource :: Maybe Text
  }

instance FromForm NewInflowForm where
  fromForm :: Form -> Either Text NewInflowForm
  fromForm f =
    NewInflowForm
      <$> parseUnique "inflowAccountId" f
      <*> parseUnique "inflowDate" f
      <*> parseUnique "inflowPayee" f
      <*> parseUnique "inflowAmount" f
      <*> pure (listToMaybe (lookupAll "quickAddSource" f))

-- | A manual 'FromForm' instance instead of 'Generic' deriving:
-- @lineCategoryId@/@lineAmount@ each repeat once per split line
-- ('lookupAll' collects every value under that key, in submission
-- order). @spendingQuickAddSource@: see 'NewInflowForm'.
data NewSpendingForm = NewSpendingForm
  { spendingAccountId :: Text
  , spendingDate      :: Text
  , spendingPayee     :: Text
  , spendingLineCategoryIds :: [Text]
  , spendingLineAmounts     :: [Text]
  , spendingQuickAddSource  :: Maybe Text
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
      <*> pure (listToMaybe (lookupAll "quickAddSource" f))

-- | @transferQuickAddSource@: see 'NewInflowForm'.
data NewTransferForm = NewTransferForm
  { transferFromAccountId :: Text
  , transferToAccountId   :: Text
  , transferDate          :: Text
  , transferAmount        :: Text
  , transferQuickAddSource :: Maybe Text
  }

instance FromForm NewTransferForm where
  fromForm :: Form -> Either Text NewTransferForm
  fromForm f =
    NewTransferForm
      <$> parseUnique "transferFromAccountId" f
      <*> parseUnique "transferToAccountId" f
      <*> parseUnique "transferDate" f
      <*> parseUnique "transferAmount" f
      <*> pure (listToMaybe (lookupAll "quickAddSource" f))

transactionsServer :: ServerT TransactionsApi AppM
transactionsServer =
  listTransactionsHandler
    :<|> quickAddHandler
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
listTransactionsHandler :: Maybe Text -> Maybe Text -> Maybe CategoryId -> Maybe Text -> AppM (Html ())
listTransactionsHandler monthParam accountParam categoryParam statusParam = do
  ym <- resolveViewedMonth monthParam
  let filters =
        TransactionFilters
          { tfAccount = accountParam >>= parseAccountFilterText
          , tfCategory = categoryParam
          , tfStatus = statusParam >>= transactionStatusFromText
          }
  withConnEnv (renderFragment Nothing ym filters Nothing)

-- | @""@ (no @?account=@, or the "clear filter" link) means "no
-- filter" — a bad id is treated the same way, since this only ever
-- narrows what's already shown.
parseAccountFilterText :: Text -> Maybe AccountId
parseAccountFilterText t
  | Text.null (Text.strip t) = Nothing
  | otherwise = parseAccountId t

-- | Every mutating handler's single entry point (AUDIT-27) — same
-- shape as 'Api.Accounts.renderOutcome'/'Api.Categories.renderOutcome':
-- routes 'Left'\/'Right' to 'withError'\/'renderDefault', within the one
-- 'Api.Monad.withConnEnv' checkout 'Api.Monad.runConnMutation' borrows.
-- @qas@ (Track UX Step UX-2): the submitted form's own
-- @*QuickAddSource@, 'Just "quick-add"' only for a submission from the
-- global quick-add dialog rather than the @\/transactions@ toolbar —
-- see 'withError'\/'renderDefault'. Every non-create mutation
-- (clear\/delete\/edit) always passes 'Nothing': none of those are
-- reachable from the quick-add dialog. @viewedCtx@ is whichever
-- month\/account filter the triggering page was actually showing (see
-- 'viewedContextFromCurrentUrl'), so re-rendering after the mutation
-- lands back on that same view instead of always snapping to today's
-- month.
renderOutcome :: Maybe Text -> (YearMonth, TransactionFilters) -> Maybe Text -> Either Text () -> ConnM (Html ())
renderOutcome hx viewedCtx qas (Left msg) = withError hx viewedCtx qas msg
renderOutcome hx viewedCtx qas (Right ()) = renderDefault hx viewedCtx qas

-- | Resolves the month\/account filter a mutating request's own
-- triggering page was actually viewing, from HTMX's own
-- @HX-Current-URL@ request header (sent with every HTMX request,
-- carrying the full URL of the page HTMX is currently rendering) —
-- so clearing\/deleting\/editing\/adding a transaction while browsing
-- @?month=2026-11@ or @?month=2026-11&account=2@ re-renders that exact
-- view afterward, instead of always snapping back to today's month
-- the way a plain, non-HTMX fallback POST still reasonably does
-- (no @HX-Current-URL@ at all, since there's no HTMX request to carry
-- one). Malformed, absent, or query-less URLs all fall back the same
-- way 'resolveViewedMonth'\/'parseAccountFilterText' already do on
-- their own. Extended in Track UX Step UX-4 to also preserve
-- @&category=@\/@&status=@ the same way @&account=@ already was.
viewedContextFromCurrentUrl :: MonadIO m => Maybe Text -> m (YearMonth, TransactionFilters)
viewedContextFromCurrentUrl currentUrl = do
  today <- localToday
  let queryItems = maybe [] (parseQuery . TextEncoding.encodeUtf8 . queryTextOf) currentUrl
      ym = fromMaybe (dayToYearMonth today) (lookupQueryText "month" queryItems >>= parseYearMonth)
      filters =
        TransactionFilters
          { tfAccount = lookupQueryText "account" queryItems >>= parseAccountFilterText
          , tfCategory = lookupQueryText "category" queryItems >>= parseCategoryId
          , tfStatus = lookupQueryText "status" queryItems >>= transactionStatusFromText
          }
  pure (ym, filters)

-- | The @?...@ query-string suffix of a full URL (e.g.
-- @"http://localhost:8080/transactions?month=2026-11&account=1"@),
-- with any trailing @#fragment@ already dropped —
-- 'Network.HTTP.Types.URI.parseQuery' itself only ever parses a bare
-- query string, never a full URL. @""@ (no @?@ found at all) is a
-- safe, total result either way: 'parseQuery' on an empty
-- 'BS.ByteString' is just @[]@.
queryTextOf :: Text -> Text
queryTextOf url = Text.drop 1 (snd (Text.breakOn "?" (fst (Text.breakOn "#" url))))

-- | One query parameter's raw text value, leniently UTF-8 decoded —
-- 'Nothing' for a missing key or a key present with no @=value@ at all
-- (@Just Nothing@ in 'Network.HTTP.Types.URI.Query'\'s own shape).
lookupQueryText :: BS.ByteString -> Query -> Maybe Text
lookupQueryText key items = do
  value <- join (lookup key items)
  pure (TextEncoding.decodeUtf8With TextEncodingError.lenientDecode value)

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
knownAccounts :: [AccountId] -> ActionM [Account]
knownAccounts aids = do
  accounts <- db Db.listAccounts
  ensure "Unknown account." (all (\aid -> any ((== aid) . (.id)) accounts) aids)
  pure accounts

-- | Parses and validates an inflow form's fields; returns the fetched
-- accounts alongside the parsed values so 'createInflowHandler'\/
-- 'editInflowHandler' can run their own further archived-account
-- check on top without a second query.
validateInflowForm :: NewInflowForm -> ActionM ([Account], AccountId, Day, Text, Cents)
validateInflowForm form = do
  aid <- hoistMaybe "Unknown account." (parseAccountId (inflowAccountId form))
  day <- hoistMaybe "Invalid date." (parseIsoDashedDate (inflowDate form))
  amt <- hoistMaybe "Invalid amount." (parseNonZeroSignedEuros (inflowAmount form))
  payee <- either (const (throwError "Invalid payee.")) pure (validatePayee (inflowPayee form))
  accounts <- knownAccounts [aid]
  pure (accounts, aid, day, payee, amt)

-- | Unlike every other mutation here, a successful inflow doesn't just
-- re-render @viewedCtx@'s own view — it also surfaces the Payday
-- Allocation CTA (Track UX Step UX-3, 'Api.View.Common.paydayCtaIfPositive')
-- when this inflow's own month now has a positive Ready to Assign, so
-- 'renderInflowOutcome' carries the inflow's 'Day' through on success
-- instead of discarding it like 'renderOutcome' does.
createInflowHandler :: Maybe Text -> Maybe Text -> NewInflowForm -> AppM (Html ())
createInflowHandler hx currentUrl form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderInflowOutcome hx viewedCtx form.inflowQuickAddSource) $ do
    (accounts, aid, day, payee, amt) <- validateInflowForm form
    ensure "Cannot add a transaction to an archived account." (not (maybe False isArchived (find ((== aid) . (.id)) accounts)))
    _ <- dbE domainErrorText (\conn -> Db.insertInflow conn aid day payee defaultStatus amt Nothing)
    pure day

editInflowHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewInflowForm -> AppM (Html ())
editInflowHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderOutcome hx viewedCtx Nothing) $ do
    (accounts, aid, day, payee, amt) <- validateInflowForm form
    existing <- db (`Db.getTransaction` txId')
    ensure "Cannot move a transaction onto an archived account." (not (maybe False (movesOntoArchivedAccount accounts aid) existing))
    void (dbE (reconciledErrorText "edit") (\conn -> Db.updateInflow conn txId' aid day payee amt))

-- | True when @aid@ differs from @existing@'s current account and is
-- itself archived (AUDIT-03.3) — see the module header.
movesOntoArchivedAccount :: [Account] -> AccountId -> Transaction -> Bool
movesOntoArchivedAccount accounts aid existing =
  aid /= existing.accountId && maybe False isArchived (find ((== aid) . (.id)) accounts)

-- | Parses and validates a spending (split) form's fields; returns
-- the fetched accounts\/categories alongside the parsed values — same
-- reasoning as 'validateInflowForm'.
validateSpendingForm
  :: NewSpendingForm -> ActionM ([Account], [Category], AccountId, Day, Text, NonEmpty TransactionLine)
validateSpendingForm form = do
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
  accounts <- knownAccounts [aid]
  categories <- db Db.listCategories
  ensure "Unknown category." (all (\l -> any ((== l.categoryId) . (.id)) categories) (toList lines'))
  pure (accounts, categories, aid, day, payee, lines')

createSpendingHandler :: Maybe Text -> Maybe Text -> NewSpendingForm -> AppM (Html ())
createSpendingHandler hx currentUrl form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderSpendingOutcome hx viewedCtx form.spendingQuickAddSource) $ do
    (accounts, categories, aid, day, payee, lines') <- validateSpendingForm form
    ensure "Cannot add a transaction to an archived account." (not (maybe False isArchived (find ((== aid) . (.id)) accounts)))
    ensure "Cannot categorize a transaction against an archived category." (not (any (isArchivedLine categories) (toList lines')))
    _ <- dbE domainErrorText (\conn -> Db.insertSpending conn aid day payee defaultStatus lines' Nothing)
    pure (day, fmap (.categoryId) lines')

editSpendingHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewSpendingForm -> AppM (Html ())
editSpendingHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderSpendingOutcome hx viewedCtx Nothing) $ do
    (accounts, categories, aid, day, payee, lines') <- validateSpendingForm form
    existing <- db (`Db.getTransaction` txId')
    ensure "Cannot move a transaction onto an archived account." (not (maybe False (movesOntoArchivedAccount accounts aid) existing))
    ensure
      "Cannot categorize a transaction against a newly chosen archived category."
      (not (maybe False (movesOntoArchivedCategory categories lines') existing))
    _ <- dbE (reconciledErrorText "edit") (\conn -> Db.updateSpending conn txId' aid day payee lines')
    pure (day, fmap (.categoryId) lines')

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
validateTransferForm :: NewTransferForm -> ActionM ([Account], AccountId, AccountId, Day, Cents)
validateTransferForm form = do
  fromAid <- hoistMaybe "Unknown account." (parseAccountId (transferFromAccountId form))
  toAid <- hoistMaybe "Unknown account." (parseAccountId (transferToAccountId form))
  day <- hoistMaybe "Invalid date." (parseIsoDashedDate (transferDate form))
  amt <- hoistMaybe "Invalid amount." (parsePositiveEuros (transferAmount form))
  accounts <- knownAccounts [fromAid, toAid]
  pure (accounts, fromAid, toAid, day, amt)

createTransferHandler :: Maybe Text -> Maybe Text -> NewTransferForm -> AppM (Html ())
createTransferHandler hx currentUrl form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderOutcome hx viewedCtx form.transferQuickAddSource) $ do
    (accounts, fromAid, toAid, day, amt) <- validateTransferForm form
    ensure
      "Cannot add a transaction to an archived account."
      (not (any (\acc -> acc.id `elem` [fromAid, toAid] && isArchived acc) accounts))
    void (dbE domainErrorText (\conn -> Db.insertTransfer conn (fromAid, toAid) day defaultStatus amt))

editTransferHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewTransferForm -> AppM (Html ())
editTransferHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderOutcome hx viewedCtx Nothing) $ do
    (accounts, fromAid, toAid, day, amt) <- validateTransferForm form
    existing <- db (`Db.getTransaction` txId')
    ensure
      "Cannot move a transfer onto an archived account."
      (not (maybe False (movesOntoArchivedTransferAccount accounts fromAid toAid) existing))
    void (dbE (reconciledErrorText "edit") (\conn -> Db.updateTransfer conn txId' (fromAid, toAid) day amt))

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
toggleClearedHandler :: Maybe Text -> Maybe Text -> TransactionId -> AppM (Html ())
toggleClearedHandler hx currentUrl txId' = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderOutcome hx viewedCtx Nothing) $ db (`Db.setTransactionCleared` txId')

-- | Deletes a transaction (both legs, for a transfer). Blocked
-- server-side on an already-'Reconciled' transaction; the page itself
-- never renders a Delete button for one, so this is defense in depth.
deleteTransactionHandler :: Maybe Text -> Maybe Text -> TransactionId -> AppM (Html ())
deleteTransactionHandler hx currentUrl txId' = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderOutcome hx viewedCtx Nothing) $
    void (dbE (reconciledErrorText "delete") (`Db.deleteTransaction` txId'))

defaultStatus :: TransactionStatus
defaultStatus = Uncleared

-- | Every mutating handler's error path — a quick-add-dialog
-- submission (@qas = Just "quick-add"@) re-renders just
-- @#quick-add-panel@; everything else re-renders @viewedCtx@'s own
-- month\/account filter (see 'renderOutcome'), via 'renderFragment'.
withError :: Maybe Text -> (YearMonth, TransactionFilters) -> Maybe Text -> Text -> ConnM (Html ())
withError _ _ (Just "quick-add") msg = renderQuickAddPanel (Just msg) Nothing
withError hx (ym, filters) _ msg = renderFragment hx ym filters (Just msg)

-- | Every mutating handler's success path — see 'withError'.
renderDefault :: Maybe Text -> (YearMonth, TransactionFilters) -> Maybe Text -> ConnM (Html ())
renderDefault _ _ (Just "quick-add") = renderQuickAddPanel Nothing (Just "Transaction added.")
renderDefault hx (ym, filters) _ = renderFragment hx ym filters Nothing

-- | 'createInflowHandler''s own single entry point (Track UX Step
-- UX-3) — like 'renderOutcome', but the success case carries the
-- newly-created inflow's 'Day' through, so the re-render can compute
-- and show the Payday Allocation CTA for *that* inflow's own month
-- (which may differ from "today", if the inflow was back- or
-- forward-dated) rather than just discarding it. The toolbar path
-- (@qas@ not @"quick-add"@) still re-renders @viewedCtx@'s own
-- month\/account filter (see 'renderOutcome'\/'viewedContextFromCurrentUrl'),
-- with the CTA folded in alongside it; the quick-add panel path has no
-- month\/account filter of its own to preserve.
renderInflowOutcome :: Maybe Text -> (YearMonth, TransactionFilters) -> Maybe Text -> Either Text Day -> ConnM (Html ())
renderInflowOutcome hx viewedCtx qas (Left msg) = withError hx viewedCtx qas msg
renderInflowOutcome hx (ym, filters) qas (Right day) =
  case qas of
    Just "quick-add" -> do
      cta <- paydayCtaFor day
      renderQuickAddPanelWithCta Nothing (Just "Transaction added.") cta
    -- UX4-03/Step UX-5: the non-quick-add path used to also call
    -- 'paydayCtaFor' here (its own 'Db.loadBudgetHistory' read) before
    -- 'renderFragmentWithCta' loaded a *second*, separate snapshot for
    -- the same request — 'PaydayCtaFor' instead defers to the one
    -- snapshot 'renderFragmentWithCta' already needs for its own
    -- triage bar\/viewed month.
    _ -> renderFragmentWithCta hx ym filters Nothing (PaydayCtaFor day)

-- | The Payday Allocation CTA (Track UX Step UX-3) for whichever month
-- @day@ falls in — empty when that month's Ready to Assign isn't
-- actually positive, see 'Api.View.Common.paydayCtaIfPositive'.
paydayCtaFor :: Day -> ConnM (Html ())
paydayCtaFor day = do
  (_, _, _, budgets, _) <- db (`Db.loadBudgetHistory` dayToYearMonth day)
  pure (paydayCtaIfPositive (dayToYearMonth day) budgets)

-- | 'createSpendingHandler'\/'editSpendingHandler''s own entry point
-- (Track UX Step UX-4's Contextual Overspending Nudge) — like
-- 'renderInflowOutcome', but carries the write's own 'Day' plus every
-- 'CategoryId' it touched through to the re-render, so
-- 'overspendingNudgeFor' can check *those* categories specifically
-- (not every category in the budget) for a now-negative balance.
renderSpendingOutcome
  :: Maybe Text -> (YearMonth, TransactionFilters) -> Maybe Text -> Either Text (Day, NonEmpty CategoryId) -> ConnM (Html ())
renderSpendingOutcome hx viewedCtx qas (Left msg) = withError hx viewedCtx qas msg
renderSpendingOutcome hx (ym, filters) qas (Right (day, touchedCids)) =
  case qas of
    Just "quick-add" -> do
      nudge <- overspendingNudgeFor day touchedCids
      renderQuickAddPanelWithCta Nothing (Just "Transaction added.") nudge
    -- UX4-03/Step UX-5: same reasoning as 'renderInflowOutcome' — the
    -- non-quick-add path used to call 'overspendingNudgeFor' (its own
    -- 'Db.loadBudgetHistory' read) *and* have 'renderFragmentWithCta'
    -- load a second one right after, three snapshots total across one
    -- POST \/transactions\/spending. 'SpendingNudgeFor' instead folds
    -- the nudge into that one shared snapshot.
    _ -> renderFragmentWithCta hx ym filters Nothing (SpendingNudgeFor day touchedCids)

-- | The Contextual Overspending Nudge (Track UX Step UX-4): for each of
-- @touchedCids@ that's still active and now has a negative
-- 'Domain.Budget.available' balance in @day@'s own month, one
-- "<Category> is overspent by €X" banner with an inline "Cover from
-- another category" drawer — worst shortfall first (a plain ascending
-- 'sortOn' over 'Domain.Budget.available' already puts the most
-- negative, i.e. the largest overspend, first). 'nub' guards against a
-- split that categorizes the same category twice in one submission.
overspendingNudgeFor :: Day -> NonEmpty CategoryId -> ConnM (Html ())
overspendingNudgeFor day touchedCids = do
  csrf <- askCsrfToken
  (_, _, categories, budgets, _) <- db (`Db.loadBudgetHistory` ym)
  let viewedBudget = budgetFor ym budgets
      overspent =
        sortOn
          snd
          [ (cat, available cm)
          | cid <- nub (toList touchedCids)
          , cat <- mapMaybe (\c -> if c.id == cid then Just c else Nothing) categories
          , not (isArchivedCategory cat)
          , cm <- mapMaybe (\m -> if m.categoryId == cid then Just m else Nothing) viewedBudget.categoryMonths
          , available cm < zeroCents
          ]
  pure (overspendingNudgeBanner csrf ym "/transactions" categories viewedBudget overspent)
  where
    ym = dayToYearMonth day

-- | Renders the register, for both a freshly-viewed @?month=@/
-- @?account=@ and a mutation's default-view re-render, always on the
-- one checked-out 'Db.Handle.DbConn' — a plain request gets a full page
-- back, an HTMX request gets just the @#transactions-content@ fragment
-- plus an out-of-band @#accounts-strip@ update (see
-- 'Api.View.Common.pageOrFragmentWithStrip'). One read snapshot per
-- request (Track B §1.4/DECOUPLE-01, MOD-3): 'renderFragmentWithCta'
-- folds what used to be three separate reads
-- ('Db.Transaction.loadTransactionsPage', 'loadAccountsStripSnapshot',
-- 'Db.Budget.loadBudgetHistory') into that one single
-- 'Db.Budget.loadBudgetHistory' call — it already carries every
-- account, category, and the *whole* transaction history (needed for
-- the rollover fold anyway), from which both @transactionsInMonth@
-- ('txsInYearMonth') and @stripItems@
-- ('Domain.Account.buildAccountsStrip') are now derived purely, in
-- memory, rather than re-querying the database for either.
renderFragment :: Maybe Text -> YearMonth -> TransactionFilters -> Maybe Text -> ConnM (Html ())
renderFragment hx ym filters err = renderFragmentWithCta hx ym filters err NoOutcomeCta

-- | What extra CTA\/nudge banner (if any) 'renderFragmentWithCta'
-- renders alongside the triage bar — a plain sum type, rather than a
-- pre-rendered @Html ()@ (UX4-03): building the banner's own 'Html ()'
-- needs its own 'Db.Budget.loadBudgetHistory' read, so handing one in
-- already-rendered meant 'renderInflowOutcome'\/'renderSpendingOutcome'
-- and this function each loaded that snapshot separately — up to three
-- times in one @POST \/transactions\/spending@. Threading the *request*
-- through instead lets 'outcomeCtaHtml' reuse the one snapshot
-- 'renderFragmentWithCta' already needs for its own triage bar\/viewed
-- month. 'PaydayCtaFor'\/'SpendingNudgeFor''s own 'Day' can fall in a
-- month other than @ym@ (a back-\/forward-dated inflow or spend) — safe
-- regardless, since 'Domain.Budget.monthsThrough' already folds every
-- month with any activity into the one @[MonthlyBudget]@ 'Db.loadBudgetHistory'
-- returns, whichever @ym@ it's called with.
data OutcomeCta
  = NoOutcomeCta
  | PaydayCtaFor Day
  | SpendingNudgeFor Day (NonEmpty CategoryId)

-- | Like 'renderFragment', with an extra slot for a CTA\/nudge banner
-- ('OutcomeCta'), rendered inside @#transactions-content@ itself
-- (never as a sibling of it — see
-- 'Api.View.Transactions.transactionsContent'), right after the
-- Step UX-4 triage bar — also computed here on *every* render (not
-- just a mutation's), from the same 'Db.Budget.loadBudgetHistory' read
-- 'Api.View.Common.paydayCtaIfPositive' already needed.
renderFragmentWithCta :: Maybe Text -> YearMonth -> TransactionFilters -> Maybe Text -> OutcomeCta -> ConnM (Html ())
renderFragmentWithCta hx ym filters err outcomeCta = do
  csrf <- askCsrfToken
  today <- localToday
  (accounts, _groups, categories, budgets, allTxs) <- db (`Db.loadBudgetHistory` ym)
  let stripItems = buildAccountsStrip accounts allTxs
      transactionsInMonth = txsInYearMonth ym allTxs
      viewedBudget = budgetFor ym budgets
      transactions = filterTransactions filters transactionsInMonth
      unclearedCount = length (filter ((== Uncleared) . (.status)) transactionsInMonth)
      overspentCount =
        length
          [ cm
          | cm <- viewedBudget.categoryMonths
          , available cm < zeroCents
          , maybe False (not . isArchivedCategory) (find ((== cm.categoryId) . (.id)) categories)
          ]
      triage = triageBar unclearedCount overspentCount viewedBudget.readyToAssign ym
      cta = outcomeCtaHtml csrf categories budgets outcomeCta
  pure
    ( pageOrFragmentWithStrip
        csrf
        hx
        "Transactions"
        stripItems
        (transactionsContent csrf err (triage <> cta) today ym filters accounts categories transactionsInMonth transactions)
    )

-- | Renders 'OutcomeCta' purely from the one @[MonthlyBudget]@
-- 'renderFragmentWithCta' already loaded — see its own Haddock.
outcomeCtaHtml :: CsrfToken -> [Category] -> [MonthlyBudget] -> OutcomeCta -> Html ()
outcomeCtaHtml _ _ _ NoOutcomeCta = mempty
outcomeCtaHtml _ _ budgets (PaydayCtaFor day) = paydayCtaIfPositive (dayToYearMonth day) budgets
outcomeCtaHtml csrf categories budgets (SpendingNudgeFor day touchedCids) =
  overspendingNudgeBanner csrf dayYm "/transactions" categories dayBudget overspent
  where
    dayYm = dayToYearMonth day
    dayBudget = budgetFor dayYm budgets
    overspent =
      sortOn
        snd
        [ (cat, available cm)
        | cid <- nub (toList touchedCids)
        , cat <- mapMaybe (\c -> if c.id == cid then Just c else Nothing) categories
        , not (isArchivedCategory cat)
        , cm <- mapMaybe (\m -> if m.categoryId == cid then Just m else Nothing) dayBudget.categoryMonths
        , available cm < zeroCents
        ]

-- | Narrows @transactionsInMonth@ to the rows actually rendered —
-- @allTxsInMonth@ itself must stay unfiltered (see
-- 'Api.View.Transactions.transactionsContent''s own note, AUDIT-02.4).
-- A category filter matches any line of a 'Categorized' transaction
-- (never an 'Domain.Transaction.Inflow'\/'Domain.Transaction.TransferLeg',
-- neither of which carries one at all).
filterTransactions :: TransactionFilters -> [Transaction] -> [Transaction]
filterTransactions filters = filter matches
  where
    matches tx =
      maybe True (== tx.accountId) filters.tfAccount
        && maybe True (hasCategoryLine tx) filters.tfCategory
        && maybe True (== tx.status) filters.tfStatus
    hasCategoryLine tx cid = case tx.categorization of
      Categorized ls -> any ((== cid) . (.categoryId)) (toList ls)
      _ -> False

-- | Narrows an already-loaded transaction history down to one month
-- (MOD-3) — lets 'renderFragmentWithCta' derive @transactionsInMonth@
-- purely from the one 'Db.Budget.loadBudgetHistory' snapshot it already
-- needs for the rollover fold, instead of a second,
-- 'Db.Transaction.listTransactionsInMonth' database read for the same
-- month.
txsInYearMonth :: YearMonth -> [Transaction] -> [Transaction]
txsInYearMonth ym = filter ((== ym) . dayToYearMonth . (.date))

-- | Renders the global @+Transaction@ dialog's quick-add panel on its
-- own (Track UX Step UX-2) — unlike 'renderFragment', this never falls
-- back to a full page: the dialog that hosts it can only ever be
-- opened via JS\/HTMX in the first place (@static\/app.js@'s
-- @showModal()@), so there's no non-JS path to it that would need one.
-- Always carries a fresh out-of-band @#accounts-strip@ update
-- alongside it, same reasoning as 'renderFragment'.
renderQuickAddPanel :: Maybe Text -> Maybe Text -> ConnM (Html ())
renderQuickAddPanel err successMsg = renderQuickAddPanelWithCta err successMsg mempty

-- | Like 'renderQuickAddPanel', with an extra slot for 'paydayCtaFor''s
-- CTA banner, rendered inside @#quick-add-panel@ itself — see
-- 'renderFragmentWithCta'.
renderQuickAddPanelWithCta :: Maybe Text -> Maybe Text -> Html () -> ConnM (Html ())
renderQuickAddPanelWithCta err successMsg cta = do
  csrf <- askCsrfToken
  today <- localToday
  (accounts, txs) <- db Db.loadAccountsSnapshot
  categories <- db Db.listCategories
  let stripItems = buildAccountsStrip accounts txs
  pure (quickAddPanel csrf err successMsg cta today accounts categories <> accountsStripAside True csrf stripItems)

-- | @GET \/transactions\/quick-add@ (Track UX Step UX-2): the global
-- @+Transaction@ dialog's body, fetched via @htmx.ajax@ into
-- @#global-tx-body@ when @static\/app.js@'s @#global-add-tx-btn@ is
-- clicked — never wrapped in 'Api.Html.page' (the dialog it fills is
-- already part of every page's own chrome), so this never carries a
-- second @\<nav\>@.
quickAddHandler :: AppM (Html ())
quickAddHandler = withConnEnv $ do
  csrf <- askCsrfToken
  today <- localToday
  accounts <- db Db.listAccounts
  categories <- db Db.listCategories
  pure (quickAddPanel csrf Nothing Nothing mempty today accounts categories)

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

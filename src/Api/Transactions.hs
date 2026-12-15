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
-- account is "from"/"to"). A mutating action re-renders whichever
-- search\/filter\/pagination context ('Domain.Transaction.Filter.TransactionFilter',
-- Track G Step G-1) the triggering page was actually viewing (see
-- 'viewedContextFromCurrentUrl'), not always today's unfiltered month.
--
-- An edit form always keeps showing a transaction's *existing*
-- account/category even if it's since been archived
-- ('Api.View.Transactions.Forms.accountChoices'\/'categoryChoices'),
-- but may never *move* it onto a *different*, newly chosen archived
-- one (AUDIT-03.3) — enforced entirely at the Db layer now
-- ('Db.Transaction.Write.requireActiveAccountUnless'\/
-- 'requireActiveCategoryUnless', AUDIT-39), which compares the posted
-- id(s) against the transaction's pre-edit id(s) inside the same
-- transaction as the write itself, rather than this module pre-fetching
-- an unlocked account\/category list just to run that same comparison
-- here first.
module Api.Transactions
  ( TransactionsApi
  , transactionsServer
  ) where

import Control.Monad (join, void)
import Control.Monad.IO.Class (MonadIO)
import Data.Aeson (object, toJSON, (.=))
import qualified Data.ByteString as BS
import Data.List.NonEmpty (NonEmpty ((:|)), toList)
import Domain.Id (IdMap, fromListId, lookupId)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import Data.Time (Day)
import GHC.Generics (Generic)
import Lucid (Html)
import Network.HTTP.Types.URI (Query, parseQuery)
import Servant
import Servant.HTML.Lucid (HTML)

import Data.Bifunctor (first)

import Api.Error (appErrorText)
import Api.Form (ensure, hoistEither, hoistMaybe, parsePositiveAccountId, parsePositiveCategoryId)
import Api.Middleware (CsrfToken)
import Api.Monad (ActionM, AppError (..), AppM, ConnM, askAssetManifest, askCsrfToken, db, dbE, emitWebhookEvent, localToday, resolveViewedMonth, runConnMutation, withConnEnv)
import Api.Response
  ( FlashBanner (FlashError, FlashSuccess)
  , PageOutcome
  , PageResponse (..)
  , RenderHtmlPage (..)
  , RenderMode (FullPage, HxFragment, HxQuickAdd)
  , flashErrorText
  , flashOkText
  , respondOutcome
  )
import Api.V1.Dto (TransactionsPageDto (..), toTransactionDto)
import Domain.Money (parseNonZeroSignedEuros, parsePositiveEuros, parseSignedEuros)
import qualified Db.Account as Db
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Api.Nudge (overspendingBannerFor, overspentAmong)
import Api.Transactions.Form (NewInflowForm (..), NewSpendingForm (..), NewTransferForm (..))
import Api.View.Nudge (paydayCtaIfPositive)
import Api.View.Transactions (TransactionsPageView (..), quickAddPanel, transactionsContent, triageBar)
import Domain.Account (Account, buildAccountsStrip)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available, budgetFor)
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (..))
import Domain.Parse (parseIsoDashedDate, parseStrictInt)
import Domain.Transaction
  ( Transaction
  , TransactionLine (..)
  )
import Domain.Transaction.Filter
  ( FilteredPage (..)
  , StatusFilter (AnyStatus)
  , TransactionFilter (..)
  , defaultTransactionFilter
  , hasCrossMonthFacet
  , matchesFilter
  , paginateMatches
  , statusFilterFromText
  )
import Domain.Validation (validatePayee)
import Domain.Webhook (WebhookEvent (CategoryOverspentEvent, InflowReceivedEvent))
import Domain.Types
  ( AccountId
  , CategoryId
  , Cents
  , TransactionId
  , TransactionStatus (Uncleared)
  , YearMonth
  , dayToYearMonth
  , negateCents
  , parseYearMonth
  , zeroCents
  )
-- | @NamedRoutes@ (MOD-3b): every branch below used to repeat
-- @"transactions" :>@ for itself; here it's written once, at
-- 'TransactionsApi' itself. 'NewInflowForm'\/'NewSpendingForm'\/
-- 'NewTransferForm' themselves (extracted into 'Api.Transactions.Form',
-- alongside their own 'Web.FormUrlEncoded.FromForm' instances) now
-- share plain field names via 'DuplicateRecordFields' — see that
-- module's own Haddock for why that's safe despite three forms landing
-- on one page.
data TransactionsRoutes mode = TransactionsRoutes
  { list
      :: mode
        :- QueryParam "month" Text
          :> QueryParam "account" Text
          :> QueryParam "category" Text
          :> QueryParam "status" Text
          :> QueryParam "q" Text
          :> QueryParam "from" Text
          :> QueryParam "to" Text
          :> QueryParam "min" Text
          :> QueryParam "max" Text
          :> QueryParam "page" Text
          :> Get '[HTML, JSON] (PageResponse TransactionsPagePayload)
  , quickAdd :: mode :- "quick-add" :> Get '[HTML] (Html ())
  , createInflow
      :: mode
        :- Header "HX-Request" Text
          :> Header "HX-Current-URL" Text
          :> "inflow"
          :> ReqBody '[FormUrlEncoded] NewInflowForm
          :> UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse TransactionsPagePayload), WithStatus 422 (PageResponse TransactionsPagePayload)]
  , createSpending
      :: mode
        :- Header "HX-Request" Text
          :> Header "HX-Current-URL" Text
          :> "spending"
          :> ReqBody '[FormUrlEncoded] NewSpendingForm
          :> UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse TransactionsPagePayload), WithStatus 422 (PageResponse TransactionsPagePayload)]
  , createTransfer
      :: mode
        :- Header "HX-Request" Text
          :> Header "HX-Current-URL" Text
          :> "transfer"
          :> ReqBody '[FormUrlEncoded] NewTransferForm
          :> UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse TransactionsPagePayload), WithStatus 422 (PageResponse TransactionsPagePayload)]
  , toggleCleared
      :: mode
        :- Header "HX-Request" Text
          :> Header "HX-Current-URL" Text
          :> Capture "id" TransactionId
          :> "clear"
          :> UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse TransactionsPagePayload), WithStatus 422 (PageResponse TransactionsPagePayload)]
  , deleteTransaction
      :: mode
        :- Header "HX-Request" Text
          :> Header "HX-Current-URL" Text
          :> Capture "id" TransactionId
          :> "delete"
          :> UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse TransactionsPagePayload), WithStatus 422 (PageResponse TransactionsPagePayload)]
  , editInflow
      :: mode
        :- Header "HX-Request" Text
          :> Header "HX-Current-URL" Text
          :> Capture "id" TransactionId
          :> "edit-inflow"
          :> ReqBody '[FormUrlEncoded] NewInflowForm
          :> UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse TransactionsPagePayload), WithStatus 422 (PageResponse TransactionsPagePayload)]
  , editSpending
      :: mode
        :- Header "HX-Request" Text
          :> Header "HX-Current-URL" Text
          :> Capture "id" TransactionId
          :> "edit-spending"
          :> ReqBody '[FormUrlEncoded] NewSpendingForm
          :> UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse TransactionsPagePayload), WithStatus 422 (PageResponse TransactionsPagePayload)]
  , editTransfer
      :: mode
        :- Header "HX-Request" Text
          :> Header "HX-Current-URL" Text
          :> Capture "id" TransactionId
          :> "edit-transfer"
          :> ReqBody '[FormUrlEncoded] NewTransferForm
          :> UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse TransactionsPagePayload), WithStatus 422 (PageResponse TransactionsPagePayload)]
  }
  deriving stock (Generic)

type TransactionsApi = "transactions" :> NamedRoutes TransactionsRoutes

-- | @GET \/transactions@'s own content-negotiated payload (Track 9 Step
-- API-1) — a sum type rather than one record, because the one quick-add
-- dialog path ('Api.Transactions.renderQuickAddPanelWithCta') renders
-- completely different Lucid content ('Api.View.Transactions.quickAddPanel',
-- never 'Api.View.Transactions.transactionsContent') off a different,
-- smaller data load (no filter\/pagination context at all) than every
-- other route on this page — seeing which constructor a given
-- 'PageResponse'\'s own payload carries, not only its 'Api.Response.RenderMode',
-- is what 'RenderHtmlPage'\'s instance below branches on.
data TransactionsPagePayload
  = RegisterView RegisterPayload
  | QuickAddView QuickAddPayload

-- | The ordinary register — every route except the quick-add dialog
-- path.
data RegisterPayload = RegisterPayload
  { cta :: Html ()
  , today :: Day
  , ym :: YearMonth
  , filters :: TransactionFilter
  , accounts :: [Account]
  , categories :: [Category]
  , allTxsInMonth :: [Transaction]
  , resultPage :: FilteredPage Transaction
  }

-- | The global @+Transaction@ quick-add dialog's own panel.
data QuickAddPayload = QuickAddPayload
  { cta :: Html ()
  , today :: Day
  , accounts :: [Account]
  , categories :: [Category]
  }

instance RenderHtmlPage TransactionsPagePayload where
  pageTitle _ = "Transactions"

  renderMainHtml _ csrf flash (RegisterView dto) =
    transactionsContent
      TransactionsPageView
        { csrf
        , err = flashErrorText flash
        , cta = dto.cta
        , today = dto.today
        , ym = dto.ym
        , filters = dto.filters
        , accounts = dto.accounts
        , categories = dto.categories
        , allTxsInMonth = dto.allTxsInMonth
        , resultPage = dto.resultPage
        }
  renderMainHtml _ csrf flash (QuickAddView dto) =
    quickAddPanel csrf (flashErrorText flash) (flashOkText flash) dto.cta dto.today dto.accounts dto.categories

  -- | A JSON caller never sets the quick-add dialog's own
  -- @quickAddSource@ form field (that's an HTML-form-only concept), so
  -- 'QuickAddView' is never actually reachable with @Accept:
  -- application/json@ in practice — this exists purely so the type
  -- checker accepts one shared 'TransactionsPagePayload' across every
  -- route on this page.
  pageJson (RegisterView dto) =
    toJSON
      TransactionsPageDto
        { items = map toTransactionDto dto.resultPage.items
        , totalMatches = fromIntegral dto.resultPage.totalMatches
        , page = fromIntegral dto.resultPage.currentPage
        , totalPages = fromIntegral dto.resultPage.totalPages
        }
  pageJson (QuickAddView _) = object ["ok" .= True]

-- | See 'Api.Budget.budgetServer''s own Haddock: a plain record value,
-- no 'Servant.API.Generic.toServant' needed.
transactionsServer :: ServerT TransactionsApi AppM
transactionsServer =
  TransactionsRoutes
    { list = listTransactionsHandler
    , quickAdd = quickAddHandler
    , createInflow = createInflowHandler
    , createSpending = createSpendingHandler
    , createTransfer = createTransferHandler
    , toggleCleared = toggleClearedHandler
    , deleteTransaction = deleteTransactionHandler
    , editInflow = editInflowHandler
    , editSpending = editSpendingHandler
    , editTransfer = editTransferHandler
    }

-- | One pool checkout per request (Track B §1.4): 'renderFragment'
-- folds its several reads into one 'withReadSnapshot'. Every facet
-- (Track G Step G-1) is assembled by the one shared
-- 'buildTransactionFilter', so a real GET here and a mutation's own
-- 'viewedContextFromCurrentUrl' read every query param exactly the
-- same way.
listTransactionsHandler
  :: Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> AppM (PageResponse TransactionsPagePayload)
listTransactionsHandler monthParam accountParam categoryParam statusParam qParam fromParam toParam minParam maxParam pageParam = do
  ym <- resolveViewedMonth monthParam
  let filters =
        buildTransactionFilter
          ym
          monthParam
          (accountParam >>= parseAccountFilterText)
          (categoryParam >>= parsePositiveCategoryId)
          (maybe AnyStatus statusFilterFromText statusParam)
          qParam
          fromParam
          toParam
          minParam
          maxParam
          pageParam
  withConnEnv (renderFragment Nothing ym filters Nothing)

-- | @""@ (no @?account=@, or the "clear filter" link) means "no
-- filter" — a bad id is treated the same way, since this only ever
-- narrows what's already shown.
parseAccountFilterText :: Text -> Maybe AccountId
parseAccountFilterText t
  | Text.null (Text.strip t) = Nothing
  | otherwise = parsePositiveAccountId t

-- | @?q=@: blank\/whitespace-only is the same as absent (Track G Step
-- G-1) — see 'Domain.Transaction.Filter.matchesFilter''s own blank
-- handling; this just keeps a pointless blank facet from counting as
-- "active" in 'Domain.Transaction.Filter.hasCrossMonthFacet'.
parseQueryFilterText :: Text -> Maybe Text
parseQueryFilterText t
  | Text.null (Text.strip t) = Nothing
  | otherwise = Just t

-- | @?min=@\/@?max=@: parses via 'Api.Money.parseSignedEuros', then
-- rejects a negative bound (Track G Step G-1) — a magnitude filter is
-- always compared against an ABS value (see
-- 'Domain.Transaction.Filter.matchesFilter'), so @"-50.00"@ typed into
-- either box would otherwise silently narrow nothing instead of being
-- ignored outright. Blank\/garbage input is already 'Nothing' from
-- 'parseSignedEuros' itself — the same leniency 'parseAccountFilterText'
-- has.
parseAmountFilterText :: Text -> Maybe Cents
parseAmountFilterText t = do
  amt <- parseSignedEuros t
  if amt >= zeroCents then Just amt else Nothing

-- | @?page=@: a plain decimal integer, optionally signed — total, no
-- 'Prelude.read' (CLAUDE.md), the same sign-then-unsigned-digits shape
-- 'Domain.Money.parseSignedEuros' uses. A negative or absurdly large
-- value is never rejected here: 'Domain.Transaction.Filter.paginateMatches'
-- clamps it into range regardless, so this only needs to parse without
-- crashing, not to validate.
parseFilterInt :: Text -> Maybe Int
parseFilterInt raw0 = do
  let raw = Text.strip raw0
  (negative, unsigned) <- case Text.uncons raw of
    Just ('-', rest) -> Just (True, rest)
    Just _ -> Just (False, raw)
    Nothing -> Nothing
  n <- parseStrictInt 0 1000000000 unsigned
  pure (if negative then negate n else n)

-- | Assembles this request's full 'TransactionFilter' from its raw
-- query-string facets (Track G Step G-1) — shared by
-- 'listTransactionsHandler' (a real 'Servant.QueryParam' GET) and
-- 'viewedContextFromCurrentUrl' (parsed back out of @HX-Current-URL@),
-- so a mutation's re-render reads every facet exactly the same way a
-- fresh page load would. @monthParam@ is the *raw*, not-yet-defaulted
-- @?month=@ text purely so 'resolveMonthScope' can tell "explicitly
-- scoped to one month" apart from "no @?month=@ at all" — the already
-- resolved @ym@ alone can't distinguish the two.
buildTransactionFilter
  :: YearMonth
  -> Maybe Text
  -> Maybe AccountId
  -> Maybe CategoryId
  -> StatusFilter
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> TransactionFilter
buildTransactionFilter ym monthParam account category status qParam fromParam toParam minParam maxParam pageParam =
  flt {monthScope = resolveMonthScope monthParam ym flt}
  where
    flt =
      (defaultTransactionFilter ym)
        { accountId = account
        , categoryId = category
        , status = status
        , queryText = qParam >>= parseQueryFilterText
        , dateFrom = fromParam >>= parseIsoDashedDate
        , dateTo = toParam >>= parseIsoDashedDate
        , minCents = minParam >>= parseAmountFilterText
        , maxCents = maxParam >>= parseAmountFilterText
        , page = fromMaybe 1 (pageParam >>= parseFilterInt)
        }

-- | The month-scope-vs-global-search rule
-- (@docs\/phases\/track-g-daily-driver-polish-spec.md@ §2.1): an
-- explicit, valid @?month=@ always scopes to that month; absent that,
-- any cross-month facet ('Domain.Transaction.Filter.hasCrossMonthFacet')
-- switches the search to every month instead of defaulting to the
-- viewed one.
resolveMonthScope :: Maybe Text -> YearMonth -> TransactionFilter -> Maybe YearMonth
resolveMonthScope monthParam ym flt
  | isJust (monthParam >>= parseYearMonth) = Just ym
  | hasCrossMonthFacet flt = Nothing
  | otherwise = Just ym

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
-- 'Domain.Transaction.Filter.TransactionFilter' the triggering page was
-- actually showing (see 'viewedContextFromCurrentUrl'), so re-rendering
-- after the mutation lands back on that same view instead of always
-- snapping to today's unfiltered month.
renderOutcome :: Maybe Text -> (YearMonth, TransactionFilter) -> Maybe Text -> Either AppError () -> ConnM (PageOutcome TransactionsPagePayload)
renderOutcome hx viewedCtx qas (Left err) = respondOutcome . Left =<< withError hx viewedCtx qas (appErrorText err)
renderOutcome hx viewedCtx qas (Right ()) = respondOutcome . Right =<< renderDefault hx viewedCtx qas

-- | Like 'renderOutcome', but overriding 'Domain.Error.CannotModifyReconciledTransaction'\'s
-- wording with @verb@ (AUDIT-40, preserving the exact per-call-site
-- phrasing 'dbE''s own removed @(DomainError -> Text)@ callback used to
-- carry) — see 'reconciledErrorText'. Shared by every edit\/delete
-- handler below, each of which always passes @qas = Nothing@ (none of
-- them are reachable from the quick-add dialog).
renderReconciledOutcome :: Text -> Maybe Text -> (YearMonth, TransactionFilter) -> Either AppError () -> ConnM (PageOutcome TransactionsPagePayload)
renderReconciledOutcome verb hx viewedCtx (Left err) = respondOutcome . Left =<< withError hx viewedCtx Nothing (reconciledErrorText verb err)
renderReconciledOutcome _ hx viewedCtx (Right ()) = respondOutcome . Right =<< renderDefault hx viewedCtx Nothing

-- | Resolves the full search\/filter\/pagination context
-- ('Domain.Transaction.Filter.TransactionFilter', Track G Step G-1) a
-- mutating request's own triggering page was actually viewing, from
-- HTMX's own @HX-Current-URL@ request header (sent with every HTMX
-- request, carrying the full URL of the page HTMX is currently
-- rendering) — so clearing\/deleting\/editing\/adding a transaction
-- while browsing @?q=albert&status=uncleared@, or any other combination
-- of facets, re-renders that exact view afterward, instead of always
-- snapping back to today's unfiltered month the way a plain, non-HTMX
-- fallback POST still reasonably does (no @HX-Current-URL@ at all,
-- since there's no HTMX request to carry one). Malformed, absent, or
-- query-less URLs all fall back the same way 'resolveViewedMonth'\/
-- 'parseAccountFilterText' already do on their own.
viewedContextFromCurrentUrl :: MonadIO m => Maybe Text -> m (YearMonth, TransactionFilter)
viewedContextFromCurrentUrl currentUrl = do
  today <- localToday
  let queryItems = maybe [] (parseQuery . TextEncoding.encodeUtf8 . queryTextOf) currentUrl
      monthParam = lookupQueryText "month" queryItems
      ym = fromMaybe (dayToYearMonth today) (monthParam >>= parseYearMonth)
      filters =
        buildTransactionFilter
          ym
          monthParam
          (lookupQueryText "account" queryItems >>= parseAccountFilterText)
          (lookupQueryText "category" queryItems >>= parsePositiveCategoryId)
          (maybe AnyStatus statusFilterFromText (lookupQueryText "status" queryItems))
          (lookupQueryText "q" queryItems)
          (lookupQueryText "from" queryItems)
          (lookupQueryText "to" queryItems)
          (lookupQueryText "min" queryItems)
          (lookupQueryText "max" queryItems)
          (lookupQueryText "page" queryItems)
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
-- (edit vs. delete); every other 'AppError', including an 'ErrForm' or
-- any other 'Domain.Error.DomainError' constructor, takes
-- 'appErrorText' as-is (AUDIT-40).
reconciledErrorText :: Text -> AppError -> Text
reconciledErrorText verb (ErrDomain CannotModifyReconciledTransaction) = "Cannot " <> verb <> " a reconciled transaction."
reconciledErrorText _ err = appErrorText err

-- | Parses and validates an inflow form's fields — account existence
-- and the archived-account rule (both brand new and "moves onto a
-- different, newly chosen archived one", AUDIT-03.3) are now entirely
-- 'Db.insertInflow'\/'Db.updateInflow''s own job, inside the same
-- transaction as the write (AUDIT-39): this module no longer
-- pre-fetches an unlocked account list just to run that same check
-- here first.
validateInflowForm :: NewInflowForm -> ActionM (AccountId, Day, Text, Cents)
validateInflowForm form = do
  aid <- hoistMaybe (ErrForm "Unknown account.") (parsePositiveAccountId form.accountId)
  day <- hoistMaybe (ErrForm "Invalid date.") (parseIsoDashedDate form.date)
  amt <- hoistMaybe (ErrForm "Invalid amount.") (parseNonZeroSignedEuros form.amount)
  payee <- either (const (throwError (ErrForm "Invalid payee."))) pure (validatePayee form.payee)
  pure (aid, day, payee, amt)

-- | Unlike every other mutation here, a successful inflow doesn't just
-- re-render @viewedCtx@'s own view — it also surfaces the Payday
-- Allocation CTA (Track UX Step UX-3, 'Api.View.Common.paydayCtaIfPositive')
-- when this inflow's own month now has a positive Ready to Assign, so
-- 'renderInflowOutcome' carries the inflow's 'Day' through on success
-- instead of discarding it like 'renderOutcome' does.
createInflowHandler :: Maybe Text -> Maybe Text -> NewInflowForm -> AppM (PageOutcome TransactionsPagePayload)
createInflowHandler hx currentUrl form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderInflowOutcome hx viewedCtx form.quickAddSource) $ do
    (aid, day, payee, amt) <- validateInflowForm form
    _ <- dbE (\conn -> Db.insertInflow conn aid day payee defaultStatus amt Nothing)
    -- Track 9 Step API-3 (§4): strictly after the insert commits — an
    -- outbound delivery is never allowed to fail or roll back this
    -- response (see 'Infra.Webhook''s module header).
    let ym = dayToYearMonth day
    history <- db (`Db.loadBudgetHistorySnapshot` ym)
    emitWebhookEvent (InflowReceivedEvent day aid amt (budgetFor ym history.budgets).readyToAssign)
    pure day

editInflowHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewInflowForm -> AppM (PageOutcome TransactionsPagePayload)
editInflowHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderReconciledOutcome "edit" hx viewedCtx) $ do
    (aid, day, payee, amt) <- validateInflowForm form
    void (dbE (\conn -> Db.updateInflow conn txId' aid day payee amt))

-- | Parses and validates a spending (split) form's fields — account\/
-- category existence and the archived rules are now entirely
-- 'Db.insertSpending'\/'Db.updateSpending''s own job (AUDIT-39), same
-- reasoning as 'validateInflowForm'.
validateSpendingForm :: NewSpendingForm -> ActionM (AccountId, Day, Text, NonEmpty TransactionLine)
validateSpendingForm form = do
  aid <- hoistMaybe (ErrForm "Unknown account.") (parsePositiveAccountId form.accountId)
  day <- hoistMaybe (ErrForm "Invalid date.") (parseIsoDashedDate form.date)
  -- AUDIT-03.4: a crafted POST submitting unequal numbers of
  -- lineCategoryId/lineAmount fields would otherwise have 'zip'
  -- silently drop whichever trailing fields don't pair up.
  ensure (ErrForm "Mismatched category/amount fields.") (length form.lineCategoryIds == length form.lineAmounts)
  ensure (ErrForm "Too many split lines (maximum 50).") (length form.lineCategoryIds <= 50)
  parsedLines <- hoistEither (first ErrForm (parseSplitLines (zip form.lineCategoryIds form.lineAmounts)))
  lines' <- case parsedLines of
    [] -> throwError (ErrForm "A split needs at least one line.")
    (line1 : restLines) -> pure (line1 :| restLines)
  payee <- either (const (throwError (ErrForm "Invalid payee."))) pure (validatePayee form.payee)
  pure (aid, day, payee, lines')

createSpendingHandler :: Maybe Text -> Maybe Text -> NewSpendingForm -> AppM (PageOutcome TransactionsPagePayload)
createSpendingHandler hx currentUrl form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderSpendingOutcome hx viewedCtx form.quickAddSource) $ do
    (aid, day, payee, lines') <- validateSpendingForm form
    _ <- dbE (\conn -> Db.insertSpending conn aid day payee defaultStatus lines' Nothing)
    let ym = dayToYearMonth day
        touchedCids = toList (fmap (.categoryId) lines')
    -- Track 9 Step API-3 (§4): strictly after the insert commits — see
    -- 'createInflowHandler''s own comment.
    history <- db (`Db.loadBudgetHistorySnapshot` ym)
    let budget = budgetFor ym history.budgets
    mapM_
      ( \(cat, shortfall) ->
          emitWebhookEvent (CategoryOverspentEvent ym cat.id cat.name (negateCents shortfall) budget.readyToAssign)
      )
      (overspentAmong touchedCids history.categories budget)
    pure (day, fmap (.categoryId) lines')

editSpendingHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewSpendingForm -> AppM (PageOutcome TransactionsPagePayload)
editSpendingHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderReconciledSpendingOutcome hx viewedCtx) $ do
    (aid, day, payee, lines') <- validateSpendingForm form
    _ <- dbE (\conn -> Db.updateSpending conn txId' aid day payee lines')
    pure (day, fmap (.categoryId) lines')

-- | Parses and validates a transfer form's fields — same reasoning as
-- 'validateInflowForm', now for both of a transfer's accounts.
validateTransferForm :: NewTransferForm -> ActionM (AccountId, AccountId, Day, Cents)
validateTransferForm form = do
  fromAid <- hoistMaybe (ErrForm "Unknown account.") (parsePositiveAccountId form.fromAccountId)
  toAid <- hoistMaybe (ErrForm "Unknown account.") (parsePositiveAccountId form.toAccountId)
  day <- hoistMaybe (ErrForm "Invalid date.") (parseIsoDashedDate form.date)
  amt <- hoistMaybe (ErrForm "Invalid amount.") (parsePositiveEuros form.amount)
  pure (fromAid, toAid, day, amt)

createTransferHandler :: Maybe Text -> Maybe Text -> NewTransferForm -> AppM (PageOutcome TransactionsPagePayload)
createTransferHandler hx currentUrl form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderOutcome hx viewedCtx form.quickAddSource) $ do
    (fromAid, toAid, day, amt) <- validateTransferForm form
    void (dbE (\conn -> Db.insertTransfer conn (fromAid, toAid) day defaultStatus amt))

editTransferHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewTransferForm -> AppM (PageOutcome TransactionsPagePayload)
editTransferHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderReconciledOutcome "edit" hx viewedCtx) $ do
    (fromAid, toAid, day, amt) <- validateTransferForm form
    void (dbE (\conn -> Db.updateTransfer conn txId' (fromAid, toAid) day amt))

-- | Toggles Uncleared <-> Cleared (the first step of reconciling; the
-- account-wide second step lives on Api.Accounts). A no-op on an
-- unknown id or an already-Reconciled transaction.
toggleClearedHandler :: Maybe Text -> Maybe Text -> TransactionId -> AppM (PageOutcome TransactionsPagePayload)
toggleClearedHandler hx currentUrl txId' = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderOutcome hx viewedCtx Nothing) $ db (`Db.setTransactionCleared` txId')

-- | Deletes a transaction (both legs, for a transfer). Blocked
-- server-side on an already-'Reconciled' transaction; the page itself
-- never renders a Delete button for one, so this is defense in depth.
deleteTransactionHandler :: Maybe Text -> Maybe Text -> TransactionId -> AppM (PageOutcome TransactionsPagePayload)
deleteTransactionHandler hx currentUrl txId' = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderReconciledOutcome "delete" hx viewedCtx) $
    void (dbE (`Db.deleteTransaction` txId'))

defaultStatus :: TransactionStatus
defaultStatus = Uncleared

-- | Every mutating handler's error path — a quick-add-dialog
-- submission (@qas = Just "quick-add"@) re-renders just
-- @#quick-add-panel@; everything else re-renders @viewedCtx@'s own
-- search\/filter context (see 'renderOutcome'), via 'renderFragment'.
withError :: Maybe Text -> (YearMonth, TransactionFilter) -> Maybe Text -> Text -> ConnM (PageResponse TransactionsPagePayload)
withError _ _ (Just "quick-add") msg = renderQuickAddPanel (Just msg) Nothing
withError hx (ym, filters) _ msg = renderFragment hx ym filters (Just (FlashError msg))

-- | Every mutating handler's success path — see 'withError'.
renderDefault :: Maybe Text -> (YearMonth, TransactionFilter) -> Maybe Text -> ConnM (PageResponse TransactionsPagePayload)
renderDefault _ _ (Just "quick-add") = renderQuickAddPanel Nothing (Just "Transaction added.")
renderDefault hx (ym, filters) _ = renderFragment hx ym filters Nothing

-- | 'createInflowHandler''s own single entry point (Track UX Step
-- UX-3) — like 'renderOutcome', but the success case carries the
-- newly-created inflow's 'Day' through, so the re-render can compute
-- and show the Payday Allocation CTA for *that* inflow's own month
-- (which may differ from "today", if the inflow was back- or
-- forward-dated) rather than just discarding it. The toolbar path
-- (@qas@ not @"quick-add"@) still re-renders @viewedCtx@'s own
-- search\/filter context (see 'renderOutcome'\/'viewedContextFromCurrentUrl'),
-- with the CTA folded in alongside it; the quick-add panel path has no
-- filter context of its own to preserve.
renderInflowOutcome :: Maybe Text -> (YearMonth, TransactionFilter) -> Maybe Text -> Either AppError Day -> ConnM (PageOutcome TransactionsPagePayload)
renderInflowOutcome hx viewedCtx qas (Left err) = respondOutcome . Left =<< withError hx viewedCtx qas (appErrorText err)
renderInflowOutcome hx (ym, filters) qas (Right day) =
  respondOutcome . Right =<< case qas of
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
  history <- db (`Db.loadBudgetHistorySnapshot` dayToYearMonth day)
  pure (paydayCtaIfPositive (dayToYearMonth day) history.budgets)

-- | 'createSpendingHandler'\/'editSpendingHandler''s own entry point
-- (Track UX Step UX-4's Contextual Overspending Nudge) — like
-- 'renderInflowOutcome', but carries the write's own 'Day' plus every
-- 'CategoryId' it touched through to the re-render, so
-- 'overspendingNudgeFor' can check *those* categories specifically
-- (not every category in the budget) for a now-negative balance.
renderSpendingOutcome
  :: Maybe Text -> (YearMonth, TransactionFilter) -> Maybe Text -> Either AppError (Day, NonEmpty CategoryId) -> ConnM (PageOutcome TransactionsPagePayload)
renderSpendingOutcome hx viewedCtx qas (Left err) = respondOutcome . Left =<< withError hx viewedCtx qas (appErrorText err)
renderSpendingOutcome hx (ym, filters) qas (Right (day, touchedCids)) =
  respondOutcome . Right =<< case qas of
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

-- | Like 'renderSpendingOutcome', but for 'editSpendingHandler' alone
-- (AUDIT-40): overrides 'Domain.Error.CannotModifyReconciledTransaction'\'s
-- wording with @"edit"@ (see 'renderReconciledOutcome') — @editSpendingHandler@
-- never passes a quick-add @qas@, so unlike 'renderSpendingOutcome' there
-- is nothing here to dispatch on.
renderReconciledSpendingOutcome
  :: Maybe Text -> (YearMonth, TransactionFilter) -> Either AppError (Day, NonEmpty CategoryId) -> ConnM (PageOutcome TransactionsPagePayload)
renderReconciledSpendingOutcome hx viewedCtx (Left err) =
  respondOutcome . Left =<< withError hx viewedCtx Nothing (reconciledErrorText "edit" err)
renderReconciledSpendingOutcome hx (ym, filters) (Right (day, touchedCids)) =
  respondOutcome . Right =<< renderFragmentWithCta hx ym filters Nothing (SpendingNudgeFor day touchedCids)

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
  history <- db (`Db.loadBudgetHistorySnapshot` ym)
  pure (overspendingBannerFor csrf "/transactions" (toList touchedCids) history.categories history.budgets ym)
  where
    ym = dayToYearMonth day

-- | Renders the register, for both a freshly-viewed GET and a
-- mutation's own search\/filter-context re-render, always on the one
-- checked-out 'Db.Handle.DbConn' — a plain request gets a full page
-- back, an HTMX request gets just the @#transactions-content@ fragment
-- plus an out-of-band @#accounts-strip@ update (see
-- 'Api.View.Common.pageOrFragmentWithStrip'). One read snapshot per
-- request (Track B §1.4/DECOUPLE-01, MOD-3): 'renderFragmentWithCta'
-- folds what used to be three separate reads
-- ('Db.Transaction.loadTransactionsPage', 'loadAccountsStripSnapshot',
-- 'Db.Budget.loadBudgetHistory') into that one single
-- 'Db.Budget.loadBudgetHistory' call — it already carries every
-- account, category, and the *whole* transaction history (needed for
-- the rollover fold anyway), from which 'Domain.Transaction.Filter.matchesFilter'
-- (Track G Step G-1) derives the rendered page purely, in memory,
-- rather than re-querying the database for either a narrower month or
-- a global search.
renderFragment :: Maybe Text -> YearMonth -> TransactionFilter -> Maybe FlashBanner -> ConnM (PageResponse TransactionsPagePayload)
renderFragment hx ym filters flash = renderFragmentWithCta hx ym filters flash NoOutcomeCta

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
--
-- Track G Step G-1: @transactionsInMonth@ (used for the triage bar's
-- own uncleared\/overspent counts, which always reflect the *viewed*
-- month regardless of any active search) is kept separate from the
-- register's actually-rendered rows, which instead run
-- 'Domain.Transaction.Filter.matchesFilter' \/ 'paginateMatches' over
-- the *whole* @allTxs@ snapshot — @filters.monthScope@ itself decides
-- whether that narrows to one month or searches every month. The
-- sibling-lookup context 'Api.View.Transactions.isLockedTransaction'
-- needs (AUDIT-02.4) tracks that same scope: @transactionsInMonth@ when
-- scoped to one month, the *whole* @allTxs@ when searching globally —
-- see 'Api.View.Transactions.TransactionsPageView''s own Haddock.
renderFragmentWithCta :: Maybe Text -> YearMonth -> TransactionFilter -> Maybe FlashBanner -> OutcomeCta -> ConnM (PageResponse TransactionsPagePayload)
renderFragmentWithCta hx ym filters flash outcomeCta = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  today <- localToday
  history <- db (`Db.loadBudgetHistorySnapshot` ym)
  let settings = history.settings
      accounts = history.accounts
      categories = history.categories
      budgets = history.budgets
      allTxs = history.transactions
      categoryIdx = fromListId [(c.id, c) | c <- categories] :: IdMap CategoryId Category
      stripItems = buildAccountsStrip accounts allTxs
      transactionsInMonth = txsInYearMonth ym allTxs
      viewedBudget = budgetFor ym budgets
      matchedTxs = filter (matchesFilter filters) allTxs
      resultPage = paginateMatches filters.page filters.pageSize matchedTxs
      siblingCtx = maybe allTxs (const transactionsInMonth) filters.monthScope
      unclearedCount = length (filter ((== Uncleared) . (.status)) transactionsInMonth)
      overspentCount =
        length
          [ cm
          | cm <- viewedBudget.categoryMonths
          , available cm < zeroCents
          , maybe False (not . isArchivedCategory) (lookupId cm.categoryId categoryIdx)
          ]
      triage = triageBar unclearedCount overspentCount viewedBudget.readyToAssign ym
      cta = outcomeCtaHtml csrf categories budgets outcomeCta
      mode
        | hx == Just "true" = HxFragment
        | otherwise = FullPage
  pure
    PageResponse
      { csrf
      , renderMode = mode
      , strip = stripItems
      , flash
      , settings
      , manifest
      , payload =
          RegisterView
            RegisterPayload
              { cta = triage <> cta
              , today
              , ym
              , filters
              , accounts
              , categories
              , allTxsInMonth = siblingCtx
              , resultPage
              }
      }

-- | Renders 'OutcomeCta' purely from the one @[MonthlyBudget]@
-- 'renderFragmentWithCta' already loaded — see its own Haddock.
outcomeCtaHtml :: CsrfToken -> [Category] -> [MonthlyBudget] -> OutcomeCta -> Html ()
outcomeCtaHtml _ _ _ NoOutcomeCta = mempty
outcomeCtaHtml _ _ budgets (PaydayCtaFor day) = paydayCtaIfPositive (dayToYearMonth day) budgets
outcomeCtaHtml csrf categories budgets (SpendingNudgeFor day touchedCids) =
  overspendingBannerFor csrf "/transactions" (toList touchedCids) categories budgets (dayToYearMonth day)

-- | Narrows an already-loaded transaction history down to one month
-- (MOD-3) — lets 'renderFragmentWithCta' derive the triage bar's own
-- month-scoped counts purely from the one 'Db.Budget.loadBudgetHistory'
-- snapshot it already needs for the rollover fold, instead of a second,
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
renderQuickAddPanel :: Maybe Text -> Maybe Text -> ConnM (PageResponse TransactionsPagePayload)
renderQuickAddPanel err successMsg = renderQuickAddPanelWithCta err successMsg mempty

-- | Like 'renderQuickAddPanel', with an extra slot for 'paydayCtaFor''s
-- CTA banner, rendered inside @#quick-add-panel@ itself — see
-- 'renderFragmentWithCta'.
renderQuickAddPanelWithCta :: Maybe Text -> Maybe Text -> Html () -> ConnM (PageResponse TransactionsPagePayload)
renderQuickAddPanelWithCta err successMsg cta = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  today <- localToday
  (settings, accounts, txs) <- db Db.loadAccountsSnapshot
  categories <- db Db.listCategories
  let stripItems = buildAccountsStrip accounts txs
      flash = case (err, successMsg) of
        (Just e, _) -> Just (FlashError e)
        (_, Just s) -> Just (FlashSuccess s)
        _ -> Nothing
  pure
    PageResponse
      { csrf
      , renderMode = HxQuickAdd
      , strip = stripItems
      , flash
      , settings
      , manifest
      , payload = QuickAddView QuickAddPayload {cta, today, accounts, categories}
      }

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

-- | Parses every (category, amount) pair the split editor submitted;
-- the amount is *signed* (a negative line is a refund/credit).
parseSplitLines :: [(Text, Text)] -> Either Text [TransactionLine]
parseSplitLines = traverse parseOneLine
  where
    parseOneLine (catText, amtText) = case parsePositiveCategoryId catText of
      Nothing -> Left "Unknown category."
      Just cid -> case parseNonZeroSignedEuros amtText of
        Nothing -> Left "Invalid amount."
        Just amt -> Right (TransactionLine cid (negateCents amt))

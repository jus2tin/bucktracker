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
-- ('Api.View.Transactions.Forms.accountChoices'\/'Api.View.Transactions.Forms.categoryChoices'),
-- but may never *move* it onto a *different*, newly chosen archived
-- one (AUDIT-03.3) — enforced entirely at the Db layer now
-- ('Db.Transaction.Write.requireActiveAccountUnless'\/
-- 'Db.Transaction.Write.requireActiveCategoryUnless', AUDIT-39), which compares the posted
-- id(s) against the transaction's pre-edit id(s) inside the same
-- transaction as the write itself, rather than this module pre-fetching
-- an unlocked account\/category list just to run that same comparison
-- here first.
module Api.Transactions
  ( TransactionsApi
  , transactionsServer
  ) where

import Control.Applicative ((<|>))
import Control.Monad (join, void)
import Control.Monad.IO.Class (MonadIO)
import Data.Aeson (object, toJSON, (.=))
import qualified Data.ByteString as BS
import Data.List.NonEmpty (NonEmpty ((:|)))
import Domain.Id (IdMap, fromListId, lookupId)
import Data.Maybe (fromMaybe)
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
import Api.Monad (ActionM, AppError (..), AppM, ConnM, askAssetManifest, askCsrfToken, db, ledger, localToday, resolveViewedMonth, runConnMutation, withConnEnv)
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
import Api.V1.Dto (toTransactionsPageDto)
import App.LedgerService (InflowOutcome (..), SpendingOutcome (..))
import qualified App.LedgerService as LedgerService
import Domain.Money (parseNonZeroSignedEuros, parsePositiveEuros, parseSignedEuros)
import Db.Budget (BudgetHistorySnapshot (..))
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Api.Transactions.Form (NewInflowForm (..), NewSpendingForm (..), NewTransferForm (..))
import Api.View.Common (RenderCtx (..), runView)
import Api.View.Nudge (PostWriteNudge (NoNudge), overspentNudgeFrom, paydayNudgeIfPositive)
import Api.View.Transactions (TransactionsPageView (..), TriageSummary (..), quickAddPanel, transactionsContent)
import Domain.Account (Account, buildAccountsStrip)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available, budgetFor)
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (..))
import Domain.Parse (parseIsoDashedDate, parseStrictInt)
import Domain.Transaction
  ( Transaction
  , TransactionLine (..)
  )
import Domain.Settings (NumberLocale, UserSettings (..))
import Domain.Transaction.Filter
  ( FilteredPage
  , StatusFilter (AnyStatus)
  , TransactionFilter (..)
  , defaultTransactionFilter
  , normalizeQueryText
  , resolveMonthScope
  , statusFilterFromText
  )
import Domain.Validation (validatePayee)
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
-- share plain field names via @DuplicateRecordFields@ — see that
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
-- dialog path ('Api.Transactions.quickAddPageFrom') renders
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
-- path. @triage@ (the always-on Step UX-4 triage bar) and @nudge@ (the
-- conditional Payday\/Overspending banner, AUDIT-46) used to be one
-- pre-rendered @cta :: Html ()@ blob; @nudge@'s own pure
-- 'Api.View.Nudge.PostWriteNudge' needs @budgets@ alongside it so
-- 'Api.View.Transactions.transactionsContent' can still render an
-- 'Api.View.Nudge.OverspentNudge'’s cover drawer against the *whole*
-- ledger's 'Api.View.Nudge.coverSources', not just the categories named
-- in the nudge itself.
data RegisterPayload = RegisterPayload
  { triage :: TriageSummary
  , nudge :: PostWriteNudge
  , today :: Day
  , ym :: YearMonth
  , filters :: TransactionFilter
  , accounts :: [Account]
  , categories :: [Category]
  , budgets :: [MonthlyBudget]
  , allTxsInMonth :: [Transaction]
  , resultPage :: FilteredPage Transaction
  , locale :: NumberLocale
  }

-- | The global @+Transaction@ quick-add dialog's own panel — see
-- 'RegisterPayload' for why @nudge@ needs @budgets@ alongside it.
data QuickAddPayload = QuickAddPayload
  { nudge :: PostWriteNudge
  , today :: Day
  , accounts :: [Account]
  , categories :: [Category]
  , budgets :: [MonthlyBudget]
  }

instance RenderHtmlPage TransactionsPagePayload where
  pageTitle _ = "Transactions"

  renderMainHtml _ flash (RegisterView dto) =
    transactionsContent
      TransactionsPageView
        { err = flashErrorText flash
        , triage = dto.triage
        , nudge = dto.nudge
        , today = dto.today
        , ym = dto.ym
        , filters = dto.filters
        , accounts = dto.accounts
        , categories = dto.categories
        , budgets = dto.budgets
        , allTxsInMonth = dto.allTxsInMonth
        , resultPage = dto.resultPage
        , locale = dto.locale
        }
  renderMainHtml _ flash (QuickAddView dto) =
    quickAddPanel (flashErrorText flash) (flashOkText flash) dto.nudge dto.today dto.accounts dto.categories dto.budgets

  -- A JSON caller never sets the quick-add dialog's own
  -- @quickAddSource@ form field (that's an HTML-form-only concept), so
  -- 'QuickAddView' is never actually reachable with @Accept:
  -- application/json@ in practice — this exists purely so the type
  -- checker accepts one shared 'TransactionsPagePayload' across every
  -- route on this page.
  pageJson (RegisterView dto) =
    toJSON (toTransactionsPageDto dto.resultPage)
  pageJson (QuickAddView _) = object ["ok" .= True]

-- | See 'Api.Budget.budgetServer'’s own Haddock: a plain record value,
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
-- folds its several reads into one 'Db.Tx.withReadSnapshot'. Every facet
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

-- | @?min=@\/@?max=@: parses via 'Domain.Money.parseSignedEuros', then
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
        , queryText = qParam >>= normalizeQueryText
        , dateFrom = fromParam >>= parseIsoDashedDate
        , dateTo = toParam >>= parseIsoDashedDate
        , minCents = minParam >>= parseAmountFilterText
        , maxCents = maxParam >>= parseAmountFilterText
        , page = fromMaybe 1 (pageParam >>= parseFilterInt)
        }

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
-- phrasing 'Api.Monad.dbE'’s own removed @(DomainError -> Text)@ callback used to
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
-- 'Domain.Error.DomainError' constructor whose wording differs per call site
-- (edit vs. delete); every other 'AppError', including an 'ErrForm' or
-- any other 'Domain.Error.DomainError' constructor, takes
-- 'appErrorText' as-is (AUDIT-40).
reconciledErrorText :: Text -> AppError -> Text
reconciledErrorText verb (ErrDomain CannotModifyReconciledTransaction) = "Cannot " <> verb <> " a reconciled transaction."
reconciledErrorText _ err = appErrorText err

-- | Parses and validates an inflow form's fields — account existence
-- and the archived-account rule (both brand new and "moves onto a
-- different, newly chosen archived one", AUDIT-03.3) are now entirely
-- 'Db.insertInflow'\/'Db.updateInflow'’s own job, inside the same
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
-- Allocation CTA (Track UX Step UX-3, 'Api.View.Nudge.paydayNudgeIfPositive')
-- when this inflow's own month now has a positive Ready to Assign, see
-- 'renderInflowOutcome'.
createInflowHandler :: Maybe Text -> Maybe Text -> NewInflowForm -> AppM (PageOutcome TransactionsPagePayload)
createInflowHandler hx currentUrl form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderInflowOutcome hx viewedCtx form.quickAddSource) $ do
    (aid, day, payee, amt) <- validateInflowForm form
    ledger (fst viewedCtx) (\env -> LedgerService.recordInflow env aid day payee defaultStatus amt Nothing)

-- | Re-renders from the edit's own snapshot (AUDIT-44), without the
-- Payday CTA: correcting an inflow isn't a payday.
editInflowHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewInflowForm -> AppM (PageOutcome TransactionsPagePayload)
editInflowHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderEditOutcome hx viewedCtx (\outcome -> pure (outcome.snapshot, NoNudge))) $ do
    (aid, day, payee, amt) <- validateInflowForm form
    ledger (fst viewedCtx) (\env -> LedgerService.editInflow env txId' aid day payee amt)

-- | Parses and validates a spending (split) form's fields — account\/
-- category existence and the archived rules are now entirely
-- 'Db.insertSpending'\/'Db.updateSpending'’s own job (AUDIT-39), same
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
    ledger (fst viewedCtx) (\env -> LedgerService.recordSpending env aid day payee defaultStatus lines' Nothing)

editSpendingHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewSpendingForm -> AppM (PageOutcome TransactionsPagePayload)
editSpendingHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderEditOutcome hx viewedCtx (\outcome -> pure (outcome.snapshot, overspendingNudge outcome))) $ do
    (aid, day, payee, lines') <- validateSpendingForm form
    ledger (fst viewedCtx) (\env -> LedgerService.editSpending env txId' aid day payee lines')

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
    void (ledger (fst viewedCtx) (\env -> LedgerService.recordTransfer env (fromAid, toAid) day defaultStatus amt (Nothing, Nothing)))

editTransferHandler :: Maybe Text -> Maybe Text -> TransactionId -> NewTransferForm -> AppM (PageOutcome TransactionsPagePayload)
editTransferHandler hx currentUrl txId' form = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderReconciledOutcome "edit" hx viewedCtx) $ do
    (fromAid, toAid, day, amt) <- validateTransferForm form
    ledger (fst viewedCtx) (\env -> LedgerService.editTransfer env txId' (fromAid, toAid) day amt)

-- | Toggles Uncleared <-> Cleared (the first step of reconciling; the
-- account-wide second step lives on Api.Accounts). A no-op on an
-- unknown id or an already-Reconciled transaction.
toggleClearedHandler :: Maybe Text -> Maybe Text -> TransactionId -> AppM (PageOutcome TransactionsPagePayload)
toggleClearedHandler hx currentUrl txId' = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderOutcome hx viewedCtx Nothing) $ db (`Db.setTransactionCleared` txId')

-- | Deletes a transaction (both legs, for a transfer). Blocked
-- server-side on an already-'Domain.Types.Reconciled' transaction; the page itself
-- never renders a Delete button for one, so this is defense in depth.
deleteTransactionHandler :: Maybe Text -> Maybe Text -> TransactionId -> AppM (PageOutcome TransactionsPagePayload)
deleteTransactionHandler hx currentUrl txId' = do
  viewedCtx <- viewedContextFromCurrentUrl currentUrl
  runConnMutation (renderReconciledOutcome "delete" hx viewedCtx) $
    ledger (fst viewedCtx) (`LedgerService.deleteTransaction` txId')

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

-- | 'createInflowHandler'’s own single entry point (Track UX Step
-- UX-3) — like 'renderOutcome', plus the Payday Allocation CTA for the
-- inflow's own month (which may differ from "today", if it was back- or
-- forward-dated). Everything on the page comes out of the snapshot the
-- command already loaded (AUDIT-44). The toolbar path (@qas@ not
-- @"quick-add"@) re-renders @viewedCtx@'s own search\/filter context;
-- the quick-add panel has none to preserve.
renderInflowOutcome :: Maybe Text -> (YearMonth, TransactionFilter) -> Maybe Text -> Either AppError InflowOutcome -> ConnM (PageOutcome TransactionsPagePayload)
renderInflowOutcome hx viewedCtx qas (Left err) = respondOutcome . Left =<< withError hx viewedCtx qas (appErrorText err)
renderInflowOutcome hx viewedCtx qas (Right outcome) =
  respondOutcome . Right =<< renderRecorded hx viewedCtx qas outcome.snapshot nudge
  where
    nudge = paydayNudgeIfPositive (dayToYearMonth outcome.transaction.date) outcome.snapshot.budgets

-- | 'createSpendingHandler'’s own entry point — like
-- 'renderInflowOutcome', with the Contextual Overspending Nudge (Track
-- UX Step UX-4) instead of the CTA.
renderSpendingOutcome :: Maybe Text -> (YearMonth, TransactionFilter) -> Maybe Text -> Either AppError SpendingOutcome -> ConnM (PageOutcome TransactionsPagePayload)
renderSpendingOutcome hx viewedCtx qas (Left err) = respondOutcome . Left =<< withError hx viewedCtx qas (appErrorText err)
renderSpendingOutcome hx viewedCtx qas (Right outcome) =
  respondOutcome . Right =<< renderRecorded hx viewedCtx qas outcome.snapshot (overspendingNudge outcome)

-- | A newly recorded transaction's success page, with its nudge.
renderRecorded :: Maybe Text -> (YearMonth, TransactionFilter) -> Maybe Text -> BudgetHistorySnapshot -> PostWriteNudge -> ConnM (PageResponse TransactionsPagePayload)
renderRecorded _ _ (Just "quick-add") snapshot nudge =
  quickAddPageFrom (Just (FlashSuccess "Transaction added.")) nudge snapshot.settings snapshot.accounts snapshot.transactions snapshot.categories snapshot.budgets
renderRecorded hx (ym, filters) _ snapshot nudge = renderRegisterFrom snapshot hx ym filters Nothing nudge

-- | The two edits that hand back a snapshot: @present@ picks it out of
-- the outcome, with any nudge to show. 'Nothing' is an edit of an
-- unknown id, which changed nothing. Never reachable from the quick-add
-- dialog. See 'renderReconciledOutcome' for the error wording.
renderEditOutcome
  :: Maybe Text
  -> (YearMonth, TransactionFilter)
  -> (a -> ConnM (BudgetHistorySnapshot, PostWriteNudge))
  -> Either AppError (Maybe a)
  -> ConnM (PageOutcome TransactionsPagePayload)
renderEditOutcome hx viewedCtx@(ym, filters) present = \case
  Left err -> renderReconciledOutcome "edit" hx viewedCtx (Left err)
  Right Nothing -> renderReconciledOutcome "edit" hx viewedCtx (Right ())
  Right (Just outcome) -> do
    (snapshot, nudge) <- present outcome
    respondOutcome . Right =<< renderRegisterFrom snapshot hx ym filters Nothing nudge

-- | The Contextual Overspending Nudge (Track UX Step UX-4), as a pure
-- 'PostWriteNudge' (AUDIT-46) — every envelope on this transaction
-- that is now below zero in its own month, worst shortfall first;
-- rendering (one "<Category> is overspent by €X" banner with an inline
-- "Cover from another category" drawer, per entry) happens exclusively
-- in 'Api.View.Nudge.renderPostWriteNudge'.
overspendingNudge :: SpendingOutcome -> PostWriteNudge
overspendingNudge outcome = overspentNudgeFrom (dayToYearMonth outcome.transaction.date) outcome.overspentEnvelopes

-- | Renders the register, for both a freshly-viewed GET and a
-- mutation's own search\/filter-context re-render, always on the one
-- checked-out 'Db.Handle.DbConn' — a plain request gets a full page
-- back, an HTMX request gets just the @#transactions-content@ fragment
-- plus an out-of-band @#accounts-strip@ update (see
-- 'Api.View.Common.pageOrFragmentWithStrip'). One read snapshot per
-- request (Track B §1.4/DECOUPLE-01, MOD-3): 'renderRegisterFrom'
-- folds what used to be three separate reads
-- ('Db.Transaction.loadTransactionsPage', 'Db.Transaction.loadAccountsStripSnapshot',
-- 'Db.Budget.loadBudgetHistory') into that one single
-- 'Db.Budget.loadBudgetHistory' call — it already carries every
-- account, category, and the *whole* transaction history (needed for
-- the rollover fold anyway), from which 'Domain.Transaction.Filter.matchesFilter'
-- (Track G Step G-1) derives the rendered page purely, in memory,
-- rather than re-querying the database for either a narrower month or
-- a global search.
renderFragment :: Maybe Text -> YearMonth -> TransactionFilter -> Maybe FlashBanner -> ConnM (PageResponse TransactionsPagePayload)
renderFragment hx ym filters flash = do
  history <- db (`Db.loadBudgetHistorySnapshot` ym)
  renderRegisterFrom history hx ym filters flash NoNudge

-- | Like 'renderFragment', from a snapshot the caller already holds
-- (AUDIT-44: a command's own, folded at least through @ym@), with an
-- extra slot for a 'PostWriteNudge' (AUDIT-46), rendered inside
-- @#transactions-content@ itself (never as a sibling of it — see
-- 'Api.View.Transactions.transactionsContent'), right after the
-- Step UX-4 triage bar — also computed here on *every* render (not
-- just a mutation's), from the same 'Db.Budget.loadBudgetHistory' read
-- 'Api.View.Nudge.paydayNudgeIfPositive' already needed.
--
-- Track G Step G-1: @transactionsInMonth@ (used for the triage bar's
-- own uncleared\/overspent counts, which always reflect the *viewed*
-- month regardless of any active search) is kept separate from the
-- register's actually-rendered rows, which instead run
-- 'Domain.Transaction.Filter.matchesFilter' \/ 'Domain.Transaction.Filter.paginateMatches' over
-- the *whole* @allTxs@ snapshot — @filters.monthScope@ itself decides
-- whether that narrows to one month or searches every month. The
-- sibling-lookup context 'Api.View.Transactions.reconciledTransfers'
-- needs (AUDIT-02.4) tracks that same scope: @transactionsInMonth@ when
-- scoped to one month, the *whole* @allTxs@ when searching globally —
-- see 'Api.View.Transactions.TransactionsPageView'’s own Haddock.
renderRegisterFrom :: BudgetHistorySnapshot -> Maybe Text -> YearMonth -> TransactionFilter -> Maybe FlashBanner -> PostWriteNudge -> ConnM (PageResponse TransactionsPagePayload)
renderRegisterFrom history hx ym filters flash nudge = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  today <- localToday
  let settings = history.settings
      accounts = history.accounts
      categories = history.categories
      budgets = history.budgets
      allTxs = history.transactions
      categoryIdx = fromListId [(c.id, c) | c <- categories] :: IdMap CategoryId Category
      stripItems = buildAccountsStrip accounts allTxs
      transactionsInMonth = txsInYearMonth ym allTxs
      viewedBudget = budgetFor ym budgets
      resultPage = LedgerService.registerPage filters allTxs
      siblingCtx = maybe allTxs (const transactionsInMonth) filters.monthScope
      unclearedCount = length (filter ((== Uncleared) . (.status)) transactionsInMonth)
      overspentCount =
        length
          [ cm
          | cm <- viewedBudget.categoryMonths
          , available cm < zeroCents
          , maybe False (not . isArchivedCategory) (lookupId cm.categoryId categoryIdx)
          ]
      triage = TriageSummary {unclearedCount, overspentCount, readyToAssign = viewedBudget.readyToAssign}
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
              { triage
              , nudge
              , today
              , ym
              , filters
              , accounts
              , categories
              , budgets
              , allTxsInMonth = siblingCtx
              , resultPage
              , locale = settings.numberLocale
              }
      }

-- | Narrows an already-loaded transaction history down to one month
-- (MOD-3) — lets 'renderRegisterFrom' derive the triage bar's own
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
renderQuickAddPanel err successMsg = do
  (settings, accounts, txs) <- db Db.loadAccountsSnapshot
  categories <- db Db.listCategories
  quickAddPageFrom (fmap FlashError err <|> fmap FlashSuccess successMsg) NoNudge settings accounts txs categories []

-- | Like 'renderQuickAddPanel', from data the caller already holds, with
-- an extra slot for a 'PostWriteNudge' inside @#quick-add-panel@ itself
-- (AUDIT-46) — see 'RegisterPayload' for why @nudge@ needs @budgets@
-- alongside it.
quickAddPageFrom :: Maybe FlashBanner -> PostWriteNudge -> UserSettings -> [Account] -> [Transaction] -> [Category] -> [MonthlyBudget] -> ConnM (PageResponse TransactionsPagePayload)
quickAddPageFrom flash nudge settings accounts txs categories budgets = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  today <- localToday
  pure
    PageResponse
      { csrf
      , renderMode = HxQuickAdd
      , strip = buildAccountsStrip accounts txs
      , flash
      , settings
      , manifest
      , payload = QuickAddView QuickAddPayload {nudge, today, accounts, categories, budgets}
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
  manifest <- askAssetManifest
  today <- localToday
  -- AUDIT-47: all three reads now share one 'Db.Tx.ReadTx', via
  -- 'Db.Budget.loadQuickAddSnapshot' (previously three separate,
  -- unsynchronized snapshots — a concurrent write could land between
  -- any two of them).
  (accounts, categories, settings) <- db Db.loadQuickAddSnapshot
  let ctx = RenderCtx {csrf, manifest, settings}
  pure (runView ctx (quickAddPanel Nothing Nothing NoNudge today accounts categories []))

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

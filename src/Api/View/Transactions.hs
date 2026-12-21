-- | Register-page Lucid rendering for @\/transactions@ (AUDIT-27),
-- extracted out of 'Api.Transactions' so that module stays HTTP
-- translation only. Create\/edit form markup lives separately in
-- 'Api.View.Transactions.Forms' (it's reused by the edit column this
-- module renders, but is large enough on its own to warrant its own
-- module).

module Api.View.Transactions
  ( transactionsContent
  , TransactionsPageView (..)
  , TriageSummary (..)
  , quickAddPanel
  , filterQuerySuffix
  , activeFiltersBanner
  , triageBar
  , transactionsTable
  , transactionRow
  , statusBadge
  , clearButton
  , editToggle
  , deleteButton
  , categorizationText
  , isLockedTransaction
  , reconciledTransfers
  ) where

import Control.Monad (unless, when)
import Data.List.NonEmpty (NonEmpty ((:|)), toList)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (Day)
import Lucid
import Lucid.Base (relaxHtmlT)
import Network.HTTP.Types.URI (urlEncode)

import Api.Html (ariaLabel_, csrfForm_, errorBanner, hxConfirm_, hxPost_, hxSwap_, hxTarget_, successBanner)
import Api.Middleware (CsrfToken)
import Domain.Money (centsToEuroText)
import Domain.Settings (NumberLocale, formatMoney)
import Api.View.Common (ReturnTarget (ReturnTransactionsPage), View, askCsrf, idKeyText, accountNameMap, categoryNameMap, lookupNameOrDash, monthNavWithSuffix, tableWrapper)
import Api.View.Nudge (PostWriteNudge, renderPostWriteNudge)
import Api.View.Transactions.Forms
  ( AccountScope (AllActiveAccounts)
  , EntrySurface (QuickAddDialog, RegisterToolbar)
  , accountChoices
  , accountOption
  , categoryChoices
  , categoryOption
  , emptyGuardBanner
  , newInflowForm
  , newSpendingForm
  , newTransferForm
  , editInflowForm
  , editSpendingForm
  , editTransferForm
  )
import Domain.Account (Account, isArchived)
import Domain.Budget (MonthlyBudget)
import Domain.Category (Category)
import Domain.Transaction
  ( Categorization (Categorized, Inflow)
  , pattern TransferLeg
  , Transaction
  , TransactionLine (..)
  , transactionAmount
  )
import Domain.Transaction.Filter
  ( FilteredPage (..)
  , StatusFilter (AnyStatus, OnlyCleared, OnlyReconciled, OnlyUncleared)
  , TransactionFilter (..)
  , statusFilterToText
  )
import Domain.Types
  ( AccountId
  , Cents
  , CategoryId
  , TransactionStatus (Reconciled, Uncleared)
  , TransferId
  , YearMonth
  , transactionStatusToText
  , yearMonthToText
  , zeroCents
  )

-- | The @&account=\/&category=\/&status=\/&q=\/&from=\/&to=\/&min=\/&max=@
-- suffix every month-nav and pagination link must carry to keep
-- whichever facets are active active after navigating (Track G Step
-- G-1 — generalizes the old account\/category\/status-only version) —
-- see 'Api.Transactions.viewedContextFromCurrentUrl', which parses this
-- same shape back out of @HX-Current-URL@. Deliberately excludes
-- @page@: a month-nav or @[Clear filters]@ link always lands on page 1
-- of whatever it now shows; @paginationLinks@ appends its own @&page=@
-- on top of this.
filterQuerySuffix :: TransactionFilter -> Text
filterQuerySuffix filters =
  Text.concat
    [ part "account" (idKeyText <$> filters.accountId)
    , part "category" (idKeyText <$> filters.categoryId)
    , statusPart filters.status
    , part "q" (encodeQueryValue <$> filters.queryText)
    , part "from" (dayText <$> filters.dateFrom)
    , part "to" (dayText <$> filters.dateTo)
    , part "min" (encodeQueryValue . centsToEuroText <$> filters.minCents)
    , part "max" (encodeQueryValue . centsToEuroText <$> filters.maxCents)
    ]
  where
    part key = maybe "" (\v -> "&" <> key <> "=" <> v)
    statusPart AnyStatus = ""
    statusPart s = "&status=" <> statusFilterToText s

-- | Percent-encodes a query *value* (space, @&@, @#@, ...) before it's
-- concatenated into a literal query string — 'href_' itself only
-- HTML-entity-escapes the attribute value it's given (turning a
-- literal @&@ between two params into @&amp;@, already relied on by
-- the rest of this module), it never percent-encodes the query text
-- itself, so a payee search containing a space or an @&@ would
-- otherwise silently corrupt the very link it's embedded in.
encodeQueryValue :: Text -> Text
encodeQueryValue = TextEncoding.decodeUtf8 . urlEncode True . TextEncoding.encodeUtf8

-- | @allTxsInMonth@ is where 'reconciledTransfers' looks for a
-- reconciled transfer's *other* leg — deliberately never
-- narrowed by any filter itself (unlike @resultPage.items@, the rows
-- actually rendered): a transfer's two legs share the same date, so
-- both are always in the same month, but filtering to one account
-- would otherwise drop the very row 'reconciledTransfers' needs to see
-- to catch a part-reconciled transfer (AUDIT-02.4). For a month-scoped
-- view ('TransactionFilter.monthScope' is @Just@) this is that one
-- month's transactions; for a global search (@monthScope == Nothing@,
-- Track G Step G-1) it's instead *every* transaction, so a reconciled
-- sibling outside the viewed month is still caught —
-- 'Api.Transactions.renderRegisterFrom' is what decides which.
data TransactionsPageView = TransactionsPageView
  { err            :: Maybe Text
  , triage         :: TriageSummary
  , nudge          :: PostWriteNudge
  , today          :: Day
  , ym             :: YearMonth
  , filters        :: TransactionFilter
  , accounts       :: [Account]
  , categories     :: [Category]
  , budgets        :: [MonthlyBudget]
  , allTxsInMonth  :: [Transaction]
  , resultPage     :: FilteredPage Transaction
  , locale         :: NumberLocale
  }

-- | The Step UX-4 triage bar's own pure inputs (AUDIT-46-F2) — a plain,
-- non-invariant-bearing DTO (unprefixed fields, plainly exported), so
-- 'Api.Transactions.RegisterPayload' can carry it without embedding any
-- pre-rendered 'Html ()'; 'triageBar' is still the only place that
-- turns it into markup.
data TriageSummary = TriageSummary
  { unclearedCount :: Int
  , overspentCount :: Int
  , readyToAssign  :: Cents
  } deriving stock (Eq, Show)

transactionsContent :: TransactionsPageView -> View
transactionsContent TransactionsPageView {..} = do
  csrf <- askCsrf
  div_ [id_ "transactions-content"] $ do
    relaxHtmlT $ do
      errorBanner err
      triageBar locale triage.unclearedCount triage.overspentCount triage.readyToAssign ym
    renderPostWriteNudge ReturnTransactionsPage categories budgets nudge
    relaxHtmlT $ do
      monthNavWithSuffix "/transactions" (filterQuerySuffix filters) ym
      searchFilterToolbar filters accounts categories
      activeFiltersBanner locale ym accounts categories filters
      div_ [class_ "entry-toolbar"] $
        if null (activeAccounts accounts)
          then
            emptyGuardBanner
              "no-accounts"
              "Recording a transaction needs at least one active account."
              "/accounts"
              "Create an account"
          else do
            newSpendingForm csrf RegisterToolbar today accounts categories
            newInflowForm csrf RegisterToolbar today accounts
            newTransferForm csrf RegisterToolbar today accounts
      transactionsTable locale csrf accounts categories allTxsInMonth resultPage.items
      paginationLinks filters resultPage

-- | The global @+Transaction@ dialog's body (@GET \/transactions\/quick-add@,
-- Track UX Step UX-2) — the same three entry forms as 'transactionsContent'’s
-- own toolbar, just targeting @#quick-add-panel@ (itself) instead of
-- @#transactions-content@, which may not even exist in the DOM on
-- whichever page the dialog was opened from. See
-- 'Api.Transactions.quickAddHandler'\/'Api.Transactions.renderQuickAddPanel'.
quickAddPanel :: Maybe Text -> Maybe Text -> PostWriteNudge -> Day -> [Account] -> [Category] -> [MonthlyBudget] -> View
quickAddPanel err successMsg nudge today accounts categories budgets = do
  csrf <- askCsrf
  div_ [id_ "quick-add-panel"] $ do
    relaxHtmlT $ do
      errorBanner err
      successBanner successMsg
    renderPostWriteNudge ReturnTransactionsPage categories budgets nudge
    relaxHtmlT $
      if null (activeAccounts accounts)
        then
          emptyGuardBanner
            "no-accounts"
            "Recording a transaction needs at least one active account."
            "/accounts"
            "Create an account"
        else do
          newSpendingForm csrf QuickAddDialog today accounts categories
          newInflowForm csrf QuickAddDialog today accounts
          newTransferForm csrf QuickAddDialog today accounts

-- | UX-P2 item 2's shared "is there even one usable account" guard,
-- reused by 'transactionsContent'’s own toolbar and this panel (both
-- replace all 3 entry drawers with 'emptyGuardBanner' when this is
-- empty, rather than 'newInflowForm' quietly rendering an unsubmittable
-- @\<select accountId\>@ with zero real options).
activeAccounts :: [Account] -> [Account]
activeAccounts = filter (not . isArchived)

-- | A plain, zero-JS @GET \/transactions@ @\<form\>@ (Track G Step G-1):
-- payee search, account\/category\/status pickers, a date range and an
-- amount range — every input's @name@ matches the query parameter
-- 'Api.Transactions.buildTransactionFilter' already reads, so this
-- degrades to an ordinary cross-page navigation with no JS required.
--
-- Deliberately carries no hidden @month@ field (TG1-01, reversing an
-- earlier draft that did): a hidden @month@ pinned to whichever month
-- was merely being *displayed* forced every submission from here into
-- 'Api.Transactions.resolveMonthScope'’s single-month branch, so
-- submitting a payee\/date\/amount search from the UI could never reach
-- its own global, cross-month search — the one 'Domain.Transaction.Filter.hasCrossMonthFacet'
-- exists to allow. 'monthNavWithSuffix'’s own Prev\/Next links remain
-- the one explicit way to pin a month (an account\/category\/status-only
-- search submitted while browsing a specific month re-defaults to
-- today's, same as a bare visit — an accepted trade-off, simpler and
-- unambiguous). The account\/category pickers reuse
-- 'Api.View.Transactions.Forms.accountChoices'\/'Api.View.Transactions.Forms.categoryChoices' (same
-- "active, Checking-first when nothing's selected, plus the
-- currently-selected one even if archived" shape the create forms
-- already use) rather than the raw lists — an archived account\/category
-- should stay filterable once it's already the active filter, but
-- never leak into this dropdown just because it exists.
searchFilterToolbar :: TransactionFilter -> [Account] -> [Category] -> Html ()
searchFilterToolbar filters accounts categories =
  form_ [method_ "get", action_ "/transactions", class_ "filter-toolbar"] $ do
    div_ [class_ "filter-toolbar-primary"] $ do
      input_ [type_ "search", name_ "q", placeholder_ "Search payee", value_ (fromMaybe "" filters.queryText)]
      select_ [name_ "account"] $ do
        option_ [value_ ""] "All accounts"
        mapM_ (accountOption filters.accountId) (accountChoices AllActiveAccounts filters.accountId accounts)
      select_ [name_ "category"] $ do
        option_ [value_ ""] "All categories"
        mapM_ (categoryOption filters.categoryId) (categoryChoices filters.categoryId categories)
      select_ [name_ "status"] (mapM_ (statusFilterOption filters.status) [AnyStatus, OnlyUncleared, OnlyCleared, OnlyReconciled])
      button_ [type_ "submit", class_ "secondary outline btn-sm"] "Search"
    details_ (class_ "filter-more" : [open_ "" | hasActiveSecondaryFacet filters]) $ do
      summary_ "More filters"
      div_ [class_ "filter-more-fields"] $ do
        label_ $ do
          "From "
          input_ [type_ "date", name_ "from", value_ (maybe "" dayText filters.dateFrom)]
        label_ $ do
          "To "
          input_ [type_ "date", name_ "to", value_ (maybe "" dayText filters.dateTo)]
        label_ $ do
          "Min \8364 "
          input_ [type_ "text", name_ "min", placeholder_ "Min \8364", value_ (maybe "" centsToEuroText filters.minCents)]
        label_ $ do
          "Max \8364 "
          input_ [type_ "text", name_ "max", placeholder_ "Max \8364", value_ (maybe "" centsToEuroText filters.maxCents)]

-- | Whether @\<details class="filter-more"\>@ should render @open@
-- (UX-P2 item 1): any of the 4 secondary facets tucked inside it being
-- active, so a date\/amount filter carried in from a link (or a
-- previous submission) is never hidden behind an extra click.
hasActiveSecondaryFacet :: TransactionFilter -> Bool
hasActiveSecondaryFacet filters =
  or [isJust filters.dateFrom, isJust filters.dateTo, isJust filters.minCents, isJust filters.maxCents]

statusFilterOption :: StatusFilter -> StatusFilter -> Html ()
statusFilterOption selectedStatus s =
  option_ (value_ (statusFilterToText s) : [selected_ "" | s == selectedStatus]) (toHtml (statusFilterLabel s))

statusFilterLabel :: StatusFilter -> Text
statusFilterLabel AnyStatus      = "Any status"
statusFilterLabel OnlyUncleared  = "Uncleared"
statusFilterLabel OnlyCleared    = "Cleared"
statusFilterLabel OnlyReconciled = "Reconciled"

-- | "Showing: <account>, <category>, <status>, Search: <q>, ...
-- [Clear filters]" (Track G Step G-1 — generalizes Track UX Step
-- UX-4's account\/category\/status-only banner), rendered only when at
-- least one facet is active. @[Clear filters]@ keeps the viewed @ym@
-- (UX4-05): it used to link to the bare @\/transactions@, dropping the
-- user back to today's month even while they were browsing a past or
-- future one.
activeFiltersBanner :: NumberLocale -> YearMonth -> [Account] -> [Category] -> TransactionFilter -> Html ()
activeFiltersBanner locale ym accounts categories filters
  | null descriptions = mempty
  | otherwise =
      p_ $ do
        toHtml ("Showing: " <> Text.intercalate ", " descriptions <> " ")
        a_ [href_ ("/transactions?month=" <> yearMonthToText ym)] "[Clear filters]"
  where
    descriptions =
      catMaybes
        [ lookupNameOrDash (accountNameMap accounts) <$> filters.accountId
        , lookupNameOrDash (categoryNameMap categories) <$> filters.categoryId
        , statusDescription filters.status
        , ("Search: " <>) <$> filters.queryText
        , ("From: " <>) . dayText <$> filters.dateFrom
        , ("To: " <>) . dayText <$> filters.dateTo
        , ("Min: " <>) . formatMoney locale <$> filters.minCents
        , ("Max: " <>) . formatMoney locale <$> filters.maxCents
        ]
    statusDescription AnyStatus = Nothing
    statusDescription s = Just (statusFilterToText s)

-- | "Page X of Y (N matches)" plus Previous\/Next links, each
-- preserving every active facet via 'filterQuerySuffix' (Track G Step
-- G-1) — a plain @\<div\>@, never a @\<nav\>@: see
-- 'Api.View.Common.monthNav'’s own Haddock for why (fragment-vs-page
-- tests tell the two apart by that element's absence).
--
-- @month=@ is included only when @filters.monthScope@ actually is
-- @Just@ some month (TG1-01): the previous version always stamped the
-- merely-*displayed* month onto these links regardless, so clicking
-- Next on a global, cross-month search (@monthScope == Nothing@)
-- silently re-scoped page 2 onward to one month — on today's bare
-- @\/transactions@ that's today's month, which need not contain *any*
-- of the search's own matches.
paginationLinks :: TransactionFilter -> FilteredPage Transaction -> Html ()
paginationLinks filters page =
  div_ [class_ "pagination", ariaLabel_ "Transactions pagination"] $ do
    when (page.currentPage > 1) (pageLink (page.currentPage - 1) "Previous")
    span_ [class_ "pagination-indicator"] (toHtml indicator)
    when (page.currentPage < page.totalPages) (pageLink (page.currentPage + 1) "Next")
  where
    indicator =
      "Page " <> showInt page.currentPage <> " of " <> showInt page.totalPages
        <> " (" <> showInt page.totalMatches <> " matches)"
    pageLink p =
      a_
        [ href_ ("/transactions?" <> pageQuery p)
        , class_ "secondary outline btn-sm"
        ]
    pageQuery p = Text.dropWhile (== '&') (monthPart <> filterQuerySuffix filters) <> "&page=" <> showInt p
    monthPart = maybe "" (\scopeYm -> "month=" <> yearMonthToText scopeYm) filters.monthScope
    showInt = Text.pack . show

-- | The "Daily Check-In Triage" bar (Track UX Step UX-4): a quick row
-- of actionable links near the top of \/transactions, rendered only
-- when at least one count is actually actionable — a clean, fully
-- allocated month shows nothing extra here.
triageBar :: NumberLocale -> Int -> Int -> Cents -> YearMonth -> Html ()
triageBar locale unclearedCount overspentCount rta ym
  | unclearedCount <= 0 && overspentCount <= 0 && rta <= zeroCents = mempty
  | otherwise =
      div_ [class_ "triage-bar"] $ do
        when
          (unclearedCount > 0)
          ( triagePill
              "triage-uncleared"
              ("/transactions?status=uncleared&month=" <> yearMonthToText ym)
              (Text.pack (show unclearedCount) <> " uncleared")
          )
        when
          (overspentCount > 0)
          (triagePill "triage-overspent" ("/budget?month=" <> yearMonthToText ym) (Text.pack (show overspentCount) <> " overspent"))
        when
          (rta > zeroCents)
          (triagePill "triage-rta" ("/budget?month=" <> yearMonthToText ym) (formatMoney locale rta <> " Ready to Assign"))

-- | @modifier@ is one of @triage-uncleared@\/@triage-overspent@\/
-- @triage-rta@ (Step UX-5 styles each differently).
triagePill :: Text -> Text -> Text -> Html ()
triagePill modifier href label = a_ [class_ ("triage-pill " <> modifier), href_ href] (toHtml label)

-- | Builds @accountNameMap@\/@categoryNameMap@ and 'reconciledTransfers'
-- exactly once per render (MOD-3, AUDIT-43), not once per row: a global
-- search passes the whole ledger as @allTxsInMonth@, and rescanning
-- that for every row (three times over) made a single page of results
-- cost millions of steps.
transactionsTable :: NumberLocale -> CsrfToken -> [Account] -> [Category] -> [Transaction] -> [Transaction] -> Html ()
transactionsTable locale csrf accounts categories allTxsInMonth transactions =
  tableWrapper "Transactions register" $
    table_ [class_ "ledger-table"] $ do
      thead_ $
        tr_ $ do
          th_ "Date"
          th_ "Account"
          th_ "Payee"
          th_ "Category"
          th_ [class_ "amount"] "Amount"
          th_ "Status"
          th_ [class_ "actions-col"] ""
      tbody_ (mapM_ (transactionRow locale csrf accMap catMap accounts categories (reconciledTransfers allTxsInMonth)) transactions)
  where
    accMap = accountNameMap accounts
    catMap = categoryNameMap categories

transactionRow
  :: NumberLocale -> CsrfToken -> Map AccountId Text -> Map CategoryId Text -> [Account] -> [Category] -> Set TransferId -> Transaction -> Html ()
transactionRow locale csrf accMap catMap accounts categories reconciled tx = do
  tr_ [class_ "tx-row"] $ do
    td_ (toHtml (dayText tx.date))
    td_ (toHtml (lookupNameOrDash accMap tx.accountId))
    td_ (toHtml tx.payee)
    td_ (toHtml (categorizationText locale accMap catMap tx.categorization))
    td_ [class_ "amount"] (toHtml (formatMoney locale (transactionAmount tx)))
    td_ (statusBadge tx.status)
    td_ [class_ "actions-cell"] $
      div_ [class_ "row-actions"] $ do
        clearButton csrf tx
        editToggle locked tx
        deleteButton csrf locked tx
  unless locked $
    tr_ [class_ "tx-edit-row"] $
      td_ [colspan_ "7"] $
        div_ [class_ "edit-panel"] $
          case tx.categorization of
            Inflow amt -> editInflowForm csrf accounts tx amt
            TransferLeg _ counterpartAcc amt -> editTransferForm csrf accounts tx counterpartAcc amt
            Categorized ls -> editSpendingForm csrf accounts categories tx ls
  where
    locked = isLockedTransaction reconciled tx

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
      let routePath = "/transactions/" <> idKeyText tx.id <> "/clear"
      in csrfForm_ csrf [method_ "post", action_ routePath] $
           button_
             [ type_ "submit"
             , class_ "secondary outline btn-sm"
             , hxPost_ routePath
             , hxTarget_ "#transactions-content"
             , hxSwap_ "morph:outerHTML"
             ]
             (if tx.status == Uncleared then "Clear" else "Unclear")

-- | True once a transaction can no longer be edited/deleted: either it
-- is itself 'Domain.Types.Reconciled', or (AUDIT-02.4) it's one leg of a transfer
-- whose *other* leg already is — 'Db.deleteTransaction'/'Db.updateTransfer'
-- already enforce that server-side (deleting or replacing one leg
-- always touches both), so this just keeps the register from offering
-- a control that can only ever fail.
--
-- @reconciled@ is 'reconciledTransfers' of the surrounding ledger. It
-- doesn't say *which* leg is reconciled, and needn't: either one locks
-- the whole transfer.
isLockedTransaction :: Set TransferId -> Transaction -> Bool
isLockedTransaction reconciled tx =
  tx.status == Reconciled || case tx.categorization of
    TransferLeg transferId _ _ -> transferId `Set.member` reconciled
    _ -> False

-- | Every transfer with at least one 'Domain.Types.Reconciled' leg — built once, so
-- 'isLockedTransaction' is a set lookup per row instead of a search
-- through the ledger for that row's sibling.
reconciledTransfers :: [Transaction] -> Set TransferId
reconciledTransfers txs = Set.fromList [tid | tx <- txs, tx.status == Reconciled, TransferLeg tid _ _ <- [tx.categorization]]

-- | A per-row @\<details\>@ (containing only its @\<summary\>@ — the
-- actual edit form lives in the companion @tr.tx-edit-row@ 'transactionRow'
-- emits right after this one, so toggling this never changes the
-- row's column widths) that reveals that companion row purely via the
-- @tr.tx-row:has(details.edit-toggle[open]) + tr.tx-edit-row@ CSS rule
-- (@static/app.min.css@) — the plan's "inline row" alternative to a
-- @\<dialog\>@ (Track A Step 5), same reasoning as the entry drawers in
-- Step 4. Nothing renders here once 'isLockedTransaction': there's
-- nothing a submit could do but fail server-side anyway (see
-- 'Db.updateInflow' and friends).
editToggle :: Bool -> Transaction -> Html ()
editToggle locked tx
  | locked = mempty
  | otherwise =
      details_ [id_ ("edit-details-" <> idKeyText tx.id), class_ "edit-toggle"] $
        summary_ [role_ "button", class_ "secondary outline btn-sm"] "Edit"

-- | No button once 'isLockedTransaction' — the server-side guard in
-- 'Db.deleteTransaction' is the real enforcement
-- ('Domain.Error.CannotModifyReconciledTransaction'), this is just not offering a
-- control that can only ever fail.
deleteButton :: CsrfToken -> Bool -> Transaction -> Html ()
deleteButton csrf locked tx
  | locked = mempty
  | otherwise =
      let routePath = "/transactions/" <> idKeyText tx.id <> "/delete"
      in csrfForm_ csrf [method_ "post", action_ routePath] $
           button_
             [ type_ "submit"
             , class_ "outline btn-sm btn-danger"
             , hxPost_ routePath
             , hxTarget_ "#transactions-content"
             , hxSwap_ "morph:outerHTML"
             , hxConfirm_ "Delete this transaction? This cannot be undone."
             ]
             "Delete"

-- | A single-line 'Categorized' split shows just its category name —
-- the row's own @Amount@ column already shows the figure, so repeating
-- it would be redundant. A 2+-line split instead shows each line's own
-- signed euro amount, since the @Amount@ column there is only the sum:
-- multiple lines may legally target the *same* category (e.g. two
-- separate items on one receipt, Product Owner decision), so the
-- category name alone would otherwise make a two-line split
-- indistinguishable from a one-line one.
categorizationText :: NumberLocale -> Map AccountId Text -> Map CategoryId Text -> Categorization -> Text
categorizationText _ _ catMap (Categorized (l :| [])) =
  lookupNameOrDash catMap l.categoryId
categorizationText locale _ catMap (Categorized ls) =
  Text.intercalate
    ", "
    [ lookupNameOrDash catMap l.categoryId <> " (" <> formatMoney locale l.amount <> ")"
    | l <- toList ls
    ]
categorizationText _ _ _ (Inflow _) = "Ready to Assign"
categorizationText _ accMap _ (TransferLeg _ counterpartAcc _) =
  "Transfer: " <> lookupNameOrDash accMap counterpartAcc

-- | An HTML @\<input type="date"\>@ value (@"YYYY-MM-DD"@) — 'Day's
-- 'Show' instance already renders that.
dayText :: Day -> Text
dayText = Text.pack . show

-- | Register-page Lucid rendering for @\/transactions@ (AUDIT-27),
-- extracted out of 'Api.Transactions' so that module stays HTTP
-- translation only. Create\/edit form markup lives separately in
-- 'Api.View.Transactions.Forms' (it's reused by the edit column this
-- module renders, but is large enough on its own to warrant its own
-- module).
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

module Api.View.Transactions
  ( transactionsContent
  , TransactionsPageView (..)
  , quickAddPanel
  , TransactionFilters (..)
  , noFilters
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
  ) where

import Control.Monad (unless, when)
import Data.List.NonEmpty (NonEmpty ((:|)), toList)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Lucid

import Api.Html (csrfForm_, errorBanner, hxConfirm_, hxPost_, hxSwap_, hxTarget_, successBanner)
import Api.Middleware (CsrfToken)
import Api.Money (centsToEuroText)
import Api.View.Common (accountNameMap, categoryIdText, categoryNameMap, lookupNameOrDash, monthNavWithSuffix, tableWrapper, transactionIdText)
import Api.View.Transactions.Forms (newInflowForm, newSpendingForm, newTransferForm, editInflowForm, editSpendingForm, editTransferForm)
import Domain.Account (Account)
import Domain.Category (Category)
import Domain.Transaction
  ( Categorization (Categorized, Inflow, TransferLeg)
  , Transaction
  , TransactionLine (..)
  , transactionAmount
  )
import Domain.Types
  ( AccountId (AccountId)
  , Cents
  , CategoryId
  , TransactionStatus (Reconciled, Uncleared)
  , YearMonth
  , transactionStatusToText
  , yearMonthToText
  , zeroCents
  )

-- | The three independent "scoped view" filters \/transactions supports
-- (Track UX Step UX-4) — bundled together since they always travel as
-- one unit: every mutation's re-render, every triage-bar link, and
-- every month-nav\/pagination link all need to preserve all three at
-- once, not just whichever one a particular caller happens to care
-- about.
data TransactionFilters = TransactionFilters
  { account  :: Maybe AccountId
  , category :: Maybe CategoryId
  , status   :: Maybe TransactionStatus
  }

-- | The plain \/transactions view, with nothing scoped down.
noFilters :: TransactionFilters
noFilters = TransactionFilters Nothing Nothing Nothing

-- | The @&account=\/&category=\/&status=@ suffix every month-nav and
-- triage-bar link must carry to keep whichever filters are active
-- active after navigating — see 'Api.Transactions.viewedContextFromCurrentUrl',
-- which parses this same shape back out of @HX-Current-URL@.
filterQuerySuffix :: TransactionFilters -> Text
filterQuerySuffix filters =
  accountPart filters.account <> categoryPart filters.category <> statusPart filters.status
  where
    accountPart = maybe "" (\(AccountId i) -> "&account=" <> Text.pack (show i))
    categoryPart = maybe "" (("&category=" <>) . categoryIdText)
    statusPart = maybe "" (("&status=" <>) . transactionStatusToText)

-- | @allTxsInMonth@ is deliberately *not* narrowed by any filter
-- (unlike @transactions@, the rows actually rendered): a transfer's two
-- legs share the same date, so both are always in the same month, but
-- filtering to one account would otherwise drop the very row
-- 'isLockedTransaction' needs to see to catch a part-reconciled
-- transfer (AUDIT-02.4) — the same reasoning now also covers a
-- @?category=@\/@?status=@ scope (Track UX Step UX-4).
-- | 'transactionsContent''s 10 arguments, bundled (MOD-3b) so its own
-- call site in 'Api.Transactions.renderFragment' doesn't have to line
-- up 10 positional arguments by hand.
data TransactionsPageView = TransactionsPageView
  { csrf           :: CsrfToken
  , err            :: Maybe Text
  , cta            :: Html ()
  , today          :: Day
  , ym             :: YearMonth
  , filters        :: TransactionFilters
  , accounts       :: [Account]
  , categories     :: [Category]
  , allTxsInMonth  :: [Transaction]
  , transactions   :: [Transaction]
  }

transactionsContent :: TransactionsPageView -> Html ()
transactionsContent TransactionsPageView {..} =
  div_ [id_ "transactions-content"] $ do
    errorBanner err
    cta
    monthNavWithSuffix "/transactions" (filterQuerySuffix filters) ym
    activeFiltersBanner ym accounts categories filters
    div_ [class_ "entry-toolbar"] $ do
      newSpendingForm csrf False today accounts categories
      newInflowForm csrf False today accounts
      newTransferForm csrf False today accounts
    transactionsTable csrf accounts categories allTxsInMonth transactions

-- | The global @+Transaction@ dialog's body (@GET \/transactions\/quick-add@,
-- Track UX Step UX-2) — the same three entry forms as 'transactionsContent''s
-- own toolbar, just targeting @#quick-add-panel@ (itself) instead of
-- @#transactions-content@, which may not even exist in the DOM on
-- whichever page the dialog was opened from. See
-- 'Api.Transactions.quickAddHandler'\/'Api.Transactions.renderQuickAddPanel'.
quickAddPanel :: CsrfToken -> Maybe Text -> Maybe Text -> Html () -> Day -> [Account] -> [Category] -> Html ()
quickAddPanel csrf err successMsg cta today accounts categories =
  div_ [id_ "quick-add-panel"] $ do
    errorBanner err
    successBanner successMsg
    cta
    newSpendingForm csrf True today accounts categories
    newInflowForm csrf True today accounts
    newTransferForm csrf True today accounts

-- | "Showing: <account>, <category>, <status> [Clear filters]"
-- (Track UX Step UX-4 — generalizes the old account-only
-- @accountFilterBanner@), rendered only when at least one of the three
-- scoping filters is active. @[Clear filters]@ keeps the viewed @ym@
-- (UX4-05): it used to link to the bare @\/transactions@, dropping the
-- user back to today's month even while they were browsing a past or
-- future one.
activeFiltersBanner :: YearMonth -> [Account] -> [Category] -> TransactionFilters -> Html ()
activeFiltersBanner ym accounts categories filters
  | null descriptions = mempty
  | otherwise =
      p_ $ do
        toHtml ("Showing: " <> Text.intercalate ", " descriptions <> " ")
        a_ [href_ ("/transactions?month=" <> yearMonthToText ym)] "[Clear filters]"
  where
    descriptions =
      catMaybes
        [ lookupNameOrDash (accountNameMap accounts) <$> filters.account
        , lookupNameOrDash (categoryNameMap categories) <$> filters.category
        , transactionStatusToText <$> filters.status
        ]

-- | The "Daily Check-In Triage" bar (Track UX Step UX-4): a quick row
-- of actionable links near the top of \/transactions, rendered only
-- when at least one count is actually actionable — a clean, fully
-- allocated month shows nothing extra here.
triageBar :: Int -> Int -> Cents -> YearMonth -> Html ()
triageBar unclearedCount overspentCount rta ym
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
          (triagePill "triage-rta" ("/budget?month=" <> yearMonthToText ym) (centsToEuroText rta <> " Ready to Assign"))

-- | @modifier@ is one of @triage-uncleared@\/@triage-overspent@\/
-- @triage-rta@ (Step UX-5 styles each differently).
triagePill :: Text -> Text -> Text -> Html ()
triagePill modifier href label = a_ [class_ ("triage-pill " <> modifier), href_ href] (toHtml label)

-- | Builds @accountNameMap@\/@categoryNameMap@ exactly once per render
-- (MOD-3), not once per row: 'transactionRow''s own name lookups used
-- to rebuild both from the full @accounts@\/@categories@ list on every
-- single call.
transactionsTable :: CsrfToken -> [Account] -> [Category] -> [Transaction] -> [Transaction] -> Html ()
transactionsTable csrf accounts categories allTxsInMonth transactions =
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
      tbody_ (mapM_ (transactionRow csrf accMap catMap accounts categories allTxsInMonth) transactions)
  where
    accMap = accountNameMap accounts
    catMap = categoryNameMap categories

transactionRow
  :: CsrfToken -> Map AccountId Text -> Map CategoryId Text -> [Account] -> [Category] -> [Transaction] -> Transaction -> Html ()
transactionRow csrf accMap catMap accounts categories allTxsInMonth tx = do
  tr_ [class_ "tx-row"] $ do
    td_ (toHtml (dayText tx.date))
    td_ (toHtml (lookupNameOrDash accMap tx.accountId))
    td_ (toHtml tx.payee)
    td_ (toHtml (categorizationText accMap catMap tx.categorization))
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
             , hxSwap_ "morph:outerHTML"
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
-- (@static/app.min.css@) — the plan's "inline row" alternative to a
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
categorizationText :: Map AccountId Text -> Map CategoryId Text -> Categorization -> Text
categorizationText _ catMap (Categorized (l :| [])) =
  lookupNameOrDash catMap l.categoryId
categorizationText _ catMap (Categorized ls) =
  Text.intercalate
    ", "
    [ lookupNameOrDash catMap l.categoryId <> " (" <> centsToEuroText l.amount <> ")"
    | l <- toList ls
    ]
categorizationText _ _ (Inflow _) = "Ready to Assign"
categorizationText accMap _ (TransferLeg _ counterpartAcc _) =
  "Transfer: " <> lookupNameOrDash accMap counterpartAcc

-- | An HTML @\<input type="date"\>@ value (@"YYYY-MM-DD"@) — 'Day's
-- 'Show' instance already renders that.
dayText :: Day -> Text
dayText = Text.pack . show

-- | Register-page Lucid rendering for @\/transactions@ (AUDIT-27),
-- extracted out of 'Api.Transactions' so that module stays HTTP
-- translation only. Create\/edit form markup lives separately in
-- 'Api.View.Transactions.Forms' (it's reused by the edit column this
-- module renders, but is large enough on its own to warrant its own
-- module).
module Api.View.Transactions
  ( transactionsContent
  , quickAddPanel
  , accountFilterBanner
  , transactionsTable
  , transactionRow
  , statusBadge
  , clearButton
  , editToggle
  , deleteButton
  , categorizationText
  , isLockedTransaction
  ) where

import Control.Monad (unless)
import Data.List.NonEmpty (NonEmpty ((:|)), toList)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Lucid

import Api.Html (csrfForm_, errorBanner, hxConfirm_, hxPost_, hxSwap_, hxTarget_, successBanner)
import Api.Middleware (CsrfToken)
import Api.Money (centsToEuroText)
import Api.View.Common (accountNameMap, categoryNameMap, lookupNameOrDash, monthNavWithSuffix, tableWrapper, transactionIdText)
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
  , TransactionStatus (Reconciled, Uncleared)
  , YearMonth
  , transactionStatusToText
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
  -> Html ()
  -> Day
  -> YearMonth
  -> Maybe AccountId
  -> [Account]
  -> [Category]
  -> [Transaction]
  -> [Transaction]
  -> Html ()
transactionsContent csrf err cta today ym accountFilter accounts categories allTxsInMonth transactions =
  div_ [id_ "transactions-content"] $ do
    errorBanner err
    cta
    monthNavWithSuffix "/transactions" (accountQuerySuffix accountFilter) ym
    accountFilterBanner accounts accountFilter
    div_ [class_ "entry-toolbar"] $ do
      newSpendingForm csrf False today accounts categories
      newInflowForm csrf False today accounts
      newTransferForm csrf False today accounts
    transactionsTable csrf accounts categories allTxsInMonth transactions
  where
    accountQuerySuffix Nothing = ""
    accountQuerySuffix (Just (AccountId i)) = "&account=" <> Text.pack (show i)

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

-- | "Showing: <account> [show all accounts]", only when a @?account=@
-- filter is active.
accountFilterBanner :: [Account] -> Maybe AccountId -> Html ()
accountFilterBanner _ Nothing = mempty
accountFilterBanner accounts (Just aid) =
  p_ $ do
    toHtml ("Showing: " <> lookupNameOrDash (accountNameMap accounts) aid <> " ")
    a_ [href_ "/transactions"] "[show all accounts]"

transactionsTable :: CsrfToken -> [Account] -> [Category] -> [Transaction] -> [Transaction] -> Html ()
transactionsTable csrf accounts categories allTxsInMonth transactions =
  tableWrapper "Transactions register" $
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
    td_ (toHtml (lookupNameOrDash (accountNameMap accounts) tx.accountId))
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
  lookupNameOrDash (categoryNameMap categories) l.categoryId
categorizationText _ categories (Categorized ls) =
  Text.intercalate
    ", "
    [ lookupNameOrDash (categoryNameMap categories) l.categoryId <> " (" <> centsToEuroText l.amount <> ")"
    | l <- toList ls
    ]
categorizationText _ _ (Inflow _) = "Ready to Assign"
categorizationText accounts _ (TransferLeg _ counterpartAcc _) =
  "Transfer: " <> lookupNameOrDash (accountNameMap accounts) counterpartAcc

-- | An HTML @\<input type="date"\>@ value (@"YYYY-MM-DD"@) — 'Day's
-- 'Show' instance already renders that.
dayText :: Day -> Text
dayText = Text.pack . show

-- | The six create\/edit forms (inflow, spending\/split, transfer) and
-- their account\/category pickers for @\/transactions@ (AUDIT-27),
-- extracted out of 'Api.Transactions' so that module stays HTTP
-- translation only.
module Api.View.Transactions.Forms
  ( accountChoices
  , categoryChoices
  , accountOption
  , categoryOption
  , newInflowForm
  , editInflowForm
  , newSpendingForm
  , editSpendingForm
  , splitLineRow
  , newTransferForm
  , editTransferForm
  ) where

import Data.List (find)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Lucid
import Lucid.Base (makeAttribute)

import Api.Html (csrfForm_, hxPost_, hxSwap_, hxTarget_, xData_, xModel_, xOn_, xRef_, xText_)
import Api.Middleware (CsrfToken)
import Api.Money (centsToEuroText)
import Api.View.Common (accountIdText, categoryIdText, transactionIdText)
import Domain.Account (Account, isArchived, isOnBudget)
import Domain.Category (Category, isArchivedCategory)
import Domain.Transaction (Transaction, TransactionLine (..))
import Domain.Types (AccountId, CategoryId, Cents, negateCents, zeroCents)

-- | Accounts offered in a picker: active accounts (also on-budget-only,
-- for the spending form's @onBudgetOnly@), plus — if @selected@ names
-- one the active-only filter would otherwise have dropped (an edit
-- form, showing a since-archived account) — that one account too, so
-- the @\<select\>@ never loses its currently-selected option and
-- silently reassigns the transaction to whatever's first in the list on
-- save.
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
  option_ (value_ (accountIdText acc.id) : [selected_ "" | selected == Just acc.id]) (toHtml label)
  where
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
    ( value_ (categoryIdText cat.id)
        : [selected_ "" | selected == Just cat.id]
        ++ [dataArchivedExtra_ "" | isArchivedCategory cat]
    )
    (toHtml label)
  where
    label = cat.name <> (if isArchivedCategory cat then " (archived)" else "")

dataArchivedExtra_ :: Text -> Attribute
dataArchivedExtra_ = makeAttribute "data-archived-extra"

-- | The one @\<select name=fieldName\>@ fragment every account picker
-- on this page builds the same way — factored out since it's the one
-- piece genuinely identical, byte-for-byte, across all six forms (new\/
-- edit x inflow\/spending\/transfer, plus transfer's two sides).
accountSelect :: Text -> Bool -> Maybe AccountId -> [Account] -> Html ()
accountSelect fieldName onBudgetOnly selected accounts =
  select_ [name_ fieldName] (mapM_ (accountOption selected) (accountChoices onBudgetOnly selected accounts))

-- | @"#quick-add-panel"@ when @isQuickAdd@ (reused, unchanged
-- otherwise, inside the global @+Transaction@ dialog's quick-add panel
-- — 'Api.View.Transactions.quickAddPanel', Track UX Step UX-2),
-- @"#transactions-content"@ on the @\/transactions@ toolbar itself.
quickAddTarget :: Bool -> Text
quickAddTarget True  = "#quick-add-panel"
quickAddTarget False = "#transactions-content"

-- | Marks a submission as having come from the global quick-add
-- dialog rather than the @\/transactions@ toolbar — read back by
-- 'Api.Transactions.withError'\/'Api.Transactions.renderDefault' to
-- decide whether to re-render the full register or just
-- @#quick-add-panel@.
quickAddHiddenField :: Bool -> Html ()
quickAddHiddenField True  = input_ [type_ "hidden", name_ "quickAddSource", value_ "quick-add"]
quickAddHiddenField False = mempty

-- | A distinct @id@ for the quick-add dialog's own copy of a drawer
-- (UX2-02): opened from a page other than @\/transactions@, or from
-- @\/transactions@ itself via the global @+Transaction@ button, this
-- is a *second* copy of the same drawer the toolbar already renders as
-- @new-\<suffix\>-details@ — giving it @quick-add-\<suffix\>-details@
-- instead keeps the DOM free of duplicate ids when both are present at
-- once.
drawerId :: Bool -> Text -> Attribute
drawerId True  suffix = id_ ("quick-add-" <> suffix <> "-details")
drawerId False suffix = id_ ("new-" <> suffix <> "-details")

-- | The native exclusive-@\<details\>@ grouping ('openEntryDrawer' in
-- @static\/app.js@, and any browser with
-- @HTMLDetailsElement.prototype.name@ support) — the quick-add
-- dialog's own three drawers group only amongst themselves
-- (@"quick-add-drawer"@), never alongside the toolbar's @"entry-drawer"@
-- group on @\/transactions@ (UX2-02): opening one must not silently
-- close the other copy sitting in the dialog, or vice versa.
drawerGroupName :: Bool -> Attribute
drawerGroupName True  = name_ "quick-add-drawer"
drawerGroupName False = name_ "entry-drawer"

-- | Wrapped in @\<details\>@ (id @new-inflow-details@, targeted by the
-- @i@ keyboard shortcut in @static/app.js@) rather than a
-- @\<dialog\>@: plain, native, no JS needed for open/close, no focus-
-- trap to get wrong.
newInflowForm :: CsrfToken -> Bool -> Day -> [Account] -> Html ()
newInflowForm csrf isQuickAdd today accounts =
  details_ [drawerId isQuickAdd "inflow", class_ "entry-drawer", drawerGroupName isQuickAdd] $ do
    summary_ [role_ "button", class_ "secondary outline"] ("+ New Inflow " <> kbd_ "i")
    csrfForm_
      csrf
      [ method_ "post"
      , action_ "/transactions/inflow"
      , hxPost_ "/transactions/inflow"
      , hxTarget_ (quickAddTarget isQuickAdd)
      , hxSwap_ "outerHTML"
      ]
      $ do
        quickAddHiddenField isQuickAdd
        div_ [class_ "form-grid"] $ do
          accountSelect "inflowAccountId" False Nothing accounts
          input_ [type_ "date", name_ "inflowDate", value_ (dayText today)]
          input_ [type_ "text", name_ "inflowPayee", placeholder_ "Payee"]
          input_ [type_ "text", name_ "inflowAmount", placeholder_ "0.00 (negative = opening balance correction)"]
        button_ [type_ "submit"] "Add inflow"

-- | The same shape as 'newInflowForm', pre-filled and pointed at the
-- @edit-inflow@ route instead of @inflow@ — the "Edit" control inside
-- 'Api.View.Transactions.editToggle'.
editInflowForm :: CsrfToken -> [Account] -> Transaction -> Cents -> Html ()
editInflowForm csrf accounts tx amt =
  csrfForm_
    csrf
    [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#transactions-content", hxSwap_ "outerHTML"]
    $ do
      div_ [class_ "form-grid"] $ do
        accountSelect "inflowAccountId" False (Just tx.accountId) accounts
        input_ [type_ "date", name_ "inflowDate", value_ (dayText tx.date)]
        input_ [type_ "text", name_ "inflowPayee", value_ tx.payee]
        input_ [type_ "text", name_ "inflowAmount", value_ (centsToEuroText amt)]
      button_ [type_ "submit"] "Save"
  where
    routePath = "/transactions/" <> transactionIdText tx.id <> "/edit-inflow"

-- | The split editor: starts with one line, grows/shrinks via plain
-- DOM cloning in the Alpine @splitEditor@ component
-- (@static/app.js@). Every line's two inputs share the same @name@
-- attributes (@lineCategoryId@\/@lineAmount@) regardless of how many
-- lines exist — 'lookupAll' on the server collects all of them. The
-- "Receipt total" field is never submitted (no @name@ attribute): it
-- only feeds the live client-side "Unallocated" calculation.
-- Wrapped in @\<details\>@ (id @new-expense-details@, the @n@ keyboard
-- shortcut) — see 'newInflowForm'. Rendered already @open_@ when
-- @isQuickAdd@ (UX2-02): the quick-add dialog has no other content to
-- show first, so starting collapsed would leave @static\/app.js@'s
-- @htmx:afterSwap@ focus call landing on a hidden field inside a
-- closed @\<details\>@ instead of a visible one.
newSpendingForm :: CsrfToken -> Bool -> Day -> [Account] -> [Category] -> Html ()
newSpendingForm csrf isQuickAdd today accounts categories =
  details_ (expenseDrawerAttrs ++ [open_ "" | isQuickAdd]) $ do
    summary_ [role_ "button", class_ "outline"] ("+ New Expense " <> kbd_ "n")
    csrfForm_
      csrf
      [ method_ "post"
      , action_ "/transactions/spending"
      , hxPost_ "/transactions/spending"
      , hxTarget_ (quickAddTarget isQuickAdd)
      , hxSwap_ "outerHTML"
      , xData_ "splitEditor()"
      ]
      $ do
        quickAddHiddenField isQuickAdd
        div_ [class_ "form-grid"] $ do
          accountSelect "spendingAccountId" True Nothing accounts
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
  where
    expenseDrawerAttrs = [drawerId isQuickAdd "expense", class_ "entry-drawer", drawerGroupName isQuickAdd]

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
        accountSelect "spendingAccountId" True (Just tx.accountId) accounts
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
newTransferForm :: CsrfToken -> Bool -> Day -> [Account] -> Html ()
newTransferForm csrf isQuickAdd today accounts =
  details_ [drawerId isQuickAdd "transfer", class_ "entry-drawer", drawerGroupName isQuickAdd] $ do
    summary_ [role_ "button", class_ "secondary outline"] ("+ New Transfer " <> kbd_ "t")
    csrfForm_
      csrf
      [ method_ "post"
      , action_ "/transactions/transfer"
      , hxPost_ "/transactions/transfer"
      , hxTarget_ (quickAddTarget isQuickAdd)
      , hxSwap_ "outerHTML"
      ]
      $ do
        quickAddHiddenField isQuickAdd
        div_ [class_ "form-grid"] $ do
          accountSelect "transferFromAccountId" False Nothing accounts
          accountSelect "transferToAccountId" False Nothing accounts
          input_ [type_ "date", name_ "transferDate", value_ (dayText today)]
          input_ [type_ "number", step_ "0.01", min_ "0", name_ "transferAmount", placeholder_ "0.00"]
        button_ [type_ "submit"] "Add transfer"

-- | The same shape as 'newTransferForm', pre-filled and pointed at
-- @edit-transfer@ instead of @transfer@. @counterpartAcc@/@legAmount@
-- come from whichever leg's "Edit" was clicked; the stored sign tells
-- us which side is "from" (negative — this leg loses money) and which
-- is "to" (positive), since both legs of the *same* transfer get
-- replaced together either way.
editTransferForm :: CsrfToken -> [Account] -> Transaction -> AccountId -> Cents -> Html ()
editTransferForm csrf accounts tx counterpartAcc legAmount =
  csrfForm_
    csrf
    [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#transactions-content", hxSwap_ "outerHTML"]
    $ do
      div_ [class_ "form-grid"] $ do
        accountSelect "transferFromAccountId" False (Just fromAccId) accounts
        accountSelect "transferToAccountId" False (Just toAccId) accounts
        input_ [type_ "date", name_ "transferDate", value_ (dayText tx.date)]
        input_ [type_ "number", step_ "0.01", min_ "0", name_ "transferAmount", value_ (centsToEuroText absAmount)]
      button_ [type_ "submit"] "Save"
  where
    routePath = "/transactions/" <> transactionIdText tx.id <> "/edit-transfer"
    (fromAccId, toAccId, absAmount)
      | legAmount < zeroCents = (tx.accountId, counterpartAcc, negateCents legAmount)
      | otherwise = (counterpartAcc, tx.accountId, legAmount)

-- | An HTML @\<input type="date"\>@ value (@"YYYY-MM-DD"@) — 'Day's
-- 'Show' instance already renders that.
dayText :: Day -> Text
dayText = Text.pack . show

-- | Lucid rendering for @\/budget@ (AUDIT-28), extracted out of
-- 'Api.Budget' so that module stays HTTP translation only.
module Api.View.Budget
  ( budgetContent
  ) where

import Data.List (find)
import Data.Text (Text)
import Lucid
import Lucid.Base (makeAttribute)

import Api.Html (ariaLabel_, csrfForm_, errorBanner, hxPost_, hxSwap_, hxTarget_, xData_, xModel_, xOn_, xRef_, xShow_, xText_)
import Api.Middleware (CsrfToken)
import Api.Money (centsToEuroText)
import Api.View.Common (categoryIdText, monthNav)
import Domain.Budget (CategoryMonth (..), available)
import Domain.Category (Category, CategoryGroup, isArchivedCategory)
import Domain.Types (Cents, CategoryId, YearMonth, yearMonthToText, zeroCents)

-- | The page\/fragment body for @\/budget@ — see
-- 'Api.Budget.renderFragment'.
budgetContent :: CsrfToken -> Maybe Text -> YearMonth -> [CategoryGroup] -> [Category] -> [CategoryMonth] -> Cents -> Html ()
budgetContent csrf err ym groups categories categoryMonths rta = div_ [id_ "budget-content"] $ do
  errorBanner err
  monthNav "/budget" ym
  readyToAssignBanner rta
  budgetTable csrf ym groups categories categoryMonths

readyToAssignBanner :: Cents -> Html ()
readyToAssignBanner rta = p_ [class_ "rta-banner"] (toHtml ("Ready to Assign: " <> centsToEuroText rta))

-- | Categories are grouped visually under their 'CategoryGroup'
-- heading instead of repeating the group name as a flat column. An
-- archived category whose carried-in/assigned/activity amounts (and
-- therefore 'available') are all zero is hidden entirely — it's not
-- carrying any money and has nothing left to clean up — but it stays
-- in @categoryMonths@ (built from *every* category, archived or not)
-- so invariant 1 keeps holding over the full ledger regardless of
-- what's currently on screen.
budgetTable :: CsrfToken -> YearMonth -> [CategoryGroup] -> [Category] -> [CategoryMonth] -> Html ()
budgetTable csrf ym groups categories categoryMonths =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Budget categories"] $
    table_ $ do
      thead_ $
        tr_ $ do
          th_ "Category"
          th_ [class_ "amount"] "Carried In"
          th_ [class_ "amount"] "Assigned"
          th_ [class_ "amount"] "Activity"
          th_ [class_ "amount"] "Available"
      tbody_ (mapM_ groupSection visibleGroups)
  where
    visibleGroups =
      [ (g, visibleRows)
      | g <- groups
      , let visibleRows = filter (isVisible categories) (rowsForGroup g)
      , not (null visibleRows)
      ]
    rowsForGroup g = [cm | cm <- categoryMonths, groupIdOf cm.categoryId == Just g.id]
    groupIdOf cid = (.groupId) <$> find ((== cid) . (.id)) categories

    groupSection :: (CategoryGroup, [CategoryMonth]) -> Html ()
    groupSection (g, rows) = do
      tr_ [class_ "group-header"] (th_ [colspan_ "5"] (toHtml g.name))
      mapM_ (categoryMonthRow csrf ym categories) rows

isVisible :: [Category] -> CategoryMonth -> Bool
isVisible categories cm = not (archived && allZero)
  where
    archived = maybe False isArchivedCategory (find ((== cm.categoryId) . (.id)) categories)
    allZero = cm.carriedIn == zeroCents && cm.assigned == zeroCents && cm.activity == zeroCents

categoryMonthRow :: CsrfToken -> YearMonth -> [Category] -> CategoryMonth -> Html ()
categoryMonthRow csrf ym categories cm = tr_ $ do
  td_ (toHtml (categoryNameFor categories cm.categoryId))
  td_ [class_ "amount"] (toHtml (centsToEuroText cm.carriedIn))
  td_ [class_ "amount"] (assignedCell csrf ym cm)
  td_ [class_ "amount"] (toHtml (centsToEuroText cm.activity))
  td_ [class_ "amount"] (toHtml (centsToEuroText (available cm)))

-- | Inline click-to-edit "Assigned" amount (replacing the old detached
-- top-of-page assignment form): the Alpine @inlineAssign@ component
-- (@static/app.js@) shows the current value as plain text, reveals an
-- editable input on click, submits on Enter or on a real change
-- (blurring after actually typing something different), and Escape
-- restores the display value without a server round-trip. Without any
-- JS, this is still a perfectly ordinary @\<form\>@ — HTMX's
-- @hx-post@/@hx-target@/@hx-swap@ attributes stay on the form either
-- way, and implicit submission (Enter in the one text input) still
-- works. The hidden @assignMonth@ field is what lets
-- 'Api.Budget.assignHandler' assign into whichever month is currently
-- being viewed, not always the current one.
--
-- @x-data@ takes no arguments (AUDIT-06.1): the displayed value is
-- passed via @data-initial-value@ instead, read by the component's own
-- @init()@ (matching 'Api.View.Accounts.reconcileForm'\/@reconcileCalc@)
-- — never interpolate a dynamic string into an @x-*@ attribute. Only
-- 'Api.Money.centsToEuroText' ever reaches @displayText@ here, so
-- nothing in it actually needed escaping yet, but the *pattern* of
-- building an @x-data@ expression by string-pasting server data is
-- itself the bug: the Alpine CSP build parses whatever ends up inside
-- @x-data="..."@ as its own tiny expression language, and the browser
-- HTML-decodes attribute values (@\&#39;@ -\> @'@) before that parser
-- ever runs — so the very first field here that *can* contain a quote
-- (a payee, an account/category name) would have broken out of the
-- @'...'@ argument straight into that parser.
assignedCell :: CsrfToken -> YearMonth -> CategoryMonth -> Html ()
assignedCell csrf ym cm =
  csrfForm_
    csrf
    [ method_ "post"
    , action_ "/budget/assign"
    , hxPost_ "/budget/assign"
    , hxTarget_ "#budget-content"
    , hxSwap_ "outerHTML"
    , xData_ "inlineAssign()"
    , dataInitialValue_ displayText
    , xRef_ "form"
    ]
    $ do
      input_ [type_ "hidden", name_ "assignCategoryId", value_ (categoryIdText cm.categoryId)]
      input_ [type_ "hidden", name_ "assignMonth", value_ (yearMonthToText ym)]
      span_
        [class_ "inline-assign-display", xShow_ "notEditing", xOn_ "click" "startEdit()", xText_ "displayValue"]
        (toHtml displayText)
      input_
        [ class_ "inline-assign-input"
        , xShow_ "editing"
        , xRef_ "input"
        , type_ "text"
        , name_ "assignAmount"
        , xModel_ "value"
        , xOn_ "keydown.enter" "submitEdit()"
        , xOn_ "keydown.escape" "cancelEdit()"
        , xOn_ "change" "submitEdit()"
        ]
  where
    displayText = centsToEuroText cm.assigned

-- | @data-initial-value@ — see the AUDIT-06.1 note on 'assignedCell'.
dataInitialValue_ :: Text -> Attribute
dataInitialValue_ = makeAttribute "data-initial-value"

categoryNameFor :: [Category] -> CategoryId -> Text
categoryNameFor categories cid = case filter ((== cid) . (.id)) categories of
  (c : _) -> c.name
  []      -> "—"

-- | Lucid rendering for @\/budget@ (AUDIT-28), extracted out of
-- 'Api.Budget' so that module stays HTTP translation only.
--
-- Track UX Step UX-3 adds inline category\/group management
-- ('manageCategoriesDrawer', 'groupRowActions'\/'categoryRowActions')
-- and the payday allocation loop's sticky @.rta-bar@ ('rtaBar'),
-- replacing the old, static @.rta-banner@.
module Api.View.Budget
  ( budgetContent
  , overspendingNudgeBanner
  ) where

import Control.Monad (unless)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import Lucid
import Lucid.Base (makeAttribute)

import Api.Html
  ( ariaLabel_
  , csrfForm_
  , errorBanner
  , hxConfirm_
  , hxPost_
  , hxSwap_
  , hxTarget_
  , successBanner
  , xData_
  , xModel_
  , xOn_
  , xRef_
  , xShow_
  , xText_
  )
import Api.Middleware (CsrfToken)
import Api.Money (centsToEuroText)
import Api.View.Common (categoryGroupIdText, categoryIdText, monthNav)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), available)
import Domain.Category
  ( Category
  , CategoryGroup
  , ReorderDirection (MoveDown, MoveUp)
  , isArchivedCategory
  , isArchivedGroup
  )
import Domain.Types (Cents, CategoryGroupId, CategoryId, YearMonth, negateCents, yearMonthToText, zeroCents)

-- | The page\/fragment body for @\/budget@ — see
-- 'Api.Budget.renderFragment'.
budgetContent
  :: CsrfToken
  -> Maybe Text
  -> Maybe Text
  -> YearMonth
  -> [CategoryGroup]
  -> [Category]
  -> [CategoryMonth]
  -> Cents
  -> Html ()
budgetContent csrf err successMsg ym groups categories categoryMonths rta = div_ [id_ "budget-content"] $ do
  errorBanner err
  successBanner successMsg
  monthNav "/budget" ym
  rtaBar csrf ym rta
  manageCategoriesDrawer csrf ym groups categories
  budgetTable csrf ym groups categories categoryMonths rta

-- | The sticky Ready to Assign bar (Track UX Step UX-3, replacing the
-- old static @.rta-banner@): a calm, color-and-shape-coded summary of
-- where Ready to Assign stands, plus the one-click "Copy Last Month"\/
-- "Fund Recurring" payday actions — offered in both the positive and
-- the exactly-zero state (a zero balance doesn't mean there's nothing
-- left to do: a still-unfunded recurring rule, or a newly created
-- empty category, can both use either button just as well), but
-- withheld when overassigned, where the only sensible next step is
-- reducing an assignment, not adding another one.
rtaBar :: CsrfToken -> YearMonth -> Cents -> Html ()
rtaBar csrf ym rta
  | rta > zeroCents = section_ [class_ "rta-bar rta-positive", role_ "status"] $ do
      p_ [class_ "rta-bar-label"] (toHtml ("Ready to Assign: " <> centsToEuroText rta))
      payActions
  | rta == zeroCents = section_ [class_ "rta-bar rta-zero", role_ "status"] $ do
      p_ [class_ "rta-bar-label"] "All money assigned — Ready to Assign: €0.00 ✓"
      payActions
  | otherwise = section_ [class_ "rta-bar rta-overassigned", role_ "alert"] $
      p_ [class_ "rta-bar-label"]
        (toHtml ("Overassigned by " <> centsToEuroText (negateCents rta) <> " — reduce category assignments"))
  where
    payActions = div_ [class_ "rta-actions"] $ do
      copyPreviousForm csrf ym
      fundRecurringForm csrf ym

copyPreviousForm :: CsrfToken -> YearMonth -> Html ()
copyPreviousForm csrf ym =
  csrfForm_
    csrf
    [method_ "post", action_ "/budget/copy-previous", hxPost_ "/budget/copy-previous", hxTarget_ "#budget-content", hxSwap_ "outerHTML"]
    $ do
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
      button_ [type_ "submit", class_ "secondary outline btn-sm"] "Copy Last Month"

fundRecurringForm :: CsrfToken -> YearMonth -> Html ()
fundRecurringForm csrf ym =
  csrfForm_
    csrf
    [method_ "post", action_ "/budget/fund-recurring", hxPost_ "/budget/fund-recurring", hxTarget_ "#budget-content", hxSwap_ "outerHTML"]
    $ do
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
      button_ [type_ "submit", class_ "secondary outline btn-sm"] "Fund Recurring"

-- | Folds category\/group management directly into @\/budget@ (Track
-- UX Step UX-3): collapsed by default so it never competes with the
-- budget table itself for attention. "Archived groups & categories"
-- is omitted entirely when there are none, same reasoning as
-- 'Api.View.Accounts.onboardingBanner'.
manageCategoriesDrawer :: CsrfToken -> YearMonth -> [CategoryGroup] -> [Category] -> Html ()
manageCategoriesDrawer csrf ym groups categories =
  details_ [class_ "manage-categories-drawer"] $ do
    summary_ [role_ "button", class_ "secondary outline"] "Manage categories"
    newGroupForm csrf ym
    newCategoryForm csrf ym groups
    archivedSection csrf ym groups categories

newGroupForm :: CsrfToken -> YearMonth -> Html ()
newGroupForm csrf ym =
  csrfForm_ csrf [method_ "post", action_ "/budget/groups", hxPost_ "/budget/groups", hxTarget_ "#budget-content", hxSwap_ "outerHTML"] $
    div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "groupName", placeholder_ "New group name"]
      input_ [type_ "hidden", name_ "groupReturnMonth", value_ (yearMonthToText ym)]
      button_ [type_ "submit"] "+ Add group"

newCategoryForm :: CsrfToken -> YearMonth -> [CategoryGroup] -> Html ()
newCategoryForm csrf ym groups =
  csrfForm_ csrf [method_ "post", action_ "/budget/categories", hxPost_ "/budget/categories", hxTarget_ "#budget-content", hxSwap_ "outerHTML"] $
    div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "newCategoryName", placeholder_ "New category name"]
      select_ [name_ "newCategoryGroupId"] (mapM_ groupOption (filter (not . isArchivedGroup) groups))
      input_ [type_ "hidden", name_ "newCategoryReturnMonth", value_ (yearMonthToText ym)]
      button_ [type_ "submit"] "+ Add category"
  where
    groupOption :: CategoryGroup -> Html ()
    groupOption cg = option_ [value_ (categoryGroupIdText cg.id)] (toHtml cg.name)

archivedSection :: CsrfToken -> YearMonth -> [CategoryGroup] -> [Category] -> Html ()
archivedSection csrf ym groups categories
  | null archivedGroups && null archivedCats = mempty
  | otherwise = div_ [class_ "archived-categories"] $ do
      p_ [class_ "archived-categories-label"] "Archived groups & categories"
      mapM_ (archivedGroupRow csrf ym) archivedGroups
      mapM_ (archivedCategoryRow csrf ym groups) archivedCats
  where
    archivedGroups = filter isArchivedGroup groups
    archivedCats = filter isArchivedCategory categories

archivedGroupRow :: CsrfToken -> YearMonth -> CategoryGroup -> Html ()
archivedGroupRow csrf ym cg = div_ [class_ "archived-row"] $ do
  span_ (toHtml cg.name)
  unarchiveGroupForm csrf ym cg.id

unarchiveGroupForm :: CsrfToken -> YearMonth -> CategoryGroupId -> Html ()
unarchiveGroupForm csrf ym gid =
  let routePath = "/budget/groups/" <> categoryGroupIdText gid <> "/unarchive"
  in csrfForm_ csrf [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#budget-content", hxSwap_ "outerHTML"] $ do
       input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
       button_ [type_ "submit", class_ "secondary outline btn-sm"] "Unarchive"

archivedCategoryRow :: CsrfToken -> YearMonth -> [CategoryGroup] -> Category -> Html ()
archivedCategoryRow csrf ym groups cat = div_ [class_ "archived-row"] $ do
  span_ (toHtml (cat.name <> " (" <> groupNameFor groups cat.groupId <> ")"))
  unarchiveCategoryForm csrf ym cat.id

unarchiveCategoryForm :: CsrfToken -> YearMonth -> CategoryId -> Html ()
unarchiveCategoryForm csrf ym cid =
  let routePath = "/budget/categories/" <> categoryIdText cid <> "/unarchive"
  in csrfForm_ csrf [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#budget-content", hxSwap_ "outerHTML"] $ do
       input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
       button_ [type_ "submit", class_ "secondary outline btn-sm"] "Unarchive"

groupNameFor :: [CategoryGroup] -> CategoryGroupId -> Text
groupNameFor groups gid = case filter ((== gid) . (.id)) groups of
  (cg : _) -> cg.name
  []       -> "—"

-- | Categories are grouped visually under their 'CategoryGroup'
-- heading instead of repeating the group name as a flat column. An
-- archived category whose carried-in/assigned/activity amounts (and
-- therefore 'available') are all zero is hidden entirely — it's not
-- carrying any money and has nothing left to clean up — but it stays
-- in @categoryMonths@ (built from *every* category, archived or not)
-- so invariant 1 keeps holding over the full ledger regardless of
-- what's currently on screen.
budgetTable :: CsrfToken -> YearMonth -> [CategoryGroup] -> [Category] -> [CategoryMonth] -> Cents -> Html ()
budgetTable csrf ym groups categories categoryMonths rta =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Budget categories"] $
    table_ [class_ "ledger-table"] $ do
      thead_ $
        tr_ $ do
          th_ "Category"
          th_ [class_ "amount"] "Carried In"
          th_ [class_ "amount"] "Assigned"
          th_ [class_ "amount"] "Activity"
          th_ [class_ "amount"] "Available"
          th_ [class_ "actions-col"] ""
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
      tr_ [class_ "group-header"] $ do
        th_ [colspan_ "5"] (toHtml g.name)
        th_ (groupRowActions csrf ym g)
      mapM_ (categoryMonthRow csrf ym categories rta categoryMonths) rows

isVisible :: [Category] -> CategoryMonth -> Bool
isVisible categories cm = not (archived && allZero)
  where
    archived = maybe False isArchivedCategory (find ((== cm.categoryId) . (.id)) categories)
    allZero = cm.carriedIn == zeroCents && cm.assigned == zeroCents && cm.activity == zeroCents

-- | Rename\/reorder\/archive, only for an active group — an archived
-- group showing here at all only means one of its categories still
-- carries a non-zero balance ('isVisible'); its own "Unarchive" lives
-- in 'archivedSection' instead.
groupRowActions :: CsrfToken -> YearMonth -> CategoryGroup -> Html ()
groupRowActions csrf ym g
  | isArchivedGroup g = mempty
  | otherwise = div_ [class_ "row-actions"] $ do
      renameGroupToggle csrf ym g
      reorderGroupButton csrf ym g.id MoveUp "↑"
      reorderGroupButton csrf ym g.id MoveDown "↓"
      archiveGroupButton csrf ym g.id

renameGroupToggle :: CsrfToken -> YearMonth -> CategoryGroup -> Html ()
renameGroupToggle csrf ym g =
  details_ [class_ "rename-toggle"] $ do
    summary_ [role_ "button", class_ "secondary outline btn-sm"] "Rename"
    let routePath = "/budget/groups/" <> categoryGroupIdText g.id <> "/rename"
    csrfForm_ csrf [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#budget-content", hxSwap_ "outerHTML"] $ do
      input_ [type_ "hidden", name_ "renameReturnMonth", value_ (yearMonthToText ym)]
      input_ [type_ "text", name_ "renameName", value_ g.name]
      button_ [type_ "submit", class_ "btn-sm"] "Save"

reorderGroupButton :: CsrfToken -> YearMonth -> CategoryGroupId -> ReorderDirection -> Text -> Html ()
reorderGroupButton csrf ym gid dir label =
  let routePath = "/budget/groups/" <> categoryGroupIdText gid <> "/reorder"
  in csrfForm_ csrf [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#budget-content", hxSwap_ "outerHTML"] $ do
       input_ [type_ "hidden", name_ "reorderReturnMonth", value_ (yearMonthToText ym)]
       input_ [type_ "hidden", name_ "reorderDirection", value_ (reorderDirectionText dir)]
       button_ [type_ "submit", class_ "secondary outline btn-sm"] (toHtml label)

archiveGroupButton :: CsrfToken -> YearMonth -> CategoryGroupId -> Html ()
archiveGroupButton csrf ym gid =
  let routePath = "/budget/groups/" <> categoryGroupIdText gid <> "/archive"
  in csrfForm_
       csrf
       [ method_ "post"
       , action_ routePath
       , hxPost_ routePath
       , hxTarget_ "#budget-content"
       , hxSwap_ "outerHTML"
       , hxConfirm_ "Archive this category group?"
       ]
       $ do
         input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
         button_ [type_ "submit", class_ "secondary outline btn-sm"] "Archive"

reorderDirectionText :: ReorderDirection -> Text
reorderDirectionText MoveUp   = "up"
reorderDirectionText MoveDown = "down"

categoryMonthRow :: CsrfToken -> YearMonth -> [Category] -> Cents -> [CategoryMonth] -> CategoryMonth -> Html ()
categoryMonthRow csrf ym categories rta categoryMonths cm = tr_ $ do
  td_ (toHtml (categoryNameFor categories cm.categoryId))
  td_ [class_ "amount"] (toHtml (centsToEuroText cm.carriedIn))
  td_ [class_ "amount"] (assignedCell csrf ym cm)
  td_ [class_ "amount"] (activityCell ym cm)
  td_ [class_ "amount"] (availableCell csrf ym categories rta categoryMonths cm)
  td_ (categoryRowActions csrf ym categories cm.categoryId)

-- | The "Activity" column's deep-link (Track UX Step UX-4): a non-zero
-- figure is a shortcut straight to the register, pre-scoped to this
-- category and month (@\/transactions?category=<id>&month=YYYY-MM@) —
-- a zero stays plain text, since there's nothing to drill into.
activityCell :: YearMonth -> CategoryMonth -> Html ()
activityCell ym cm
  | cm.activity == zeroCents = toHtml (centsToEuroText cm.activity)
  | otherwise =
      a_
        [class_ "activity-link", href_ ("/transactions?category=" <> categoryIdText cm.categoryId <> "&month=" <> yearMonthToText ym)]
        (toHtml (centsToEuroText cm.activity))

-- | The "Available" column: @.avail-neg@\/@.avail-zero@\/@.avail-pos@
-- (Track UX Step UX-4\/UX-5) tell the three states apart at a glance;
-- a negative balance also gets a compact inline "Cover" drawer right
-- beside it, so overspending can be fixed from the budget table itself
-- without a separate trip to \/transactions — withheld for an already
-- -archived category (its own row offers no other actions either, see
-- 'categoryRowActions'): 'Domain.Budget.planMoveMoney''s target must be
-- active, so a click there could only ever come back as
-- 'Domain.Error.ArchivedCategory'.
availableCell :: CsrfToken -> YearMonth -> [Category] -> Cents -> [CategoryMonth] -> CategoryMonth -> Html ()
availableCell csrf ym categories rta categoryMonths cm
  | avail < zeroCents = do
      span_ [class_ "avail-pill avail-neg"] (toHtml (centsToEuroText avail))
      unless archived (coverDrawer True csrf ym "" categories rta categoryMonths cm.categoryId (negateCents avail))
  | avail == zeroCents = span_ [class_ "avail-pill avail-zero"] (toHtml (centsToEuroText avail))
  | otherwise = span_ [class_ "avail-pill avail-pos"] (toHtml (centsToEuroText avail))
  where
    avail = available cm
    archived = maybe False isArchivedCategory (find ((== cm.categoryId) . (.id)) categories)

-- | The Contextual Overspending Nudge banner (Track UX Step UX-4,
-- 'Api.Transactions.overspendingNudgeFor'\/'Api.Import.handleCommit'):
-- one @div.banner.warning@ per already-overspent category in
-- @overspent@ (worst shortfall first — see the callers' own
-- 'Data.List.sortOn'), each with an inline 'coverDrawer'. @returnTo@
-- is threaded straight into that drawer's hidden @moveReturnTo@ field
-- (see 'Api.Budget.moveMoneyHandler') so the one-click fix lands back
-- on whichever page actually showed this banner.
--
-- This banner is rendered on @\/transactions@, its quick-add dialog,
-- and @\/import@ — none of which have a @#budget-content@ element in
-- their DOM (UX4-01) — so its own 'coverDrawer' is always the plain,
-- non-HTMX form: a real browser POST, never an @hx-post@ targeting a
-- swap target that only exists on \/budget. See 'coverDrawer''s own
-- Haddock.
overspendingNudgeBanner :: CsrfToken -> YearMonth -> Text -> [Category] -> MonthlyBudget -> [(Category, Cents)] -> Html ()
overspendingNudgeBanner csrf ym returnTo categories mb = mapM_ oneBanner
  where
    oneBanner (cat, avail) =
      div_ [class_ "banner warning", role_ "status"] $ do
        p_ (toHtml (cat.name <> " is overspent by " <> centsToEuroText (negateCents avail)))
        coverDrawer False csrf ym returnTo categories mb.readyToAssign mb.categoryMonths cat.id (negateCents avail)

-- | "Cover from another category" (Track UX Step UX-4): a collapsed
-- @\<details\>@ so it never competes with the figure it sits beside,
-- opening onto a small form posting straight to @POST \/budget\/move@
-- — pre-filled with @amt@ (the exact shortfall) and @targetCid@,
-- offering every source 'moveFromOptions' lists. @returnTo@, when
-- non-empty, becomes the hidden @moveReturnTo@ field
-- ('Api.Budget.moveMoneyHandler''s allowlisted redirect target); left
-- empty for the \/budget page's own inline trigger, which just wants
-- @#budget-content@ re-rendered in place.
--
-- @useHx@ (UX4-01) is 'True' only for that one \/budget inline trigger
-- ('availableCell'): @#budget-content@, the only @hx-target@ this form
-- could ever swap into, exists only on \/budget itself. Every other
-- call site ('overspendingNudgeBanner', reachable from \/transactions,
-- its quick-add dialog, and \/import) instead renders a plain
-- progressive-enhancement form with no @hx-*@ attributes at all: a
-- real browser POST to @\/budget\/move@ either follows its @303@
-- redirect straight back to \/transactions (when @moveReturnTo@ is
-- that allowlisted target) or lands on a full \/budget page — never an
-- HTMX swap into a target\/page that was never there.
coverDrawer :: Bool -> CsrfToken -> YearMonth -> Text -> [Category] -> Cents -> [CategoryMonth] -> CategoryId -> Cents -> Html ()
coverDrawer useHx csrf ym returnTo categories rta categoryMonths targetCid amt =
  details_ [class_ "cover-drawer"] $ do
    summary_ [role_ "button", class_ "secondary outline btn-sm"] "Cover from another category"
    csrfForm_ csrf formAttrs $ do
      input_ [type_ "hidden", name_ "moveToCategoryId", value_ (categoryIdText targetCid)]
      input_ [type_ "hidden", name_ "moveMonth", value_ (yearMonthToText ym)]
      unless (Text.null returnTo) (input_ [type_ "hidden", name_ "moveReturnTo", value_ returnTo])
      select_ [name_ "moveFrom"] (moveFromOptions rta categories categoryMonths targetCid)
      input_ [type_ "text", name_ "moveAmount", value_ (centsToEuroText amt)]
      button_ [type_ "submit", class_ "btn-sm"] "Move"
  where
    formAttrs
      | useHx = [method_ "post", action_ "/budget/move", hxPost_ "/budget/move", hxTarget_ "#budget-content", hxSwap_ "outerHTML"]
      | otherwise = [method_ "post", action_ "/budget/move"]

-- | Every "move money from" choice 'coverDrawer' offers: Ready to
-- Assign itself, plus every active category (other than the target)
-- that currently has a positive 'available' balance to give up —
-- never the target category itself (see 'Domain.Budget.planMoveMoney',
-- which rejects that as 'Domain.Error.MoveRequiresDistinctCategories').
moveFromOptions :: Cents -> [Category] -> [CategoryMonth] -> CategoryId -> Html ()
moveFromOptions rta categories categoryMonths targetCid = do
  option_ [value_ "rta"] (toHtml ("Ready to Assign (" <> centsToEuroText rta <> ")"))
  mapM_ categoryOption eligible
  where
    eligible =
      [ cat
      | cat <- categories
      , cat.id /= targetCid
      , not (isArchivedCategory cat)
      , availableFor cat.id > zeroCents
      ]
    availableFor cid = maybe zeroCents available (find ((== cid) . (.categoryId)) categoryMonths)
    categoryOption :: Category -> Html ()
    categoryOption cat =
      option_
        [value_ ("category:" <> categoryIdText cat.id)]
        (toHtml (cat.name <> " (" <> centsToEuroText (availableFor cat.id) <> " available)"))

-- | Rename\/reorder\/archive, only for an active category — same
-- reasoning as 'groupRowActions'.
categoryRowActions :: CsrfToken -> YearMonth -> [Category] -> CategoryId -> Html ()
categoryRowActions csrf ym categories cid = case find ((== cid) . (.id)) categories of
  Nothing -> mempty
  Just cat
    | isArchivedCategory cat -> mempty
    | otherwise -> div_ [class_ "row-actions"] $ do
        renameCategoryToggle csrf ym cat
        reorderCategoryButton csrf ym cid MoveUp "↑"
        reorderCategoryButton csrf ym cid MoveDown "↓"
        archiveCategoryButton csrf ym cid

renameCategoryToggle :: CsrfToken -> YearMonth -> Category -> Html ()
renameCategoryToggle csrf ym cat =
  details_ [class_ "rename-toggle"] $ do
    summary_ [role_ "button", class_ "secondary outline btn-sm"] "Rename"
    let routePath = "/budget/categories/" <> categoryIdText cat.id <> "/rename"
    csrfForm_ csrf [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#budget-content", hxSwap_ "outerHTML"] $ do
      input_ [type_ "hidden", name_ "renameReturnMonth", value_ (yearMonthToText ym)]
      input_ [type_ "text", name_ "renameName", value_ cat.name]
      button_ [type_ "submit", class_ "btn-sm"] "Save"

reorderCategoryButton :: CsrfToken -> YearMonth -> CategoryId -> ReorderDirection -> Text -> Html ()
reorderCategoryButton csrf ym cid dir label =
  let routePath = "/budget/categories/" <> categoryIdText cid <> "/reorder"
  in csrfForm_ csrf [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#budget-content", hxSwap_ "outerHTML"] $ do
       input_ [type_ "hidden", name_ "reorderReturnMonth", value_ (yearMonthToText ym)]
       input_ [type_ "hidden", name_ "reorderDirection", value_ (reorderDirectionText dir)]
       button_ [type_ "submit", class_ "secondary outline btn-sm"] (toHtml label)

archiveCategoryButton :: CsrfToken -> YearMonth -> CategoryId -> Html ()
archiveCategoryButton csrf ym cid =
  let routePath = "/budget/categories/" <> categoryIdText cid <> "/archive"
  in csrfForm_
       csrf
       [ method_ "post"
       , action_ routePath
       , hxPost_ routePath
       , hxTarget_ "#budget-content"
       , hxSwap_ "outerHTML"
       , hxConfirm_ "Archive this category?"
       ]
       $ do
         input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
         button_ [type_ "submit", class_ "secondary outline btn-sm"] "Archive"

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

-- | Lucid rendering for @\/budget@ (AUDIT-28), extracted out of
-- 'Api.Budget' so that module stays HTTP translation only.
--
-- Track UX Step UX-3 adds inline category\/group management
-- ('manageCategoriesDrawer', 'groupRowActions'\/'categoryRowActions')
-- and the payday allocation loop's sticky @.rta-bar@ ('rtaBar'),
-- replacing the old, static @.rta-banner@.

module Api.View.Budget
  ( BudgetPageView (..)
  , budgetContent
  ) where

import Control.Monad (unless)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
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
  , hxPostForm_
  , hxSwap_
  , hxTarget_
  , inputmode_
  , popover_
  , popovertarget_
  , successBanner
  , xData_
  , xModel_
  , xOn_
  , xRef_
  , xShow_
  , xText_
  )
import Api.Middleware (CsrfToken)
import Domain.Money (centsToEuroText)
import Api.View.Common (RenderTarget (HtmxSwap), ReturnTarget (ReturnBudgetPage), categoryGroupIdText, categoryIdText, categoryNameMap, groupNameMap, lookupNameOrDash, monthNav)
import Api.View.Nudge (coverDrawer, coverSources)
import Domain.Budget (CategoryMonth (..), available)
import Domain.Category
  ( Category
  , CategoryGroup
  , ReorderDirection (MoveDown, MoveUp)
  , isArchivedCategory
  , isArchivedGroup
  )
import Domain.Goal
  ( CategoryGoal (..)
  , goalKind
  , goalKindToText
  , goalTarget
  , goalTargetMonth
  , goalUnderfunded
  )
import Domain.Id (IdMap, fromListId, lookupId)
import Domain.Settings
  ( NumberLocale
  , SurplusPolicy (CapCarryAt, KeepInCategory, SweepToRta)
  , formatMoney
  , overspendPolicyToText
  , surplusPolicyTag
  )
import Domain.Types (Cents, CategoryGroupId, CategoryId, YearMonth, negateCents, positiveCentsToCents, yearMonthToText, zeroCents)

-- | 'budgetContent''s arguments, bundled (MOD-3b) so its own call site
-- in 'Api.Budget.renderFragment' doesn't have to line up a long
-- positional argument list by hand.
data BudgetPageView = BudgetPageView
  { csrf           :: CsrfToken
  , err            :: Maybe Text
  , successMsg     :: Maybe Text
  , ym             :: YearMonth
  , groups         :: [CategoryGroup]
  , categories     :: [Category]
  , categoryMonths :: [CategoryMonth]
  , rta            :: Cents
  , carriedDebt    :: Cents
  , locale         :: NumberLocale
  , goals          :: Map CategoryId CategoryGoal
    -- ^ Step SET-3: every category currently carrying a funding goal.
  , goalPlanTotal  :: Cents
    -- ^ Step SET-3: the total 'Domain.Goal.fundUnderfundedGoals' would
    -- add across every goal-carrying category this month — what the
    -- "Fund Underfunded" button in 'rtaBar' shows\/applies.
  , savingsParity  :: Maybe (Cents, Cents, Cents)
    -- ^ Step SET-4 §5.2: @'Just' (accountsTotal, categoriesTotal, delta)@
    -- from 'Domain.Budget.savingsGroupParity' when the user has a
    -- @"Savings Goals"@ category group, 'Nothing' (no banner at all,
    -- not an empty one) otherwise — see 'savingsParityBanner'.
  }

-- | The page\/fragment body for @\/budget@ — see
-- 'Api.Budget.renderFragment'. Every *display-only* euro figure
-- rendered directly in this module (the RTA bar, carried-in,
-- activity, available) goes through @locale@\/'formatMoney' rather
-- than the plain, ungrouped 'Api.Money.centsToEuroText' every other
-- page still uses (Track Settings SET-1 §6.1.1's concrete acceptance
-- target is specifically @GET \/budget@) — with one deliberate
-- exception, 'assignedCell''s own @displayText@ (SET1-01): that one
-- also feeds the editable @assignAmount@ input's
-- @data-initial-value@, which gets posted straight back to
-- 'Api.Money.parseSignedEuros', so it stays on the plain formatter
-- even here. 'Api.View.Nudge.coverDrawer''s own inline amounts are a
-- separate, similarly deliberate exception (see its own module
-- header), left on the plain formatter for this step.
budgetContent :: BudgetPageView -> Html ()
budgetContent BudgetPageView {..} = div_ [id_ "budget-content"] $ do
  errorBanner err
  successBanner successMsg
  monthNav "/budget" ym
  rtaBar locale csrf ym rta carriedDebt goalPlanTotal
  savingsParityBanner locale savingsParity
  manageCategoriesDrawer csrf ym groups categories
  budgetTable locale csrf ym groups categories categoryMonths rta goals

-- | Step SET-4 §5.2's Dutch *Spaarpotjes* parity indicator — a single,
-- calm line once the user has an active 'Domain.Category.SavingsGoalsGroup'
-- category group ('Api.Budget.savingsParity'), never an empty placeholder
-- banner when they don't (clean, no clutter, matching every other
-- optional banner on this page). A clean match gets a quiet
-- confirmation; any mismatch gets the exact amount to transfer, signed
-- so it reads as "accounts have €X more\/less than their envelopes".
savingsParityBanner :: NumberLocale -> Maybe (Cents, Cents, Cents) -> Html ()
savingsParityBanner _ Nothing = mempty
savingsParityBanner locale (Just (_, _, delta))
  | delta == zeroCents =
      p_ [class_ "banner success"] "Savings accounts match Savings envelopes ✓"
  | delta > zeroCents =
      p_ [class_ "banner warning"]
        (toHtml ("Savings accounts hold " <> formatMoney locale delta <> " more than their envelopes — move it into a Savings Goals category"))
  | otherwise =
      p_ [class_ "banner warning"]
        (toHtml ("Savings envelopes hold " <> formatMoney locale (negateCents delta) <> " more than the accounts behind them"))

-- | The sticky Ready to Assign bar (Track UX Step UX-3, replacing the
-- old static @.rta-banner@): a calm, color-and-shape-coded summary of
-- where Ready to Assign stands, plus the one-click "Copy Last Month"\/
-- "Fund Recurring" payday actions — offered in both the positive and
-- the exactly-zero state (a zero balance doesn't mean there's nothing
-- left to do: a still-unfunded recurring rule, or a newly created
-- empty category, can both use either button just as well), but
-- withheld when overassigned, where the only sensible next step is
-- reducing an assignment, not adding another one.
rtaBar :: NumberLocale -> CsrfToken -> YearMonth -> Cents -> Cents -> Cents -> Html ()
rtaBar locale csrf ym rta carriedDebt goalPlanTotal
  | rta > zeroCents = section_ [class_ "rta-bar rta-positive", role_ "status"] $ do
      p_ [class_ "rta-bar-label"] (toHtml ("Ready to Assign: " <> formatMoney locale rta))
      carriedDebtBanner locale carriedDebt
      payActions
  | rta == zeroCents = section_ [class_ "rta-bar rta-zero", role_ "status"] $ do
      p_ [class_ "rta-bar-label"] (toHtml ("All money assigned — Ready to Assign: " <> formatMoney locale rta <> " ✓"))
      carriedDebtBanner locale carriedDebt
      payActions
  | otherwise = section_ [class_ "rta-bar rta-overassigned", role_ "alert"] $ do
      p_ [class_ "rta-bar-label"]
        (toHtml ("Overassigned by " <> formatMoney locale (negateCents rta) <> " — reduce category assignments"))
      carriedDebtBanner locale carriedDebt
      coverOverspentActions
  where
    payActions = div_ [class_ "rta-actions"] $ do
      copyPreviousForm csrf ym
      copyPreviousOverwriteForm csrf ym
      fundRecurringForm csrf ym
      fundUnderfundedForm locale csrf ym goalPlanTotal
      coverOverspentActions
    coverOverspentActions = div_ [class_ "rta-actions"] (coverOverspentForm csrf ym)

-- | Step SET-2's cash-backing safety guard (§3.1, 'Domain.Budget.carriedDebtTotal'):
-- surfaced as a subtle amber pill, never silently folded into the plain
-- Ready to Assign figure above it, so a category carrying debt forward
-- under 'Domain.Settings.CarryCategoryDebt' ("Red Arrow Right") stays
-- visible even when it's offset by positive @available@ elsewhere.
-- Omitted entirely when nothing is being carried.
carriedDebtBanner :: NumberLocale -> Cents -> Html ()
carriedDebtBanner locale carriedDebt
  | carriedDebt < zeroCents =
      p_ [class_ "banner warning"] (toHtml (formatMoney locale (negateCents carriedDebt) <> " pending reimbursement debt carried"))
  | otherwise = mempty

copyPreviousForm :: CsrfToken -> YearMonth -> Html ()
copyPreviousForm csrf ym =
  hxPostForm_ csrf "/budget/copy-previous" "#budget-content" $ do
    input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
    button_ [type_ "submit", class_ "secondary outline btn-sm"] "Copy Last Month"

-- | "Copy Last Month" in 'OverwriteAllActive' mode (Track G Step G-3):
-- unlike 'copyPreviousForm', this can discard a manual assignment
-- already made this month, so it's gated behind an explicit
-- 'hxConfirm_' — the same pattern 'archiveGroupButton' already uses
-- for its own destructive confirmation.
copyPreviousOverwriteForm :: CsrfToken -> YearMonth -> Html ()
copyPreviousOverwriteForm csrf ym =
  csrfForm_
    csrf
    [ method_ "post"
    , action_ "/budget/copy-previous"
    , hxPost_ "/budget/copy-previous"
    , hxTarget_ "#budget-content"
    , hxSwap_ "morph:outerHTML"
    , hxConfirm_ "Overwrite every active category's assignment this month with last month's amount?"
    ]
    $ do
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
      input_ [type_ "hidden", name_ "copyMode", value_ "overwrite"]
      button_ [type_ "submit", class_ "secondary outline btn-sm"] "Overwrite All Active"

fundRecurringForm :: CsrfToken -> YearMonth -> Html ()
fundRecurringForm csrf ym =
  hxPostForm_ csrf "/budget/fund-recurring" "#budget-content" $ do
    input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
    button_ [type_ "submit", class_ "secondary outline btn-sm"] "Fund Recurring"

-- | "Fund Underfunded (€X)" (Step SET-3, §4's UI integration):
-- 'Domain.Goal.fundUnderfundedGoals' composed one click, the same
-- shape as 'fundRecurringForm'. Omitted entirely when nothing is
-- currently underfunded (@goalPlanTotal == zeroCents@) — a zero-amount
-- button with nothing to do would only be confusing clutter.
fundUnderfundedForm :: NumberLocale -> CsrfToken -> YearMonth -> Cents -> Html ()
fundUnderfundedForm locale csrf ym goalPlanTotal
  | goalPlanTotal <= zeroCents = mempty
  | otherwise =
      hxPostForm_ csrf "/budget/fund-underfunded" "#budget-content" $ do
        input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
        button_
          [type_ "submit", class_ "secondary outline btn-sm"]
          (toHtml ("Fund Underfunded (" <> formatMoney locale goalPlanTotal <> ")"))

-- | "Cover Overspent from Ready to Assign" (Track G Step G-3,
-- 'Domain.Budget.coverOverspentPlan'\/'Api.Budget.coverOverspentHandler')
-- — a plain, non-destructive action (it only ever raises an assignment
-- toward zero, never below it), so it needs no 'hxConfirm_', unlike
-- 'copyPreviousOverwriteForm'.
coverOverspentForm :: CsrfToken -> YearMonth -> Html ()
coverOverspentForm csrf ym =
  hxPostForm_ csrf "/budget/cover-overspent" "#budget-content" $ do
    input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
    button_ [type_ "submit", class_ "secondary outline btn-sm"] "Cover Overspent"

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
  hxPostForm_ csrf "/budget/groups" "#budget-content" $
    div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "groupName", placeholder_ "New group name"]
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
      button_ [type_ "submit"] "+ Add group"

newCategoryForm :: CsrfToken -> YearMonth -> [CategoryGroup] -> Html ()
newCategoryForm csrf ym groups =
  hxPostForm_ csrf "/budget/categories" "#budget-content" $
    div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "newCategoryName", placeholder_ "New category name"]
      select_ [name_ "newCategoryGroupId"] (mapM_ groupOption (filter (not . isArchivedGroup) groups))
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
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
      mapM_ (archivedCategoryRow csrf ym groupMap) archivedCats
  where
    archivedGroups = filter isArchivedGroup groups
    archivedCats = filter isArchivedCategory categories
    groupMap = groupNameMap groups

archivedGroupRow :: CsrfToken -> YearMonth -> CategoryGroup -> Html ()
archivedGroupRow csrf ym cg = div_ [class_ "archived-row"] $ do
  span_ (toHtml cg.name)
  unarchiveGroupForm csrf ym cg.id

unarchiveGroupForm :: CsrfToken -> YearMonth -> CategoryGroupId -> Html ()
unarchiveGroupForm csrf ym gid =
  let routePath = "/budget/groups/" <> categoryGroupIdText gid <> "/unarchive"
  in hxPostForm_ csrf routePath "#budget-content" $ do
       input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
       button_ [type_ "submit", class_ "secondary outline btn-sm"] "Unarchive"

archivedCategoryRow :: CsrfToken -> YearMonth -> Map CategoryGroupId Text -> Category -> Html ()
archivedCategoryRow csrf ym groupMap cat = div_ [class_ "archived-row"] $ do
  span_ (toHtml (cat.name <> " (" <> lookupNameOrDash groupMap cat.groupId <> ")"))
  unarchiveCategoryForm csrf ym cat.id

unarchiveCategoryForm :: CsrfToken -> YearMonth -> CategoryId -> Html ()
unarchiveCategoryForm csrf ym cid =
  let routePath = "/budget/categories/" <> categoryIdText cid <> "/unarchive"
  in hxPostForm_ csrf routePath "#budget-content" $ do
       input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
       button_ [type_ "submit", class_ "secondary outline btn-sm"] "Unarchive"

-- | Categories are grouped visually under their 'CategoryGroup'
-- heading instead of repeating the group name as a flat column. An
-- archived category whose carried-in/assigned/activity amounts (and
-- therefore 'available') are all zero is hidden entirely — it's not
-- carrying any money and has nothing left to clean up — but it stays
-- in @categoryMonths@ (built from *every* category, archived or not)
-- so invariant 1 keeps holding over the full ledger regardless of
-- what's currently on screen.
budgetTable
  :: NumberLocale -> CsrfToken -> YearMonth -> [CategoryGroup] -> [Category] -> [CategoryMonth] -> Cents
  -> Map CategoryId CategoryGoal -> Html ()
budgetTable locale csrf ym groups categories categoryMonths rta goals =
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
    catNameMap = categoryNameMap categories
    catsById = fromListId [(c.id, c) | c <- categories]
    sources = coverSources categories categoryMonths
    visibleGroups =
      [ (g, visibleRows)
      | g <- groups
      , let visibleRows = filter (isVisible catsById) (rowsForGroup g)
      , not (null visibleRows)
      ]
    rowsForGroup g = [cm | cm <- categoryMonths, groupIdOf cm.categoryId == Just g.id]
    groupIdOf cid = (.groupId) <$> lookupId cid catsById

    groupSection :: (CategoryGroup, [CategoryMonth]) -> Html ()
    groupSection (g, rows) = do
      tr_ [class_ "group-header"] $ do
        th_ [colspan_ "5"] (toHtml g.name)
        th_ (groupRowActions csrf ym g)
      mapM_ (categoryMonthRow locale csrf ym catNameMap catsById rta sources goals) rows

isVisible :: IdMap CategoryId Category -> CategoryMonth -> Bool
isVisible catsById cm = not (archived && allZero)
  where
    archived = maybe False isArchivedCategory (lookupId cm.categoryId catsById)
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
renameGroupToggle csrf ym g = do
  button_ [type_ "button", class_ "secondary outline btn-sm", popovertarget_ popoverId] "Rename"
  div_ [id_ popoverId, popover_ "auto", class_ "rename-popover"] $ do
    let routePath = "/budget/groups/" <> categoryGroupIdText g.id <> "/rename"
    hxPostForm_ csrf routePath "#budget-content" $ do
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
      input_ [type_ "text", name_ "renameName", value_ g.name]
      button_ [type_ "submit", class_ "btn-sm"] "Save"
  where
    popoverId = "rename-group-" <> categoryGroupIdText g.id

reorderGroupButton :: CsrfToken -> YearMonth -> CategoryGroupId -> ReorderDirection -> Text -> Html ()
reorderGroupButton csrf ym gid dir label =
  let routePath = "/budget/groups/" <> categoryGroupIdText gid <> "/reorder"
  in hxPostForm_ csrf routePath "#budget-content" $ do
       input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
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
       , hxSwap_ "morph:outerHTML"
       , hxConfirm_ "Archive this category group?"
       ]
       $ do
         input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
         button_ [type_ "submit", class_ "secondary outline btn-sm"] "Archive"

reorderDirectionText :: ReorderDirection -> Text
reorderDirectionText MoveUp   = "up"
reorderDirectionText MoveDown = "down"

categoryMonthRow
  :: NumberLocale -> CsrfToken -> YearMonth -> Map CategoryId Text -> IdMap CategoryId Category -> Cents -> [(Category, Cents)]
  -> Map CategoryId CategoryGoal -> CategoryMonth -> Html ()
categoryMonthRow locale csrf ym catNameMap catsById rta sources goals cm = tr_ $ do
  td_ (toHtml (lookupNameOrDash catNameMap cm.categoryId))
  td_ [class_ "amount"] (toHtml (formatMoney locale cm.carriedIn))
  td_ [class_ "amount"] (assignedCell csrf ym cm)
  td_ [class_ "amount"] (activityCell locale ym cm)
  td_ [class_ "amount"] (availableCell locale csrf ym catsById rta sources cm)
  td_ $ do
    goalProgressPill locale ym cm (Map.lookup cm.categoryId goals)
    categoryRowActions locale csrf ym catsById goals cm.categoryId

-- | The "Activity" column's deep-link (Track UX Step UX-4): a non-zero
-- figure is a shortcut straight to the register, pre-scoped to this
-- category and month (@\/transactions?category=<id>&month=YYYY-MM@) —
-- a zero stays plain text, since there's nothing to drill into.
activityCell :: NumberLocale -> YearMonth -> CategoryMonth -> Html ()
activityCell locale ym cm
  | cm.activity == zeroCents = toHtml (formatMoney locale cm.activity)
  | otherwise =
      a_
        [class_ "activity-link", href_ ("/transactions?category=" <> categoryIdText cm.categoryId <> "&month=" <> yearMonthToText ym)]
        (toHtml (formatMoney locale cm.activity))

-- | The "Available" column: @.avail-neg@\/@.avail-zero@\/@.avail-pos@
-- (Track UX Step UX-4\/UX-5) tell the three states apart at a glance;
-- a negative balance also gets a compact inline "Cover" drawer right
-- beside it, so overspending can be fixed from the budget table itself
-- without a separate trip to \/transactions — withheld for an already
-- -archived category (its own row offers no other actions either, see
-- 'categoryRowActions'): 'Domain.Budget.planMoveMoney''s target must be
-- active, so a click there could only ever come back as
-- 'Domain.Error.ArchivedCategory'.
availableCell :: NumberLocale -> CsrfToken -> YearMonth -> IdMap CategoryId Category -> Cents -> [(Category, Cents)] -> CategoryMonth -> Html ()
availableCell locale csrf ym catsById rta sources cm
  | avail < zeroCents = do
      span_ [class_ "avail-pill avail-neg"] (toHtml (formatMoney locale avail))
      unless archived (coverDrawer locale HtmxSwap csrf ym ReturnBudgetPage rta sources cm.categoryId (negateCents avail))
  | avail == zeroCents = span_ [class_ "avail-pill avail-zero"] (toHtml (formatMoney locale avail))
  | otherwise = span_ [class_ "avail-pill avail-pos"] (toHtml (formatMoney locale avail))
  where
    avail = available cm
    archived = maybe False isArchivedCategory (lookupId cm.categoryId catsById)

-- | Rename\/reorder\/archive\/goal, only for an active category — same
-- reasoning as 'groupRowActions'.
categoryRowActions :: NumberLocale -> CsrfToken -> YearMonth -> IdMap CategoryId Category -> Map CategoryId CategoryGoal -> CategoryId -> Html ()
categoryRowActions locale csrf ym catsById goals cid = case lookupId cid catsById of
  Nothing -> mempty
  Just cat
    | isArchivedCategory cat -> mempty
    | otherwise -> div_ [class_ "row-actions"] $ do
        renameCategoryToggle csrf ym cat
        categoryPolicyToggle csrf ym cat
        goalToggle locale csrf ym cat (Map.lookup cid goals)
        reorderCategoryButton csrf ym cid MoveUp "↑"
        reorderCategoryButton csrf ym cid MoveDown "↓"
        archiveCategoryButton csrf ym cid

renameCategoryToggle :: CsrfToken -> YearMonth -> Category -> Html ()
renameCategoryToggle csrf ym cat = do
  button_ [type_ "button", class_ "secondary outline btn-sm", popovertarget_ popoverId] "Rename"
  div_ [id_ popoverId, popover_ "auto", class_ "rename-popover"] $ do
    let routePath = "/budget/categories/" <> categoryIdText cat.id <> "/rename"
    hxPostForm_ csrf routePath "#budget-content" $ do
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
      input_ [type_ "text", name_ "renameName", value_ cat.name]
      button_ [type_ "submit", class_ "btn-sm"] "Save"
  where
    popoverId = "rename-cat-" <> categoryIdText cat.id

-- | Edits @cat@'s own Step SET-2 rollover policy override (empty select
-- values mean "no override — use the user's default", see
-- 'Api.Budget.parseOverspendOverride'\/'parseSurplusOverride') — same
-- popover shape as 'renameCategoryToggle', posting to
-- @\/budget\/categories\/:id\/policy@ instead.
categoryPolicyToggle :: CsrfToken -> YearMonth -> Category -> Html ()
categoryPolicyToggle csrf ym cat = do
  button_ [type_ "button", class_ "secondary outline btn-sm", popovertarget_ popoverId] "Rollover"
  div_ [id_ popoverId, popover_ "auto", class_ "rename-popover"] $ do
    let routePath = "/budget/categories/" <> categoryIdText cat.id <> "/policy"
    hxPostForm_ csrf routePath "#budget-content" $ do
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
      label_ $ do
        "When overspent "
        select_ [name_ "policyOverspend"] $ do
          overspendOption "" "Use default"
          overspendOption "strict_rta_reset" "Strict reset"
          overspendOption "carry_category_debt" "Carry debt (Red Arrow)"
      label_ $ do
        "Surplus handling "
        select_ [name_ "policySurplus"] $ do
          surplusOption "" "Use default"
          surplusOption "keep_in_category" "Keep in category"
          surplusOption "sweep_to_rta" "Sweep to Ready to Assign"
          surplusOption "cap_carry_at" "Cap carry at amount below"
      label_ $ do
        "Surplus cap (only used for \"Cap carry at\") "
        input_ [type_ "text", name_ "policySurplusCap", inputmode_ "decimal", value_ capText]
      button_ [type_ "submit", class_ "btn-sm"] "Save"
  where
    popoverId = "policy-cat-" <> categoryIdText cat.id
    currentOverspendTag = maybe "" overspendPolicyToText cat.overspendOverride
    overspendOption v lbl
      | v == currentOverspendTag = option_ [value_ v, selected_ ""] lbl
      | otherwise = option_ [value_ v] lbl
    currentSurplusTag = maybe "" surplusPolicyTag cat.surplusOverride
    surplusOption v lbl
      | v == currentSurplusTag = option_ [value_ v, selected_ ""] lbl
      | otherwise = option_ [value_ v] lbl
    capText = maybe "" capTextOf cat.surplusOverride
    capTextOf (CapCarryAt c) = centsToEuroText c
    capTextOf KeepInCategory = ""
    capTextOf SweepToRta = ""

-- | Sets or clears @cat@'s own Step SET-3 funding goal (empty
-- @formGoalKind@ clears any existing one, see
-- 'Api.Budget.categoryGoalHandler') — same popover shape as
-- 'categoryPolicyToggle', posting to @\/budget\/categories\/:id\/goal@
-- instead. @formGoalYear@\/@formGoalMonth@ are only meaningful (and
-- only read back server-side) for @"target_by_month"@, but always
-- rendered so switching the @\<select\>@ back and forth client-side
-- never loses a previously-entered value.
goalToggle :: NumberLocale -> CsrfToken -> YearMonth -> Category -> Maybe CategoryGoal -> Html ()
goalToggle locale csrf ym cat mGoal = do
  button_ [type_ "button", class_ "secondary outline btn-sm", popovertarget_ popoverId] "Goal"
  div_ [id_ popoverId, popover_ "auto", class_ "rename-popover"] $ do
    let routePath = "/budget/categories/" <> categoryIdText cat.id <> "/goal"
    hxPostForm_ csrf routePath "#budget-content" $ do
      input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
      label_ $ do
        "Goal type "
        select_ [name_ "formGoalKind"] $ do
          goalKindOption "" "No goal"
          goalKindOption "monthly_funding" "Monthly funding"
          goalKindOption "target_balance" "Target balance"
          goalKindOption "target_by_month" "Target by month"
      label_ $ do
        "Target amount "
        input_ [type_ "text", name_ "formGoalTarget", inputmode_ "decimal", value_ targetText]
      label_ $ do
        "Target year (\"Target by month\" only) "
        input_ [type_ "text", name_ "formGoalYear", inputmode_ "numeric", value_ yearText]
      label_ $ do
        "Target month 1-12 (\"Target by month\" only) "
        input_ [type_ "text", name_ "formGoalMonth", inputmode_ "numeric", value_ monthText]
      button_ [type_ "submit", class_ "btn-sm"] "Save"
    goalProgressNote locale mGoal
  where
    popoverId = "goal-cat-" <> categoryIdText cat.id
    currentKindTag = maybe "" (goalKindToText . goalKind) mGoal
    goalKindOption v lbl
      | v == currentKindTag = option_ [value_ v, selected_ ""] lbl
      | otherwise = option_ [value_ v] lbl
    targetText = maybe "" (centsToEuroText . positiveCentsToCents . goalTarget) mGoal
    targetMonthValue = mGoal >>= goalTargetMonth
    yearText = maybe "" (Text.pack . show . (.year)) targetMonthValue
    monthText = maybe "" (Text.pack . show . (.month)) targetMonthValue

-- | A plain-text restatement of the goal's own target, inside the
-- popover (not the compact row pill 'goalProgressPill' already shows)
-- — omitted entirely when the category carries no goal at all.
goalProgressNote :: NumberLocale -> Maybe CategoryGoal -> Html ()
goalProgressNote _ Nothing = mempty
goalProgressNote locale (Just goal) =
  p_ [class_ "goal-progress-note"] (toHtml ("Target: " <> formatMoney locale (positiveCentsToCents (goalTarget goal))))

-- | The compact "€150 / €400" \/ "On track ✓" pill (§4's UI
-- integration): shown right beside a category's row actions, next to
-- the "Goal" popover that edits it. The metric compared against the
-- target is 'Domain.Budget.CategoryMonth.assigned' for
-- 'MonthlyFundingGoal' (a monthly funding floor) and
-- 'Domain.Budget.available' for the two running-balance goals
-- ('TargetBalanceGoal'\/'TargetByMonthGoal') — the same metric
-- 'Domain.Goal.goalUnderfunded' itself compares against @T@ for each
-- variant. Omitted entirely for a category with no goal at all.
goalProgressPill :: NumberLocale -> YearMonth -> CategoryMonth -> Maybe CategoryGoal -> Html ()
goalProgressPill _ _ _ Nothing = mempty
goalProgressPill locale ym cm (Just goal)
  | goalUnderfunded ym cm goal <= zeroCents = span_ [class_ "avail-pill avail-pos"] "On track ✓"
  | otherwise = span_ [class_ "avail-pill avail-neg"] (toHtml (formatMoney locale current <> " / " <> formatMoney locale target))
  where
    target = positiveCentsToCents (goalTarget goal)
    current = case goal of
      MonthlyFundingGoal _   -> cm.assigned
      TargetBalanceGoal _    -> available cm
      TargetByMonthGoal _ _  -> available cm

reorderCategoryButton :: CsrfToken -> YearMonth -> CategoryId -> ReorderDirection -> Text -> Html ()
reorderCategoryButton csrf ym cid dir label =
  let routePath = "/budget/categories/" <> categoryIdText cid <> "/reorder"
  in hxPostForm_ csrf routePath "#budget-content" $ do
       input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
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
       , hxSwap_ "morph:outerHTML"
       , hxConfirm_ "Archive this category?"
       ]
       $ do
         input_ [type_ "hidden", name_ "returnMonth", value_ (yearMonthToText ym)]
         button_ [type_ "submit", class_ "secondary outline btn-sm"] "Archive"

-- | Inline click-to-edit "Assigned" amount (replacing the old detached
-- top-of-page assignment form): the Alpine @inlineAssign@ component
-- (@static/app.min.js@) shows the current value as plain text, reveals an
-- editable input on click, submits on Enter or on blur (MOD-4a:
-- @handleBlur@ calls the same @submitEdit@ Enter does, which itself
-- now skips the POST entirely when the value never actually changed),
-- and Escape restores the display value without a server round-trip.
-- @ArrowDown@\/@ArrowUp@ step to the next\/previous row's own cell
-- (@moveRow@) for keyboard-driven spreadsheet-style entry. Without any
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
-- 'Domain.Settings.formatMoney' ever reaches @displayText@ here, so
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
    , hxSwap_ "morph:outerHTML"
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
        , xOn_ "keydown.enter.prevent" "submitEdit()"
        , xOn_ "keydown.escape" "cancelEdit()"
        , xOn_ "blur" "handleBlur()"
        , xOn_ "keydown.arrow-down.prevent" "moveRow(1)"
        , xOn_ "keydown.arrow-up.prevent" "moveRow(-1)"
        ]
  where
    -- | Deliberately plain, ungrouped 'Api.Money.centsToEuroText'
    -- (SET1-01), not 'formatMoney locale': this is also what
    -- @data-initial-value@ feeds the editable @assignAmount@ input's
    -- own Alpine state (see 'dataInitialValue_' below), which gets
    -- posted straight back to @\/budget\/assign@'s
    -- 'Api.Money.parseSignedEuros' — a locale-grouped thousands
    -- separator there (@"1,200.00"@\/@"1.200,00"@) turns into 3
    -- dot-separated parts after comma\/dot normalization and fails to
    -- parse. Every other, display-only cell on this page still uses
    -- 'formatMoney locale'.
    displayText = centsToEuroText cm.assigned

-- | @data-initial-value@ — see the AUDIT-06.1 note on 'assignedCell'.
dataInitialValue_ :: Text -> Attribute
dataInitialValue_ = makeAttribute "data-initial-value"

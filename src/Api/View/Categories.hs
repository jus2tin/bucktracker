-- | Lucid rendering for @\/categories@ (AUDIT-28), extracted out of
-- 'Api.Categories' so that module stays HTTP translation only.
module Api.View.Categories
  ( categoriesContent
  ) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Lucid
import Lucid.Base (relaxHtmlT)

import Api.Html (errorBanner, hxPostForm_)
import Api.Middleware (CsrfToken)
import Api.View.Common (View, askCsrf, askRenderCtx, archiveToggleButton, idKeyText, groupNameMap, lookupNameOrDash, runView, tableWrapper)
import Domain.Category (Category, CategoryGroup, isArchivedCategory, isArchivedGroup)
import Domain.Types (CategoryGroupId)

-- | The page\/fragment body for @\/categories@ — see
-- 'Api.Categories.renderFragment'.
categoriesContent :: Maybe Text -> [CategoryGroup] -> [Category] -> View
categoriesContent err groups categories = do
  csrf <- askCsrf
  div_ [id_ "categories-content"] $ do
    relaxHtmlT (errorBanner err)
    relaxHtmlT (newCategoryGroupForm csrf)
    categoryGroupsTable groups
    relaxHtmlT (newCategoryForm csrf groups)
    categoriesTable groups categories
    relaxHtmlT (onboardingBanner groups categories)

-- | Shown instead of a bare, empty table the very first time Bucktracker
-- is opened (Track A Step 6) — see 'Api.View.Accounts.onboardingBanner'.
onboardingBanner :: [CategoryGroup] -> [Category] -> Html ()
onboardingBanner [] _ = p_ "No category groups yet — add one above, then add categories to it below."
onboardingBanner _ [] = p_ "No categories yet — add one below, in whichever group it belongs to."
onboardingBanner _ _  = mempty

newCategoryGroupForm :: CsrfToken -> Html ()
newCategoryGroupForm csrf =
  div_ [class_ "form-card"] $
    hxPostForm_ csrf "/category-groups" "#categories-content" $
      div_ [class_ "form-grid"] $ do
        input_ [type_ "text", name_ "name", placeholder_ "Group name"]
        button_ [type_ "submit"] "Add group"

categoryGroupsTable :: [CategoryGroup] -> View
categoryGroupsTable groups = do
  ctx <- askRenderCtx
  relaxHtmlT $
    tableWrapper "Category groups table" $
      table_ $ do
        thead_ (tr_ (mapM_ (th_ . toHtml) (["Group", "Status", ""] :: [Text])))
        tbody_ (runView ctx (mapM_ categoryGroupRow groups))

categoryGroupRow :: CategoryGroup -> View
categoryGroupRow cg = tr_ $ do
  relaxHtmlT $ do
    td_ (toHtml cg.name)
    td_ (toHtml (statusText (isArchivedGroup cg)))
  td_ (archiveToggleButton ("/category-groups/" <> idKeyText cg.id) "#categories-content" (isArchivedGroup cg) "Archive this category group?")

newCategoryForm :: CsrfToken -> [CategoryGroup] -> Html ()
newCategoryForm csrf groups =
  div_ [class_ "form-card"] $
    hxPostForm_ csrf "/categories" "#categories-content" $
      div_ [class_ "form-grid"] $ do
        input_ [type_ "text", name_ "categoryName", placeholder_ "Category name"]
        select_ [name_ "groupId"] (mapM_ groupOption (filter (not . isArchivedGroup) groups))
        button_ [type_ "submit"] "Add category"

groupOption :: CategoryGroup -> Html ()
groupOption cg = option_ [value_ (idKeyText cg.id)] (toHtml cg.name)

categoriesTable :: [CategoryGroup] -> [Category] -> View
categoriesTable groups categories = do
  ctx <- askRenderCtx
  relaxHtmlT $
    tableWrapper "Categories table" $
      table_ $ do
        thead_ (tr_ (mapM_ (th_ . toHtml) (["Category", "Group", "Status", ""] :: [Text])))
        tbody_ (runView ctx (mapM_ (categoryRow groupMap) categories))
  where
    groupMap = groupNameMap groups

categoryRow :: Map CategoryGroupId Text -> Category -> View
categoryRow groupMap cat = tr_ $ do
  relaxHtmlT $ do
    td_ (toHtml cat.name)
    td_ (toHtml (lookupNameOrDash groupMap cat.groupId))
    td_ (toHtml (statusText (isArchivedCategory cat)))
  td_ (archiveToggleButton ("/categories/" <> idKeyText cat.id) "#categories-content" (isArchivedCategory cat) "Archive this category?")

statusText :: Bool -> Text
statusText archived = if archived then "Archived" else "Active"

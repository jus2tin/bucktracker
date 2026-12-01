-- | Lucid rendering for @\/categories@ (AUDIT-28), extracted out of
-- 'Api.Categories' so that module stays HTTP translation only.
module Api.View.Categories
  ( categoriesContent
  ) where

import Data.Text (Text)
import Lucid

import Api.Html (csrfForm_, errorBanner, hxPost_, hxSwap_, hxTarget_)
import Api.Middleware (CsrfToken)
import Api.View.Common (archiveToggleButton, categoryGroupIdText, categoryIdText, tableWrapper)
import Domain.Category (Category, CategoryGroup, isArchivedCategory, isArchivedGroup)
import Domain.Types (CategoryGroupId)

-- | The page\/fragment body for @\/categories@ — see
-- 'Api.Categories.renderFragment'.
categoriesContent :: CsrfToken -> Maybe Text -> [CategoryGroup] -> [Category] -> Html ()
categoriesContent csrf err groups categories = div_ [id_ "categories-content"] $ do
  errorBanner err
  newCategoryGroupForm csrf
  categoryGroupsTable csrf groups
  newCategoryForm csrf groups
  categoriesTable csrf groups categories
  onboardingBanner groups categories

-- | Shown instead of a bare, empty table the very first time Bucktracker
-- is opened (Track A Step 6) — see 'Api.View.Accounts.onboardingBanner'.
onboardingBanner :: [CategoryGroup] -> [Category] -> Html ()
onboardingBanner [] _ = p_ "No category groups yet — add one above, then add categories to it below."
onboardingBanner _ [] = p_ "No categories yet — add one below, in whichever group it belongs to."
onboardingBanner _ _  = mempty

newCategoryGroupForm :: CsrfToken -> Html ()
newCategoryGroupForm csrf =
  csrfForm_
    csrf
    [ method_ "post"
    , action_ "/category-groups"
    , hxPost_ "/category-groups"
    , hxTarget_ "#categories-content"
    , hxSwap_ "outerHTML"
    ]
    $ div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "name", placeholder_ "Group name"]
      button_ [type_ "submit"] "Add group"

categoryGroupsTable :: CsrfToken -> [CategoryGroup] -> Html ()
categoryGroupsTable csrf groups =
  tableWrapper "Category groups table" $
    table_ $ do
      thead_ (tr_ (mapM_ (th_ . toHtml) (["Group", "Status", ""] :: [Text])))
      tbody_ (mapM_ (categoryGroupRow csrf) groups)

categoryGroupRow :: CsrfToken -> CategoryGroup -> Html ()
categoryGroupRow csrf cg = tr_ $ do
  td_ (toHtml cg.name)
  td_ (toHtml (statusText (isArchivedGroup cg)))
  td_ (archiveToggleButton csrf ("/category-groups/" <> categoryGroupIdText cg.id) "#categories-content" (isArchivedGroup cg) "Archive this category group?")

newCategoryForm :: CsrfToken -> [CategoryGroup] -> Html ()
newCategoryForm csrf groups =
  csrfForm_ csrf [method_ "post", action_ "/categories", hxPost_ "/categories", hxTarget_ "#categories-content", hxSwap_ "outerHTML"] $
    div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "categoryName", placeholder_ "Category name"]
      select_ [name_ "groupId"] (mapM_ groupOption (filter (not . isArchivedGroup) groups))
      button_ [type_ "submit"] "Add category"

groupOption :: CategoryGroup -> Html ()
groupOption cg = option_ [value_ (categoryGroupIdText cg.id)] (toHtml cg.name)

categoriesTable :: CsrfToken -> [CategoryGroup] -> [Category] -> Html ()
categoriesTable csrf groups categories =
  tableWrapper "Categories table" $
    table_ $ do
      thead_ (tr_ (mapM_ (th_ . toHtml) (["Category", "Group", "Status", ""] :: [Text])))
      tbody_ (mapM_ (categoryRow csrf groups) categories)

categoryRow :: CsrfToken -> [CategoryGroup] -> Category -> Html ()
categoryRow csrf groups cat = tr_ $ do
  td_ (toHtml cat.name)
  td_ (toHtml (groupNameFor groups cat.groupId))
  td_ (toHtml (statusText (isArchivedCategory cat)))
  td_ (archiveToggleButton csrf ("/categories/" <> categoryIdText cat.id) "#categories-content" (isArchivedCategory cat) "Archive this category?")

groupNameFor :: [CategoryGroup] -> CategoryGroupId -> Text
groupNameFor groups gid = case filter ((== gid) . (.id)) groups of
  (cg : _) -> cg.name
  []       -> "—"

statusText :: Bool -> Text
statusText archived = if archived then "Archived" else "Active"

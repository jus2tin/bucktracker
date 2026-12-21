-- | Routes and handlers for category groups and categories: keep thin,
-- HTTP translation only (CLAUDE.md "Architecture") — the real logic
-- already lives in 'Db.Category'/'Domain.Category', and all Lucid
-- rendering lives in 'Api.View.Categories' (AUDIT-28). AUDIT-45:
-- upgraded onto the same 'Api.Response.PageResponse'/'RenderHtmlPage'/
-- 'Servant.API.UVerb' pattern 'Api.Accounts'/'Api.Budget'/
-- 'Api.Transactions' already use — this page used to be the one
-- holdout still rendering every validation failure at a plain @200@
-- (never a real @422@) and, unlike every other page, without the
-- persistent Accounts Strip sidebar at all ('Api.Html.pageOrFragment',
-- never 'Api.View.Common.pageOrFragmentWithStrip').
module Api.Categories
  ( CategoriesApi
  , categoriesServer
  ) where

import Control.Monad (void)
import Data.Aeson (toJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (appErrorText)
import Api.Form (hoistMaybe, parsePositiveCategoryGroupId)
import Api.Monad (AppError (..), AppM, ConnM, askAssetManifest, askCsrfToken, db, dbE, localToday, runConnMutation, withConnEnv)
import Api.Response
  ( FlashBanner (FlashError)
  , PageOutcome
  , PageResponse (..)
  , RenderHtmlPage (..)
  , RenderMode (FullPage, HxFragment)
  , flashErrorText
  , respondOutcome
  )
import Api.V1.Dto (CategoriesResponseDto (CategoriesResponseDto), toCategoryDto, toCategoryGroupDto)
import Api.View.Categories (categoriesContent)
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Domain.Account (AccountStripItem, buildAccountsStrip)
import Domain.Category (Category, CategoryGroup)
import Domain.Error (DomainError (EmptyName))
import Domain.Types (CategoryGroupId, CategoryId, dayToYearMonth)
import Web.FormUrlEncoded (FromForm)

-- | Every mutating route's own response shape — see
-- 'Api.Budget.BudgetMutationResponse'.
type CategoryMutationResponse = UVerb 'POST '[HTML, JSON] '[WithStatus 200 (PageResponse CategoriesPageDto), WithStatus 422 (PageResponse CategoriesPageDto)]

type CategoriesApi =
  "categories" :> Get '[HTML, JSON] (PageResponse CategoriesPageDto)
    :<|> Header "HX-Request" Text :> "category-groups" :> ReqBody '[FormUrlEncoded] NewCategoryGroupForm :> CategoryMutationResponse
    :<|> Header "HX-Request" Text :> "category-groups" :> Capture "id" CategoryGroupId :> "archive" :> CategoryMutationResponse
    :<|> Header "HX-Request" Text :> "category-groups" :> Capture "id" CategoryGroupId :> "unarchive" :> CategoryMutationResponse
    :<|> Header "HX-Request" Text :> "categories" :> ReqBody '[FormUrlEncoded] NewCategoryForm :> CategoryMutationResponse
    :<|> Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "archive" :> CategoryMutationResponse
    :<|> Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "unarchive" :> CategoryMutationResponse

-- | @GET \/categories@'s own rich payload (AUDIT-45, mirrors
-- 'Api.Accounts.AccountsPageDto') — every mutation on this page
-- re-renders the exact same shape.
data CategoriesPageDto = CategoriesPageDto
  { groups     :: [CategoryGroup]
  , categories :: [Category]
  , stripItems :: [AccountStripItem]
  }

instance RenderHtmlPage CategoriesPageDto where
  pageTitle _ = "Categories"
  renderMainHtml _ flash dto = categoriesContent (flashErrorText flash) dto.groups dto.categories
  pageJson dto = toJSON (CategoriesResponseDto (map toCategoryGroupDto dto.groups) (map toCategoryDto dto.categories))

newtype NewCategoryGroupForm = NewCategoryGroupForm
  { name :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match the @name@ attributes of 'Api.View.Categories.newCategoryForm'
-- below — 'FromForm' parses by field name. ('name' is already taken by
-- 'NewCategoryGroupForm' in this module — no @DuplicateRecordFields@.)
data NewCategoryForm = NewCategoryForm
  { categoryName :: Text
  , groupId      :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

categoriesServer :: ServerT CategoriesApi AppM
categoriesServer =
  listCategoriesHandler
    :<|> createCategoryGroupHandler
    :<|> archiveCategoryGroupHandler
    :<|> unarchiveCategoryGroupHandler
    :<|> createCategoryHandler
    :<|> archiveCategoryHandler
    :<|> unarchiveCategoryHandler

listCategoriesHandler :: AppM (PageResponse CategoriesPageDto)
listCategoriesHandler = withConnEnv (renderFragment Nothing Nothing)

-- | Every mutating handler's single entry point (AUDIT-28, AUDIT-45) —
-- same shape as 'Api.Accounts.renderOutcome': an honest @422@ on a
-- failed 'Api.Monad.ActionM' pipeline, never a bare @200@ with an error
-- banner.
renderOutcome :: Maybe Text -> Either AppError () -> ConnM (PageOutcome CategoriesPageDto)
renderOutcome hx (Left err) = respondOutcome . Left =<< renderFragment hx (Just (FlashError (categoryErrorText err)))
renderOutcome hx (Right ()) = respondOutcome . Right =<< renderFragment hx Nothing

-- | "Name must not be empty." — see 'Api.Accounts.accountErrorText'
-- (same reasoning: every constructor's @kind@ argument is lower-case
-- and meant for mid-sentence use, not as this message's subject).
-- Every other 'AppError', including an 'ErrForm' or any other
-- 'Domain.Error.DomainError' constructor such as
-- 'Domain.Error.NameTooLong'\/'Domain.Error.InvalidCharacters'\/
-- 'Domain.Error.ArchivedCategoryGroup', takes 'appErrorText' as-is
-- (AUDIT-40).
categoryErrorText :: AppError -> Text
categoryErrorText (ErrDomain (EmptyName _)) = "Name must not be empty."
categoryErrorText err = appErrorText err

createCategoryGroupHandler :: Maybe Text -> NewCategoryGroupForm -> AppM (PageOutcome CategoriesPageDto)
createCategoryGroupHandler hx form = runConnMutation (renderOutcome hx) $
  void (dbE (\conn -> Db.insertCategoryGroup conn form.name))

-- | Blocks archiving a group that still has active (non-archived)
-- categories in it (DECISIONS.md §11): otherwise those categories would
-- stay reachable from the budget/spending pages while their own parent
-- group vanished from the "add category" picker, with no way back to
-- it except archiving every category individually first anyway — this
-- just makes that ordering explicit instead of a confusing dead end.
archiveCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> AppM (PageOutcome CategoriesPageDto)
archiveCategoryGroupHandler hx gid = runConnMutation (renderOutcome hx) $
  dbE (`Db.archiveCategoryGroupIfEmpty` gid)

unarchiveCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> AppM (PageOutcome CategoriesPageDto)
unarchiveCategoryGroupHandler hx gid = runConnMutation (renderOutcome hx) $
  db (`Db.unarchiveCategoryGroup` gid)

createCategoryHandler :: Maybe Text -> NewCategoryForm -> AppM (PageOutcome CategoriesPageDto)
createCategoryHandler hx form = runConnMutation (renderOutcome hx) $ do
  gid <- hoistMaybe (ErrForm "Unknown category group.") (parsePositiveCategoryGroupId form.groupId)
  void (dbE (\conn -> Db.insertCategory conn gid form.categoryName))

-- | Blocks archiving a category that still carries a non-zero balance
-- in today's local month *or any later one already on the books*
-- (DECISIONS.md §11, AUDIT-04), or that an active (unarchived)
-- recurring rule still targets (AUDIT-34) — mirrors
-- 'Api.Accounts.archiveAccountHandler'. Checking only today's month
-- would have let a category with €0 available now but, say, €400
-- already assigned next month be archived — stranding that €400, since
-- 'Api.Budget.assignHandler' then refuses to touch an archived
-- category at all. Both checks and the write itself now share one
-- 'Db.Budget.archiveCategoryIfClean' transaction (Wave 3 audit
-- follow-up), replacing what used to be a separate, unlocked balance
-- read here followed by a separately-locked recurring-rule check and
-- write. A no-op (not an error) on an unknown id, consistent with the
-- Db layer.
archiveCategoryHandler :: Maybe Text -> CategoryId -> AppM (PageOutcome CategoriesPageDto)
archiveCategoryHandler hx cid = runConnMutation (renderOutcome hx) $ do
  today <- localToday
  void (dbE (\conn -> Db.archiveCategoryIfClean conn (dayToYearMonth today) cid))

unarchiveCategoryHandler :: Maybe Text -> CategoryId -> AppM (PageOutcome CategoriesPageDto)
unarchiveCategoryHandler hx cid = runConnMutation (renderOutcome hx) $
  db (`Db.unarchiveCategory` cid)

-- | Every handler renders back through this, on the one checked-out
-- 'Db.Handle.DbConn'. AUDIT-45: now folds in 'Db.Transaction.loadAccountsSnapshot'
-- (the same one read 'Api.Settings.renderFragment' already shares) so
-- this page's own 'PageResponse' carries a real 'strip' — previously
-- always empty, since nothing here ever read an account or a
-- transaction — giving @\/categories@ the persistent Accounts Strip
-- sidebar every other primary page already has.
renderFragment :: Maybe Text -> Maybe FlashBanner -> ConnM (PageResponse CategoriesPageDto)
renderFragment hx flash = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  -- AUDIT-47: both reads now share one 'Db.Tx.ReadTx', via
  -- 'Db.Transaction.loadCategoriesPageSnapshot' (previously two
  -- separate, unsynchronized snapshots — 'Db.loadAccountsSnapshot' then
  -- 'Db.loadCategoriesSnapshot' — a concurrent write could land between).
  (settings, accounts, txs, groups, categories) <- db Db.loadCategoriesPageSnapshot
  let stripItems = buildAccountsStrip accounts txs
      mode = if hx == Just "true" then HxFragment else FullPage
  pure
    PageResponse
      { csrf
      , renderMode = mode
      , strip = stripItems
      , flash
      , settings
      , manifest
      , payload = CategoriesPageDto {groups, categories, stripItems}
      }

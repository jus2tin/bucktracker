-- | Routes and handlers for category groups and categories: keep thin,
-- HTTP translation only (CLAUDE.md "Architecture") — the real logic
-- already lives in 'Db.Category'/'Domain.Category', and all Lucid
-- rendering lives in 'Api.View.Categories' (AUDIT-28).
module Api.Categories
  ( CategoriesApi
  , categoriesServer
  ) where

import Control.Monad (void)
import Data.Text (Text)
import GHC.Generics (Generic)
import Lucid (Html)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (domainErrorText)
import Api.Form (ensure, hoistMaybe)
import Api.Html (pageOrFragment)
import Api.Monad (AppM, ConnM, askCsrfToken, db, dbE, localToday, runConnMutation, withConnEnv)
import Api.View.Categories (categoriesContent)
import qualified Db.Budget as Db
import qualified Db.Category as Db
import Domain.Error (DomainError (EmptyName))
import Domain.Parse (parseStrictInt64)
import Domain.Types (CategoryGroupId (CategoryGroupId), CategoryId, dayToYearMonth)
import Web.FormUrlEncoded (FromForm)

type CategoriesApi =
  "categories" :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "category-groups" :> ReqBody '[FormUrlEncoded] NewCategoryGroupForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "category-groups" :> Capture "id" CategoryGroupId :> "archive" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "category-groups" :> Capture "id" CategoryGroupId :> "unarchive" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "categories" :> ReqBody '[FormUrlEncoded] NewCategoryForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "archive" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "categories" :> Capture "id" CategoryId :> "unarchive" :> Post '[HTML] (Html ())

newtype NewCategoryGroupForm = NewCategoryGroupForm
  { name :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match the @name@ attributes of 'newCategoryForm'
-- below — 'FromForm' parses by field name. ('name' is already taken by
-- 'NewCategoryGroupForm' in this module — no 'DuplicateRecordFields'.)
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

listCategoriesHandler :: AppM (Html ())
listCategoriesHandler = withConnEnv (renderFragment Nothing Nothing)

-- | Every mutating handler's single entry point (AUDIT-28) — same
-- shape as 'Api.Accounts.renderOutcome'/'Api.Transactions.renderOutcome'.
renderOutcome :: Maybe Text -> Either Text () -> ConnM (Html ())
renderOutcome hx (Left msg) = renderFragment hx (Just msg)
renderOutcome hx (Right ()) = renderFragment hx Nothing

-- | "Name must not be empty." — see 'Api.Accounts.accountErrorText'
-- (same reasoning: every constructor's @kind@ argument is lower-case
-- and meant for mid-sentence use, not as this message's subject).
-- Every other constructor, including 'Domain.Error.NameTooLong'\/
-- 'Domain.Error.InvalidCharacters'\/'Domain.Error.ArchivedCategoryGroup',
-- takes 'domainErrorText' as-is.
categoryErrorText :: DomainError -> Text
categoryErrorText (EmptyName _) = "Name must not be empty."
categoryErrorText err = domainErrorText err

createCategoryGroupHandler :: Maybe Text -> NewCategoryGroupForm -> AppM (Html ())
createCategoryGroupHandler hx form = runConnMutation (renderOutcome hx) $
  void (dbE categoryErrorText (\conn -> Db.insertCategoryGroup conn (name form)))

-- | Blocks archiving a group that still has active (non-archived)
-- categories in it (DECISIONS.md §11): otherwise those categories would
-- stay reachable from the budget/spending pages while their own parent
-- group vanished from the "add category" picker, with no way back to
-- it except archiving every category individually first anyway — this
-- just makes that ordering explicit instead of a confusing dead end.
archiveCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> AppM (Html ())
archiveCategoryGroupHandler hx gid = runConnMutation (renderOutcome hx) $
  dbE categoryErrorText (`Db.archiveCategoryGroupIfEmpty` gid)

unarchiveCategoryGroupHandler :: Maybe Text -> CategoryGroupId -> AppM (Html ())
unarchiveCategoryGroupHandler hx gid = runConnMutation (renderOutcome hx) $
  db (`Db.unarchiveCategoryGroup` gid)

createCategoryHandler :: Maybe Text -> NewCategoryForm -> AppM (Html ())
createCategoryHandler hx form = runConnMutation (renderOutcome hx) $ do
  gid <- hoistMaybe "Unknown category group." (parseCategoryGroupId (groupId form))
  groups <- db Db.listCategoryGroups
  ensure "Unknown category group." (any ((== gid) . (.id)) groups)
  void (dbE categoryErrorText (\conn -> Db.insertCategory conn gid (categoryName form)))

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
archiveCategoryHandler :: Maybe Text -> CategoryId -> AppM (Html ())
archiveCategoryHandler hx cid = runConnMutation (renderOutcome hx) $ do
  today <- localToday
  void (dbE categoryErrorText (\conn -> Db.archiveCategoryIfClean conn (dayToYearMonth today) cid))

unarchiveCategoryHandler :: Maybe Text -> CategoryId -> AppM (Html ())
unarchiveCategoryHandler hx cid = runConnMutation (renderOutcome hx) $
  db (`Db.unarchiveCategory` cid)

-- | Every handler renders back through this, on the one checked-out
-- 'Db.Handle.DbConn'. A plain (non-HTMX) request gets a full page
-- back — the progressive-enhancement fallback for when HTMX didn't
-- load — an HTMX request gets just the @#categories-content@ fragment
-- it's about to swap in (hx-swap="outerHTML"); see
-- 'Api.Html.pageOrFragment'. Both reads share one read snapshot
-- ('Db.Category.loadCategoriesSnapshot', Track B §1.4).
renderFragment :: Maybe Text -> Maybe Text -> ConnM (Html ())
renderFragment hx err = do
  csrf <- askCsrfToken
  (groups, categories) <- db Db.loadCategoriesSnapshot
  pure (pageOrFragment csrf hx "Categories" (categoriesContent csrf err groups categories))

-- | Parses a decimal id out of an HTML @\<select\>@'s value, total and
-- without 'Prelude.read' (CLAUDE.md "Total functions only").
parseCategoryGroupId :: Text -> Maybe CategoryGroupId
parseCategoryGroupId t = CategoryGroupId <$> parseStrictInt64 1 maxBound t

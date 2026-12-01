-- | 'FromRow' here is an unavoidable orphan — see 'Db.Account''s
-- pragma note; same reasoning for both 'Domain.Category.CategoryGroup'
-- and 'Domain.Category.Category'.
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Category
  ( insertCategoryGroup
  , listCategoryGroups
  , getCategoryGroup
  , archiveCategoryGroup
  , archiveCategoryGroupIfEmpty
  , unarchiveCategoryGroup
  , insertCategory
  , listCategories
  , listCategoriesInGroup
  , archiveCategory
  , archiveCategoryIfNoActiveRecurringRules
  , unarchiveCategory
  ) where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple
  ( Connection
  , FromRow (..)
  , Only (Only)
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  )
import Db.Field ()
import Db.Tx (withImmediateTransactionE)
import Domain.Category
  ( Category
  , CategoryGroup
  , isArchivedCategory
  , isArchivedGroup
  , unsafeReconstructCategory
  , unsafeReconstructCategoryGroup
  )
import Domain.Error (DomainError (..))
import Domain.Types (CategoryGroupId (..), CategoryId (..))
import Domain.Validation (nonEmptyName)

instance FromRow CategoryGroup where
  fromRow = unsafeReconstructCategoryGroup <$> field <*> field <*> field

instance FromRow Category where
  fromRow = unsafeReconstructCategory <$> field <*> field <*> field <*> field

insertCategoryGroup :: Connection -> Text -> IO (Either DomainError CategoryGroup)
insertCategoryGroup conn name = case nonEmptyName "category group" name of
  Left err -> pure (Left err)
  Right validName -> do
    execute conn "INSERT INTO category_groups (name, archived_at) VALUES (?, NULL)" (Only validName)
    rowId <- lastInsertRowId conn
    pure (Right (unsafeReconstructCategoryGroup (CategoryGroupId rowId) validName Nothing))

listCategoryGroups :: Connection -> IO [CategoryGroup]
listCategoryGroups conn =
  query_ conn "SELECT id, name, archived_at FROM category_groups ORDER BY id"

getCategoryGroup :: Connection -> CategoryGroupId -> IO (Maybe CategoryGroup)
getCategoryGroup conn gid = do
  rows <- query conn "SELECT id, name, archived_at FROM category_groups WHERE id = ?" (Only gid)
  pure (listToMaybe rows)

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Account.archiveAccount'.
archiveCategoryGroup :: Connection -> CategoryGroupId -> IO ()
archiveCategoryGroup conn gid = do
  now <- getCurrentTime
  execute conn "UPDATE category_groups SET archived_at = ? WHERE id = ? AND archived_at IS NULL" (now, gid)

-- | Like 'archiveCategoryGroup', but atomically (AUDIT-22) rejects
-- archiving a group that still has active (non-archived) categories in
-- it (DECISIONS.md §11): otherwise those categories would stay
-- reachable from the budget/spending pages while their own parent
-- group vanished from the "add category" picker, with no way back to
-- it except archiving every category individually first anyway. The
-- read and the write both run inside one 'withImmediateTransactionE'
-- — 'Api.Categories.archiveCategoryGroupHandler' used to run this same
-- check and write as two separate, unlocked pool checkouts, leaving a
-- window for a category inserted/unarchived in between to be silently
-- orphaned under an archived group. A no-op (not an error) on an
-- unknown id, consistent with 'archiveCategoryGroup'.
archiveCategoryGroupIfEmpty :: Connection -> CategoryGroupId -> IO (Either DomainError ())
archiveCategoryGroupIfEmpty conn gid = withImmediateTransactionE conn $ do
  categories <- liftIO (listCategoriesInGroup conn gid)
  if not (all isArchivedCategory categories)
    then throwError CategoryGroupHasActiveCategories
    else liftIO (archiveCategoryGroup conn gid)

-- | The undo for 'archiveCategoryGroup' — see 'Db.Account.unarchiveAccount'.
unarchiveCategoryGroup :: Connection -> CategoryGroupId -> IO ()
unarchiveCategoryGroup conn gid =
  execute conn "UPDATE category_groups SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL" (Only gid)

-- | Rejects a category aimed at a missing or already-archived group
-- (both as 'Domain.Error.ArchivedCategoryGroup' — the Api layer's own
-- pre-check against its fetched group list already distinguishes
-- "unknown" from "archived" for the user-facing message) before it's
-- ever persisted — an archived group is meant to be a dead end for new
-- children (Track A Step 6). The existence/archived check and the
-- insert itself both run inside one 'withImmediateTransactionE'
-- (AUDIT-22): otherwise a concurrent archive of @gid@ could land in
-- the narrow window between a separate check and this insert.
insertCategory :: Connection -> CategoryGroupId -> Text -> IO (Either DomainError Category)
insertCategory conn gid name = case nonEmptyName "category" name of
  Left err -> pure (Left err)
  Right validName -> withImmediateTransactionE conn $ do
    maybeGroup <- liftIO (getCategoryGroup conn gid)
    case maybeGroup of
      Nothing -> throwError ArchivedCategoryGroup
      Just grp | isArchivedGroup grp -> throwError ArchivedCategoryGroup
      Just _ -> liftIO $ do
        execute
          conn
          "INSERT INTO categories (group_id, name, archived_at) VALUES (?, ?, NULL)"
          (gid, validName)
        rowId <- lastInsertRowId conn
        pure (unsafeReconstructCategory (CategoryId rowId) gid validName Nothing)

listCategories :: Connection -> IO [Category]
listCategories conn =
  query_ conn "SELECT id, group_id, name, archived_at FROM categories ORDER BY id"

listCategoriesInGroup :: Connection -> CategoryGroupId -> IO [Category]
listCategoriesInGroup conn gid =
  query
    conn
    "SELECT id, group_id, name, archived_at FROM categories WHERE group_id = ? ORDER BY id"
    (Only gid)

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Account.archiveAccount'.
archiveCategory :: Connection -> CategoryId -> IO ()
archiveCategory conn cid = do
  now <- getCurrentTime
  execute conn "UPDATE categories SET archived_at = ? WHERE id = ? AND archived_at IS NULL" (now, cid)

-- | 'True' iff any active (unarchived) 'Domain.Recurring.RecurringRule'
-- targets @cid@ — a raw query against @recurring_rules@ rather than a
-- call into 'Db.Recurring' (which already imports this module for
-- 'listCategories', so the reverse import would be a cycle); mirrors
-- 'Db.Recurring.isActiveCategory''s own choice to query the other
-- module's table directly instead of importing it.
hasActiveRecurringRules :: Connection -> CategoryId -> IO Bool
hasActiveRecurringRules conn cid = do
  rows <- query conn "SELECT 1 FROM recurring_rules WHERE target_category_id = ? AND archived_at IS NULL LIMIT 1" (Only cid)
  pure (not (null (rows :: [Only Int])))

-- | Atomic form (AUDIT-34) of 'Api.Categories.archiveCategoryHandler''s
-- active-recurring-rule guard — mirrors 'archiveCategoryGroupIfEmpty':
-- the check and the write share one 'withImmediateTransactionE', so a
-- rule inserted\/unarchived onto @cid@ in between can't land in an
-- unlocked gap. Without this, 'Domain.Recurring.computeFundingPlan'
-- already excludes a rule targeting an archived category from "Fund
-- All Recurring", so archiving @cid@ out from under a still-active rule
-- would leave @\/recurring@ counting that rule as
-- 'Domain.Recurring.StatusDue' forever, with no button that clears it.
-- A no-op ('Right ()') on an unknown id, consistent with
-- 'archiveCategory' itself.
archiveCategoryIfNoActiveRecurringRules :: Connection -> CategoryId -> IO (Either DomainError ())
archiveCategoryIfNoActiveRecurringRules conn cid = withImmediateTransactionE conn $ do
  active <- liftIO (hasActiveRecurringRules conn cid)
  if active
    then throwError CategoryHasActiveRecurringRules
    else liftIO (archiveCategory conn cid)

-- | The undo for 'archiveCategory' — see 'Db.Account.unarchiveAccount'.
unarchiveCategory :: Connection -> CategoryId -> IO ()
unarchiveCategory conn cid =
  execute conn "UPDATE categories SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL" (Only cid)

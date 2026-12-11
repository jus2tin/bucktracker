-- | 'FromRow' here is an unavoidable orphan — see 'Db.Account''s
-- pragma note; same reasoning for both 'Domain.Category.CategoryGroup'
-- and 'Domain.Category.Category'.
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Category
  ( insertCategoryGroup
  , listCategoryGroups
  , listCategoryGroupsTx
  , getCategoryGroup
  , getCategoryGroupTx
  , archiveCategoryGroup
  , archiveCategoryGroupIfEmpty
  , unarchiveCategoryGroup
  , renameCategoryGroup
  , reorderCategoryGroup
  , insertCategoryGroupTx
  , insertCategory
  , insertCategoryTx
  , listCategories
  , listCategoriesTx
  , listCategoriesInGroup
  , archiveCategory
  , hasActiveRecurringRules
  , unarchiveCategory
  , renameCategory
  , reorderCategory
  , setCategoryRolloverPolicy
  , loadCategoriesSnapshot
  , insertCategoryGroupWithId
  , insertCategoryWithId
  ) where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.List (findIndex)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Database.SQLite.Simple
  ( Connection
  , FromRow (..)
  , Only (Only)
  , Query
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  , (:.) (..)
  )
import Database.SQLite.Simple.ToField (ToField)
import Db.Field ()
import Db.Handle (DbConn, unwrapDbConn, wrapDbConn)
import Db.Sql (archiveById, queryRead, queryRead_, unarchiveById)
import Db.Tx (ReadTx, WriteTx, withImmediateTransaction, withImmediateTransactionE, withReadTx, writeTxConn)
import Domain.Category
  ( Category
  , CategoryFields (..)
  , CategoryGroup
  , CategoryGroupFields (..)
  , ReorderDirection (MoveDown, MoveUp)
  , isArchivedCategory
  , isArchivedGroup
  , unsafeReconstructCategory
  , unsafeReconstructCategoryGroup
  )
import Domain.Error (DomainError (..))
import Domain.Settings (OverspendPolicy, SurplusPolicy, mkSurplusPolicy, overspendPolicyToText, surplusPolicyCap, surplusPolicyTag)
import Domain.Types (CategoryGroupId (..), CategoryId (..), cents)
import Domain.Validation (nonEmptyName)

instance FromRow CategoryGroup where
  fromRow =
    fmap unsafeReconstructCategoryGroup
      (CategoryGroupFields <$> field <*> field <*> field <*> field)

instance FromRow Category where
  fromRow = do
    cid <- field
    gid <- field
    name <- field
    archivedAt <- field
    sortOrder <- field
    overspendOverride <- field
    surplusTag <- field
    surplusCap <- field
    pure $ unsafeReconstructCategory CategoryFields
      { id = cid
      , groupId = gid
      , name = name
      , archivedAt = archivedAt
      , sortOrder = sortOrder
      , overspendOverride = overspendOverride
      , surplusOverride = resolveSurplusOverride surplusTag surplusCap
      }

-- | Assembles a category's own 'SurplusPolicy' override from its raw
-- @(surplus_policy, surplus_cap_cents)@ column pair, re-validating via
-- 'mkSurplusPolicy' on the way back out of storage (same defense-in-
-- depth stance as 'Db.Settings.assembleUserSettings'): a @NULL@ tag
-- means no override at all, and a tag/cap pair migration
-- @0010_category_rollover_policies.sql@'s own trigger already rules out
-- falls back to "no override" rather than failing the whole row read.
resolveSurplusOverride :: Maybe Text -> Maybe Int64 -> Maybe SurplusPolicy
resolveSurplusOverride Nothing _ = Nothing
resolveSurplusOverride (Just tag) mCapRaw = either (const Nothing) Just (mkSurplusPolicy tag (cents <$> mCapRaw))

-- | The 'sortOrder' a freshly-inserted 'CategoryGroup' gets: one more
-- than the current max among every group (archived or not — an
-- archived group's old slot in the ordering isn't recycled), so a new
-- group always appends at the bottom instead of colliding with the
-- backfilled default of @0@ (migrations/0006_ux_ordering_and_reconciled_at.sql).
nextCategoryGroupSortOrder :: Connection -> IO Int
nextCategoryGroupSortOrder conn = do
  rows <- query_ conn "SELECT COALESCE(MAX(sort_order), 0) + 1 FROM category_groups"
  pure (case rows of
    [Only n] -> n
    _        -> 1)

-- | Like 'nextCategoryGroupSortOrder', but scoped to one group — a
-- category's display order only has to make sense among its own
-- siblings.
nextCategorySortOrder :: Connection -> CategoryGroupId -> IO Int
nextCategorySortOrder conn gid = do
  rows <- query conn "SELECT COALESCE(MAX(sort_order), 0) + 1 FROM categories WHERE group_id = ?" (Only gid)
  pure (case rows of
    [Only n] -> n
    _        -> 1)

insertCategoryGroup :: DbConn -> Text -> IO (Either DomainError CategoryGroup)
insertCategoryGroup dbConn name = withImmediateTransaction conn (insertCategoryGroupConn conn name)
  where
    conn = unwrapDbConn dbConn

insertCategoryGroupConn :: Connection -> Text -> IO (Either DomainError CategoryGroup)
insertCategoryGroupConn conn name = case nonEmptyName "category group" name of
  Left err -> pure (Left err)
  Right validName -> do
    sortOrder <- nextCategoryGroupSortOrder conn
    execute conn "INSERT INTO category_groups (name, archived_at, sort_order) VALUES (?, NULL, ?)" (validName, sortOrder)
    rowId <- lastInsertRowId conn
    pure $ Right $ unsafeReconstructCategoryGroup CategoryGroupFields
      { id = CategoryGroupId rowId
      , name = validName
      , archivedAt = Nothing
      , sortOrder = sortOrder
      }

-- | Like 'insertCategoryGroup', but inside a caller's own already-open
-- 'Db.Tx.WriteTx' (AUDIT-39) — for 'Db.Account.ensureCreditCardPaymentCategory',
-- which must run this as part of a larger write already holding the
-- lock, rather than opening a second, nested transaction.
insertCategoryGroupTx :: WriteTx -> Text -> IO (Either DomainError CategoryGroup)
insertCategoryGroupTx tx = insertCategoryGroupConn (writeTxConn tx)

listCategoryGroups :: DbConn -> IO [CategoryGroup]
listCategoryGroups dbConn =
  query_ (unwrapDbConn dbConn) "SELECT id, name, archived_at, sort_order FROM category_groups ORDER BY sort_order, id"

-- | Like 'listCategoryGroups', but for a caller that already holds an
-- open 'Db.Tx.ReadTx' and needs this read on that *exact* snapshot
-- (AUDIT-39) — mirrors 'Db.Assignment.listAllAssignmentsTx'.
listCategoryGroupsTx :: ReadTx -> IO [CategoryGroup]
listCategoryGroupsTx tx = queryRead_ tx "SELECT id, name, archived_at, sort_order FROM category_groups ORDER BY sort_order, id"

getCategoryGroup :: DbConn -> CategoryGroupId -> IO (Maybe CategoryGroup)
getCategoryGroup dbConn gid = do
  rows <- query (unwrapDbConn dbConn) "SELECT id, name, archived_at, sort_order FROM category_groups WHERE id = ?" (Only gid)
  pure (listToMaybe rows)

-- | Like 'getCategoryGroup', scoped to an open 'Db.Tx.ReadTx' (AUDIT-39).
getCategoryGroupTx :: ReadTx -> CategoryGroupId -> IO (Maybe CategoryGroup)
getCategoryGroupTx tx gid = do
  rows <- queryRead tx "SELECT id, name, archived_at, sort_order FROM category_groups WHERE id = ?" (Only gid)
  pure (listToMaybe rows)

-- | Renames a category group in place, validated the same way
-- 'insertCategoryGroup' validates a new one — a no-op (not an error) on
-- an unknown id, consistent with 'archiveCategoryGroup'.
renameCategoryGroup :: DbConn -> CategoryGroupId -> Text -> IO (Either DomainError ())
renameCategoryGroup dbConn gid name = case nonEmptyName "category group" name of
  Left err -> pure (Left err)
  Right validName -> do
    execute (unwrapDbConn dbConn) "UPDATE category_groups SET name = ? WHERE id = ?" (validName, gid)
    pure (Right ())

-- | Swaps @sort_order@ between @gid@ and its nearest *active* sibling in
-- @dir@'s direction (Track UX Step UX-1\/UX1-01), atomically so a
-- concurrent reorder can never see the two groups momentarily sharing
-- the same @sort_order@. Archived rows are excluded from the sibling
-- search (@\/budget@ hides them from Step UX-3 onward, so a one-click
-- move should jump straight to the next *visible* sibling instead of
-- silently swapping with an invisible archived one in between) — this
-- also makes reordering an already-archived @gid@ a clean no-op
-- ('findIndex' simply never finds it), and @sort_order@ stays strictly
-- unique throughout. A no-op — not an error — otherwise unknown id, or
-- one already first ('MoveUp') \/ last ('MoveDown') among the active
-- rows.
reorderCategoryGroup :: DbConn -> CategoryGroupId -> ReorderDirection -> IO ()
reorderCategoryGroup dbConn gid dir = withImmediateTransaction conn $ do
  rows <-
    query_ conn "SELECT id, sort_order FROM category_groups WHERE archived_at IS NULL ORDER BY sort_order, id"
      :: IO [(CategoryGroupId, Int)]
  swapSortOrder conn "UPDATE category_groups SET sort_order = ? WHERE id = ?" dir gid rows
  where
    conn = unwrapDbConn dbConn

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Account.archiveAccount'.
archiveCategoryGroup :: DbConn -> CategoryGroupId -> IO ()
archiveCategoryGroup dbConn =
  archiveById (unwrapDbConn dbConn) "UPDATE category_groups SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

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
archiveCategoryGroupIfEmpty :: DbConn -> CategoryGroupId -> IO (Either DomainError ())
archiveCategoryGroupIfEmpty dbConn gid = withImmediateTransactionE (unwrapDbConn dbConn) $ do
  categories <- liftIO (listCategoriesInGroup dbConn gid)
  if not (all isArchivedCategory categories)
    then throwError CategoryGroupHasActiveCategories
    else liftIO (archiveCategoryGroup dbConn gid)

-- | The undo for 'archiveCategoryGroup' — see 'Db.Account.unarchiveAccount'.
unarchiveCategoryGroup :: DbConn -> CategoryGroupId -> IO ()
unarchiveCategoryGroup dbConn =
  unarchiveById (unwrapDbConn dbConn) "UPDATE category_groups SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL"

-- | Rejects a category aimed at a missing or already-archived group
-- (both as 'Domain.Error.ArchivedCategoryGroup' — the Api layer's own
-- pre-check against its fetched group list already distinguishes
-- "unknown" from "archived" for the user-facing message) before it's
-- ever persisted — an archived group is meant to be a dead end for new
-- children (Track A Step 6). The existence/archived check and the
-- insert itself both run inside one 'withImmediateTransactionE'
-- (AUDIT-22): otherwise a concurrent archive of @gid@ could land in
-- the narrow window between a separate check and this insert.
insertCategory :: DbConn -> CategoryGroupId -> Text -> IO (Either DomainError Category)
insertCategory dbConn gid name = withImmediateTransaction conn (insertCategoryConn conn gid name)
  where
    conn = unwrapDbConn dbConn

insertCategoryConn :: Connection -> CategoryGroupId -> Text -> IO (Either DomainError Category)
insertCategoryConn conn gid name = case nonEmptyName "category" name of
  Left err -> pure (Left err)
  Right validName -> do
    maybeGroup <- getCategoryGroup (wrapDbConn conn) gid
    case maybeGroup of
      Nothing -> pure (Left (UnknownCategoryGroupId gid))
      Just grp | isArchivedGroup grp -> pure (Left ArchivedCategoryGroup)
      Just _ -> do
        sortOrder <- nextCategorySortOrder conn gid
        execute
          conn
          "INSERT INTO categories (group_id, name, archived_at, sort_order) VALUES (?, ?, NULL, ?)"
          (gid, validName, sortOrder)
        rowId <- lastInsertRowId conn
        pure $ Right $ unsafeReconstructCategory CategoryFields
          { id = CategoryId rowId
          , groupId = gid
          , name = validName
          , archivedAt = Nothing
          , sortOrder = sortOrder
          , overspendOverride = Nothing
          , surplusOverride = Nothing
          }

-- | Like 'insertCategory', but inside a caller's own already-open
-- 'Db.Tx.WriteTx' (AUDIT-39) — for 'Db.Account.ensureCreditCardPaymentCategory'.
insertCategoryTx :: WriteTx -> CategoryGroupId -> Text -> IO (Either DomainError Category)
insertCategoryTx tx = insertCategoryConn (writeTxConn tx)

listCategories :: DbConn -> IO [Category]
listCategories dbConn =
  query_
    (unwrapDbConn dbConn)
    "SELECT id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents \
      \FROM categories ORDER BY sort_order, id"

-- | Like 'listCategories', but for a caller that already holds an open
-- 'Db.Tx.ReadTx' (AUDIT-39) — mirrors 'listCategoryGroupsTx'.
listCategoriesTx :: ReadTx -> IO [Category]
listCategoriesTx tx =
  queryRead_
    tx
    "SELECT id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents \
      \FROM categories ORDER BY sort_order, id"

listCategoriesInGroup :: DbConn -> CategoryGroupId -> IO [Category]
listCategoriesInGroup dbConn gid =
  query
    (unwrapDbConn dbConn)
    "SELECT id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents \
      \FROM categories WHERE group_id = ? ORDER BY sort_order, id"
    (Only gid)

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Account.archiveAccount'.
archiveCategory :: DbConn -> CategoryId -> IO ()
archiveCategory dbConn =
  archiveById (unwrapDbConn dbConn) "UPDATE categories SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

-- | Renames a category in place — see 'renameCategoryGroup'.
renameCategory :: DbConn -> CategoryId -> Text -> IO (Either DomainError ())
renameCategory dbConn cid name = case nonEmptyName "category" name of
  Left err -> pure (Left err)
  Right validName -> do
    execute (unwrapDbConn dbConn) "UPDATE categories SET name = ? WHERE id = ?" (validName, cid)
    pure (Right ())

-- | Sets (or clears, with both arguments 'Nothing') @cid@'s own Step
-- SET-2 rollover policy override — both arguments are already fully
-- validated by the time this is called ('Api.Budget.categoryPolicyHandler'
-- resolves each via 'Domain.Settings.mkSurplusPolicy'\/
-- 'Domain.Settings.overspendPolicyFromText' first), so this is a plain
-- write, same as 'renameCategory' once its own name validation is out
-- of the way. A no-op on an unknown id, consistent with every other
-- single-row update in this module.
setCategoryRolloverPolicy :: DbConn -> CategoryId -> Maybe OverspendPolicy -> Maybe SurplusPolicy -> IO ()
setCategoryRolloverPolicy dbConn cid overspendOverride surplusOverride =
  execute
    (unwrapDbConn dbConn)
    "UPDATE categories SET overspend_policy = ?, surplus_policy = ?, surplus_cap_cents = ? WHERE id = ?"
    (overspendOverride, surplusPolicyTag <$> surplusOverride, surplusOverride >>= surplusPolicyCap, cid)

-- | Swaps @sort_order@ between @cid@ and its nearest *active* sibling
-- *within the same group* in @dir@'s direction — see
-- 'reorderCategoryGroup' for why archived siblings (and an archived
-- @cid@ itself) are excluded from the search. A no-op on an unknown id
-- (including one with no group, which can't actually occur given
-- 'insertCategory''s own 'ArchivedCategoryGroup' guard, but 'findIndex'
-- below already handles it as "not found" rather than needing a
-- separate case).
reorderCategory :: DbConn -> CategoryId -> ReorderDirection -> IO ()
reorderCategory dbConn cid dir = withImmediateTransaction conn $ do
  maybeGroupId <- categoryGroupIdOf conn cid
  case maybeGroupId of
    Nothing -> pure ()
    Just gid -> do
      rows <-
        query
          conn
          "SELECT id, sort_order FROM categories WHERE group_id = ? AND archived_at IS NULL ORDER BY sort_order, id"
          (Only gid)
          :: IO [(CategoryId, Int)]
      swapSortOrder conn "UPDATE categories SET sort_order = ? WHERE id = ?" dir cid rows
  where
    conn = unwrapDbConn dbConn

categoryGroupIdOf :: Connection -> CategoryId -> IO (Maybe CategoryGroupId)
categoryGroupIdOf conn cid = do
  rows <- query conn "SELECT group_id FROM categories WHERE id = ?" (Only cid)
  pure (listToMaybe [gid | Only gid <- rows])

-- | 'True' iff any active (unarchived) 'Domain.Recurring.RecurringRule'
-- targets @cid@ — a raw query against @recurring_rules@ rather than a
-- call into 'Db.Recurring' (which already imports this module for
-- 'listCategories', so the reverse import would be a cycle); mirrors
-- 'Db.Recurring.isActiveCategory''s own choice to query the other
-- module's table directly instead of importing it.
hasActiveRecurringRules :: DbConn -> CategoryId -> IO Bool
hasActiveRecurringRules dbConn cid = do
  rows <- query (unwrapDbConn dbConn) "SELECT 1 FROM recurring_rules WHERE target_category_id = ? AND archived_at IS NULL LIMIT 1" (Only cid)
  pure (not (null (rows :: [Only Int])))

-- | The undo for 'archiveCategory' — see 'Db.Account.unarchiveAccount'.
unarchiveCategory :: DbConn -> CategoryId -> IO ()
unarchiveCategory dbConn =
  unarchiveById (unwrapDbConn dbConn) "UPDATE categories SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL"

-- | 'Api.Categories''s one read-snapshot (DECOUPLE-01): both lists on
-- one consistent point-in-time view of the ledger, instead of two
-- separate, unsynchronized pool checkouts.
loadCategoriesSnapshot :: DbConn -> IO ([CategoryGroup], [Category])
loadCategoriesSnapshot dbConn = withReadTx (unwrapDbConn dbConn) $ \tx -> do
  groups <- listCategoryGroupsTx tx
  categories <- listCategoriesTx tx
  pure (groups, categories)

-- | Inserts @cg@ with its *own already-known* id, instead of letting
-- SQLite allocate a fresh one (AUDIT-40) — the one insert site
-- 'Db.Archive.insertVerifiedLedger' shares for @category_groups@ when
-- restoring a portable archive, so there is exactly one place this
-- table's column list is ever spelled out (Track 8 @schema-squash-v1@).
insertCategoryGroupWithId :: WriteTx -> CategoryGroup -> IO ()
insertCategoryGroupWithId tx cg =
  execute
    (writeTxConn tx)
    "INSERT INTO category_groups (id, name, archived_at, sort_order) VALUES (?, ?, ?, ?)"
    (cg.id, cg.name, cg.archivedAt, cg.sortOrder)

-- | Like 'insertCategoryGroupWithId', for @categories@ (AUDIT-40).
insertCategoryWithId :: WriteTx -> Category -> IO ()
insertCategoryWithId tx cat =
  execute
    (writeTxConn tx)
    "INSERT INTO categories \
      \(id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
    ( (cat.id, cat.groupId, cat.name, cat.archivedAt, cat.sortOrder)
        :. ( fmap overspendPolicyToText cat.overspendOverride
           , fmap surplusPolicyTag cat.surplusOverride
           , cat.surplusOverride >>= surplusPolicyCap
           )
    )

-- | Shared by 'reorderCategoryGroup'\/'reorderCategory': finds @targetId@
-- in the already-@sort_order, id@-ordered @rows@ and, if it has a
-- neighbor in @dir@'s direction, swaps their @sort_order@ values via
-- @updateSql@ (an @UPDATE ... SET sort_order = ? WHERE id = ?@ for
-- whichever table the caller is reordering). A no-op — not an error —
-- when @targetId@ isn't in @rows@ at all, or is already first
-- ('MoveUp') \/ last ('MoveDown').
swapSortOrder :: (Eq idType, ToField idType) => Connection -> Query -> ReorderDirection -> idType -> [(idType, Int)] -> IO ()
swapSortOrder conn updateSql dir targetId rows = case siblingToSwap dir targetId rows of
  Nothing -> pure ()
  Just ((tid, tOrder), (nid, nOrder)) -> do
    execute conn updateSql (nOrder, tid)
    execute conn updateSql (tOrder, nid)
  where
    siblingToSwap d t rs = do
      idx <- findIndex ((== t) . fst) rs
      target <- rowAt idx rs
      sibling <- rowAt (neighborIndex d idx) rs
      pure (target, sibling)
    neighborIndex MoveUp idx = idx - 1
    neighborIndex MoveDown idx = idx + 1
    rowAt idx xs
      | idx < 0 = Nothing
      | otherwise = case drop idx xs of
          (x : _) -> Just x
          []      -> Nothing

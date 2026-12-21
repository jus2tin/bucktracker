-- AUDIT-47: no longer re-exports the raw, guard-bypassing
-- 'Db.Category.Internal.archiveCategoryGroup'\/'Db.Category.Internal.archiveCategory' — a
-- caller outside "Db.*" may now only reach the atomic, invariant-
-- checked 'archiveCategoryGroupIfEmpty' (and, in "Db.Budget",
-- 'Db.Budget.archiveCategoryIfClean').
module Db.Category
  ( insertCategoryGroup
  , listCategoryGroups
  , listCategoryGroupsTx
  , getCategoryGroup
  , getCategoryGroupTx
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
  , hasActiveRecurringRules
  , hasActiveRecurringRulesTx
  , unarchiveCategory
  , renameCategory
  , reorderCategory
  , setCategoryRolloverPolicy
  , loadCategoriesSnapshot
  , loadCategoriesSnapshotTx
  , insertCategoryGroupWithId
  , insertCategoryWithId
  ) where

import Control.Exception (throwIO)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.List (findIndex)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (FromRow (..), Only (Only), Query, field, (:.) (..))
import Database.SQLite.Simple.ToField (ToField)
import qualified Db.Error as DbErr
import Db.Field ()
import Db.Handle (DbConn)
import Db.Sql (archiveByIdWrite, executeWrite, lastInsertRowIdWrite, queryExistsRead, queryRead, queryRead_, sqlExecute, sqlQuery, sqlQuery_, unarchiveById)
import Db.Tx (ReadTx, WriteTx, withReadTx, withWriteTx, withWriteTxE, writeAsRead)
import Domain.Category
  ( Category
  , CategoryGroup
  , GroupRole
  , ReorderDirection (MoveDown, MoveUp)
  , inferGroupRoleFromName
  , isArchivedCategory
  , isArchivedGroup
  )
import Domain.Error (DomainError (..))
import Domain.Id (idKeyInt64, mkPositiveId)
import Domain.Internal.Reconstruct
  ( CategoryFields (..)
  , CategoryGroupFields (..)
  , unsafeReconstructCategory
  , unsafeReconstructCategoryGroup
  )
import Domain.Settings (OverspendPolicy, SurplusPolicy, mkSurplusPolicy, overspendPolicyToText, surplusPolicyCap, surplusPolicyTag)
import Domain.Types (CategoryGroupId, CategoryId, cents)
import Domain.Validation (nonEmptyName)

-- | Plain row shape of the @category_groups@ table (AUDIT-45: replaces
-- an orphan @FromRow CategoryGroup@ instance — mirrors 'Db.Assignment.RawAssignmentRow':
-- no invariant of its own to re-validate, so 'toCategoryGroup' below is
-- a plain relabeling). @is_savings_group@ (AUDIT-46) decodes straight
-- via its own 'Db.Field.FromField' @GroupRole@ instance.
data RawCategoryGroupRow = RawCategoryGroupRow CategoryGroupId Text (Maybe UTCTime) Int GroupRole

instance FromRow RawCategoryGroupRow where
  fromRow = RawCategoryGroupRow <$> field <*> field <*> field <*> field <*> field

toCategoryGroup :: RawCategoryGroupRow -> CategoryGroup
toCategoryGroup (RawCategoryGroupRow cgid name' archivedAt' sortOrder' role') =
  unsafeReconstructCategoryGroup
    CategoryGroupFields {id = cgid, name = name', archivedAt = archivedAt', sortOrder = sortOrder', role = role'}

-- | Plain row shape of the @categories@ table, before 'assembleCategory'
-- seals @surplus_policy@\/@surplus_cap_cents@ into a real
-- 'SurplusPolicy' override (AUDIT-45: replaces an orphan @FromRow
-- Category@ instance).
data RawCategoryRow = RawCategoryRow
  { rawId :: CategoryId
  , rawGroupId :: CategoryGroupId
  , rawName :: Text
  , rawArchivedAt :: Maybe UTCTime
  , rawSortOrder :: Int
  , rawOverspendOverride :: Maybe OverspendPolicy
  , rawSurplusTag :: Maybe Text
  , rawSurplusCap :: Maybe Int64
  }

instance FromRow RawCategoryRow where
  fromRow =
    RawCategoryRow
      <$> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field

-- | Seals a 'RawCategoryRow' into a real 'Category' — only ever throws
-- 'Db.Error.CorruptDatabaseRow' if @(surplus_policy, surplus_cap_cents)@
-- fails 'Domain.Settings.mkSurplusPolicy' re-validation (AUDIT-45: this used to
-- silently fall back to "no override" instead).
assembleCategory :: RawCategoryRow -> IO Category
assembleCategory raw = do
  surplusOverride <- resolveSurplusOverride raw.rawId raw.rawSurplusTag raw.rawSurplusCap
  pure $
    unsafeReconstructCategory
      CategoryFields
        { id = raw.rawId
        , groupId = raw.rawGroupId
        , name = raw.rawName
        , archivedAt = raw.rawArchivedAt
        , sortOrder = raw.rawSortOrder
        , overspendOverride = raw.rawOverspendOverride
        , surplusOverride = surplusOverride
        }

-- | Assembles a category's own 'SurplusPolicy' override from its raw
-- @(surplus_policy, surplus_cap_cents)@ column pair, re-validating via
-- 'Domain.Settings.mkSurplusPolicy' on the way back out of storage (same defense-in-
-- depth stance as 'Db.Settings.assembleUserSettings'): a @NULL@ tag
-- with a @NULL@ cap means no override at all; a @NULL@ tag with a
-- non-@NULL@ cap is itself corrupt (AUDIT-45-F2: this used to silently
-- discard that orphaned cap and report "no override" instead of
-- throwing — violates migration @0001_initial.sql@'s own coupled
-- @CHECK (surplus_policy IS NULL) = (surplus_cap_cents IS NULL)@); any
-- other tag/cap pair that pairing's own @CHECK@ should already rule
-- out instead throws 'Db.Error.CorruptDatabaseRow' via 'Domain.Settings.mkSurplusPolicy'
-- re-validation below.
resolveSurplusOverride :: CategoryId -> Maybe Text -> Maybe Int64 -> IO (Maybe SurplusPolicy)
resolveSurplusOverride _ Nothing Nothing = pure Nothing
resolveSurplusOverride cid Nothing (Just _) =
  throwIO (DbErr.CorruptDatabaseRow "categories" (Just (idKeyInt64 cid)) "surplus_policy/surplus_cap_cents")
resolveSurplusOverride cid (Just tag) mCapRaw =
  Just
    <$> DbErr.requireRight
      "categories"
      (Just (idKeyInt64 cid))
      "surplus_policy/surplus_cap_cents"
      (mkSurplusPolicy tag (cents <$> mCapRaw))

-- | The 'sortOrder' a freshly-inserted 'CategoryGroup' gets: one more
-- than the current max among every group (archived or not — an
-- archived group's old slot in the ordering isn't recycled), so a new
-- group always appends at the bottom instead of colliding with the
-- backfilled default of @0@ (migrations/0006_ux_ordering_and_reconciled_at.sql).
nextCategoryGroupSortOrder :: ReadTx -> IO Int
nextCategoryGroupSortOrder tx = do
  rows <- queryRead_ tx "SELECT COALESCE(MAX(sort_order), 0) + 1 FROM category_groups"
  pure (case rows of
    [Only n] -> n
    _        -> 1)

-- | Like 'nextCategoryGroupSortOrder', but scoped to one group — a
-- category's display order only has to make sense among its own
-- siblings.
nextCategorySortOrder :: ReadTx -> CategoryGroupId -> IO Int
nextCategorySortOrder tx gid = do
  rows <- queryRead tx "SELECT COALESCE(MAX(sort_order), 0) + 1 FROM categories WHERE group_id = ?" (Only gid)
  pure (case rows of
    [Only n] -> n
    _        -> 1)

insertCategoryGroup :: DbConn -> Text -> IO (Either DomainError CategoryGroup)
insertCategoryGroup conn name = withWriteTx conn (`insertCategoryGroupConn` name)

insertCategoryGroupConn :: WriteTx -> Text -> IO (Either DomainError CategoryGroup)
insertCategoryGroupConn tx name = case nonEmptyName "category group" name of
  Left err -> pure (Left err)
  Right validName -> do
    sortOrder <- nextCategoryGroupSortOrder (writeAsRead tx)
    let role = inferGroupRoleFromName validName
    executeWrite
      tx
      "INSERT INTO category_groups (name, archived_at, sort_order, is_savings_group) VALUES (?, NULL, ?, ?)"
      (validName, sortOrder, role)
    rowId <- lastInsertRowIdWrite tx
    cgid <- DbErr.requireJust "category_groups" (Just rowId) "id" (mkPositiveId rowId)
    pure $ Right $ unsafeReconstructCategoryGroup CategoryGroupFields
      { id = cgid
      , name = validName
      , archivedAt = Nothing
      , sortOrder = sortOrder
      , role = role
      }

-- | Like 'insertCategoryGroup', but inside a caller's own already-open
-- 'Db.Tx.WriteTx' (AUDIT-39) — for 'Db.Account.ensureCreditCardPaymentCategory',
-- which must run this as part of a larger write already holding the
-- lock, rather than opening a second, nested transaction.
insertCategoryGroupTx :: WriteTx -> Text -> IO (Either DomainError CategoryGroup)
insertCategoryGroupTx = insertCategoryGroupConn

listCategoryGroups :: DbConn -> IO [CategoryGroup]
listCategoryGroups dbConn =
  map toCategoryGroup
    <$> sqlQuery_ dbConn "SELECT id, name, archived_at, sort_order, is_savings_group FROM category_groups ORDER BY sort_order, id"

-- | Like 'listCategoryGroups', but for a caller that already holds an
-- open 'Db.Tx.ReadTx' and needs this read on that *exact* snapshot
-- (AUDIT-39) — mirrors 'Db.Assignment.listAllAssignmentsTx'.
listCategoryGroupsTx :: ReadTx -> IO [CategoryGroup]
listCategoryGroupsTx tx =
  map toCategoryGroup
    <$> queryRead_ tx "SELECT id, name, archived_at, sort_order, is_savings_group FROM category_groups ORDER BY sort_order, id"

getCategoryGroup :: DbConn -> CategoryGroupId -> IO (Maybe CategoryGroup)
getCategoryGroup dbConn gid = do
  rows <- sqlQuery dbConn "SELECT id, name, archived_at, sort_order, is_savings_group FROM category_groups WHERE id = ?" (Only gid)
  pure (toCategoryGroup <$> listToMaybe rows)

-- | Like 'getCategoryGroup', scoped to an open 'Db.Tx.ReadTx' (AUDIT-39).
getCategoryGroupTx :: ReadTx -> CategoryGroupId -> IO (Maybe CategoryGroup)
getCategoryGroupTx tx gid = do
  rows <- queryRead tx "SELECT id, name, archived_at, sort_order, is_savings_group FROM category_groups WHERE id = ?" (Only gid)
  pure (toCategoryGroup <$> listToMaybe rows)

-- | Renames a category group in place, validated the same way
-- 'insertCategoryGroup' validates a new one — a no-op (not an error) on
-- an unknown id, consistent with 'Db.Category.Internal.archiveCategoryGroup'.
renameCategoryGroup :: DbConn -> CategoryGroupId -> Text -> IO (Either DomainError ())
renameCategoryGroup dbConn gid name = case nonEmptyName "category group" name of
  Left err -> pure (Left err)
  Right validName -> do
    sqlExecute dbConn "UPDATE category_groups SET name = ? WHERE id = ?" (validName, gid)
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
reorderCategoryGroup conn gid dir = withWriteTx conn $ \tx -> do
  rows <-
    queryRead_ (writeAsRead tx) "SELECT id, sort_order FROM category_groups WHERE archived_at IS NULL ORDER BY sort_order, id"
      :: IO [(CategoryGroupId, Int)]
  swapSortOrder tx "UPDATE category_groups SET sort_order = ? WHERE id = ?" dir gid rows

-- | Like 'Db.Category.Internal.archiveCategoryGroup', but atomically (AUDIT-22) rejects
-- archiving a group that still has active (non-archived) categories in
-- it (DECISIONS.md §11): otherwise those categories would stay
-- reachable from the budget/spending pages while their own parent
-- group vanished from the "add category" picker, with no way back to
-- it except archiving every category individually first anyway. The
-- read and the write both run inside one 'Db.Tx.withImmediateTransactionE'
-- — 'Api.Categories.archiveCategoryGroupHandler' used to run this same
-- check and write as two separate, unlocked pool checkouts, leaving a
-- window for a category inserted/unarchived in between to be silently
-- orphaned under an archived group. A no-op (not an error) on an
-- unknown id, consistent with 'Db.Category.Internal.archiveCategoryGroup'.
archiveCategoryGroupIfEmpty :: DbConn -> CategoryGroupId -> IO (Either DomainError ())
archiveCategoryGroupIfEmpty dbConn gid = withWriteTxE dbConn $ \tx -> do
  categories <- liftIO (listCategoriesInGroupTx (writeAsRead tx) gid)
  if not (all isArchivedCategory categories)
    then throwError CategoryGroupHasActiveCategories
    else liftIO (archiveByIdWrite tx "UPDATE category_groups SET archived_at = ? WHERE id = ? AND archived_at IS NULL" gid)

-- | The undo for 'Db.Category.Internal.archiveCategoryGroup' — see 'Db.Account.unarchiveAccount'.
unarchiveCategoryGroup :: DbConn -> CategoryGroupId -> IO ()
unarchiveCategoryGroup dbConn =
  unarchiveById dbConn "UPDATE category_groups SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL"

-- | Rejects a category aimed at a missing or already-archived group
-- (both as 'Domain.Error.ArchivedCategoryGroup' — the Api layer's own
-- pre-check against its fetched group list already distinguishes
-- "unknown" from "archived" for the user-facing message) before it's
-- ever persisted — an archived group is meant to be a dead end for new
-- children (Track A Step 6). The existence/archived check and the
-- insert itself both run inside one 'Db.Tx.withImmediateTransactionE'
-- (AUDIT-22): otherwise a concurrent archive of @gid@ could land in
-- the narrow window between a separate check and this insert.
insertCategory :: DbConn -> CategoryGroupId -> Text -> IO (Either DomainError Category)
insertCategory conn gid name = withWriteTx conn (\tx -> insertCategoryConn tx gid name)

insertCategoryConn :: WriteTx -> CategoryGroupId -> Text -> IO (Either DomainError Category)
insertCategoryConn tx gid name = case nonEmptyName "category" name of
  Left err -> pure (Left err)
  Right validName -> do
    maybeGroup <- getCategoryGroupTx (writeAsRead tx) gid
    case maybeGroup of
      Nothing -> pure (Left (UnknownCategoryGroupId gid))
      Just grp | isArchivedGroup grp -> pure (Left ArchivedCategoryGroup)
      Just _ -> do
        sortOrder <- nextCategorySortOrder (writeAsRead tx) gid
        executeWrite
          tx
          "INSERT INTO categories (group_id, name, archived_at, sort_order) VALUES (?, ?, NULL, ?)"
          (gid, validName, sortOrder)
        rowId <- lastInsertRowIdWrite tx
        cid <- DbErr.requireJust "categories" (Just rowId) "id" (mkPositiveId rowId)
        pure $ Right $ unsafeReconstructCategory CategoryFields
          { id = cid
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
insertCategoryTx = insertCategoryConn

listCategories :: DbConn -> IO [Category]
listCategories dbConn = do
  rows <-
    sqlQuery_
      dbConn
      "SELECT id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents \
        \FROM categories ORDER BY sort_order, id"
  traverse assembleCategory rows

-- | Like 'listCategories', but for a caller that already holds an open
-- 'Db.Tx.ReadTx' (AUDIT-39) — mirrors 'listCategoryGroupsTx'.
listCategoriesTx :: ReadTx -> IO [Category]
listCategoriesTx tx = do
  rows <-
    queryRead_
      tx
      "SELECT id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents \
        \FROM categories ORDER BY sort_order, id"
  traverse assembleCategory rows

listCategoriesInGroup :: DbConn -> CategoryGroupId -> IO [Category]
listCategoriesInGroup dbConn gid = do
  rows <-
    sqlQuery
      dbConn
      "SELECT id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents \
        \FROM categories WHERE group_id = ? ORDER BY sort_order, id"
      (Only gid)
  traverse assembleCategory rows

-- | Like 'listCategoriesInGroup', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1) — for 'archiveCategoryGroupIfEmpty'’s own check, which
-- already holds one (via 'Db.Tx.writeAsRead').
listCategoriesInGroupTx :: ReadTx -> CategoryGroupId -> IO [Category]
listCategoriesInGroupTx tx gid = do
  rows <-
    queryRead
      tx
      "SELECT id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents \
        \FROM categories WHERE group_id = ? ORDER BY sort_order, id"
      (Only gid)
  traverse assembleCategory rows

-- | Renames a category in place — see 'renameCategoryGroup'.
renameCategory :: DbConn -> CategoryId -> Text -> IO (Either DomainError ())
renameCategory dbConn cid name = case nonEmptyName "category" name of
  Left err -> pure (Left err)
  Right validName -> do
    sqlExecute dbConn "UPDATE categories SET name = ? WHERE id = ?" (validName, cid)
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
  sqlExecute
    dbConn
    "UPDATE categories SET overspend_policy = ?, surplus_policy = ?, surplus_cap_cents = ? WHERE id = ?"
    (overspendOverride, surplusPolicyTag <$> surplusOverride, surplusOverride >>= surplusPolicyCap, cid)

-- | Swaps @sort_order@ between @cid@ and its nearest /active/ sibling
-- /within the same group/ in @dir@'s direction — see
-- 'reorderCategoryGroup' for why archived siblings (and an archived
-- @cid@ itself) are excluded from the search. A no-op on an unknown id
-- (including one with no group, which can't actually occur given
-- 'insertCategory'’s own 'ArchivedCategoryGroup' guard, but 'findIndex'
-- below already handles it as "not found" rather than needing a
-- separate case).
reorderCategory :: DbConn -> CategoryId -> ReorderDirection -> IO ()
reorderCategory conn cid dir = withWriteTx conn $ \tx -> do
  maybeGroupId <- categoryGroupIdOf (writeAsRead tx) cid
  case maybeGroupId of
    Nothing -> pure ()
    Just gid -> do
      rows <-
        queryRead
          (writeAsRead tx)
          "SELECT id, sort_order FROM categories WHERE group_id = ? AND archived_at IS NULL ORDER BY sort_order, id"
          (Only gid)
          :: IO [(CategoryId, Int)]
      swapSortOrder tx "UPDATE categories SET sort_order = ? WHERE id = ?" dir cid rows

categoryGroupIdOf :: ReadTx -> CategoryId -> IO (Maybe CategoryGroupId)
categoryGroupIdOf tx cid = do
  rows <- queryRead tx "SELECT group_id FROM categories WHERE id = ?" (Only cid)
  pure (listToMaybe [gid | Only gid <- rows])

-- | 'True' iff any active (unarchived) 'Domain.Recurring.RecurringRule'
-- targets @cid@ — a raw query against @recurring_rules@ rather than a
-- call into 'Db.Recurring' (which already imports this module for
-- 'listCategories', so the reverse import would be a cycle); mirrors
-- 'Db.Recurring.isActiveCategory'’s own choice to query the other
-- module's table directly instead of importing it.
hasActiveRecurringRules :: DbConn -> CategoryId -> IO Bool
hasActiveRecurringRules dbConn cid = do
  rows <- sqlQuery dbConn "SELECT 1 FROM recurring_rules WHERE target_category_id = ? AND archived_at IS NULL LIMIT 1" (Only cid)
  pure (not (null (rows :: [Only Int])))

-- | Like 'hasActiveRecurringRules', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1) — for 'Db.Budget.archiveCategoryIfClean'’s own check,
-- which already holds one (via 'Db.Tx.writeAsRead').
hasActiveRecurringRulesTx :: ReadTx -> CategoryId -> IO Bool
hasActiveRecurringRulesTx tx cid =
  queryExistsRead tx "SELECT 1 FROM recurring_rules WHERE target_category_id = ? AND archived_at IS NULL LIMIT 1" (Only cid)

-- | The undo for 'Db.Category.Internal.archiveCategory' — see 'Db.Account.unarchiveAccount'.
unarchiveCategory :: DbConn -> CategoryId -> IO ()
unarchiveCategory dbConn =
  unarchiveById dbConn "UPDATE categories SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL"

-- | 'Api.Categories'’s one read-snapshot (DECOUPLE-01): both lists on
-- one consistent point-in-time view of the ledger, instead of two
-- separate, unsynchronized pool checkouts.
loadCategoriesSnapshot :: DbConn -> IO ([CategoryGroup], [Category])
loadCategoriesSnapshot dbConn = withReadTx dbConn loadCategoriesSnapshotTx

-- | Like 'loadCategoriesSnapshot', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47) — for a handler ("Api.Categories") that must fold this
-- together with its own further reads into one consistent snapshot.
loadCategoriesSnapshotTx :: ReadTx -> IO ([CategoryGroup], [Category])
loadCategoriesSnapshotTx tx = do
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
  executeWrite
    tx
    "INSERT INTO category_groups (id, name, archived_at, sort_order, is_savings_group) VALUES (?, ?, ?, ?, ?)"
    (cg.id, cg.name, cg.archivedAt, cg.sortOrder, cg.role)

-- | Like 'insertCategoryGroupWithId', for @categories@ (AUDIT-40).
insertCategoryWithId :: WriteTx -> Category -> IO ()
insertCategoryWithId tx cat =
  executeWrite
    tx
    "INSERT INTO categories \
      \(id, group_id, name, archived_at, sort_order, overspend_policy, surplus_policy, surplus_cap_cents) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
    ( (cat.id, cat.groupId, cat.name, cat.archivedAt, cat.sortOrder)
        :. ( fmap overspendPolicyToText cat.overspendOverride
           , fmap surplusPolicyTag cat.surplusOverride
           , cat.surplusOverride >>= surplusPolicyCap
           )
    )

-- | Shared by 'reorderCategoryGroup'\/'Db.Category.reorderCategory': finds @targetId@
-- in the already-@sort_order, id@-ordered @rows@ and, if it has a
-- neighbor in @dir@'s direction, swaps their @sort_order@ values via
-- @updateSql@ (an @UPDATE ... SET sort_order = ? WHERE id = ?@ for
-- whichever table the caller is reordering). A no-op — not an error —
-- when @targetId@ isn't in @rows@ at all, or is already first
-- ('MoveUp') \/ last ('MoveDown').
swapSortOrder :: (Eq idType, ToField idType) => WriteTx -> Query -> ReorderDirection -> idType -> [(idType, Int)] -> IO ()
swapSortOrder tx updateSql dir targetId rows = case siblingToSwap dir targetId rows of
  Nothing -> pure ()
  Just ((tid, tOrder), (nid, nOrder)) -> do
    executeWrite tx updateSql (nOrder, tid)
    executeWrite tx updateSql (tOrder, nid)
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

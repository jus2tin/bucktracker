-- | The raw, guard-bypassing category\/category-group archive
-- primitives (AUDIT-47): idempotent, with no "still has active
-- children"\/"zero balance" check of their own — never exported from
-- "Db.Category"'s own public facade, so a caller outside "Db.*" can
-- only reach the atomic, invariant-checked
-- 'Db.Category.archiveCategoryGroupIfEmpty' and
-- 'Db.Budget.archiveCategoryIfClean' (each of which keeps its own
-- 'Db.Tx.WriteTx'-scoped @archiveCategoryGroupTx@\/@archiveCategoryTx@
-- sibling in that very module instead of here — a 'Db.Tx.WriteTx'
-- import is restricted to single-segment @Db.*@ modules, AUDIT-47-F1).
-- @test\/Db\/*Spec.hs@ imports the 'DbConn'-scoped 'Db.Category.Internal.archiveCategoryGroup'\/
-- 'Db.Category.Internal.archiveCategory' directly too, to set up already-archived fixture
-- rows without going through the guard they're testing around.
module Db.Category.Internal
  ( archiveCategoryGroup
  , archiveCategory
  ) where

import Db.Handle (DbConn)
import Db.Sql (archiveById)
import Domain.Types (CategoryGroupId, CategoryId)

-- | Idempotent (@AND archived_at IS NULL@) — see
-- 'Db.Account.Internal.archiveAccount'.
archiveCategoryGroup :: DbConn -> CategoryGroupId -> IO ()
archiveCategoryGroup dbConn =
  archiveById dbConn "UPDATE category_groups SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

-- | Idempotent (@AND archived_at IS NULL@) — see
-- 'Db.Account.Internal.archiveAccount'.
archiveCategory :: DbConn -> CategoryId -> IO ()
archiveCategory dbConn =
  archiveById dbConn "UPDATE categories SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

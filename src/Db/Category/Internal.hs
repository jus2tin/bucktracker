-- | The raw, guard-bypassing category\/category-group archive
-- primitives (AUDIT-47): idempotent, with no "still has active
-- children"\/"zero balance" check of their own — never exported from
-- "Db.Category"'s own public facade, so a caller outside "Db.*" can
-- only reach the atomic, invariant-checked
-- 'Db.Category.archiveCategoryGroupIfEmpty' and
-- 'Db.Budget.archiveCategoryIfClean'. "Db.Category" itself still uses
-- 'archiveCategoryGroup' (that guarded wrapper's own write step), and
-- "Db.Budget" uses 'archiveCategory' for the same reason (checking
-- "zero balance from now on" needs a rollover fold "Db.Category" has
-- no business importing just for one write path); @test\/Db\/*Spec.hs@
-- imports both directly too, to set up already-archived fixture rows
-- without going through the guard they're testing around.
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

-- | The raw, guard-bypassing account archive primitive (AUDIT-47):
-- idempotent, with no balance\/reconciliation check of its own — never
-- exported from "Db.Account"'s own public facade, so a caller outside
-- "Db.*" can only reach the atomic, invariant-checked
-- 'Db.Account.archiveAccountIfClean' (which uses its own
-- 'Db.Tx.WriteTx'-scoped @archiveAccountTx@ sibling, kept in "Db.Account"
-- itself rather than here — a 'Db.Tx.WriteTx' import is restricted to
-- single-segment @Db.*@ modules, AUDIT-47-F1). @test\/Db\/*Spec.hs@
-- imports 'Db.Account.Internal.archiveAccount' directly too, to set up already-archived
-- fixture rows without going through the guard it's testing around.
module Db.Account.Internal
  ( archiveAccount
  ) where

import Db.Handle (DbConn)
import Db.Sql (archiveById)
import Domain.Types (AccountId)

-- | Idempotent (@AND archived_at IS NULL@): archiving an already-
-- archived account a second time is a no-op rather than overwriting its
-- original @archived_at@ timestamp with a later one (DECISIONS.md §11).
archiveAccount :: DbConn -> AccountId -> IO ()
archiveAccount dbConn =
  archiveById dbConn "UPDATE accounts SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

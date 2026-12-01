-- | Opaque handles that stand in for @sqlite-simple@'s 'Connection'\/
-- 'Pool' 'Connection' at the @Api.*@ boundary (Storage Decoupling Level
-- 1): @Api.*@ never imports @Database.SQLite.Simple@ at all, only ever
-- threading a 'DbPool'\/'DbConn' it got from here through to @Db.*@.
--
-- 'unwrapDbConn' is the one function that turns a 'DbConn' back into a
-- real 'Connection' — @Db.*@-internal only, never imported by @Api.*@
-- (that import boundary is what keeps this decoupling real instead of
-- cosmetic; Level 2's @LedgerStore@ is what finally lets a backend swap
-- in something that isn't SQLite at all). 'wrapDbPool'\/'wrapDbConn' are
-- for the handful of @Db.*@\/@app\/Main.hs@\/test-setup call sites that
-- still construct a raw 'Connection' directly (migrations, backups, the
-- pool's own setup) and need to hand the result across this boundary.
module Db.Handle
  ( DbPool
  , DbConn
  , wrapDbPool
  , wrapDbConn
  , unwrapDbConn
  , withDbConn
  ) where

import Data.Pool (Pool, withResource)
import Database.SQLite.Simple (Connection)

-- | Opaque: a 'DbPool' carries no 'Connection'-shaped API of its own —
-- the only way to use one is 'withDbConn'.
newtype DbPool = DbPool (Pool Connection)

-- | Opaque: see the module header. Never pattern-matched outside this
-- module; 'unwrapDbConn' is the sole, @Db.*@-internal escape hatch.
newtype DbConn = DbConn Connection

wrapDbPool :: Pool Connection -> DbPool
wrapDbPool = DbPool

wrapDbConn :: Connection -> DbConn
wrapDbConn = DbConn

unwrapDbConn :: DbConn -> Connection
unwrapDbConn (DbConn conn) = conn

-- | Borrows a pooled connection for the duration of @action@, handing it
-- back wrapped — the 'DbPool' equivalent of 'Db.Pool.withConnection'.
withDbConn :: DbPool -> (DbConn -> IO a) -> IO a
withDbConn (DbPool pool) action = withResource pool (action . DbConn)

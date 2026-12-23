-- | Opaque handles that stand in for @sqlite-simple@'s @Connection@\/
-- 'Pool' @Connection@ at the @Api.*@ boundary (Storage Decoupling Level
-- 1): @Api.*@ never imports @Database.SQLite.Simple@ at all, only ever
-- threading a 'DbPool'\/'DbConn' it got from here through to @Db.*@.
--
-- @Db.*@ itself works with a 'DbConn' throughout too (AUDIT-43), down to
-- the transaction tokens of "Db.Tx": a 'DbConn' carries the SQL trace
-- threshold, and passing a bare @Connection@ around is exactly how most
-- statements used to lose it. 'unwrapDbConn' is therefore left to
-- "Db.Exec" (which runs the statements) and to the two places that need
-- SQLite's own C-level handle ("Db.Backup", "Db.Migrations") — never
-- imported by @Api.*@ (that import boundary is what keeps this
-- decoupling real instead of cosmetic; Level 2's @LedgerStore@ is what
-- finally lets a backend swap in something that isn't SQLite at all).
-- 'tracedDbConn' is for "Db.Pool", which opens the raw connections;
-- 'wrapDbConn' is its threshold-less form.
--
-- A thin re-export: the real, domain-agnostic definition lives in
-- @libs/sqlite-tx-cap@'s "Database.SQLite.TxCap.Handle".
module Db.Handle
  ( DbPool
  , DbConn
  , wrapDbPool
  , wrapDbConn
  , tracedDbConn
  , unwrapDbConn
  , withDbConn
  , dbConnSqlTraceMs
  ) where

import Database.SQLite.TxCap.Handle
  ( DbConn
  , DbPool
  , dbConnSqlTraceMs
  , tracedDbConn
  , unwrapDbConn
  , withDbConn
  , wrapDbConn
  , wrapDbPool
  )

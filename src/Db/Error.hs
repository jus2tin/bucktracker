-- | AUDIT-45: the one exported, catchable exception every @Db.*@ row
-- assembler throws on a row shape storage itself should never be able
-- to produce (a CHECK constraint migration 0001-0012 already enforces,
-- an enum column no 'Domain.Codec.TextEnum' instance recognizes, a
-- comma-joined CSV column with an unrecognized segment) — replacing
-- four previously-conflicting strategies (a silently-defaulted field,
-- a silently-dropped row, and three differently-named private
-- exceptions) with one shared, exported shape every @Db.*@ module and
-- every test can refer to by the same name.
--
-- A thin re-export: the real, domain-agnostic definition lives in
-- @libs/sqlite-tx-cap@'s "Database.SQLite.TxCap.Error" (Storage
-- Decoupling Level 1).
module Db.Error
  ( CorruptDatabaseRow (..)
  , requireRight
  , requireJust
  ) where

import Database.SQLite.TxCap.Error (CorruptDatabaseRow (..), requireJust, requireRight)

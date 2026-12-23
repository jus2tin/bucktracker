-- | The only module that hands a statement to @sqlite-simple@ (AUDIT-43).
-- Every other @Db.*@ module runs its SQL through these wrappers, so the
-- opt-in @BUCKTRACKER_SQL_TRACE_MS@ diagnostic sees all of it: a trace
-- covering only some statements is misleading, since "nothing slow was
-- logged" would be indistinguishable from "nothing slow was looked at".
--
-- A leaf on purpose: "Db.Tx" needs these for its own @BEGIN@\/@COMMIT@,
-- and "Db.Sql" (which re-exports them, and is what table modules
-- import) in turn needs "Db.Tx".
--
-- A thin re-export: the real, domain-agnostic definition lives in
-- @libs/sqlite-tx-cap@'s "Database.SQLite.TxCap.Exec".
module Db.Exec
  ( sqlQuery
  , sqlQuery_
  , sqlExecute
  , sqlExecute_
  , sqlExecuteMany
  , sqlLastInsertRowId
  , sqlChanges
  , traceSlowQuery
  ) where

import Database.SQLite.TxCap.Exec
  ( sqlChanges
  , sqlExecute
  , sqlExecuteMany
  , sqlExecute_
  , sqlLastInsertRowId
  , sqlQuery
  , sqlQuery_
  , traceSlowQuery
  )

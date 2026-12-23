-- | Small SQL primitives shared across the @Db.*@ table modules
-- (MOD-2): previously duplicated near-identically in three places
-- ('Db.Assignment', 'Db.Transaction.Write', 'Db.Recurring'). Also where
-- those modules get their statement runners from (AUDIT-43): no table
-- module runs SQL any other way, see "Db.Exec".
--
-- The domain-agnostic statement runners and generic 'Db.Tx.ReadTx'\/
-- 'Db.Tx.WriteTx' helpers are thin re-exports of @libs/sqlite-tx-cap@'s
-- "Database.SQLite.TxCap.Sql"\/"Database.SQLite.TxCap.Exec"; only the
-- category-specific checks below (@isActiveCategory@\/
-- @requireActiveCategory@ and their 'Db.Tx.ReadTx'\/'Db.Tx.WriteTx'
-- variants) are genuinely Bucktracker-specific and stay defined here.
module Db.Sql
  ( -- * Statement runners ("Db.Exec")
    sqlQuery
  , sqlQuery_
  , sqlExecute
  , sqlExecute_
  , sqlExecuteMany
  , sqlLastInsertRowId
  , sqlChanges

    -- * Shared checks and scalar reads
  , isActiveCategory
  , requireActiveCategory
  , queryScalar
  , queryExists
  , archiveById
  , unarchiveById

    -- * 'Db.Tx.ReadTx'-typed query runners (AUDIT-39)
  , queryRead
  , queryRead_
  , queryScalarRead
  , queryExistsRead
  , isActiveCategoryTx

    -- * 'Db.Tx.WriteTx'-typed statement runners (AUDIT-47-F1)
  , executeWrite
  , executeWrite_
  , executeWriteMany
  , lastInsertRowIdWrite
  , changesWrite
  , archiveByIdWrite
  , unarchiveByIdWrite
  , requireActiveCategoryTx
  ) where

import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Database.SQLite.Simple (Only (Only))
import Database.SQLite.TxCap.Exec (sqlChanges, sqlExecute, sqlExecuteMany, sqlExecute_, sqlLastInsertRowId, sqlQuery, sqlQuery_)
import Database.SQLite.TxCap.Sql
  ( archiveById
  , archiveByIdWrite
  , changesWrite
  , executeWrite
  , executeWrite_
  , executeWriteMany
  , lastInsertRowIdWrite
  , queryExists
  , queryExistsRead
  , queryRead
  , queryRead_
  , queryScalar
  , queryScalarRead
  , unarchiveById
  , unarchiveByIdWrite
  )
import Db.Field ()
import Db.Handle (DbConn)
import Db.Tx (ReadTx, WriteTx, readTxConn, writeTxConn)
import Domain.Error (DomainError (ArchivedCategory, UnknownCategoryId))
import Domain.Types (CategoryId)

-- | 'True' iff @cid@ names an existing, unarchived category — a
-- single indexed row lookup, shared by every "does this category
-- still exist and isn't archived" check in @Db.*@ (previously
-- duplicated, as either this same 'Bool' shape or an @ExceptT@-raising
-- one, across 'Db.Assignment', 'Db.Transaction.Write' and
-- 'Db.Recurring').
isActiveCategory :: DbConn -> CategoryId -> IO Bool
isActiveCategory conn cid =
  queryExists conn "SELECT 1 FROM categories WHERE id = ? AND archived_at IS NULL" (Only cid)

-- | Rejects a target category that doesn't exist ('UnknownCategoryId',
-- AUDIT-45 — previously conflated with "archived" below, the one
-- @isActiveCategory@-based 'Bool' check can't tell apart), or that
-- exists but is already archived ('Domain.Error.ArchivedCategory'). One indexed row
-- lookup, same as 'isActiveCategory', so distinguishing the two costs
-- nothing extra. Always runs inside the caller's own open write
-- transaction, so a concurrent archive can never land in the gap
-- between this check and whatever write follows it. Callers that need
-- a different 'Domain.Error.DomainError' on failure (e.g. 'Db.Recurring'’s
-- @ArchivedTargetCategory@) use 'isActiveCategory' directly instead.
requireActiveCategory :: DbConn -> CategoryId -> ExceptT DomainError IO ()
requireActiveCategory conn cid = do
  rows <- liftIO (sqlQuery conn "SELECT archived_at IS NULL FROM categories WHERE id = ?" (Only cid))
  case rows :: [Only Bool] of
    [] -> throwError (UnknownCategoryId cid)
    [Only True] -> pure ()
    _ -> throwError ArchivedCategory

-- | Like 'isActiveCategory', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1).
isActiveCategoryTx :: ReadTx -> CategoryId -> IO Bool
isActiveCategoryTx tx = isActiveCategory (readTxConn tx)

-- | Like 'Db.Sql.requireActiveCategory', scoped to an open 'Db.Tx.WriteTx' —
-- every call site already holds one (it's always this check immediately
-- ahead of the write it guards), so this takes a 'Db.Tx.WriteTx' directly
-- rather than asking the caller to downgrade via 'Db.Tx.writeAsRead'
-- first.
requireActiveCategoryTx :: WriteTx -> CategoryId -> ExceptT DomainError IO ()
requireActiveCategoryTx tx = requireActiveCategory (writeTxConn tx)

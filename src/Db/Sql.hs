-- | Small SQL primitives shared across the @Db.*@ table modules
-- (MOD-2): previously duplicated near-identically in three places
-- ('Db.Assignment', 'Db.Transaction.Write', 'Db.Recurring'). Also where
-- those modules get their statement runners from (AUDIT-43): no table
-- module runs SQL any other way, see "Db.Exec".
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
import Data.Int (Int64)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple (FromRow, Only (Only), Query, ToRow)
import Database.SQLite.Simple.FromField (FromField)
import Database.SQLite.Simple.ToField (ToField)
import Db.Exec (sqlChanges, sqlExecute, sqlExecuteMany, sqlExecute_, sqlLastInsertRowId, sqlQuery, sqlQuery_)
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

-- | A single scalar column from a query guaranteed (by its own @SUM@\/
-- @COUNT@\/@COALESCE@ shape) to return exactly one row — falls back to
-- @dflt@ on the empty case rather than a partial pattern match
-- (CLAUDE.md "Total functions only"), which can only ever be dead code
-- for a well-formed aggregate query.
queryScalar :: (ToRow q, FromField a) => DbConn -> a -> Query -> q -> IO a
queryScalar conn dflt sql params = do
  rows <- sqlQuery conn sql params
  pure (case rows of
    [Only v] -> v
    _        -> dflt)

-- | 'True' iff @sql@ (a @SELECT 1 FROM ... WHERE ... LIMIT 1@-shaped
-- query) returns any row at all.
queryExists :: ToRow q => DbConn -> Query -> q -> IO Bool
queryExists conn sql params = do
  rows <- sqlQuery conn sql params :: IO [Only Int]
  pure (not (null rows))

-- | Idempotent archive (@AND archived_at IS NULL@): archiving an
-- already-archived row a second time is a no-op rather than
-- overwriting its original @archived_at@ timestamp with a later one
-- (DECISIONS.md §11) — the same @UPDATE@ shape repeated across
-- 'Db.Account.archiveAccount', 'Db.Category.archiveCategory'\/
-- 'Db.Category.archiveCategoryGroup' and 'Db.Recurring.archiveRecurringRule'.
archiveById :: ToField idType => DbConn -> Query -> idType -> IO ()
archiveById conn sql rid = do
  now <- getCurrentTime
  sqlExecute conn sql (now, rid)

-- | The undo for 'archiveById' — a no-op on a row that's already
-- active.
unarchiveById :: ToField idType => DbConn -> Query -> idType -> IO ()
unarchiveById conn sql rid = sqlExecute conn sql (Only rid)

-- | 'sqlQuery', scoped to an open 'Db.Tx.ReadTx' instead of a bare
-- 'DbConn' (AUDIT-39) — so a table module never needs to take the token
-- apart just to compose a parameterized read against a snapshot it's
-- already inside.
queryRead :: (ToRow q, FromRow r) => ReadTx -> Query -> q -> IO [r]
queryRead tx = sqlQuery (readTxConn tx)

-- | Like 'queryRead', for 'sqlQuery_'’s no-parameter shape.
queryRead_ :: FromRow r => ReadTx -> Query -> IO [r]
queryRead_ tx = sqlQuery_ (readTxConn tx)

-- | Like 'queryScalar', scoped to an open 'Db.Tx.ReadTx'.
queryScalarRead :: (ToRow q, FromField a) => ReadTx -> a -> Query -> q -> IO a
queryScalarRead tx = queryScalar (readTxConn tx)

-- | Like 'queryExists', scoped to an open 'Db.Tx.ReadTx'.
queryExistsRead :: ToRow q => ReadTx -> Query -> q -> IO Bool
queryExistsRead tx = queryExists (readTxConn tx)

-- | Like 'isActiveCategory', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1).
isActiveCategoryTx :: ReadTx -> CategoryId -> IO Bool
isActiveCategoryTx tx = isActiveCategory (readTxConn tx)

-- | 'sqlExecute', scoped to an open 'Db.Tx.WriteTx' instead of a bare
-- 'DbConn' (AUDIT-47-F1) — the write-side mirror of 'queryRead': with
-- this, and 'queryRead' via 'Db.Tx.writeAsRead', a table module never
-- needs 'Db.Tx.writeTxConn' itself, so that stays private to "Db.Tx"
-- and this module alone (per the planned @.hlint.yaml@ lockdown).
executeWrite :: ToRow q => WriteTx -> Query -> q -> IO ()
executeWrite tx = sqlExecute (writeTxConn tx)

-- | Like 'executeWrite', for 'sqlExecute_'’s no-parameter shape.
executeWrite_ :: WriteTx -> Query -> IO ()
executeWrite_ tx = sqlExecute_ (writeTxConn tx)

-- | Like 'executeWrite', for 'sqlExecuteMany'’s batched shape.
executeWriteMany :: ToRow q => WriteTx -> Query -> [q] -> IO ()
executeWriteMany tx = sqlExecuteMany (writeTxConn tx)

-- | Like 'sqlLastInsertRowId', scoped to an open 'Db.Tx.WriteTx'.
lastInsertRowIdWrite :: WriteTx -> IO Int64
lastInsertRowIdWrite = sqlLastInsertRowId . writeTxConn

-- | Like 'sqlChanges', scoped to an open 'Db.Tx.WriteTx'.
changesWrite :: WriteTx -> IO Int
changesWrite = sqlChanges . writeTxConn

-- | Like 'archiveById', scoped to an open 'Db.Tx.WriteTx'.
archiveByIdWrite :: ToField idType => WriteTx -> Query -> idType -> IO ()
archiveByIdWrite tx = archiveById (writeTxConn tx)

-- | Like 'unarchiveById', scoped to an open 'Db.Tx.WriteTx'.
unarchiveByIdWrite :: ToField idType => WriteTx -> Query -> idType -> IO ()
unarchiveByIdWrite tx = unarchiveById (writeTxConn tx)

-- | Like 'Db.Sql.requireActiveCategory', scoped to an open 'Db.Tx.WriteTx' —
-- every call site already holds one (it's always this check immediately
-- ahead of the write it guards), so this takes a 'Db.Tx.WriteTx' directly
-- rather than asking the caller to downgrade via 'Db.Tx.writeAsRead'
-- first.
requireActiveCategoryTx :: WriteTx -> CategoryId -> ExceptT DomainError IO ()
requireActiveCategoryTx tx = requireActiveCategory (writeTxConn tx)

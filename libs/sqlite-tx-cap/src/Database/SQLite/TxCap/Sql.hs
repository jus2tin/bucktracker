-- | Small, domain-agnostic SQL primitives shared across repository
-- modules. Also where those modules get their statement runners from:
-- no repository module runs SQL any other way, see
-- "Database.SQLite.TxCap.Exec".
module Database.SQLite.TxCap.Sql
  ( -- * Shared checks and scalar reads
    queryScalar
  , queryExists
  , archiveById
  , unarchiveById

    -- * 'ReadTx'-typed query runners
  , queryRead
  , queryRead_
  , queryScalarRead
  , queryExistsRead

    -- * 'WriteTx'-typed statement runners
  , executeWrite
  , executeWrite_
  , executeWriteMany
  , lastInsertRowIdWrite
  , changesWrite
  , archiveByIdWrite
  , unarchiveByIdWrite
  ) where

import Data.Int (Int64)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple (FromRow, Only (Only), Query, ToRow)
import Database.SQLite.Simple.FromField (FromField)
import Database.SQLite.Simple.ToField (ToField)
import Database.SQLite.TxCap.Exec (sqlChanges, sqlExecute, sqlExecuteMany, sqlExecute_, sqlLastInsertRowId, sqlQuery, sqlQuery_)
import Database.SQLite.TxCap.Handle (DbConn)
import Database.SQLite.TxCap.Tx (ReadTx, WriteTx, readTxConn, writeTxConn)

-- | A single scalar column from a query guaranteed (by its own @SUM@\/
-- @COUNT@\/@COALESCE@ shape) to return exactly one row — falls back to
-- @dflt@ on the empty case rather than a partial pattern match, which
-- can only ever be dead code for a well-formed aggregate query.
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
-- overwriting its original @archived_at@ timestamp with a later one —
-- the same @UPDATE@ shape repeated across every repository module's
-- own @archive*@ function.
archiveById :: ToField idType => DbConn -> Query -> idType -> IO ()
archiveById conn sql rid = do
  now <- getCurrentTime
  sqlExecute conn sql (now, rid)

-- | The undo for 'archiveById' — a no-op on a row that's already
-- active.
unarchiveById :: ToField idType => DbConn -> Query -> idType -> IO ()
unarchiveById conn sql rid = sqlExecute conn sql (Only rid)

-- | 'sqlQuery', scoped to an open 'ReadTx' instead of a bare 'DbConn'
-- — so a repository module never needs to take the token apart just to
-- compose a parameterized read against a snapshot it's already inside.
queryRead :: (ToRow q, FromRow r) => ReadTx -> Query -> q -> IO [r]
queryRead tx = sqlQuery (readTxConn tx)

-- | Like 'queryRead', for 'sqlQuery_'’s no-parameter shape.
queryRead_ :: FromRow r => ReadTx -> Query -> IO [r]
queryRead_ tx = sqlQuery_ (readTxConn tx)

-- | Like 'queryScalar', scoped to an open 'ReadTx'.
queryScalarRead :: (ToRow q, FromField a) => ReadTx -> a -> Query -> q -> IO a
queryScalarRead tx = queryScalar (readTxConn tx)

-- | Like 'queryExists', scoped to an open 'ReadTx'.
queryExistsRead :: ToRow q => ReadTx -> Query -> q -> IO Bool
queryExistsRead tx = queryExists (readTxConn tx)

-- | 'sqlExecute', scoped to an open 'WriteTx' instead of a bare
-- 'DbConn' — the write-side mirror of 'queryRead': with this, and
-- 'queryRead' via 'Database.SQLite.TxCap.Tx.writeAsRead', a repository
-- module never needs 'Database.SQLite.TxCap.Tx.writeTxConn' itself.
executeWrite :: ToRow q => WriteTx -> Query -> q -> IO ()
executeWrite tx = sqlExecute (writeTxConn tx)

-- | Like 'executeWrite', for 'sqlExecute_'’s no-parameter shape.
executeWrite_ :: WriteTx -> Query -> IO ()
executeWrite_ tx = sqlExecute_ (writeTxConn tx)

-- | Like 'executeWrite', for 'sqlExecuteMany'’s batched shape.
executeWriteMany :: ToRow q => WriteTx -> Query -> [q] -> IO ()
executeWriteMany tx = sqlExecuteMany (writeTxConn tx)

-- | Like 'sqlLastInsertRowId', scoped to an open 'WriteTx'.
lastInsertRowIdWrite :: WriteTx -> IO Int64
lastInsertRowIdWrite = sqlLastInsertRowId . writeTxConn

-- | Like 'sqlChanges', scoped to an open 'WriteTx'.
changesWrite :: WriteTx -> IO Int
changesWrite = sqlChanges . writeTxConn

-- | Like 'archiveById', scoped to an open 'WriteTx'.
archiveByIdWrite :: ToField idType => WriteTx -> Query -> idType -> IO ()
archiveByIdWrite tx = archiveById (writeTxConn tx)

-- | Like 'unarchiveById', scoped to an open 'WriteTx'.
unarchiveByIdWrite :: ToField idType => WriteTx -> Query -> idType -> IO ()
unarchiveByIdWrite tx = unarchiveById (writeTxConn tx)

-- | Small SQL primitives shared across the @Db.*@ table modules
-- (MOD-2): previously duplicated near-identically in three places
-- ('Db.Assignment', 'Db.Transaction.Write', 'Db.Recurring').
module Db.Sql
  ( isActiveCategory
  , requireActiveCategory
  , queryScalar
  , queryExists
  , archiveById
  , unarchiveById
  , traceSlowQuery

    -- * 'Db.Tx.ReadTx'-typed query runners (AUDIT-39)
  , queryRead
  , queryRead_
  , queryScalarRead
  , queryExistsRead
  ) where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Time (getCurrentTime)
import qualified Data.Text as Text
import Database.SQLite.Simple (Connection, FromRow, Only (Only), Query, ToRow, execute, fromQuery, query, query_)
import Database.SQLite.Simple.FromField (FromField)
import Database.SQLite.Simple.ToField (ToField)
import Db.Field ()
import Db.Tx (ReadTx, readTxConn)
import Domain.Error (DomainError (ArchivedCategory))
import Domain.Types (CategoryId)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hPutStrLn, stderr)

-- | 'True' iff @cid@ names an existing, unarchived category — a
-- single indexed row lookup, shared by every "does this category
-- still exist and isn't archived" check in @Db.*@ (previously
-- duplicated, as either this same 'Bool' shape or an 'ExceptT'-raising
-- one, across 'Db.Assignment', 'Db.Transaction.Write' and
-- 'Db.Recurring').
isActiveCategory :: Connection -> CategoryId -> IO Bool
isActiveCategory conn cid =
  queryExists conn "SELECT 1 FROM categories WHERE id = ? AND archived_at IS NULL" (Only cid)

-- | Rejects a target category that doesn't exist, or that's already
-- archived (as 'ArchivedCategory' — conflating "missing" and
-- "archived" the same way every other archived-target check in this
-- codebase does). Always runs inside the caller's own open write
-- transaction, so a concurrent archive can never land in the gap
-- between this check and whatever write follows it. Callers that need
-- a different 'DomainError' on failure (e.g. 'Db.Recurring''s
-- @ArchivedTargetCategory@) use 'isActiveCategory' directly instead.
requireActiveCategory :: Connection -> CategoryId -> ExceptT DomainError IO ()
requireActiveCategory conn cid = do
  active <- liftIO (isActiveCategory conn cid)
  unless active (throwError ArchivedCategory)

-- | A single scalar column from a query guaranteed (by its own @SUM@\/
-- @COUNT@\/@COALESCE@ shape) to return exactly one row — falls back to
-- @dflt@ on the empty case rather than a partial pattern match
-- (CLAUDE.md "Total functions only"), which can only ever be dead code
-- for a well-formed aggregate query. @traceMs@ is the caller's
-- 'Db.Handle.dbConnSqlTraceMs' (profiling-and-benchmarks spec §2.3) —
-- see 'traceSlowQuery'.
queryScalar :: (ToRow q, FromField a) => Maybe Int -> Connection -> a -> Query -> q -> IO a
queryScalar traceMs conn dflt sql params = traceSlowQuery traceMs sql $ do
  rows <- query conn sql params
  pure (case rows of
    [Only v] -> v
    _        -> dflt)

-- | An opt-in, local-dev-only diagnostic (@BUCKTRACKER_SQL_TRACE_MS@):
-- when @threshold@ is 'Just' and @action@ takes at least that many
-- milliseconds, logs @sql@'s own static template text to stderr —
-- never any bind parameter's runtime *value* (those only ever exist in
-- @params@, a separate argument this never touches), so the logged
-- line can never contain PII. A complete no-op, skipping both
-- 'getMonotonicTimeNSec' calls, when @threshold@ is 'Nothing' (the
-- default), so leaving the feature off costs nothing.
traceSlowQuery :: Maybe Int -> Query -> IO a -> IO a
traceSlowQuery Nothing _ action = action
traceSlowQuery (Just thresholdMs) sql action = do
  start <- getMonotonicTimeNSec
  result <- action
  end <- getMonotonicTimeNSec
  let elapsedMs = fromIntegral ((end - start) `div` 1000000) :: Int
  when (elapsedMs >= thresholdMs) $
    hPutStrLn stderr ("[sql-trace] " <> show elapsedMs <> "ms: " <> Text.unpack (fromQuery sql))
  pure result

-- | 'True' iff @sql@ (a @SELECT 1 FROM ... WHERE ... LIMIT 1@-shaped
-- query) returns any row at all.
queryExists :: ToRow q => Connection -> Query -> q -> IO Bool
queryExists conn sql params = do
  rows <- query conn sql params :: IO [Only Int]
  pure (not (null rows))

-- | Idempotent archive (@AND archived_at IS NULL@): archiving an
-- already-archived row a second time is a no-op rather than
-- overwriting its original @archived_at@ timestamp with a later one
-- (DECISIONS.md §11) — the same @UPDATE@ shape repeated across
-- 'Db.Account.archiveAccount', 'Db.Category.archiveCategory'\/
-- 'Db.Category.archiveCategoryGroup' and 'Db.Recurring.archiveRecurringRule'.
archiveById :: ToField idType => Connection -> Query -> idType -> IO ()
archiveById conn sql rid = do
  now <- getCurrentTime
  execute conn sql (now, rid)

-- | The undo for 'archiveById' — a no-op on a row that's already
-- active.
unarchiveById :: ToField idType => Connection -> Query -> idType -> IO ()
unarchiveById conn sql rid = execute conn sql (Only rid)

-- | 'Database.SQLite.Simple.query', scoped to an open 'Db.Tx.ReadTx'
-- instead of a bare 'Connection' (AUDIT-39) — so a table module never
-- needs its own @let conn = wrapDbConn (readTxConn tx)@ just to compose
-- a parameterized read against a snapshot it's already inside.
queryRead :: (ToRow q, FromRow r) => ReadTx -> Query -> q -> IO [r]
queryRead tx = query (readTxConn tx)

-- | Like 'queryRead', for 'Database.SQLite.Simple.query_''s no-parameter
-- shape.
queryRead_ :: FromRow r => ReadTx -> Query -> IO [r]
queryRead_ tx = query_ (readTxConn tx)

-- | Like 'queryScalar', scoped to an open 'Db.Tx.ReadTx'.
queryScalarRead :: (ToRow q, FromField a) => Maybe Int -> ReadTx -> a -> Query -> q -> IO a
queryScalarRead traceMs tx = queryScalar traceMs (readTxConn tx)

-- | Like 'queryExists', scoped to an open 'Db.Tx.ReadTx'.
queryExistsRead :: ToRow q => ReadTx -> Query -> q -> IO Bool
queryExistsRead tx = queryExists (readTxConn tx)

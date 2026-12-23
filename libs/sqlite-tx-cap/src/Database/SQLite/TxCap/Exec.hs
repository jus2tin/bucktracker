-- | The only module that hands a statement to @sqlite-simple@. Every
-- other module runs its SQL through these wrappers, so an opt-in slow-
-- query diagnostic sees all of it: a trace covering only some
-- statements is misleading, since "nothing slow was logged" would be
-- indistinguishable from "nothing slow was looked at".
--
-- A leaf on purpose: "Database.SQLite.TxCap.Tx" needs these for its own
-- @BEGIN@\/@COMMIT@, and "Database.SQLite.TxCap.Sql" (which re-exports
-- them, and is what table/repository modules import) in turn needs
-- "Database.SQLite.TxCap.Tx".
module Database.SQLite.TxCap.Exec
  ( sqlQuery
  , sqlQuery_
  , sqlExecute
  , sqlExecute_
  , sqlExecuteMany
  , sqlLastInsertRowId
  , sqlChanges
  , traceSlowQuery
  ) where

import Control.Monad (when)
import Data.Int (Int64)
import qualified Data.Text as Text
import Database.SQLite.Simple (FromRow, Query, ToRow, changes, execute, executeMany, execute_, fromQuery, lastInsertRowId, query, query_)
import Database.SQLite.TxCap.Handle (DbConn, dbConnSqlTraceMs, unwrapDbConn)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hPutStrLn, stderr)

-- | A parameterized read. Results are fully decoded before this
-- returns, so a traced duration includes row decoding.
sqlQuery :: (ToRow q, FromRow r) => DbConn -> Query -> q -> IO [r]
sqlQuery conn sql params = traced conn sql (query (unwrapDbConn conn) sql params)

-- | 'sqlQuery' for a statement without parameters.
sqlQuery_ :: FromRow r => DbConn -> Query -> IO [r]
sqlQuery_ conn sql = traced conn sql (query_ (unwrapDbConn conn) sql)

-- | A parameterized write.
sqlExecute :: ToRow q => DbConn -> Query -> q -> IO ()
sqlExecute conn sql params = traced conn sql (execute (unwrapDbConn conn) sql params)

-- | 'sqlExecute' for a statement without parameters (a @PRAGMA@,
-- transaction control, an unconditional @DELETE@).
sqlExecute_ :: DbConn -> Query -> IO ()
sqlExecute_ conn sql = traced conn sql (execute_ (unwrapDbConn conn) sql)

-- | One prepared statement over many rows. Traced as a single entry:
-- the batch is what a caller can make faster, not one row of it.
sqlExecuteMany :: ToRow q => DbConn -> Query -> [q] -> IO ()
sqlExecuteMany conn sql rows = traced conn sql (executeMany (unwrapDbConn conn) sql rows)

-- | The id SQLite gave the row this connection inserted last. Reads
-- connection state rather than running a statement, so there is nothing
-- to trace; it lives here only to keep raw connections out of the
-- repository modules.
sqlLastInsertRowId :: DbConn -> IO Int64
sqlLastInsertRowId = lastInsertRowId . unwrapDbConn

-- | How many rows this connection's last write touched — connection
-- state, like 'sqlLastInsertRowId'.
sqlChanges :: DbConn -> IO Int
sqlChanges = changes . unwrapDbConn

traced :: DbConn -> Query -> IO a -> IO a
traced conn = traceSlowQuery (dbConnSqlTraceMs conn)

-- | An opt-in, local-dev-only diagnostic: when @threshold@ is 'Just'
-- and @action@ takes at least that many milliseconds, logs @sql@'s own
-- static template text to stderr — never any bind parameter's runtime
-- value (those only ever exist in the runners' separate @params@
-- argument, which this never sees), so the logged line can never
-- contain PII. A complete no-op, skipping both 'getMonotonicTimeNSec'
-- calls, when @threshold@ is 'Nothing' (the default), so leaving the
-- feature off costs nothing.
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

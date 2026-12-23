-- | Explicit SQLite transaction wrappers, replacing bare
-- @Database.SQLite.Simple.withTransaction@ (@BEGIN DEFERRED@) on every
-- write path.
--
-- SQLite's deferred transaction only takes its read lock up front; it
-- discovers it needs the write lock the moment the first @INSERT@\/
-- @UPDATE@\/@DELETE@ inside it actually runs, and SQLite refuses to
-- /wait/ for that upgrade (waiting could deadlock two simultaneous
-- deferred readers each hoping to become the sole writer) — it fails
-- immediately with @SQLITE_BUSY@ instead, even though @busy_timeout@ is
-- set. 'withImmediateTransaction' avoids that failure mode by asking
-- for the write lock immediately, so a second writer simply waits (up
-- to @busy_timeout@, in FIFO order) instead of erroring out under
-- everyday contention.
module Database.SQLite.TxCap.Tx
  ( withImmediateTransaction
  , withImmediateTransactionE
  , withReadSnapshot

    -- * Read\/write capability tokens
  , ReadTx
  , WriteTx
  , readTxConn
  , writeTxConn
  , withReadTx
  , withWriteTx
  , withWriteTxE
  , writeAsRead
  ) where

import Control.Exception (mask)
import Control.Exception.Safe (bracket_, onException, tryAny)
import Control.Monad (void)
import Control.Monad.Except (ExceptT, runExceptT)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.TxCap.Exec (sqlExecute_)
import Database.SQLite.TxCap.Handle (DbConn)
import Debug.Trace (traceEventIO)

-- | Emits a @START \<label\>@ eventlog marker before @action@ runs and a
-- @STOP \<label\>@ marker once it's done — on an exception too
-- ('bracket_'), so a span that throws still closes instead of leaving a
-- dangling @START@ with no matching @STOP@ in the eventlog. Zero
-- runtime overhead unless the process is actually launched with
-- @+RTS -l@.
withSpanIO :: Text -> IO a -> IO a
withSpanIO label =
  bracket_
    (traceEventIO ("START " <> Text.unpack label))
    (traceEventIO ("STOP " <> Text.unpack label))

-- | Every multi-step *write* (an insert/update/delete spanning more
-- than one statement, or a read-then-write precondition check that
-- must see a consistent snapshot) goes through this instead of a bare
-- @withTransaction@ — see the module header. Acquires SQLite's
-- @RESERVED@ write lock immediately (@BEGIN IMMEDIATE@), runs @action@,
-- then commits; on any exception *from either @action@ or the @COMMIT@
-- itself* (a @COMMIT@ failure, e.g. a deferred constraint, must never
-- escape this guard and leave the transaction open on the pooled
-- connection), best-effort rolls back (ignoring any secondary failure
-- from the rollback itself, e.g. the connection already being gone)
-- before re-raising the original exception. 'mask'ed so an
-- asynchronous exception can never land between @BEGIN@\/@COMMIT@ and
-- its matching rollback.
withImmediateTransaction :: DbConn -> IO a -> IO a
withImmediateTransaction conn action = mask $ \restore -> do
  sqlExecute_ conn "BEGIN IMMEDIATE"
  r <- restore action `onException` ignoringSync (sqlExecute_ conn "ROLLBACK")
  sqlExecute_ conn "COMMIT" `onException` ignoringSync (sqlExecute_ conn "ROLLBACK")
  pure r

-- | Like 'withImmediateTransaction', but for an @action@ that can fail
-- /without/ throwing — rolls back on 'Left' just as surely as on a
-- synchronous exception, and only ever @COMMIT@s on 'Right'.
withImmediateTransactionE :: DbConn -> ExceptT e IO a -> IO (Either e a)
withImmediateTransactionE conn action = mask $ \restore -> do
  sqlExecute_ conn "BEGIN IMMEDIATE"
  result <- restore (runExceptT action) `onException` ignoringSync (sqlExecute_ conn "ROLLBACK")
  case result of
    Left e -> do
      ignoringSync (sqlExecute_ conn "ROLLBACK")
      pure (Left e)
    Right a -> do
      sqlExecute_ conn "COMMIT" `onException` ignoringSync (sqlExecute_ conn "ROLLBACK")
      pure (Right a)

-- | A consistent, point-in-time read-only snapshot across several
-- @SELECT@s on the same 'DbConn': in SQLite's WAL mode, a
-- @BEGIN DEFERRED@ that never writes holds its snapshot open until
-- @COMMIT@, so none of those reads can see a write that lands on a
-- different connection partway through. Same shape as
-- 'withImmediateTransaction' otherwise, but never contends for the
-- write lock.
withReadSnapshot :: DbConn -> IO a -> IO a
withReadSnapshot conn action = mask $ \restore -> do
  sqlExecute_ conn "BEGIN DEFERRED"
  r <- restore action `onException` ignoringSync (sqlExecute_ conn "ROLLBACK")
  sqlExecute_ conn "COMMIT" `onException` ignoringSync (sqlExecute_ conn "ROLLBACK")
  pure r

-- | Never swallows an asynchronous exception (@ThreadKilled@,
-- @UserInterrupt@, ...) — only 'Control.Exception.Safe.tryAny'’s
-- synchronous-only catch, unlike a bare @try \@SomeException@.
ignoringSync :: IO () -> IO ()
ignoringSync io = void (tryAny io)

-- | An opaque, read-only capability: proof that its 'DbConn' is inside
-- an open 'withReadSnapshot', so a repository function that only ever
-- takes a 'ReadTx' can't accidentally be called outside one. The
-- constructor is internal to this module — callers only ever receive
-- one as an argument, via 'withReadTx'.
newtype ReadTx = ReadTx DbConn

-- | Same idea as 'ReadTx', but for a 'withImmediateTransaction'\/
-- 'withImmediateTransactionE' write lock.
newtype WriteTx = WriteTx DbConn

readTxConn :: ReadTx -> DbConn
readTxConn (ReadTx conn) = conn

writeTxConn :: WriteTx -> DbConn
writeTxConn (WriteTx conn) = conn

-- | 'withSpanIO'-wrapped so every read snapshot shows up as its own
-- @"sql:read-tx"@ span in the eventlog, regardless of which function
-- opened it.
withReadTx :: DbConn -> (ReadTx -> IO a) -> IO a
withReadTx conn action = withSpanIO "sql:read-tx" (withReadSnapshot conn (action (ReadTx conn)))

-- | Same eventlog marker as 'withWriteTxE' (@"sql:write-tx"@, both
-- cover the same underlying 'withImmediateTransaction'\/
-- 'withImmediateTransactionE' pair) — see 'withReadTx'.
withWriteTx :: DbConn -> (WriteTx -> IO a) -> IO a
withWriteTx conn action = withSpanIO "sql:write-tx" (withImmediateTransaction conn (action (WriteTx conn)))

withWriteTxE :: DbConn -> (WriteTx -> ExceptT e IO a) -> IO (Either e a)
withWriteTxE conn action = withSpanIO "sql:write-tx" (withImmediateTransactionE conn (action (WriteTx conn)))

-- | A write transaction's own snapshot is, a fortiori, also a valid
-- read snapshot: lets a 'ReadTx'-taking read run from inside a
-- composition that already holds a 'WriteTx', instead of that
-- composition needing a second, nested @BEGIN@ (which SQLite refuses
-- outright) just to read something under its own, already-open write
-- lock.
writeAsRead :: WriteTx -> ReadTx
writeAsRead (WriteTx conn) = ReadTx conn

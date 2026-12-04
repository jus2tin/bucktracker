-- | Explicit SQLite transaction wrappers (Track B §1.3), replacing bare
-- @Database.SQLite.Simple.withTransaction@ (@BEGIN DEFERRED@) on every
-- write path.
--
-- SQLite's deferred transaction only takes its read lock up front; it
-- discovers it needs the write lock the moment the first @INSERT@\/
-- @UPDATE@\/@DELETE@ inside it actually runs, and SQLite refuses to
-- *wait* for that upgrade (waiting could deadlock two simultaneous
-- deferred readers each hoping to become the sole writer) — it fails
-- immediately with @SQLITE_BUSY@ instead, even though @busy_timeout@ is
-- set. 'withImmediateTransaction' avoids that failure mode by asking
-- for the write lock immediately, so a second writer simply waits (up
-- to @busy_timeout@, in FIFO order) instead of erroring out under
-- everyday contention.
module Db.Tx
  ( withImmediateTransaction
  , withImmediateTransactionE
  , withReadSnapshot

    -- * Read\/write capability tokens (AUDIT-21)
  , ReadTx
  , WriteTx
  , readTxConn
  , writeTxConn
  , withReadTx
  , withWriteTx
  , withWriteTxE
  , writeTxAsReadTx
  ) where

import Control.Exception (mask)
import Control.Exception.Safe (onException, tryAny)
import Control.Monad (void)
import Control.Monad.Except (ExceptT, runExceptT)
import Database.SQLite.Simple (Connection, execute_)
import Infra.Trace (withSpanIO)

-- | Every multi-step *write* (an insert/update/delete spanning more
-- than one statement, or a read-then-write precondition check that
-- must see a consistent snapshot) goes through this instead of a bare
-- @withTransaction@ — see the module header. Acquires SQLite's
-- @RESERVED@ write lock immediately (@BEGIN IMMEDIATE@), runs @action@,
-- then commits; on any exception *from either @action@ or the @COMMIT@
-- itself* (AUDIT-21 — a @COMMIT@ failure, e.g. a deferred constraint,
-- used to escape this guard and leave the transaction open on the
-- pooled connection), best-effort rolls back (ignoring any secondary
-- failure from the rollback itself, e.g. the connection already being
-- gone) before re-raising the original exception. 'mask'ed so an
-- asynchronous exception can never land between @BEGIN@\/@COMMIT@ and
-- its matching rollback.
withImmediateTransaction :: Connection -> IO a -> IO a
withImmediateTransaction conn action = mask $ \restore -> do
  execute_ conn "BEGIN IMMEDIATE"
  restore (action >>= \r -> execute_ conn "COMMIT" >> pure r)
    `onException` ignoringSync (execute_ conn "ROLLBACK")

-- | Like 'withImmediateTransaction', but for an @action@ that can fail
-- *without* throwing — rolls back on 'Left' just as surely as on a
-- synchronous exception, and only ever @COMMIT@s on 'Right' (AUDIT-21).
withImmediateTransactionE :: Connection -> ExceptT e IO a -> IO (Either e a)
withImmediateTransactionE conn action = mask $ \restore -> do
  execute_ conn "BEGIN IMMEDIATE"
  result <- restore (runExceptT action) `onException` ignoringSync (execute_ conn "ROLLBACK")
  case result of
    Left e -> do
      ignoringSync (execute_ conn "ROLLBACK")
      pure (Left e)
    Right a -> do
      execute_ conn "COMMIT" `onException` ignoringSync (execute_ conn "ROLLBACK")
      pure (Right a)

-- | A consistent, point-in-time read-only snapshot across several
-- @SELECT@s on the same 'Connection' (e.g. every 'Db.listAllTransactions'/
-- 'Db.listAllAssignments'/'Db.listAccounts' a page render folds
-- together): in SQLite's WAL mode, a @BEGIN DEFERRED@ that never writes
-- holds its snapshot open until @COMMIT@, so none of those reads can
-- see a write that lands on a *different* connection partway through
-- the render. Same shape as 'withImmediateTransaction' otherwise, but
-- never contends for the write lock.
withReadSnapshot :: Connection -> IO a -> IO a
withReadSnapshot conn action = mask $ \restore -> do
  execute_ conn "BEGIN DEFERRED"
  restore (action >>= \r -> execute_ conn "COMMIT" >> pure r)
    `onException` ignoringSync (execute_ conn "ROLLBACK")

-- | Never swallows an asynchronous exception (@ThreadKilled@,
-- @UserInterrupt@, ...) — only 'Control.Exception.Safe.tryAny''s
-- synchronous-only catch, unlike the bare @try \@SomeException@ this
-- replaces (AUDIT-21).
ignoringSync :: IO () -> IO ()
ignoringSync io = void (tryAny io)

-- | An opaque, read-only capability: proof that its 'Connection' is
-- inside an open 'withReadSnapshot', so a @Db.*@ function that only
-- ever takes a 'ReadTx' can't accidentally be called outside one.
-- The constructor is internal to this module — 'Db.*' only ever
-- receives one as an argument, via 'withReadTx'.
newtype ReadTx = ReadTx Connection

-- | Same idea as 'ReadTx', but for a 'withImmediateTransaction'\/
-- 'withImmediateTransactionE' write lock.
newtype WriteTx = WriteTx Connection

readTxConn :: ReadTx -> Connection
readTxConn (ReadTx conn) = conn

writeTxConn :: WriteTx -> Connection
writeTxConn (WriteTx conn) = conn

-- | 'withSpanIO'-wrapped (profiling-and-benchmarks spec §2.2) so every
-- read snapshot shows up as its own @"sql:read-tx"@ span in the
-- eventlog, regardless of which @Db.*@ function opened it.
withReadTx :: Connection -> (ReadTx -> IO a) -> IO a
withReadTx conn action = withSpanIO "sql:read-tx" (withReadSnapshot conn (action (ReadTx conn)))

-- | Same eventlog marker as 'withWriteTxE' (@"sql:write-tx"@, both
-- cover the same underlying 'withImmediateTransaction'\/
-- 'withImmediateTransactionE' pair) — see 'withReadTx'.
withWriteTx :: Connection -> (WriteTx -> IO a) -> IO a
withWriteTx conn action = withSpanIO "sql:write-tx" (withImmediateTransaction conn (action (WriteTx conn)))

withWriteTxE :: Connection -> (WriteTx -> ExceptT e IO a) -> IO (Either e a)
withWriteTxE conn action = withSpanIO "sql:write-tx" (withImmediateTransactionE conn (action (WriteTx conn)))

-- | A write transaction's own snapshot is, a fortiori, also a valid
-- read snapshot (MOD-2): lets a 'ReadTx'-taking Tier-1 read run from
-- inside a composition that already holds a 'WriteTx', instead of that
-- composition needing a second, nested @BEGIN@ (which SQLite refuses
-- outright) just to read something under its own, already-open write
-- lock.
writeTxAsReadTx :: WriteTx -> ReadTx
writeTxAsReadTx (WriteTx conn) = ReadTx conn

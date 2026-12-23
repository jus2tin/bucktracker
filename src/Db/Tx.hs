-- | Explicit SQLite transaction wrappers (Track B §1.3), replacing bare
-- @Database.SQLite.Simple.withTransaction@ (@BEGIN DEFERRED@) on every
-- write path.
--
-- SQLite's deferred transaction only takes its read lock up front; it
-- discovers it needs the write lock the moment the first @INSERT@\/
-- @UPDATE@\/@DELETE@ inside it actually runs, and SQLite refuses to
-- /wait/ for that upgrade (waiting could deadlock two simultaneous
-- deferred readers each hoping to become the sole writer) — it fails
-- immediately with @SQLITE_BUSY@ instead, even though @busy_timeout@ is
-- set. 'Db.Tx.withImmediateTransaction' avoids that failure mode by asking
-- for the write lock immediately, so a second writer simply waits (up
-- to @busy_timeout@, in FIFO order) instead of erroring out under
-- everyday contention.
--
-- A thin re-export: the real, domain-agnostic definition (including the
-- eventlog span markers) lives in @libs/sqlite-tx-cap@'s
-- "Database.SQLite.TxCap.Tx".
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
  , writeAsRead
  ) where

import Database.SQLite.TxCap.Tx
  ( ReadTx
  , WriteTx
  , readTxConn
  , withImmediateTransaction
  , withImmediateTransactionE
  , withReadSnapshot
  , withReadTx
  , withWriteTx
  , withWriteTxE
  , writeAsRead
  , writeTxConn
  )

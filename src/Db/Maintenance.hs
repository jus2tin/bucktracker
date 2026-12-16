-- | Track 7 Step T7-1: GDPR right-to-erasure
-- (@docs\/phases\/gdpr-portable-bundle-spec.md@ §3) — a forensic-clean
-- wipe of every ledger table, distinct from a soft @archived_at@
-- delete (which deliberately keeps a row's bytes around): once
-- 'eraseAllLedgerData' returns, nothing of the previous ledger survives
-- on disk, including in SQLite's own write-ahead log or any freed page
-- a later @VACUUM@ would otherwise leave readable to raw file
-- inspection.
module Db.Maintenance
  ( eraseAllLedgerData
  , eraseAllLedgerDataConn
  , WalCheckpointBusy (..)
  ) where

import Control.Exception.Safe (Exception (displayException), finally, throwIO)
import Control.Monad (when)
import Database.SQLite.Simple (Connection, execute_, query_)
import Db.Handle (DbConn, unwrapDbConn)
import Db.Tx (withImmediateTransaction)

-- | 'eraseAllLedgerData' deleted every row, but another connection kept
-- @PRAGMA wal_checkpoint(TRUNCATE)@ from discarding the @-wal@ file —
-- so erased bytes may still be readable there (AUDIT-42). Never
-- reported as a successful erasure.
data WalCheckpointBusy = WalCheckpointBusy
  deriving stock (Eq, Show)

instance Exception WalCheckpointBusy where
  displayException WalCheckpointBusy =
    "every ledger row was deleted, but another open connection kept the write-ahead log from being cleared, \
    \so erased data may still be recoverable from the -wal file. Close anything else using the database and erase again."

-- | Deletes every row from every ledger table (child tables first, so
-- @PRAGMA foreign_keys = ON@ never rejects a delete), inside one
-- @BEGIN IMMEDIATE@ transaction, with @PRAGMA secure_delete = ON@ set
-- first so SQLite overwrites each deleted row's old bytes with zeroes
-- instead of merely unlinking them from the freelist. @VACUUM@ and
-- @PRAGMA wal_checkpoint(TRUNCATE)@ run only /after/ that transaction
-- commits (a @VACUUM@ cannot run inside an already-open transaction,
-- and a checkpoint must see the @DELETE@s committed to have anything
-- to fold back into the main database file) — together they rebuild
-- the on-disk @.db@ file without the erased pages and discard the
-- @-wal@ file's own copy of them, so no previously-written byte of the
-- erased ledger remains recoverable from either file.
--
-- @secure_delete@ is per-connection state, so it is always switched back
-- OFF afterward (AUDIT-42): @conn@ usually goes back to a pool, where it
-- would otherwise keep zeroing every page it frees for the rest of the
-- process. Throws 'WalCheckpointBusy' when the checkpoint reports it
-- couldn't finish — SQLite signals that only in the pragma's own result
-- row, never as an error.
eraseAllLedgerData :: Connection -> IO ()
eraseAllLedgerData conn =
  (execute_ conn "PRAGMA secure_delete = ON" >> erase) `finally` execute_ conn "PRAGMA secure_delete = OFF"
  where
    erase = do
      withImmediateTransaction conn deleteEveryRow
      execute_ conn "VACUUM"
      checkpoint <- query_ conn "PRAGMA wal_checkpoint(TRUNCATE)" :: IO [(Int, Int, Int)]
      when (any (\(busy, _logPages, _checkpointed) -> busy /= 0) checkpoint) (throwIO WalCheckpointBusy)

    deleteEveryRow = do
      execute_ conn "DELETE FROM api_tokens" -- Track 9: a token is user data, same as every ledger row below
      execute_ conn "DELETE FROM webhooks"
      execute_ conn "DELETE FROM forecast_account_rates"
      execute_ conn "DELETE FROM forecast_rule_overrides"
      execute_ conn "DELETE FROM forecast_events"
      execute_ conn "DELETE FROM forecast_scenarios"
      execute_ conn "DELETE FROM payee_rules"
      execute_ conn "DELETE FROM recurring_rules"
      execute_ conn "DELETE FROM assignments"
      execute_ conn "DELETE FROM transaction_lines"
      execute_ conn "DELETE FROM transactions"
      execute_ conn "DELETE FROM transfers"
      execute_ conn "DELETE FROM category_goals"
      execute_ conn "DELETE FROM accounts" -- before categories: a CreditCard account's own payment_category_id (ON DELETE RESTRICT) still references one
      execute_ conn "DELETE FROM categories"
      execute_ conn "DELETE FROM category_groups"
      execute_ conn "DELETE FROM user_settings"

-- | 'eraseAllLedgerData', through the opaque 'DbConn' boundary instead
-- of a raw 'Connection' — "Api.Settings"'s own @POST \/settings\/erase-ledger@
-- calls this one, never 'eraseAllLedgerData' itself. Note on running
-- under a pool (@docs\/phases\/gdpr-portable-bundle-spec.md@ §4): @VACUUM@
-- needs exclusive access to the connection and cannot run inside an
-- already-open transaction — 'eraseAllLedgerData' itself only ever runs
-- it *after* its own @BEGIN IMMEDIATE@ commits, so calling this on a
-- connection 'Api.Monad.withConnEnv' just checked out of the pool (which
-- never leaves a transaction open across requests) is safe.
eraseAllLedgerDataConn :: DbConn -> IO ()
eraseAllLedgerDataConn dbConn = eraseAllLedgerData (unwrapDbConn dbConn)

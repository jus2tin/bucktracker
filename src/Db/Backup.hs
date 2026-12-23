-- | Backup via SQLite's online backup API (see DECISIONS.md §7): copies
-- the database to another file while the app is still using it, without
-- locking the source against writers (unlike a plain file copy of the
-- .db file). Track B §3.2 hardens this into something safe to run
-- automatically (before a schema migration) and from user-triggered
-- actions (the CLI, the web UI): atomic (a @.tmp@ staging file, renamed
-- into place only once verified), chunked and yielding (never holds the
-- writer lock for the whole copy at once), retried under contention, and
-- always paired with @PRAGMA integrity_check@ before it's trusted.
--
-- A thin re-export: the real, domain-agnostic definition (including
-- 'mkSerializedBackupAction') lives in @libs/sqlite-tx-cap@'s
-- "Database.SQLite.TxCap.Backup".
module Db.Backup
  ( BackupError (..)
  , backupTo
  , onlineStepPages
  , onlineYieldMicros
  , offlineStepPages
  , offlineYieldMicros
  , createTimestampedBackup
  , pruneBackups
  , checkIntegrity
  , mkSerializedBackupAction
  ) where

import Database.SQLite.TxCap.Backup
  ( BackupError (..)
  , backupTo
  , checkIntegrity
  , createTimestampedBackup
  , mkSerializedBackupAction
  , offlineStepPages
  , offlineYieldMicros
  , onlineStepPages
  , onlineYieldMicros
  , pruneBackups
  )

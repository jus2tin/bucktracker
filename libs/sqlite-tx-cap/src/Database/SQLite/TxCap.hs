-- | Convenience top-level re-export of the whole @sqlite-tx-cap@ public
-- API — handles, statement runners, read\/write capability tokens,
-- generic SQL helpers, backup, and migrations.
--
-- "Database.SQLite.TxCap.Pool" is re-exported only for its non-token
-- API (@PoolConfig@, @createPoolWith@, @closePool@, ...): its own
-- @withReadTx@\/@withWriteTx@\/@withWriteTxE@\/@writeAsRead@ share their
-- names with "Database.SQLite.TxCap.Tx"'s connection-scoped versions
-- (same capability, scoped to a pool instead of a single connection),
-- which this module already re-exports — import
-- "Database.SQLite.TxCap.Pool" directly for the pool-scoped ones.
module Database.SQLite.TxCap
  ( module Database.SQLite.TxCap.Error
  , module Database.SQLite.TxCap.Handle
  , module Database.SQLite.TxCap.Exec
  , module Database.SQLite.TxCap.Tx
  , module Database.SQLite.TxCap.Sql
  , module Database.SQLite.TxCap.Backup

    -- * "Database.SQLite.TxCap.Migrations"
  , MigrationError (..)
  , runMigrationsFrom
  , hasPendingUpgradeIn
  , fkRebuildMarker

    -- * "Database.SQLite.TxCap.Pool", minus its pool-scoped capability
    -- tokens (see the module header)
  , Pool
  , PoolConfig (..)
  , defaultPoolConfigFor
  , createPoolWith
  , withConnection
  , closePool
  , PreMigrationBackupFailed (..)
  , MaintenanceMode (..)
  , MaintenanceOpenError (..)
  , openExistingForMaintenance
  ) where

import Database.SQLite.TxCap.Backup
import Database.SQLite.TxCap.Error
import Database.SQLite.TxCap.Exec
import Database.SQLite.TxCap.Handle
import Database.SQLite.TxCap.Migrations (MigrationError (..), fkRebuildMarker, hasPendingUpgradeIn, runMigrationsFrom)
import Database.SQLite.TxCap.Pool
  ( MaintenanceMode (..)
  , MaintenanceOpenError (..)
  , Pool
  , PoolConfig (..)
  , PreMigrationBackupFailed (..)
  , closePool
  , createPoolWith
  , defaultPoolConfigFor
  , openExistingForMaintenance
  , withConnection
  )
import Database.SQLite.TxCap.Sql
import Database.SQLite.TxCap.Tx

-- | Migration runner: on startup, automatically applies every not-yet-
-- applied @.sql@ file from @migrations/@ (see DECISIONS.md §7).
--
-- The files themselves are cabal @data-files@; their location on disk
-- comes from the generated @Paths_bucktracker@ module — that works both
-- in a local @stack build@/@stack test@ (resolves to the directory in
-- the checkout then) and after a real install, with no TemplateHaskell.
--
-- A thin, Bucktracker-specific facade: the real, domain-agnostic
-- migration runner (parameterized over the migrations directory) lives
-- in @libs/sqlite-tx-cap@'s "Database.SQLite.TxCap.Migrations"; this
-- module only supplies @\<getDataDir\>\/migrations@ to it.
module Db.Migrations
  ( runMigrations
  , applyMigration
  , hasPendingUpgrade
  , MigrationError (..)
  , runMigrationsFrom
  , hasPendingUpgradeIn
  , fkRebuildMarker
  ) where

import Database.SQLite.TxCap.Migrations
  ( MigrationError (..)
  , applyMigration
  , fkRebuildMarker
  , hasPendingUpgradeIn
  , runMigrationsFrom
  )
import Db.Handle (DbConn)
import Paths_bucktracker (getDataDir)
import System.FilePath ((</>))

-- | 'data-files: migrations/*.sql' in package.yaml keeps that relative
-- path under the datadir: the .sql files live in
-- @<getDataDir>/migrations/@, not in the datadir itself.
migrationsDir :: IO FilePath
migrationsDir = (</> "migrations") <$> getDataDir

-- | Creates the @schema_migrations@ table if needed, then applies every
-- not-yet-applied migration, in filename order (hence the numbered
-- prefixes like @0001_initial.sql@). Each migration runs in its own
-- transaction: all or nothing per file.
--
-- Fails with a 'Database.SQLite.Simple.SQLError' if a migration is
-- broken — deliberately no attempt at recovery; a broken schema should
-- make the app stop outright, not start up half-working.
runMigrations :: DbConn -> IO ()
runMigrations conn = migrationsDir >>= \dir -> runMigrationsFrom dir conn

-- | 'True' iff @schema_migrations@ already has at least one applied
-- migration /and/ at least one @.sql@ file in @migrations\/@ is not yet
-- among them — i.e. this is a genuine upgrade of an existing database,
-- not its very first-ever open. Deliberately not based on the db
-- file's size: 'Db.Pool.createPool' sets @PRAGMA journal_mode = WAL@
-- (which writes a header to a brand-new file) before this ever runs, so
-- a size check alone would wrongly treat every fresh database as
-- needing an upgrade backup.
hasPendingUpgrade :: DbConn -> IO Bool
hasPendingUpgrade conn = migrationsDir >>= \dir -> hasPendingUpgradeIn dir conn

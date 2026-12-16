-- | Migration runner: on startup, automatically applies every not-yet-
-- applied @.sql@ file from @migrations/@ (see DECISIONS.md §7).
--
-- The files themselves are cabal @data-files@; their location on disk
-- comes from the generated 'Paths_bucktracker' module — that works both
-- in a local @stack build@/@stack test@ (resolves to the directory in
-- the checkout then) and after a real install, with no TemplateHaskell.
module Db.Migrations
  ( runMigrations
  , applyMigration
  , hasPendingUpgrade
  , InvalidMigrationEncoding (..)
  , ForeignKeyViolationAfterMigration (..)
  , LegacyPreSquashDatabase (..)
  ) where

import Control.Exception (Exception, throwIO)
import Control.Exception.Safe (finally)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Time (getCurrentTime)
import Database.SQLite.Simple (Only (Only), Query (Query), connectionHandle)
import qualified Database.SQLite3 as Raw
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (</>))

import Db.Exec (traceSlowQuery)
import Db.Handle (DbConn, dbConnSqlTraceMs, unwrapDbConn)
import Db.Sql (sqlExecute, sqlExecute_, sqlQuery_)
import Db.Tx (withImmediateTransaction)
import Paths_bucktracker (getDataDir)

-- | Creates the @schema_migrations@ table if needed, then applies every
-- not-yet-applied migration, in filename order (hence the numbered
-- prefixes like @0001_initial.sql@). Each migration runs in its own
-- transaction: all or nothing per file.
--
-- Fails with a 'Database.SQLite.Simple.SQLError' if a migration is
-- broken — deliberately no attempt at recovery; a broken schema should
-- make the app stop outright, not start up half-working.
runMigrations :: DbConn -> IO ()
runMigrations conn = do
  ensureMigrationsTable conn
  applied <- appliedMigrations conn
  rejectLegacyPreSquashDatabase applied
  -- 'data-files: migrations/*.sql' in package.yaml keeps that relative
  -- path under the datadir: the .sql files live in
  -- @<getDataDir>/migrations/@, not in the datadir itself.
  migrationsDir <- (</> "migrations") <$> getDataDir
  pendingFiles <-
    sort . filter (\f -> takeExtension f == ".sql") <$> listDirectory migrationsDir
  forM_ pendingFiles $ \fileName ->
    unless (fileName `Set.member` applied) $
      applyMigration conn migrationsDir fileName

-- | 'True' iff @schema_migrations@ already has at least one applied
-- migration /and/ at least one @.sql@ file in @migrations\/@ is not yet
-- among them — i.e. this is a genuine upgrade of an existing database,
-- not its very first-ever open. Deliberately not based on the db
-- file's size: 'Db.Pool.createPool' sets @PRAGMA journal_mode = WAL@
-- (which writes a header to a brand-new file) before this ever runs, so
-- a size check alone would wrongly treat every fresh database as
-- needing an upgrade backup.
hasPendingUpgrade :: DbConn -> IO Bool
hasPendingUpgrade conn = do
  ensureMigrationsTable conn
  applied <- appliedMigrations conn
  if Set.null applied
    then pure False
    else do
      migrationsDir <- (</> "migrations") <$> getDataDir
      allFiles <- sort . filter (\f -> takeExtension f == ".sql") <$> listDirectory migrationsDir
      pure (any (`Set.notMember` applied) allFiles)

ensureMigrationsTable :: DbConn -> IO ()
ensureMigrationsTable conn =
  sqlExecute_
    conn
    "CREATE TABLE IF NOT EXISTS schema_migrations \
    \(filename TEXT PRIMARY KEY CHECK (length(filename) > 0), applied_at TEXT NOT NULL) \
    \STRICT, WITHOUT ROWID"

appliedMigrations :: DbConn -> IO (Set.Set FilePath)
appliedMigrations conn = do
  rows <- sqlQuery_ conn "SELECT filename FROM schema_migrations" :: IO [Only Text.Text]
  pure (Set.fromList [Text.unpack fileName | Only fileName <- rows])

-- | Thrown by 'runMigrations' when @schema_migrations@ already carries
-- at least one legacy pre-squash filename (@0002_*.sql@..@0012_*.sql@,
-- Track 8) — such a database predates the squashed, @STRICT@\/
-- @WITHOUT ROWID@ @0001_initial.sql@ this module now ships, and there is
-- no migration file left in @migrations\/@ that could carry it forward
-- (they were deleted, not merely renumbered). Carries the matching
-- legacy filenames purely for the message; recovery is always one of
-- the two actions named in 'Show': re-export\/re-import through the
-- portable JSON archive format ("Db.Archive", schema-version-agnostic),
-- or start over on a scratch dev database via @--reset-db --yes-i-am-sure@.
newtype LegacyPreSquashDatabase = LegacyPreSquashDatabase [FilePath]

instance Show LegacyPreSquashDatabase where
  show (LegacyPreSquashDatabase legacyFiles) =
    "bucktracker: this database was created by a pre-squash schema ("
      <> show legacyFiles
      <> ") that migrations/0001_initial.sql (Track 8) can no longer upgrade in place. \
         \Either export its ledger with --export-archive before upgrading bucktracker, then \
         \re-import it with --import-archive afterward, or, for a disposable dev database only, \
         \wipe it outright with --reset-db --yes-i-am-sure."

instance Exception LegacyPreSquashDatabase

-- | The exact filenames of the 11 pre-squash migrations that once
-- existed under @migrations\/@ (Track 8) and were deleted outright, not
-- merely renumbered -- matched by full filename rather than by numeric
-- prefix (AUDIT T8-01), since a later track's own @0002_*.sql@ (e.g.
-- Track 9's @0002_api_tokens_and_webhooks.sql@) would otherwise collide
-- with the old @0002@..@0012@ prefix range and be wrongly rejected as
-- legacy on every subsequent startup.
legacyPreSquashFilenames :: Set.Set FilePath
legacyPreSquashFilenames =
  Set.fromList
    [ "0002_import_index_and_constraints.sql"
    , "0003_account_iban.sql"
    , "0004_recurring_rules.sql"
    , "0005_schema_check_constraints.sql"
    , "0006_ux_ordering_and_reconciled_at.sql"
    , "0007_forecast_scenarios.sql"
    , "0008_payee_rules.sql"
    , "0009_user_settings.sql"
    , "0010_category_rollover_policies.sql"
    , "0011_category_goals.sql"
    , "0012_credit_card_accounts.sql"
    ]

-- | Fails outright (never a silent, partial upgrade) the moment
-- @schema_migrations@ already names a pre-squash migration file this
-- version of bucktracker no longer ships -- see 'LegacyPreSquashDatabase'.
rejectLegacyPreSquashDatabase :: Set.Set FilePath -> IO ()
rejectLegacyPreSquashDatabase applied =
  unless (null legacyApplied) (throwIO (LegacyPreSquashDatabase legacyApplied))
  where
    legacyApplied = sort (Set.toList (Set.intersection applied legacyPreSquashFilenames))

-- | Thrown if a migration file isn't valid UTF-8, instead of silently
-- mis-decoding it using whatever the system locale happens to be (e.g.
-- CP850 on Windows) — DECISIONS.md §8, H-4. Not a silent, wrong default
-- (that could corrupt a future migration with real non-ASCII content);
-- a plain 'error' would in turn break the total-functions rule. This is
-- the IO equivalent: an explicit, typed, catchable exception.
newtype InvalidMigrationEncoding = InvalidMigrationEncoding FilePath
  deriving stock (Show)
instance Exception InvalidMigrationEncoding

-- | A migration file containing this exact comment text needs
-- @PRAGMA foreign_keys = OFF@ for its own table rebuild (Step SET-4,
-- @migrations\/0012_credit_card_accounts.sql@): that pragma, unlike
-- @PRAGMA defer_foreign_keys@, is a documented no-op once a transaction
-- is already open, so it has to be set *before* 'applyMigration' opens
-- this file's own @BEGIN IMMEDIATE@, never from inside the migration
-- SQL itself.
fkRebuildMarker :: Text.Text
fkRebuildMarker = "REQUIRES-FOREIGN-KEYS-OFF"

-- | Thrown when a 'fkRebuildMarker' migration's rebuild leaves a
-- dangling foreign key behind — @PRAGMA foreign_key_check@, run right
-- after that migration's own @COMMIT@, found at least one violation.
-- Deliberately no attempt at recovery (module header): a schema left in
-- that state should stop the app outright, not start up half-working.
newtype ForeignKeyViolationAfterMigration = ForeignKeyViolationAfterMigration FilePath
  deriving stock (Show)
instance Exception ForeignKeyViolationAfterMigration

-- | Runs the whole file (which can contain multiple @;@-separated
-- statements) via direct-sqlite's 'Raw.exec' — sqlite-simple's own
-- 'execute_' only prepares one statement and would silently ignore the
-- rest of the file.
--
-- Reads the file as raw bytes and decodes them as UTF-8 explicitly
-- ('decodeUtf8''), rather than 'Data.Text.IO.readFile' (which decodes
-- using the system locale encoding — wrong, and not even consistent
-- across machines).
--
-- A 'fkRebuildMarker' file additionally toggles @PRAGMA foreign_keys@
-- off for the duration of the rebuild (outside the transaction the rest
-- of this function opens — see that marker's own Haddock) and verifies
-- @PRAGMA foreign_key_check@ comes back clean immediately after COMMIT,
-- before turning enforcement back on.
--
-- AUDIT SET4-02: that re-enable runs inside 'Control.Exception.Safe.finally'
-- (@safe-exceptions@, DECISIONS.md D-3B), not as a last, unguarded
-- statement — a SQL error from 'Raw.exec' or a thrown
-- 'ForeignKeyViolationAfterMigration' used to skip straight over it,
-- silently leaving foreign-key enforcement disabled on @conn@ for
-- everything the caller does afterward (including, for a caller that
-- catches the exception and carries on, every future write on that same
-- connection).
applyMigration :: DbConn -> FilePath -> FilePath -> IO ()
applyMigration conn migrationsDir fileName = do
  bytes <- BS.readFile (migrationsDir </> fileName)
  sql <- either (const (throwIO (InvalidMigrationEncoding fileName))) pure (decodeUtf8' bytes)
  let needsFkOff = fkRebuildMarker `Text.isInfixOf` sql
      runBody = do
        withImmediateTransaction conn $ do
          -- Labelled with the file's name, not its text: the script is
          -- many statements long, and the name is what identifies it.
          traceSlowQuery (dbConnSqlTraceMs conn) (Query ("-- migration " <> Text.pack fileName)) $
            Raw.exec (connectionHandle (unwrapDbConn conn)) sql
          now <- getCurrentTime
          sqlExecute
            conn
            "INSERT INTO schema_migrations (filename, applied_at) VALUES (?, ?)"
            (Text.pack fileName, now)
        when needsFkOff $ do
          violations <- sqlQuery_ conn "PRAGMA foreign_key_check" :: IO [(Text.Text, Int, Text.Text, Int)]
          unless (null violations) (throwIO (ForeignKeyViolationAfterMigration fileName))
  if needsFkOff
    then
      finally
        (sqlExecute_ conn "PRAGMA foreign_keys = OFF" >> runBody)
        (sqlExecute_ conn "PRAGMA foreign_keys = ON")
    else runBody

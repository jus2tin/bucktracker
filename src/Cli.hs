-- | The @bucktracker-exe@ command line (MOD-2): parsed in
-- @app\/Main.hs@ *before* the environment is, so @--help@\/@--version@
-- always exit @0@ cleanly, even when an env var 'Config.parseEnvConfig'
-- would otherwise reject is already set. Kept in the library (not
-- @app\/@) purely so "CliSpec" can exercise 'cliParserInfo' directly
-- with @optparse-applicative@'s own 'Options.Applicative.execParserPure',
-- without needing to drive a real process.
module Cli
  ( Cmd (..)
  , CmdAction (..)
  , BackupDest (..)
  , ImportMode (..)
  , McpWriteMode (..)
  , cliParserInfo
  , resolveConfig
  ) where

import Config (Config (Config), ConfigError, PartialConfig (..), dbPathVar, parseEnvConfig, parsePort, portVar, validateDbPath)
import Data.Maybe (fromMaybe, isJust)
import Options.Applicative

-- | @--backup@'s own, optional positional argument: 'DefaultBackupDest'
-- for a bare @--backup@ (a timestamped, retention-pruned path chosen
-- for the caller), 'BackupDestAt' for @--backup DEST@.
data BackupDest
  = DefaultBackupDest
  | BackupDestAt FilePath
  deriving stock (Eq, Show)

-- | @--import-archive@'s own required mode flag (Track 7 Step T7-1):
-- never a silent merge with whatever is already in the target database
-- — 'IntoEmpty' refuses outright unless the target already has no
-- ledger data of its own, 'ReplaceWithBackup' takes a verified
-- pre-import backup (via "Db.Backup") and erases the target first
-- (via "Db.Maintenance"), so either way the import always starts from
-- a genuinely empty database.
data ImportMode = IntoEmpty | ReplaceWithBackup
  deriving stock (Eq, Show)

-- | @--mcp@'s own write gate (Track 9 Step API-4): 'McpReadOnly' (the
-- default) exposes only the four read tools; 'McpAllowWrites'
-- (@--mcp --allow-writes@) additionally exposes the three guarded
-- write tools. A dedicated sum type rather than a bare 'Bool'
-- (CLAUDE.md "Total functions only" — make illegal states
-- unrepresentable): a call site reads @McpAllowWrites@, not a naked
-- @True@ whose meaning depends on remembering this flag's polarity.
data McpWriteMode = McpReadOnly | McpAllowWrites
  deriving stock (Eq, Show)

-- | Which of the exclusive one-shot actions to run — 'Serve' (the
-- default, when none of the others is given) starts the Warp server;
-- every other variant runs once and exits, never starting it.
data CmdAction
  = Serve
  | InitDb
  | IntegrityCheck
  | Backup BackupDest
  | ExportArchive FilePath
  | ImportArchive FilePath ImportMode
  | EraseLedger
  | ResetDb
  | McpServer McpWriteMode
  deriving stock (Eq, Show)

-- | The whole parsed command line: one 'CmdAction', plus the two
-- @--port@\/@--db-path@ overrides every action can take regardless
-- (applied on top of whatever the environment says, see
-- 'resolveConfig').
data Cmd = Cmd
  { cmdAction         :: CmdAction
  , cmdPortOverride   :: Maybe Int
  , cmdDbPathOverride :: Maybe FilePath
  } deriving stock (Eq, Show)

-- | Merges the command line over the environment over the defaults
-- (AUDIT-42). A variable this run has no use for is never even
-- validated: @BUCKTRACKER_PORT@ for anything but 'Serve' (no other action
-- binds a port, so a typo there must not block e.g. @--backup@ or an
-- MCP client's @--mcp@), and either variable once its own flag overrides
-- it. Pure, so "ConfigSpec" can cover every combination without a
-- process; @app\/Main.hs@ supplies the real environment and default path.
resolveConfig :: Cmd -> FilePath -> [(String, String)] -> Either ConfigError Config
resolveConfig cmd dbPathDefault env = do
  fromEnv <- parseEnvConfig (filter ((`notElem` unusedVars) . fst) env)
  pure $
    Config
      (fromMaybe (fromMaybe 8080 fromEnv.port) cmd.cmdPortOverride)
      (fromMaybe (fromMaybe dbPathDefault fromEnv.dbPath) cmd.cmdDbPathOverride)
      fromEnv.sqlTraceMs
  where
    unusedVars =
      [portVar | cmd.cmdAction /= Serve || isJust cmd.cmdPortOverride]
        ++ [dbPathVar | isJust cmd.cmdDbPathOverride]

-- | @optparse-applicative@'s own @--help@\/@--version@ handling
-- ('helper', 'infoOption') already calls 'System.Exit.exitSuccess'
-- once it prints either, so @app\/Main.hs@ needs no special case for
-- them beyond running this parser first.
cliParserInfo :: ParserInfo Cmd
cliParserInfo =
  info
    (cliParser <**> helper <**> versionOption)
    ( fullDesc
        <> header "bucktracker-exe — personal zero-based / envelope budget tracker"
        <> progDesc "Starts the Warp server by default; see the flags below for one-shot maintenance commands."
    )

versionOption :: Parser (a -> a)
versionOption =
  infoOption "bucktracker-exe 0.1.0.0" (long "version" <> help "Show the version number and exit")

cliParser :: Parser Cmd
cliParser = Cmd <$> actionParser <*> portOption <*> dbPathOption

-- | Exactly one of these per invocation (optparse-applicative tries
-- each alternative in order, backtracking on failure) — 'Serve' is
-- what a bare @bucktracker-exe@, with none of the others given, falls
-- through to; 'serveCommand' (MOD2-04) accepts the same 'Serve' when
-- spelled out explicitly as @bucktracker-exe serve@, for a caller
-- (a shell script, a systemd unit) that prefers naming the default
-- action rather than relying on it being implicit.
actionParser :: Parser CmdAction
actionParser =
  serveCommand
    <|> initDbFlag
    <|> integrityCheckFlag
    <|> backupFlag
    <|> exportArchiveFlag
    <|> importArchiveCommand
    <|> eraseLedgerCommand
    <|> resetDbCommand
    <|> mcpCommand
    <|> pure Serve
  where
    serveCommand = argument serveReader (metavar "serve" <> help "Start the Warp server (the default when no command is given)")
    serveReader = eitherReader (\s -> if s == "serve" then Right Serve else Left ("unknown command: " <> s))
    initDbFlag =
      flag' InitDb (long "init-db" <> help "Create the database file (if missing) and apply every migration, then exit")
    integrityCheckFlag =
      flag' IntegrityCheck (long "integrity-check" <> help "Run PRAGMA integrity_check on the database and exit")
    backupFlag =
      (\() dest -> Backup (maybe DefaultBackupDest BackupDestAt dest))
        <$> flag' () (long "backup" <> help "Create a verified backup and exit (optionally at DEST)")
        <*> optional (strArgument (metavar "DEST" <> help "Backup destination path (default: a timestamped path alongside the database)"))
    exportArchiveFlag =
      ExportArchive
        <$> strOption
          ( long "export-archive"
              <> metavar "PATH"
              <> help "Export the complete ledger as a portable, hash-verified JSON archive to PATH, then exit"
          )
    importArchiveCommand =
      ImportArchive
        <$> strOption
          ( long "import-archive"
              <> metavar "PATH"
              <> help "Restore the complete ledger from a portable JSON archive at PATH, then exit"
          )
        <*> importModeOption
    importModeOption =
      flag' IntoEmpty (long "into-empty" <> help "Reject the import unless the target database is already empty of ledger data")
        <|> flag'
          ReplaceWithBackup
          (long "replace-with-backup" <> help "Back up the target database, erase it, then import (irreversible without the backup)")
    eraseLedgerCommand =
      (\() () -> EraseLedger)
        <$> flag'
          ()
          ( long "erase-ledger"
              <> help "Permanently erase every ledger table (GDPR right to erasure) -- requires --confirm-erase too, then exits"
          )
        <*> flag' () (long "confirm-erase" <> help "Confirms --erase-ledger, guarding against an accidental invocation")
    resetDbCommand =
      (\() () -> ResetDb)
        <$> flag'
          ()
          ( long "reset-db"
              <> help "Back up (if the file exists), then delete and recreate the database from scratch -- requires --yes-i-am-sure too, then exits"
          )
        <*> flag' () (long "yes-i-am-sure" <> help "Confirms --reset-db, guarding against an accidental invocation")
    -- @--allow-writes@ is only ever declared inside this one
    -- alternative, alongside the @--mcp@ flag' it's sequenced after
    -- (mirroring @--erase-ledger --confirm-erase@/@--reset-db
    -- --yes-i-am-sure@ above): a bare @--allow-writes@ with no @--mcp@
    -- never matches this whole alternative, leaves that flag
    -- unconsumed by every other one, and so fails the parse outright
    -- rather than being silently ignored.
    mcpCommand =
      (\() writeMode -> McpServer writeMode)
        <$> flag' () (long "mcp" <> help "Run a local MCP (Model Context Protocol) JSON-RPC server over stdin/stdout, then exit at EOF")
        <*> mcpWriteModeOption
    mcpWriteModeOption =
      flag
        McpReadOnly
        McpAllowWrites
        ( long "allow-writes"
            <> help "Also expose the MCP server's guarded write tools (record_quick_expense/propose_payee_categorization_rule/cover_overspent_envelope) -- requires --mcp"
        )

-- | Shares 'Config.parsePort' with @BUCKTRACKER_PORT@ itself
-- (MOD2-02): a bad @--port@ used to pass @optparse-applicative@'s bare
-- 'auto' reader (any 'Int', including @0@ or @99999@, or even a hex or
-- parenthesized literal via 'Text.Read.readEither') and only fail much
-- later, obscurely, at Warp's own @bind@ — this rejects it right here
-- instead, with 'Config.parsePort''s own message.
portOption :: Parser (Maybe Int)
portOption =
  optional (option portReader (long "port" <> metavar "PORT" <> help "Override BUCKTRACKER_PORT for this run (1-65535)"))
  where
    portReader = eitherReader parsePort

-- | Shares 'Config.validateDbPath' with @BUCKTRACKER_DB_PATH@ itself
-- (MOD2-02): an empty/whitespace-only @--db-path@ used to pass through
-- unchecked, bypassing the same guard 'Config.parseEnvConfig' applies to
-- the environment variable.
dbPathOption :: Parser (Maybe FilePath)
dbPathOption =
  optional (option dbPathReader (long "db-path" <> metavar "PATH" <> help "Override BUCKTRACKER_DB_PATH for this run (non-empty)"))
  where
    dbPathReader = eitherReader validateDbPath

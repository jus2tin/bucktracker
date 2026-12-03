-- | The @bucktracker-exe@ command line (MOD-2): parsed in
-- @app\/Main.hs@ *before* 'Config.loadConfig', so @--help@\/@--version@
-- always exit @0@ cleanly, even when an env var 'Config.loadConfig'
-- would otherwise reject is already set. Kept in the library (not
-- @app\/@) purely so "CliSpec" can exercise 'cliParserInfo' directly
-- with @optparse-applicative@'s own 'Options.Applicative.execParserPure',
-- without needing to drive a real process.
module Cli
  ( Cmd (..)
  , CmdAction (..)
  , BackupDest (..)
  , cliParserInfo
  ) where

import Options.Applicative

-- | @--backup@'s own, optional positional argument: 'DefaultBackupDest'
-- for a bare @--backup@ (a timestamped, retention-pruned path chosen
-- for the caller), 'BackupDestAt' for @--backup DEST@.
data BackupDest
  = DefaultBackupDest
  | BackupDestAt FilePath
  deriving stock (Eq, Show)

-- | Which of the exclusive one-shot actions to run — 'Serve' (the
-- default, when none of the others is given) starts the Warp server;
-- every other variant runs once and exits, never starting it.
data CmdAction
  = Serve
  | InitDb
  | IntegrityCheck
  | Backup BackupDest
  deriving stock (Eq, Show)

-- | The whole parsed command line: one 'CmdAction', plus the two
-- @--port@\/@--db-path@ overrides every action can take regardless
-- (applied on top of whatever 'Config.loadConfig' reads from the
-- environment).
data Cmd = Cmd
  { cmdAction         :: CmdAction
  , cmdPortOverride   :: Maybe Int
  , cmdDbPathOverride :: Maybe FilePath
  } deriving stock (Eq, Show)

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
-- through to.
actionParser :: Parser CmdAction
actionParser = initDbFlag <|> integrityCheckFlag <|> backupFlag <|> pure Serve
  where
    initDbFlag =
      flag' InitDb (long "init-db" <> help "Create the database file (if missing) and apply every migration, then exit")
    integrityCheckFlag =
      flag' IntegrityCheck (long "integrity-check" <> help "Run PRAGMA integrity_check on the database and exit")
    backupFlag =
      (\() dest -> Backup (maybe DefaultBackupDest BackupDestAt dest))
        <$> flag' () (long "backup" <> help "Create a verified backup and exit (optionally at DEST)")
        <*> optional (strArgument (metavar "DEST" <> help "Backup destination path (default: a timestamped path alongside the database)"))

portOption :: Parser (Maybe Int)
portOption =
  optional (option auto (long "port" <> metavar "PORT" <> help "Override BUCKTRACKER_PORT for this run"))

dbPathOption :: Parser (Maybe FilePath)
dbPathOption =
  optional (strOption (long "db-path" <> metavar "PATH" <> help "Override BUCKTRACKER_DB_PATH for this run"))

-- | Application configuration, loaded from environment variables.
--
-- See DECISIONS.md §7: a platform-independent default DB path via the
-- XDG data directory (on Windows %APPDATA%\bucktracker\, on Linux
-- usually ~/.local/share/bucktracker/). Reading the environment
-- ('readConfigEnv') is separate from validating it ('parseEnvConfig',
-- pure); each number is parsed via 'Domain.Parse.parseStrictInt'
-- (AUDIT-36) rather than 'Text.Read.readEither', which silently accepts
-- hex (@"0x1F90"@) and parenthesized (@"(8080)"@) literals and wraps an
-- out-of-range value modulo @2^64@ instead of rejecting it outright.
module Config
  ( Config (..)
  , PartialConfig (..)
  , ConfigError (..)
  , configErrorText
  , parseEnvConfig
  , readConfigEnv
  , portVar
  , dbPathVar
  , defaultDbPath
  , parsePort
  , validateDbPath
  , parseSqlTraceMs
  ) where

import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.Maybe (catMaybes)
import qualified Data.Text as Text
import Domain.Parse (parseStrictInt)
import System.Directory (XdgDirectory (XdgData), getXdgDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

data Config = Config
  { configPort       :: Int
  , configDbPath     :: FilePath
  , configSqlTraceMs :: Maybe Int
  } deriving stock (Eq, Show)

-- | Whatever subset of the environment was actually set, already
-- validated — defaults and CLI overrides are merged on top separately
-- ('Cli.resolveConfig').
data PartialConfig = PartialConfig
  { dbPath     :: Maybe FilePath
  , port       :: Maybe Int
  , sqlTraceMs :: Maybe Int
  } deriving stock (Eq, Show)

-- | A variable that was set, but to something unusable.
data ConfigError = ConfigError
  { variable :: String
  , reason   :: String
  } deriving stock (Eq, Show)

-- | The one-line rejection @app\/Main.hs@ prints to stderr.
configErrorText :: ConfigError -> String
configErrorText err = "invalid " <> err.variable <> ": " <> err.reason

-- | Validates every @BUCKTRACKER_*@ variable present in @env@, stopping
-- at the first bad one (AUDIT-42: pure, so no caller is forced through
-- 'System.Exit.exitFailure' just to read configuration). An absent
-- variable is 'Nothing', never an error.
parseEnvConfig :: [(String, String)] -> Either ConfigError PartialConfig
parseEnvConfig env =
  PartialConfig
    <$> parseVar validateDbPath dbPathVar
    <*> parseVar parsePort portVar
    <*> parseVar parseSqlTraceMs sqlTraceMsVar
  where
    parseVar :: (String -> Either String a) -> String -> Either ConfigError (Maybe a)
    parseVar parser name = first (ConfigError name) (traverse parser (lookup name env))

portVar, dbPathVar, sqlTraceMsVar :: String
portVar = "BUCKTRACKER_PORT"
dbPathVar = "BUCKTRACKER_DB_PATH"
sqlTraceMsVar = "BUCKTRACKER_SQL_TRACE_MS"

-- | Just the variables 'parseEnvConfig' knows about, looked up one by
-- one: 'lookupEnv' matches names case-insensitively on Windows, which a
-- plain 'System.Environment.getEnvironment' dump would not.
readConfigEnv :: IO [(String, String)]
readConfigEnv = catMaybes <$> traverse (\name -> fmap (name,) <$> lookupEnv name) [portVar, dbPathVar, sqlTraceMsVar]

-- | A usable trace threshold is a positive number of milliseconds, no
-- more than a day (AUDIT-36 bound, mirroring 'Config.parsePort'’s own
-- range check) — zero or negative would either fire on every single
-- query or never make sense as "slower than this", so both are
-- rejected rather than silently clamped.
parseSqlTraceMs :: String -> Either String Int
parseSqlTraceMs s = case parseStrictInt 1 86400000 (Text.pack s) of
  Just n  -> Right n
  Nothing -> Left ("BUCKTRACKER_SQL_TRACE_MS must be a positive integer (milliseconds), got " <> show s)

-- | A usable Warp port is a positive 16-bit value — anything else would
-- fail at @setPort@/@bind@ anyway, but with a far less legible error.
parsePort :: String -> Either String Int
parsePort s = case parseStrictInt 1 65535 (Text.pack s) of
  Just p  -> Right p
  Nothing -> Left ("BUCKTRACKER_PORT must be between 1 and 65535, got " <> show s)

-- | Rejects an empty or all-whitespace @BUCKTRACKER_DB_PATH@: SQLite
-- would otherwise either open an in-memory database (@""@) or a
-- surprising file named after the whitespace itself, neither of which
-- is ever what was intended.
validateDbPath :: String -> Either String FilePath
validateDbPath s
  | all isSpace s = Left "BUCKTRACKER_DB_PATH must not be empty or whitespace-only"
  | otherwise = Right s

-- | Where the database lives when neither @--db-path@ nor
-- @BUCKTRACKER_DB_PATH@ says otherwise.
defaultDbPath :: IO FilePath
defaultDbPath = do
  dataDir <- getXdgDirectory XdgData "bucktracker"
  pure (dataDir </> "bucktracker.db")

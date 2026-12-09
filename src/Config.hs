-- | Application configuration, loaded from environment variables.
--
-- See DECISIONS.md §7: a platform-independent default DB path via the
-- XDG data directory (on Windows %APPDATA%\bucktracker\, on Linux
-- usually ~/.local/share/bucktracker/). Each variable is read with
-- 'System.Environment.lookupEnv' and parsed via 'Domain.Parse.parseStrictInt'
-- (AUDIT-36) rather than 'Text.Read.readEither', which silently accepts
-- hex (@"0x1F90"@) and parenthesized (@"(8080)"@) literals and wraps an
-- out-of-range value modulo @2^64@ instead of rejecting it outright.
module Config
  ( Config (..)
  , loadConfig
  , parsePort
  , validateDbPath
  , parseSqlTraceMs
  ) where

import Data.Char (isSpace)
import qualified Data.Text as Text
import Domain.Parse (parseStrictInt)
import System.Directory (XdgDirectory (XdgData), getXdgDirectory)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

data Config = Config
  { configPort       :: Int
  , configDbPath     :: FilePath
  , configSqlTraceMs :: Maybe Int
  } deriving stock (Eq, Show)

-- | Reads BUCKTRACKER_PORT, BUCKTRACKER_DB_PATH and
-- BUCKTRACKER_SQL_TRACE_MS; prints the rejection reason to stderr and
-- stops the process if a variable is set but invalid. All three have a
-- default, so in practice the app starts without anything needing to
-- be set.
loadConfig :: IO Config
loadConfig = do
  dbPathDefault <- defaultDbPath
  port <- readEnvWith parsePort "BUCKTRACKER_PORT" 8080
  dbPath <- readEnvWith validateDbPath "BUCKTRACKER_DB_PATH" dbPathDefault
  sqlTraceMs <- lookupEnv "BUCKTRACKER_SQL_TRACE_MS" >>= traverse (requireValid parseSqlTraceMs "BUCKTRACKER_SQL_TRACE_MS")
  pure (Config port dbPath sqlTraceMs)
  where
    readEnvWith parser name def = lookupEnv name >>= maybe (pure def) (requireValid parser name)
    requireValid parser name raw = case parser raw of
      Right v -> pure v
      Left err -> hPutStrLn stderr ("bucktracker: invalid " <> name <> ": " <> err) >> exitFailure

-- | A usable trace threshold is a positive number of milliseconds, no
-- more than a day (AUDIT-36 bound, mirroring 'Config.parsePort''s own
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

defaultDbPath :: IO FilePath
defaultDbPath = do
  dataDir <- getXdgDirectory XdgData "bucktracker"
  pure (dataDir </> "bucktracker.db")

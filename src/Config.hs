-- | Application configuration, loaded from environment variables.
--
-- See DECISIONS.md §7: 'envparse' for structured validation/error
-- messages, with a platform-independent default DB path via the XDG
-- data directory (on Windows %APPDATA%\bucktracker\, on Linux usually
-- ~/.local/share/bucktracker/).
module Config
  ( Config (..)
  , loadConfig
  , validatePort
  , validateDbPath
  ) where

import Control.Monad ((>=>))
import Data.Char (isSpace)
import Env
import System.Directory (XdgDirectory (XdgData), getXdgDirectory)
import System.FilePath ((</>))
import Text.Read (readEither)

data Config = Config
  { configPort   :: Int
  , configDbPath :: FilePath
  } deriving stock (Eq, Show)

-- | Reads BUCKTRACKER_PORT and BUCKTRACKER_DB_PATH; prints usable help
-- and stops the process if a variable is missing/invalid (the behavior
-- of 'Env.parse'). Both have a default, so in practice the app starts
-- without anything needing to be set.
loadConfig :: IO Config
loadConfig = do
  dbPathDefault <- defaultDbPath
  Env.parse (header "bucktracker") $
    Config
      <$> var portReader "BUCKTRACKER_PORT" (def 8080 <> help "HTTP port for the Warp server (1-65535)")
      <*> var dbPathReader "BUCKTRACKER_DB_PATH" (def dbPathDefault <> help "Path to the SQLite database file (non-empty)")
  where
    portReader = eitherReader (readEither >=> validatePort)
    dbPathReader = eitherReader validateDbPath

-- | A usable Warp port is a positive 16-bit value — anything else would
-- fail at @setPort@/@bind@ anyway, but with a far less legible error.
validatePort :: Int -> Either String Int
validatePort p
  | p >= 1 && p <= 65535 = Right p
  | otherwise = Left ("BUCKTRACKER_PORT must be between 1 and 65535, got " <> show p)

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

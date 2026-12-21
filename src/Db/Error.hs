-- | AUDIT-45: the one exported, catchable exception every @Db.*@ row
-- assembler throws on a row shape storage itself should never be able
-- to produce (a CHECK constraint migration 0001-0012 already enforces,
-- an enum column no 'Domain.Codec.TextEnum' instance recognizes, a
-- comma-joined CSV column with an unrecognized segment) — replacing
-- four previously-conflicting strategies (a silently-defaulted field,
-- a silently-dropped row, and three differently-named private
-- exceptions) with one shared, exported shape every @Db.*@ module and
-- every test can refer to by the same name.
module Db.Error
  ( CorruptDatabaseRow (..)
  , requireRight
  , requireJust
  ) where

import Control.Exception (Exception, throwIO)
import Data.Int (Int64)
import Data.Text (Text)

-- | @table@ names the SQLite table the offending row came from;
-- @rowId@ is that row's own primary key when the assembler already has
-- it in hand (not every caller does — a multi-column 'Database.SQLite.Simple.FromField.Field'
-- parser such as "Db.Field"'s own @monthField@ sees only the one
-- column, never the row's id); @detail@ names the specific column or
-- combination that failed to re-validate.
data CorruptDatabaseRow = CorruptDatabaseRow
  { table  :: Text
  , rowId  :: Maybe Int64
  , detail :: Text
  } deriving stock (Eq, Show)

instance Exception CorruptDatabaseRow

-- | Lifts a pure re-validation's 'Left' into a thrown 'Db.Error.CorruptDatabaseRow'
-- — the @Raw*Row -> IO RealRow@ assemblers across "Db.*" all share this
-- one shape instead of each hand-rolling @either (\\_ -> throwIO ...) pure@.
requireRight :: Text -> Maybe Int64 -> Text -> Either e a -> IO a
requireRight tableName rid label = either (\_ -> throwIO (CorruptDatabaseRow tableName rid label)) pure

-- | Like 'requireRight', for a re-validation that reports failure as
-- 'Nothing' instead of 'Left'.
requireJust :: Text -> Maybe Int64 -> Text -> Maybe a -> IO a
requireJust tableName rid label = maybe (throwIO (CorruptDatabaseRow tableName rid label)) pure

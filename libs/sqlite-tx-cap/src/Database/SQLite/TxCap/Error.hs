-- | The one exported, catchable exception a storage layer throws on a
-- row shape its own schema should never be able to produce — a CHECK
-- constraint migration already enforces, an enum column no codec
-- recognizes, a comma-joined CSV column with an unrecognized segment.
-- One shared, exported shape every caller and every test can refer to
-- by the same name, instead of several differently-named private
-- exceptions or silently-defaulted/dropped rows.
module Database.SQLite.TxCap.Error
  ( CorruptDatabaseRow (..)
  , requireRight
  , requireJust
  ) where

import Control.Exception (Exception, throwIO)
import Data.Int (Int64)
import Data.Text (Text)

-- | @table@ names the SQLite table the offending row came from;
-- @rowId@ is that row's own primary key when the assembler already has
-- it in hand (not every caller does — a multi-column field parser
-- sees only the one column, never the row's id); @detail@ names the
-- specific column or combination that failed to re-validate.
data CorruptDatabaseRow = CorruptDatabaseRow
  { table  :: Text
  , rowId  :: Maybe Int64
  , detail :: Text
  } deriving stock (Eq, Show)

instance Exception CorruptDatabaseRow

-- | Lifts a pure re-validation's 'Left' into a thrown 'CorruptDatabaseRow'
-- — every @Raw*Row -> IO RealRow@ assembler shares this one shape
-- instead of each hand-rolling @either (\\_ -> throwIO ...) pure@.
requireRight :: Text -> Maybe Int64 -> Text -> Either e a -> IO a
requireRight tableName rid label = either (\_ -> throwIO (CorruptDatabaseRow tableName rid label)) pure

-- | Like 'requireRight', for a re-validation that reports failure as
-- 'Nothing' instead of 'Left'.
requireJust :: Text -> Maybe Int64 -> Text -> Maybe a -> IO a
requireJust tableName rid label = maybe (throwIO (CorruptDatabaseRow tableName rid label)) pure

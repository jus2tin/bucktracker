-- | 'FromRow' here is an unavoidable orphan: 'Domain.Account.Account''s
-- constructor is deliberately private (see 'unsafeReconstructAccount'),
-- so a non-orphan instance would need a private row type purely to
-- re-shape four plain columns into the existing constructor — not worth
-- it for a straight 1:1 mapping (contrast "Db.Transaction", whose rows
-- need real per-kind assembly logic).
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Account
  ( insertAccount
  , getAccount
  , listAccounts
  , archiveAccount
  , unarchiveAccount
  ) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple
  ( Connection
  , FromRow (..)
  , Only (Only)
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  )
import Db.Field ()
import Domain.Account (Account, unsafeReconstructAccount)
import Domain.Error (DomainError)
import Domain.Types (AccountId (..), AccountType)
import Domain.Validation (nonEmptyName)

instance FromRow Account where
  fromRow = unsafeReconstructAccount <$> field <*> field <*> field <*> field

-- | Validates the name and, if it's valid, inserts a new account. The
-- real ID comes from SQLite (@rowid@), so validation happens before the
-- insert, without having to make up a fake ID to call
-- 'Domain.Account.mkAccount' (see Domain.Validation).
insertAccount :: Connection -> Text -> AccountType -> IO (Either DomainError Account)
insertAccount conn name ty = case nonEmptyName "account" name of
  Left err -> pure (Left err)
  Right validName -> do
    execute
      conn
      "INSERT INTO accounts (name, type, archived_at) VALUES (?, ?, NULL)"
      (validName, ty)
    rowId <- lastInsertRowId conn
    pure (Right (unsafeReconstructAccount (AccountId rowId) validName ty Nothing))

getAccount :: Connection -> AccountId -> IO (Maybe Account)
getAccount conn aid = do
  rows <- query conn "SELECT id, name, type, archived_at FROM accounts WHERE id = ?" (Only aid)
  pure (listToMaybe rows)

listAccounts :: Connection -> IO [Account]
listAccounts conn = query_ conn "SELECT id, name, type, archived_at FROM accounts ORDER BY id"

-- | Idempotent (@AND archived_at IS NULL@): archiving an already-
-- archived account a second time is a no-op rather than overwriting its
-- original @archived_at@ timestamp with a later one (DECISIONS.md §11).
archiveAccount :: Connection -> AccountId -> IO ()
archiveAccount conn aid = do
  now <- getCurrentTime
  execute conn "UPDATE accounts SET archived_at = ? WHERE id = ? AND archived_at IS NULL" (now, aid)

-- | The undo for 'archiveAccount' (DECISIONS.md §11, "Archiving is a
-- one-way trip" — now fixed): also idempotent, and a no-op on an
-- already-active account.
unarchiveAccount :: Connection -> AccountId -> IO ()
unarchiveAccount conn aid =
  execute conn "UPDATE accounts SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL" (Only aid)

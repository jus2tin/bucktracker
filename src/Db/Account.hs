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
  , archiveAccountIfClean
  , unarchiveAccount
  , setAccountIban
  ) where

import Control.Monad (when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple
  ( FromRow (..)
  , Only (Only)
  , Query
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  )
import Db.Field ()
import Db.Handle (DbConn, unwrapDbConn)
import Db.Tx (withImmediateTransactionE)
import Domain.Account (Account, unsafeReconstructAccount)
import Domain.Error (DomainError (..))
import Domain.Types (AccountId (..), AccountType, Cents, Iban, mkIban, zeroCents)
import Domain.Validation (nonEmptyName)

instance FromRow Account where
  fromRow = unsafeReconstructAccount <$> field <*> field <*> field <*> field <*> field <*> field

-- | Validates the name and, if it's valid, inserts a new account (with
-- an optional, 'Domain.Types.mkIban'-sealed IBAN — "" or an
-- invalid\/overlong value both become 'Nothing', same as the caller
-- having none to link yet, AUDIT-29). The real ID comes from SQLite
-- (@rowid@), so validation happens before the insert, without having
-- to make up a fake ID to call 'Domain.Account.mkAccount' (see
-- Domain.Validation).
insertAccount :: DbConn -> Text -> AccountType -> Text -> IO (Either DomainError Account)
insertAccount dbConn name ty rawIban = case nonEmptyName "account" name of
  Left err -> pure (Left err)
  Right validName -> do
    let conn = unwrapDbConn dbConn
        iban = mkIban rawIban
    execute
      conn
      "INSERT INTO accounts (name, type, archived_at, iban) VALUES (?, ?, NULL, ?)"
      (validName, ty, iban)
    rowId <- lastInsertRowId conn
    pure (Right (unsafeReconstructAccount (AccountId rowId) validName ty Nothing iban Nothing))

getAccount :: DbConn -> AccountId -> IO (Maybe Account)
getAccount dbConn aid = do
  rows <-
    query (unwrapDbConn dbConn) "SELECT id, name, type, archived_at, iban, last_reconciled_at FROM accounts WHERE id = ?" (Only aid)
  pure (listToMaybe rows)

listAccounts :: DbConn -> IO [Account]
listAccounts dbConn =
  query_ (unwrapDbConn dbConn) "SELECT id, name, type, archived_at, iban, last_reconciled_at FROM accounts ORDER BY id"

-- | Sets (or clears, via 'Nothing') an account's linked IBAN —
-- sealing the raw form field into a 'Domain.Types.Iban' is the
-- caller's job here (at the 'Api.Accounts' edge, same division of
-- labor as every other validated field).
setAccountIban :: DbConn -> AccountId -> Maybe Iban -> IO ()
setAccountIban dbConn aid iban = execute (unwrapDbConn dbConn) "UPDATE accounts SET iban = ? WHERE id = ?" (iban, aid)

-- | Idempotent (@AND archived_at IS NULL@): archiving an already-
-- archived account a second time is a no-op rather than overwriting its
-- original @archived_at@ timestamp with a later one (DECISIONS.md §11).
archiveAccount :: DbConn -> AccountId -> IO ()
archiveAccount dbConn aid = do
  now <- getCurrentTime
  execute (unwrapDbConn dbConn) "UPDATE accounts SET archived_at = ? WHERE id = ? AND archived_at IS NULL" (now, aid)

-- | The undo for 'archiveAccount' (DECISIONS.md §11, "Archiving is a
-- one-way trip" — now fixed): also idempotent, and a no-op on an
-- already-active account.
unarchiveAccount :: DbConn -> AccountId -> IO ()
unarchiveAccount dbConn aid =
  execute (unwrapDbConn dbConn) "UPDATE accounts SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL" (Only aid)

-- | Like 'archiveAccount', but atomically (AUDIT-22) rejects archiving
-- an account that still has a non-zero balance, or that still has any
-- not-yet-'Domain.Types.Reconciled' transaction even at a zero balance
-- (DECISIONS.md §11, AUDIT-04): archiving hides it from every "new
-- entry" picker and permanently hides the reconcile control, so an
-- account with offsetting Uncleared rows (e.g. +€100/-€100) would
-- otherwise lose its only path to ever reconciling those rows. The
-- balance\/status check and the write both run inside one
-- 'withImmediateTransactionE' — 'Api.Accounts.archiveAccountHandler'
-- used to run this same check and write as two separate, unlocked pool
-- checkouts, leaving a window for a concurrently-inserted transaction
-- to slip in between them. Computes the balance directly in SQL
-- (summing @transactions.amount@ for 'Domain.Transaction.Inflow'\/
-- 'Domain.Transaction.TransferLeg' rows, plus @transaction_lines.amount@
-- for 'Domain.Transaction.Categorized' ones) rather than via
-- "Db.Transaction"\/'Domain.Budget.accountBalance': "Db.Transaction"
-- itself already depends on "Db.Account" (for its own account-existence
-- checks), so depending on it back here would be an import cycle — see
-- 'Domain.Budget.accountBalance'\/'Domain.Transaction.transactionAmount'
-- for the Haskell-level definition this mirrors. A no-op (not an
-- error) on an unknown id, consistent with 'archiveAccount'.
archiveAccountIfClean :: DbConn -> AccountId -> IO (Either DomainError ())
archiveAccountIfClean dbConn aid = withImmediateTransactionE (unwrapDbConn dbConn) $ do
  direct <- liftIO (sumCents dbConn directAmountSql aid)
  fromLines <- liftIO (sumCents dbConn lineAmountSql aid)
  when (direct <> fromLines /= zeroCents) (throwError AccountHasNonZeroBalance)
  unreconciled <- liftIO (countRows dbConn unreconciledCountSql aid)
  when (unreconciled > 0) (throwError AccountHasUnreconciledTransactions)
  liftIO (archiveAccount dbConn aid)
  where
    directAmountSql =
      "SELECT COALESCE(SUM(amount), 0) FROM transactions \
      \WHERE account_id = ? AND kind IN ('inflow', 'transfer')"
    lineAmountSql =
      "SELECT COALESCE(SUM(tl.amount), 0) FROM transaction_lines tl \
      \JOIN transactions t ON t.id = tl.transaction_id \
      \WHERE t.account_id = ? AND t.kind = 'categorized'"
    unreconciledCountSql =
      "SELECT COUNT(*) FROM transactions WHERE account_id = ? AND status != 'reconciled'"

-- | A total @SELECT@-one-aggregate-row helper (never a partial list
-- pattern match): a @SUM@\/@COUNT@ with no @GROUP BY@ always returns
-- exactly one row, but nothing in the type system says so, so both
-- this and 'countRows' still fall back to a zero total on the (dead,
-- but total) empty case instead of a partial pattern match (CLAUDE.md
-- "Total functions only").
sumCents :: DbConn -> Query -> AccountId -> IO Cents
sumCents dbConn sql aid = do
  rows <- query (unwrapDbConn dbConn) sql (Only aid) :: IO [Only Cents]
  case rows of
    [Only total] -> pure total
    _            -> pure zeroCents

countRows :: DbConn -> Query -> AccountId -> IO Int
countRows dbConn sql aid = do
  rows <- query (unwrapDbConn dbConn) sql (Only aid) :: IO [Only Int]
  case rows of
    [Only n] -> pure n
    _        -> pure 0

-- | Transaction repository: insert, read, update, reconcile and delete
-- for all three 'Domain.Transaction.Categorization' kinds, including
-- the shared-'Domain.Types.TransferId' bookkeeping a transfer's two
-- legs need.
--
-- A thin facade (AUDIT-22): the real code lives in, and stays under
-- ~250 LOC each in, "Db.Transaction.Row" (row decoding),
-- "Db.Transaction.Query" (reads), "Db.Transaction.Write" (inserts) and
-- "Db.Transaction.Edit" (clear\/reconcile\/delete\/edit) — every one of
-- those stays 'Database.SQLite.Simple.Connection'-based, since none of
-- them is ever imported outside this facade. This module is also the
-- one place that boundary gets crossed (Storage Decoupling Level 1):
-- most functions here take the opaque 'DbConn', unwrapping it exactly
-- once before delegating to the real, @Connection@-based
-- implementation. A handful (MOD-2: 'listTransactionsForAccountTx',
-- 'insertInflowRowsTx', 'insertSpendingRowsTx', 'requireActiveAccountTx')
-- take a 'Db.Tx.ReadTx'\/'Db.Tx.WriteTx' instead, for a caller
-- ("Db.Import") that must run them on a snapshot\/write lock it
-- already holds open, rather than this facade opening a fresh one.
module Db.Transaction
  ( insertInflow
  , insertInflowInTx
  , insertSpending
  , insertSpendingInTx
  , insertTransfer
  , insertTransferWithHashes
  , insertTransferWithHashesInTx
  , attachImportHash
  , getTransaction
  , listTransactionsForAccount
  , listTransactionsForAccountTx
  , listTransactionsInMonth
  , listAllTransactions
  , setTransactionCleared
  , reconcileAccount
  , reconcileAccountIfMatches
  , deleteTransaction
  , updateInflow
  , updateSpending
  , updateTransfer
  , CorruptRow (..)
  , loadAccountsSnapshot
  , loadTransactionsPage
  , AccountStripItem (..)
  , loadAccountsStripSnapshot
  , insertInflowRowsTx
  , insertSpendingRowsTx
  , requireActiveAccountTx
  ) where

import Control.Monad.Except (ExceptT)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (Day)

import qualified Db.Account as Account
import qualified Db.Category as Category
import Db.Handle (DbConn, unwrapDbConn)
import qualified Db.Transaction.Edit as Edit
import qualified Db.Transaction.Query as Query
import Db.Transaction.Row (CorruptRow (..))
import qualified Db.Transaction.Write as Write
import Db.Tx (ReadTx, WriteTx, readTxConn, withReadSnapshot, writeTxConn)
import Domain.Account (Account, AccountStripItem (..), buildAccountsStrip)
import Domain.Category (Category)
import Domain.Error (DomainError)
import Domain.Transaction (Transaction, TransactionLine)
import Domain.Types
  ( AccountId
  , Cents
  , ImportHash
  , TransactionId
  , TransactionStatus
  , YearMonth
  )

getTransaction :: DbConn -> TransactionId -> IO (Maybe Transaction)
getTransaction conn = Query.getTransaction (unwrapDbConn conn)

listTransactionsForAccount :: DbConn -> AccountId -> IO [Transaction]
listTransactionsForAccount conn = Query.listTransactionsForAccount (unwrapDbConn conn)

-- | Like 'listTransactionsForAccount', but for a caller
-- ('Db.Import.classifyDuplicates') that must run this on an already-
-- open 'ReadTx' instead of opening its own fresh, unsnapshotted
-- 'Connection' access (MOD-2): 'listTransactionsForAccount''s own two
-- queries (the transaction rows, then their lines) are exactly the
-- 'Db.Transaction.Row.CorruptRow' race this closes — a transaction (and
-- its lines) deleted by a *different* connection in between those two
-- queries would otherwise leave the second one looking for lines that
-- are already gone. Taking a 'ReadTx' makes "already inside a
-- snapshot" a type-level requirement instead of a caller convention.
listTransactionsForAccountTx :: ReadTx -> AccountId -> IO [Transaction]
listTransactionsForAccountTx tx = Query.listTransactionsForAccount (readTxConn tx)

listTransactionsInMonth :: DbConn -> YearMonth -> IO [Transaction]
listTransactionsInMonth conn = Query.listTransactionsInMonth (unwrapDbConn conn)

listAllTransactions :: DbConn -> IO [Transaction]
listAllTransactions conn = Query.listAllTransactions (unwrapDbConn conn)

insertInflow
  :: DbConn -> AccountId -> Day -> Text -> TransactionStatus -> Cents -> Maybe ImportHash -> IO (Either DomainError Transaction)
insertInflow conn = Write.insertInflow (unwrapDbConn conn)

insertInflowInTx
  :: DbConn -> AccountId -> Day -> Text -> TransactionStatus -> Cents -> Maybe ImportHash -> IO (Either DomainError Transaction)
insertInflowInTx conn = Write.insertInflowInTx (unwrapDbConn conn)

insertSpending
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> IO (Either DomainError Transaction)
insertSpending conn = Write.insertSpending (unwrapDbConn conn)

insertSpendingInTx
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> IO (Either DomainError Transaction)
insertSpendingInTx conn = Write.insertSpendingInTx (unwrapDbConn conn)

insertTransfer
  :: DbConn -> (AccountId, AccountId) -> Day -> TransactionStatus -> Cents -> IO (Either DomainError (Transaction, Transaction))
insertTransfer conn = Write.insertTransfer (unwrapDbConn conn)

insertTransferWithHashes
  :: DbConn
  -> (AccountId, AccountId)
  -> Day
  -> TransactionStatus
  -> Cents
  -> (Maybe ImportHash, Maybe ImportHash)
  -> IO (Either DomainError (Transaction, Transaction))
insertTransferWithHashes conn = Write.insertTransferWithHashes (unwrapDbConn conn)

insertTransferWithHashesInTx
  :: DbConn
  -> (AccountId, AccountId)
  -> Day
  -> TransactionStatus
  -> Cents
  -> (Maybe ImportHash, Maybe ImportHash)
  -> IO (Either DomainError (Transaction, Transaction))
insertTransferWithHashesInTx conn = Write.insertTransferWithHashesInTx (unwrapDbConn conn)

attachImportHash :: DbConn -> AccountId -> TransactionId -> ImportHash -> IO Bool
attachImportHash conn = Write.attachImportHash (unwrapDbConn conn)

setTransactionCleared :: DbConn -> TransactionId -> IO ()
setTransactionCleared conn = Edit.setTransactionCleared (unwrapDbConn conn)

reconcileAccount :: DbConn -> AccountId -> IO ()
reconcileAccount conn = Edit.reconcileAccount (unwrapDbConn conn)

reconcileAccountIfMatches :: DbConn -> AccountId -> Cents -> IO (Either Cents ())
reconcileAccountIfMatches conn = Edit.reconcileAccountIfMatches (unwrapDbConn conn)

deleteTransaction :: DbConn -> TransactionId -> IO (Either DomainError ())
deleteTransaction conn = Edit.deleteTransaction (unwrapDbConn conn)

updateInflow :: DbConn -> TransactionId -> AccountId -> Day -> Text -> Cents -> IO (Either DomainError (Maybe Transaction))
updateInflow conn = Edit.updateInflow (unwrapDbConn conn)

updateSpending
  :: DbConn -> TransactionId -> AccountId -> Day -> Text -> NonEmpty TransactionLine -> IO (Either DomainError (Maybe Transaction))
updateSpending conn = Edit.updateSpending (unwrapDbConn conn)

updateTransfer
  :: DbConn -> TransactionId -> (AccountId, AccountId) -> Day -> Cents -> IO (Either DomainError (Maybe (Transaction, Transaction)))
updateTransfer conn = Edit.updateTransfer (unwrapDbConn conn)

-- | 'Api.Accounts''s one read-snapshot (DECOUPLE-01): both lists on one
-- consistent point-in-time view of the ledger. Lives here, not in
-- "Db.Account", purely to avoid an import cycle: "Db.Transaction.Write"
-- already depends on "Db.Account" (for its own account-existence
-- checks), so "Db.Account" depending back on this facade for
-- 'listAllTransactions' would be circular.
loadAccountsSnapshot :: DbConn -> IO ([Account], [Transaction])
loadAccountsSnapshot conn = withReadSnapshot (unwrapDbConn conn) $ do
  accounts <- Account.listAccounts conn
  txs <- listAllTransactions conn
  pure (accounts, txs)

-- | 'Api.Transactions''s one read-snapshot (DECOUPLE-01): the viewed
-- month's transactions alongside every account\/category its own
-- pickers need, all on one consistent point-in-time view.
loadTransactionsPage :: DbConn -> YearMonth -> IO ([Transaction], [Account], [Category])
loadTransactionsPage conn ym = withReadSnapshot (unwrapDbConn conn) $ do
  txs <- listTransactionsInMonth conn ym
  accounts <- Account.listAccounts conn
  categories <- Category.listCategories conn
  pure (txs, accounts, categories)

-- | 'Domain.Account.AccountStripItem' re-exported for Track UX Step
-- UX-1's callers. Lives in "Domain.Account" now (MOD-1, not here): see
-- 'Domain.Account.buildAccountsStrip' for the actual pure computation
-- and ordering this just loads a snapshot for.
loadAccountsStripSnapshot :: DbConn -> IO [AccountStripItem]
loadAccountsStripSnapshot conn = withReadSnapshot (unwrapDbConn conn) $ do
  accounts <- Account.listAccounts conn
  txs <- listAllTransactions conn
  pure (buildAccountsStrip accounts txs)

-- | 'Db.Transaction.Write.insertInflowRows', gated behind a 'WriteTx'
-- instead of a bare 'Database.SQLite.Simple.Connection' (MOD-2): for
-- 'Db.Import.commitImportBatch', which has already validated
-- @targetAccountId@ once for the whole batch and no longer needs
-- 'insertInflowInTx''s own per-row re-validation.
insertInflowRowsTx
  :: WriteTx -> AccountId -> Day -> Text -> TransactionStatus -> Cents -> Maybe ImportHash -> IO Transaction
insertInflowRowsTx tx = Write.insertInflowRows (writeTxConn tx)

-- | Like 'insertInflowRowsTx', for 'Db.Transaction.Write.insertSpendingRows'.
insertSpendingRowsTx
  :: WriteTx -> AccountId -> Day -> Text -> TransactionStatus -> NonEmpty TransactionLine -> Maybe ImportHash -> IO Transaction
insertSpendingRowsTx tx = Write.insertSpendingRows (writeTxConn tx)

-- | 'Db.Transaction.Write.requireActiveAccount', gated behind a
-- 'WriteTx' (MOD-2) — 'Db.Import.commitImportBatch''s one,
-- whole-batch account check.
requireActiveAccountTx :: WriteTx -> AccountId -> ExceptT DomainError IO Account
requireActiveAccountTx tx = Write.requireActiveAccount (writeTxConn tx)

-- | Transaction repository: insert, read, update, reconcile and delete
-- for all three 'Domain.Transaction.Categorization' kinds, including
-- the shared-'Domain.Types.TransferId' bookkeeping a transfer's two
-- legs need.
--
-- A thin facade (AUDIT-22): the real code lives in, and stays under
-- ~250 LOC each in, "Db.Transaction.Row" (row decoding),
-- "Db.Transaction.Query" (reads), "Db.Transaction.Write" (inserts) and
-- "Db.Transaction.Edit" (clear\/reconcile\/delete\/edit) — every one of
-- those is only ever imported inside "Db.*", never past this facade
-- (AUDIT-47: except "Db.Import", which needs 'Write.insertTransferWithHashesTx'
-- directly for the same already-open-transaction reason, and
-- @test\/Db\/*Spec.hs@, which white-box-tests a few of these raw,
-- guard-bypassing primitives directly). Most functions here take a
-- 'DbConn' and only pass it on. A handful (MOD-2:
-- 'listTransactionsForAccountTx', 'insertInflowRowsTx',
-- 'insertSpendingRowsTx', 'requireActiveAccountTx') take a
-- 'Db.Tx.ReadTx'\/'Db.Tx.WriteTx' instead, for a caller ("Db.Import")
-- that must run them on a snapshot\/write lock it already holds open,
-- rather than this facade opening a fresh one. AUDIT-47 also drops
-- this facade's own re-export of the raw, guard-bypassing
-- 'Write.insertInflowInTx'\/'Db.Transaction.Write.insertSpendingInTx'\/'Db.Transaction.Write.insertTransferWithHashesInTx'\/
-- 'Edit.reconcileAccount' — a caller outside "Db.*" may now only reach
-- the atomic, invariant-checked wrappers ('insertInflow'\/'Db.Transaction.insertSpending'\/
-- 'insertTransferWithHashes'\/'reconcileAccountIfMatches').
module Db.Transaction
  ( insertInflow
  , insertSpending
  , insertTransfer
  , insertTransferWithHashes
  , attachImportHash
  , attachImportHashTx
  , getTransaction
  , getTransactionByImportHash
  , listTransactionsForAccount
  , listTransactionsForAccountTx
  , listTransactionsInMonth
  , listTransactionsInMonthTx
  , listAllTransactions
  , listAllTransactionsTx
  , setTransactionCleared
  , reconcileAccountIfMatches
  , deleteTransaction
  , updateInflow
  , updateSpending
  , updateTransfer
  , loadAccountsSnapshot
  , loadAccountsSnapshotTx
  , loadTransactionsPage
  , AccountStripItem (..)
  , loadAccountsStripSnapshot
  , loadAccountsStripSnapshotTx
  , loadCategoriesPageSnapshot
  , loadCategoriesPageSnapshotTx
  , insertInflowRowsTx
  , insertSpendingRowsTx
  , requireActiveAccountTx
  , countAllTransactions
  ) where

import Control.Monad.Except (ExceptT)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (Day)
import Database.SQLite.Simple (Only (Only))

import qualified Db.Account as Account
import qualified Db.Category as Category
import Db.Handle (DbConn)
import qualified Db.Settings as Settings
import Db.Sql (sqlQuery_)
import qualified Db.Transaction.Edit as Edit
import qualified Db.Transaction.Query as Query
import qualified Db.Transaction.Write as Write
import Db.Tx (ReadTx, WriteTx, withReadTx)
import Domain.Account (Account, AccountStripItem (..), buildAccountsStrip)
import Domain.Category (Category, CategoryGroup)
import Domain.Error (DomainError)
import Domain.Settings (UserSettings)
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
getTransaction = Query.getTransaction

getTransactionByImportHash :: DbConn -> AccountId -> ImportHash -> IO (Maybe Transaction)
getTransactionByImportHash = Query.getTransactionByImportHash

-- | A plain @COUNT(*)@ over every row in @transactions@ — used by
-- @bucktracker-bench@ as a sanity check that a synthetic seed actually
-- persisted as many rows as it claims (Storage Decoupling Level 1:
-- this is the one place a raw row count like that may be queried; a
-- caller outside "Db.*" never opens a bare @sqlite-simple@ connection
-- itself).
countAllTransactions :: DbConn -> IO Int
countAllTransactions conn = do
  rows <- sqlQuery_ conn "SELECT COUNT(*) FROM transactions"
  case rows of
    [Only n] -> pure n
    _ -> pure 0 -- unreachable: COUNT(*) always returns exactly one row

-- | MOD2-03: snapshotted via 'withReadTx' — 'Query.listTransactionsForAccount'
-- is itself two queries (the transaction rows, then their lines), and
-- without a shared snapshot a transaction (and its lines) deleted by a
-- /different/ connection in between those two could otherwise throw
-- 'Db.Error.CorruptDatabaseRow'. No public, 'DbConn'-taking multi-query
-- read in this module may skip this and run directly against a bare
-- @Connection@ any more.
listTransactionsForAccount :: DbConn -> AccountId -> IO [Transaction]
listTransactionsForAccount conn aid = withReadTx conn (`listTransactionsForAccountTx` aid)

-- | Like 'listTransactionsForAccount', but for a caller
-- ('Db.Import.classifyDuplicates') that must run this on an already-
-- open 'Db.Tx.ReadTx' instead of opening its own fresh snapshot — SQLite
-- refuses a nested @BEGIN@. Taking a 'Db.Tx.ReadTx' makes "already inside a
-- snapshot" a type-level requirement instead of a caller convention.
listTransactionsForAccountTx :: ReadTx -> AccountId -> IO [Transaction]
listTransactionsForAccountTx = Query.listTransactionsForAccountTx

-- | MOD2-03: snapshotted via 'withReadTx', same reasoning as
-- 'listTransactionsForAccount'.
listTransactionsInMonth :: DbConn -> YearMonth -> IO [Transaction]
listTransactionsInMonth conn ym = withReadTx conn (`listTransactionsInMonthTx` ym)

-- | Like 'listTransactionsForAccountTx', for 'listTransactionsInMonth' —
-- also used by 'loadTransactionsPage' (MOD2-03), which must run this
-- on the 'Db.Tx.ReadTx' it already holds open rather than nesting a second
-- @BEGIN@.
listTransactionsInMonthTx :: ReadTx -> YearMonth -> IO [Transaction]
listTransactionsInMonthTx = Query.listTransactionsInMonthTx

-- | MOD2-03: snapshotted via 'withReadTx', same reasoning as
-- 'listTransactionsForAccount'.
listAllTransactions :: DbConn -> IO [Transaction]
listAllTransactions conn = withReadTx conn listAllTransactionsTx

-- | Like 'listTransactionsForAccountTx', for 'listAllTransactions' —
-- also used by 'loadAccountsSnapshot'\/'Db.Transaction.loadAccountsStripSnapshot'
-- (MOD2-03), which must run this on the 'Db.Tx.ReadTx' they already hold
-- open rather than nesting a second @BEGIN@.
listAllTransactionsTx :: ReadTx -> IO [Transaction]
listAllTransactionsTx = Query.listAllTransactionsTx

insertInflow
  :: DbConn -> AccountId -> Day -> Text -> TransactionStatus -> Cents -> Maybe ImportHash -> IO (Either DomainError Transaction)
insertInflow = Write.insertInflow

insertSpending
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> IO (Either DomainError Transaction)
insertSpending = Write.insertSpending

insertTransfer
  :: DbConn -> (AccountId, AccountId) -> Day -> TransactionStatus -> Cents -> IO (Either DomainError (Transaction, Transaction))
insertTransfer = Write.insertTransfer

insertTransferWithHashes
  :: DbConn
  -> (AccountId, AccountId)
  -> Day
  -> TransactionStatus
  -> Cents
  -> (Maybe ImportHash, Maybe ImportHash)
  -> IO (Either DomainError (Transaction, Transaction))
insertTransferWithHashes = Write.insertTransferWithHashes

attachImportHash :: DbConn -> AccountId -> TransactionId -> ImportHash -> IO Bool
attachImportHash = Write.attachImportHash

-- | Like 'attachImportHash', scoped to an open 'Db.Tx.WriteTx'
-- (AUDIT-47-F1) — for 'Db.Import.commitOneRow', which runs this from
-- inside its own already-open batch 'Db.Tx.WriteTx'.
attachImportHashTx :: WriteTx -> AccountId -> TransactionId -> ImportHash -> IO Bool
attachImportHashTx = Write.attachImportHashTx

setTransactionCleared :: DbConn -> TransactionId -> IO ()
setTransactionCleared = Edit.setTransactionCleared

reconcileAccountIfMatches :: DbConn -> AccountId -> Cents -> IO (Either DomainError ())
reconcileAccountIfMatches = Edit.reconcileAccountIfMatches

deleteTransaction :: DbConn -> TransactionId -> IO (Either DomainError ())
deleteTransaction = Edit.deleteTransaction

-- | AUDIT-47: returns the replaced transaction's prior state alongside
-- its new one, both read\/written inside 'Edit.withReplaceable'’s one
-- 'Db.Tx.withImmediateTransactionE' — 'App.LedgerService.editInflow'
-- used to re-fetch the "old" snapshot itself, via a separate,
-- unlocked 'getTransaction' call before ever calling this, a real
-- read-then-write TOCTOU a concurrent edit of the same row could land
-- inside.
updateInflow
  :: DbConn -> TransactionId -> AccountId -> Day -> Text -> Cents -> IO (Either DomainError (Maybe (Transaction, Transaction)))
updateInflow = Edit.updateInflow

-- | Like 'Db.Transaction.updateInflow' — see its own Haddock.
updateSpending
  :: DbConn
  -> TransactionId
  -> AccountId
  -> Day
  -> Text
  -> NonEmpty TransactionLine
  -> IO (Either DomainError (Maybe (Transaction, Transaction)))
updateSpending = Edit.updateSpending

updateTransfer
  :: DbConn -> TransactionId -> (AccountId, AccountId) -> Day -> Cents -> IO (Either DomainError (Maybe (Transaction, Transaction)))
updateTransfer = Edit.updateTransfer

-- | 'Api.Accounts'’s one read-snapshot (DECOUPLE-01): both lists, plus
-- the user's settings (AUDIT-39 -- every caller used to fetch that one
-- separately via its own unlocked 'Db.Settings.getUserSettings' call),
-- all on one consistent point-in-time view of the ledger. Lives here,
-- not in "Db.Account", purely to avoid an import cycle: "Db.Transaction.Write"
-- already depends on "Db.Account" (for its own account-existence
-- checks), so "Db.Account" depending back on this facade for
-- 'listAllTransactions' would be circular.
loadAccountsSnapshot :: DbConn -> IO (UserSettings, [Account], [Transaction])
loadAccountsSnapshot conn = withReadTx conn loadAccountsSnapshotTx

-- | Like 'loadAccountsSnapshot', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47) — for a handler ("Api.Settings") that must fold this
-- together with its own further reads (tokens, webhooks) into one
-- consistent snapshot instead of each opening its own.
loadAccountsSnapshotTx :: ReadTx -> IO (UserSettings, [Account], [Transaction])
loadAccountsSnapshotTx tx = do
  settings <- Settings.getUserSettingsTx tx
  accounts <- Account.listAccountsTx tx
  txs <- listAllTransactionsTx tx
  pure (settings, accounts, txs)

-- | 'Api.Transactions'’s one read-snapshot (DECOUPLE-01): the viewed
-- month's transactions alongside every account\/category its own
-- pickers need, all on one consistent point-in-time view.
loadTransactionsPage :: DbConn -> YearMonth -> IO ([Transaction], [Account], [Category])
loadTransactionsPage conn ym = withReadTx conn $ \tx -> do
  txs <- listTransactionsInMonthTx tx ym
  accounts <- Account.listAccountsTx tx
  categories <- Category.listCategoriesTx tx
  pure (txs, accounts, categories)

-- | 'Domain.Account.AccountStripItem' re-exported for Track UX Step
-- UX-1's callers. Lives in "Domain.Account" now (MOD-1, not here): see
-- 'Domain.Account.buildAccountsStrip' for the actual pure computation
-- and ordering this just loads a snapshot for.
loadAccountsStripSnapshot :: DbConn -> IO [AccountStripItem]
loadAccountsStripSnapshot conn = withReadTx conn loadAccountsStripSnapshotTx

-- | Like 'Db.Transaction.loadAccountsStripSnapshot', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47) — for a handler ("Api.Import") that must fold this
-- together with its own further reads into one consistent snapshot.
loadAccountsStripSnapshotTx :: ReadTx -> IO [AccountStripItem]
loadAccountsStripSnapshotTx tx = do
  accounts <- Account.listAccountsTx tx
  txs <- listAllTransactionsTx tx
  pure (buildAccountsStrip accounts txs)

-- | @GET \/categories@'s own combined snapshot (AUDIT-47): the
-- accounts\/transactions strip data ('loadAccountsSnapshotTx') and the
-- category tree ('Db.Category.loadCategoriesSnapshotTx'), read inside
-- one 'Db.Tx.ReadTx' rather than two separate, unsynchronized snapshots
-- a concurrent write could land between. Lives here rather than in
-- "Db.Category" because "Db.Transaction" already depends on
-- "Db.Category" (not the other way around), and "Api.*" itself must
-- never import "Db.Tx" directly (Storage Decoupling Level 1).
loadCategoriesPageSnapshot :: DbConn -> IO (UserSettings, [Account], [Transaction], [CategoryGroup], [Category])
loadCategoriesPageSnapshot conn = withReadTx conn loadCategoriesPageSnapshotTx

-- | Like 'loadCategoriesPageSnapshot', scoped to an open 'Db.Tx.ReadTx'.
loadCategoriesPageSnapshotTx :: ReadTx -> IO (UserSettings, [Account], [Transaction], [CategoryGroup], [Category])
loadCategoriesPageSnapshotTx tx = do
  (settings, accounts, txs) <- loadAccountsSnapshotTx tx
  (groups, categories) <- Category.loadCategoriesSnapshotTx tx
  pure (settings, accounts, txs, groups, categories)

-- | 'Db.Transaction.Write.insertInflowRows', gated behind a 'Db.Tx.WriteTx'
-- instead of a bare 'DbConn' (MOD-2): for
-- 'Db.Import.commitImportBatch', which has already validated
-- @targetAccountId@ once for the whole batch and no longer needs
-- 'Db.Transaction.Write.insertInflowInTx'’s own per-row re-validation.
insertInflowRowsTx
  :: WriteTx -> AccountId -> Day -> Text -> TransactionStatus -> Cents -> Maybe ImportHash -> IO Transaction
insertInflowRowsTx = Write.insertInflowRowsTx

-- | Like 'insertInflowRowsTx', for 'Db.Transaction.Write.insertSpendingRowsTx'.
insertSpendingRowsTx
  :: WriteTx -> AccountId -> Day -> Text -> TransactionStatus -> NonEmpty TransactionLine -> Maybe ImportHash -> IO Transaction
insertSpendingRowsTx = Write.insertSpendingRowsTx

-- | 'Db.Transaction.Write.requireActiveAccountTx', gated behind a
-- 'Db.Tx.WriteTx' (MOD-2) — 'Db.Import.commitImportBatch'’s one,
-- whole-batch account check.
requireActiveAccountTx :: WriteTx -> AccountId -> ExceptT DomainError IO Account
requireActiveAccountTx = Write.requireActiveAccountTx

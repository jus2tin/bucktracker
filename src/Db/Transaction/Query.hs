-- | Read-only transaction queries (AUDIT-22, split out of the former
-- 810-LOC @Db.Transaction@): every @SELECT@ against @transactions@
-- shares 'Db.Transaction.Row.transactionColumnsSelect' instead of
-- repeating its 10-column list.
module Db.Transaction.Query
  ( getTransaction
  , getTransactionByImportHash
  , listTransactionsForAccount
  , listTransactionsForAccountTx
  , listTransactionsInMonth
  , listTransactionsInMonthTx
  , listAllTransactions
  , listAllTransactionsTx
  , transferSiblingsOf
  ) where

import Data.Time (fromGregorian)
import Database.SQLite.Simple (Only (Only))
import Db.Field ()
import Db.Handle (DbConn)
import Db.Sql (queryRead, queryRead_, sqlQuery, sqlQuery_)
import Db.Transaction.Row
  ( allRowsToTransactions
  , allRowsToTransactionsTx
  , rowToTransaction
  , rowsToTransactions
  , rowsToTransactionsTx
  , transactionColumnsSelect
  )
import Db.Tx (ReadTx)
import Domain.Transaction (Transaction, pattern TransferLeg)
import Domain.Types (AccountId, ImportHash, TransactionId, YearMonth, nextYearMonth)



getTransaction :: DbConn -> TransactionId -> IO (Maybe Transaction)
getTransaction conn txId' = do
  rows <-
    sqlQuery
      conn
      ("SELECT " <> transactionColumnsSelect <> " FROM transactions WHERE id = ?")
      (Only txId')
  case rows of
    [row] -> Just <$> rowToTransaction conn row
    _ -> pure Nothing

-- | Track 9 Step API-2: the one lookup @POST \/api\/v1\/transactions@'s
-- own @idempotencyKey@ replay needs — the @UNIQUE (account_id,
-- import_hash)@ index (migration @0001_initial.sql@) scopes a hash to
-- one account, so this takes @accId@ too rather than searching every
-- account's rows for it.
getTransactionByImportHash :: DbConn -> AccountId -> ImportHash -> IO (Maybe Transaction)
getTransactionByImportHash conn accId importHash = do
  rows <-
    sqlQuery
      conn
      ("SELECT " <> transactionColumnsSelect <> " FROM transactions WHERE account_id = ? AND import_hash = ?")
      (accId, importHash)
  case rows of
    [row] -> Just <$> rowToTransaction conn row
    _ -> pure Nothing

-- | @predicateClause@ (AUDIT-31) is reused verbatim for the scoped
-- @transaction_lines@ lookup inside 'rowsToTransactions' — kept as the
-- single source of truth for "which transactions does this listing
-- cover" so the two queries can never drift apart.
listTransactionsForAccount :: DbConn -> AccountId -> IO [Transaction]
listTransactionsForAccount conn accId = do
  rows <-
    sqlQuery
      conn
      ("SELECT " <> transactionColumnsSelect <> " FROM transactions WHERE " <> predicateClause <> " ORDER BY date, id")
      (Only accId)
  rowsToTransactions conn predicateClause (Only accId) rows
  where
    predicateClause = "account_id = ?"

-- | Like 'listTransactionsForAccount', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1) — for a caller ('Db.Import.classifyDuplicatesTx') that
-- must run this on an already-open snapshot instead of opening its own.
listTransactionsForAccountTx :: ReadTx -> AccountId -> IO [Transaction]
listTransactionsForAccountTx tx accId = do
  rows <-
    queryRead
      tx
      ("SELECT " <> transactionColumnsSelect <> " FROM transactions WHERE " <> predicateClause <> " ORDER BY date, id")
      (Only accId)
  rowsToTransactionsTx tx predicateClause (Only accId) rows
  where
    predicateClause = "account_id = ?"

-- | All transactions dated within the given calendar month. Needed to
-- feed 'Domain.Budget.categoryActivity'/'Domain.Budget.accountInflows' (the Db layer
-- delivers rows, the actual rollover calculation stays in Domain.Budget
-- — see CLAUDE.md "Architecture"). See 'listTransactionsForAccount' on
-- why @predicateClause@ is shared with 'rowsToTransactions'.
listTransactionsInMonth :: DbConn -> YearMonth -> IO [Transaction]
listTransactionsInMonth conn ym = do
  rows <-
    sqlQuery
      conn
      ("SELECT " <> transactionColumnsSelect <> " FROM transactions WHERE " <> predicateClause <> " ORDER BY date, id")
      (firstDay, firstDayNextMonth)
  rowsToTransactions conn predicateClause (firstDay, firstDayNextMonth) rows
  where
    predicateClause = "date >= ? AND date < ?"
    firstDay = fromGregorian (fromIntegral ym.year) ym.month 1
    nextYm = nextYearMonth ym
    firstDayNextMonth = fromGregorian (fromIntegral nextYm.year) nextYm.month 1

-- | Like 'listTransactionsInMonth', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1) — also used by "Db.Transaction"'s own
-- @loadTransactionsPage@ (MOD2-03), which must run this on the 'Db.Tx.ReadTx'
-- it already holds open rather than nesting a second @BEGIN@.
listTransactionsInMonthTx :: ReadTx -> YearMonth -> IO [Transaction]
listTransactionsInMonthTx tx ym = do
  rows <-
    queryRead
      tx
      ("SELECT " <> transactionColumnsSelect <> " FROM transactions WHERE " <> predicateClause <> " ORDER BY date, id")
      (firstDay, firstDayNextMonth)
  rowsToTransactionsTx tx predicateClause (firstDay, firstDayNextMonth) rows
  where
    predicateClause = "date >= ? AND date < ?"
    firstDay = fromGregorian (fromIntegral ym.year) ym.month 1
    nextYm = nextYearMonth ym
    firstDayNextMonth = fromGregorian (fromIntegral nextYm.year) nextYm.month 1

-- | Every transaction ever recorded, across all accounts and months —
-- unlike 'listTransactionsInMonth', deliberately not restricted to one
-- month. Needed to fold the multi-month rollover
-- ('Domain.Budget.rolloverMonthsWith') from the first month with any
-- activity up through the current one (DECISIONS.md §8, H-5). Goes
-- straight to 'Db.Transaction.Row.allRowsToTransactions' (MOD-2)
-- rather than 'rowsToTransactions' with an always-true predicate
-- (AUDIT-31 only scopes the two listings above that genuinely restrict
-- to one account/month; this one really does need every transaction's
-- lines, with no @WHERE ... IN (SELECT id FROM transactions WHERE 1 = 1)@
-- subquery standing in for "no scoping at all").
listAllTransactions :: DbConn -> IO [Transaction]
listAllTransactions conn = do
  rows <- sqlQuery_ conn ("SELECT " <> transactionColumnsSelect <> " FROM transactions ORDER BY date, id")
  allRowsToTransactions conn rows

-- | Like 'listAllTransactions', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1) — also used by "Db.Transaction"'s own
-- @loadAccountsSnapshotTx@\/@loadAccountsStripSnapshotTx@ (MOD2-03),
-- which must run this on the 'Db.Tx.ReadTx' they already hold open rather
-- than nesting a second @BEGIN@.
listAllTransactionsTx :: ReadTx -> IO [Transaction]
listAllTransactionsTx tx = do
  rows <- queryRead_ tx ("SELECT " <> transactionColumnsSelect <> " FROM transactions ORDER BY date, id")
  allRowsToTransactionsTx tx rows

-- | For a 'Domain.Transaction.TransferLeg', every *other* row still sharing the same
-- 'Domain.Types.TransferId' (there's exactly one: the other leg) —
-- fetched before any row is ever deleted, so
-- 'Db.Transaction.Edit.withReplaceable'’s callers can check or
-- preserve that sibling leg's own state (AUDIT-02: its 'Domain.Types.Reconciled'
-- lock status; 'Db.Transaction.Edit.updateTransfer': its independent
-- 'Domain.Types.TransactionStatus'). Always @[]@ for
-- 'Domain.Transaction.Inflow'\/'Domain.Transaction.Categorized'.
transferSiblingsOf :: DbConn -> Transaction -> IO [Transaction]
transferSiblingsOf conn tx = case tx.categorization of
  TransferLeg transferId _ _ -> do
    rows <-
      sqlQuery
        conn
        ("SELECT " <> transactionColumnsSelect <> " FROM transactions WHERE transfer_id = ? AND id != ?")
        (transferId, tx.id)
    traverse (rowToTransaction conn) rows
  _ -> pure []

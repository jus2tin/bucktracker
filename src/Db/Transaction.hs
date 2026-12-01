-- | Transaction repository: insert, read, update, reconcile and delete
-- for all three 'Domain.Transaction.Categorization' kinds, including
-- the shared-'Domain.Types.TransferId' bookkeeping a transfer's two
-- legs need.
--
-- A thin facade (AUDIT-22): the real code lives in, and stays under
-- ~250 LOC each in, "Db.Transaction.Row" (row decoding),
-- "Db.Transaction.Query" (reads), "Db.Transaction.Write" (inserts) and
-- "Db.Transaction.Edit" (clear\/reconcile\/delete\/edit). Every other
-- module keeps importing @Db.Transaction@ unchanged.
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
  ) where

import Db.Transaction.Edit
  ( deleteTransaction
  , reconcileAccount
  , reconcileAccountIfMatches
  , setTransactionCleared
  , updateInflow
  , updateSpending
  , updateTransfer
  )
import Db.Transaction.Query
  ( getTransaction
  , listAllTransactions
  , listTransactionsForAccount
  , listTransactionsInMonth
  )
import Db.Transaction.Row (CorruptRow (..))
import Db.Transaction.Write
  ( attachImportHash
  , insertInflow
  , insertInflowInTx
  , insertSpending
  , insertSpendingInTx
  , insertTransfer
  , insertTransferWithHashes
  , insertTransferWithHashesInTx
  )

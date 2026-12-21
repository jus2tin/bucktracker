-- | Decodes @transactions@\/@transaction_lines@ rows into
-- 'Domain.Transaction.Transaction' (AUDIT-22, split out of the former
-- 810-LOC @Db.Transaction@): the one place the 10-column
-- @transactions@ row shape and its per-'Domain.Transaction.Categorization'-kind
-- assembly logic live, shared by every query in "Db.Transaction.Query".
module Db.Transaction.Row
  ( TransactionRow (..)
  , LineRow (..)
  , GroupedLineRow (..)
  , transactionColumnsSelect
  , assembleTransaction
  , rowToTransaction
  , rowToTransactionTx
  , rowsToTransactions
  , rowsToTransactionsTx
  , allRowsToTransactions
  , allRowsToTransactionsTx
  , fetchLines
  , fetchLinesGrouped
  , fetchAllLinesGrouped
  ) where

import Control.Exception (throwIO)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Database.SQLite.Simple (FromRow (..), Only (Only), Query, ToRow, field)
import Db.Error (CorruptDatabaseRow (CorruptDatabaseRow))
import Db.Field ()
import Db.Handle (DbConn)
import Db.Sql (queryRead, queryRead_, sqlQuery, sqlQuery_)
import Db.Tx (ReadTx)
import Domain.Id (IdMap, emptyIdMap, fromDistinctAscListId, idKeyInt64, lookupId)
import Domain.Internal.Reconstruct (TransactionFields (..), unsafeMkTransferLeg, unsafeReconstructTransaction)
import Domain.Transaction
  ( Categorization (Categorized, Inflow)
  , Transaction
  , TransactionLine (..)
  )
import Domain.Types
  ( AccountId
  , CategoryId
  , Cents
  , ImportHash
  , TransactionId
  , TransactionStatus
  , TransferId
  )

-- | Only thrown if a row has a shape that, given the CHECK constraints
-- in the migrations, should be impossible (e.g. kind = @inflow@ but
-- amount is NULL). Not a silent, wrong default: that would corrupt
-- data; a plain 'error'/@fromJust@ would in turn break the
-- total-functions rule. 'Db.Error.CorruptDatabaseRow' is the IO
-- equivalent: an explicit, typed, catchable exception.
requireField :: TransactionId -> Text -> Maybe a -> IO a
requireField txId' label = maybe (throwIO (CorruptDatabaseRow "transactions" (Just (idKeyInt64 txId')) label)) pure

-- | The one @transactions@ column list every @SELECT@ against it
-- shares (AUDIT-22: this used to be spelled out literally, identically,
-- five separate times across the module).
transactionColumnsSelect :: Query
transactionColumnsSelect =
  "id, account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash"

-- Plain row representation of the transactions table, before merging
-- with transaction_lines (for 'Categorized') into a real 'Transaction'.
data TransactionRow = TransactionRow
  { trId          :: TransactionId
  , trAccount     :: AccountId
  , trDate        :: Day
  , trPayee       :: Text
  , trStatus      :: TransactionStatus
  , trKind        :: Text
  , trAmount      :: Maybe Cents
  , trTransferId  :: Maybe TransferId
  , trCounterpart :: Maybe AccountId
  , trImportHash  :: Maybe ImportHash
  }

instance FromRow TransactionRow where
  fromRow =
    TransactionRow
      <$> field <*> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field <*> field

-- | A private row shape for @transaction_lines@ (category_id, amount)
-- — kept separate from 'Domain.Transaction.TransactionLine' itself so
-- that type never needs its own @FromRow@ instance (which would be an
-- orphan: neither @FromRow@ nor 'TransactionLine' come from this
-- module).
data LineRow = LineRow CategoryId Cents

instance FromRow LineRow where
  fromRow = LineRow <$> field <*> field

toTransactionLine :: LineRow -> TransactionLine
toTransactionLine (LineRow cid amt) = TransactionLine cid amt

-- | Same idea, for the batched @SELECT@ in 'fetchLinesGrouped' below,
-- which additionally needs @transaction_id@ to group by.
data GroupedLineRow = GroupedLineRow TransactionId LineRow

instance FromRow GroupedLineRow where
  fromRow = GroupedLineRow <$> field <*> fromRow

-- | Assembles one 'Transaction' from its plain row plus however the
-- caller chooses to produce this row's lines (only ever actually run
-- when @trKind row == "categorized"@) — shared by the single-row path
-- ('rowToTransaction', via 'fetchLines') and the batched path
-- ('rowsToTransactions', via a pre-fetched 'Map.Map'), so both apply
-- the exact same kind dispatch. Any @trKind@ other than
-- @"inflow"@\/@"transfer"@\/@"categorized"@ throws
-- 'Db.Error.CorruptDatabaseRow' instead of silently treating it as
-- categorized — the migrations' own @CHECK@ constraint should make
-- this unreachable, but a later migration relaxing that constraint
-- must fail loudly here, not misread the row.
assembleTransaction :: IO (NonEmpty TransactionLine) -> TransactionRow -> IO Transaction
assembleTransaction fetchCategorizedLines row = do
  categorization <- case row.trKind of
    "inflow" -> Inflow <$> requireField row.trId "transactions.amount (kind=inflow)" row.trAmount
    "transfer" ->
      unsafeMkTransferLeg
        <$> requireField row.trId "transactions.transfer_id (kind=transfer)" row.trTransferId
        <*> requireField row.trId "transactions.counterpart_account_id (kind=transfer)" row.trCounterpart
        <*> requireField row.trId "transactions.amount (kind=transfer)" row.trAmount
    "categorized" -> Categorized <$> fetchCategorizedLines
    other ->
      throwIO (CorruptDatabaseRow "transactions" (Just (idKeyInt64 row.trId)) ("unknown transactions.kind: " <> other))
  pure $ unsafeReconstructTransaction TransactionFields
    { id             = row.trId
    , accountId      = row.trAccount
    , date           = row.trDate
    , payee          = row.trPayee
    , status         = row.trStatus
    , categorization = categorization
    , importHash     = row.trImportHash
    }

-- | One row at a time, each with its own @SELECT@ for its lines (if
-- any) — fine for 'Db.Transaction.Query.getTransaction'\/
-- 'Db.Transaction.Query.transferSiblingsOf', which only ever handle a
-- single row or a one-element sibling list. See 'rowsToTransactions'
-- for the batched equivalent used by every multi-row listing.
rowToTransaction :: DbConn -> TransactionRow -> IO Transaction
rowToTransaction conn row = assembleTransaction (fetchLines conn row.trId) row

-- | Like 'rowToTransaction', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1) — for "Db.Transaction.Query"'s own @*Tx@ siblings.
rowToTransactionTx :: ReadTx -> TransactionRow -> IO Transaction
rowToTransactionTx tx row = assembleTransaction (fetchLinesTx tx row.trId) row

fetchLines :: DbConn -> TransactionId -> IO (NonEmpty TransactionLine)
fetchLines conn txId' = do
  rows <-
    sqlQuery
      conn
      "SELECT category_id, amount FROM transaction_lines WHERE transaction_id = ? ORDER BY id"
      (Only txId')
  case map toTransactionLine rows of
    (x : xs) -> pure (x :| xs)
    [] ->
      throwIO
        ( CorruptDatabaseRow
            "transaction_lines"
            (Just (idKeyInt64 txId'))
            ("none for kind='categorized' transaction " <> Text.pack (show txId'))
        )

-- | Like 'fetchLines', scoped to an open 'Db.Tx.ReadTx' (AUDIT-47-F1).
fetchLinesTx :: ReadTx -> TransactionId -> IO (NonEmpty TransactionLine)
fetchLinesTx tx txId' = do
  rows <-
    queryRead
      tx
      "SELECT category_id, amount FROM transaction_lines WHERE transaction_id = ? ORDER BY id"
      (Only txId')
  case map toTransactionLine rows of
    (x : xs) -> pure (x :| xs)
    [] ->
      throwIO
        ( CorruptDatabaseRow
            "transaction_lines"
            (Just (idKeyInt64 txId'))
            ("none for kind='categorized' transaction " <> Text.pack (show txId'))
        )

-- | The batched equivalent of calling 'rowToTransaction' once per row
-- (Track B §1.2): replaces what would otherwise be one @SELECT@ per
-- 'Categorized' row — an O(N) round trip in a loop — with at most one
-- single @SELECT@ for the whole batch, used by every multi-row listing
-- in "Db.Transaction.Query". Skips that @SELECT@ entirely when none of
-- @rows@ is 'Categorized' in the first place. @predicateClause@\/
-- @predicateParams@ (AUDIT-31) must match the parent query's own
-- @WHERE@ clause exactly (e.g. @"account_id = ?"@ with the same
-- 'AccountId') — passed straight through to 'fetchLinesGrouped' so the
-- @transaction_lines@ scan is scoped to the same rows the caller
-- already fetched, instead of the whole table.
rowsToTransactions :: ToRow q => DbConn -> Query -> q -> [TransactionRow] -> IO [Transaction]
rowsToTransactions conn predicateClause predicateParams rows =
  rowsToTransactionsWith rows (fetchLinesGrouped conn predicateClause predicateParams)

-- | Like 'rowsToTransactions', but for 'Db.Transaction.Query.listAllTransactions'
-- (MOD-2): unlike every other listing, it already has no predicate to
-- scope by, so it goes straight to 'fetchAllLinesGrouped' instead of
-- going through 'fetchLinesGrouped' with the always-true
-- @WHERE transaction_id IN (SELECT id FROM transactions WHERE 1 = 1)@
-- this used to build (a full, index-defeating subquery scan to express
-- "no scoping at all").
allRowsToTransactions :: DbConn -> [TransactionRow] -> IO [Transaction]
allRowsToTransactions conn rows = rowsToTransactionsWith rows (fetchAllLinesGrouped conn)

-- | Like 'rowsToTransactions', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1).
rowsToTransactionsTx :: ToRow q => ReadTx -> Query -> q -> [TransactionRow] -> IO [Transaction]
rowsToTransactionsTx tx predicateClause predicateParams rows =
  rowsToTransactionsWith rows (fetchLinesGroupedTx tx predicateClause predicateParams)

-- | Like 'allRowsToTransactions', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1).
allRowsToTransactionsTx :: ReadTx -> [TransactionRow] -> IO [Transaction]
allRowsToTransactionsTx tx rows = rowsToTransactionsWith rows (fetchAllLinesGroupedTx tx)

-- | Shared by 'rowsToTransactions'\/'allRowsToTransactions': assembles
-- every row, fetching 'Categorized' lines via whichever @IdMap@-producing
-- action the caller already chose to match its own scope.
rowsToTransactionsWith :: [TransactionRow] -> IO (IdMap TransactionId (NonEmpty TransactionLine)) -> IO [Transaction]
rowsToTransactionsWith rows fetchGrouped = do
  linesMap <-
    if any ((== "categorized") . (.trKind)) rows
      then fetchGrouped
      else pure emptyIdMap
  traverse (\row -> assembleTransaction (lookupLinesOrThrow linesMap row) row) rows

lookupLinesOrThrow :: IdMap TransactionId (NonEmpty TransactionLine) -> TransactionRow -> IO (NonEmpty TransactionLine)
lookupLinesOrThrow linesMap row =
  maybe
    ( throwIO
        ( CorruptDatabaseRow
            "transaction_lines"
            (Just (idKeyInt64 row.trId))
            ("none for kind='categorized' transaction " <> Text.pack (show row.trId))
        )
    )
    pure
    (lookupId row.trId linesMap)

-- | Every row of @transaction_lines@ belonging to a transaction
-- matching @predicateClause@\/@predicateParams@, in one round trip,
-- grouped by 'Domain.Id.TransactionId' (AUDIT-31: scoped via a correlated
-- subquery against @transactions@ instead of scanning
-- @transaction_lines@ unconditionally — the exact scope
-- 'rowsToTransactions'\' callers need is whatever rows they themselves
-- already fetched).
fetchLinesGrouped
  :: ToRow q => DbConn -> Query -> q -> IO (IdMap TransactionId (NonEmpty TransactionLine))
fetchLinesGrouped conn predicateClause predicateParams = do
  rows <-
    sqlQuery
      conn
      ( "SELECT transaction_id, category_id, amount FROM transaction_lines"
          <> " WHERE transaction_id IN (SELECT id FROM transactions WHERE " <> predicateClause <> ")"
          <> " ORDER BY transaction_id, id"
      )
      predicateParams
  pure (groupLines rows)

-- | Like 'fetchLinesGrouped', but for every @transaction_lines@ row in
-- the whole table — 'allRowsToTransactions'’s own unscoped read (MOD-2).
fetchAllLinesGrouped :: DbConn -> IO (IdMap TransactionId (NonEmpty TransactionLine))
fetchAllLinesGrouped conn = do
  rows <- sqlQuery_ conn "SELECT transaction_id, category_id, amount FROM transaction_lines ORDER BY transaction_id, id"
  pure (groupLines rows)

-- | Like 'fetchLinesGrouped', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1).
fetchLinesGroupedTx
  :: ToRow q => ReadTx -> Query -> q -> IO (IdMap TransactionId (NonEmpty TransactionLine))
fetchLinesGroupedTx tx predicateClause predicateParams = do
  rows <-
    queryRead
      tx
      ( "SELECT transaction_id, category_id, amount FROM transaction_lines"
          <> " WHERE transaction_id IN (SELECT id FROM transactions WHERE " <> predicateClause <> ")"
          <> " ORDER BY transaction_id, id"
      )
      predicateParams
  pure (groupLines rows)

-- | Like 'fetchAllLinesGrouped', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1).
fetchAllLinesGroupedTx :: ReadTx -> IO (IdMap TransactionId (NonEmpty TransactionLine))
fetchAllLinesGroupedTx tx = do
  rows <- queryRead_ tx "SELECT transaction_id, category_id, amount FROM transaction_lines ORDER BY transaction_id, id"
  pure (groupLines rows)

-- | @O(L)@ (MOD-2, replacing an @O(N)@ fold through 'Data.Map.Strict'):
-- @rows@ already arrive @ORDER BY transaction_id, id@, so
-- 'NonEmpty.groupBy' splits them into one run per transaction — each
-- run already in the ascending-@id@ order 'fetchLines' itself relies
-- on, no separate reverse needed — and those runs, themselves already
-- strictly ascending by 'Domain.Id.TransactionId' (rows arrived in that order),
-- build the 'IdMap' via 'Domain.Id.fromDistinctAscListId' rather than
-- the @log@-factor 'Domain.Id.fromListId'.
groupLines :: [GroupedLineRow] -> IdMap TransactionId (NonEmpty TransactionLine)
groupLines rows =
  fromDistinctAscListId [(groupKey grp, NonEmpty.map toLine grp) | grp <- NonEmpty.groupBy sameTransaction rows]
  where
    sameTransaction (GroupedLineRow a _) (GroupedLineRow b _) = a == b
    groupKey (GroupedLineRow tid _ :| _) = tid
    toLine (GroupedLineRow _ lineRow) = toTransactionLine lineRow

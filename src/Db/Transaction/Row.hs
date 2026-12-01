-- | Decodes @transactions@\/@transaction_lines@ rows into
-- 'Domain.Transaction.Transaction' (AUDIT-22, split out of the former
-- 810-LOC @Db.Transaction@): the one place the 10-column
-- @transactions@ row shape and its per-'Domain.Transaction.Categorization'-kind
-- assembly logic live, shared by every query in "Db.Transaction.Query".
module Db.Transaction.Row
  ( TransactionRow (..)
  , LineRow (..)
  , GroupedLineRow (..)
  , CorruptRow (..)
  , transactionColumnsSelect
  , assembleTransaction
  , rowToTransaction
  , rowsToTransactions
  , fetchLines
  , fetchLinesGrouped
  ) where

import Control.Exception (Exception, throwIO)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Database.SQLite.Simple
  ( Connection
  , FromRow (..)
  , Only (Only)
  , Query
  , field
  , query
  , query_
  )
import Db.Field ()
import Domain.Transaction
  ( Categorization (Categorized, Inflow, TransferLeg)
  , Transaction
  , TransactionLine (..)
  , unsafeReconstructTransaction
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
-- in the migrations, should be impossible (e.g. kind = 'inflow' but
-- amount is NULL). Not a silent, wrong default: that would corrupt
-- data; a plain 'error'/'fromJust' would in turn break the
-- total-functions rule. This is the IO equivalent: an explicit, typed,
-- catchable exception.
newtype CorruptRow = CorruptRow Text deriving stock (Show)
instance Exception CorruptRow

requireField :: Text -> Maybe a -> IO a
requireField label = maybe (throwIO (CorruptRow label)) pure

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
-- that type never needs its own 'FromRow' instance (which would be an
-- orphan: neither 'FromRow' nor 'TransactionLine' come from this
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
-- @"inflow"@\/@"transfer"@\/@"categorized"@ throws 'CorruptRow' instead
-- of silently treating it as categorized — the migrations' own @CHECK@
-- constraint should make this unreachable, but a later migration
-- relaxing that constraint must fail loudly here, not misread the row.
assembleTransaction :: IO (NonEmpty TransactionLine) -> TransactionRow -> IO Transaction
assembleTransaction fetchCategorizedLines row = do
  categorization <- case trKind row of
    "inflow" -> Inflow <$> requireField "transactions.amount (kind=inflow)" (trAmount row)
    "transfer" ->
      TransferLeg
        <$> requireField "transactions.transfer_id (kind=transfer)" (trTransferId row)
        <*> requireField "transactions.counterpart_account_id (kind=transfer)" (trCounterpart row)
        <*> requireField "transactions.amount (kind=transfer)" (trAmount row)
    "categorized" -> Categorized <$> fetchCategorizedLines
    other -> throwIO (CorruptRow ("unknown transactions.kind: " <> other))
  pure
    ( unsafeReconstructTransaction
        (trId row) (trAccount row) (trDate row) (trPayee row) (trStatus row) categorization (trImportHash row)
    )

-- | One row at a time, each with its own @SELECT@ for its lines (if
-- any) — fine for 'Db.Transaction.Query.getTransaction'\/
-- 'Db.Transaction.Query.transferSiblingsOf', which only ever handle a
-- single row or a one-element sibling list. See 'rowsToTransactions'
-- for the batched equivalent used by every multi-row listing.
rowToTransaction :: Connection -> TransactionRow -> IO Transaction
rowToTransaction conn row = assembleTransaction (fetchLines conn (trId row)) row

fetchLines :: Connection -> TransactionId -> IO (NonEmpty TransactionLine)
fetchLines conn txId' = do
  rows <-
    query
      conn
      "SELECT category_id, amount FROM transaction_lines WHERE transaction_id = ? ORDER BY id"
      (Only txId')
  case map toTransactionLine rows of
    (x : xs) -> pure (x :| xs)
    [] ->
      throwIO
        (CorruptRow ("transaction_lines has none for kind='categorized' transaction " <> Text.pack (show txId')))

-- | The batched equivalent of calling 'rowToTransaction' once per row
-- (Track B §1.2): replaces what would otherwise be one @SELECT@ per
-- 'Categorized' row — an O(N) round trip in a loop — with at most one
-- single @SELECT@ for the whole batch, used by every multi-row listing
-- in "Db.Transaction.Query". Skips that @SELECT@ entirely when none of
-- @rows@ is 'Categorized' in the first place.
rowsToTransactions :: Connection -> [TransactionRow] -> IO [Transaction]
rowsToTransactions conn rows = do
  linesMap <-
    if any ((== "categorized") . trKind) rows
      then fetchLinesGrouped conn
      else pure Map.empty
  traverse (\row -> assembleTransaction (lookupLinesOrThrow linesMap row) row) rows

lookupLinesOrThrow :: Map.Map TransactionId (NonEmpty TransactionLine) -> TransactionRow -> IO (NonEmpty TransactionLine)
lookupLinesOrThrow linesMap row =
  maybe
    ( throwIO
        (CorruptRow ("transaction_lines has none for kind='categorized' transaction " <> Text.pack (show (trId row))))
    )
    pure
    (Map.lookup (trId row) linesMap)

-- | Every row of @transaction_lines@, in one round trip, grouped by
-- 'TransactionId' — rows for the same transaction stay in the same
-- ascending-@id@ order 'fetchLines' itself relies on (@O(N log N)@ via
-- repeated 'Map.insertWith', not a concern at this data volume). Note:
-- in GHC 9.10 (base-4.20), 'foldl'' is exported by Prelude — do NOT
-- import Data.List (foldl') or -Wall emits a redundant-import warning.
fetchLinesGrouped :: Connection -> IO (Map.Map TransactionId (NonEmpty TransactionLine))
fetchLinesGrouped conn = do
  rows <- query_ conn "SELECT transaction_id, category_id, amount FROM transaction_lines ORDER BY transaction_id, id"
  pure (foldl' addLine Map.empty rows)
  where
    addLine acc (GroupedLineRow tid lineRow) =
      Map.insertWith (\new old -> old <> new) tid (toTransactionLine lineRow :| []) acc

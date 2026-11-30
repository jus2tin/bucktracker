-- | Duplicate classification for Track C's import preview (§2.3, §4.2
-- of @docs\/phases\/track-c-abn-amro-import-spec.md@): the one place
-- an already-parsed, already-hashed 'ImportedRow' gets compared
-- against what's already in @transactions@ for the target account.
module Db.Import
  ( classifyDuplicates
  , CommitAction (..)
  , CommitRowInput (..)
  , commitImportBatch
  ) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (Day, diffDays)
import Database.SQLite.Simple (Connection, Only, query)
import Db.Transaction
  ( attachImportHash
  , insertInflow
  , insertSpendingInTx
  , insertTransferWithHashesInTx
  , listTransactionsForAccount
  )
import Db.Tx (withImmediateTransaction)
import Domain.Import (DuplicateStatus (..), ImportedRow (..))
import Domain.Transaction (Transaction (..), TransactionLine (TransactionLine), transactionAmount)
import Domain.Types
  ( AccountId
  , CategoryId
  , Cents
  , ImportHash
  , TransactionId
  , TransactionStatus (Cleared)
  , negateCents
  , zeroCents
  )

-- | Classifies every parsed row against the target account's existing
-- transactions:
--
-- * 'ExactDuplicate' — some existing row on this account already
--   carries exactly this 'ImportHash' (the @UNIQUE (account_id,
--   import_hash)@ index would reject a second insert of it anyway;
--   classifying it here lets the Import Preview UI show it
--   collapsed\/skipped *before* ever attempting that insert).
-- * 'PossibleDuplicate' — no hash match, but some existing row has the
--   exact same signed amount within +/- 2 days (§2.3's cross-format\/
--   manual-entry soft match) — the UI defaults this to unchecked
--   (skip) rather than silently importing a probable re-entry.
-- * 'NewEntry' — neither of the above.
classifyDuplicates :: Connection -> AccountId -> [ImportedRow] -> IO [(ImportedRow, DuplicateStatus)]
classifyDuplicates conn aid rows = do
  existing <- listTransactionsForAccount conn aid
  pure (map (classifyOne existing) rows)

classifyOne :: [Transaction] -> ImportedRow -> (ImportedRow, DuplicateStatus)
classifyOne existing row
  | any (hashMatches (irImportHash row)) existing = (row, ExactDuplicate)
  | otherwise = case possibleMatch existing row of
      Just (tid, day, payee) -> (row, PossibleDuplicate tid day payee)
      Nothing -> (row, NewEntry)

hashMatches :: ImportHash -> Transaction -> Bool
hashMatches h tx = txImportHash tx == Just h

-- | §4.2's internal-transfer dedup rule folds naturally into this
-- same amount-\/date-based soft match: once Checking's import creates
-- *both* legs of a transfer (hashing only Checking's own leg),
-- Savings' still-unhashed @+€300@ leg is already sitting in
-- @transactions@ — so when Savings' own statement is imported later,
-- its matching @+€300@ row is classified 'PossibleDuplicate' against
-- that exact leg, carrying its 'TransactionId'. "Api.Import"'s commit
-- step uses that id to attach the new hash to the *existing* leg
-- ('Db.Transaction.attachImportHash') instead of inserting a second
-- transfer pair, rather than this module needing a second,
-- transfer-specific lookup.
possibleMatch :: [Transaction] -> ImportedRow -> Maybe (TransactionId, Day, Text)
possibleMatch txs row =
  listToMaybe
    [ (txId tx, txDate tx, txPayee tx)
    | tx <- txs
    , transactionAmount tx == irAmount row
    , abs (diffDays (txDate tx) (irBookingDate row)) <= 2
    ]

-- * Committing a batch (AUDIT-10)

-- | What a checked, validated row is about to become — "Api.Import"
-- has already resolved the posted @action@ string into one of these,
-- checking the target category\/account actually exists and isn't
-- archived, before this ever reaches the database.
data CommitAction
  = CommitInflow
  | CommitCategory CategoryId
  | -- | The transfer's *other* account, and — when this row matched an
    -- existing, still-unhashed leg during classification
    -- ('PossibleDuplicate') — that leg's id, to attach to instead of
    -- inserting a fresh pair (§4.2's internal-transfer dedup rule).
    CommitTransfer AccountId (Maybe TransactionId)
  deriving stock (Eq, Show)

-- | One row "Api.Import" has already validated and is ready to write:
-- a non-empty payee, a non-zero amount, and an action whose target
-- (category\/account) is confirmed to exist and be active.
data CommitRowInput = CommitRowInput
  { criDay    :: Day
  , criAmount :: Cents
  , criPayee  :: Text
  , criHash   :: ImportHash
  , criAction :: CommitAction
  } deriving stock (Eq, Show)

-- | The whole @POST \/import\/commit@ batch, in one
-- 'Db.Tx.withImmediateTransaction' (AUDIT-10) — not one transaction
-- per row, so a mid-batch failure can't leave a half-imported
-- statement, and two concurrent/duplicate submissions of the same
-- file can't race each other row by row. Idempotent: a row whose
-- @(account_id, import_hash)@ already exists is silently skipped
-- (counted, not retried or errored) rather than throwing
-- @SQLITE_CONSTRAINT_UNIQUE@ against the partial unique index — the
-- same outcome a second, accidental double-click on "Import selected
-- rows" should always have. Returns @(importedCount, skippedCount)@.
commitImportBatch :: Connection -> AccountId -> [CommitRowInput] -> IO (Int, Int)
commitImportBatch conn targetAccountId rows = withImmediateTransaction conn $ do
  written <- traverse (commitOneRow conn targetAccountId) rows
  let imported = length (filter id written)
  pure (imported, length rows - imported)

commitOneRow :: Connection -> AccountId -> CommitRowInput -> IO Bool
commitOneRow conn targetAccountId row = do
  alreadyImported <- transactionExistsWithHash conn targetAccountId (criHash row)
  if alreadyImported
    then pure False
    else case criAction row of
      CommitInflow ->
        True <$ insertInflow conn targetAccountId (criDay row) (criPayee row) Cleared (criAmount row) (Just (criHash row))
      CommitCategory cid ->
        isRight
          <$> insertSpendingInTx
            conn
            targetAccountId
            (criDay row)
            (criPayee row)
            Cleared
            (TransactionLine cid (criAmount row) :| [])
            (Just (criHash row))
      CommitTransfer _otherAccountId (Just existingLegId) -> attachImportHash conn targetAccountId existingLegId (criHash row)
      CommitTransfer otherAccountId Nothing ->
        -- Direction, and which leg gets the hash, both follow the
        -- *sign* of this row's own amount on targetAccountId: negative
        -- means targetAccountId is the "from" (losing) side, positive
        -- means it's the "to" (receiving) side (AUDIT-09) — never the
        -- other way around, and never independently chosen.
        let (fromAccountId, toAccountId, transferAmount, hashes)
              | criAmount row < zeroCents =
                  (targetAccountId, otherAccountId, negateCents (criAmount row), (Just (criHash row), Nothing))
              | otherwise = (otherAccountId, targetAccountId, criAmount row, (Nothing, Just (criHash row)))
        in isRight <$> insertTransferWithHashesInTx conn (fromAccountId, toAccountId) (criDay row) Cleared transferAmount hashes

transactionExistsWithHash :: Connection -> AccountId -> ImportHash -> IO Bool
transactionExistsWithHash conn aid hash = do
  rows <- query conn "SELECT 1 FROM transactions WHERE account_id = ? AND import_hash = ? LIMIT 1" (aid, hash) :: IO [Only Int]
  pure (not (null rows))

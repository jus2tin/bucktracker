-- | Duplicate classification for Track C's import preview (§2.3, §4.2
-- of @docs\/phases\/track-c-abn-amro-import-spec.md@): the one place
-- an already-parsed, already-hashed 'ImportedRow' gets compared
-- against what's already in @transactions@ for the target account.
module Db.Import
  ( classifyDuplicates
  ) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (Day, diffDays)
import Database.SQLite.Simple (Connection)
import Db.Transaction (listTransactionsForAccount)
import Domain.Import (DuplicateStatus (..), ImportedRow (..))
import Domain.Transaction (Transaction (..), transactionAmount)
import Domain.Types (AccountId, ImportHash, TransactionId)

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

-- | Duplicate classification for Track C's import preview (§2.3, §4.2
-- of @docs\/phases\/track-c-abn-amro-import-spec.md@): the one place
-- an already-parsed, already-hashed 'ImportedRow' gets compared
-- against what's already in @transactions@ for the target account.
module Db.Import
  ( classifyDuplicates
  , CommitAction (..)
  , CommitRowInput (..)
  , commitImportBatch
  , loadImportContext
  , preparePreview
  ) where

import Control.Monad.Except (ExceptT (ExceptT), throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (Day, diffDays)
import Database.SQLite.Simple (Only, query)
import qualified Db.Account as Account
import Db.Category (listCategories)
import Db.Handle (DbConn, unwrapDbConn)
import Db.Transaction
  ( attachImportHash
  , insertInflowInTx
  , insertSpendingInTx
  , insertTransferWithHashesInTx
  , listTransactionsForAccount
  )
import Db.Tx (withImmediateTransactionE, withReadSnapshot)
import Domain.Account (Account)
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (ArchivedCategory))
import Domain.Import (DuplicateStatus (..), ImportedRow (..))
import Domain.Transaction (Transaction, TransactionLine (TransactionLine), transactionAmount)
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
classifyDuplicates :: DbConn -> AccountId -> [ImportedRow] -> IO [(ImportedRow, DuplicateStatus)]
classifyDuplicates conn aid rows = do
  existing <- listTransactionsForAccount conn aid
  pure (map (classifyOne existing) rows)

classifyOne :: [Transaction] -> ImportedRow -> (ImportedRow, DuplicateStatus)
classifyOne existing row
  | any (hashMatches row.importHash) existing = (row, ExactDuplicate)
  | otherwise = case possibleMatch existing row of
      Just (tid, day, payee) -> (row, PossibleDuplicate tid day payee)
      Nothing -> (row, NewEntry)

hashMatches :: ImportHash -> Transaction -> Bool
hashMatches h tx = tx.importHash == Just h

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
    [ (tx.id, tx.date, tx.payee)
    | tx <- txs
    , transactionAmount tx == row.amount
    , abs (diffDays tx.date row.bookingDate) <= 2
    ]

-- | @GET \/import@'s own read: just the account list, for the "target
-- account" picker (DECOUPLE-01).
loadImportContext :: DbConn -> IO [Account]
loadImportContext = Account.listAccounts

-- | @POST \/import\/preview@'s own read, once the uploaded statement has
-- already been parsed (DECOUPLE-01): classifies every row against the
-- target account's existing transactions, and fetches the active
-- category list the preview table's per-row picker offers — both on
-- one 'Db.Tx.withReadSnapshot' (Carbon's Level 1 audit), so neither can
-- see a write (e.g. a category archived) land in between them.
preparePreview :: DbConn -> AccountId -> [ImportedRow] -> IO ([Category], [(ImportedRow, DuplicateStatus)])
preparePreview conn aid rows = withReadSnapshot (unwrapDbConn conn) $ do
  classified <- classifyDuplicates conn aid rows
  categories <- filter (not . isArchivedCategory) <$> listCategories conn
  pure (categories, classified)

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
-- 'Db.Tx.withImmediateTransactionE' (AUDIT-10) — not one transaction
-- per row, so a mid-batch failure can't leave a half-imported
-- statement, and two concurrent/duplicate submissions of the same
-- file can't race each other row by row. Idempotent: a row whose
-- @(account_id, import_hash)@ already exists is silently skipped
-- (counted, not retried or errored) rather than throwing
-- @SQLITE_CONSTRAINT_UNIQUE@ against the partial unique index — the
-- same outcome a second, accidental double-click on "Import selected
-- rows" should always have. Any other 'DomainError' (AUDIT-23 — e.g. a
-- category archived, or an account archived, concurrently with this
-- very commit) now rolls back the *entire* batch instead of silently
-- discarding just that one row's write via @isRight@: "Api.Import"
-- surfaces the failure as a @400@, with nothing imported, rather than
-- a cheerful "N row(s) imported" that quietly undercounts. Returns
-- @(importedCount, skippedCount)@ on success.
commitImportBatch :: DbConn -> AccountId -> [CommitRowInput] -> IO (Either DomainError (Int, Int))
commitImportBatch conn targetAccountId rows = withImmediateTransactionE (unwrapDbConn conn) $ do
  categories <- liftIO (listCategories conn)
  written <- traverse (commitOneRow conn targetAccountId categories) rows
  let imported = length (filter id written)
  pure (imported, length rows - imported)

-- | Re-checks the target category's existence\/archived status against
-- a fresh, in-transaction read (AUDIT-23) — "Api.Import"'s own
-- @resolveCommitRow@ already checked this against a *pre*-transaction
-- snapshot of @categories@, which a concurrent archive landing between
-- that check and this commit (or between two rows of the same large
-- batch) could since have invalidated.
commitOneRow :: DbConn -> AccountId -> [Category] -> CommitRowInput -> ExceptT DomainError IO Bool
commitOneRow conn targetAccountId categories row = do
  alreadyImported <- liftIO (transactionExistsWithHash conn targetAccountId (criHash row))
  if alreadyImported
    then pure False
    else case criAction row of
      CommitInflow ->
        True <$ ExceptT (insertInflowInTx conn targetAccountId (criDay row) (criPayee row) Cleared (criAmount row) (Just (criHash row)))
      CommitCategory cid -> do
        case find ((== cid) . (.id)) categories of
          Just cat | not (isArchivedCategory cat) -> pure ()
          _ -> throwError ArchivedCategory
        True
          <$ ExceptT
            ( insertSpendingInTx
                conn
                targetAccountId
                (criDay row)
                (criPayee row)
                Cleared
                (TransactionLine cid (criAmount row) :| [])
                (Just (criHash row))
            )
      CommitTransfer _otherAccountId (Just existingLegId) -> liftIO (attachImportHash conn targetAccountId existingLegId (criHash row))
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
        in True <$ ExceptT (insertTransferWithHashesInTx conn (fromAccountId, toAccountId) (criDay row) Cleared transferAmount hashes)

transactionExistsWithHash :: DbConn -> AccountId -> ImportHash -> IO Bool
transactionExistsWithHash conn aid hash = do
  rows <- query (unwrapDbConn conn) "SELECT 1 FROM transactions WHERE account_id = ? AND import_hash = ? LIMIT 1" (aid, hash) :: IO [Only Int]
  pure (not (null rows))

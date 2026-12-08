-- | Duplicate classification for Track C's import preview (§2.3, §4.2
-- of @docs\/phases\/track-c-abn-amro-import-spec.md@): the one place
-- an already-parsed, already-hashed 'ImportedRow' gets compared
-- against what's already in @transactions@ for the target account.
module Db.Import
  ( classifyDuplicates
  , classifyDuplicatesTx
  , CommitAction (..)
  , CommitRowInput (..)
  , commitImportBatch
  , loadImportContext
  , loadImportPageSnapshot
  , preparePreview
  ) where

import Control.Monad (foldM, unless, when)
import Control.Monad.Except (ExceptT (ExceptT), throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (Day, addDays)
import Database.SQLite.Simple (Connection, Only (Only), query)
import qualified Db.Account as Account
import Db.Category (listCategories)
import Db.Handle (DbConn, unwrapDbConn, wrapDbConn)
import qualified Db.PayeeRule as PayeeRule
import qualified Db.Transaction as Transaction
import Db.Tx (ReadTx, WriteTx, readTxConn, withReadTx, withWriteTxE, writeTxConn)
import Domain.Account (Account, isOnBudget)
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (ArchivedCategory, CategorizedTransactionRequiresOnBudgetAccount))
import Domain.Id (IdSet, fromListIdSet, memberIdSet)
import Domain.Import (DuplicateStatus (..), ImportedRow (..))
import Domain.Import.Rules (PayeeRule, PayeeRuleAction (ActionCategory, ActionInflow, ActionTransfer))
import Domain.Transaction (Transaction, TransactionLine (TransactionLine), transactionAmount)
import Infra.Trace (withSpanIO)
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
--
-- 'classifyDuplicates' opens its own 'withReadTx' snapshot, for
-- existing callers (and tests) that just have a 'DbConn' and don't
-- already hold one open; 'classifyDuplicatesTx' (MOD-2) is the actual,
-- non-self-wrapping core, for a caller ('preparePreview') that must
-- run this on a snapshot it already has open instead of nesting a
-- second one — SQLite refuses a nested @BEGIN@. Either way, its own
-- read — 'Db.Transaction.listTransactionsForAccountTx' — is itself two
-- queries (transaction rows, then their lines), and without a shared
-- snapshot a transaction (and its lines) deleted by a *different*
-- connection in between those two could otherwise throw
-- 'Db.Transaction.Row.CorruptRow'.
classifyDuplicates :: DbConn -> AccountId -> [ImportedRow] -> IO [(ImportedRow, DuplicateStatus)]
classifyDuplicates dbConn aid rows = withReadTx (unwrapDbConn dbConn) (\tx -> classifyDuplicatesTx tx aid rows)

classifyDuplicatesTx :: ReadTx -> AccountId -> [ImportedRow] -> IO [(ImportedRow, DuplicateStatus)]
classifyDuplicatesTx tx aid rows = do
  existing <- Transaction.listTransactionsForAccountTx tx aid
  let index = buildDupIndex existing
  pure (map (classifyOne index) rows)

-- | Every existing transaction's 'ImportHash' and @(date, amount)@,
-- indexed once per 'classifyDuplicates' call (MOD-2) instead of the
-- @O(existing × rows)@ pair of linear scans ('any'\/'listToMaybe' over
-- the whole @existing@ list, once per imported row) this replaces:
-- @O((existing + rows) log existing)@ overall, each imported row now
-- a handful of 'Set.member'\/'Map.lookup' probes instead of a full
-- scan.
data DupIndex = DupIndex
  { diHashes      :: Set.Set ImportHash
  , diByDayAmount :: Map.Map (Day, Cents) [(TransactionId, Day, Text)]
  }

buildDupIndex :: [Transaction] -> DupIndex
buildDupIndex txs =
  DupIndex
    { diHashes = Set.fromList [h | tx <- txs, h <- maybeToList tx.importHash]
    , diByDayAmount =
        Map.fromListWith
          (flip (++))
          [((tx.date, transactionAmount tx), [(tx.id, tx.date, tx.payee)]) | tx <- txs]
    }

classifyOne :: DupIndex -> ImportedRow -> (ImportedRow, DuplicateStatus)
classifyOne index row
  | Set.member row.importHash (diHashes index) = (row, ExactDuplicate)
  | otherwise = case possibleMatch index row of
      Just (tid, day, payee) -> (row, PossibleDuplicate tid day payee)
      Nothing -> (row, NewEntry)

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
-- transfer-specific lookup. Probes every day in the +\/- 2 day window
-- at @row@'s own amount (five 'Map.lookup's, same window the original
-- per-row scan checked), then — since each day's own bucket is already
-- in ascending-'TransactionId' order ('buildDupIndex''s 'flip (++)')
-- and a 'Data.List.sortOn' is stable — sorts the merged candidates by
-- date so the earliest-dated match wins, exactly matching what a
-- single linear scan over the already date\/id-ordered @existing@ list
-- would have returned first.
possibleMatch :: DupIndex -> ImportedRow -> Maybe (TransactionId, Day, Text)
possibleMatch index row =
  listToMaybe
    ( sortOn
        (\(_, day, _) -> day)
        ( concat
            [ Map.findWithDefault [] (addDays offset row.bookingDate, row.amount) (diByDayAmount index)
            | offset <- [-2 .. 2]
            ]
        )
    )

-- | @GET \/import@'s own read: just the account list, for the "target
-- account" picker (DECOUPLE-01).
loadImportContext :: DbConn -> IO [Account]
loadImportContext = Account.listAccounts

-- | @GET \/import@'s own full page read, and every
-- @\/import\/rules\/:id\/*@ mutation's own re-render afterward (TG2-02):
-- the account list (with every transaction, for the accounts strip),
-- every category (including archived ones -- the rules management
-- section still needs to show an archived rule's own target by name,
-- not just an active one's), and every payee rule, all on one
-- consistent 'Db.Tx.withReadTx' snapshot -- instead of three separate,
-- uncoordinated pool checkouts that could each see a different,
-- inconsistent point in time.
loadImportPageSnapshot :: DbConn -> IO ([Account], [Transaction], [Category], [PayeeRule])
loadImportPageSnapshot dbConn = withReadTx (unwrapDbConn dbConn) $ \tx -> do
  accounts <- Account.listAccounts (wrapDbConn (readTxConn tx))
  txs <- Transaction.listAllTransactionsTx tx
  categories <- listCategories (wrapDbConn (readTxConn tx))
  rules <- PayeeRule.listPayeeRulesTx tx
  pure (accounts, txs, categories, rules)

-- | @POST \/import\/preview@'s own read, once the uploaded statement has
-- already been parsed (DECOUPLE-01): classifies every row against the
-- target account's existing transactions, fetches the active category
-- list the preview table's per-row picker offers, and (Track G Step
-- G-2) the full payee-rule list the preview's default pre-selection is
-- computed from — all three on one 'Db.Tx.withReadTx' (Carbon's Level 1
-- audit), so none of them can see a write (e.g. a category archived, a
-- rule saved by a concurrent commit) land in between them.
preparePreview :: DbConn -> AccountId -> [ImportedRow] -> IO ([Category], [PayeeRule], [(ImportedRow, DuplicateStatus)])
preparePreview dbConn aid rows = withReadTx (unwrapDbConn dbConn) $ \tx -> do
  classified <- classifyDuplicatesTx tx aid rows
  categories <- filter (not . isArchivedCategory) <$> listCategories (wrapDbConn (readTxConn tx))
  rules <- PayeeRule.listPayeeRulesTx tx
  pure (categories, rules, classified)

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
  { criDay      :: Day
  , criAmount   :: Cents
  , criPayee    :: Text
  , criHash     :: ImportHash
  , criAction   :: CommitAction
  , criSaveRule :: Bool -- ^ Track G Step G-2's per-row "Save rule for payee" checkbox.
  } deriving stock (Eq, Show)

-- | The whole @POST \/import\/commit@ batch, in one 'Db.Tx.withWriteTxE'
-- (AUDIT-10) — not one transaction per row, so a mid-batch failure
-- can't leave a half-imported statement, and two concurrent/duplicate
-- submissions of the same file can't race each other row by row.
-- @targetAccountId@ is validated active exactly once for the whole
-- batch (MOD-2 — previously implicit, re-derived nowhere; every raw
-- row insert below trusts this one check instead of each
-- re-validating it), and the active category set plus every already-
-- imported 'ImportHash' on this account are both fetched once up
-- front rather than once per row ('commitOneRow' folds its own newly-
-- inserted hashes into that same set as it goes, so a duplicate row
-- *within* this very batch is still caught without a fresh @SELECT@).
-- Idempotent: a row whose @(account_id, import_hash)@ already exists
-- is silently skipped (counted, not retried or errored) rather than
-- throwing @SQLITE_CONSTRAINT_UNIQUE@ against the partial unique index
-- — the same outcome a second, accidental double-click on "Import
-- selected rows" should always have. Any other 'DomainError' (AUDIT-23
-- — e.g. a category archived, or an account archived, concurrently
-- with this very commit) now rolls back the *entire* batch instead of
-- silently discarding just that one row's write via @isRight@:
-- "Api.Import" surfaces the failure as a @400@, with nothing imported,
-- rather than a cheerful "N row(s) imported" that quietly undercounts.
-- Returns @(importedCount, skippedCount)@ on success.
commitImportBatch :: DbConn -> AccountId -> [CommitRowInput] -> IO (Either DomainError (Int, Int))
commitImportBatch dbConn targetAccountId rows =
  withSpanIO "import:commit-batch" $
    withWriteTxE (unwrapDbConn dbConn) $ \tx -> do
      targetAcc <- Transaction.requireActiveAccountTx tx targetAccountId
      categories <- liftIO (listCategories (wrapDbConn (writeTxConn tx)))
      let activeCategoryIds = fromListIdSet [c.id | c <- categories, not (isArchivedCategory c)]
      existingHashes <- liftIO (fetchExistingHashes (writeTxConn tx) targetAccountId)
      (imported, _) <- foldM (commitOneRow tx targetAcc activeCategoryIds) (0, existingHashes) rows
      pure (imported, length rows - imported)

fetchExistingHashes :: Connection -> AccountId -> IO (Set.Set ImportHash)
fetchExistingHashes conn aid = do
  rows <-
    query conn "SELECT import_hash FROM transactions WHERE account_id = ? AND import_hash IS NOT NULL" (Only aid)
      :: IO [Only ImportHash]
  pure (Set.fromList [h | Only h <- rows])

-- | Folded (via 'foldM') over 'commitImportBatch''s @rows@, threading
-- the running imported count and 'ImportHash' set through — the
-- 'Domain.Error.ArchivedCategory' check for 'CommitCategory' is now a
-- pure 'memberIdSet' probe against the once-fetched active set
-- (MOD-2), rather than 'commitImportBatch''s old per-row,
-- freshly-re-fetched 'Db.Category.listCategories' read. Takes the
-- whole already-validated @targetAcc@ (not just its id, MOD2-01): a
-- 'CommitCategory' row also needs 'isOnBudget' on it, enforcing
-- Invariant 1 (DECISIONS.md §3/§7) the same way
-- 'Db.Transaction.insertSpending' does on the non-import path — an
-- import batch targeting a 'Domain.Types.Tracking' account must not be
-- able to create categorized activity Invariant 1 forbids there.
-- | Track G Step G-2: the exact action a "Save rule for payee" checkbox
-- commits to memory for next time — 'CommitTransfer''s own
-- @existingLegId@ (only ever meaningful for *this* row's write, see
-- 'CommitAction''s own Haddock) carries no information a saved rule
-- needs, so it's dropped here.
commitActionToRuleAction :: CommitAction -> PayeeRuleAction
commitActionToRuleAction CommitInflow = ActionInflow
commitActionToRuleAction (CommitCategory cid) = ActionCategory cid
commitActionToRuleAction (CommitTransfer aid _) = ActionTransfer aid

-- | `TG2-01`: 'PayeeRule.upsertPayeeRuleForPayeeTx' only ever runs
-- *after* this row's own write below has already succeeded — never
-- before, and never at all for a duplicate row (the @Set.member@ guard
-- short-circuits before the @case@ is even reached). Previously this
-- ran unconditionally up front: a @criSaveRule@ row naming a
-- nonexistent category\/account hit SQLite's own @FOREIGN KEY@
-- constraint directly (an unhandled 'Database.SQLite.Simple.SQLError',
-- surfacing as a raw @500@, before 'ArchivedCategory' ever got a
-- chance to fire), and a duplicate row naming an already-archived
-- category could still sneak an active rule into @payee_rules@ even
-- though the row itself was never written at all. Both are now
-- impossible: every @throwError@ below aborts the whole
-- 'ExceptT' (and, via 'withWriteTxE', the entire transaction) before
-- ever reaching the final @when@, and the duplicate guard never enters
-- this @do@ block in the first place.
commitOneRow
  :: WriteTx
  -> Account
  -> IdSet CategoryId
  -> (Int, Set.Set ImportHash)
  -> CommitRowInput
  -> ExceptT DomainError IO (Int, Set.Set ImportHash)
commitOneRow tx targetAcc activeCategoryIds (imported, hashes) row
  | Set.member (criHash row) hashes = pure (imported, hashes)
  | otherwise = do
      result <- case criAction row of
        CommitInflow -> do
          _ <-
            liftIO
              ( Transaction.insertInflowRowsTx
                  tx targetAcc.id (criDay row) (criPayee row) Cleared (criAmount row) (Just (criHash row))
              )
          pure (imported + 1, Set.insert (criHash row) hashes)
        CommitCategory cid -> do
          unless (isOnBudget targetAcc) (throwError CategorizedTransactionRequiresOnBudgetAccount)
          unless (memberIdSet cid activeCategoryIds) (throwError ArchivedCategory)
          _ <-
            liftIO
              ( Transaction.insertSpendingRowsTx
                  tx targetAcc.id (criDay row) (criPayee row) Cleared (TransactionLine cid (criAmount row) :| [])
                  (Just (criHash row))
              )
          pure (imported + 1, Set.insert (criHash row) hashes)
        CommitTransfer _otherAccountId (Just existingLegId) -> do
          changed <-
            liftIO (Transaction.attachImportHash (wrapDbConn (writeTxConn tx)) targetAcc.id existingLegId (criHash row))
          pure
            ( if changed then imported + 1 else imported
            , if changed then Set.insert (criHash row) hashes else hashes
            )
        CommitTransfer otherAccountId Nothing ->
          -- Direction, and which leg gets the hash, both follow the
          -- *sign* of this row's own amount on targetAccountId: negative
          -- means targetAccountId is the "from" (losing) side, positive
          -- means it's the "to" (receiving) side (AUDIT-09) — never the
          -- other way around, and never independently chosen. Still
          -- goes through the fully-validated 'Transaction.insertTransferWithHashesInTx'
          -- (unlike 'CommitInflow'\/'CommitCategory' above): @otherAccountId@
          -- varies per row and was never covered by the one,
          -- whole-batch @targetAccountId@ check.
          let (fromAccountId, toAccountId, transferAmount, legHashes)
                | criAmount row < zeroCents =
                    (targetAcc.id, otherAccountId, negateCents (criAmount row), (Just (criHash row), Nothing))
                | otherwise = (otherAccountId, targetAcc.id, criAmount row, (Nothing, Just (criHash row)))
          in do
               _ <-
                 ExceptT
                   ( Transaction.insertTransferWithHashesInTx
                       (wrapDbConn (writeTxConn tx)) (fromAccountId, toAccountId) (criDay row) Cleared transferAmount legHashes
                   )
               pure (imported + 1, Set.insert (criHash row) hashes)
      when (criSaveRule row) (liftIO (PayeeRule.upsertPayeeRuleForPayeeTx (writeTxConn tx) (criPayee row) (commitActionToRuleAction (criAction row))))
      pure result

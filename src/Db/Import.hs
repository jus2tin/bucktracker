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
  , commitImportBatchWithStatus
  , loadImportContext
  , loadImportContextTx
  , loadImportPageSnapshot
  , loadPreviewPageSnapshot
  , loadCommitPageSnapshot
  , preparePreview
  ) where

import Control.Monad (foldM, unless, when)
import Control.Monad.Except (ExceptT (ExceptT), throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Set as Set
import Database.SQLite.Simple (Only (Only))
import qualified Db.Account as Account
import Db.Category (listCategoriesTx)
import Db.Handle (DbConn)
import qualified Db.PayeeRule as PayeeRule
import qualified Db.Settings as Settings
import Db.Sql (queryRead)
import qualified Db.Transaction as Transaction
import qualified Db.Transaction.Write as Write
import Db.Tx (ReadTx, WriteTx, withReadTx, withWriteTxE, writeAsRead)
import Domain.Account (Account, AccountStripItem, buildAccountsStrip, isOnBudget)
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (ArchivedCategory, CategorizedTransactionRequiresOnBudgetAccount))
import Domain.Id (IdSet, fromListIdSet, memberIdSet)
import Domain.Import (CommitAction (..), CommitRowInput (..), DuplicateStatus (..), ImportedRow (..), classifyImportedRows)
import Domain.Import.Rules (PayeeRule, PayeeRuleAction (ActionCategory, ActionInflow, ActionTransfer))
import Domain.Settings (UserSettings)
import Domain.Transaction (Transaction, TransactionLine (TransactionLine))
import Infra.Trace (withSpanIO)
import Domain.Types
  ( AccountId
  , CategoryId
  , ImportHash
  , TransactionStatus (Cleared)
  , negateCents
  , zeroCents
  )

-- | Classifies every parsed row against the target account's existing
-- transactions:
--
-- * 'ExactDuplicate' — some existing row on this account already
--   carries exactly this 'Domain.Types.ImportHash' (the @UNIQUE (account_id,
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
-- 'Db.Error.CorruptDatabaseRow'.
classifyDuplicates :: DbConn -> AccountId -> [ImportedRow] -> IO [(ImportedRow, DuplicateStatus)]
classifyDuplicates dbConn aid rows = withReadTx dbConn (\tx -> classifyDuplicatesTx tx aid rows)

classifyDuplicatesTx :: ReadTx -> AccountId -> [ImportedRow] -> IO [(ImportedRow, DuplicateStatus)]
classifyDuplicatesTx tx aid rows = do
  existing <- Transaction.listTransactionsForAccountTx tx aid
  pure (classifyImportedRows existing rows)

-- | @GET \/import@'s own read: just the account list, for the "target
-- account" picker (DECOUPLE-01).
loadImportContext :: DbConn -> IO [Account]
loadImportContext = Account.listAccounts

-- | Like 'loadImportContext', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47) — for a handler ("Api.Import") that must fold this
-- together with its own further reads into one consistent snapshot
-- instead of each opening its own.
loadImportContextTx :: ReadTx -> IO [Account]
loadImportContextTx = Account.listAccountsTx

-- | @POST \/import\/preview@'s own combined snapshot (AUDIT-47): the
-- account choices, strip data and active locale, read inside one
-- 'Db.Tx.ReadTx' instead of three separate, unsynchronized ones —
-- "Api.*" itself must never import "Db.Tx" directly (Storage
-- Decoupling Level 1), so this lives here rather than in "Api.Import".
loadPreviewPageSnapshot :: DbConn -> IO ([Account], [AccountStripItem], UserSettings)
loadPreviewPageSnapshot conn = withReadTx conn loadPreviewPageSnapshotTx

-- | Like 'loadPreviewPageSnapshot', scoped to an open 'Db.Tx.ReadTx'.
-- Fetches @accounts@ once and folds 'Domain.Account.buildAccountsStrip'
-- in directly (AUDIT-47 polish), rather than via
-- 'Transaction.loadAccountsStripSnapshotTx' — which would otherwise
-- re-query @accounts@ a second time on this same snapshot.
loadPreviewPageSnapshotTx :: ReadTx -> IO ([Account], [AccountStripItem], UserSettings)
loadPreviewPageSnapshotTx tx = do
  accounts <- loadImportContextTx tx
  txs <- Transaction.listAllTransactionsTx tx
  settings <- Settings.getUserSettingsTx tx
  pure (accounts, buildAccountsStrip accounts txs, settings)

-- | @POST \/import\/commit@'s own combined snapshot (AUDIT-47): adds
-- the category list 'loadPreviewPageSnapshot' doesn't need.
loadCommitPageSnapshot :: DbConn -> IO ([Account], [Category], [AccountStripItem], UserSettings)
loadCommitPageSnapshot conn = withReadTx conn loadCommitPageSnapshotTx

-- | Like 'loadCommitPageSnapshot', scoped to an open 'Db.Tx.ReadTx'.
-- Avoids re-querying @accounts@ a second time, for the same reason as
-- 'loadPreviewPageSnapshotTx' (AUDIT-47 polish).
loadCommitPageSnapshotTx :: ReadTx -> IO ([Account], [Category], [AccountStripItem], UserSettings)
loadCommitPageSnapshotTx tx = do
  accounts <- loadImportContextTx tx
  categories <- listCategoriesTx tx
  txs <- Transaction.listAllTransactionsTx tx
  settings <- Settings.getUserSettingsTx tx
  pure (accounts, categories, buildAccountsStrip accounts txs, settings)

-- | @GET \/import@'s own full page read, and every
-- @\/import\/rules\/:id\/*@ mutation's own re-render afterward (TG2-02):
-- the account list (with every transaction, for the accounts strip),
-- every category (including archived ones -- the rules management
-- section still needs to show an archived rule's own target by name,
-- not just an active one's), every payee rule, and the user's
-- settings (AUDIT-39 -- 'Api.Import' used to fetch that one separately
-- via its own unlocked 'Db.Settings.getUserSettings' call), all on one
-- consistent 'Db.Tx.withReadTx' snapshot -- instead of several separate,
-- uncoordinated pool checkouts that could each see a different,
-- inconsistent point in time.
loadImportPageSnapshot :: DbConn -> IO (UserSettings, [Account], [Transaction], [Category], [PayeeRule])
loadImportPageSnapshot dbConn = withReadTx dbConn $ \tx -> do
  settings <- Settings.getUserSettingsTx tx
  accounts <- Account.listAccountsTx tx
  txs <- Transaction.listAllTransactionsTx tx
  categories <- listCategoriesTx tx
  rules <- PayeeRule.listPayeeRulesTx tx
  pure (settings, accounts, txs, categories, rules)

-- | @POST \/import\/preview@'s own read, once the uploaded statement has
-- already been parsed (DECOUPLE-01): classifies every row against the
-- target account's existing transactions, fetches the active category
-- list the preview table's per-row picker offers, and (Track G Step
-- G-2) the full payee-rule list the preview's default pre-selection is
-- computed from — all three on one 'Db.Tx.withReadTx' (Carbon's Level 1
-- audit), so none of them can see a write (e.g. a category archived, a
-- rule saved by a concurrent commit) land in between them.
preparePreview :: DbConn -> AccountId -> [ImportedRow] -> IO ([Category], [PayeeRule], [(ImportedRow, DuplicateStatus)])
preparePreview dbConn aid rows = withReadTx dbConn $ \tx -> do
  classified <- classifyDuplicatesTx tx aid rows
  categories <- filter (not . isArchivedCategory) <$> listCategoriesTx tx
  rules <- PayeeRule.listPayeeRulesTx tx
  pure (categories, rules, classified)

-- * Committing a batch (AUDIT-10)
--
-- 'CommitAction'\/'CommitRowInput' themselves now live in
-- "Domain.Import" (AUDIT-38: pure data, no reason to be defined next to
-- the 'IO' that writes them) — re-exported from here unchanged, so
-- "Api.Import"'s own import of them doesn't have to move.

-- | The whole @POST \/import\/commit@ batch, in one 'Db.Tx.withWriteTxE'
-- (AUDIT-10) — not one transaction per row, so a mid-batch failure
-- can't leave a half-imported statement, and two concurrent/duplicate
-- submissions of the same file can't race each other row by row.
-- @targetAccountId@ is validated active exactly once for the whole
-- batch (MOD-2 — previously implicit, re-derived nowhere; every raw
-- row insert below trusts this one check instead of each
-- re-validating it), and the active category set plus every already-
-- imported 'Domain.Types.ImportHash' on this account are both fetched once up
-- front rather than once per row (@commitOneRow@ folds its own newly-
-- inserted hashes into that same set as it goes, so a duplicate row
-- /within/ this very batch is still caught without a fresh @SELECT@).
-- Idempotent: a row whose @(account_id, import_hash)@ already exists
-- is silently skipped (counted, not retried or errored) rather than
-- throwing @SQLITE_CONSTRAINT_UNIQUE@ against the partial unique index
-- — the same outcome a second, accidental double-click on "Import
-- selected rows" should always have. Any other 'Domain.Error.DomainError' (AUDIT-23
-- — e.g. a category archived, or an account archived, concurrently
-- with this very commit) now rolls back the *entire* batch instead of
-- silently discarding just that one row's write via @isRight@:
-- "Api.Import" surfaces the failure as a @400@, with nothing imported,
-- rather than a cheerful "N row(s) imported" that quietly undercounts.
-- Returns @(importedCount, skippedCount)@ on success.
-- | The manual importer's own commit: every row lands as 'Domain.Types.Cleared'
-- (the user has a bank statement in hand confirming it already
-- happened) — see 'commitImportBatchWithStatus' for the Track 9
-- @POST \/api\/v1\/import\/sync@ auto-sync endpoint's own 'Domain.Types.Uncleared'
-- variant.
commitImportBatch :: DbConn -> AccountId -> [CommitRowInput] -> IO (Either DomainError (Int, Int))
commitImportBatch dbConn targetAccountId rows =
  fmap ((\n -> (n, length rows - n)) . length) <$> commitImportBatchWithStatus dbConn Cleared targetAccountId rows

-- | Like 'Db.Import.commitImportBatch', parameterized over the status every
-- committed row gets (AUDIT T9-API2): a human-reviewed manual import
-- commits as 'Domain.Types.Cleared', while Track 9's unattended
-- @POST \/api\/v1\/import\/sync@ commits as 'Domain.Types.Uncleared' —
-- an API-sync row has had no human confirmation at all yet, so it must
-- still surface in the register's own "N uncleared" triage pill for
-- review, exactly like a manual quick-entry.
--
-- Returns the rows actually booked, in order, rather than a count
-- (AUDIT-44): only this transaction knows which ones were duplicates, and
-- a webhook for one of those would report old money as new.
commitImportBatchWithStatus :: DbConn -> TransactionStatus -> AccountId -> [CommitRowInput] -> IO (Either DomainError [CommitRowInput])
commitImportBatchWithStatus dbConn status targetAccountId rows =
  withSpanIO "import:commit-batch" $
    withWriteTxE dbConn $ \tx -> do
      targetAcc <- Transaction.requireActiveAccountTx tx targetAccountId
      categories <- liftIO (listCategoriesTx (writeAsRead tx))
      let activeCategoryIds = fromListIdSet [c.id | c <- categories, not (isArchivedCategory c)]
      existingHashes <- liftIO (fetchExistingHashesTx (writeAsRead tx) targetAccountId)
      (booked, _) <- foldM (commitOneRow status tx targetAcc activeCategoryIds) ([], existingHashes) rows
      pure (reverse booked)

-- | Every already-imported 'Domain.Types.ImportHash' on @aid@, scoped to an open
-- 'Db.Tx.ReadTx' (AUDIT-47-F1) — for 'commitImportBatchWithStatus'’s
-- own already-open batch 'Db.Tx.WriteTx' (via 'Db.Tx.writeAsRead').
fetchExistingHashesTx :: ReadTx -> AccountId -> IO (Set.Set ImportHash)
fetchExistingHashesTx tx aid = do
  rows <-
    queryRead tx "SELECT import_hash FROM transactions WHERE account_id = ? AND import_hash IS NOT NULL" (Only aid)
      :: IO [Only ImportHash]
  pure (Set.fromList [h | Only h <- rows])

-- | Folded (via 'foldM') over 'Db.Import.commitImportBatch'’s @rows@, threading
-- the rows booked so far (newest first) and the 'Domain.Types.ImportHash' set through — the
-- 'Domain.Error.ArchivedCategory' check for 'CommitCategory' is now a
-- pure 'memberIdSet' probe against the once-fetched active set
-- (MOD-2), rather than 'Db.Import.commitImportBatch'’s old per-row,
-- freshly-re-fetched 'Db.Category.listCategories' read. Takes the
-- whole already-validated @targetAcc@ (not just its id, MOD2-01): a
-- 'CommitCategory' row also needs 'isOnBudget' on it, enforcing
-- Invariant 1 (DECISIONS.md §3/§7) the same way
-- 'Db.Transaction.insertSpending' does on the non-import path — an
-- import batch targeting a 'Domain.Types.Tracking' account must not be
-- able to create categorized activity Invariant 1 forbids there.
-- | Track G Step G-2: the exact action a "Save rule for payee" checkbox
-- commits to memory for next time — 'CommitTransfer'’s own
-- @existingLegId@ (only ever meaningful for *this* row's write, see
-- 'CommitAction'’s own Haddock) carries no information a saved rule
-- needs, so it's dropped here.
commitActionToRuleAction :: CommitAction -> PayeeRuleAction
commitActionToRuleAction CommitInflow = ActionInflow
commitActionToRuleAction (CommitCategory cid) = ActionCategory cid
commitActionToRuleAction (CommitTransfer aid _) = ActionTransfer aid

-- | `TG2-01`: 'PayeeRule.upsertPayeeRuleForPayeeTx' only ever runs
-- /after/ this row's own write below has already succeeded — never
-- before, and never at all for a duplicate row (the @Set.member@ guard
-- short-circuits before the @case@ is even reached). Previously this
-- ran unconditionally up front: a @criSaveRule@ row naming a
-- nonexistent category\/account hit SQLite's own @FOREIGN KEY@
-- constraint directly (an unhandled 'Database.SQLite.Simple.SQLError',
-- surfacing as a raw @500@, before 'Domain.Error.ArchivedCategory' ever got a
-- chance to fire), and a duplicate row naming an already-archived
-- category could still sneak an active rule into @payee_rules@ even
-- though the row itself was never written at all. Both are now
-- impossible: every @throwError@ below aborts the whole
-- @ExceptT@ (and, via 'Db.Tx.withWriteTxE', the entire transaction) before
-- ever reaching the final @when@, and the duplicate guard never enters
-- this @do@ block in the first place.
commitOneRow
  :: TransactionStatus
  -> WriteTx
  -> Account
  -> IdSet CategoryId
  -> ([CommitRowInput], Set.Set ImportHash)
  -> CommitRowInput
  -> ExceptT DomainError IO ([CommitRowInput], Set.Set ImportHash)
commitOneRow status tx targetAcc activeCategoryIds (booked, hashes) row
  | Set.member row.criHash hashes = pure (booked, hashes)
  | otherwise = do
      result <- case row.criAction of
        CommitInflow -> do
          _ <-
            liftIO
              ( Transaction.insertInflowRowsTx
                  tx targetAcc.id row.criDay row.criPayee status row.criAmount (Just row.criHash)
              )
          pure (row : booked, Set.insert row.criHash hashes)
        CommitCategory cid -> do
          unless (isOnBudget targetAcc) (throwError CategorizedTransactionRequiresOnBudgetAccount)
          unless (memberIdSet cid activeCategoryIds) (throwError ArchivedCategory)
          _ <-
            liftIO
              ( Transaction.insertSpendingRowsTx
                  tx targetAcc.id row.criDay row.criPayee status (TransactionLine cid row.criAmount :| [])
                  (Just row.criHash)
              )
          pure (row : booked, Set.insert row.criHash hashes)
        CommitTransfer _otherAccountId (Just existingLegId) -> do
          changed <-
            liftIO (Transaction.attachImportHashTx tx targetAcc.id existingLegId row.criHash)
          pure
            ( if changed then row : booked else booked
            , if changed then Set.insert row.criHash hashes else hashes
            )
        CommitTransfer otherAccountId Nothing ->
          -- Direction, and which leg gets the hash, both follow the
          -- /sign/ of this row's own amount on targetAccountId: negative
          -- means targetAccountId is the "from" (losing) side, positive
          -- means it's the "to" (receiving) side (AUDIT-09) — never the
          -- other way around, and never independently chosen. Still
          -- goes through the fully-validated 'Write.insertTransferWithHashesTx'
          -- (unlike 'CommitInflow'\/'CommitCategory' above): @otherAccountId@
          -- varies per row and was never covered by the one,
          -- whole-batch @targetAccountId@ check. AUDIT-47: imported
          -- straight from "Db.Transaction.Write" — this raw,
          -- guard-bypassing primitive is no longer re-exported from the
          -- "Db.Transaction" facade.
          let (fromAccountId, toAccountId, transferAmount, legHashes)
                | row.criAmount < zeroCents =
                    (targetAcc.id, otherAccountId, negateCents row.criAmount, (Just row.criHash, Nothing))
                | otherwise = (otherAccountId, targetAcc.id, row.criAmount, (Nothing, Just row.criHash))
          in do
               _ <-
                 ExceptT
                   ( Write.insertTransferWithHashesTx
                       tx (fromAccountId, toAccountId) row.criDay status transferAmount legHashes
                   )
               pure (row : booked, Set.insert row.criHash hashes)
      when row.criSaveRule (liftIO (PayeeRule.upsertPayeeRuleForPayeeTx tx row.criPayee (commitActionToRuleAction row.criAction)))
      pure result

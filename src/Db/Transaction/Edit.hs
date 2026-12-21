-- | Clearing, reconciling, deleting and editing an existing transaction
-- (AUDIT-22, split out of the former 810-LOC @Db.Transaction@).
--
-- 'deleteTransaction' and the @update*@ family both go through
-- 'withReplaceable': an "edit" is implemented as delete-then-reinsert
-- within one SQL transaction, reusing the same raw row-insert helpers
-- from "Db.Transaction.Write" a fresh create goes through — never a
-- bespoke @UPDATE@ that would have to re-derive every invariant a
-- create already enforces. The edited transaction gets a *new*
-- 'Domain.Types.TransactionId'; nothing in Bucktracker outside of one
-- page render depends on an id staying stable across an edit. Each
-- @update*@ still repeats whatever validation its matching @insert*@
-- does (on-budget-only, distinct accounts, matching budget status,
-- target account active) *before* calling 'withReplaceable' — the raw
-- helpers themselves do no validation, so skipping that step would let
-- an edit create a row a create never could.
module Db.Transaction.Edit
  ( withReplaceable
  , reconcileAccount
  , reconcileAccountIfMatches
  , setTransactionCleared
  , deleteTransaction
  , updateInflow
  , updateSpending
  , updateTransfer
  ) where

import Control.Monad (unless, void)
import Control.Monad.Except (ExceptT, liftEither, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Text (Text)
import Data.Time (Day, getCurrentTime)
import Database.SQLite.Simple (Only (Only))
import Db.Handle (DbConn)
import Db.Sql (sqlExecute, sqlQuery)
import Db.Transaction.Query (getTransaction, listTransactionsForAccount, transferSiblingsOf)
import Db.Transaction.Write
  ( insertInflowRows
  , insertSpendingRows
  , insertTransferRows
  , requireActiveAccountUnless
  , requireActiveCategoryUnless
  )
import Db.Tx (withWriteTx, withWriteTxE)
import Domain.Account (isOnBudget, sameBudgetStatus)
import Domain.Budget (clearedBalance)
import Domain.Error (DomainError (..))
import Domain.Transaction
  ( Categorization (Categorized, Inflow)
  , Transaction
  , TransactionLine (..)
  , pattern TransferLeg
  )
import Domain.Types
  ( AccountId
  , Cents
  , ImportHash
  , TransactionId
  , TransactionStatus (Cleared, Reconciled, Uncleared)
  , zeroCents
  )

-- | Flips a transaction between 'Domain.Types.Uncleared' and
-- 'Domain.Types.Cleared' from the register (the same toggle
-- 'Domain.Types.toggleCleared' computes in Haskell, now expressed
-- directly as one @UPDATE ... CASE@, MOD-2 — a single statement
-- instead of a read-then-conditional-write, so there's no longer a
-- separate select whose result could go stale before the matching
-- update). A no-op on an unknown id or an already-'Domain.Types.Reconciled'
-- transaction (the @ELSE status@ branch) — reconciling is the
-- deliberate, account-wide action in 'reconcileAccount', not something
-- a single click on one row should be able to undo.
setTransactionCleared :: DbConn -> TransactionId -> IO ()
setTransactionCleared conn txId' =
  sqlExecute
    conn
    "UPDATE transactions SET status = CASE status \
      \WHEN 'uncleared' THEN 'cleared' \
      \WHEN 'cleared' THEN 'uncleared' \
      \ELSE status END \
      \WHERE id = ?"
    (Only txId')

-- | The "commit" step of reconciling an account: every 'Domain.Types.Cleared'
-- transaction on it becomes 'Domain.Types.Reconciled'. Only ever called once the
-- caller has already confirmed 'Domain.Budget.clearedBalance' matches
-- the bank statement ('Api.Accounts') — this function itself doesn't
-- check that; it's just the write.
reconcileAccount :: DbConn -> AccountId -> IO ()
reconcileAccount conn aid =
  sqlExecute
    conn
    "UPDATE transactions SET status = ? WHERE account_id = ? AND status = ?"
    (Reconciled, aid, Cleared)

-- | Reconciliation's "commit" step, made atomic (AUDIT-05, extended
-- AUDIT-39 with its own existence check, AUDIT-45 with its own
-- archived-account check and a flat 'Either'): computes
-- 'Domain.Budget.clearedBalance' and compares it against
-- @statementBalance@, and only on a match runs the write — both inside
-- one SQL transaction, on one connection, so no concurrently-cleared
-- row can slip in between the read and the write the way it could when
-- the read ('Domain.Budget.clearedBalance' over a separately-fetched
-- transaction list) and the write ('reconcileAccount') were two
-- separate pool checkouts, as in the original
-- 'Api.Accounts.reconcileAccountHandler'. 'Left (UnknownAccountId aid)'
-- when @aid@ doesn't exist at all (AUDIT-39 — 'Api.Accounts' used to
-- check this itself, via its own unlocked 'Db.Account.listAccounts'
-- read, before ever calling this), 'Left ArchivedAccount' when it
-- exists but is archived (AUDIT-45: previously unchecked here, so an
-- archived account could still be reconciled), 'Left
-- (Domain.Error.ReconcileBalanceMismatch cleared statement)' carries
-- both the actual cleared balance and the caller's own statement
-- balance back, for the "doesn't match ..., not ..." message
-- (AUDIT-45: replaces the former nested @Either DomainError (Either
-- Cents ())@ shape with this one flat 'Either'); 'Right ()' means the write
-- happened — which, from Track UX Step UX-1 onward, also stamps
-- 'Domain.Account.Account'’s @lastReconciledAt@
-- (@accounts.last_reconciled_at@) in the same transaction, so the two
-- never drift apart. Left untouched on a mismatch.
reconcileAccountIfMatches :: DbConn -> AccountId -> Cents -> IO (Either DomainError ())
reconcileAccountIfMatches conn aid statementBalance = withWriteTx conn $ \_tx -> do
  rows <- sqlQuery conn "SELECT archived_at IS NULL FROM accounts WHERE id = ?" (Only aid)
  case rows :: [Only Bool] of
    [] -> pure (Left (UnknownAccountId aid))
    [Only False] -> pure (Left ArchivedAccount)
    _ -> do
      txs <- listTransactionsForAccount conn aid
      let cleared = clearedBalance aid txs
      if cleared == statementBalance
        then do
          reconcileAccount conn aid
          now <- getCurrentTime
          sqlExecute conn "UPDATE accounts SET last_reconciled_at = ? WHERE id = ?" (now, aid)
          pure (Right ())
        else pure (Left (ReconcileBalanceMismatch cleared statementBalance))

-- | Deletes a transaction's row(s): both legs sharing a @transfer_id@
-- plus the shared @transfers@ row for a transfer, otherwise just the
-- one row (its @transaction_lines@, if any, cascade via the foreign
-- key). Blocks on an already-'Domain.Types.Reconciled' transaction, or one whose
-- transfer sibling leg is already 'Domain.Types.Reconciled' (AUDIT-02) — either way
-- 'Domain.Error.CannotModifyReconciledTransaction': reconciling a transfer is meant
-- to lock *both* legs, since deleting one leg always deletes the other
-- too. A no-op on an unknown id, consistent with 'setTransactionCleared'.
deleteTransaction :: DbConn -> TransactionId -> IO (Either DomainError ())
deleteTransaction conn txId' = do
  -- 'withReplaceable' already calls @deleteRowsFor@ itself before
  -- invoking this callback — nothing left for 'deleteTransaction' to
  -- do here but accept the deletion that already happened.
  result <- withReplaceable conn txId' (pureCheck noKindCheck) (\_ _ _ -> pure ())
  pure (void result)

-- | A no-op @precheck@ for 'withReplaceable': 'deleteTransaction' is the
-- one caller that doesn't care what kind of transaction it's deleting.
noKindCheck :: Transaction -> [Transaction] -> Either DomainError ()
noKindCheck _ _ = Right ()

-- | Lifts a pure @precheck@ (one that needs no further database read)
-- into the @ExceptT@-based shape 'withReplaceable' takes.
pureCheck
  :: (Transaction -> [Transaction] -> Either DomainError ())
  -> Transaction
  -> [Transaction]
  -> ExceptT DomainError IO ()
pureCheck f tx siblings = liftEither (f tx siblings)

-- | Deletes whatever row(s) back a transaction, without the
-- 'Domain.Types.Reconciled' guard or any surrounding transaction — a raw helper
-- shared by 'deleteTransaction' and every @update*@ (via
-- 'withReplaceable'). A transfer leg deletes via its shared
-- @transfers@ row alone (Track 8): @transactions.transfer_id@ now
-- carries @ON DELETE CASCADE@ in the squashed schema, so removing that
-- one row already takes both legs with it — no separate
-- @DELETE FROM transactions WHERE transfer_id = ?@ needed first.
deleteRowsFor :: DbConn -> Transaction -> IO ()
deleteRowsFor conn tx = case tx.categorization of
  TransferLeg transferId _ _ -> sqlExecute conn "DELETE FROM transfers WHERE id = ?" (Only transferId)
  _ -> sqlExecute conn "DELETE FROM transactions WHERE id = ?" (Only tx.id)

-- | Blocks on an already-'Domain.Types.Reconciled' transaction, or one whose
-- transfer sibling leg is already 'Domain.Types.Reconciled' (AUDIT-02): without the
-- second half of this check, deleting or editing the *not-yet-cleared*
-- leg of a part-reconciled transfer would silently delete its
-- 'Domain.Types.Reconciled' counterpart leg too (@deleteRowsFor@ always removes both
-- legs together), corrupting the other account's already-confirmed
-- balance.
lockCheck :: Transaction -> [Transaction] -> Either DomainError ()
lockCheck tx siblings
  | tx.status == Reconciled || any ((== Reconciled) . (.status)) siblings = Left CannotModifyReconciledTransaction
  | otherwise = Right ()

-- | The shared guard+atomicity behind every "edit" (see the module-top
-- note above) and 'deleteTransaction': inside one SQL transaction —
-- look up the transaction (closing the read-before-transaction TOCTOU
-- in AUDIT-05, where two concurrent double-click requests could
-- otherwise both see "not yet deleted" and each insert their own
-- replacement, duplicating the edit), block with @lockCheck@
-- (AUDIT-02), run @precheck@ (e.g.
-- "is this actually the kind of transaction this edit expects"
-- (AUDIT-03.2), or 'Db.Transaction.updateSpending'\/'Db.Transaction.updateTransfer'’s own account
-- existence/active/type checks, Track B §1.2) *before* touching any
-- row, and only once both pass delete the old row(s) and run
-- @replaceWith@. Built entirely on @ExceptT@ over 'Db.Tx.withWriteTxE'
-- (AUDIT-22, AUDIT-47-F1): a 'Left' from @lockCheck@, @precheck@ *or*
-- @replaceWith@ now always rolls back the whole transaction via
-- 'Db.Tx.withWriteTxE' itself — previously, running this under plain
-- 'Db.Tx.withImmediateTransaction' meant a 'Left' returned (not thrown)
-- from @replaceWith@ would still @COMMIT@, keeping @deleteRowsFor@’s
-- delete while silently discarding its replacement. The 'Db.Tx.WriteTx'
-- 'Db.Tx.withWriteTxE' hands this is unused here: every helper this body
-- calls (@conn@, passed through unchanged) already operates on a bare
-- 'DbConn' with no 'Db.Tx' dependency of its own. 'Nothing' means the
-- id doesn't exist: a no-op, not an error.
withReplaceable
  :: DbConn
  -> TransactionId
  -> (Transaction -> [Transaction] -> ExceptT DomainError IO ())
  -> (Transaction -> [Transaction] -> DbConn -> ExceptT DomainError IO a)
  -> IO (Either DomainError (Maybe a))
withReplaceable conn txId' precheck replaceWith = withWriteTxE conn $ \_tx -> do
  maybeTarget <- loadModifiableTarget conn txId'
  case maybeTarget of
    Nothing -> pure Nothing
    Just (tx, siblings) -> do
      precheck tx siblings
      liftIO (deleteRowsFor conn tx)
      Just <$> replaceWith tx siblings conn

-- | Looks up @txId'@ and its transfer siblings, and checks
-- ('lockCheck') it isn't already locked by reconciliation (MOD-2:
-- flattened out of 'withReplaceable' itself, so the lookup+lock-check
-- prefix every caller needs isn't nested three deep inside it).
-- 'Nothing' means the id doesn't exist — a no-op, not an error.
loadModifiableTarget :: DbConn -> TransactionId -> ExceptT DomainError IO (Maybe (Transaction, [Transaction]))
loadModifiableTarget conn txId' = do
  maybeTx <- liftIO (getTransaction conn txId')
  case maybeTx of
    Nothing -> pure Nothing
    Just tx -> do
      siblings <- liftIO (transferSiblingsOf conn tx)
      liftEither (lockCheck tx siblings)
      pure (Just (tx, siblings))

-- | AUDIT-03.1: an edit that keeps the transaction on the *same*
-- account preserves its import hash (so Track C's bank-statement
-- import still recognizes this row and doesn't re-import a duplicate);
-- moving it to a different account drops the hash, since it's then no
-- longer standing in for that one imported row.
preservedImportHash :: AccountId -> Transaction -> Maybe ImportHash
preservedImportHash newAccId tx
  | newAccId == tx.accountId = tx.importHash
  | otherwise = Nothing

-- | AUDIT-03.2 @precheck@s: reject an edit whose target id doesn't
-- actually hold the kind of transaction that edit form expects (e.g.
-- posting to @edit-inflow@ for an id that's really a split or a
-- transfer leg) — without this, 'withReplaceable' would delete whatever
-- that row actually was (both legs, for a transfer!) and silently
-- replace it with the wrong kind.
expectInflow, expectCategorized, expectTransferLeg :: Transaction -> [Transaction] -> Either DomainError ()
expectInflow tx _ = case tx.categorization of
  Inflow _ -> Right ()
  _        -> Left TransactionKindMismatch
expectCategorized tx _ = case tx.categorization of
  Categorized _ -> Right ()
  _             -> Left TransactionKindMismatch
expectTransferLeg tx _ = case tx.categorization of
  TransferLeg {} -> Right ()
  _              -> Left TransactionKindMismatch

-- | Edits an inflow's date/payee/account/amount in place (same shape,
-- new @TransactionId@ — see the module-top note above). Repeats
-- 'Db.Transaction.Write.insertInflow'’s own active-account validation
-- before touching anything (AUDIT-22), the same way 'Db.Transaction.updateSpending'
-- and 'Db.Transaction.updateTransfer' already do: that account lookup runs as part of
-- @precheck@, inside 'withReplaceable'’s single transaction.
-- 'requireActiveAccountUnless' lets this edit *keep* an existing
-- archived account (AUDIT-03.3), but never move onto a *different*,
-- newly chosen archived one. AUDIT-47: returns the replaced
-- transaction's prior state alongside its new one — 'withReplaceable'
-- already looked it up (as @tx@, below) inside this same transaction,
-- so 'App.LedgerService.editInflow' no longer needs its own separate,
-- unlocked pre-read to compute its 'Domain.EnvelopeEvents.LedgerChange'.
updateInflow
  :: DbConn -> TransactionId -> AccountId -> Day -> Text -> Cents -> IO (Either DomainError (Maybe (Transaction, Transaction)))
updateInflow conn txId' accId day payee amount =
  withReplaceable conn txId' precheck $ \tx _siblings conn' -> do
    newTx <- liftIO (insertInflowRows conn' accId day payee tx.status amount (preservedImportHash accId tx))
    pure (tx, newTx)
  where
    precheck tx siblings = do
      pureCheck expectInflow tx siblings
      _ <- requireActiveAccountUnless MovesOntoArchivedAccount (tx.accountId == accId) conn accId
      pure ()

-- | Edits a split transaction's date/payee/account/lines in place (same
-- shape, new 'Domain.Id.TransactionId'). Repeats
-- 'Db.Transaction.Write.insertSpending'’s own on-budget-only/active-
-- account validation before touching anything, since the raw row
-- helper it reuses underneath does not — and, like 'Db.Transaction.insertSpending'
-- (Track B §1.2), that account lookup runs as part of @precheck@, so it
-- happens inside 'withReplaceable'’s single transaction rather than
-- before it. 'requireActiveAccountUnless' lets this edit *keep* an
-- existing archived account (AUDIT-03.3), but never move onto a
-- /different/, newly chosen archived one (AUDIT-22). AUDIT-47: returns
-- @(old, new)@ — see 'Db.Transaction.updateInflow'’s own Haddock.
updateSpending
  :: DbConn
  -> TransactionId
  -> AccountId
  -> Day
  -> Text
  -> NonEmpty TransactionLine
  -> IO (Either DomainError (Maybe (Transaction, Transaction)))
updateSpending conn txId' accId day payee lines' =
  withReplaceable conn txId' precheck $ \tx _siblings conn' -> do
    newTx <- liftIO (insertSpendingRows conn' accId day payee tx.status lines' (preservedImportHash accId tx))
    pure (tx, newTx)
  where
    precheck tx siblings = do
      pureCheck expectCategorized tx siblings
      acc <- requireActiveAccountUnless MovesOntoArchivedAccount (tx.accountId == accId) conn accId
      unless (isOnBudget acc) (throwError CategorizedTransactionRequiresOnBudgetAccount)
      let oldCategoryIds = case tx.categorization of
            Categorized oldLines -> toList (fmap (.categoryId) oldLines)
            _ -> []
      mapM_
        (\l -> requireActiveCategoryUnless MovesOntoArchivedCategory (l.categoryId `elem` oldCategoryIds) conn l.categoryId)
        (toList lines')

-- | Edits a transfer's date/amount/both accounts in place — both legs
-- and the @transfers@ row are replaced together (there's no single
-- "the" leg being edited; editing either side's form edits the whole
-- pair). Repeats 'Db.Transaction.Write.insertTransfer's own distinct-
-- accounts/positive-amount/matching-budget-status/active-account
-- validation before touching anything — the two account lookups run as
-- part of @precheck@, inside 'withReplaceable'’s single transaction
-- (Track B §1.2), same reasoning as 'Db.Transaction.updateSpending'; the pure
-- distinct-accounts/positive-amount checks stay as fast-fail guards
-- before any database access at all. Preserves each side's own prior
-- 'TransactionStatus' individually (AUDIT-02) by matching the new
-- "from"/"to" accounts back to whichever old leg (if any) was already
-- on that account — a newly swapped-in account (the transfer's
-- accounts changed, not just its amount/date) starts that side fresh
-- at 'Domain.Types.Uncleared', same as a brand new transfer, and must be active
-- (AUDIT-22); an account the transfer already involved may stay
-- archived.
updateTransfer
  :: DbConn
  -> TransactionId
  -> (AccountId, AccountId)
  -> Day
  -> Cents
  -> IO (Either DomainError (Maybe (Transaction, Transaction)))
updateTransfer conn txId' (fromAccId, toAccId) day amount
  | fromAccId == toAccId = pure (Left TransferRequiresDistinctAccounts)
  | amount <= zeroCents = pure (Left TransferAmountMustBePositive)
  | otherwise = withReplaceable conn txId' precheck $ \tx siblings conn' ->
      let oldLegs = tx : siblings
          statusForAccount aid = maybe Uncleared (.status) (find ((== aid) . (.accountId)) oldLegs)
          -- AUDIT-03.1-style preservation (Track C §4.1): a leg whose
          -- account didn't change keeps whatever import hash it had;
          -- a leg newly swapped onto a different account starts
          -- unhashed, same as a brand new transfer's leg would.
          hashForAccount aid = find ((== aid) . (.accountId)) oldLegs >>= (.importHash)
      in liftIO
           $ insertTransferRows
               conn'
               (fromAccId, toAccId)
               day
               (statusForAccount fromAccId, statusForAccount toAccId)
               (hashForAccount fromAccId, hashForAccount toAccId)
               amount
  where
    precheck tx siblings = do
      pureCheck expectTransferLeg tx siblings
      let oldLegs = tx : siblings
          alreadyInvolved aid = any ((== aid) . (.accountId)) oldLegs
      fromAcc <- requireActiveAccountUnless MovesOntoArchivedTransferAccount (alreadyInvolved fromAccId) conn fromAccId
      toAcc <- requireActiveAccountUnless MovesOntoArchivedTransferAccount (alreadyInvolved toAccId) conn toAccId
      unless (sameBudgetStatus fromAcc toAcc) (throwError TransferRequiresMatchingBudgetStatus)

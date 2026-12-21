-- | Inserting new transaction rows (AUDIT-22, split out of the former
-- 810-LOC @Db.Transaction@): every @insert*@\/@requireAccount*@ helper,
-- shared by both a fresh create and "Db.Transaction.Edit"'s
-- delete-then-reinsert edits.
module Db.Transaction.Write
  ( insertInflow
  , insertInflowInTx
  , insertInflowRows
  , insertSpending
  , insertSpendingInTx
  , insertSpendingRows
  , insertTransfer
  , insertTransferWithHashes
  , insertTransferWithHashesInTx
  , insertTransferRows
  , attachImportHash
  , requireAccount
  , requireActiveAccount
  , requireActiveAccountUnless
  , requireActiveCategory
  , requireActiveCategoryUnless
  , insertTransferRowWithId
  , insertTransactionWithId
  , insertInflowRowsTx
  , insertSpendingRowsTx
  , requireActiveAccountTx
  , attachImportHashTx
  , insertTransferRowsTx
  , insertTransferWithHashesTx
  ) where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Text (Text)
import Data.Time (Day, UTCTime, getCurrentTime)
import Database.SQLite.Simple (Only (Only), (:.) (..))
import qualified Db.Account as Account
import Db.Account (getAccount)
import qualified Db.Error as DbErr
import Db.Handle (DbConn)
import qualified Db.Sql as Sql
import Db.Sql (sqlChanges, sqlExecute, sqlExecuteMany, sqlLastInsertRowId)
import Db.Tx (WriteTx, withWriteTxE, writeAsRead)
import Domain.Account (Account, isArchived, isOnBudget, sameBudgetStatus)
import Domain.Error (DomainError (..))
import Domain.Id (mkPositiveId)
import Domain.Internal.Reconstruct (TransactionFields (..), unsafeMkTransferLeg, unsafeReconstructTransaction)
import Domain.Transaction
  ( Categorization (Categorized, Inflow)
  , Transaction
  , TransactionLine (..)
  , mkInflowTransaction
  , mkSpendingTransaction
  , pattern TransferLeg
  )
import Domain.Types
  ( AccountId
  , CategoryId
  , Cents
  , ImportHash
  , TransactionId
  , TransactionStatus
  , TransferId
  , negateCents
  , zeroCents
  )

-- | Re-validates a freshly-inserted @transactions@\/@transfers@ rowid
-- as a positive id (AUDIT-48) — shared by every insert site below that
-- used to build one via the now-hidden raw constructor.
requireTransactionId :: Int64 -> IO TransactionId
requireTransactionId n = DbErr.requireJust "transactions" (Just n) "id" (mkPositiveId n)

requireTransferId :: Int64 -> IO TransferId
requireTransferId n = DbErr.requireJust "transfers" (Just n) "id" (mkPositiveId n)

-- | Mirrors 'insertSpendingE' (AUDIT-22): rejects an inflow targeting an
-- account that doesn't exist or is already archived, inside the same
-- 'Db.Tx.withImmediateTransactionE' as the insert itself — closing the same
-- race 'insertSpendingE' already closes for categorized transactions
-- (an inflow used to have no account check of its own at all, relying
-- solely on the Api layer's own pre-fetched, unlocked snapshot).
insertInflowE
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> Cents
  -> Maybe ImportHash
  -> ExceptT DomainError IO Transaction
insertInflowE conn accId day payee status amount importHash = do
  _ <- requireActiveAccount conn accId
  liftIO (insertInflowRows conn accId day payee status amount importHash)

insertInflow
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> Cents
  -> Maybe ImportHash
  -> IO (Either DomainError Transaction)
insertInflow conn accId day payee status amount importHash =
  withWriteTxE conn (\_tx -> insertInflowE conn accId day payee status amount importHash)

-- | 'insertInflow'’s body, without the 'Db.Tx.withImmediateTransactionE'
-- wrapper — see 'Db.Transaction.Write.insertSpendingInTx' for why this exists (AUDIT-10):
-- @\/import\/commit@'s 'Db.Import.commitImportBatch' is already running
-- inside its own single transaction, so 'insertInflow' itself (which
-- opens its own) is unusable there.
insertInflowInTx
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> Cents
  -> Maybe ImportHash
  -> IO (Either DomainError Transaction)
insertInflowInTx conn accId day payee status amount importHash =
  runExceptT (insertInflowE conn accId day payee status amount importHash)

-- | Amount and payee come from 'Domain.Transaction.mkInflowTransaction'
-- — the insert only builds the row, the domain object comes from the
-- same smart constructor as in Phase 1. No validation of its own — the
-- raw helper behind both @insertInflowE@ and
-- 'Db.Transaction.Edit.updateInflow'. Must already be running inside a
-- 'Db.Tx.withImmediateTransaction'\/'Db.Tx.withImmediateTransactionE', same as
-- 'insertSpendingRows'.
insertInflowRows
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> Cents
  -> Maybe ImportHash
  -> IO Transaction
insertInflowRows conn accId day payee status amount importHash = do
  sqlExecute
    conn
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
      \VALUES (?, ?, ?, ?, ?, ?, NULL, NULL, ?)"
    (accId, day, payee, status, "inflow" :: Text, amount, importHash)
  txId' <- sqlLastInsertRowId conn >>= requireTransactionId
  pure (mkInflowTransaction txId' accId day payee status amount importHash)

-- | Rejects a 'Domain.Transaction.Categorized' transaction on a
-- tracking or archived account before it's ever persisted — this is
-- the enforcement point for invariant 1 that Phase 2 originally left
-- out: a tracking account's balance is excluded from
-- 'Domain.Budget.onBudgetBalanceTotal', so letting categorized spending
-- land there would make money silently appear/disappear in the budget.
-- (See 'Domain.Budget.categoryActivity' for the matching defense-in-depth
-- check on the read side.) The account lookup and the insert itself
-- both run inside the same 'Db.Tx.withImmediateTransactionE' (Track B §1.2,
-- AUDIT-22): otherwise a concurrent archive/type-change on @accId@
-- could land in the narrow window between a separate check and this
-- insert.
insertSpendingE
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> ExceptT DomainError IO Transaction
insertSpendingE conn accId day payee status lines' importHash = do
  acc <- requireActiveAccount conn accId
  unless (isOnBudget acc) (throwError CategorizedTransactionRequiresOnBudgetAccount)
  mapM_ (requireActiveCategory conn . (.categoryId)) (toList lines')
  liftIO (insertSpendingRows conn accId day payee status lines' importHash)

insertSpending
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> IO (Either DomainError Transaction)
insertSpending conn accId day payee status lines' importHash =
  withWriteTxE conn (\_tx -> insertSpendingE conn accId day payee status lines' importHash)

-- | 'Db.Transaction.insertSpending'’s body, without the 'Db.Tx.withImmediateTransactionE'
-- wrapper (AUDIT-10) — for a caller (@\/import\/commit@'s
-- 'Db.Import.commitImportBatch') that's already running the whole
-- surrounding batch inside its own single transaction: SQLite can't
-- nest a second @BEGIN@ inside one already open, so 'Db.Transaction.insertSpending'
-- itself is unusable there.
insertSpendingInTx
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> IO (Either DomainError Transaction)
insertSpendingInTx conn accId day payee status lines' importHash =
  runExceptT (insertSpendingE conn accId day payee status lines' importHash)

-- | No validation of its own — the raw helper behind both
-- 'Db.Transaction.insertSpending' and 'Db.Transaction.Edit.updateSpending'. Must
-- already be running inside a 'Db.Tx.withImmediateTransaction'\/
-- 'Db.Tx.withImmediateTransactionE' (Track B §1.3): inserting the parent row
-- and every line is two-or-more statements that should never be left
-- half-done.
insertSpendingRows
  :: DbConn
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> IO Transaction
insertSpendingRows conn accId day payee status lines' importHash = do
  sqlExecute
    conn
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
      \VALUES (?, ?, ?, ?, ?, NULL, NULL, NULL, ?)"
    (accId, day, payee, status, "categorized" :: Text, importHash)
  txId' <- sqlLastInsertRowId conn >>= requireTransactionId
  sqlExecuteMany
    conn
    "INSERT INTO transaction_lines (transaction_id, category_id, amount) VALUES (?, ?, ?)"
    [(txId', line.categoryId, line.amount) | line <- toList lines']
  pure (mkSpendingTransaction txId' accId day payee status lines' importHash)

-- | The two legs of a transfer, with a caller-chosen 'Domain.Types.ImportHash' per
-- leg. Validates, in this order: (1) the two accounts must differ
-- (same check as Phase 1's pure @mkTransferPair@); (2) the amount must
-- be strictly positive (AUDIT-08, defense in depth beneath
-- 'Domain.Money.parsePositiveEuros'); (3) both accounts must exist and be
-- active (AUDIT-22 — e.g. a transfer whose target was archived between
-- the create form being rendered and this request landing); (4) they
-- must have the same budget status ('sameBudgetStatus') — the rule
-- enforced in Phase 2 from DECISIONS.md §3/§7. Every lookup and both
-- legs' insert all run inside the same 'Db.Tx.withImmediateTransactionE'
-- (Track B §1.2, AUDIT-21/22).
insertTransferWithHashesE
  :: DbConn
  -> (AccountId, AccountId) -- ^ (from, to)
  -> Day
  -> TransactionStatus
  -> Cents -- ^ the transferred amount, as a positive value
  -> (Maybe ImportHash, Maybe ImportHash) -- ^ (from leg's hash, to leg's hash)
  -> ExceptT DomainError IO (Transaction, Transaction)
insertTransferWithHashesE conn (fromAccId, toAccId) day status amount (fromHash, toHash) = do
  fromAcc <- requireActiveAccount conn fromAccId
  toAcc <- requireActiveAccount conn toAccId
  unless (sameBudgetStatus fromAcc toAcc) (throwError TransferRequiresMatchingBudgetStatus)
  liftIO (insertTransferRows conn (fromAccId, toAccId) day (status, status) (fromHash, toHash) amount)

insertTransfer
  :: DbConn
  -> (AccountId, AccountId) -- ^ (from, to)
  -> Day
  -> TransactionStatus
  -> Cents -- ^ the transferred amount, as a positive value
  -> IO (Either DomainError (Transaction, Transaction))
insertTransfer conn pair@(fromAccId, toAccId) day status amount
  | fromAccId == toAccId = pure (Left TransferRequiresDistinctAccounts)
  | amount <= zeroCents = pure (Left TransferAmountMustBePositive)
  | otherwise = withWriteTxE conn (\_tx -> insertTransferWithHashesE conn pair day status amount (Nothing, Nothing))

-- | Like 'insertTransfer', but places an independent, caller-chosen
-- 'Domain.Types.ImportHash' on each leg (AUDIT-09: the caller — @\/import\/commit@
-- — decides which leg is @targetAccount@'s own imported row and hashes
-- /that/ one; this function has no opinion on which side that is,
-- unlike the fixed "@from@ always gets the hash" shape this replaces).
-- Used when an imported row turns out to be an internal transfer: the
-- counterpart leg stays unhashed until (if ever) the *other* account's
-- own statement import recognizes it as the same transfer and links it
-- via 'attachImportHash', per the spec's "CRITICAL Internal-Transfer
-- Deduplication Rule" (§4.2).
insertTransferWithHashes
  :: DbConn
  -> (AccountId, AccountId) -- ^ (from, to)
  -> Day
  -> TransactionStatus
  -> Cents -- ^ the transferred amount, as a positive value
  -> (Maybe ImportHash, Maybe ImportHash) -- ^ (from leg's hash, to leg's hash)
  -> IO (Either DomainError (Transaction, Transaction))
insertTransferWithHashes conn pair@(fromAccId, toAccId) day status amount hashes
  | fromAccId == toAccId = pure (Left TransferRequiresDistinctAccounts)
  | amount <= zeroCents = pure (Left TransferAmountMustBePositive)
  | otherwise = withWriteTxE conn (\_tx -> insertTransferWithHashesE conn pair day status amount hashes)

-- | 'insertTransferWithHashes'’s body, without the
-- 'Db.Tx.withImmediateTransactionE' wrapper — see 'Db.Transaction.Write.insertSpendingInTx' for
-- why this exists (AUDIT-10). Repeats the same two pure distinct-
-- accounts/positive-amount guards 'insertTransferWithHashes' itself
-- checks (AUDIT-22): a caller already inside an existing transaction
-- (@\/import\/commit@'s 'Db.Import.commitImportBatch') reaches this
-- function directly, bypassing that public wrapper entirely, so
-- without its own copy of these guards it could otherwise insert a
-- same-account or non-positive-amount transfer pair.
insertTransferWithHashesInTx
  :: DbConn
  -> (AccountId, AccountId)
  -> Day
  -> TransactionStatus
  -> Cents
  -> (Maybe ImportHash, Maybe ImportHash)
  -> IO (Either DomainError (Transaction, Transaction))
insertTransferWithHashesInTx conn pair@(fromAccId, toAccId) day status amount hashes
  | fromAccId == toAccId = pure (Left TransferRequiresDistinctAccounts)
  | amount <= zeroCents = pure (Left TransferAmountMustBePositive)
  | otherwise = runExceptT (insertTransferWithHashesE conn pair day status amount hashes)

-- | Links an existing, not-yet-hashed 'Domain.Transaction.TransferLeg'
-- row — on @aid@ specifically, never cross-account (AUDIT-11) — to an
-- imported statement row from the *other* account's own import (§4.2's
-- internal-transfer dedup rule): one side's import created both legs
-- via 'insertTransferWithHashes' (hashing only its own leg); when the
-- other account's statement is imported later and recognizes that
-- existing, still-unhashed leg as the same transfer, this attaches
-- /its/ hash to that leg instead of a second transfer pair ever being
-- inserted. The @WHERE@ clause is the actual security boundary, not
-- just documentation: scoped to @aid@'s own row, still a @transfer@,
-- and not already hashed, so a crafted @existingId@ can never leak
-- into overwriting a different account's row, re-hash an
-- already-imported one, or mutate a non-transfer transaction. Returns
-- 'False' (a no-op) when nothing matched, rather than silently
-- "succeeding" on a request that touched nothing.
attachImportHash :: DbConn -> AccountId -> TransactionId -> ImportHash -> IO Bool
attachImportHash conn aid txId' importHash = do
  sqlExecute
    conn
    "UPDATE transactions SET import_hash = ? WHERE id = ? AND account_id = ? AND kind = 'transfer' AND import_hash IS NULL"
    (importHash, txId', aid)
  changedRows <- sqlChanges conn
  pure (changedRows > 0)

-- | No validation of its own — the raw helper behind both
-- 'insertTransfer' and 'Db.Transaction.Edit.updateTransfer'. Must
-- already be running inside a 'Db.Tx.withImmediateTransaction'\/
-- 'Db.Tx.withImmediateTransactionE' (Track B §1.3): the two legs and the
-- shared @transfers@ row are three statements that should never be
-- left half-done. Takes the "from" and "to" legs' statuses *separately*
-- (AUDIT-02): a fresh 'insertTransfer' passes the same status for both,
-- but 'Db.Transaction.Edit.updateTransfer' must be able to preserve
-- each existing leg's own independent status instead of clobbering one
-- with the other's.
insertTransferRows
  :: DbConn
  -> (AccountId, AccountId)
  -> Day
  -> (TransactionStatus, TransactionStatus)
  -> (Maybe ImportHash, Maybe ImportHash) -- ^ (from leg's hash, to leg's hash)
  -> Cents
  -> IO (Transaction, Transaction)
insertTransferRows conn (fromAccId, toAccId) day (fromStatus, toStatus) (fromHash, toHash) =
  insertBothLegs conn fromAccId toAccId day fromStatus toStatus fromHash toHash

requireAccount :: DbConn -> AccountId -> ExceptT DomainError IO Account
requireAccount conn aid = do
  maybeAcc <- liftIO (getAccount conn aid)
  case maybeAcc of
    Nothing -> throwError (UnknownAccountId aid)
    Just acc -> pure acc

-- | Like 'requireAccount', but also rejects an account that exists but
-- is already archived (AUDIT-22) — the default for a brand new write
-- (a fresh transfer\/spending transaction can never target an archived
-- account). See 'requireActiveAccountUnless' for an edit, which may
-- need to keep an existing archived account in place.
requireActiveAccount :: DbConn -> AccountId -> ExceptT DomainError IO Account
requireActiveAccount conn aid = do
  acc <- requireAccount conn aid
  when (isArchived acc) (throwError ArchivedAccount)
  pure acc

-- | 'requireAccount' when @alreadyOnThisAccount@ (the transaction\/leg
-- being edited already lived on this very account before the edit,
-- which may keep it archived), or 'requireAccount' followed by a
-- caller-chosen @onArchived@ 'Domain.Error.DomainError' otherwise (AUDIT-22, exact
-- wording per-caller since AUDIT-39 — 'Db.Transaction.updateInflow'\/'Db.Transaction.updateSpending'
-- pass 'MovesOntoArchivedAccount', 'Db.Transaction.updateTransfer' passes
-- 'MovesOntoArchivedTransferAccount' for either leg) — matches
-- "Api.Transactions"'s own "an edit may keep an existing archived
-- account, never move onto a different, newly chosen one" rule
-- (AUDIT-03.3) at the Db layer too, now the sole enforcement of it
-- (AUDIT-39 deleted "Api.Transactions"'s own unlocked, pre-fetched-list
-- duplicate of this same check).
requireActiveAccountUnless :: DomainError -> Bool -> DbConn -> AccountId -> ExceptT DomainError IO Account
requireActiveAccountUnless _ True conn aid = requireAccount conn aid
requireActiveAccountUnless onArchived False conn aid = do
  acc <- requireAccount conn aid
  when (isArchived acc) (throwError onArchived)
  pure acc

-- | Rejects a 'TransactionLine' whose 'CategoryId' doesn't exist, or
-- already names an archived category (AUDIT-22) — the same
-- "missing"\/"archived" conflation into a single 'Domain.Error.ArchivedCategory' as
-- 'Db.Assignment.setAssignmentIfActive' used to have, checked against a
-- fresh, in-transaction read rather than a pre-fetched, unlocked
-- @[Category]@ snapshot taken at the Api layer. The default for a
-- brand new write (a fresh spending transaction can never target an
-- archived category); see 'Db.Transaction.Write.requireActiveCategoryUnless' for an edit,
-- which may need to keep an existing archived category in place.
requireActiveCategory :: DbConn -> CategoryId -> ExceptT DomainError IO ()
requireActiveCategory = Sql.requireActiveCategory

-- | Like 'requireActiveAccountUnless' is to 'requireAccount'\/
-- 'requireActiveAccount' — a no-op when @alreadyOnThisLine@ (this
-- category was already one of the transaction's existing split lines
-- before the edit, which may keep it archived); otherwise distinguishes
-- @cid@ not existing at all ('UnknownCategoryId', AUDIT-39) from it
-- existing but archived (the caller-chosen @onArchived@ 'Domain.Error.DomainError'
-- — 'Db.Transaction.updateSpending' passes 'MovesOntoArchivedCategory'), rather than
-- 'Db.Sql.requireActiveCategory'’s single conflated 'Domain.Error.ArchivedCategory'.
-- Matches "Api.Transactions"'s own AUDIT-03.3 rule at the Db layer too,
-- now the sole enforcement of it.
requireActiveCategoryUnless :: DomainError -> Bool -> DbConn -> CategoryId -> ExceptT DomainError IO ()
requireActiveCategoryUnless _ True _ _ = pure ()
requireActiveCategoryUnless onArchived False conn cid = do
  exists <- liftIO (Sql.queryExists conn "SELECT 1 FROM categories WHERE id = ?" (Only cid))
  unless exists (throwError (UnknownCategoryId cid))
  active <- liftIO (Sql.isActiveCategory conn cid)
  unless active (throwError onArchived)

-- | Inserts @tid@'s own @transfers@ row with its own already-known id
-- and @asOf@ as its @created_at@ (AUDIT-40, no domain type carries that
-- column) — the one insert site 'Db.Archive.insertVerifiedLedger'
-- shares when restoring a portable archive (Track 8 @schema-squash-v1@).
insertTransferRowWithId :: WriteTx -> TransferId -> UTCTime -> IO ()
insertTransferRowWithId tx tid asOf =
  Sql.executeWrite tx "INSERT INTO transfers (id, created_at) VALUES (?, ?)" (tid, asOf)

-- | Inserts @t@ (and, for a 'Categorized' transaction, its split lines)
-- with its own already-known id, instead of letting SQLite allocate a
-- fresh one (AUDIT-40) — the one insert site
-- 'Db.Archive.insertVerifiedLedger' shares for @transactions@\/
-- @transaction_lines@.
insertTransactionWithId :: WriteTx -> Transaction -> IO ()
insertTransactionWithId tx t = do
  let (kindText, amt, transferId, counterpartId) = categorizationColumns t.categorization
  Sql.executeWrite
    tx
    "INSERT INTO transactions \
      \(id, account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    ( (t.id, t.accountId, t.date, t.payee, t.status, kindText :: Text, amt)
        :. (transferId, counterpartId, t.importHash)
    )
  case t.categorization of
    Categorized ls ->
      Sql.executeWriteMany
        tx
        "INSERT INTO transaction_lines (transaction_id, category_id, amount) VALUES (?, ?, ?)"
        [(t.id, line.categoryId, line.amount) | line <- toList ls]
    _ -> pure ()

-- | The @(kind, amount, transfer_id, counterpart_account_id)@ column
-- values @transactions@' own kind-coupling @CHECK@ requires — shared by
-- 'insertTransactionWithId' (AUDIT-40; previously restated independently
-- in "Db.Archive").
categorizationColumns :: Categorization -> (Text, Maybe Cents, Maybe TransferId, Maybe AccountId)
categorizationColumns (Categorized _) = ("categorized", Nothing, Nothing, Nothing)
categorizationColumns (Inflow amt) = ("inflow", Just amt, Nothing, Nothing)
categorizationColumns (TransferLeg tid otherAcc amt) = ("transfer", Just amt, Just tid, Just otherAcc)

-- | Like 'insertInflowRows', scoped to an open 'Db.Tx.WriteTx'
-- (AUDIT-47-F1) — for 'Db.Transaction.insertInflowRowsTx', which used
-- to downgrade via 'Db.Tx.writeTxConn' instead.
insertInflowRowsTx
  :: WriteTx
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> Cents
  -> Maybe ImportHash
  -> IO Transaction
insertInflowRowsTx tx accId day payee status amount importHash = do
  Sql.executeWrite
    tx
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
      \VALUES (?, ?, ?, ?, ?, ?, NULL, NULL, ?)"
    (accId, day, payee, status, "inflow" :: Text, amount, importHash)
  txId' <- Sql.lastInsertRowIdWrite tx >>= requireTransactionId
  pure (mkInflowTransaction txId' accId day payee status amount importHash)

-- | Like 'insertSpendingRows', scoped to an open 'Db.Tx.WriteTx'
-- (AUDIT-47-F1) — for 'Db.Transaction.insertSpendingRowsTx'.
insertSpendingRowsTx
  :: WriteTx
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> IO Transaction
insertSpendingRowsTx tx accId day payee status lines' importHash = do
  Sql.executeWrite
    tx
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
      \VALUES (?, ?, ?, ?, ?, NULL, NULL, NULL, ?)"
    (accId, day, payee, status, "categorized" :: Text, importHash)
  txId' <- Sql.lastInsertRowIdWrite tx >>= requireTransactionId
  Sql.executeWriteMany
    tx
    "INSERT INTO transaction_lines (transaction_id, category_id, amount) VALUES (?, ?, ?)"
    [(txId', line.categoryId, line.amount) | line <- toList lines']
  pure (mkSpendingTransaction txId' accId day payee status lines' importHash)

-- | Like 'requireActiveAccount', scoped to an open 'Db.Tx.WriteTx'
-- (AUDIT-47-F1) — for 'Db.Transaction.requireActiveAccountTx'.
requireActiveAccountTx :: WriteTx -> AccountId -> ExceptT DomainError IO Account
requireActiveAccountTx tx aid = do
  maybeAcc <- liftIO (Account.getAccountTx (writeAsRead tx) aid)
  case maybeAcc of
    Nothing -> throwError (UnknownAccountId aid)
    Just acc
      | isArchived acc -> throwError ArchivedAccount
      | otherwise -> pure acc

-- | Like 'attachImportHash', scoped to an open 'Db.Tx.WriteTx'
-- (AUDIT-47-F1) — for 'Db.Transaction.attachImportHashTx', which
-- 'Db.Import.commitOneRow' calls from inside its own already-open
-- batch 'Db.Tx.WriteTx'.
attachImportHashTx :: WriteTx -> AccountId -> TransactionId -> ImportHash -> IO Bool
attachImportHashTx tx aid txId' importHash = do
  Sql.executeWrite
    tx
    "UPDATE transactions SET import_hash = ? WHERE id = ? AND account_id = ? AND kind = 'transfer' AND import_hash IS NULL"
    (importHash, txId', aid)
  changedRows <- Sql.changesWrite tx
  pure (changedRows > 0)

-- | Like 'insertTransferRows', scoped to an open 'Db.Tx.WriteTx'
-- (AUDIT-47-F1).
insertTransferRowsTx
  :: WriteTx
  -> (AccountId, AccountId)
  -> Day
  -> (TransactionStatus, TransactionStatus)
  -> (Maybe ImportHash, Maybe ImportHash)
  -> Cents
  -> IO (Transaction, Transaction)
insertTransferRowsTx tx (fromAccId, toAccId) day (fromStatus, toStatus) (fromHash, toHash) =
  insertBothLegsTx tx fromAccId toAccId day fromStatus toStatus fromHash toHash

-- | Like 'Db.Transaction.Write.insertTransferWithHashesInTx', scoped to an open
-- 'Db.Tx.WriteTx' (AUDIT-47-F1) — for 'Db.Import.commitOneRow', which
-- used to downgrade via 'Db.Tx.writeTxConn' to reach the 'DbConn'-scoped
-- original instead.
insertTransferWithHashesTx
  :: WriteTx
  -> (AccountId, AccountId)
  -> Day
  -> TransactionStatus
  -> Cents
  -> (Maybe ImportHash, Maybe ImportHash)
  -> IO (Either DomainError (Transaction, Transaction))
insertTransferWithHashesTx tx pair@(fromAccId, toAccId) day status amount hashes
  | fromAccId == toAccId = pure (Left TransferRequiresDistinctAccounts)
  | amount <= zeroCents = pure (Left TransferAmountMustBePositive)
  | otherwise = runExceptT (insertTransferWithHashesETx tx pair day status amount hashes)

insertTransferWithHashesETx
  :: WriteTx
  -> (AccountId, AccountId)
  -> Day
  -> TransactionStatus
  -> Cents
  -> (Maybe ImportHash, Maybe ImportHash)
  -> ExceptT DomainError IO (Transaction, Transaction)
insertTransferWithHashesETx tx (fromAccId, toAccId) day status amount (fromHash, toHash) = do
  fromAcc <- requireActiveAccountTx tx fromAccId
  toAcc <- requireActiveAccountTx tx toAccId
  unless (sameBudgetStatus fromAcc toAcc) (throwError TransferRequiresMatchingBudgetStatus)
  liftIO (insertTransferRowsTx tx (fromAccId, toAccId) day (status, status) (fromHash, toHash) amount)

insertBothLegsTx
  :: WriteTx
  -> AccountId
  -> AccountId
  -> Day
  -> TransactionStatus
  -> TransactionStatus
  -> Maybe ImportHash
  -> Maybe ImportHash
  -> Cents
  -> IO (Transaction, Transaction)
insertBothLegsTx tx fromAccId toAccId day fromStatus toStatus fromHash toHash amount = do
  transferId <- allocateTransferIdTx tx
  fromTxId <- insertTransferLegTx tx transferId fromAccId day fromStatus (negateCents amount) toAccId fromHash
  toTxId <- insertTransferLegTx tx transferId toAccId day toStatus amount fromAccId toHash
  pure
    ( unsafeReconstructTransaction TransactionFields
        { id = fromTxId, accountId = fromAccId, date = day, payee = "Transfer", status = fromStatus
        , categorization = unsafeMkTransferLeg transferId toAccId (negateCents amount), importHash = fromHash
        }
    , unsafeReconstructTransaction TransactionFields
        { id = toTxId, accountId = toAccId, date = day, payee = "Transfer", status = toStatus
        , categorization = unsafeMkTransferLeg transferId fromAccId amount, importHash = toHash
        }
    )

allocateTransferIdTx :: WriteTx -> IO TransferId
allocateTransferIdTx tx = do
  now <- getCurrentTime
  Sql.executeWrite tx "INSERT INTO transfers (created_at) VALUES (?)" (Only now)
  Sql.lastInsertRowIdWrite tx >>= requireTransferId

insertTransferLegTx
  :: WriteTx -> TransferId -> AccountId -> Day -> TransactionStatus -> Cents -> AccountId -> Maybe ImportHash -> IO TransactionId
insertTransferLegTx tx transferId accId day status amount counterpartId importHash = do
  Sql.executeWrite
    tx
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
    (accId, day, "Transfer" :: Text, status, "transfer" :: Text, amount, transferId, counterpartId, importHash)
  Sql.lastInsertRowIdWrite tx >>= requireTransactionId

insertBothLegs
  :: DbConn
  -> AccountId
  -> AccountId
  -> Day
  -> TransactionStatus
  -> TransactionStatus
  -> Maybe ImportHash
  -> Maybe ImportHash
  -> Cents
  -> IO (Transaction, Transaction)
insertBothLegs conn fromAccId toAccId day fromStatus toStatus fromHash toHash amount = do
  transferId <- allocateTransferId conn
  fromTxId <- insertTransferLeg conn transferId fromAccId day fromStatus (negateCents amount) toAccId fromHash
  toTxId <- insertTransferLeg conn transferId toAccId day toStatus amount fromAccId toHash
  pure
    ( unsafeReconstructTransaction TransactionFields
        { id = fromTxId, accountId = fromAccId, date = day, payee = "Transfer", status = fromStatus
        , categorization = unsafeMkTransferLeg transferId toAccId (negateCents amount), importHash = fromHash
        }
    , unsafeReconstructTransaction TransactionFields
        { id = toTxId, accountId = toAccId, date = day, payee = "Transfer", status = toStatus
        , categorization = unsafeMkTransferLeg transferId fromAccId amount, importHash = toHash
        }
    )

allocateTransferId :: DbConn -> IO TransferId
allocateTransferId conn = do
  now <- getCurrentTime
  sqlExecute conn "INSERT INTO transfers (created_at) VALUES (?)" (Only now)
  sqlLastInsertRowId conn >>= requireTransferId

insertTransferLeg
  :: DbConn -> TransferId -> AccountId -> Day -> TransactionStatus -> Cents -> AccountId -> Maybe ImportHash -> IO TransactionId
insertTransferLeg conn transferId accId day status amount counterpartId importHash = do
  sqlExecute
    conn
    "INSERT INTO transactions (account_id, date, payee, status, kind, amount, transfer_id, counterpart_account_id, import_hash) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
    (accId, day, "Transfer" :: Text, status, "transfer" :: Text, amount, transferId, counterpartId, importHash)
  sqlLastInsertRowId conn >>= requireTransactionId

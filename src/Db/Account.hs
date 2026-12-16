-- | 'FromRow' here is an unavoidable orphan: 'Domain.Account.Account''s
-- constructor is deliberately private (see 'unsafeReconstructAccount'),
-- so a non-orphan instance would need a private row type purely to
-- re-shape four plain columns into the existing constructor — not worth
-- it for a straight 1:1 mapping (contrast "Db.Transaction", whose rows
-- need real per-kind assembly logic).
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Account
  ( insertAccount
  , getAccount
  , getAccountTx
  , listAccounts
  , listAccountsTx
  , archiveAccount
  , archiveAccountIfClean
  , unarchiveAccount
  , setAccountIban
  , insertAccountWithId
  ) where

import Control.Monad (when)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Database.SQLite.Simple
  ( FromRow (..)
  , Only (Only)
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  )
import Database.SQLite.Simple.FromField (Field, ResultError (ConversionFailed), fromField, returnError)
import Database.SQLite.Simple.FromRow (fieldWith)
import Database.SQLite.Simple.Ok (Ok (Errors, Ok))
import qualified Db.Category as Category
import Db.Field ()
import Db.Handle (DbConn, dbConnSqlTraceMs, unwrapDbConn)
import Db.Sql (archiveById, queryExistsRead, queryRead, queryRead_, queryScalar, unarchiveById)
import Db.Tx (ReadTx, WriteTx, withImmediateTransactionE, withWriteTxE, writeTxAsReadTx, writeTxConn)
import Domain.Account (Account, AccountFields (..), AccountKind (..), accountKindPaymentCategoryId, mkAccountKind, parseOptionalIban, unsafeReconstructAccount)
import Domain.Error (DomainError (..))
import Domain.Types (AccountId (..), AccountType (Cash, Checking, CreditCard, Savings, Tracking), CategoryGroupId, CategoryId, Iban, zeroCents)
import Domain.Validation (nonEmptyName)

-- | Decodes @(type, payment_category_id)@ together through
-- 'Domain.Account.mkAccountKind' once 'fromRow' below reaches the
-- @payment_category_id@ column — 'RowParser' has no 'MonadFail' (see
-- "Db.Field"'s own @yearMonthField@\/@monthField@), so an invalid
-- pairing (which @migrations\/0012_credit_card_accounts.sql@'s own
-- coupled @CHECK@ should make unreachable for a row this application
-- wrote) is instead reported via 'returnError' on this column, the
-- same multi-column 'fieldWith' technique "Db.Field" already uses for
-- @YearMonth@.
accountKindField :: AccountType -> Field -> Ok AccountKind
accountKindField ty f = case (fromField f :: Ok (Maybe CategoryId)) of
  Errors es -> Errors es
  Ok paymentCid -> case mkAccountKind ty paymentCid of
    Just kind -> Ok kind
    Nothing   -> returnError ConversionFailed f "invalid (type, payment_category_id) pairing in an accounts row"

instance FromRow Account where
  fromRow = do
    aid <- field
    name' <- field
    ty <- field
    archivedAt' <- field
    iban' <- field
    lastReconciledAt' <- field
    kind <- fieldWith (accountKindField ty)
    pure $
      unsafeReconstructAccount
        AccountFields
          { id = aid
          , name = name'
          , kind = kind
          , archivedAt = archivedAt'
          , iban = iban'
          , lastReconciledAt = lastReconciledAt'
          }

-- | Validates the name and the optional IBAN
-- ('Domain.Account.parseOptionalIban') and, if both are valid and no
-- other account owns that IBAN yet ('requireIbanUnused', AUDIT-42),
-- inserts a new account. The real ID comes from SQLite
-- (@rowid@), so validation happens before the insert, without having
-- to make up a fake ID to call 'Domain.Account.mkAccount' (see
-- Domain.Validation).
--
-- A 'Domain.Types.CreditCard' account additionally gets its own
-- dedicated payment category (Step SET-4 §5.1), via
-- 'ensureCreditCardPaymentCategory', inside the very same
-- 'withImmediateTransaction' as the account row itself — never as two
-- separate writes a crash between them could leave half-done.
insertAccount :: DbConn -> Text -> AccountType -> Text -> IO (Either DomainError Account)
insertAccount dbConn name ty rawIban = case (,) <$> nonEmptyName "account" name <*> parseOptionalIban rawIban of
  Left err -> pure (Left err)
  Right (validName, iban) -> withWriteTxE (unwrapDbConn dbConn) $ \tx -> do
    let conn = writeTxConn tx
    requireIbanUnused tx Nothing iban
    kindResult <- case ty of
      CreditCard -> liftIO (fmap CreditCardAccount <$> ensureCreditCardPaymentCategory tx validName)
      Checking   -> pure (Right CheckingAccount)
      Savings    -> pure (Right SavingsAccount)
      Cash       -> pure (Right CashAccount)
      Tracking   -> pure (Right TrackingAccount)
    case kindResult of
      Left err -> throwError err
      Right kind -> liftIO $ do
        execute
          conn
          "INSERT INTO accounts (name, type, archived_at, iban, payment_category_id) VALUES (?, ?, NULL, ?, ?)"
          (validName, ty, iban, accountKindPaymentCategoryId kind)
        rowId <- lastInsertRowId conn
        pure $ unsafeReconstructAccount AccountFields
          { id = AccountId rowId
          , name = validName
          , kind = kind
          , archivedAt = Nothing
          , iban = iban
          , lastReconciledAt = Nothing
          }

-- | Rejects an IBAN some account other than @self@ already owns
-- (AUDIT-42), archived accounts included — exactly the rows the
-- @idx_accounts_iban@ unique index covers, so that index can no longer
-- be what reports the conflict (as an uncaught 'SQLError'). Takes the
-- caller's 'WriteTx' so no concurrent write can claim the IBAN between
-- this check and the write it guards. @self@ is 'Nothing' for an account
-- that doesn't exist yet: SQL's @id IS NOT NULL@ then excludes no row.
requireIbanUnused :: WriteTx -> Maybe AccountId -> Maybe Iban -> ExceptT DomainError IO ()
requireIbanUnused _ _ Nothing = pure ()
requireIbanUnused tx self (Just iban) = do
  taken <- liftIO (queryExistsRead (writeTxAsReadTx tx) "SELECT 1 FROM accounts WHERE iban = ? AND id IS NOT ? LIMIT 1" (iban, self))
  when taken (throwError (DuplicateIban iban))

-- | The @"Credit Card Payments"@ 'Domain.Category.CategoryGroup' name
-- (Step SET-4 §5.1) — a single source of truth so
-- 'ensureCreditCardPaymentGroup' and a future @\/budget@-side lookup
-- (e.g. 'Api.Budget') never drift apart.
creditCardPaymentsGroupName :: Text
creditCardPaymentsGroupName = "Credit Card Payments"

-- | Creates (inside the caller's already-open 'Db.Tx.WriteTx') a
-- fresh 'Domain.Category.Category' named after @accountName@, in the
-- active @"Credit Card Payments"@ group (reusing it if one already
-- exists — e.g. this is the second card added — or creating it fresh
-- the first time). Named after the account, not generically, so
-- several cards sharing that one group stay distinguishable from each
-- other.
--
-- AUDIT-39: reuses 'Db.Category.insertCategoryGroupTx'\/
-- 'Db.Category.insertCategoryTx' (both already @WriteTx@-scoped, so
-- SQLite's refusal to nest a second @BEGIN@ is no longer a concern)
-- instead of duplicating their sort-order\/insert SQL here. Both
-- re-validate @accountName@ as a category name — a no-op in practice,
-- since it already passed 'Domain.Validation.nonEmptyName' as an
-- account name, and the two kinds share the same length\/control-
-- character rules — so the only 'Left' this can realistically ever
-- propagate is threaded straight back out to 'insertAccount''s own
-- 'Either', never discarded.
ensureCreditCardPaymentCategory :: WriteTx -> Text -> IO (Either DomainError CategoryId)
ensureCreditCardPaymentCategory tx accountName = do
  groupResult <- ensureCreditCardPaymentGroup tx
  case groupResult of
    Left err -> pure (Left err)
    Right gid -> fmap (.id) <$> Category.insertCategoryTx tx gid accountName

ensureCreditCardPaymentGroup :: WriteTx -> IO (Either DomainError CategoryGroupId)
ensureCreditCardPaymentGroup tx = do
  existing <- queryRead (writeTxAsReadTx tx) "SELECT id FROM category_groups WHERE name = ? AND archived_at IS NULL LIMIT 1" (Only creditCardPaymentsGroupName)
  case existing of
    (Only gid : _) -> pure (Right gid)
    [] -> fmap (.id) <$> Category.insertCategoryGroupTx tx creditCardPaymentsGroupName

getAccount :: DbConn -> AccountId -> IO (Maybe Account)
getAccount dbConn aid = do
  rows <-
    query (unwrapDbConn dbConn)
      "SELECT id, name, type, archived_at, iban, last_reconciled_at, payment_category_id FROM accounts WHERE id = ?"
      (Only aid)
  pure (listToMaybe rows)

-- | Like 'getAccount', scoped to an open 'Db.Tx.ReadTx' (AUDIT-39).
getAccountTx :: ReadTx -> AccountId -> IO (Maybe Account)
getAccountTx tx aid = do
  rows <-
    queryRead tx
      "SELECT id, name, type, archived_at, iban, last_reconciled_at, payment_category_id FROM accounts WHERE id = ?"
      (Only aid)
  pure (listToMaybe rows)

listAccounts :: DbConn -> IO [Account]
listAccounts dbConn =
  query_
    (unwrapDbConn dbConn)
    "SELECT id, name, type, archived_at, iban, last_reconciled_at, payment_category_id FROM accounts ORDER BY id"

-- | Like 'listAccounts', scoped to an open 'Db.Tx.ReadTx' (AUDIT-39) —
-- mirrors 'Db.Category.listCategoryGroupsTx'.
listAccountsTx :: ReadTx -> IO [Account]
listAccountsTx tx =
  queryRead_
    tx
    "SELECT id, name, type, archived_at, iban, last_reconciled_at, payment_category_id FROM accounts ORDER BY id"

-- | Sets (or clears, via 'Nothing') an account's linked IBAN —
-- sealing the raw form field into a 'Domain.Types.Iban' is the
-- caller's job here (at the 'Api.Accounts' edge, same division of
-- labor as every other validated field). Rejects an IBAN another
-- account already owns ('requireIbanUnused', AUDIT-42); re-setting an
-- account's own current IBAN is fine.
setAccountIban :: DbConn -> AccountId -> Maybe Iban -> IO (Either DomainError ())
setAccountIban dbConn aid iban = withWriteTxE (unwrapDbConn dbConn) $ \tx -> do
  requireIbanUnused tx (Just aid) iban
  liftIO (execute (writeTxConn tx) "UPDATE accounts SET iban = ? WHERE id = ?" (iban, aid))

-- | Inserts @acc@ with its *own already-known* id, instead of letting
-- SQLite allocate a fresh one (AUDIT-40) — the one insert site
-- 'Db.Archive.insertVerifiedLedger' shares for @accounts@ when restoring
-- a portable archive (Track 8 @schema-squash-v1@).
insertAccountWithId :: WriteTx -> Account -> IO ()
insertAccountWithId tx acc =
  execute
    (writeTxConn tx)
    "INSERT INTO accounts (id, name, type, archived_at, iban, last_reconciled_at, payment_category_id) \
      \VALUES (?, ?, ?, ?, ?, ?, ?)"
    (acc.id, acc.name, acc.accountType, acc.archivedAt, acc.iban, acc.lastReconciledAt, acc.paymentCategoryId)

-- | Idempotent (@AND archived_at IS NULL@): archiving an already-
-- archived account a second time is a no-op rather than overwriting its
-- original @archived_at@ timestamp with a later one (DECISIONS.md §11).
archiveAccount :: DbConn -> AccountId -> IO ()
archiveAccount dbConn =
  archiveById (unwrapDbConn dbConn) "UPDATE accounts SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

-- | The undo for 'archiveAccount' (DECISIONS.md §11, "Archiving is a
-- one-way trip" — now fixed): also idempotent, and a no-op on an
-- already-active account.
unarchiveAccount :: DbConn -> AccountId -> IO ()
unarchiveAccount dbConn =
  unarchiveById (unwrapDbConn dbConn) "UPDATE accounts SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL"

-- | Like 'archiveAccount', but atomically (AUDIT-22) rejects archiving
-- an account that still has a non-zero balance, or that still has any
-- not-yet-'Domain.Types.Reconciled' transaction even at a zero balance
-- (DECISIONS.md §11, AUDIT-04): archiving hides it from every "new
-- entry" picker and permanently hides the reconcile control, so an
-- account with offsetting Uncleared rows (e.g. +€100/-€100) would
-- otherwise lose its only path to ever reconciling those rows. The
-- balance\/status check and the write both run inside one
-- 'withImmediateTransactionE' — 'Api.Accounts.archiveAccountHandler'
-- used to run this same check and write as two separate, unlocked pool
-- checkouts, leaving a window for a concurrently-inserted transaction
-- to slip in between them. Computes the balance directly in SQL
-- (summing @transactions.amount@ for 'Domain.Transaction.Inflow'\/
-- 'Domain.Transaction.TransferLeg' rows, plus @transaction_lines.amount@
-- for 'Domain.Transaction.Categorized' ones) rather than via
-- "Db.Transaction"\/'Domain.Budget.accountBalance': "Db.Transaction"
-- itself already depends on "Db.Account" (for its own account-existence
-- checks), so depending on it back here would be an import cycle — see
-- 'Domain.Budget.accountBalance'\/'Domain.Transaction.transactionAmount'
-- for the Haskell-level definition this mirrors. A no-op (not an
-- error) on an unknown id, consistent with 'archiveAccount'.
archiveAccountIfClean :: DbConn -> AccountId -> IO (Either DomainError ())
archiveAccountIfClean dbConn aid = withImmediateTransactionE (unwrapDbConn dbConn) $ do
  direct <- liftIO (queryScalar traceMs conn zeroCents directAmountSql (Only aid))
  fromLines <- liftIO (queryScalar traceMs conn zeroCents lineAmountSql (Only aid))
  when (direct <> fromLines /= zeroCents) (throwError AccountHasNonZeroBalance)
  unreconciled <- liftIO (queryScalar traceMs conn (0 :: Int) unreconciledCountSql (Only aid))
  when (unreconciled > 0) (throwError AccountHasUnreconciledTransactions)
  liftIO (archiveAccount dbConn aid)
  where
    conn = unwrapDbConn dbConn
    traceMs = dbConnSqlTraceMs dbConn
    directAmountSql =
      "SELECT COALESCE(SUM(amount), 0) FROM transactions \
      \WHERE account_id = ? AND kind IN ('inflow', 'transfer')"
    lineAmountSql =
      "SELECT COALESCE(SUM(tl.amount), 0) FROM transaction_lines tl \
      \JOIN transactions t ON t.id = tl.transaction_id \
      \WHERE t.account_id = ? AND t.kind = 'categorized'"
    unreconciledCountSql =
      "SELECT COUNT(*) FROM transactions WHERE account_id = ? AND status != 'reconciled'"

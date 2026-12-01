-- | Routes and handlers for accounts: keep thin, HTTP translation only
-- (CLAUDE.md "Architecture") — the real logic already lives in
-- 'Db.Account'/'Domain.Account', and all Lucid rendering lives in
-- 'Api.View.Accounts' (AUDIT-28).
module Api.Accounts
  ( AccountsApi
  , accountsServer
  ) where

import Control.Concurrent.MVar (withMVar)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Connection)
import GHC.Generics (Generic)
import Lucid (Html)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (domainErrorText)
import Api.Form (ensure, hoistEither, hoistMaybe)
import Api.Html (pageOrFragment)
import Api.Middleware (CsrfToken)
import Api.Monad (AppM, askBackupLock, askCsrfToken, askDbPath, withConn)
import Api.Money (centsToEuroText, parseSignedEuros)
import Api.View.Accounts (accountsContent)
import qualified Db.Account as Db
import Db.Backup (createTimestampedBackup)
import qualified Db.Transaction as Db
import Db.Tx (withReadSnapshot)
import Domain.Account (normalizeIban)
import Domain.Error (DomainError (EmptyName))
import Domain.Types (AccountId, accountTypeFromText)
import System.FilePath (takeFileName)
import Web.FormUrlEncoded (FromForm)

type AccountsApi =
  "accounts" :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> ReqBody '[FormUrlEncoded] NewAccountForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> Capture "id" AccountId :> "archive" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> Capture "id" AccountId :> "unarchive" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> Capture "id" AccountId :> "reconcile" :> ReqBody '[FormUrlEncoded] ReconcileForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> Capture "id" AccountId :> "iban" :> ReqBody '[FormUrlEncoded] SetAccountIbanForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> "backup" :> Post '[HTML] (Html ())

-- | Field names must match the @name@ attributes of 'newAccountForm'
-- below — 'FromForm' parses by field name. @accountIban@ is optional
-- (Track C §4.1): a blank value normalizes to 'Nothing' via
-- 'Domain.Account.normalizeIban'/'Db.Account.insertAccount', not a
-- validation error.
data NewAccountForm = NewAccountForm
  { name        :: Text
  , accountType :: Text
  , accountIban :: Maybe Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field name must match the @name@ attribute of 'reconcileForm' below.
newtype ReconcileForm = ReconcileForm
  { statementBalance :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field name must match the @name@ attribute of 'ibanCell' below
-- (Track C §4.1): links (or, on a blank submission, unlinks) an
-- existing account's IBAN after the fact, independent of
-- 'NewAccountForm' — so existing Checking\/Savings accounts can be
-- linked before importing a statement, without having to recreate them.
newtype SetAccountIbanForm = SetAccountIbanForm
  { iban :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

accountsServer :: ServerT AccountsApi AppM
accountsServer =
  listAccountsHandler
    :<|> createAccountHandler
    :<|> archiveAccountHandler
    :<|> unarchiveAccountHandler
    :<|> reconcileAccountHandler
    :<|> setAccountIbanHandler
    :<|> createBackupHandler

-- | Exactly one pool checkout per request (Track B §1.4): 'renderFragment'
-- folds its own several reads into one 'withReadSnapshot' on the single
-- 'Connection' 'withConn' borrows here.
listAccountsHandler :: AppM (Html ())
listAccountsHandler = do
  csrf <- askCsrfToken
  withConn $ \conn -> renderFragment conn csrf Nothing Nothing Nothing

-- | Every mutating handler's single entry point (AUDIT-28): borrows the
-- CSRF token and pool connection exactly once, runs @action@ as one flat
-- 'ExceptT' instead of a nested @case@ pyramid, and routes
-- 'Left'\/'Right' into 'renderFragment''s error\/success message slot —
-- same shape as 'Api.Transactions.runTransactionMutation'.
runMutation :: Maybe Text -> (Connection -> ExceptT Text IO (Maybe Text)) -> AppM (Html ())
runMutation hx action = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    result <- runExceptT (action conn)
    case result of
      Left msg -> renderFragment conn csrf hx (Just msg) Nothing
      Right successMsg -> renderFragment conn csrf hx Nothing successMsg

-- | Lifts a database mutation's 'Either' 'DomainError' into 'ExceptT',
-- translating the error with @toText@ ('Api.Error.domainErrorText', or
-- 'accountErrorText' where this page's existing wording for a
-- constructor differs from the generic one) — same shape as
-- 'Api.Transactions.hoistDb'.
hoistDb :: (DomainError -> Text) -> IO (Either DomainError a) -> ExceptT Text IO a
hoistDb toText action = do
  result <- liftIO action
  hoistEither (first toText result)

-- | "Name must not be empty." — this page's own, non-generic wording
-- for 'Domain.Error.EmptyName' (every constructor's @kind@ argument,
-- e.g. @"account"@, is lower-case and meant for mid-sentence use
-- elsewhere, not as the subject of this message) — every other
-- constructor, including 'Domain.Error.NameTooLong'\/
-- 'Domain.Error.InvalidCharacters', takes 'domainErrorText' as-is.
accountErrorText :: DomainError -> Text
accountErrorText (EmptyName _) = "Name must not be empty."
accountErrorText err = domainErrorText err

createAccountHandler :: Maybe Text -> NewAccountForm -> AppM (Html ())
createAccountHandler hx form = runMutation hx $ \conn -> do
  ty <- hoistMaybe "Unknown account type." (accountTypeFromText (accountType form))
  _ <- hoistDb accountErrorText (Db.insertAccount conn (name form) ty (fromMaybe "" (accountIban form)))
  pure Nothing

-- | Blocks archiving an account that still has a non-zero balance, or
-- that still has any not-yet-'Reconciled' transaction even at a zero
-- balance (DECISIONS.md §11, AUDIT-04): archiving hides it from every
-- "new entry" picker and permanently hides 'Api.View.Accounts.reconcileCell',
-- so an account with offsetting Uncleared rows (e.g. +€100/-€100) would
-- otherwise lose its only path to ever reconciling those rows.
archiveAccountHandler :: Maybe Text -> AccountId -> AppM (Html ())
archiveAccountHandler hx aid = runMutation hx $ \conn -> do
  hoistDb accountErrorText (Db.archiveAccountIfClean conn aid)
  pure Nothing

unarchiveAccountHandler :: Maybe Text -> AccountId -> AppM (Html ())
unarchiveAccountHandler hx aid = runMutation hx $ \conn -> do
  liftIO (Db.unarchiveAccount conn aid)
  pure Nothing

-- | The reconciliation workflow (DECISIONS.md §4/§3): compares
-- 'Domain.Budget.clearedBalance' (everything the register has marked
-- Cleared/Reconciled on this account, via the per-row "Clear" toggle on
-- the Transactions page) against the balance the user read off their
-- bank statement. On a match, the write locks in every Cleared
-- transaction as Reconciled; on a mismatch, nothing is written — the
-- user gets the two numbers back to go find the discrepancy themselves
-- (reconciliation is a pure comparison, not a type of its own, see
-- DECISIONS.md §3). The comparison and the write both happen inside
-- 'Db.reconcileAccountIfMatches', in one SQL transaction on one
-- connection (AUDIT-05).
reconcileAccountHandler :: Maybe Text -> AccountId -> ReconcileForm -> AppM (Html ())
reconcileAccountHandler hx aid form = runMutation hx $ \conn -> do
  stmt <- hoistMaybe "Invalid statement balance." (parseSignedEuros (statementBalance form))
  accounts <- liftIO (Db.listAccounts conn)
  ensure "Unknown account." (any ((== aid) . (.id)) accounts)
  result <- liftIO (Db.reconcileAccountIfMatches conn aid stmt)
  case result of
    Right () -> pure (Just "Account reconciled.")
    Left cleared ->
      throwError
        ( "Doesn't match: your cleared transactions add up to "
            <> centsToEuroText cleared
            <> ", not "
            <> centsToEuroText stmt
            <> ". Nothing was changed — check for a missing, duplicate, or uncleared transaction."
        )

-- | Links (or, on a blank submission, unlinks) an account's IBAN
-- after the fact (Track C §4.1) — a no-op write on an unknown id,
-- consistent with every other per-account handler here.
setAccountIbanHandler :: Maybe Text -> AccountId -> SetAccountIbanForm -> AppM (Html ())
setAccountIbanHandler hx aid form = runMutation hx $ \conn -> do
  liftIO (Db.setAccountIban conn aid (normalizeIban (iban form)))
  pure Nothing

-- | Manual, user-triggered backup from the Accounts page (Track B
-- §3.2): a verified, timestamped snapshot alongside the database
-- (@\<dbDir\>\/backups\/bucktracker-*.db@, keeping the newest 20). Takes
-- no path from the request at all — eliminating path traversal by
-- construction, not by validating one.
createBackupHandler :: Maybe Text -> AppM (Html ())
createBackupHandler hx = do
  csrf <- askCsrfToken
  dbPath <- askDbPath
  backupLock <- askBackupLock
  withConn $ \conn -> do
    -- AUDIT-25: serialized via appBackupLock, so two concurrent clicks
    -- on "Create Backup" never race Db.Backup.uniqueBackupPath's own
    -- existence check against each other.
    result <- withMVar backupLock (\() -> createTimestampedBackup conn dbPath "bucktracker" 20)
    case result of
      Left _ -> renderFragment conn csrf hx (Just "Could not create backup.") Nothing
      Right path ->
        renderFragment conn csrf hx Nothing (Just ("Backup created and verified: " <> Text.pack (takeFileName path)))

-- | Every handler renders back through this, on the one 'Connection'
-- it was already given. A plain (non-HTMX) request gets a full page
-- back — the progressive-enhancement fallback for when HTMX didn't
-- load — an HTMX request gets just the @#accounts-content@ fragment
-- it's about to swap in (hx-swap="outerHTML"); see
-- 'Api.Html.pageOrFragment'. Both reads share one 'withReadSnapshot'
-- (Track B §1.4), so the balance/status figures and the full
-- transaction list can never be a mismatched pair from two different
-- points in time.
renderFragment :: Connection -> CsrfToken -> Maybe Text -> Maybe Text -> Maybe Text -> IO (Html ())
renderFragment conn csrf hx err successMsg = withReadSnapshot conn $ do
  accounts <- Db.listAccounts conn
  txs <- Db.listAllTransactions conn
  pure (pageOrFragment csrf hx "Accounts" (accountsContent csrf err successMsg accounts txs))

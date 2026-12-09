-- | Routes and handlers for accounts: keep thin, HTTP translation only
-- (CLAUDE.md "Architecture") — the real logic already lives in
-- 'Db.Account'/'Domain.Account', and all Lucid rendering lives in
-- 'Api.View.Accounts' (AUDIT-28).
module Api.Accounts
  ( AccountsApi
  , accountsServer
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Lucid (Html)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (domainErrorText)
import Api.Form (ensure, hoistMaybe)
import Api.Monad
  ( AppM
  , ConnM
  , askAssetManifest
  , askCreateBackup
  , askCsrfToken
  , db
  , dbE
  , runConnMutation
  , withConnEnv
  )
import Domain.Money (centsToEuroText, parseSignedEuros)
import Api.View.Accounts (accountsContent)
import Api.View.Common (accountsStripAsideWithBanner, pageOrFragmentWithStrip)
import qualified Db.Account as Db
import qualified Db.Settings as Db
import qualified Db.Transaction as Db
import Domain.Account (buildAccountsStrip)
import Domain.Error (DomainError (EmptyName))
import Domain.Types (AccountId, accountTypeFromText, mkIban)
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

-- | Field names must match the @name@\/hidden-field attributes of
-- 'Api.View.Common.reconcileForm'. @returnTo@ is absent (so parses to
-- 'Nothing') for the ordinary Accounts-page submission, and
-- @"accounts-strip"@ when submitted from the persistent strip's own
-- reconcile drawer instead (Track UX Step UX-2) — see
-- 'reconcileAccountHandler'\/'renderFragment'.
data ReconcileForm = ReconcileForm
  { statementBalance :: Text
  , returnTo         :: Maybe Text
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
-- folds its own several reads into one read snapshot
-- ('Db.Transaction.loadAccountsSnapshot') on the single 'Db.Handle.DbConn'
-- 'withConnEnv' borrows here.
listAccountsHandler :: AppM (Html ())
listAccountsHandler = withConnEnv (renderFragment Nothing Nothing Nothing Nothing)

-- | Every mutating handler's single entry point (AUDIT-28): routes the
-- mutation's 'Left'\/'Right' outcome into 'renderFragment''s error\/
-- success message slot within one 'withConnEnv' checkout — same shape
-- as 'Api.Transactions.renderOutcome'. Always renders back to
-- @#accounts-content@ (@returnTo = Nothing@) — every non-reconcile
-- mutation here (archive\/unarchive\/IBAN\/new account\/backup) only
-- ever happens from the Accounts page itself, never from the strip.
renderOutcome :: Maybe Text -> Either Text (Maybe Text) -> ConnM (Html ())
renderOutcome hx (Left msg) = renderFragment hx Nothing (Just msg) Nothing
renderOutcome hx (Right successMsg) = renderFragment hx Nothing Nothing successMsg

-- | Like 'renderOutcome', but threading 'ReconcileForm''s own
-- @returnTo@ through — the one mutation here the persistent strip's
-- own inline reconcile drawer can also trigger (Track UX Step UX-2).
renderReconcileOutcome :: Maybe Text -> Maybe Text -> Either Text (Maybe Text) -> ConnM (Html ())
renderReconcileOutcome hx returnToSel (Left msg) = renderFragment hx returnToSel (Just msg) Nothing
renderReconcileOutcome hx returnToSel (Right successMsg) = renderFragment hx returnToSel Nothing successMsg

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
createAccountHandler hx form = runConnMutation (renderOutcome hx) $ do
  ty <- hoistMaybe "Unknown account type." (accountTypeFromText (accountType form))
  _ <- dbE accountErrorText (\conn -> Db.insertAccount conn (name form) ty (fromMaybe "" (accountIban form)))
  pure Nothing

-- | Blocks archiving an account that still has a non-zero balance, or
-- that still has any not-yet-'Reconciled' transaction even at a zero
-- balance (DECISIONS.md §11, AUDIT-04): archiving hides it from every
-- "new entry" picker and permanently hides 'Api.View.Accounts.reconcileCell',
-- so an account with offsetting Uncleared rows (e.g. +€100/-€100) would
-- otherwise lose its only path to ever reconciling those rows.
archiveAccountHandler :: Maybe Text -> AccountId -> AppM (Html ())
archiveAccountHandler hx aid = runConnMutation (renderOutcome hx) $ do
  _ <- dbE accountErrorText (`Db.archiveAccountIfClean` aid)
  pure Nothing

unarchiveAccountHandler :: Maybe Text -> AccountId -> AppM (Html ())
unarchiveAccountHandler hx aid = runConnMutation (renderOutcome hx) $ do
  db (`Db.unarchiveAccount` aid)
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
reconcileAccountHandler hx aid form = runConnMutation (renderReconcileOutcome hx form.returnTo) $ do
  stmt <- hoistMaybe "Invalid statement balance." (parseSignedEuros (statementBalance form))
  accounts <- db Db.listAccounts
  ensure "Unknown account." (any ((== aid) . (.id)) accounts)
  result <- db (\conn -> Db.reconcileAccountIfMatches conn aid stmt)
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
setAccountIbanHandler hx aid form = runConnMutation (renderOutcome hx) $ do
  db (\conn -> Db.setAccountIban conn aid (mkIban (iban form)))
  pure Nothing

-- | Manual, user-triggered backup from the Accounts page (Track B
-- §3.2): a verified, timestamped snapshot alongside the database
-- (@\<dbDir\>\/backups\/bucktracker-*.db@, keeping the newest 20). Takes
-- no path from the request at all — eliminating path traversal by
-- construction, not by validating one. A no-op (DECOUPLE-02) when
-- 'Api.Monad.appCreateBackup' is 'Nothing' — the view itself already
-- hides the "Create Backup" control then, so this is defense in depth
-- against a direct POST. Runs @createBackup@ (which, via
-- 'Db.Backup.mkSerializedBackupAction', borrows its own pool
-- connection internally) *before* 'withConnEnv' borrows this handler's
-- own — Carbon's Level 1 audit flagged the previous ordering, which
-- held two pool connections at once and could starve the 4-connection
-- pool under concurrent requests.
createBackupHandler :: Maybe Text -> AppM (Html ())
createBackupHandler hx = do
  maybeCreateBackup <- askCreateBackup
  result <- liftIO (sequence maybeCreateBackup)
  withConnEnv $ case result of
    Nothing -> renderFragment hx Nothing Nothing Nothing
    Just (Left _) -> renderFragment hx Nothing (Just "Could not create backup.") Nothing
    Just (Right path) ->
      renderFragment hx Nothing Nothing (Just ("Backup created and verified: " <> Text.pack (takeFileName path)))

-- | Every handler renders back through this, on the one checked-out
-- 'Db.Handle.DbConn'. A plain (non-HTMX) request gets a full page
-- back — the progressive-enhancement fallback for when HTMX didn't
-- load — an HTMX request gets just the @#accounts-content@ fragment
-- it's about to swap in (hx-swap="outerHTML"), plus an out-of-band
-- @#accounts-strip@ update; see 'Api.View.Common.pageOrFragmentWithStrip'.
-- When @returnTo@ is @Just "accounts-strip"@ instead (reconciling from
-- the persistent strip's own inline drawer, on some other page
-- entirely — Track UX Step UX-2), the request's own @hx-target@ is
-- @#accounts-strip@ itself, not @#accounts-content@ (which may not
-- even exist in that page's DOM), so the response has to *be* the
-- strip, with any banner rendered *inside* it via
-- 'Api.View.Common.accountsStripAsideWithBanner' (UX2-01) rather than
-- as a sibling the one @\<aside\>@ swap would otherwise leave stacked
-- above it on every subsequent reconcile. One read snapshot per
-- request ('Db.Transaction.loadAccountsSnapshot', Track B §1.4/
-- DECOUPLE-01/MOD-3): @stripItems@ is now computed purely from that
-- same @(accounts, txs)@ via 'Domain.Account.buildAccountsStrip'
-- instead of a second, redundant 'Db.Transaction.loadAccountsStripSnapshot'
-- read against the same connection.
renderFragment :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> ConnM (Html ())
renderFragment hx returnToSel err successMsg = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  canBackUp <- isJust <$> askCreateBackup
  settings <- db Db.getUserSettings
  (accounts, txs) <- db Db.loadAccountsSnapshot
  let stripItems = buildAccountsStrip accounts txs
  pure $ case (hx, returnToSel) of
    (Just "true", Just "accounts-strip") ->
      accountsStripAsideWithBanner False csrf err successMsg stripItems
    _ -> pageOrFragmentWithStrip manifest csrf settings hx "Accounts" stripItems (accountsContent csrf err successMsg canBackUp accounts txs)

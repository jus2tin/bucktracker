-- | Routes and handlers for accounts: keep thin, HTTP translation only
-- (CLAUDE.md "Architecture") — the real logic already lives in
-- 'Db.Account'/'Domain.Account'.
module Api.Accounts
  ( AccountsApi
  , accountsServer
  ) where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Connection)
import GHC.Generics (Generic)
import Lucid
import Lucid.Base (makeAttribute)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Html
  ( ariaLabel_
  , csrfForm_
  , errorBanner
  , hxConfirm_
  , hxPost_
  , hxSwap_
  , hxTarget_
  , pageOrFragment
  , successBanner
  , xData_
  , xModel_
  , xOn_
  , xText_
  )
import Api.Middleware (CsrfToken)
import Api.Monad (AppM, askBackupLock, askCsrfToken, askDbPath, withConn)
import Control.Concurrent.MVar (withMVar)
import Api.Money (centsToEuroText, parseSignedEuros)
import qualified Db.Account as Db
import Db.Backup (createTimestampedBackup)
import qualified Db.Transaction as Db
import Db.Tx (withReadSnapshot)
import Domain.Account (Account, isArchived, normalizeIban)
import Domain.Budget (accountBalance, clearedBalance)
import Domain.Error (DomainError (AccountHasNonZeroBalance, AccountHasUnreconciledTransactions, EmptyName))
import Domain.Transaction (Transaction)
import Domain.Types
  ( AccountId (AccountId)
  , AccountType
  , accountTypeFromText
  , accountTypeToText
  , centsValue
  )
import System.FilePath (takeFileName)
import Web.FormUrlEncoded (FromForm)

type AccountsApi =
  "accounts" :> Get '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> ReqBody '[FormUrlEncoded] NewAccountForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> Capture "id" Int64 :> "archive" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> Capture "id" Int64 :> "unarchive" :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> Capture "id" Int64 :> "reconcile" :> ReqBody '[FormUrlEncoded] ReconcileForm :> Post '[HTML] (Html ())
    :<|> Header "HX-Request" Text :> "accounts" :> Capture "id" Int64 :> "iban" :> ReqBody '[FormUrlEncoded] SetAccountIbanForm :> Post '[HTML] (Html ())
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

createAccountHandler :: Maybe Text -> NewAccountForm -> AppM (Html ())
createAccountHandler hx form = do
  csrf <- askCsrfToken
  withConn $ \conn -> case accountTypeFromText (accountType form) of
    Nothing -> withError conn csrf hx "Unknown account type."
    Just ty -> do
      result <- Db.insertAccount conn (name form) ty (fromMaybe "" (accountIban form))
      case result of
        Left (EmptyName _) -> withError conn csrf hx "Name must not be empty."
        Left _ -> withError conn csrf hx "Could not create account."
        Right _ -> renderFragment conn csrf hx Nothing Nothing

-- | Blocks archiving an account that still has a non-zero balance, or
-- that still has any not-yet-'Reconciled' transaction even at a zero
-- balance (DECISIONS.md §11, AUDIT-04): archiving hides it from every
-- "new entry" picker and permanently hides 'reconcileCell', so an
-- account with offsetting Uncleared rows (e.g. +€100/-€100) would
-- otherwise lose its only path to ever reconciling those rows. A no-op
-- (not an error) on an unknown id, consistent with every other
-- archive/unarchive handler.
archiveAccountHandler :: Maybe Text -> Int64 -> AppM (Html ())
archiveAccountHandler hx rawId = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    let aid = AccountId rawId
    result <- Db.archiveAccountIfClean conn aid
    case result of
      Left AccountHasNonZeroBalance -> withError conn csrf hx "Cannot archive an account with a non-zero balance."
      Left AccountHasUnreconciledTransactions -> withError conn csrf hx "Cannot archive an account with unreconciled transactions."
      Left _ -> withError conn csrf hx "Could not archive account."
      Right () -> renderFragment conn csrf hx Nothing Nothing

unarchiveAccountHandler :: Maybe Text -> Int64 -> AppM (Html ())
unarchiveAccountHandler hx rawId = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    Db.unarchiveAccount conn (AccountId rawId)
    renderFragment conn csrf hx Nothing Nothing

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
-- connection (AUDIT-05): reading 'clearedBalance' and writing
-- 'Db.reconcileAccount' as two separate pool checkouts, as this used to
-- do, left a gap where a concurrently-cleared row could slip in between
-- them and get silently marked Reconciled without ever having been
-- compared against the statement.
reconcileAccountHandler :: Maybe Text -> Int64 -> ReconcileForm -> AppM (Html ())
reconcileAccountHandler hx rawId form = do
  csrf <- askCsrfToken
  withConn $ \conn -> case parseSignedEuros (statementBalance form) of
    Nothing -> withError conn csrf hx "Invalid statement balance."
    Just stmt -> do
      let aid = AccountId rawId
      accounts <- Db.listAccounts conn
      if not (any ((== aid) . (.id)) accounts)
        then withError conn csrf hx "Unknown account."
        else do
          result <- Db.reconcileAccountIfMatches conn aid stmt
          case result of
            Right () -> renderFragment conn csrf hx Nothing (Just "Account reconciled.")
            Left cleared ->
              withError
                conn
                csrf
                hx
                ( "Doesn't match: your cleared transactions add up to "
                    <> centsToEuroText cleared
                    <> ", not "
                    <> centsToEuroText stmt
                    <> ". Nothing was changed — check for a missing, duplicate, or uncleared transaction."
                )

-- | Links (or, on a blank submission, unlinks) an account's IBAN
-- after the fact (Track C §4.1) — a no-op write on an unknown id,
-- consistent with every other per-account handler here.
setAccountIbanHandler :: Maybe Text -> Int64 -> SetAccountIbanForm -> AppM (Html ())
setAccountIbanHandler hx rawId form = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    Db.setAccountIban conn (AccountId rawId) (normalizeIban (iban form))
    renderFragment conn csrf hx Nothing Nothing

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
      Left _ -> withError conn csrf hx "Could not create backup."
      Right path ->
        renderFragment conn csrf hx Nothing (Just ("Backup created and verified: " <> Text.pack (takeFileName path)))

withError :: Connection -> CsrfToken -> Maybe Text -> Text -> IO (Html ())
withError conn csrf hx msg = renderFragment conn csrf hx (Just msg) Nothing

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

accountsContent :: CsrfToken -> Maybe Text -> Maybe Text -> [Account] -> [Transaction] -> Html ()
accountsContent csrf err successMsg accounts txs = div_ [id_ "accounts-content"] $ do
  errorBanner err
  successBanner successMsg
  newAccountForm csrf
  onboardingBanner accounts
  accountsTable csrf accounts txs
  backupButton csrf

-- | Shown instead of a bare, empty table the very first time Bucktracker
-- is opened (Track A Step 6) — a blank table with no accounts and no
-- explanation reads as broken, not as "add your first one here".
onboardingBanner :: [Account] -> Html ()
onboardingBanner [] = p_ "No accounts yet — add your checking account, savings, or cash above to get started."
onboardingBanner _  = mempty

newAccountForm :: CsrfToken -> Html ()
newAccountForm csrf =
  csrfForm_
    csrf
    [method_ "post", action_ "/accounts", hxPost_ "/accounts", hxTarget_ "#accounts-content", hxSwap_ "outerHTML"]
    $ div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "name", placeholder_ "Name"]
      select_ [name_ "accountType"] (mapM_ accountTypeOption [minBound .. maxBound])
      input_ [type_ "text", name_ "accountIban", placeholder_ "IBAN (optional)"]
      button_ [type_ "submit"] "Add"

-- | A single-button form posting to @\/accounts\/backup@ — see
-- 'createBackupHandler'.
backupButton :: CsrfToken -> Html ()
backupButton csrf =
  csrfForm_
    csrf
    [method_ "post", action_ "/accounts/backup", hxPost_ "/accounts/backup", hxTarget_ "#accounts-content", hxSwap_ "outerHTML"]
    (button_ [type_ "submit", class_ "secondary outline"] "Create Backup")

accountTypeOption :: AccountType -> Html ()
accountTypeOption ty = option_ [value_ (accountTypeToText ty)] (toHtml (accountTypeToText ty))

accountsTable :: CsrfToken -> [Account] -> [Transaction] -> Html ()
accountsTable csrf accounts txs =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Accounts table"] $
    table_ $ do
      thead_ $
        tr_ $ do
          th_ "Name"
          th_ "Type"
          th_ [class_ "amount"] "Balance"
          th_ "Status"
          th_ "IBAN"
          th_ ""
          th_ ""
      tbody_ (mapM_ (accountRow csrf txs) accounts)

accountRow :: CsrfToken -> [Transaction] -> Account -> Html ()
accountRow csrf txs acc = tr_ $ do
  td_ (a_ [href_ ("/transactions?account=" <> accountIdText acc.id)] (toHtml acc.name))
  td_ (toHtml (accountTypeToText acc.accountType))
  td_ [class_ "amount"] (toHtml (centsToEuroText (accountBalance acc.id txs)))
  td_ (toHtml (statusText (isArchived acc)))
  td_ (ibanCell csrf acc)
  td_ (archiveToggleButton csrf acc)
  td_ (reconcileCell csrf txs acc)
  where
    statusText archived = if archived then "Archived" else "Active" :: Text

-- | Inline IBAN link\/edit field (Track C §4.1) — a plain text input
-- pre-filled with the account's current IBAN (if any), submitting
-- to 'setAccountIbanHandler' on "Save". No Alpine component needed:
-- there's no live preview math here, just a value to persist, so a
-- bare progressive-enhancement @\<form\>@ is enough.
ibanCell :: CsrfToken -> Account -> Html ()
ibanCell csrf acc =
  let routePath = "/accounts/" <> accountIdText acc.id <> "/iban"
  in csrfForm_
       csrf
       [method_ "post", action_ routePath, hxPost_ routePath, hxTarget_ "#accounts-content", hxSwap_ "outerHTML"]
       $ div_ [class_ "reconcile-inline"] $ do
         input_
           [ type_ "text"
           , name_ "iban"
           , placeholder_ "IBAN"
           , value_ (fromMaybe "" acc.iban)
           ]
         button_ [type_ "submit", class_ "secondary outline btn-sm"] "Save"

-- | One button that flips between "Archive" and "Unarchive" depending
-- on the account's current status (same toggle-label shape as
-- 'Api.Transactions.clearButton') — DECISIONS.md §11's "real unarchive
-- action", plus an @hx-confirm@ prompt before archiving (not before
-- un-archiving, which is always harmless) so one misclick doesn't
-- silently hide an account.
archiveToggleButton :: CsrfToken -> Account -> Html ()
archiveToggleButton csrf acc
  | isArchived acc =
      let routePath = "/accounts/" <> accountIdText acc.id <> "/unarchive"
      in csrfForm_ csrf [method_ "post", action_ routePath] $
           button_
             [type_ "submit", class_ "secondary outline btn-sm", hxPost_ routePath, hxTarget_ "#accounts-content", hxSwap_ "outerHTML"]
             "Unarchive"
  | otherwise =
      let routePath = "/accounts/" <> accountIdText acc.id <> "/archive"
      in csrfForm_ csrf [method_ "post", action_ routePath] $
           button_
             [ type_ "submit"
             , class_ "secondary outline btn-sm"
             , hxPost_ routePath
             , hxTarget_ "#accounts-content"
             , hxSwap_ "outerHTML"
             , hxConfirm_ "Archive this account?"
             ]
             "Archive"

-- | No reconcile control once an account is archived (DECISIONS.md
-- §11) — reconciling only ever matters for an account still receiving
-- new activity, and an archived account's balance is required to
-- already be zero (see 'archiveAccountHandler').
reconcileCell :: CsrfToken -> [Transaction] -> Account -> Html ()
reconcileCell csrf txs acc
  | isArchived acc = mempty
  | otherwise = reconcileForm csrf txs acc

-- | Compares against 'Domain.Budget.clearedBalance' server-side
-- (reconcileAccountHandler) — now signed (an overdrawn checking
-- account or a negative-balance liability can reconcile too, Architect
-- review S-2.2), with a live Alpine @reconcileCalc@ wrapper that shows
-- @Cleared − Statement = Difference@ as the user types, before they
-- even click "Reconcile" — purely a preview; the server-side
-- comparison in 'reconcileAccountHandler' is still what decides
-- whether anything actually gets written.
reconcileForm :: CsrfToken -> [Transaction] -> Account -> Html ()
reconcileForm csrf txs acc =
  let routePath = "/accounts/" <> accountIdText acc.id <> "/reconcile"
      cleared = clearedBalance acc.id txs
  in csrfForm_
       csrf
       [ method_ "post"
       , action_ routePath
       , hxPost_ routePath
       , hxTarget_ "#accounts-content"
       , hxSwap_ "outerHTML"
       , xData_ "reconcileCalc()"
       , dataClearedCents_ (Text.pack (show (centsValue cleared)))
       ]
       $ div_ [class_ "reconcile-inline"] $ do
         input_
           [ type_ "text"
           , name_ "statementBalance"
           , placeholder_ "Statement balance"
           , xModel_ "statementBalance"
           , xOn_ "input" "recalc()"
           ]
         button_ [type_ "submit", class_ "secondary outline btn-sm"] "Reconcile"
         p_ [xText_ "differenceLabel"] ""

-- | @data-cleared-cents@ — the account's current 'clearedBalance', in
-- integer cents, for 'reconcileForm'\'s Alpine component to read
-- without re-deriving it (and without doing its own currency math on
-- anything other than whatever the user is currently typing).
dataClearedCents_ :: Text -> Attribute
dataClearedCents_ = makeAttribute "data-cleared-cents"

accountIdText :: AccountId -> Text
accountIdText (AccountId i) = Text.pack (show i)

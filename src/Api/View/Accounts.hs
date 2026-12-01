-- | Lucid rendering for @\/accounts@ (AUDIT-28), extracted out of
-- 'Api.Accounts' so that module stays HTTP translation only.
module Api.View.Accounts
  ( accountsContent
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import Lucid
import Lucid.Base (makeAttribute)

import Api.Html (csrfForm_, errorBanner, hxPost_, hxSwap_, hxTarget_, successBanner, xData_, xModel_, xOn_, xText_)
import Api.Middleware (CsrfToken)
import Api.Money (centsToEuroText)
import Api.View.Common (accountIdText, archiveToggleButton, tableWrapper)
import Domain.Account (Account, isArchived)
import Domain.Budget (accountBalance, clearedBalance)
import Domain.Transaction (Transaction)
import Domain.Types (AccountType, accountTypeToText, centsValue, ibanToText)

-- | The page\/fragment body for @\/accounts@ — see
-- 'Api.Accounts.renderFragment'. @canBackUp@ (DECOUPLE-02) hides
-- 'backupButton' entirely when 'Api.Monad.appCreateBackup' is
-- 'Nothing' — this backend has no file-level local backup of its own.
accountsContent :: CsrfToken -> Maybe Text -> Maybe Text -> Bool -> [Account] -> [Transaction] -> Html ()
accountsContent csrf err successMsg canBackUp accounts txs = div_ [id_ "accounts-content"] $ do
  errorBanner err
  successBanner successMsg
  newAccountForm csrf
  onboardingBanner accounts
  accountsTable csrf accounts txs
  if canBackUp then backupButton csrf else mempty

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
-- 'Api.Accounts.createBackupHandler'.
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
  tableWrapper "Accounts table" $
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
  td_ (archiveToggleButton csrf ("/accounts/" <> accountIdText acc.id) "#accounts-content" (isArchived acc) "Archive this account?")
  td_ (reconcileCell csrf txs acc)
  where
    statusText archived = if archived then "Archived" else "Active" :: Text

-- | Inline IBAN link\/edit field (Track C §4.1) — a plain text input
-- pre-filled with the account's current IBAN (if any), submitting
-- to 'Api.Accounts.setAccountIbanHandler' on "Save". No Alpine component
-- needed: there's no live preview math here, just a value to persist, so
-- a bare progressive-enhancement @\<form\>@ is enough.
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
           , value_ (maybe "" ibanToText acc.iban)
           ]
         button_ [type_ "submit", class_ "secondary outline btn-sm"] "Save"

-- | No reconcile control once an account is archived (DECISIONS.md
-- §11) — reconciling only ever matters for an account still receiving
-- new activity, and an archived account's balance is required to
-- already be zero (see 'Api.Accounts.archiveAccountHandler').
reconcileCell :: CsrfToken -> [Transaction] -> Account -> Html ()
reconcileCell csrf txs acc
  | isArchived acc = mempty
  | otherwise = reconcileForm csrf txs acc

-- | Compares against 'Domain.Budget.clearedBalance' server-side
-- ('Api.Accounts.reconcileAccountHandler') — now signed (an overdrawn
-- checking account or a negative-balance liability can reconcile too,
-- Architect review S-2.2), with a live Alpine @reconcileCalc@ wrapper
-- that shows @Cleared − Statement = Difference@ as the user types,
-- before they even click "Reconcile" — purely a preview; the
-- server-side comparison in 'Api.Accounts.reconcileAccountHandler' is
-- still what decides whether anything actually gets written.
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

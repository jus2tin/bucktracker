-- | Lucid rendering for @\/accounts@ (AUDIT-28), extracted out of
-- 'Api.Accounts' so that module stays HTTP translation only.
module Api.View.Accounts
  ( accountsContent
  ) where

import Data.Text (Text)
import Lucid
import Lucid.Base (relaxHtmlT)

import Api.Html (errorBanner, hxPostForm_, successBanner)
import Api.Middleware (CsrfToken)
import Api.View.Common (ReturnTarget (ReturnAccountsPage), View, askCsrf, askLocale, askRenderCtx, idKeyText, archiveToggleButton, reconcileForm, runView, tableWrapper)
import Domain.Account (Account, AccountStripItem (..), isArchived)
import Domain.Id (fromListId, lookupId)
import Domain.Settings (NumberLocale, formatMoney)
import Domain.Types (AccountType (CreditCard), Cents, accountTypeToText, ibanToText, zeroCents)

-- | The page\/fragment body for @\/accounts@ — see
-- 'Api.Accounts.renderFragment'. @canBackUp@ (DECOUPLE-02) hides
-- @backupButton@ entirely when 'Api.Monad.appCreateBackup' is
-- 'Nothing' — this backend has no file-level local backup of its own.
-- @stripItems@ are the balances the page's own accounts strip already
-- shows, so the table below never re-sums the ledger (AUDIT-43).
accountsContent :: Maybe Text -> Maybe Text -> Bool -> [Account] -> [AccountStripItem] -> View
accountsContent err successMsg canBackUp accounts stripItems = do
  csrf <- askCsrf
  locale <- askLocale
  div_ [id_ "accounts-content"] $ do
    relaxHtmlT (errorBanner err)
    relaxHtmlT (successBanner successMsg)
    relaxHtmlT (newAccountForm csrf)
    relaxHtmlT (onboardingBanner accounts)
    accountsTable locale csrf accounts stripItems
    if canBackUp then relaxHtmlT (backupButton csrf) else mempty

-- | Shown instead of a bare, empty table the very first time Bucktracker
-- is opened (Track A Step 6) — a blank table with no accounts and no
-- explanation reads as broken, not as "add your first one here".
onboardingBanner :: [Account] -> Html ()
onboardingBanner [] = p_ "No accounts yet — add your checking account, savings, or cash above to get started."
onboardingBanner _  = mempty

newAccountForm :: CsrfToken -> Html ()
newAccountForm csrf =
  div_ [class_ "form-card"] $
    hxPostForm_ csrf "/accounts" "#accounts-content" $
      div_ [class_ "form-grid"] $ do
        input_ [type_ "text", name_ "name", placeholder_ "Name"]
        select_ [name_ "accountType"] (mapM_ accountTypeOption [minBound .. maxBound])
        input_ [type_ "text", name_ "accountIban", placeholder_ "IBAN (optional)"]
        button_ [type_ "submit"] "Add"

-- | A single-button form posting to @\/accounts\/backup@ — see
-- 'Api.Accounts.createBackupHandler'.
backupButton :: CsrfToken -> Html ()
backupButton csrf =
  hxPostForm_ csrf "/accounts/backup" "#accounts-content" (button_ [type_ "submit", class_ "secondary outline"] "Create Backup")

-- | @"Credit Card"@ reads better than the raw @"credit_card"@ form
-- value every other option still falls back to (Step SET-4 §5.1's own
-- acceptance wording) — the @value_@ posted back to
-- 'Api.Accounts.createAccountHandler' is unaffected either way.
accountTypeOption :: AccountType -> Html ()
accountTypeOption ty = option_ [value_ (accountTypeToText ty)] (toHtml (accountTypeLabel ty))

accountTypeLabel :: AccountType -> Text
accountTypeLabel CreditCard = "Credit Card"
accountTypeLabel ty         = accountTypeToText ty

accountsTable :: NumberLocale -> CsrfToken -> [Account] -> [AccountStripItem] -> View
accountsTable locale csrf accounts stripItems = do
  ctx <- askRenderCtx
  relaxHtmlT $
    tableWrapper "Accounts table" $
      table_ $ do
        thead_ (tr_ headerCells)
        tbody_ (runView ctx (mapM_ row accounts))
  where
    headerCells :: Html ()
    headerCells = do
      th_ "Name"
      th_ "Type"
      th_ [class_ "amount"] "Balance"
      th_ "Status"
      th_ "IBAN"
      th_ ""
      th_ ""
    stripById = fromListId [(item.account.id, item) | item <- stripItems]
    -- The strip leaves out exactly one kind of account: an archived one
    -- whose balance is zero.
    row acc = case lookupId acc.id stripById of
      Just item -> accountRow locale csrf item.balance item.clearedBalance acc
      Nothing -> accountRow locale csrf zeroCents zeroCents acc

accountRow :: NumberLocale -> CsrfToken -> Cents -> Cents -> Account -> View
accountRow locale csrf balance cleared acc = tr_ $ do
  relaxHtmlT $ do
    td_ (a_ [href_ ("/transactions?account=" <> idKeyText acc.id)] (toHtml acc.name))
    td_ (toHtml (accountTypeToText acc.accountType))
    td_ [class_ "amount"] (toHtml (formatMoney locale balance))
    td_ (toHtml (statusText (isArchived acc)))
    td_ (ibanCell csrf acc)
  td_ (archiveToggleButton ("/accounts/" <> idKeyText acc.id) "#accounts-content" (isArchived acc) "Archive this account?")
  td_ (reconcileCell cleared acc)
  where
    statusText archived = if archived then "Archived" else "Active" :: Text

-- | Inline IBAN link\/edit field (Track C §4.1) — a plain text input
-- pre-filled with the account's current IBAN (if any), submitting
-- to 'Api.Accounts.setAccountIbanHandler' on "Save". No Alpine component
-- needed: there's no live preview math here, just a value to persist, so
-- a bare progressive-enhancement @\<form\>@ is enough.
ibanCell :: CsrfToken -> Account -> Html ()
ibanCell csrf acc =
  let routePath = "/accounts/" <> idKeyText acc.id <> "/iban"
  in hxPostForm_ csrf routePath "#accounts-content" $
       div_ [class_ "reconcile-inline"] $ do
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
-- already be zero (see 'Api.Accounts.archiveAccountHandler'). Targets
-- @#accounts-content@ with no @returnTo@ (the ordinary Accounts-page
-- submission) — 'Api.View.Common.stripChip' reuses the same
-- 'reconcileForm' targeting @#accounts-strip@ instead, with
-- @returnTo="accounts-strip"@.
reconcileCell :: Cents -> Account -> View
reconcileCell cleared acc
  | isArchived acc = mempty
  | otherwise = reconcileForm "#accounts-content" ReturnAccountsPage cleared acc

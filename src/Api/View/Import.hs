-- | Lucid rendering for @\/import@ (AUDIT-28), extracted out of
-- 'Api.Import' so that module stays HTTP translation only.
module Api.View.Import
  ( wrapPage
  , uploadForm
  , parseErrorMessage
  , previewTable
  ) where

import Control.Monad (when)
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Lucid
import Lucid.Base (makeAttribute)
import Network.Wai (Request, requestHeaders)

import Api.Html (csrfForm_, errorBanner, successBanner, xData_, xOn_)
import Api.Middleware (CsrfToken)
import Api.Money (centsToEuroText)
import Api.Monad (AppEnv (appCsrfToken))
import Api.View.Common (accountsStripAside, pageWithStrip, tableWrapper)
import Db.Transaction (AccountStripItem)
import Domain.Account (Account, isArchived, isOnBudget, sameBudgetStatus)
import Domain.Category (Category)
import Domain.Import
  ( DuplicateStatus (..)
  , ImportParseError (..)
  , ImportedRow (..)
  , normalizeAccountId
  )
import Domain.Types
  ( AccountId (AccountId)
  , CategoryId (CategoryId)
  , ImportHash (ImportHash)
  , TransactionId (TransactionId)
  , ibanToText
  , zeroCents
  )

-- | Wraps @content@ as a full page (a plain, non-HTMX request — the
-- progressive-enhancement fallback for when HTMX didn't load) or as a
-- bare @#import-content@ fragment plus an out-of-band @#accounts-strip@
-- update (an HTMX request) — see 'Api.View.Common.pageOrFragmentWithStrip';
-- this module's own is hand-rolled rather than reusing that helper
-- because @\/import@ is a raw WAI 'Network.Wai.Application', not a
-- typed Servant handler with an @HX-Request@ 'Servant.Header'. @cta@
-- (Track UX Step UX-3) is the Payday Allocation CTA banner — empty for
-- every call but 'Api.Import.handleCommit''s own success path, see
-- 'Api.View.Common.paydayCtaIfPositive'.
wrapPage :: AppEnv -> Request -> [AccountStripItem] -> Html () -> Maybe Text -> Maybe Text -> Html () -> Html ()
wrapPage env req stripItems cta err successMsg content
  | isHxRequest req = fragment <> accountsStripAside True (appCsrfToken env) stripItems
  | otherwise = pageWithStrip (appCsrfToken env) "Import" stripItems fragment
  where
    fragment = div_ [id_ "import-content"] $ do
      errorBanner err
      successBanner successMsg
      cta
      content

isHxRequest :: Request -> Bool
isHxRequest req = lookup "HX-Request" (requestHeaders req) == Just "true"

-- | Only active (non-archived) accounts are offered as an import
-- target (AUDIT-10) — an archived account is meant to be a dead end
-- for new activity, same as it already is for new transactions\/
-- assignments elsewhere.
uploadForm :: CsrfToken -> [Account] -> Maybe ImportParseError -> Html ()
uploadForm csrf accounts parseErr = do
  maybe mempty (errorBanner . Just . parseErrorMessage) parseErr
  csrfForm_
    csrf
    [method_ "post", action_ "/import/preview", enctype_ "multipart/form-data"]
    $ div_ [class_ "form-grid"] $ do
      select_ [name_ "targetAccountId"] (mapM_ accountOption (filter (not . isArchived) accounts))
      input_ [type_ "file", name_ "statementFile", accept_ ".xml,.tab,.txt"]
      button_ [type_ "submit"] "Preview import"
  where
    accountOption :: Account -> Html ()
    accountOption acc = option_ [value_ (idText acc.id)] (toHtml acc.name)

parseErrorMessage :: ImportParseError -> Text
parseErrorMessage err = case err of
  UnsupportedCurrency ccy -> "This statement uses currency " <> ccy <> ", not EUR."
  MalformedXml msg -> "Could not read this CAMT.053 file: " <> msg
  MissingAccountId -> "Could not find an account/IBAN identifier in this statement."
  InvalidTabColumnCount lineNum n ->
    "Line " <> Text.pack (show lineNum) <> " has " <> Text.pack (show n) <> " columns, expected 8."
  InconsistentRowBalances lineNum ->
    "Line " <> Text.pack (show lineNum) <> "'s running balance doesn't add up — this file may be corrupted."
  InvalidTabDate lineNum field' -> "Line " <> Text.pack (show lineNum) <> " has an invalid date: " <> field'
  InvalidTabAmount lineNum field' -> "Line " <> Text.pack (show lineNum) <> " has an invalid amount: " <> field'
  EmptyStatement -> "This file has no transaction rows to import."

previewTable :: CsrfToken -> Account -> [Account] -> [Category] -> [(ImportedRow, DuplicateStatus)] -> Html ()
previewTable csrf targetAccount otherAccounts categories classified =
  csrfForm_ csrf [method_ "post", action_ "/import/commit", xData_ "importPreview()"] $ do
    input_ [type_ "hidden", name_ "targetAccountId", value_ (idText targetAccount.id)]
    input_ [type_ "hidden", name_ "rowCount", value_ (Text.pack (show (length submittable)))]
    tableWrapper "Import preview" $
      table_ $ do
        thead_ $
          tr_ $ do
            th_ ""
            th_ "Date"
            th_ [class_ "amount"] "Amount"
            th_ "Payee"
            th_ "Action"
        tbody_ $ do
          mapM_ (duplicateRow . fst) duplicates
          mapM_ (uncurry previewRow) (zip [0 ..] submittable)
    button_ [type_ "submit"] "Import selected rows"
  where
    (duplicates, submittable) = (filter isExactDuplicate classified, filter (not . isExactDuplicate) classified)
    isExactDuplicate (_, status) = status == ExactDuplicate

    duplicateRow :: ImportedRow -> Html ()
    duplicateRow row = tr_ [class_ "import-row-duplicate"] $ do
      td_ ""
      td_ (toHtml (show row.bookingDate))
      td_ [class_ "amount"] (toHtml (centsToEuroText row.amount))
      td_ (toHtml row.suggestedPayee)
      td_ "Already imported — skipped"

    previewRow :: Int -> (ImportedRow, DuplicateStatus) -> Html ()
    previewRow i (row, status) = tr_ $ do
      td_ (input_ ([type_ "checkbox", name_ (fieldName i "selected"), value_ "on"] ++ [checked_ | isNewEntry status]))
      td_ (hiddenAnd (fieldName i "date") (Text.pack (show row.bookingDate)) (toHtml (show row.bookingDate)))
      td_ [class_ "amount"] (hiddenAnd (fieldName i "amount") (centsToEuroText row.amount) (toHtml (centsToEuroText row.amount)))
      td_ (hiddenAnd (fieldName i "payee") row.suggestedPayee (toHtml row.suggestedPayee))
      td_ $ do
        input_ [type_ "hidden", name_ (fieldName i "hash"), value_ (hashText row.importHash)]
        input_ [type_ "hidden", name_ (fieldName i "existingId"), value_ (existingIdText status)]
        if isOnBudget targetAccount
          then actionSelect i row
          else input_ [type_ "hidden", name_ (fieldName i "action"), value_ "inflow"]
        possibleDuplicateNote status

    isNewEntry :: DuplicateStatus -> Bool
    isNewEntry NewEntry = True
    isNewEntry _ = False

    existingIdText :: DuplicateStatus -> Text
    existingIdText (PossibleDuplicate (TransactionId tid) _ _) = Text.pack (show tid)
    existingIdText _ = ""

    possibleDuplicateNote :: DuplicateStatus -> Html ()
    possibleDuplicateNote (PossibleDuplicate _ day payee) =
      p_ ("Matches existing " <> toHtml payee <> " on " <> toHtml (show day))
    possibleDuplicateNote _ = mempty

    -- | AUDIT-13: at most one @\<option\>@ ever carries @selected=""@
    -- — the matched transfer target, the "Inflow" option, or (when
    -- neither applies and the amount is negative) a disabled
    -- placeholder forcing an explicit category choice. Categories
    -- themselves are never auto-selected, so @mapM_ categoryOption@
    -- below can never add a second @selected@ to the same @\<select\>@.
    actionSelect :: Int -> ImportedRow -> Html ()
    actionSelect i row = select_ [name_ (fieldName i "action"), dataPayee_ row.suggestedPayee, xOn_ "change" "applyToSamePayee($event)"] $ do
      case matchingAccount row of
        Just other ->
          option_ [value_ ("transfer:" <> idText other.id), selected_ ""] (toHtml ("Transfer -> " <> other.name))
        Nothing -> mempty
      let noTransferMatch = isNothing (matchingAccount row)
      if row.amount > zeroCents
        then option_ (value_ "inflow" : [selected_ "" | noTransferMatch]) "Inflow (Ready to Assign)"
        else mempty
      when (noTransferMatch && row.amount <= zeroCents) $
        option_ [value_ "", selected_ "", disabled_ ""] "-- Choose a category --"
      mapM_ categoryOption categories

    categoryOption :: Category -> Html ()
    categoryOption cat = option_ [value_ ("category:" <> categoryIdText cat.id)] (toHtml cat.name)

    -- | AUDIT-14: a counterparty-IBAN match only pre-selects
    -- "Transfer -> ..." when the other account is genuinely a usable
    -- transfer target — not @targetAccount@ itself, not archived, and
    -- the same on-budget\/tracking status (the same rule
    -- 'Db.Transaction.insertTransfer' enforces at write time, checked
    -- here too so the UI never pre-selects something commit would
    -- just as silently reject).
    matchingAccount :: ImportedRow -> Maybe Account
    matchingAccount row = do
      iban <- row.counterpartyIban
      let normalized = normalizeAccountId iban
      find
        (\acc -> fmap ibanToText acc.iban == Just normalized && acc.id /= targetAccount.id && not (isArchived acc) && sameBudgetStatus acc targetAccount)
        otherAccounts

    hiddenAnd :: Text -> Text -> Html () -> Html ()
    hiddenAnd fieldNm val displayed = do
      input_ [type_ "hidden", name_ fieldNm, value_ val]
      displayed

    fieldName :: Int -> Text -> Text
    fieldName i suffix = "row" <> Text.pack (show i) <> "_" <> suffix

hashText :: ImportHash -> Text
hashText (ImportHash t) = t

-- | @data-payee@ — the raw payee text the Alpine @applyToSamePayee@
-- component (@static\/app.js@) reads off the changed @\<select\>@ to
-- find every *other* row's select sharing the same payee, so it never
-- needs a dynamically interpolated @x-on@ expression (DECISIONS.md
-- §12; AUDIT-06.1-style).
dataPayee_ :: Text -> Attribute
dataPayee_ = makeAttribute "data-payee"

idText :: AccountId -> Text
idText (AccountId i) = Text.pack (show i)

categoryIdText :: CategoryId -> Text
categoryIdText (CategoryId i) = Text.pack (show i)

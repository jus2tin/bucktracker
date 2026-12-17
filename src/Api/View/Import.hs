-- | Lucid rendering for @\/import@ (AUDIT-28), extracted out of
-- 'Api.Import' so that module stays HTTP translation only.
module Api.View.Import
  ( wrapPage
  , uploadForm
  , parseErrorMessage
  , previewTable
  , payeeRulesSection
  ) where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.List (find, partition, sortOn)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Lucid
import Lucid.Base (makeAttribute)

import Api.Assets (AssetManifest)
import Api.Html (ariaLabel_, csrfForm_, errorBanner, successBanner, xData_, xOn_)
import Api.Middleware (CsrfToken)
import Domain.Money (centsToEuroText)
import Api.View.Common (pageOrFragmentWithStrip, renderTargetFromHx, tableWrapper)
import Db.Transaction (AccountStripItem)
import Domain.Account (Account, isArchived, isOnBudget, sameBudgetStatus)
import Domain.Category (Category)
import Domain.Settings (NumberLocale, UserSettings, formatMoney)
import Domain.Import
  ( DuplicateStatus (..)
  , ImportParseError (..)
  , ImportedRow (..)
  , normalizeAccountId
  )
import Domain.Import.Rules
  ( PayeeMatchMode (..)
  , PayeeRule
  , PayeeRuleAction (..)
  , isArchivedPayeeRule
  )
import Domain.Types
  ( AccountId (AccountId)
  , CategoryId (CategoryId)
  , ImportHash (ImportHash)
  , PayeeRuleId (PayeeRuleId)
  , TransactionId (TransactionId)
  , ibanToText
  , zeroCents
  )

-- | Wraps @content@ as a full page (a plain, non-HTMX request — the
-- progressive-enhancement fallback for when HTMX didn't load) or as a
-- bare @#import-content@ fragment plus an out-of-band @#accounts-strip@
-- update (an HTMX request) — see 'Api.View.Common.pageOrFragmentWithStrip',
-- which this now shares with every other page (MOD-3b; @\/import@ used
-- to be a raw WAI 'Network.Wai.Application' with no typed @HX-Request@
-- 'Servant.Header' of its own to hand that helper). @cta@ (Track UX Step
-- UX-3) is the Payday Allocation CTA banner — empty for every call but
-- 'Api.Import.handleCommit''s own success path, see
-- 'Api.View.Common.paydayCtaIfPositive'.
wrapPage :: AssetManifest -> CsrfToken -> UserSettings -> Maybe Text -> [AccountStripItem] -> Html () -> Maybe Text -> Maybe Text -> Html () -> Html ()
wrapPage manifest csrf settings hx stripItems cta err successMsg content =
  pageOrFragmentWithStrip manifest csrf settings (renderTargetFromHx hx) "Import" stripItems fragment
  where
    fragment = div_ [id_ "import-content"] $ do
      errorBanner err
      successBanner successMsg
      cta
      content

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
      input_ [type_ "file", name_ "statementFile", accept_ ".xml,.tab,.txt,.csv"]
      csvFormatFieldset
      button_ [type_ "submit"] "Preview import"
  where
    accountOption :: Account -> Html ()
    accountOption acc = option_ [value_ (idText acc.id)] (toHtml acc.name)

-- | Track G Step G-4's CSV format selector — only consulted (by
-- "Api.Import"'s own @lookupParam \"csvFormat\"@) when the uploaded
-- file is actually a @.csv@; a CAMT.053\/@.TAB@ upload ignores this
-- field entirely, auto-detected exactly as before. "Auto-detect" lets
-- "Domain.Import.Csv.detectCsvPreset" pick between the two built-in
-- presets by header name; the other two force one preset explicitly,
-- for a file whose own header row happens not to match either
-- synonym list.
csvFormatFieldset :: Html ()
csvFormatFieldset =
  fieldset_ $ do
    legend_ "CSV format (only used for a .csv upload)"
    csvFormatRadio "" "Auto-detect" True
    csvFormatRadio "generic" "Generic CSV" False
    csvFormatRadio "ynab" "YNAB Register CSV" False
  where
    csvFormatRadio :: Text -> Text -> Bool -> Html ()
    csvFormatRadio val label isDefault =
      label_ $ do
        input_ ([type_ "radio", name_ "csvFormat", value_ val] ++ [checked_ | isDefault])
        toHtml (" " <> label)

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
  UnrecognizedCsvHeaders -> "Could not recognize this CSV file's columns as either the Generic CSV or YNAB Register CSV format."
  InvalidCsvRow lineNum reason -> "Row " <> Text.pack (show lineNum) <> " of this CSV file is invalid: " <> reason

-- | What one preview row's @\<select\>@ marks @selected=""@ on — see
-- 'previewTable''s own @rowSelection@ for how this is decided.
data RowSelection = SelTransfer Account | SelInflow | SelCategory CategoryId
  deriving stock (Eq)

-- | @payeeDefault@ (Track G Step G-2): the active, non-archived-target
-- payee rule's action matched against a row's own 'suggestedPayee', if
-- any — computed once by "Api.Import" via
-- 'Domain.Import.Rules.findMatchingRule' over the active rule list, and
-- threaded through purely from here so this module never needs to know
-- about 'Domain.Import.Rules.PayeeRule' lookups itself.
previewTable :: NumberLocale -> CsrfToken -> Account -> [Account] -> [Category] -> (Text -> Maybe PayeeRuleAction) -> [(ImportedRow, DuplicateStatus)] -> Html ()
previewTable locale csrf targetAccount otherAccounts categories payeeDefault classified =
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
            th_ "Save rule?"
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
      td_ [class_ "amount"] (toHtml (formatMoney locale row.amount))
      td_ (toHtml row.suggestedPayee)
      td_ "Already imported — skipped"
      td_ ""

    previewRow :: Int -> (ImportedRow, DuplicateStatus) -> Html ()
    previewRow i (row, status) = tr_ $ do
      td_ (input_ ([type_ "checkbox", name_ (fieldName i "selected"), value_ "on"] ++ [checked_ | isNewEntry status]))
      td_ (hiddenAnd (fieldName i "date") (Text.pack (show row.bookingDate)) (toHtml (show row.bookingDate)))
      td_ [class_ "amount"] (hiddenAnd (fieldName i "amount") (centsToEuroText row.amount) (toHtml (formatMoney locale row.amount)))
      td_ (hiddenAnd (fieldName i "payee") row.suggestedPayee (toHtml row.suggestedPayee))
      td_ $ do
        input_ [type_ "hidden", name_ (fieldName i "hash"), value_ (hashText row.importHash)]
        input_ [type_ "hidden", name_ (fieldName i "existingId"), value_ (existingIdText status)]
        if isOnBudget targetAccount
          then actionSelect i row
          else input_ [type_ "hidden", name_ (fieldName i "action"), value_ "inflow"]
        possibleDuplicateNote status
      td_ (input_ [type_ "checkbox", name_ (fieldName i "saveRule"), value_ "on"])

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

    -- | What this row's @\<select\>@ should mark @selected=""@, in
    -- priority order (Track G Step G-2 §3.2: a matched payee rule is
    -- only ever a *default pre-selection*, and never overrides an
    -- AUDIT-14 IBAN internal-transfer match):
    --
    -- 1. The IBAN-matched transfer target ('matchingAccount'), if any.
    -- 2. A matched payee rule's own action — only when it's actually
    --    usable here: its category is among the active ones offered
    --    (@categories@), its 'ActionInflow' only when "Inflow" is even
    --    an offered option (@row.amount > zeroCents@), or its transfer
    --    target is a genuinely valid one (not archived, not this same
    --    account, matching budget status — the exact same rule
    --    'matchingAccount' itself already enforces).
    -- 3. The pre-existing fallback: "Inflow" when positive, otherwise
    --    nothing (the disabled placeholder renders instead).
    --
    -- Always at most one of the three 'Html' branches in 'actionSelect'
    -- actually renders a @selected=""@ option (AUDIT-13): 'rowSelection'
    -- is one 'Maybe' value, and every branch checks it, never
    -- independently.
    rowSelection :: ImportedRow -> Maybe RowSelection
    rowSelection row =
      (SelTransfer <$> matchingAccount row)
        <|> ruleSelection row
        <|> (if row.amount > zeroCents then Just SelInflow else Nothing)

    ruleSelection :: ImportedRow -> Maybe RowSelection
    ruleSelection row
      | isJust (matchingAccount row) = Nothing
      | otherwise = case payeeDefault row.suggestedPayee of
          Just (ActionCategory cid) | any ((== cid) . (.id)) categories -> Just (SelCategory cid)
          Just ActionInflow | row.amount > zeroCents -> Just SelInflow
          Just (ActionTransfer aid) -> SelTransfer <$> validTransferTarget aid
          _ -> Nothing

    validTransferTarget :: AccountId -> Maybe Account
    validTransferTarget aid =
      find
        (\acc -> acc.id == aid && acc.id /= targetAccount.id && not (isArchived acc) && sameBudgetStatus acc targetAccount)
        otherAccounts

    -- | AUDIT-13: at most one @\<option\>@ ever carries @selected=""@.
    actionSelect :: Int -> ImportedRow -> Html ()
    actionSelect i row = select_ [name_ (fieldName i "action"), dataPayee_ row.suggestedPayee, xOn_ "change" "applyToSamePayee($event)"] $ do
      let selection = rowSelection row
      case selection of
        Just (SelTransfer other) ->
          option_ [value_ ("transfer:" <> idText other.id), selected_ ""] (toHtml ("Transfer -> " <> other.name))
        _ -> mempty
      when (row.amount > zeroCents) $
        option_ (value_ "inflow" : [selected_ "" | selection == Just SelInflow]) "Inflow (Ready to Assign)"
      when (isNothing selection) $
        option_ [value_ "", selected_ "", disabled_ ""] "-- Choose a category --"
      mapM_ (categoryOption selection) categories

    categoryOption :: Maybe RowSelection -> Category -> Html ()
    categoryOption selection cat =
      option_ (value_ ("category:" <> categoryIdText cat.id) : [selected_ "" | selection == Just (SelCategory cat.id)]) (toHtml cat.name)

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

payeeRuleIdText :: PayeeRuleId -> Text
payeeRuleIdText (PayeeRuleId i) = Text.pack (show i)

matchModeText :: PayeeMatchMode -> Text
matchModeText MatchContains = "Contains"
matchModeText MatchExact = "Exact"
matchModeText MatchPrefix = "Prefix"

-- | A short, human-readable summary of what a rule does — "Category:
-- Groceries", "Inflow (Ready to Assign)", or "Transfer -> Savings" (or
-- "(unknown)" for a target that's since disappeared entirely, which
-- 'Db.PayeeRule''s own re-validation on the way out of storage should
-- already make unreachable for anything but a hand-edited database).
ruleActionText :: [Category] -> [Account] -> PayeeRuleAction -> Text
ruleActionText categories _ (ActionCategory cid) =
  "Category: " <> maybe "(unknown)" (.name) (find ((== cid) . (.id)) categories)
ruleActionText _ _ ActionInflow = "Inflow (Ready to Assign)"
ruleActionText _ accounts (ActionTransfer aid) =
  "Transfer -> " <> maybe "(unknown)" (.name) (find ((== aid) . (.id)) accounts)

-- | Track G Step G-2's rule-management section on @\/import@: every
-- active rule (lowest priority number first, matching
-- 'Domain.Import.Rules.findMatchingRule''s own precedence order), plus
-- a collapsible archived section — mirrors
-- 'Api.View.Recurring.archivedSection''s own "only shown when
-- non-empty" convention.
payeeRulesSection :: CsrfToken -> [Category] -> [Account] -> [PayeeRule] -> Html ()
payeeRulesSection csrf categories accounts rules =
  div_ [id_ "payee-rules"] $
    tableWrapper "Payee rules" $ do
      table_ $ do
        thead_ $
          tr_ $ do
            th_ "Pattern"
            th_ "Match"
            th_ "Action"
            th_ [class_ "amount"] "Priority"
            th_ "Actions"
        tbody_ (mapM_ (activeRuleRow csrf categories accounts) activeRules)
      archivedPayeeRulesSection csrf categories accounts archivedRules
  where
    (archivedRules, activeRules) = partition isArchivedPayeeRule (sortOn (.priority) rules)

activeRuleRow :: CsrfToken -> [Category] -> [Account] -> PayeeRule -> Html ()
activeRuleRow csrf categories accounts rule = tr_ $ do
  td_ (toHtml rule.rulePattern)
  td_ (toHtml (matchModeText rule.matchMode))
  td_ (toHtml (ruleActionText categories accounts rule.action))
  td_ [class_ "amount"] (toHtml (Text.pack (show rule.priority)))
  td_ (div_ [class_ "row-actions"] (payeeRuleToggleForm csrf rule >> payeeRuleDeleteForm csrf rule))

archivedPayeeRulesSection :: CsrfToken -> [Category] -> [Account] -> [PayeeRule] -> Html ()
archivedPayeeRulesSection _ _ _ [] = mempty
archivedPayeeRulesSection csrf categories accounts archived =
  details_ [] $ do
    summary_ [role_ "button", class_ "outline secondary"] "Archived payee rules"
    div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Archived payee rules"] $
      table_ $ do
        thead_ $
          tr_ $ do
            th_ "Pattern"
            th_ "Match"
            th_ "Action"
            th_ "Actions"
        tbody_ (mapM_ (archivedRuleRow csrf categories accounts) archived)

archivedRuleRow :: CsrfToken -> [Category] -> [Account] -> PayeeRule -> Html ()
archivedRuleRow csrf categories accounts rule = tr_ $ do
  td_ (toHtml rule.rulePattern)
  td_ (toHtml (matchModeText rule.matchMode))
  td_ (toHtml (ruleActionText categories accounts rule.action))
  td_ (div_ [class_ "row-actions"] (payeeRuleToggleForm csrf rule >> payeeRuleDeleteForm csrf rule))

payeeRuleToggleForm :: CsrfToken -> PayeeRule -> Html ()
payeeRuleToggleForm csrf rule
  | isArchivedPayeeRule rule =
      csrfForm_ csrf [method_ "post", action_ (payeeRulePath rule "unarchive")] $
        button_ [type_ "submit", class_ "secondary outline btn-sm"] "Unarchive"
  | otherwise =
      csrfForm_ csrf [method_ "post", action_ (payeeRulePath rule "archive")] $
        button_ [type_ "submit", class_ "secondary outline btn-sm"] "Archive"

payeeRuleDeleteForm :: CsrfToken -> PayeeRule -> Html ()
payeeRuleDeleteForm csrf rule =
  csrfForm_ csrf [method_ "post", action_ (payeeRulePath rule "delete")] $
    button_ [type_ "submit", class_ "secondary outline btn-sm"] "Delete"

payeeRulePath :: PayeeRule -> Text -> Text
payeeRulePath rule suffix = "/import/rules/" <> payeeRuleIdText rule.id <> "/" <> suffix

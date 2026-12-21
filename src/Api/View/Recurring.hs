-- | Lucid rendering for @\/recurring@ (AUDIT-28), extracted out of
-- 'Api.Recurring' so that module stays HTTP translation only.
--
-- Status-code convention for anything rendered here (Track E spec
-- §5.3, see also 'Api.Recurring'\'s own module header): every mutation
-- on this page is a real Post\/Redirect\/Get, never an HTMX fragment
-- swap, so a re-render of this content after a failed mutation always
-- comes back under a real @400@\/@404@ 'Servant.ServerError' (see
-- 'Api.Recurring.htmlError'), carrying an 'Api.Html.errorBanner' — there is no
-- @200@-with-inline-error-banner HTMX path on this page the way there
-- is on 'Api.Accounts'\/'Api.Budget'\/'Api.Categories'\/'Api.Transactions'.
module Api.View.Recurring
  ( recurringContent
  ) where

import Control.Monad (unless)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Lucid
import Lucid.Base (relaxHtmlT)

import Api.Html (ariaLabel_, csrfForm_, errorBanner, successBanner)
import Api.Middleware (CsrfToken)
import Domain.Money (centsToEuroText)
import Api.View.Common (View, askCsrf, askLocale, idKeyText, categoryNameMap, kpiCard, lookupNameOrDash, monthNav)
import Domain.Settings (NumberLocale, formatMoney)
import Domain.Category (Category, isArchivedCategory)
import Domain.Recurring
  ( RecurringMonthSummary (..)
  , RecurringRule
  , RecurringRuleView (..)
  , RecurringSchedule (..)
  , RecurringStatus (StatusDue, StatusFunded, StatusPaid)
  , isArchivedRecurringRule
  , scheduleAnchorMonth
  , scheduleCadence
  )
import Domain.Types
  ( CategoryId
  , RecurringCadence (CadenceAnnual, CadenceMonthly, CadenceQuarterly)
  , YearMonth
  , cadenceToText
  , dayOfMonthToInt
  , monthOfYearToInt
  , positiveCentsToCents
  , yearMonthToText
  )

-- | The page body for @\/recurring@ — see 'Api.Recurring.renderPage'
-- (always a full page on this one page, never an HTMX fragment — see
-- the module header).
recurringContent
  :: YearMonth -> Maybe Int -> Maybe Text -> [Category] -> RecurringMonthSummary -> [RecurringRule]
  -> View
recurringContent ym fundedParam err categories rms archivedRules = do
  csrf <- askCsrf
  locale <- askLocale
  relaxHtmlT $
    div_ [id_ "recurring-content"] $ do
      errorBanner err
      fundedBanner ym fundedParam
      monthNav "/recurring" ym
      kpiCards locale rms
      fundingToolbar csrf ym
      newRuleForm csrf categories
      h2_ "Fixed Obligations"
      rulesTable locale csrf categories rms.fixedRules
      h2_ "Discretionary Subscriptions"
      rulesTable locale csrf categories rms.discretionaryRules
      archivedSection locale csrf categories archivedRules

-- | The one-click funding forms' own success message, read back off
-- @?funded=N@ after their Post\/Redirect\/Get (see
-- 'Api.Recurring.fundRecurringHandler') — @N@ is always
-- non-negative when the app itself sets it (a count of categories
-- funded), but a crafted @?funded=-1@ is still a perfectly valid
-- 'Servant.QueryParam' parse, so a negative value renders nothing
-- rather than a nonsensical "Funded -1 categories" banner.
fundedBanner :: YearMonth -> Maybe Int -> Html ()
fundedBanner _ Nothing = mempty
fundedBanner ym (Just n)
  | n < 0 = mempty
  | n > 0 = successBanner (Just ("Funded " <> Text.pack (show n) <> " categories for " <> yearMonthToText ym <> "."))
  | otherwise = successBanner (Just ("All recurring categories already funded for " <> yearMonthToText ym <> "."))

kpiCards :: NumberLocale -> RecurringMonthSummary -> Html ()
kpiCards locale rms = div_ [class_ "kpi-grid"] $ do
  kpiCard "Fixed Obligations / mo" (formatMoney locale rms.fixedBaseline)
  kpiCard "Discretionary / mo" (formatMoney locale rms.discretionaryBaseline)
  kpiCard "Combined Recurring / mo" (formatMoney locale rms.combinedBaseline)
  kpiCard ("Remaining Unfunded (" <> yearMonthToText rms.month <> ")") (formatMoney locale rms.remainingUnfunded)

-- | Two separate one-click funding forms, both carrying the viewed
-- month forward as a hidden field — see
-- 'Api.Recurring.fundRecurringHandler'.
fundingToolbar :: CsrfToken -> YearMonth -> Html ()
fundingToolbar csrf ym = div_ [class_ "entry-toolbar"] $ do
  fundForm "fixed" "Fund Fixed Obligations"
  fundForm "all" "Fund All Recurring"
  where
    fundForm :: Text -> Text -> Html ()
    fundForm modeValue label =
      csrfForm_ csrf [method_ "post", action_ "/recurring/fund"] $ do
        input_ [type_ "hidden", name_ "frfMonth", value_ (yearMonthToText ym)]
        input_ [type_ "hidden", name_ "frfMode", value_ modeValue]
        button_ [type_ "submit"] (toHtml label)

newRuleForm :: CsrfToken -> [Category] -> Html ()
newRuleForm csrf categories =
  div_ [class_ "form-card"] $
    csrfForm_ csrf [method_ "post", action_ "/recurring"] $
      div_ [class_ "form-grid"] $ do
        input_ [type_ "text", name_ "name", placeholder_ "Name (e.g. Netflix)"]
        input_ [type_ "text", name_ "rfPayeeMatch", placeholder_ "Payee match (optional, defaults to name)"]
        select_ [name_ "rfCategoryId"] (mapM_ categoryOption (activeCategories categories))
        input_ [type_ "text", name_ "rfAmount", placeholder_ "Cycle amount (EUR)"]
        cadenceSelect Nothing
        input_ [type_ "text", name_ "rfExpectedDay", placeholder_ "Expected day (1-31)"]
        input_ [type_ "text", name_ "rfAnchorMonth", placeholder_ "Anchor month (1-12, quarterly/annual only)"]
        fixedCheckbox False
        button_ [type_ "submit"] "Add rule"

activeCategories :: [Category] -> [Category]
activeCategories = filter (not . isArchivedCategory)

categoryOption :: Category -> Html ()
categoryOption cat = option_ [value_ (idKeyText cat.id)] (toHtml cat.name)

-- | Categories offered in 'editRuleForm'’s picker: active categories,
-- plus — same reasoning as 'Api.View.Transactions.Forms.categoryChoices'
-- — @selected@ itself, even if it's since been archived, so the
-- @\<select\>@ never loses its currently-targeted category and
-- silently reassigns the rule to whatever's first in the list the next
-- time any *other* field on it is saved.
categoryChoicesFor :: CategoryId -> [Category] -> [Category]
categoryChoicesFor selected categories = eligible ++ extra
  where
    eligible = activeCategories categories
    extra = case find ((== selected) . (.id)) categories of
      Just cat | cat.id `notElem` map (.id) eligible -> [cat]
      _ -> []

-- | @selected@ pre-selects an option — used by 'editRuleForm' to show
-- the rule's current category. An archived category stays labelled as
-- such, since 'categoryChoicesFor' can surface one here that's no
-- longer offered to a *new* rule at all — matching
-- 'Api.View.Transactions.Forms.accountOption'\/'categoryOption'.
categoryOptionSelected :: CategoryId -> Category -> Html ()
categoryOptionSelected selectedCid cat =
  option_ (value_ (idKeyText cat.id) : [selected_ "" | cat.id == selectedCid]) (toHtml label)
  where
    label = cat.name <> (if isArchivedCategory cat then " (archived)" else "")

cadenceSelect :: Maybe RecurringCadence -> Html ()
cadenceSelect selected =
  select_ [name_ "rfCadence"] $ mapM_ cadenceOption [CadenceMonthly, CadenceQuarterly, CadenceAnnual]
  where
    cadenceOption :: RecurringCadence -> Html ()
    cadenceOption c =
      option_ (value_ (cadenceToText c) : [selected_ "" | selected == Just c]) (toHtml (cadenceToText c))

fixedCheckbox :: Bool -> Html ()
fixedCheckbox isFixed =
  label_ $ do
    input_ (type_ "checkbox" : name_ "rfIsFixed" : value_ "true" : [checked_ | isFixed])
    " Fixed obligation"

rulesTable :: NumberLocale -> CsrfToken -> [Category] -> [RecurringRuleView] -> Html ()
rulesTable _ _ _ [] = p_ "None yet."
rulesTable locale csrf categories views =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Recurring rules"] $
    table_ $ do
      thead_ $
        tr_ $ do
          th_ "Name"
          th_ "Category"
          th_ "Cadence"
          th_ [class_ "amount"] "Cycle Amount"
          th_ [class_ "amount"] "Monthly Accrual"
          th_ "Status"
          th_ "Actions"
      tbody_ (mapM_ (ruleRow locale csrf catMap categories) views)
  where
    catMap = categoryNameMap categories

ruleRow :: NumberLocale -> CsrfToken -> Map CategoryId Text -> [Category] -> RecurringRuleView -> Html ()
ruleRow locale csrf catMap categories view = tr_ $ do
  td_ $ do
    toHtml rule.name
    unless (rule.payeeMatch == rule.name) $
      div_ [class_ "rule-payee-subtitle"] (toHtml rule.payeeMatch)
  td_ (toHtml (lookupNameOrDash catMap rule.categoryId))
  td_ (toHtml (cadenceText rule))
  td_ [class_ "amount"] (toHtml (formatMoney locale (positiveCentsToCents rule.amount)))
  td_ [class_ "amount"] (toHtml (formatMoney locale view.monthlyAccrual))
  td_ (statusBadge view.status)
  td_ (ruleActions csrf categories rule)
  where
    rule = view.rule

statusBadge :: RecurringStatus -> Html ()
statusBadge StatusPaid   = span_ [class_ "badge-status badge-paid"] "Paid"
statusBadge StatusFunded = span_ [class_ "badge-status badge-funded"] "Funded"
statusBadge StatusDue    = span_ [class_ "badge-status badge-due"] "Due"

ruleActions :: CsrfToken -> [Category] -> RecurringRule -> Html ()
ruleActions csrf categories rule = div_ [class_ "row-actions"] $ do
  details_ [class_ "edit-toggle"] $ do
    summary_ [role_ "button", class_ "outline secondary btn-sm"] "Edit"
    div_ [class_ "edit-panel"] (editRuleForm csrf categories rule)
  archiveToggleForm csrf rule

-- | AUDIT-28: the category 'select_' here uses 'categoryChoicesFor'\/
-- 'categoryOptionSelected', not 'activeCategories'\/'categoryOption' —
-- see 'categoryChoicesFor'\'s Haddock for why that distinction matters.
editRuleForm :: CsrfToken -> [Category] -> RecurringRule -> Html ()
editRuleForm csrf categories rule =
  csrfForm_ csrf [method_ "post", action_ editPath] $
    div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "name", value_ rule.name]
      input_ [type_ "text", name_ "rfPayeeMatch", value_ rule.payeeMatch]
      select_ [name_ "rfCategoryId"] (mapM_ (categoryOptionSelected rule.categoryId) (categoryChoicesFor rule.categoryId categories))
      input_ [type_ "text", name_ "rfAmount", value_ (centsToEuroText (positiveCentsToCents rule.amount))]
      cadenceSelect (Just (scheduleCadence rule.schedule))
      input_ [type_ "text", name_ "rfExpectedDay", value_ (Text.pack (show (dayOfMonthToInt rule.expectedDay)))]
      input_
        [ type_ "text"
        , name_ "rfAnchorMonth"
        , value_ (maybe "" (Text.pack . show . monthOfYearToInt) (scheduleAnchorMonth rule.schedule))
        ]
      fixedCheckbox rule.isFixedObligation
      button_ [type_ "submit"] "Save"
  where
    editPath = "/recurring/" <> idKeyText rule.id <> "/edit"

archiveToggleForm :: CsrfToken -> RecurringRule -> Html ()
archiveToggleForm csrf rule
  | isArchivedRecurringRule rule =
      csrfForm_ csrf [method_ "post", action_ (recurringRulePath rule "unarchive")] $
        button_ [type_ "submit", class_ "secondary outline btn-sm"] "Unarchive"
  | otherwise =
      csrfForm_ csrf [method_ "post", action_ (recurringRulePath rule "archive")] $
        button_ [type_ "submit", class_ "secondary outline btn-sm"] "Archive"

recurringRulePath :: RecurringRule -> Text -> Text
recurringRulePath rule suffix = "/recurring/" <> idKeyText rule.id <> "/" <> suffix

-- | Collapsible, and only shown at all when there's at least one
-- archived rule — matching 'Api.View.Accounts'\/'Api.View.Categories'’s
-- treatment of archived rows.
archivedSection :: NumberLocale -> CsrfToken -> [Category] -> [RecurringRule] -> Html ()
archivedSection _ _ _ [] = mempty
archivedSection locale csrf categories archived =
  details_ [] $ do
    summary_ [role_ "button", class_ "outline secondary"] "Archived Rules"
    div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Archived recurring rules"] $
      table_ $ do
        thead_ $
          tr_ $ do
            th_ "Name"
            th_ "Category"
            th_ "Cadence"
            th_ [class_ "amount"] "Cycle Amount"
            th_ "Actions"
        tbody_ (mapM_ (archivedRuleRow locale csrf catMap) archived)
  where
    catMap = categoryNameMap categories

archivedRuleRow :: NumberLocale -> CsrfToken -> Map CategoryId Text -> RecurringRule -> Html ()
archivedRuleRow locale csrf catMap rule = tr_ $ do
  td_ (toHtml rule.name)
  td_ (toHtml (lookupNameOrDash catMap rule.categoryId))
  td_ (toHtml (cadenceText rule))
  td_ [class_ "amount"] (toHtml (formatMoney locale (positiveCentsToCents rule.amount)))
  td_ (archiveToggleForm csrf rule)

-- | @"Monthly · day 1"@, @"Quarterly · Jan, Apr, Jul, Oct"@,
-- @"Annual · Dec 15"@ — the cadence/anchor summary shown on every rule
-- row (Track E spec §5.3). Every 'RecurringSchedule' constructor is
-- matched explicitly (AUDIT-29): unlike the old
-- 'Domain.Types.RecurringCadence' + @Maybe Int@ pair, there is no
-- longer a reachable-but-impossible case needing @fromMaybe 1@\/
-- @maybe "?"@ fallbacks.
cadenceText :: RecurringRule -> Text
cadenceText r = case r.schedule of
  ScheduleMonthly -> "Monthly · day " <> Text.pack (show (dayOfMonthToInt r.expectedDay))
  ScheduleQuarterly anchor -> "Quarterly · " <> quarterMonthsText (monthOfYearToInt anchor)
  ScheduleAnnual anchor ->
    "Annual · " <> monthAbbrev (monthOfYearToInt anchor) <> " " <> Text.pack (show (dayOfMonthToInt r.expectedDay))
  where
    quarterMonthsText anchor =
      Text.intercalate ", " [monthAbbrev (((anchor - 1 + offset) `mod` 12) + 1) | offset <- [0, 3, 6, 9]]

monthAbbrev :: Int -> Text
monthAbbrev m = fromMaybe "?" (lookup m table)
  where
    table = zip [1 .. 12] ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

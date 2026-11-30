-- | Routes and page for @\/recurring@: keep thin, HTTP translation
-- only (CLAUDE.md "Architecture") — the real logic already lives in
-- 'Db.Recurring'\/'Domain.Recurring'.
--
-- Unlike every other @Api.*@ page, mutations here use a real
-- Post\/Redirect\/Get flow (@303@ to @GET \/recurring@) instead of
-- 'Api.Html.pageOrFragment' HTMX swapping (Track E spec §5.3): a
-- recurring rule's own CRUD is simple enough, and page-wide enough
-- (every mutation can change every rule's computed status), that a
-- plain redirect back to the full page is simpler to reason about than
-- an HTMX fragment target. A validation\/'Domain.Error.DomainError'
-- failure instead re-renders the full page with an 'errorBanner',
-- under a real @400@\/@404@ status — never a bare @500@.
module Api.Recurring
  ( RecurringApi
  , recurringServer
  ) where

import Control.Monad (unless, when)
import Data.Int (Int64)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Read as TextRead
import Database.SQLite.Simple (Connection)
import GHC.Generics (Generic)
import Lucid
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Html (ariaLabel_, csrfForm_, errorBanner, page, successBanner)
import Api.Middleware (CsrfToken)
import Api.Monad (AppM, askCsrfToken, resolveViewedMonth, withConn)
import Api.Money (centsToEuroText, parsePositiveEuros)
import qualified Db.Account as Db
import qualified Db.Assignment as Db
import qualified Db.Category as Db
import qualified Db.Recurring as Db
import qualified Db.Transaction as Db
import Db.Tx (withReadSnapshot)
import Domain.Budget (budgetFor, monthsThrough, rolloverMonths)
import Domain.Category (Category, catId, catName, isArchivedCategory)
import Domain.Error (DomainError (..))
import Domain.Recurring
  ( FundMode (FundAll, FundFixedOnly)
  , RecurringMonthSummary (..)
  , RecurringRule (..)
  , RecurringRuleView (rrvMonthlyAccrual, rrvRule, rrvStatus)
  , RecurringStatus (StatusDue, StatusFunded, StatusPaid)
  , evaluateRecurringMonth
  , isArchivedRecurringRule
  , validateRecurringInputs
  )
import Domain.Types
  ( CategoryId (CategoryId)
  , Cents
  , RecurringCadence (CadenceAnnual, CadenceMonthly, CadenceQuarterly)
  , RecurringRuleId (RecurringRuleId)
  , YearMonth
  , cadenceFromText
  , cadenceToText
  , nextYearMonth
  , parseYearMonth
  , prevYearMonth
  , yearMonthToText
  )
import Web.FormUrlEncoded (FromForm)

type RecurringApi =
  "recurring"
    :> QueryParam "month" Text
    :> QueryParam "funded" Int
    :> Get '[HTML] (Html ())
    :<|> "recurring" :> ReqBody '[FormUrlEncoded] RecurringRuleForm :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" Int64 :> "edit" :> ReqBody '[FormUrlEncoded] RecurringRuleForm :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" Int64 :> "archive" :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" Int64 :> "unarchive" :> Post '[HTML] (Html ())
    :<|> "recurring" :> "fund" :> ReqBody '[FormUrlEncoded] FundRecurringForm :> Post '[HTML] (Html ())

-- | Field names must match the @name@ attributes of 'newRuleForm'\/
-- 'editRuleForm' below. @rfPayeeMatch@ defaults to @rfName@ when absent
-- or blank, so adding a simple rule like "Netflix" doesn't require
-- retyping the payee. @rfIsFixed@ is a checkbox: present (any value,
-- even "") means checked, absent means unchecked — 'Maybe' 'Text'
-- avoids a @400@ on the common case of an unchecked box submitting no
-- key at all.
data RecurringRuleForm = RecurringRuleForm
  { rfName        :: Text
  , rfPayeeMatch  :: Maybe Text
  , rfCategoryId  :: Text
  , rfAmount      :: Text
  , rfCadence     :: Text
  , rfExpectedDay :: Text
  , rfAnchorMonth :: Maybe Text
  , rfIsFixed     :: Maybe Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match the @name@ attributes of 'fundForm' below.
data FundRecurringForm = FundRecurringForm
  { frfMonth :: Text
  , frfMode  :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

recurringServer :: ServerT RecurringApi AppM
recurringServer =
  listRecurringHandler
    :<|> createRecurringHandler
    :<|> editRecurringHandler
    :<|> archiveRecurringHandler
    :<|> unarchiveRecurringHandler
    :<|> fundRecurringHandler

-- | Exactly one pool checkout per request (Track B §1.4): 'renderPage'
-- folds its own several reads into one 'withReadSnapshot' on the single
-- 'Connection' 'withConn' borrows here.
listRecurringHandler :: Maybe Text -> Maybe Int -> AppM (Html ())
listRecurringHandler monthParam fundedParam = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    ym <- resolveViewedMonth monthParam
    renderPage conn csrf ym fundedParam Nothing

-- | Every GET (and every error re-render) goes through this, on the one
-- 'Connection' it was already given — same shape as
-- 'Api.Budget.renderFragment', just always a full 'page' (no HTMX
-- fragment branch here, see the module header).
renderPage :: Connection -> CsrfToken -> YearMonth -> Maybe Int -> Maybe Text -> IO (Html ())
renderPage conn csrf ym fundedParam err = withReadSnapshot conn $ do
  accounts <- Db.listAccounts conn
  categories <- Db.listCategories conn
  assignments <- Db.listAllAssignments conn
  txs <- Db.listAllTransactions conn
  rules <- Db.listRecurringRules conn
  let categoryIds = map catId categories
      months = monthsThrough ym assignments txs
      budgets = rolloverMonths accounts categoryIds months assignments txs
      mb = budgetFor ym budgets
      rms = evaluateRecurringMonth ym rules mb txs
      archivedRules = filter isArchivedRecurringRule rules
  pure (page csrf "Recurring" (recurringContent csrf ym fundedParam err categories rms archivedRules))

-- | Wraps an already-rendered error page as a real @400@\/@404@
-- 'ServerError' (never a bare @500@, Track E spec §5.3) — Servant's own
-- @HTML@ 'MimeRender' path only ever applies to a handler's *successful*
-- return, so a non-2xx response has to carry its body\/content-type
-- explicitly here instead.
htmlError :: ServerError -> Html () -> ServerError
htmlError base html =
  base { errBody = renderBS html, errHeaders = [("Content-Type", "text/html; charset=utf-8")] }

-- | A @303@ redirect back to @\/recurring@ (optionally with query
-- params) — the successful half of every mutation's Post\/Redirect\/Get.
redirectTo :: Text -> ServerError
redirectTo location = err303 { errHeaders = [("Location", TextEncoding.encodeUtf8 location)] }

createRecurringHandler :: RecurringRuleForm -> AppM (Html ())
createRecurringHandler form = do
  csrf <- askCsrfToken
  outcome <- withConn $ \conn -> do
    ym <- resolveViewedMonth Nothing
    categories <- Db.listCategories conn
    case parseRecurringForm categories form of
      Left msg -> Left . htmlError err400 <$> renderPage conn csrf ym Nothing (Just msg)
      Right (name, payee, cid, amt, cadence, day, mAnchor, isFixed) -> do
        result <- Db.insertRecurringRule conn name payee cid amt cadence day mAnchor isFixed
        case result of
          Left domainErr -> Left . htmlError err400 <$> renderPage conn csrf ym Nothing (Just (domainErrorText domainErr))
          Right _        -> pure (Right "/recurring")
  throwError (either id redirectTo outcome)

editRecurringHandler :: Int64 -> RecurringRuleForm -> AppM (Html ())
editRecurringHandler rawId form = do
  csrf <- askCsrfToken
  outcome <- withConn $ \conn -> do
    ym <- resolveViewedMonth Nothing
    categories <- Db.listCategories conn
    case parseRecurringForm categories form of
      Left msg -> Left . htmlError err400 <$> renderPage conn csrf ym Nothing (Just msg)
      Right (name, payee, cid, amt, cadence, day, mAnchor, isFixed) -> do
        result <- Db.updateRecurringRule conn (RecurringRuleId rawId) name payee cid amt cadence day mAnchor isFixed
        case result of
          Left domainErr -> Left . htmlError err400 <$> renderPage conn csrf ym Nothing (Just (domainErrorText domainErr))
          Right Nothing  -> Left . htmlError err404 <$> renderPage conn csrf ym Nothing (Just "Unknown recurring rule.")
          Right (Just _) -> pure (Right "/recurring")
  throwError (either id redirectTo outcome)

-- | Idempotent no-op on an unknown id, consistent with
-- 'Db.Recurring.archiveRecurringRule' and
-- 'Api.Accounts.archiveAccountHandler'\/'Api.Categories.archiveCategoryHandler'
-- — nothing to validate, so there's no error branch at all.
archiveRecurringHandler :: Int64 -> AppM (Html ())
archiveRecurringHandler rawId = do
  withConn $ \conn -> Db.archiveRecurringRule conn (RecurringRuleId rawId)
  throwError (redirectTo "/recurring")

unarchiveRecurringHandler :: Int64 -> AppM (Html ())
unarchiveRecurringHandler rawId = do
  withConn $ \conn -> Db.unarchiveRecurringRule conn (RecurringRuleId rawId)
  throwError (redirectTo "/recurring")

fundRecurringHandler :: FundRecurringForm -> AppM (Html ())
fundRecurringHandler form = do
  csrf <- askCsrfToken
  outcome <- withConn $ \conn -> do
    ym0 <- resolveViewedMonth Nothing
    case parseYearMonth (frfMonth form) of
      Nothing -> Left . htmlError err400 <$> renderPage conn csrf ym0 Nothing (Just "Invalid month.")
      Just ym -> case parseFundMode (frfMode form) of
        Nothing -> Left . htmlError err400 <$> renderPage conn csrf ym Nothing (Just "Invalid funding mode.")
        Just mode -> do
          n <- Db.applyFundingPlan conn ym mode
          pure (Right ("/recurring?month=" <> yearMonthToText ym <> "&funded=" <> Text.pack (show n)))
  throwError (either id redirectTo outcome)

parseFundMode :: Text -> Maybe FundMode
parseFundMode "fixed" = Just FundFixedOnly
parseFundMode "all"   = Just FundAll
parseFundMode _       = Nothing

-- | Parses and cross-validates a submitted rule form against the
-- already-loaded (so an unknown\/archived id is rejected without a
-- second query) category list, then hands the rest to
-- 'validateRecurringInputs' for the same checks 'Db.Recurring' itself
-- applies. A plain error message on 'Left', ready to drop straight into
-- an 'errorBanner'.
parseRecurringForm
  :: [Category] -> RecurringRuleForm
  -> Either Text (Text, Text, CategoryId, Cents, RecurringCadence, Int, Maybe Int, Bool)
parseRecurringForm categories form = do
  cid <- maybe (Left "Unknown category.") Right (parseCategoryId (rfCategoryId form))
  cat <- maybe (Left "Unknown category.") Right (find ((== cid) . catId) categories)
  when (isArchivedCategory cat) (Left "Cannot target an archived category.")
  amt <- maybe (Left "Invalid amount.") Right (parsePositiveEuros (rfAmount form))
  cadence <- maybe (Left "Invalid cadence.") Right (cadenceFromText (rfCadence form))
  day <- maybe (Left "Invalid expected day.") Right (parseIntText (rfExpectedDay form))
  mAnchor <- case cadence of
    CadenceMonthly -> Right Nothing
    _ -> case rfAnchorMonth form >>= nonBlank >>= parseIntText of
      Just m | m >= 1 && m <= 12 -> Right (Just m)
      _                         -> Left "Anchor month must be between 1 and 12 for a quarterly or annual rule."
  let payee = fromMaybe (rfName form) (nonBlank =<< rfPayeeMatch form)
      isFixed = isJust (rfIsFixed form)
  case validateRecurringInputs (rfName form) payee amt cadence day mAnchor of
    Left domainErr -> Left (domainErrorText domainErr)
    Right (validName, validPayee) -> Right (validName, validPayee, cid, amt, cadence, day, mAnchor, isFixed)

nonBlank :: Text -> Maybe Text
nonBlank t = if Text.null (Text.strip t) then Nothing else Just t

parseCategoryId :: Text -> Maybe CategoryId
parseCategoryId t = CategoryId <$> parseInt64Text t

parseInt64Text :: Text -> Maybe Int64
parseInt64Text t = case TextRead.decimal t of
  Right (n, rest) | Text.null rest -> Just n
  _                                -> Nothing

parseIntText :: Text -> Maybe Int
parseIntText t = case TextRead.decimal t of
  Right (n, rest) | Text.null rest -> Just n
  _                                -> Nothing

domainErrorText :: DomainError -> Text
domainErrorText (EmptyName kind) = kind <> " must not be empty."
domainErrorText (InvalidCharacters kind) = kind <> " contains invalid characters."
domainErrorText (NameTooLong kind maxLen) = kind <> " is longer than " <> Text.pack (show maxLen) <> " characters."
domainErrorText RecurringAmountMustBePositive = "Amount must be a positive euro value."
domainErrorText (InvalidExpectedDay _) = "Expected day must be between 1 and 31."
domainErrorText (InvalidAnchorMonth _) =
  "Anchor month must be between 1 and 12 for a quarterly or annual rule, and absent for a monthly one."
domainErrorText ArchivedTargetCategory = "Cannot target an archived category."
domainErrorText _ = "Could not save the recurring rule."

-- * Rendering

recurringContent
  :: CsrfToken -> YearMonth -> Maybe Int -> Maybe Text -> [Category] -> RecurringMonthSummary -> [RecurringRule]
  -> Html ()
recurringContent csrf ym fundedParam err categories rms archivedRules = div_ [id_ "recurring-content"] $ do
  errorBanner err
  fundedBanner ym fundedParam
  monthNav ym
  kpiCards rms
  fundingToolbar csrf ym
  newRuleForm csrf categories
  h2_ "Fixed Obligations"
  rulesTable csrf categories (rmsFixedRules rms)
  h2_ "Discretionary Subscriptions"
  rulesTable csrf categories (rmsDiscretionaryRules rms)
  archivedSection csrf categories archivedRules

fundedBanner :: YearMonth -> Maybe Int -> Html ()
fundedBanner _ Nothing = mempty
fundedBanner ym (Just n)
  | n > 0 = successBanner (Just ("Funded " <> Text.pack (show n) <> " categories for " <> yearMonthToText ym <> "."))
  | otherwise = successBanner (Just ("All recurring categories already funded for " <> yearMonthToText ym <> "."))

-- | @\<- Prev | YYYY-MM | Next -\>@ — same shape as
-- 'Api.Budget.monthNav'\/'Api.Reports.reportsNav'.
monthNav :: YearMonth -> Html ()
monthNav ym =
  ul_ [class_ "month-nav"] $ do
    li_ (a_ [href_ ("/recurring?month=" <> yearMonthToText (prevYearMonth ym))] "<- Prev")
    li_ (toHtml (yearMonthToText ym))
    li_ (a_ [href_ ("/recurring?month=" <> yearMonthToText (nextYearMonth ym))] "Next ->")

kpiCards :: RecurringMonthSummary -> Html ()
kpiCards rms = div_ [class_ "kpi-grid"] $ do
  kpiCard "Fixed Obligations / mo" (centsToEuroText (rmsFixedBaseline rms))
  kpiCard "Discretionary / mo" (centsToEuroText (rmsDiscretionaryBaseline rms))
  kpiCard "Combined Recurring / mo" (centsToEuroText (rmsCombinedBaseline rms))
  kpiCard ("Remaining Unfunded (" <> yearMonthToText (rmsMonth rms) <> ")") (centsToEuroText (rmsRemainingUnfunded rms))

kpiCard :: Text -> Text -> Html ()
kpiCard label value = div_ [class_ "kpi-card"] $ do
  span_ [class_ "kpi-label"] (toHtml label)
  span_ [class_ "kpi-value"] (toHtml value)

-- | Two separate one-click funding forms, both carrying the viewed
-- month forward as a hidden field — see 'fundRecurringHandler'.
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
  csrfForm_ csrf [method_ "post", action_ "/recurring"] $
    div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "rfName", placeholder_ "Name (e.g. Netflix)"]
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
categoryOption cat = option_ [value_ (categoryIdText (catId cat))] (toHtml (catName cat))

categoryOptionSelected :: CategoryId -> Category -> Html ()
categoryOptionSelected selectedCid cat =
  option_ (value_ (categoryIdText (catId cat)) : [selected_ "" | catId cat == selectedCid]) (toHtml (catName cat))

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

rulesTable :: CsrfToken -> [Category] -> [RecurringRuleView] -> Html ()
rulesTable _ _ [] = p_ "None yet."
rulesTable csrf categories views =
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
      tbody_ (mapM_ (ruleRow csrf categories) views)

ruleRow :: CsrfToken -> [Category] -> RecurringRuleView -> Html ()
ruleRow csrf categories view = tr_ $ do
  td_ $ do
    toHtml (rrName rule)
    unless (rrPayeeMatch rule == rrName rule) $
      div_ [class_ "rule-payee-subtitle"] (toHtml (rrPayeeMatch rule))
  td_ (toHtml (categoryNameFor categories (rrCategoryId rule)))
  td_ (toHtml (cadenceText rule))
  td_ [class_ "amount"] (toHtml (centsToEuroText (rrAmount rule)))
  td_ [class_ "amount"] (toHtml (centsToEuroText (rrvMonthlyAccrual view)))
  td_ (statusBadge (rrvStatus view))
  td_ (ruleActions csrf categories rule)
  where
    rule = rrvRule view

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

editRuleForm :: CsrfToken -> [Category] -> RecurringRule -> Html ()
editRuleForm csrf categories rule =
  csrfForm_ csrf [method_ "post", action_ editPath] $
    div_ [class_ "form-grid"] $ do
      input_ [type_ "text", name_ "rfName", value_ (rrName rule)]
      input_ [type_ "text", name_ "rfPayeeMatch", value_ (rrPayeeMatch rule)]
      select_ [name_ "rfCategoryId"] (mapM_ (categoryOptionSelected (rrCategoryId rule)) (activeCategories categories))
      input_ [type_ "text", name_ "rfAmount", value_ (centsToEuroText (rrAmount rule))]
      cadenceSelect (Just (rrCadence rule))
      input_ [type_ "text", name_ "rfExpectedDay", value_ (Text.pack (show (rrExpectedDay rule)))]
      input_ [type_ "text", name_ "rfAnchorMonth", value_ (maybe "" (Text.pack . show) (rrAnchorMonth rule))]
      fixedCheckbox (rrIsFixedObligation rule)
      button_ [type_ "submit"] "Save"
  where
    editPath = "/recurring/" <> recurringRuleIdText (rrId rule) <> "/edit"

archiveToggleForm :: CsrfToken -> RecurringRule -> Html ()
archiveToggleForm csrf rule
  | isArchivedRecurringRule rule =
      csrfForm_ csrf [method_ "post", action_ (recurringRulePath rule "unarchive")] $
        button_ [type_ "submit", class_ "secondary outline btn-sm"] "Unarchive"
  | otherwise =
      csrfForm_ csrf [method_ "post", action_ (recurringRulePath rule "archive")] $
        button_ [type_ "submit", class_ "secondary outline btn-sm"] "Archive"

recurringRulePath :: RecurringRule -> Text -> Text
recurringRulePath rule suffix = "/recurring/" <> recurringRuleIdText (rrId rule) <> "/" <> suffix

-- | Collapsible, and only shown at all when there's at least one
-- archived rule — matching 'Api.Accounts'\/'Api.Categories''s treatment
-- of archived rows.
archivedSection :: CsrfToken -> [Category] -> [RecurringRule] -> Html ()
archivedSection _ _ [] = mempty
archivedSection csrf categories archived =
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
        tbody_ (mapM_ (archivedRuleRow csrf categories) archived)

archivedRuleRow :: CsrfToken -> [Category] -> RecurringRule -> Html ()
archivedRuleRow csrf categories rule = tr_ $ do
  td_ (toHtml (rrName rule))
  td_ (toHtml (categoryNameFor categories (rrCategoryId rule)))
  td_ (toHtml (cadenceText rule))
  td_ [class_ "amount"] (toHtml (centsToEuroText (rrAmount rule)))
  td_ (archiveToggleForm csrf rule)

-- | @"Monthly · day 1"@, @"Quarterly · Jan, Apr, Jul, Oct"@,
-- @"Annual · Dec 15"@ — the cadence/anchor summary shown on every rule
-- row (Track E spec §5.3).
cadenceText :: RecurringRule -> Text
cadenceText r = case rrCadence r of
  CadenceMonthly -> "Monthly · day " <> Text.pack (show (rrExpectedDay r))
  CadenceQuarterly -> "Quarterly · " <> quarterMonthsText (fromMaybe 1 (rrAnchorMonth r))
  CadenceAnnual -> "Annual · " <> maybe "?" monthAbbrev (rrAnchorMonth r) <> " " <> Text.pack (show (rrExpectedDay r))
  where
    quarterMonthsText anchor =
      Text.intercalate ", " [monthAbbrev (((anchor - 1 + offset) `mod` 12) + 1) | offset <- [0, 3, 6, 9]]

monthAbbrev :: Int -> Text
monthAbbrev m = fromMaybe "?" (lookup m table)
  where
    table = zip [1 .. 12] ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

categoryNameFor :: [Category] -> CategoryId -> Text
categoryNameFor categories cid = maybe "—" catName (find ((== cid) . catId) categories)

categoryIdText :: CategoryId -> Text
categoryIdText (CategoryId i) = Text.pack (show i)

recurringRuleIdText :: RecurringRuleId -> Text
recurringRuleIdText (RecurringRuleId i) = Text.pack (show i)

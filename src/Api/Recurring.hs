-- | Routes and page for @\/recurring@: keep thin, HTTP translation
-- only (CLAUDE.md "Architecture") — the real logic already lives in
-- 'Db.Recurring'\/'Domain.Recurring', and all Lucid rendering lives in
-- 'Api.View.Recurring' (AUDIT-28).
--
-- Unlike every other @Api.*@ page, mutations here use a real
-- Post\/Redirect\/Get flow (@303@ to @GET \/recurring@) instead of
-- 'Api.Html.pageOrFragment' HTMX swapping (Track E spec §5.3): a
-- recurring rule's own CRUD is simple enough, and page-wide enough
-- (every mutation can change every rule's computed status), that a
-- plain redirect back to the full page is simpler to reason about than
-- an HTMX fragment target. A validation\/'Domain.Error.DomainError'
-- failure instead re-renders the full page with an 'errorBanner',
-- under a real @400@\/@404@ status — never a bare @500@. See
-- 'Api.View.Recurring'\'s module header for the exact convention this
-- implies for 'Api.View.Recurring.fundedBanner'.
module Api.Recurring
  ( RecurringApi
  , recurringServer
  ) where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import GHC.Generics (Generic)
import Lucid
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (domainErrorText)
import Api.Form (parsePositiveCategoryId)
import Api.Monad (AppM, ConnM, askAssetManifest, askCsrfToken, db, resolveViewedMonth, withConnEnv)
import Domain.Money (parsePositiveEuros)
import Api.View.Common (pageWithStrip)
import Api.View.Recurring (recurringContent)
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Recurring as Db
import Domain.Account (buildAccountsStrip)
import Domain.Budget (budgetFor)
import Domain.Category (Category, isArchivedCategory)
import Domain.Recurring
  ( FundMode (FundAll, FundFixedOnly)
  , RecurringRuleDraft (..)
  , evaluateRecurringMonth
  , isArchivedRecurringRule
  , mkRecurringSchedule
  )
import Domain.Parse (parseStrictInt)
import Domain.Types
  ( RecurringCadence (CadenceMonthly)
  , RecurringRuleId
  , YearMonth
  , cadenceFromText
  , mkDayOfMonth
  , mkPositiveCents
  , parseYearMonth
  , yearMonthToText
  )
import Web.FormUrlEncoded (FromForm)

type RecurringApi =
  "recurring"
    :> QueryParam "month" Text
    :> QueryParam "funded" Int
    :> Get '[HTML] (Html ())
    :<|> "recurring" :> ReqBody '[FormUrlEncoded] RecurringRuleForm :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" RecurringRuleId :> "edit" :> ReqBody '[FormUrlEncoded] RecurringRuleForm :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" RecurringRuleId :> "archive" :> Post '[HTML] (Html ())
    :<|> "recurring" :> Capture "id" RecurringRuleId :> "unarchive" :> Post '[HTML] (Html ())
    :<|> "recurring" :> "fund" :> ReqBody '[FormUrlEncoded] FundRecurringForm :> Post '[HTML] (Html ())

-- | Field names must match the @name@ attributes of
-- 'Api.View.Recurring.newRuleForm'\/'Api.View.Recurring.editRuleForm'.
-- @rfPayeeMatch@ defaults to @name@ (MOD-3b: no longer @rfName@ — this
-- was the only field here with no real collision to justify its own
-- prefix) when absent or blank, so adding a simple rule like "Netflix"
-- doesn't require retyping the payee. @rfIsFixed@ is a checkbox:
-- present (any value, even "") means checked, absent means unchecked —
-- 'Maybe' 'Text' avoids a @400@ on the common case of an unchecked box
-- submitting no key at all.
data RecurringRuleForm = RecurringRuleForm
  { name          :: Text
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

-- | Field names must match the @name@ attributes of
-- 'Api.View.Recurring.fundingToolbar'.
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
-- folds its own several reads into one 'Db.Recurring.loadRecurringSnapshot'
-- on the single 'Db.Handle.DbConn' 'withConnEnv' borrows here.
listRecurringHandler :: Maybe Text -> Maybe Int -> AppM (Html ())
listRecurringHandler monthParam fundedParam = withConnEnv $ do
  ym <- resolveViewedMonth monthParam
  renderPage ym fundedParam Nothing

-- | Every GET (and every error re-render) goes through this, on the one
-- checked-out 'Db.Handle.DbConn' — same shape as
-- 'Api.Budget.renderFragment', just always a full 'page' (no HTMX
-- fragment branch here, see the module header). @stripItems@ (MOD-3) is
-- computed purely from this same snapshot's @(accounts, txs)@ via
-- 'Domain.Account.buildAccountsStrip' rather than a second, redundant
-- 'Db.Transaction.loadAccountsStripSnapshot' read.
renderPage :: YearMonth -> Maybe Int -> Maybe Text -> ConnM (Html ())
renderPage ym fundedParam err = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  snap <- db (`Db.loadBudgetPageSnapshot` ym)
  let settings = snap.history.settings
      accounts = snap.history.accounts
      categories = snap.history.categories
      budgets = snap.history.budgets
      txs = snap.history.transactions
      rules = snap.recurringRules
      stripItems = buildAccountsStrip accounts txs
      mb = budgetFor ym budgets
      rms = evaluateRecurringMonth ym rules categories mb txs
      archivedRules = filter isArchivedRecurringRule rules
  pure (pageWithStrip manifest csrf settings "Recurring" stripItems (recurringContent csrf ym fundedParam err categories rms archivedRules))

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
  outcome <- withConnEnv $ do
    ym <- resolveViewedMonth Nothing
    categories <- db Db.listCategories
    case parseRecurringForm categories form of
      Left msg -> Left . htmlError err400 <$> renderPage ym Nothing (Just msg)
      Right draft -> do
        result <- db (`Db.insertRecurringRule` draft)
        case result of
          Left domainErr -> Left . htmlError err400 <$> renderPage ym Nothing (Just (domainErrorText domainErr))
          Right _        -> pure (Right "/recurring")
  throwError (either id redirectTo outcome)

editRecurringHandler :: RecurringRuleId -> RecurringRuleForm -> AppM (Html ())
editRecurringHandler rid form = do
  outcome <- withConnEnv $ do
    ym <- resolveViewedMonth Nothing
    categories <- db Db.listCategories
    case parseRecurringForm categories form of
      Left msg -> Left . htmlError err400 <$> renderPage ym Nothing (Just msg)
      Right draft -> do
        result <- db (\conn -> Db.updateRecurringRule conn rid draft)
        case result of
          Left domainErr -> Left . htmlError err400 <$> renderPage ym Nothing (Just (domainErrorText domainErr))
          Right Nothing  -> Left . htmlError err404 <$> renderPage ym Nothing (Just "Unknown recurring rule.")
          Right (Just _) -> pure (Right "/recurring")
  throwError (either id redirectTo outcome)

-- | Idempotent no-op on an unknown id, consistent with
-- 'Db.Recurring.archiveRecurringRule' and
-- 'Api.Accounts.archiveAccountHandler'\/'Api.Categories.archiveCategoryHandler'
-- — nothing to validate, so there's no error branch at all.
archiveRecurringHandler :: RecurringRuleId -> AppM (Html ())
archiveRecurringHandler rid = do
  withConnEnv (db (`Db.archiveRecurringRule` rid))
  throwError (redirectTo "/recurring")

-- | Unlike 'archiveRecurringHandler', this has a real failure case
-- (AUDIT-34): 'Db.Recurring.unarchiveRecurringRule' rejects unarchiving
-- onto a target category that's itself archived or missing, so a
-- 'Left' re-renders the full page with an 'errorBanner' under a @400@ —
-- same Post\/Redirect\/Get shape as 'createRecurringHandler'\/'editRecurringHandler'.
unarchiveRecurringHandler :: RecurringRuleId -> AppM (Html ())
unarchiveRecurringHandler rid = do
  outcome <- withConnEnv $ do
    ym <- resolveViewedMonth Nothing
    result <- db (`Db.unarchiveRecurringRule` rid)
    case result of
      Left domainErr -> Left . htmlError err400 <$> renderPage ym Nothing (Just (domainErrorText domainErr))
      Right ()       -> pure (Right "/recurring")
  throwError (either id redirectTo outcome)

fundRecurringHandler :: FundRecurringForm -> AppM (Html ())
fundRecurringHandler form = do
  outcome <- withConnEnv $ do
    ym0 <- resolveViewedMonth Nothing
    case parseYearMonth (frfMonth form) of
      Nothing -> Left . htmlError err400 <$> renderPage ym0 Nothing (Just "Invalid month.")
      Just ym -> case parseFundMode (frfMode form) of
        Nothing -> Left . htmlError err400 <$> renderPage ym Nothing (Just "Invalid funding mode.")
        Just mode -> do
          n <- db (\conn -> Db.applyFundingPlan conn ym mode)
          pure (Right ("/recurring?month=" <> yearMonthToText ym <> "&funded=" <> Text.pack (show n)))
  throwError (either id redirectTo outcome)

parseFundMode :: Text -> Maybe FundMode
parseFundMode "fixed" = Just FundFixedOnly
parseFundMode "all"   = Just FundAll
parseFundMode _       = Nothing

-- | Parses and cross-validates a submitted rule form against the
-- already-loaded (so an unknown\/archived id is rejected without a
-- second query) category list, then seals @amount@\/@schedule@\/
-- @expectedDay@ via their own smart constructors (AUDIT-29) — any
-- failure (including, via 'mkRecurringSchedule', an anchor month that
-- doesn't match the chosen cadence) becomes a plain error message on
-- 'Left', ready to drop straight into an 'errorBanner'. @name@\/
-- @payeeMatch@ stay raw 'Text' in the resulting 'RecurringRuleDraft' —
-- 'Db.Recurring' itself runs 'Domain.Recurring.validateRecurringInputs'
-- on those before ever writing.
parseRecurringForm :: [Category] -> RecurringRuleForm -> Either Text RecurringRuleDraft
parseRecurringForm categories form = do
  cid <- maybe (Left "Unknown category.") Right (parsePositiveCategoryId (rfCategoryId form))
  cat <- maybe (Left "Unknown category.") Right (find ((== cid) . (.id)) categories)
  when (isArchivedCategory cat) (Left "Cannot target an archived category.")
  amt <- maybe (Left "Invalid amount.") Right (parsePositiveEuros (rfAmount form))
  posAmt <- first domainErrorText (mkPositiveCents amt)
  cadence <- maybe (Left "Invalid cadence.") Right (cadenceFromText (rfCadence form))
  day <- maybe (Left "Invalid expected day.") Right (parseDayText (rfExpectedDay form))
  dom <- first domainErrorText (mkDayOfMonth day)
  mAnchor <- case cadence of
    CadenceMonthly -> Right Nothing
    _ -> case rfAnchorMonth form >>= nonBlank >>= parseMonthText of
      Just m  -> Right (Just m)
      Nothing -> Left "Anchor month must be between 1 and 12 for a quarterly or annual rule."
  schedule <-
    first
      (const "Anchor month must be between 1 and 12 for a quarterly or annual rule.")
      (mkRecurringSchedule cadence mAnchor)
  let payee = fromMaybe (name form) (nonBlank =<< rfPayeeMatch form)
      isFixed = isJust (rfIsFixed form)
  pure
    RecurringRuleDraft
      { name = name form
      , payeeMatch = payee
      , categoryId = cid
      , amount = posAmt
      , schedule = schedule
      , expectedDay = dom
      , isFixedObligation = isFixed
      }

nonBlank :: Text -> Maybe Text
nonBlank t = if Text.null (Text.strip t) then Nothing else Just t

parseDayText :: Text -> Maybe Int
parseDayText = parseStrictInt 1 31

parseMonthText :: Text -> Maybe Int
parseMonthText = parseStrictInt 1 12

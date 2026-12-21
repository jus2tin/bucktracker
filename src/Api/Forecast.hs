-- | Routes and handlers for @\/forecast@ (Track F Step F-2): keep thin,
-- HTTP translation only (CLAUDE.md "Architecture") — the pure
-- projection math lives in 'Domain.Projection', scenario persistence in
-- 'Db.Forecast', and all Lucid rendering in 'Api.View.Forecast'
-- (AUDIT-28).
--
-- Every mutating form here follows 'Api.Budget'’s own HTMX fragment
-- convention: 'Api.Html.hxPostForm_' against @#forecast-content@
-- (@morph:outerHTML@), with 'Api.View.Common.pageOrFragmentWithStrip'
-- deciding full-page-vs-fragment, and every validation failure
-- re-rendering that same fragment with an 'Api.Html.errorBanner' — on
-- an invalid amount, rate, event, or a baseline-scenario deletion
-- (Track F §1). AUDIT-45: this now returns a real @422@ (via
-- 'Api.Monad.htmlStatus'), not the plain @200@ TF2-03 originally chose
-- here out of concern for HTMX's default @innerHTML@ swap skipping the
-- response body on an error status — 'Api.Html.pageShell'’s own
-- @htmx-config@ meta tag now opts every response on this page into
-- @responseHandling@ for @422@ (@{"code":"422","swap":true}@), so the
-- fragment still swaps in exactly the same way, with an honest status
-- code besides.

module Api.Forecast
  ( ForecastApi
  , forecastServer
  ) where

import Control.Monad.Except (ExceptT, runExceptT)
import Data.Bifunctor (first)
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import GHC.Generics (Generic)
import Lucid (Html)
import Lucid.Base (relaxHtmlT)
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Error (appErrorText, domainErrorText)
import Api.Form
  ( hoistEither
  , parsePositiveAccountId
  , parsePositiveCategoryId
  , parsePositiveRecurringRuleId
  , parsePositiveScenarioId
  )
import Api.Html (errorBanner)
import Api.Monad (AppError (..), AppM, ConnM, askAssetManifest, askCsrfToken, db, dbE, htmlStatus, localToday, withConnEnv)
import Domain.Money (parsePercentToBasisPoints, parsePositiveEuros)
import Api.View.Common (RenderCtx (..), pageOrFragmentWithStrip, renderTargetFromHx, runView)
import Api.View.Forecast (ForecastPageView (..), forecastContent)
import App.LedgerService (simulateForecastWithSettings)
import qualified Db.Forecast as Db
import Domain.Account (buildAccountsStrip)
import Domain.Parse (parseIsoDashedDate, parseStrictInt)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastEventDraft (..)
  , ForecastHorizon (..)
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , compareScenarios
  , forecastCadenceFromText
  )
import Domain.Percentage (BasisPoints)
import Domain.Report (buildNetWorthSeries)
import Domain.Types
  ( AccountId
  , ForecastEventId
  , PositiveCents
  , RecurringRuleId
  , ScenarioId
  , YearMonth
  , dayToYearMonth
  , mkDayOfMonth
  , mkPositiveCents
  , prevYearMonth
  )
import Web.FormUrlEncoded (FromForm)

data ForecastRoutes mode = ForecastRoutes
  { list :: mode :- QueryParam "scenario" ScenarioId :> QueryParam "compare" ScenarioId :> QueryParam "horizon" Text :> Get '[HTML] (Html ())
  , createScenario :: mode :- Header "HX-Request" Text :> "scenarios" :> ReqBody '[FormUrlEncoded] NewScenarioForm :> Post '[HTML] (Html ())
  , toggleDiscretionary :: mode :- Header "HX-Request" Text :> "scenarios" :> Capture "id" ScenarioId :> "toggle-discretionary" :> ReqBody '[FormUrlEncoded] ForecastContextForm :> Post '[HTML] (Html ())
  , deleteScenario :: mode :- Header "HX-Request" Text :> "scenarios" :> Capture "id" ScenarioId :> "delete" :> ReqBody '[FormUrlEncoded] ForecastContextForm :> Post '[HTML] (Html ())
  , addEvent :: mode :- Header "HX-Request" Text :> "scenarios" :> Capture "id" ScenarioId :> "events" :> ReqBody '[FormUrlEncoded] NewEventForm :> Post '[HTML] (Html ())
  , deleteEvent :: mode :- Header "HX-Request" Text :> "scenarios" :> Capture "id" ScenarioId :> "events" :> Capture "eventId" ForecastEventId :> "delete" :> ReqBody '[FormUrlEncoded] ForecastContextForm :> Post '[HTML] (Html ())
  , upsertRate :: mode :- Header "HX-Request" Text :> "scenarios" :> Capture "id" ScenarioId :> "rates" :> ReqBody '[FormUrlEncoded] RateForm :> Post '[HTML] (Html ())
  , upsertRuleOverride :: mode :- Header "HX-Request" Text :> "scenarios" :> Capture "id" ScenarioId :> "rule-overrides" :> ReqBody '[FormUrlEncoded] RuleOverrideForm :> Post '[HTML] (Html ())
  }
  deriving stock (Generic)

type ForecastApi = "forecast" :> NamedRoutes ForecastRoutes

-- | Every mutating form's hidden "what the toolbar had selected"
-- fields (MOD-3b: shared via @DuplicateRecordFields@, mirroring
-- 'Api.Budget'’s own @returnMonth@) — the scenario being mutated itself
-- always comes from the route's own 'Capture', not from here (see
-- 'Api.View.Forecast.ctxHidden'\'s header comment).
data ForecastContextForm = ForecastContextForm
  { ctxScenario :: Text
  , ctxCompare  :: Maybe Text
  , ctxHorizon  :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Forecast.cloneScenarioForm'.
-- @cloneFromId@ blank\/absent creates a blank scenario instead of
-- cloning one.
data NewScenarioForm = NewScenarioForm
  { newScenarioName :: Text
  , cloneFromId     :: Maybe Text
  , ctxScenario :: Text
  , ctxCompare  :: Maybe Text
  , ctxHorizon  :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Forecast.addEventForm'.
-- @evCategoryId@\/@evCounterpartId@ only matter for, respectively, an
-- @"expense"@\/@"transfer"@ @evActionKind@ — see 'parseEventAction'.
data NewEventForm = NewEventForm
  { evName          :: Text
  , evActionKind    :: Text
  , evAccountId     :: Text
  , evCategoryId    :: Maybe Text
  , evCounterpartId :: Maybe Text
  , evAmount        :: Text
  , evCadence       :: Text
  , evStartDate     :: Text
  , evEndDate       :: Maybe Text
  , evExpectedDay   :: Text
  , ctxScenario :: Text
  , ctxCompare  :: Maybe Text
  , ctxHorizon  :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Forecast.rateForm'. A blank
-- @ratePercent@ clears the rate rather than erroring — see
-- 'parseAndUpsertRate'.
data RateForm = RateForm
  { rateAccountId :: Text
  , ratePercent   :: Text
  , ctxScenario :: Text
  , ctxCompare  :: Maybe Text
  , ctxHorizon  :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

-- | Field names must match 'Api.View.Forecast.ruleOverrideForm'.
-- @ovPaused@ present (checked) wins over @ovAmount@; otherwise a blank
-- @ovAmount@ clears any existing override — see
-- 'parseAndUpsertOverride'.
data RuleOverrideForm = RuleOverrideForm
  { ovRuleId :: Text
  , ovPaused :: Maybe Text
  , ovAmount :: Maybe Text
  , ctxScenario :: Text
  , ctxCompare  :: Maybe Text
  , ctxHorizon  :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromForm)

forecastServer :: ServerT ForecastApi AppM
forecastServer =
  ForecastRoutes
    { list = listForecastHandler
    , createScenario = createScenarioHandler
    , toggleDiscretionary = toggleDiscretionaryHandler
    , deleteScenario = deleteScenarioHandler
    , addEvent = addEventHandler
    , deleteEvent = deleteEventHandler
    , upsertRate = upsertRateHandler
    , upsertRuleOverride = upsertRuleOverrideHandler
    }

-- | Exactly one pool checkout per request (Track B §1.4): 'renderPage'
-- folds every read into one 'Db.Forecast.loadForecastSnapshot' on the
-- single 'Db.Handle.DbConn' 'withConnEnv' borrows here.
listForecastHandler :: Maybe ScenarioId -> Maybe ScenarioId -> Maybe Text -> AppM (Html ())
listForecastHandler scenarioParam compareParam horizonParam = withConnEnv $ do
  today <- localToday
  renderPage Nothing today scenarioParam compareParam horizonParam Nothing

-- | Every GET and every post-mutation re-render goes through this, on
-- the one checked-out 'Db.Handle.DbConn'. Resolves (and, only on a
-- fresh database that has none yet, seeds) the Baseline scenario, so
-- @?scenario=@ naming an unknown\/deleted id — or missing altogether —
-- degrades to Baseline rather than a @404@ (an unrecognized @?horizon=@
-- degrades the same way, to 'MonthlyRunway' 6, via 'parseHorizonParam').
-- 'Db.Forecast.loadForecastSnapshot' loads first (TF2-01): once a
-- Baseline already exists — true for every request past the very
-- first one against a given database — this is strictly a single
-- read-only transaction, never the unconditional
-- 'Db.Forecast.ensureBaselineScenario' write transaction every @GET@
-- used to pay for regardless of whether it needed to seed anything.
renderPage :: Maybe Text -> Day -> Maybe ScenarioId -> Maybe ScenarioId -> Maybe Text -> Maybe Text -> ConnM (Html ())
renderPage hx today scenarioParam compareParam horizonParam err = do
  csrf <- askCsrfToken
  manifest <- askAssetManifest
  snap0 <- db (`Db.loadForecastSnapshot` dayToYearMonth today)
  (baseId, snap) <- case find (.isBaseline) snap0.scenarios of
    Just baseline -> pure (baseline.id, snap0)
    Nothing -> do
      newBaseId <- db Db.ensureBaselineScenario
      snap1 <- db (`Db.loadForecastSnapshot` dayToYearMonth today)
      pure (newBaseId, snap1)
  let settings = snap.settings
      scenarios = snap.scenarios
      (horizon, horizonText) = parseHorizonParam horizonParam
      stripItems = buildAccountsStrip snap.accounts snap.transactions
      project = simulateForecastWithSettings today horizon snap
  let renderTarget = renderTargetFromHx hx
      ctx = RenderCtx {csrf, manifest, settings}
  case resolveScenario scenarioParam baseId scenarios of
    Nothing ->
      pure (runView ctx (pageOrFragmentWithStrip renderTarget "Forecast" stripItems (relaxHtmlT (errorBanner (Just "No forecast scenario available.")))))
    Just viewed -> do
      let world = project viewed
          mCompareWorld = do
            cid <- compareParam
            cmp <- find ((== cid) . (.id)) scenarios
            if cmp.id == viewed.id then Nothing else pure (cmp, project cmp)
          diff = (\(_, cw) -> compareScenarios world cw) <$> mCompareWorld
          actualNetWorth = buildNetWorthSeries snap.accounts (trailingMonths today) snap.transactions
      pure
        ( runView ctx
            ( pageOrFragmentWithStrip renderTarget "Forecast" stripItems
                ( forecastContent
                    ForecastPageView
                      { err = err
                      , today = today
                      , horizon = horizon
                      , horizonText = horizonText
                      , scenarios = scenarios
                      , viewed = viewed
                      , compareId = (\(cmp, _) -> cmp.id) <$> mCompareWorld
                      , compareWorld = mCompareWorld
                      , world = world
                      , diff = diff
                      , accounts = snap.accounts
                      , categories = snap.categories
                      , rules = snap.rules
                      , actualNetWorth = actualNetWorth
                      }
                )
            )
        )

-- | The trailing 6 months up to and including @today@'s own month — the
-- historical window 'Api.View.Forecast.chartSection' draws as the solid
-- @.chart-line-actual@ segment (Track F §5.4).
trailingMonths :: Day -> [YearMonth]
trailingMonths today = reverse (take 6 (iterate prevYearMonth (dayToYearMonth today)))

-- | @3m|6m|12m|24m|5y|10y|20y@, defaulting (and falling back on
-- anything unparseable) to @6m@ — total, matching
-- 'Api.Monad.resolveViewedMonth'’s own "never error on bad input"
-- shape (Track F §2). Returns the already-canonical display text
-- alongside the parsed 'ForecastHorizon' so both the chosen horizon and
-- every hidden\/link-built @horizon=@ query value come from one place.
parseHorizonParam :: Maybe Text -> (ForecastHorizon, Text)
parseHorizonParam (Just "3m")  = (MonthlyRunway 3, "3m")
parseHorizonParam (Just "6m")  = (MonthlyRunway 6, "6m")
parseHorizonParam (Just "12m") = (MonthlyRunway 12, "12m")
parseHorizonParam (Just "24m") = (MonthlyRunway 24, "24m")
parseHorizonParam (Just "5y")  = (MultiYearNetWorth 5, "5y")
parseHorizonParam (Just "10y") = (MultiYearNetWorth 10, "10y")
parseHorizonParam (Just "20y") = (MultiYearNetWorth 20, "20y")
parseHorizonParam _            = (MonthlyRunway 6, "6m")

-- | @?scenario=@ if it names a real scenario, else Baseline, else
-- (defensively — never reachable once 'Db.Forecast.ensureBaselineScenario'
-- has run) whatever scenario happens to be first. 'Nothing' only when
-- @scenarios@ itself is empty.
resolveScenario :: Maybe ScenarioId -> ScenarioId -> [ForecastScenario] -> Maybe ForecastScenario
resolveScenario scenarioParam baseId scenarios =
  case scenarioParam >>= \sid -> find ((== sid) . (.id)) scenarios of
    Just s  -> Just s
    Nothing -> case find ((== baseId) . (.id)) scenarios of
      Just s  -> Just s
      Nothing -> case scenarios of
        (s : _) -> Just s
        []      -> Nothing

-- | Every simple mutation (toggle\/delete-scenario\/delete-event\/
-- add-event\/rate\/rule-override) re-renders the *same* scenario it
-- just acted on — the route's own 'Capture', not the form's
-- @ctxScenario@ (see 'ForecastContextForm'\'s own Haddock) — carrying
-- forward only the comparison scenario and horizon the toolbar had
-- selected.
-- | 'Right' carries the rendered fragment back at a plain success; AUDIT-45:
-- 'Left' now also carries it (alongside the real @422@ status to answer
-- with) rather than a handler getting back a bare @Html@ () with no way
-- to tell the two apart.
renderOutcome :: Maybe Text -> ScenarioId -> Maybe Text -> Text -> Either AppError () -> ConnM (Either (Int, Html ()) (Html ()))
renderOutcome hx sid ctxCompareRaw ctxHorizonRaw outcome = do
  today <- localToday
  let compareId = ctxCompareRaw >>= parsePositiveScenarioId
  case outcome of
    Left err -> do
      html <- renderPage hx today (Just sid) compareId (Just ctxHorizonRaw) (Just (appErrorText err))
      pure (Left (422, html))
    Right () -> Right <$> renderPage hx today (Just sid) compareId (Just ctxHorizonRaw) Nothing

nonBlank :: Text -> Maybe Text
nonBlank t = if Text.null (Text.strip t) then Nothing else Just t

-- | Creates a blank scenario, or clones an existing one
-- ('NewScenarioForm.cloneFromId') — unlike every other mutation here,
-- a successful create\/clone re-renders showing the *new* scenario
-- (rather than whatever was previously viewed), so the toolbar
-- immediately reflects what was just made.
createScenarioHandler :: Maybe Text -> NewScenarioForm -> AppM (Html ())
createScenarioHandler hx form = do
  outcome <- withConnEnv $ do
    today <- localToday
    let compareId = form.ctxCompare >>= parsePositiveScenarioId
    result <- runCreate
    case result of
      Left err -> do
        html <- renderPage hx today (parsePositiveScenarioId form.ctxScenario) compareId (Just form.ctxHorizon) (Just (appErrorText err))
        pure (Left (422, html))
      Right newId -> Right <$> renderPage hx today (Just newId) compareId (Just form.ctxHorizon) Nothing
  either (throwError . uncurry htmlStatus) pure outcome
  where
    runCreate :: ConnM (Either AppError ScenarioId)
    runCreate = case nonBlank =<< form.cloneFromId of
      Just t -> case parsePositiveScenarioId t of
        Nothing -> pure (Left (ErrForm "Unknown scenario to clone."))
        Just srcId -> do
          result <- db (\conn -> Db.cloneScenario conn srcId form.newScenarioName)
          pure $ case result of
            Left domainErr      -> Left (ErrDomain domainErr)
            Right Nothing       -> Left (ErrForm "Unknown scenario to clone.")
            Right (Just newId)  -> Right newId
      Nothing -> do
        result <- db (`Db.insertScenario` form.newScenarioName)
        pure (either (Left . ErrDomain) Right result)

toggleDiscretionaryHandler :: Maybe Text -> ScenarioId -> ForecastContextForm -> AppM (Html ())
toggleDiscretionaryHandler hx sid form = do
  outcome <- withConnEnv $ do
    db (`Db.toggleExcludeDiscretionary` sid)
    renderOutcome hx sid form.ctxCompare form.ctxHorizon (Right ())
  either (throwError . uncurry htmlStatus) pure outcome

-- | Deleting the scenario currently being viewed (the only one this
-- button ever targets, see 'Api.View.Forecast.deleteScenarioForm')
-- degrades cleanly afterward: 'renderOutcome' re-renders with
-- @scenarioParam = Just sid@, and 'resolveScenario' falls back to
-- Baseline once @sid@ no longer resolves to anything.
deleteScenarioHandler :: Maybe Text -> ScenarioId -> ForecastContextForm -> AppM (Html ())
deleteScenarioHandler hx sid form = do
  outcome <- withConnEnv $ do
    result <- db (`Db.deleteScenario` sid)
    renderOutcome hx sid form.ctxCompare form.ctxHorizon (either (Left . ErrDomain) Right result)
  either (throwError . uncurry htmlStatus) pure outcome

addEventHandler :: Maybe Text -> ScenarioId -> NewEventForm -> AppM (Html ())
addEventHandler hx sid form = do
  outcome <- withConnEnv $ do
    result <- runExceptT (parseAndInsertEvent sid form)
    renderOutcome hx sid form.ctxCompare form.ctxHorizon result
  either (throwError . uncurry htmlStatus) pure outcome

-- | AUDIT-38: parses every 'NewEventForm' field and resolves the right
-- 'ForecastAction' from @evActionKind@ ('parseEventAction') — both
-- pure, since nothing here touches the database. The write, via
-- 'Db.Forecast.insertForecastEvent', still does the
-- account\/category existence\/archived checks this parse alone can't
-- (same division of labor as 'Api.Recurring.parseRecurringForm').
parseAndInsertEvent :: ScenarioId -> NewEventForm -> ExceptT AppError ConnM ()
parseAndInsertEvent sid form = do
  (aid, draft) <- hoistEither (first ErrForm (parseNewEventForm form))
  _ <- dbE (\conn -> Db.insertForecastEvent conn sid aid draft)
  pure ()

-- | AUDIT-38: pure extraction of 'parseAndInsertEvent'’s whole parse
-- (previously inlined in 'ExceptT Text ConnM') — every field here is
-- a total parse against plain 'Text', with no 'ConnM' dependency.
parseNewEventForm :: NewEventForm -> Either Text (AccountId, ForecastEventDraft)
parseNewEventForm form = do
  aid <- maybe (Left "Unknown account.") Right (parsePositiveAccountId form.evAccountId)
  amt <- maybe (Left "Invalid amount.") Right (parsePositiveEuros form.evAmount)
  cadence <- maybe (Left "Invalid cadence.") Right (forecastCadenceFromText form.evCadence)
  startDate <- maybe (Left "Invalid start date.") Right (parseIsoDashedDate form.evStartDate)
  endDate <- case nonBlank =<< form.evEndDate of
    Nothing -> Right Nothing
    Just t  -> Just <$> maybe (Left "Invalid end date.") Right (parseIsoDashedDate t)
  day <- maybe (Left "Invalid expected day.") Right (parseStrictInt 1 31 form.evExpectedDay)
  dom <- first domainErrorText (mkDayOfMonth day)
  action <- parseEventAction form
  pure
    ( aid
    , ForecastEventDraft
        { name = form.evName
        , action = action
        , amount = amt
        , cadence = cadence
        , startDate = startDate
        , endDate = endDate
        , expectedDay = dom
        }
    )

parseEventAction :: NewEventForm -> Either Text ForecastAction
parseEventAction form = case form.evActionKind of
  "inflow" -> Right PlannedInflow
  "expense" -> PlannedExpense <$> maybe (Left "Unknown category.") Right (form.evCategoryId >>= parsePositiveCategoryId)
  "transfer" -> PlannedTransfer <$> maybe (Left "Unknown counterpart account.") Right (form.evCounterpartId >>= parsePositiveAccountId)
  _ -> Left "Invalid action kind."

deleteEventHandler :: Maybe Text -> ScenarioId -> ForecastEventId -> ForecastContextForm -> AppM (Html ())
deleteEventHandler hx sid eid form = do
  outcome <- withConnEnv $ do
    db (\conn -> Db.deleteForecastEvent conn sid eid)
    renderOutcome hx sid form.ctxCompare form.ctxHorizon (Right ())
  either (throwError . uncurry htmlStatus) pure outcome

upsertRateHandler :: Maybe Text -> ScenarioId -> RateForm -> AppM (Html ())
upsertRateHandler hx sid form = do
  outcome <- withConnEnv $ do
    result <- runExceptT (parseAndUpsertRate sid form)
    renderOutcome hx sid form.ctxCompare form.ctxHorizon result
  either (throwError . uncurry htmlStatus) pure outcome

-- | A blank 'RateForm.ratePercent' clears the rate
-- ('Db.Forecast.deleteAccountRate') rather than erroring — the "Save"
-- button doubles as "Clear" so the page needs no separate control for
-- it (see 'Api.View.Forecast.rateForm'\'s own placeholder text).
parseAndUpsertRate :: ScenarioId -> RateForm -> ExceptT AppError ConnM ()
parseAndUpsertRate sid form = do
  (aid, mBp) <- hoistEither (first ErrForm (parseRateForm form))
  case mBp of
    Nothing -> db (\conn -> Db.deleteAccountRate conn sid aid)
    Just bp -> do
      _ <- dbE (\conn -> Db.upsertAccountRate conn sid aid bp)
      pure ()

-- | AUDIT-38: pure extraction of 'parseAndUpsertRate'’s parse — a
-- blank @ratePercent@ is 'Nothing' (clear), not a parse failure.
parseRateForm :: RateForm -> Either Text (AccountId, Maybe BasisPoints)
parseRateForm form = do
  aid <- maybe (Left "Unknown account.") Right (parsePositiveAccountId form.rateAccountId)
  case nonBlank form.ratePercent of
    Nothing -> Right (aid, Nothing)
    Just t -> do
      bp <- maybe (Left "Invalid rate.") Right (parsePercentToBasisPoints t)
      Right (aid, Just bp)

upsertRuleOverrideHandler :: Maybe Text -> ScenarioId -> RuleOverrideForm -> AppM (Html ())
upsertRuleOverrideHandler hx sid form = do
  outcome <- withConnEnv $ do
    result <- runExceptT (parseAndUpsertOverride sid form)
    renderOutcome hx sid form.ctxCompare form.ctxHorizon result
  either (throwError . uncurry htmlStatus) pure outcome

-- | @ovPaused@ checked wins over @ovAmount@ (pausing a rule is the one
-- action that makes the amount field moot); otherwise a blank
-- @ovAmount@ clears any existing override
-- ('Db.Forecast.deleteRuleOverride') rather than erroring — same
-- "Save" doubles as "Clear" convention as 'parseAndUpsertRate'.
parseAndUpsertOverride :: ScenarioId -> RuleOverrideForm -> ExceptT AppError ConnM ()
parseAndUpsertOverride sid form = do
  (rid, choice) <- hoistEither (first ErrForm (parseRuleOverrideForm form))
  case choice of
    ClearRuleOverride -> db (\conn -> Db.deleteRuleOverride conn sid rid)
    PauseRuleOverride -> do
      _ <- dbE (\conn -> Db.upsertRuleOverride conn sid rid PauseRule)
      pure ()
    SetRuleOverrideAmount posAmt -> do
      _ <- dbE (\conn -> Db.upsertRuleOverride conn sid rid (OverrideAmount posAmt))
      pure ()

-- | AUDIT-38: the three things a 'RuleOverrideForm' can resolve to,
-- replacing 'parseAndUpsertOverride'’s old nested 'if'\/'case' with a
-- value 'parseRuleOverrideForm' alone decides.
data RuleOverrideChoice
  = ClearRuleOverride
  | PauseRuleOverride
  | SetRuleOverrideAmount PositiveCents

parseRuleOverrideForm :: RuleOverrideForm -> Either Text (RecurringRuleId, RuleOverrideChoice)
parseRuleOverrideForm form = do
  rid <- maybe (Left "Unknown recurring rule.") Right (parsePositiveRecurringRuleId form.ovRuleId)
  choice <-
    if isJust form.ovPaused
      then Right PauseRuleOverride
      else case nonBlank =<< form.ovAmount of
        Nothing -> Right ClearRuleOverride
        Just t -> do
          amt <- maybe (Left "Invalid amount.") Right (parsePositiveEuros t)
          posAmt <- maybe (Left "Invalid amount.") Right (mkPositiveCents amt)
          Right (SetRuleOverrideAmount posAmt)
  Right (rid, choice)

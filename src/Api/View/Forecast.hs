-- | Lucid rendering for @\/forecast@ (Track F Step F-2), extracted out
-- of 'Api.Forecast' so that module stays HTTP translation only
-- (AUDIT-28 convention, same as every other @Api.View.*@ module).
--
-- Every mutating @\<form\>@ here goes through 'Api.Html.hxPostForm_'
-- (@morph:outerHTML@ against @#forecast-content@) and carries the
-- currently-viewed scenario\/compare\/horizon forward via 'ctxHidden'
-- (the same "hidden context field" shape 'Api.Budget'\'s own
-- @returnMonth@ uses) so a mutation's own re-render lands back on
-- whatever the toolbar had selected, never silently resetting to the
-- baseline scenario or the default horizon.

module Api.View.Forecast
  ( ForecastPageView (..)
  , forecastContent
  ) where

import Control.Monad (unless, when)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day)
import Lucid
import Lucid.Base (relaxHtmlT)

import Api.Html (errorBanner, hxConfirm_, hxPostForm_, inputmode_)
import Domain.Money (basisPointsToPercentText)
import Domain.Settings (NumberLocale, formatMoney)
import Api.Svg (continuationChart, scaleToRange)
import Api.View.Common
  ( View
  , askCsrf
  , askLocale
  , askRenderCtx
  , runView
  , idKeyText
  , accountNameMap
  , categoryNameMap
  , kpiCard
  , lookupNameOrDash
  , tableWrapper
  )
import Domain.Account (Account, isArchived, isOnBudget)
import Domain.Category (Category)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastCadence (..)
  , ForecastEvent
  , ForecastHorizon (..)
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , ProjectedMonth (..)
  , ProjectedWorld (..)
  , ScenarioDiff (..)
  , forecastCadenceToText
  )
import Domain.Recurring (RecurringRule, isArchivedRecurringRule)
import Domain.Report (NetWorthPoint (..))
import Domain.Types
  ( AccountId
  , CategoryId
  , ScenarioId
  , centsValue
  , dayOfMonthToInt
  , positiveCentsToCents
  , yearMonthToText
  , zeroCents
  )
import Domain.Validation (nonEmptyNameToText)

-- | 'forecastContent''s whole request-scoped render context (MOD-3b),
-- bundled so 'Api.Forecast''s several render call sites don't have to
-- line up a dozen positional arguments by hand.
data ForecastPageView = ForecastPageView
  { err            :: Maybe Text
  , today          :: Day
  , horizon        :: ForecastHorizon
  , horizonText    :: Text
  , scenarios      :: [ForecastScenario]
  , viewed         :: ForecastScenario
  , compareId      :: Maybe ScenarioId
  , compareWorld   :: Maybe (ForecastScenario, ProjectedWorld)
  , world          :: ProjectedWorld
  , diff           :: Maybe ScenarioDiff
  , accounts       :: [Account]
  , categories     :: [Category]
  , rules          :: [RecurringRule]
  , actualNetWorth :: [NetWorthPoint]
  }

-- | The page\/fragment body for @\/forecast@ — see
-- 'Api.Forecast.renderPage'.
forecastContent :: ForecastPageView -> View
forecastContent view = div_ [id_ "forecast-content"] $ do
  relaxHtmlT (errorBanner view.err)
  scenarioToolbar view
  kpiCards view
  relaxHtmlT (overdraftBanner view)
  relaxHtmlT (h2_ "Net Worth Trajectory")
  relaxHtmlT (chartSection view)
  breakdownSection view
  relaxHtmlT (h2_ "Planned Events")
  eventsSection view
  relaxHtmlT (h2_ "Account Growth Rates")
  ratesSection view
  relaxHtmlT (h2_ "Recurring Rules")
  ruleOverridesSection view

-- | Every hidden field every mutating form on this page carries
-- forward, so its own re-render lands back on whatever scenario\/
-- compare\/horizon the toolbar had selected.
ctxHidden :: ForecastPageView -> Html ()
ctxHidden view = do
  input_ [type_ "hidden", name_ "ctxScenario", value_ (idKeyText view.viewed.id)]
  case view.compareId of
    Nothing  -> mempty
    Just cid -> input_ [type_ "hidden", name_ "ctxCompare", value_ (idKeyText cid)]
  input_ [type_ "hidden", name_ "ctxHorizon", value_ view.horizonText]

-- * Scenario & horizon toolbar

-- | Scenario switcher + optional comparison scenario + horizon pills +
-- the "exclude discretionary subscriptions" toggle + clone\/create\/
-- delete scenario controls (Track F §5.4).
scenarioToolbar :: ForecastPageView -> View
scenarioToolbar view = do
  relaxHtmlT $ do
    form_ [method_ "get", action_ "/forecast"] $
      div_ [class_ "form-grid"] $ do
        select_ [name_ "scenario"] (mapM_ (scenarioOption view.viewed.id) view.scenarios)
        select_ [name_ "compare"] $ do
          option_ [value_ ""] "— no comparison —"
          mapM_ (compareOption view.compareId) (filter ((/= view.viewed.id) . (.id)) view.scenarios)
        input_ [type_ "hidden", name_ "horizon", value_ view.horizonText]
        button_ [type_ "submit"] "View"
    horizonPills view
  excludeDiscretionaryForm view
  cloneScenarioForm view
  unless view.viewed.isBaseline (deleteScenarioForm view)

scenarioOption :: ScenarioId -> ForecastScenario -> Html ()
scenarioOption current s =
  option_ (value_ (idKeyText s.id) : [selected_ "" | s.id == current]) (toHtml s.name)

compareOption :: Maybe ScenarioId -> ForecastScenario -> Html ()
compareOption current s =
  option_ (value_ (idKeyText s.id) : [selected_ "" | Just s.id == current]) (toHtml s.name)

-- | @3m | 6m | 12m | 24m | 5y | 10y | 20y@ — plain @\<a href=...\>@
-- pills (never a form submit), same shape as
-- 'Api.View.Reports.reportsNav''s own range pills.
horizonPills :: ForecastPageView -> Html ()
horizonPills view = ul_ [class_ "month-nav"] (mapM_ pill horizonChoices)
  where
    pill :: Text -> Html ()
    pill h
      | h == view.horizonText = li_ (strong_ (toHtml (horizonLabel h)))
      | otherwise = li_ (a_ [href_ (forecastLink view.viewed.id view.compareId h)] (toHtml (horizonLabel h)))

horizonChoices :: [Text]
horizonChoices = ["3m", "6m", "12m", "24m", "5y", "10y", "20y"]

horizonLabel :: Text -> Text
horizonLabel h = case Text.unsnoc h of
  Just (digits, 'm') -> digits <> " mo"
  Just (digits, 'y') -> digits <> " yr"
  _                  -> h

forecastLink :: ScenarioId -> Maybe ScenarioId -> Text -> Text
forecastLink sid mCompare h =
  "/forecast?scenario=" <> idKeyText sid <> compareSuffix <> "&horizon=" <> h
  where
    compareSuffix = maybe "" (\cid -> "&compare=" <> idKeyText cid) mCompare

excludeDiscretionaryForm :: ForecastPageView -> View
excludeDiscretionaryForm view = do
  csrf <- askCsrf
  relaxHtmlT $
    hxPostForm_ csrf path "#forecast-content" $ do
      ctxHidden view
      button_ [type_ "submit", class_ "secondary outline btn-sm"] (toHtml label)
  where
    path = "/forecast/scenarios/" <> idKeyText view.viewed.id <> "/toggle-discretionary"
    label :: Text
    label =
      if view.viewed.excludeDiscretionary
        then "Discretionary subscriptions excluded (include them)"
        else "Exclude discretionary subscriptions"

cloneScenarioForm :: ForecastPageView -> View
cloneScenarioForm view = do
  csrf <- askCsrf
  relaxHtmlT $
    hxPostForm_ csrf "/forecast/scenarios" "#forecast-content" $
      div_ [class_ "form-grid"] $ do
        ctxHidden view
        input_ [type_ "text", name_ "newScenarioName", placeholder_ "New scenario name"]
        select_ [name_ "cloneFromId"] $ do
          option_ [value_ ""] "(blank scenario)"
          mapM_ (\s -> option_ [value_ (idKeyText s.id)] (toHtml ("Clone " <> s.name))) view.scenarios
        button_ [type_ "submit"] "Create Scenario"

deleteScenarioForm :: ForecastPageView -> View
deleteScenarioForm view = do
  csrf <- askCsrf
  relaxHtmlT $
    hxPostForm_ csrf path "#forecast-content" $ do
      ctxHidden view
      button_
        [type_ "submit", class_ "secondary outline btn-sm btn-danger", hxConfirm_ "Delete this scenario?"]
        "Delete Scenario"
  where
    path = "/forecast/scenarios/" <> idKeyText view.viewed.id <> "/delete"

-- * KPI cards

-- | Emergency Runway, Lowest Projected Balance, End-of-Horizon Net
-- Worth (+ delta vs. a comparison scenario), and Overdraft\/Shortfall
-- warnings (Track F §5.4).
kpiCards :: ForecastPageView -> View
kpiCards view = div_ [class_ "kpi-grid"] $ do
  relaxHtmlT (kpiCard "Emergency Runway" (runwayText view.world.emergencyRunwayTenths))
  lowestBalanceCard view
  netWorthCard view
  relaxHtmlT (kpiCard "Overdraft Months / Category Shortfalls" (Text.pack (show view.world.overdraftMonths) <> " / " <> Text.pack (show view.world.categoryShortfalls)))

runwayText :: Maybe Int -> Text
runwayText Nothing = "—"
runwayText (Just tenths) = Text.pack (show (tenths `div` 10)) <> "." <> Text.pack (show (tenths `mod` 10)) <> " months"

lowestBalanceCard :: ForecastPageView -> View
lowestBalanceCard view = do
  locale <- askLocale
  relaxHtmlT $
    div_ [class_ "kpi-card"] $ do
      span_ [class_ "kpi-label"] "Lowest Projected Balance"
      case view.world.lowestAccountBalance of
        Nothing -> span_ [class_ "kpi-value"] "—"
        Just (aid, ym, bal) -> do
          span_ [class_ "kpi-value"] (toHtml (formatMoney locale bal))
          span_ [class_ "kpi-change"] (toHtml (lookupNameOrDash accMap aid <> " · " <> yearMonthToText ym))
  where
    accMap = accountNameMap view.accounts

-- | A 5th child inside @div_ [class_ "kpi-grid"]@ would break its fixed
-- 4-column CSS grid (TF2-02) — rendered as its own sibling right after
-- 'kpiCards' instead.
overdraftBanner :: ForecastPageView -> Html ()
overdraftBanner view = when overdrawn (errorBanner (Just "Projected to go into overdraft."))
  where
    overdrawn = maybe False (\(_, _, bal) -> bal < zeroCents) view.world.lowestAccountBalance

netWorthCard :: ForecastPageView -> View
netWorthCard view = do
  locale <- askLocale
  relaxHtmlT $
    div_ [class_ "kpi-card"] $ do
      span_ [class_ "kpi-label"] (toHtml ("End-of-Horizon Net Worth (" <> view.horizonText <> ")"))
      span_ [class_ "kpi-value"] (toHtml (formatMoney locale view.world.endNetWorth))
      case view.diff of
        Nothing -> mempty
        Just d -> span_ [class_ ("kpi-change " <> signClass d.endNetWorthDelta)] (toHtml ("vs comparison: " <> signedEuro locale d.endNetWorthDelta))
  where
    signClass c = if c >= zeroCents then "positive" else "negative"
    signedEuro loc c = (if c >= zeroCents then "+" else "") <> formatMoney loc c

-- * Chart

-- | The zero-JS continuation chart (trailing actual net worth joined to
-- the dashed projection, plus an optional comparison line) — see
-- 'Api.Svg.continuationChart'.
chartSection :: ForecastPageView -> Html ()
chartSection view
  | null actualPts && null projPts = p_ "No data yet to chart."
  | otherwise = figure_ (continuationChart "forecast-chart" titleText descText chartW chartH actualPts projPts comparePts)
  where
    chartW, chartH :: Integer
    chartW = 1000
    chartH = 280

    actualMonths = view.actualNetWorth
    projMonths = view.world.months
    nActual = length actualMonths
    joinIndex = max 0 (nActual - 1)
    totalSteps = max 1 (joinIndex + length projMonths)
    xStep = chartW `div` fromIntegral totalSteps

    allValues =
      map (.netWorth) actualMonths
        ++ map (.netWorth) projMonths
        ++ maybe [] (map (.netWorth) . (.months) . snd) view.compareWorld
    domainMin = foldl' min zeroCents allValues
    domainMax = foldl' max zeroCents allValues
    centsI = toInteger . centsValue
    yFor v = scaleToRange (centsI domainMin, centsI domainMax) (chartH, 0) (centsI v)

    actualPts = [(fromIntegral i * xStep, yFor pt.netWorth) | (i, pt) <- zip [0 :: Int ..] actualMonths]

    -- The shared vertex every dashed line below continues from: the
    -- *actual* net worth at the join month, never the projected one for
    -- that same month (which usually differs — TF2-02 — whenever the
    -- current month still has future bills/events/interest left to
    -- apply), so 'Api.Svg.continuationChart''s own "the join reads as
    -- one continuous line" contract holds even then.
    joinVertex :: Maybe (Integer, Integer)
    joinVertex = case reverse actualMonths of
      [] -> Nothing
      lastActual : _ -> Just (fromIntegral joinIndex * xStep, yFor lastActual.netWorth)

    continueFrom :: [ProjectedMonth] -> [(Integer, Integer)]
    continueFrom months = case joinVertex of
      Nothing -> [(fromIntegral i * xStep, yFor pt.netWorth) | (i, pt) <- zip [0 :: Int ..] months]
      Just v  -> v : [(fromIntegral (joinIndex + 1 + i) * xStep, yFor pt.netWorth) | (i, pt) <- zip [0 :: Int ..] months]

    projPts = continueFrom projMonths
    comparePts = continueFrom . (.months) . snd <$> view.compareWorld

    titleText = "Net worth: trailing actuals into the " <> view.horizonText <> " projection"
    descText =
      "A solid line of trailing actual net worth joined to a dashed projected trajectory"
        <> maybe "" (const ", with a second dashed line for the comparison scenario") view.compareWorld
        <> "."

-- * Monthly / yearly breakdown table

breakdownSection :: ForecastPageView -> View
breakdownSection view
  | null rows = relaxHtmlT (p_ "No projected months in this horizon.")
  | otherwise = do
      locale <- askLocale
      relaxHtmlT $
        tableWrapper "Forecast breakdown" $
          table_ $ do
            thead_ $
              tr_ $ do
                th_ "Month"
                th_ [class_ "amount"] "On-Budget Cash"
                th_ [class_ "amount"] "Tracking Assets"
                th_ [class_ "amount"] "Tracking Debts"
                th_ [class_ "amount"] "Net Worth"
                th_ [class_ "amount"] "Interest"
            tbody_ (mapM_ (breakdownRow locale) rows)
  where
    rows = case view.horizon of
      MultiYearNetWorth _ -> yearlySnapshots view.world.months
      MonthlyRunway _     -> view.world.months

breakdownRow :: NumberLocale -> ProjectedMonth -> Html ()
breakdownRow locale pm = tr_ $ do
  td_ (toHtml (yearMonthToText pm.month))
  td_ [class_ "amount"] (toHtml (formatMoney locale pm.onBudgetCash))
  td_ [class_ "amount"] (toHtml (formatMoney locale pm.trackingAssets))
  td_ [class_ "amount"] (toHtml (formatMoney locale pm.trackingDebts))
  td_ [class_ "amount"] (toHtml (formatMoney locale pm.netWorth))
  td_ [class_ "amount"] (toHtml (formatMoney locale pm.interestEarned))

-- | One snapshot per distinct calendar year — the last projected month
-- seen for that year, since @months@ always arrives ascending in time.
yearlySnapshots :: [ProjectedMonth] -> [ProjectedMonth]
yearlySnapshots months = Map.elems (Map.fromListWith const [(pm.month.year, pm) | pm <- months])

-- * Planned events

eventsSection :: ForecastPageView -> View
eventsSection view = do
  eventsTable view
  addEventForm view

eventsTable :: ForecastPageView -> View
eventsTable view
  | null view.viewed.events = relaxHtmlT (p_ "No planned events yet.")
  | otherwise = do
      ctx <- askRenderCtx
      relaxHtmlT $
        tableWrapper "Planned events" $
          table_ $ do
            thead_ $
              tr_ $ do
                th_ "Name"
                th_ "Action"
                th_ [class_ "amount"] "Amount"
                th_ "Cadence"
                th_ "Starts"
                th_ "Ends"
                th_ "Day"
                th_ "Actions"
            tbody_ (runView ctx (mapM_ (eventRow view accMap catMap) view.viewed.events))
  where
    accMap = accountNameMap view.accounts
    catMap = categoryNameMap view.categories

eventRow :: ForecastPageView -> Map.Map AccountId Text -> Map.Map CategoryId Text -> ForecastEvent -> View
eventRow view accMap catMap ev = tr_ $ do
  locale <- askLocale
  relaxHtmlT $ do
    td_ (toHtml (nonEmptyNameToText ev.name))
    td_ (toHtml (actionSummary accMap catMap ev.action))
    td_ [class_ "amount"] (toHtml (formatMoney locale (positiveCentsToCents ev.amount)))
    td_ (toHtml (forecastCadenceToText ev.cadence))
    td_ (toHtml (Text.pack (show ev.startDate)))
    td_ (toHtml (maybe "—" (Text.pack . show) ev.endDate))
    td_ (toHtml (Text.pack (show (dayOfMonthToInt ev.expectedDay))))
  td_ (deleteEventForm view ev)

actionSummary :: Map.Map AccountId Text -> Map.Map CategoryId Text -> ForecastAction -> Text
actionSummary _ _ PlannedInflow = "Inflow"
actionSummary _ catMap (PlannedExpense cid) = "Expense -> " <> lookupNameOrDash catMap cid
actionSummary accMap _ (PlannedTransfer aid) = "Transfer -> " <> lookupNameOrDash accMap aid

deleteEventForm :: ForecastPageView -> ForecastEvent -> View
deleteEventForm view ev = do
  csrf <- askCsrf
  relaxHtmlT $
    hxPostForm_ csrf path "#forecast-content" $ do
      ctxHidden view
      button_ [type_ "submit", class_ "secondary outline btn-sm"] "Delete"
  where
    path = "/forecast/scenarios/" <> idKeyText view.viewed.id <> "/events/" <> idKeyText ev.id <> "/delete"

addEventForm :: ForecastPageView -> View
addEventForm view = do
  csrf <- askCsrf
  relaxHtmlT $
    div_ [class_ "form-card"] $
      hxPostForm_ csrf path "#forecast-content" $
        div_ [class_ "form-grid"] $ do
          ctxHidden view
          input_ [type_ "text", name_ "evName", placeholder_ "Name"]
          select_ [name_ "evActionKind"] $ do
            option_ [value_ "inflow"] "Inflow"
            option_ [value_ "expense"] "Expense"
            option_ [value_ "transfer"] "Transfer"
          select_ [name_ "evAccountId"] (mapM_ accountOption activeAccounts)
          select_ [name_ "evCategoryId"] $ do
            option_ [value_ ""] "(for Expense only)"
            mapM_ categoryOption view.categories
          select_ [name_ "evCounterpartId"] $ do
            option_ [value_ ""] "(for Transfer only)"
            mapM_ accountOption activeAccounts
          input_ [type_ "text", name_ "evAmount", placeholder_ "Amount (EUR)", inputmode_ "decimal"]
          select_ [name_ "evCadence"] (mapM_ cadenceOption [ForecastOnce, ForecastMonthly, ForecastQuarterly, ForecastAnnual])
          input_ [type_ "text", name_ "evStartDate", placeholder_ "Start date (YYYY-MM-DD)"]
          input_ [type_ "text", name_ "evEndDate", placeholder_ "End date (optional)"]
          input_ [type_ "text", name_ "evExpectedDay", placeholder_ "Expected day (1-31)"]
          button_ [type_ "submit"] "Add Event"
  where
    path = "/forecast/scenarios/" <> idKeyText view.viewed.id <> "/events"
    activeAccounts = filter (not . isArchived) view.accounts
    accountOption :: Account -> Html ()
    accountOption a = option_ [value_ (idKeyText a.id)] (toHtml a.name)
    categoryOption :: Category -> Html ()
    categoryOption c = option_ [value_ (idKeyText c.id)] (toHtml c.name)

cadenceOption :: ForecastCadence -> Html ()
cadenceOption c = option_ [value_ (forecastCadenceToText c)] (toHtml (forecastCadenceToText c))

-- * Account growth rates

ratesSection :: ForecastPageView -> View
ratesSection view
  | null activeAccounts = relaxHtmlT (p_ "No accounts yet.")
  | otherwise = do
      ctx <- askRenderCtx
      relaxHtmlT $
        tableWrapper "Account growth rates" $
          table_ $ do
            thead_ $
              tr_ $ do
                th_ "Account"
                th_ [class_ "amount"] "Annual Rate"
                th_ "Set Rate"
            tbody_ (runView ctx (mapM_ (rateRow view) activeAccounts))
  where
    activeAccounts = filter (not . isArchived) view.accounts

rateRow :: ForecastPageView -> Account -> View
rateRow view acc = tr_ $ do
  relaxHtmlT $ do
    td_ (toHtml (acc.name <> budgetSuffix))
    td_ [class_ "amount"] (toHtml (maybe "—" basisPointsToPercentText (Map.lookup acc.id view.viewed.accountRates)))
  td_ (rateForm view acc)
  where
    budgetSuffix :: Text
    budgetSuffix = if isOnBudget acc then "" else " (tracking)"

rateForm :: ForecastPageView -> Account -> View
rateForm view acc = do
  csrf <- askCsrf
  relaxHtmlT $
    hxPostForm_ csrf path "#forecast-content" $ do
      ctxHidden view
      input_ [type_ "hidden", name_ "rateAccountId", value_ (idKeyText acc.id)]
      input_ [type_ "text", name_ "ratePercent", placeholder_ "e.g. 4.50 (blank clears it)", inputmode_ "decimal"]
      button_ [type_ "submit", class_ "secondary outline btn-sm"] "Save"
  where
    path = "/forecast/scenarios/" <> idKeyText view.viewed.id <> "/rates"

-- * Recurring rule overrides

ruleOverridesSection :: ForecastPageView -> View
ruleOverridesSection view
  | null activeRules = relaxHtmlT (p_ "No recurring rules yet.")
  | otherwise = do
      ctx <- askRenderCtx
      relaxHtmlT $
        tableWrapper "Recurring rules" $
          table_ $ do
            thead_ $
              tr_ $ do
                th_ "Name"
                th_ "Category"
                th_ [class_ "amount"] "Amount"
                th_ "Status"
                th_ "Override"
            tbody_ (runView ctx (mapM_ (ruleOverrideRow view catMap) activeRules))
  where
    catMap = categoryNameMap view.categories
    activeRules = filter (not . isArchivedRecurringRule) view.rules

ruleOverrideRow :: ForecastPageView -> Map.Map CategoryId Text -> RecurringRule -> View
ruleOverrideRow view catMap rule = tr_ $ do
  locale <- askLocale
  relaxHtmlT $ do
    td_ (toHtml rule.name)
    td_ (toHtml (lookupNameOrDash catMap rule.categoryId))
    td_ [class_ "amount"] (toHtml (formatMoney locale (positiveCentsToCents rule.amount)))
    td_ (toHtml (overrideStatusText locale mOverride))
  td_ (ruleOverrideForm view rule mOverride)
  where
    mOverride = Map.lookup rule.id view.viewed.ruleOverrides

overrideStatusText :: NumberLocale -> Maybe ForecastRuleOverride -> Text
overrideStatusText _ Nothing = "Active"
overrideStatusText _ (Just PauseRule) = "Paused"
overrideStatusText locale (Just (OverrideAmount amt)) = "Override: " <> formatMoney locale (positiveCentsToCents amt)

ruleOverrideForm :: ForecastPageView -> RecurringRule -> Maybe ForecastRuleOverride -> View
ruleOverrideForm view rule mOverride = do
  csrf <- askCsrf
  relaxHtmlT $
    hxPostForm_ csrf path "#forecast-content" $ do
      ctxHidden view
      input_ [type_ "hidden", name_ "ovRuleId", value_ (idKeyText rule.id)]
      label_ $ do
        input_ (type_ "checkbox" : name_ "ovPaused" : value_ "true" : [checked_ | mOverride == Just PauseRule])
        " Pause"
      input_ [type_ "text", name_ "ovAmount", placeholder_ "Override amount (optional)", inputmode_ "decimal"]
      button_ [type_ "submit", class_ "secondary outline btn-sm"] "Save"
  where
    path = "/forecast/scenarios/" <> idKeyText view.viewed.id <> "/rule-overrides"

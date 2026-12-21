-- | Lucid rendering for @\/reports@ (AUDIT-28), extracted out of
-- 'Api.Reports' so that module stays HTTP translation only.
module Api.View.Reports
  ( ReportsPageView (..)
  , reportsContent
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Lucid
import Lucid.Base (relaxHtmlT)

import Api.Html (ariaLabel_, ariaLabelledby_, ariaPressed_)
import Domain.Money (basisPointsToPercentText)
import Domain.Settings (NumberLocale, formatMoney)
import Api.Svg
  ( desc_
  , g_
  , line_
  , points_
  , polyline_
  , rect_
  , rx_
  , scaleToRange
  , viewBox_
  , x1_
  , x2_
  , x_
  , y1_
  , y2_
  , y_
  )
import Api.View.Common (View, askLocale, categoryNameMap, groupNameMap, kpiCard, lookupNameOrDash)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Domain.Account (Account, isArchived, isOnBudget)
import Domain.Category (Category, CategoryGroup)
import Domain.Report
import Domain.Types
  ( CategoryGroupId
  , CategoryId
  , YearMonth
  , centsValue
  , negateCents
  , nextYearMonth
  , prevYearMonth
  , yearMonthToText
  , zeroCents
  )

-- | 'reportsContent''s 10 arguments, bundled (MOD-3b) so its own call
-- site in 'Api.Reports.reportsHandler' doesn't have to line up 10
-- positional arguments by hand.
data ReportsPageView = ReportsPageView
  { ym             :: YearMonth
  , range          :: Int
  , excludeOpening :: Bool
  , accounts       :: [Account]
  , snapshots      :: [AccountSnapshot]
  , categories     :: [Category]
  , groups         :: [CategoryGroup]
  , netWorth       :: [NetWorthPoint]
  , spending       :: [GroupSpending]
  , cashFlow       :: [CashFlowMonth]
  }

-- | The page body for @\/reports@ — see 'Api.Reports.reportsHandler'
-- (always a full page: @\/reports@ never mutates anything, so there's
-- no HTMX fragment branch here the way there is on
-- 'Api.Budget'\/'Api.Accounts').
reportsContent :: ReportsPageView -> View
reportsContent ReportsPageView {..} = do
  locale <- askLocale
  relaxHtmlT $
    div_ [id_ "reports-content"] $ do
      reportsNav ym range excludeOpening
      kpiCards locale netWorth

      h2_ "Net Worth"
      netWorthChart locale netWorth
      accountSnapshotTable locale ym accounts snapshots

      h2_ "Monthly Spending"
      spendingSection locale categories groups ym spending

      h2_ "Cash Flow & Savings Rate"
      cashFlowTable locale excludeOpening cashFlow

-- | @\<- Prev | YYYY-MM | Next -\>@ plus the range (6\/12\/24 months)
-- and opening-balance toggle — every link carries the other two
-- parameters forward, so switching the month never silently resets the
-- range or the toggle (and vice versa). Reuses the @.month-nav@ pill
-- styling 'Api.View.Common.monthNav' already established rather than
-- adding a near-identical class.
reportsNav :: YearMonth -> Int -> Bool -> Html ()
reportsNav ym range excludeOpening =
  div_ [class_ "reports-toolbar"] $ do
    ul_ [class_ "month-nav"] $ do
      li_ (a_ [href_ (reportsLink (prevYearMonth ym) range excludeOpening)] "<- Prev")
      li_ (toHtml (yearMonthToText ym))
      li_ (a_ [href_ (reportsLink (nextYearMonth ym) range excludeOpening)] "Next ->")
    ul_ [class_ "month-nav"] (mapM_ rangeOption [6, 12, 24])
    a_
      [ href_ (reportsLink ym range (not excludeOpening))
      , role_ "button"
      , class_ "outline btn-sm"
      , ariaPressed_ (if excludeOpening then "true" else "false")
      ]
      (toHtml toggleLabel)
  where
    rangeOption :: Int -> Html ()
    rangeOption r
      | r == range = li_ (strong_ (toHtml (Text.pack (show r) <> " mo")))
      | otherwise   = li_ (a_ [href_ (reportsLink ym r excludeOpening)] (toHtml (Text.pack (show r) <> " mo")))
    toggleLabel :: Text
    toggleLabel =
      if excludeOpening
        then "Cash flow: opening-balance inflows excluded (show them)"
        else "Cash flow: opening-balance inflows included (exclude them)"

reportsLink :: YearMonth -> Int -> Bool -> Text
reportsLink m range excludeOpening =
  "/reports?month=" <> yearMonthToText m <> "&range=" <> Text.pack (show range)
    <> if excludeOpening then "&excludeOpening=true" else ""

-- | A total "last element", without 'Prelude.last' (CLAUDE.md "Total
-- functions only").
lastOf :: [a] -> Maybe a
lastOf = foldl' (\_ x -> Just x) Nothing

kpiCards :: NumberLocale -> [NetWorthPoint] -> Html ()
kpiCards locale points = div_ [class_ "kpi-grid"] $
  case lastOf points of
    Nothing     -> p_ "No data yet for this period."
    Just latest -> do
      kpiCard "Total Net Worth" (formatMoney locale latest.netWorth)
      kpiCard "On-Budget Liquid Cash" (formatMoney locale latest.onBudgetCash)
      kpiCard "Tracking Investments/Assets" (formatMoney locale latest.trackingAssets)
      kpiCard "Total Debts/Liabilities" (formatMoney locale latest.totalDebts)
      periodChangeCard locale firstPoint latest
  where
    firstPoint = case points of
      (p0 : _) -> Just p0
      []       -> Nothing

-- | The one KPI card with a sign-colored secondary line: the absolute
-- change over the whole selected window (latest minus the window's
-- first point) alongside its percentage, when the first point's net
-- worth was positive (a percentage of a zero or negative starting net
-- worth has no sensible sign to show).
periodChangeCard :: NumberLocale -> Maybe NetWorthPoint -> NetWorthPoint -> Html ()
periodChangeCard locale firstPoint latest = div_ [class_ "kpi-card"] $ do
  span_ [class_ "kpi-label"] "Period Change"
  span_ [class_ "kpi-value"] (toHtml (maybe "—" (formatMoney locale) change))
  case pct of
    Nothing -> mempty
    Just bp -> span_ [class_ ("kpi-change " <> signClass bp)] (toHtml (basisPointsToPercentText bp))
  where
    change = fmap (\p0 -> latest.netWorth <> negateCents p0.netWorth) firstPoint
    pct = case firstPoint of
      Just p0 | p0.netWorth > zeroCents -> fmap (`ratioBasisPoints` p0.netWorth) change
      _                                    -> Nothing
    signClass bp = if basisPointsValue bp >= 0 then "positive" else "negative"

-- | Inline @\<svg viewBox="0 0 1000 280"\>@: stacked bars per month
-- (on-budget cash, then tracking assets, both above the zero baseline;
-- debts below it) with a @\<polyline\>@ tracking total net worth across
-- the top. See @docs\/phases\/track-d-reporting-spec.md@ §2.1.
netWorthChart :: NumberLocale -> [NetWorthPoint] -> Html ()
netWorthChart locale points
  | null points = p_ "No net worth data for this period."
  | otherwise =
      figure_ $
        svg_
          [ viewBox_ 0 0 chartW chartH
          , class_ "chart-networth"
          , role_ "img"
          , ariaLabelledby_ "networth-chart-title networth-chart-desc"
          ]
          $ do
            title_ [id_ "networth-chart-title"] "Net worth over time"
            desc_
              [id_ "networth-chart-desc"]
              "Stacked on-budget cash and tracking assets above the baseline, debts below, with a line tracking total net worth across the selected months."
            line_ [x1_ 0, y1_ y0, x2_ chartW, y2_ y0, class_ "chart-zero-line"]
            mapM_ monthGroup (zip points xCenters)
            polyline_ [points_ linePts, class_ "chart-line"]
  where
    chartW, chartH :: Integer
    chartW = 1000
    chartH = 280

    n = length points
    stepX = chartW `div` fromIntegral (max 1 n)
    xCenters = [fromIntegral i * stepX + stepX `div` 2 | i <- [0 .. n - 1]]
    barWidth = max 2 (stepX * 3 `div` 4)

    cashTopOf pt = max zeroCents pt.onBudgetCash
    stackTopOf pt = cashTopOf pt <> pt.trackingAssets
    debtBottomOf pt = pt.totalDebts

    domainCandidates = concatMap (\pt -> [debtBottomOf pt, stackTopOf pt, pt.netWorth]) points
    domainMin = foldl' min zeroCents domainCandidates
    domainMax = foldl' max zeroCents domainCandidates
    centsI = toInteger . centsValue
    yFor value = scaleToRange (centsI domainMin, centsI domainMax) (chartH, 0) (centsI value)
    y0 = yFor zeroCents

    monthGroup (pt, xCenter) = g_ [] $ do
      title_ (toHtml (monthTooltip pt))
      rect_ [x_ (xCenter - barWidth `div` 2), y_ (yFor (cashTopOf pt)), pxWidth_ barWidth, pxHeight_ (y0 - yFor (cashTopOf pt)), rx_ 1, class_ "chart-bar-cash"]
      rect_ [x_ (xCenter - barWidth `div` 2), y_ (yFor (stackTopOf pt)), pxWidth_ barWidth, pxHeight_ (yFor (cashTopOf pt) - yFor (stackTopOf pt)), rx_ 1, class_ "chart-bar-tracking"]
      rect_ [x_ (xCenter - barWidth `div` 2), y_ y0, pxWidth_ barWidth, pxHeight_ (yFor (debtBottomOf pt) - y0), rx_ 1, class_ "chart-bar-debt"]

    linePts = [(xCenter, yFor pt.netWorth) | (pt, xCenter) <- zip points xCenters]

    monthTooltip pt =
      yearMonthToText pt.month <> ": Net Worth " <> formatMoney locale pt.netWorth <> changeSuffix
      where
        changeSuffix = maybe "" (\c -> " (" <> signedEuro c <> ")") pt.monthlyChange
        signedEuro c = (if c >= zeroCents then "+" else "") <> formatMoney locale c

-- | Current (viewed-month) balance per account, grouped into on-budget
-- vs. tracking, hiding an archived account only if its balance was
-- zero at *every* month in the selected window (spec §2.1) — a
-- non-archived account is always shown, even sitting at €0 right now.
-- Does zero ledger filtering/summing itself (AUDIT-31): every balance
-- comes straight out of @snapshots@, already computed once by
-- 'Domain.Report.buildAccountSnapshots'.
accountSnapshotTable :: NumberLocale -> YearMonth -> [Account] -> [AccountSnapshot] -> Html ()
accountSnapshotTable locale ym accounts snapshots =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Account snapshot"] $
    table_ $ do
      thead_ $ tr_ $ do
        th_ "Account"
        th_ [class_ "amount"] "Balance"
      tbody_ $ do
        unless (null onBudgetVisible) $ do
          tr_ [class_ "group-header"] (th_ [colspan_ "2"] "On-Budget Cash")
          mapM_ accountRow onBudgetVisible
        unless (null trackingVisible) $ do
          tr_ [class_ "group-header"] (th_ [colspan_ "2"] "Tracking Accounts")
          mapM_ accountRow trackingVisible
  where
    snapshotIndex = Map.fromList [(s.accountId, s) | s <- snapshots]
    balanceAt m aid = fromMaybe zeroCents (Map.lookup aid snapshotIndex >>= lookup m . (.balances))
    everNonZero aid = maybe False (any ((/= zeroCents) . snd) . (.balances)) (Map.lookup aid snapshotIndex)
    visible a = not (isArchived a) || everNonZero a.id
    visibleAccounts = filter visible accounts
    onBudgetVisible = filter isOnBudget visibleAccounts
    trackingVisible = filter (not . isOnBudget) visibleAccounts

    accountRow :: Account -> Html ()
    accountRow a = tr_ $ do
      td_ (toHtml a.name)
      td_ [class_ "amount"] (toHtml (formatMoney locale (balanceAt ym a.id)))

-- | The horizontal proportion bar plus one expandable @\<details open\>@
-- section per 'CategoryGroup' with no activity in @ym@ omitted entirely
-- (spec §2.2).
spendingSection :: NumberLocale -> [Category] -> [CategoryGroup] -> YearMonth -> [GroupSpending] -> Html ()
spendingSection locale categories groups ym breakdown
  | null visibleGroups = p_ (toHtml ("No categorized spending in " <> yearMonthToText ym <> "."))
  | otherwise = do
      spendingBar groupMap visibleGroups
      mapM_ (groupDetails locale catMap groupMap) visibleGroups
  where
    visibleGroups = filter (not . null . (.categories)) breakdown
    catMap = categoryNameMap categories
    groupMap = groupNameMap groups

spendingBar :: Map CategoryGroupId Text -> [GroupSpending] -> Html ()
spendingBar groupMap visibleGroups =
  figure_ $
    svg_
      [viewBox_ 0 0 1000 32, class_ "chart-spend-bar", role_ "img", ariaLabelledby_ "spend-bar-title"]
      $ do
        title_ [id_ "spend-bar-title"] "Spending by category group"
        mapM_ segmentFor (zip3 [0 :: Int ..] visibleGroups offsets)
  where
    shareWidth g = (toInteger (basisPointsValue g.shareBp) * 1000) `quot` 10000
    offsets = scanl (+) 0 (map shareWidth visibleGroups)
    segmentFor (idx, g, xOff) =
      g_ [] $ do
        title_ (toHtml (lookupNameOrDash groupMap g.groupId <> ": " <> basisPointsToPercentText g.shareBp))
        rect_ [x_ xOff, y_ 0, pxWidth_ (shareWidth g), pxHeight_ 32, class_ (paletteClass idx)]
    paletteClass idx = "chart-spend-" <> Text.pack (show (idx `mod` 6))

groupDetails :: NumberLocale -> Map CategoryId Text -> Map CategoryGroupId Text -> GroupSpending -> Html ()
groupDetails locale catMap groupMap g = details_ [open_ ""] $ do
  summary_ (toHtml summaryText)
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Category breakdown"] $
    table_ $ do
      thead_ $
        tr_ $ do
          th_ "Category"
          th_ [class_ "amount"] "Gross Outflow"
          th_ [class_ "amount"] "Refunds"
          th_ [class_ "amount"] "Net Spent"
          th_ [class_ "amount"] "% Share"
          th_ ""
      tbody_ (mapM_ (categoryRow locale catMap) g.categories)
  where
    summaryText =
      lookupNameOrDash groupMap g.groupId <> ": " <> formatMoney locale g.netSpent
        <> " (" <> basisPointsToPercentText g.shareBp <> ")"

categoryRow :: NumberLocale -> Map CategoryId Text -> CategorySpending -> Html ()
categoryRow locale catMap cs = tr_ $ do
  td_ (toHtml (lookupNameOrDash catMap cs.categoryId))
  td_ [class_ "amount"] (toHtml (formatMoney locale cs.grossOutflow))
  td_ [class_ "amount"] (toHtml (formatMoney locale cs.refunds))
  td_ [class_ "amount"] (toHtml (formatMoney locale cs.netSpent))
  td_ [class_ "amount"] (toHtml (basisPointsToPercentText cs.shareBp))
  td_ (smallProportionBar cs.shareBp)

-- | The small per-category inline proportion bar next to its % share —
-- purely decorative (the numeric column already carries the real
-- figure for screen readers), hence @role="presentation"@.
smallProportionBar :: BasisPoints -> Html ()
smallProportionBar bp =
  svg_ [pxWidth_ 120, pxHeight_ 10, viewBox_ 0 0 120 10, role_ "presentation"] $ do
    rect_ [x_ 0, y_ 0, pxWidth_ 120, pxHeight_ 10, class_ "spend-bar-track"]
    rect_ [x_ 0, y_ 0, pxWidth_ fillWidth, pxHeight_ 10, class_ "chart-bar-cash"]
  where
    fillWidth = (toInteger (basisPointsValue bp) * 120) `quot` 10000

cashFlowTable :: NumberLocale -> Bool -> [CashFlowMonth] -> Html ()
cashFlowTable locale excludeOpening cashFlow =
  div_ [class_ "table-wrapper", tabindex_ "0", role_ "region", ariaLabel_ "Cash flow and savings rate"] $ do
    p_ (toHtml openingNote)
    table_ $ do
      thead_ $
        tr_ $ do
          th_ "Month"
          th_ [class_ "amount"] "Inflows"
          th_ [class_ "amount"] "Net Categorized"
          th_ [class_ "amount"] "Net Cash Flow"
          th_ [class_ "amount"] "Savings Rate"
      tbody_ (mapM_ (cashFlowRow locale) cashFlow)
  where
    openingNote :: Text
    openingNote =
      if excludeOpening
        then "Opening-balance inflows (payee \"Opening Balance\") are excluded from Inflows below."
        else "Opening-balance inflows are included in Inflows below."

cashFlowRow :: NumberLocale -> CashFlowMonth -> Html ()
cashFlowRow locale cf = tr_ $ do
  td_ (toHtml (yearMonthToText cf.month))
  td_ [class_ "amount"] (toHtml (formatMoney locale cf.inflows))
  td_ [class_ "amount"] (toHtml (formatMoney locale cf.netCategorized))
  td_ [class_ "amount"] (toHtml (formatMoney locale cf.netCashFlow))
  td_ [class_ (Text.unwords (filter (not . Text.null) ["amount", rateClass]))] (toHtml rateText)
  where
    (rateText, rateClass) = case cf.savingsRateBp of
      Nothing -> ("—", "")
      Just bp -> (basisPointsToPercentText bp, if basisPointsValue bp >= 0 then "savings-rate positive" else "savings-rate negative")

pxWidth_ :: Integer -> Attribute
pxWidth_ = width_ . Text.pack . show

pxHeight_ :: Integer -> Attribute
pxHeight_ = height_ . Text.pack . show

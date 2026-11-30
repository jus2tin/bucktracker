-- | Routes and page for @\/reports@: zero-JS net-worth and monthly
-- spending reports (keep thin, HTTP translation only — CLAUDE.md
-- "Architecture"). All the actual aggregation lives in
-- 'Domain.Report'; this module only resolves query parameters, loads
-- the ledger once, and renders the result. See
-- @docs\/phases\/track-d-reporting-spec.md@.
module Api.Reports
  ( ReportsApi
  , reportsServer
  ) where

import Control.Monad (unless)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Read as TextRead
import Lucid
import Servant
import Servant.HTML.Lucid (HTML)

import Api.Html (ariaLabel_, page)
import Api.Monad (AppM, askCsrfToken, resolveViewedMonth, withConn)
import Api.Money (basisPointsToPercentText, centsToEuroText)
import Api.Svg
  ( ariaLabelledBy_
  , desc_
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
import qualified Db.Account as Db
import qualified Db.Category as Db
import qualified Db.Transaction as Db
import Db.Tx (withReadSnapshot)
import Domain.Account (Account, accId, accName, isArchived, isOnBudget)
import Domain.Budget (accountBalance)
import Domain.Category (Category, CategoryGroup, catId, catName, cgId, cgName)
import Domain.Report
import Domain.Transaction (Transaction, txDate)
import Domain.Types
  ( CategoryGroupId
  , CategoryId
  , YearMonth
  , centsValue
  , dayToYearMonth
  , negateCents
  , nextYearMonth
  , prevYearMonth
  , yearMonthToText
  , zeroCents
  )

type ReportsApi =
  "reports"
    :> QueryParam "month" Text
    :> QueryParam "range" Text
    :> QueryParam "excludeOpening" Text
    :> Get '[HTML] (Html ())

reportsServer :: ServerT ReportsApi AppM
reportsServer = reportsHandler

-- | Exactly one pool checkout per request (Track B §1.4), folding every
-- read into one 'withReadSnapshot' on the single 'Connection' 'withConn'
-- borrows — same shape as 'Api.Budget.listBudgetHandler'. @\/reports@
-- never mutates anything, so (unlike @\/budget@) there's no HTMX
-- fragment branch at all: every link here is a plain @\<a href=...\>@,
-- a full page load either way.
reportsHandler :: Maybe Text -> Maybe Text -> Maybe Text -> AppM (Html ())
reportsHandler monthParam rangeParam excludeOpeningParam = do
  csrf <- askCsrfToken
  withConn $ \conn -> do
    ym <- resolveViewedMonth monthParam
    let range = parseRange rangeParam
        excludeOpening = parseExcludeOpening excludeOpeningParam
        months = monthsWindow ym range
    withReadSnapshot conn $ do
      accounts <- Db.listAccounts conn
      groups <- Db.listCategoryGroups conn
      categories <- Db.listCategories conn
      txs <- Db.listAllTransactions conn
      let netWorth = buildNetWorthSeries accounts months txs
          spending = buildSpendingBreakdown accounts categories groups ym txs
          cashFlow = buildCashFlowSeries excludeOpening accounts months txs
      pure
        ( page csrf "Reports"
            ( reportsContent ym range excludeOpening accounts months txs categories groups netWorth spending cashFlow )
        )

-- | @?range=@: any whole number of months, defaulting (and falling
-- back on anything unparseable) to @12@, capped at @60@ server-side —
-- same "total fallback on bad input" shape as 'Api.Monad.resolveViewedMonth'.
parseRange :: Maybe Text -> Int
parseRange Nothing = 12
parseRange (Just t) = case TextRead.decimal t of
  Right (n, rest) | Text.null rest, n >= 1 -> min 60 n
  _                                        -> 12

-- | @?excludeOpening=true@ is the only value that turns the toggle on
-- — anything else (missing, @"false"@, garbage) behaves as off.
parseExcludeOpening :: Maybe Text -> Bool
parseExcludeOpening (Just "true") = True
parseExcludeOpening _             = False

-- | The trailing @n@ months up to and including @endMonth@, ascending
-- — what every 'Domain.Report' builder in this module is handed as its
-- @[YearMonth]@ window.
monthsWindow :: YearMonth -> Int -> [YearMonth]
monthsWindow endMonth n = reverse (take (max 1 n) (iterate prevYearMonth endMonth))

-- | A total "last element", without 'Prelude.last' (CLAUDE.md "Total
-- functions only").
lastOf :: [a] -> Maybe a
lastOf = foldl' (\_ x -> Just x) Nothing

reportsContent
  :: YearMonth -> Int -> Bool -> [Account] -> [YearMonth] -> [Transaction]
  -> [Category] -> [CategoryGroup] -> [NetWorthPoint] -> [GroupSpending] -> [CashFlowMonth]
  -> Html ()
reportsContent ym range excludeOpening accounts months txs categories groups netWorth spending cashFlow =
  div_ [id_ "reports-content"] $ do
    reportsNav ym range excludeOpening
    kpiCards netWorth

    h2_ "Net Worth"
    netWorthChart netWorth
    accountSnapshotTable ym months accounts txs

    h2_ "Monthly Spending"
    spendingSection categories groups ym spending

    h2_ "Cash Flow & Savings Rate"
    cashFlowTable excludeOpening cashFlow

-- | @\<- Prev | YYYY-MM | Next -\>@ plus the range (6\/12\/24 months)
-- and opening-balance toggle — every link carries the other two
-- parameters forward, so switching the month never silently resets the
-- range or the toggle (and vice versa). Reuses the @.month-nav@ pill
-- styling 'Api.Budget.monthNav' already established rather than adding
-- a near-identical class.
reportsNav :: YearMonth -> Int -> Bool -> Html ()
reportsNav ym range excludeOpening = do
  ul_ [class_ "month-nav"] $ do
    li_ (a_ [href_ (reportsLink (prevYearMonth ym) range excludeOpening)] "<- Prev")
    li_ (toHtml (yearMonthToText ym))
    li_ (a_ [href_ (reportsLink (nextYearMonth ym) range excludeOpening)] "Next ->")
  ul_ [class_ "month-nav"] (mapM_ rangeOption [6, 12, 24])
  p_ (a_ [href_ (reportsLink ym range (not excludeOpening))] (toHtml toggleLabel))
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

kpiCards :: [NetWorthPoint] -> Html ()
kpiCards points = div_ [class_ "kpi-grid"] $
  case lastOf points of
    Nothing     -> p_ "No data yet for this period."
    Just latest -> do
      kpiCard "Total Net Worth" (centsToEuroText (nwpNetWorth latest))
      kpiCard "On-Budget Liquid Cash" (centsToEuroText (nwpOnBudgetCash latest))
      kpiCard "Tracking Investments/Assets" (centsToEuroText (nwpTrackingAssets latest))
      kpiCard "Total Debts/Liabilities" (centsToEuroText (nwpTotalDebts latest))
      periodChangeCard firstPoint latest
  where
    firstPoint = case points of
      (p0 : _) -> Just p0
      []       -> Nothing

kpiCard :: Text -> Text -> Html ()
kpiCard label value = div_ [class_ "kpi-card"] $ do
  span_ [class_ "kpi-label"] (toHtml label)
  span_ [class_ "kpi-value"] (toHtml value)

-- | The one KPI card with a sign-colored secondary line: the absolute
-- change over the whole selected window (latest minus the window's
-- first point) alongside its percentage, when the first point's net
-- worth was positive (a percentage of a zero or negative starting net
-- worth has no sensible sign to show).
periodChangeCard :: Maybe NetWorthPoint -> NetWorthPoint -> Html ()
periodChangeCard firstPoint latest = div_ [class_ "kpi-card"] $ do
  span_ [class_ "kpi-label"] "Period Change"
  span_ [class_ "kpi-value"] (toHtml (maybe "—" centsToEuroText change))
  case pct of
    Nothing -> mempty
    Just bp -> span_ [class_ ("kpi-change " <> signClass bp)] (toHtml (basisPointsToPercentText bp))
  where
    change = fmap (\p0 -> nwpNetWorth latest <> negateCents (nwpNetWorth p0)) firstPoint
    pct = case firstPoint of
      Just p0 | nwpNetWorth p0 > zeroCents -> fmap (`ratioBasisPoints` nwpNetWorth p0) change
      _                                    -> Nothing
    signClass bp = if basisPointsValue bp >= 0 then "positive" else "negative"

-- | Inline @\<svg viewBox="0 0 1000 280"\>@: stacked bars per month
-- (on-budget cash, then tracking assets, both above the zero baseline;
-- debts below it) with a @\<polyline\>@ tracking total net worth across
-- the top. See @docs\/phases\/track-d-reporting-spec.md@ §2.1.
netWorthChart :: [NetWorthPoint] -> Html ()
netWorthChart points
  | null points = p_ "No net worth data for this period."
  | otherwise =
      figure_ $
        svg_
          [ viewBox_ 0 0 chartW chartH
          , class_ "chart-networth"
          , role_ "img"
          , ariaLabelledBy_ "networth-chart-title networth-chart-desc"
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

    cashTopOf pt = max zeroCents (nwpOnBudgetCash pt)
    stackTopOf pt = cashTopOf pt <> nwpTrackingAssets pt
    debtBottomOf pt = nwpTotalDebts pt

    domainCandidates = concatMap (\pt -> [debtBottomOf pt, stackTopOf pt, nwpNetWorth pt]) points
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

    linePts = [(xCenter, yFor (nwpNetWorth pt)) | (pt, xCenter) <- zip points xCenters]

    monthTooltip pt =
      yearMonthToText (nwpMonth pt) <> ": Net Worth " <> centsToEuroText (nwpNetWorth pt) <> changeSuffix
      where
        changeSuffix = maybe "" (\c -> " (" <> signedEuro c <> ")") (nwpMonthlyChange pt)
        signedEuro c = (if c >= zeroCents then "+" else "") <> centsToEuroText c

-- | Current (viewed-month) balance per account, grouped into on-budget
-- vs. tracking, hiding an archived account only if its balance was
-- zero at *every* month in the selected window (spec §2.1) — a
-- non-archived account is always shown, even sitting at €0 right now.
accountSnapshotTable :: YearMonth -> [YearMonth] -> [Account] -> [Transaction] -> Html ()
accountSnapshotTable ym months accounts txs =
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
    cutoffTxs m = [tx | tx <- txs, dayToYearMonth (txDate tx) <= m]
    balanceAt m aid = accountBalance aid (cutoffTxs m)
    everNonZero aid = any (\m -> balanceAt m aid /= zeroCents) months
    visible a = not (isArchived a) || everNonZero (accId a)
    visibleAccounts = filter visible accounts
    onBudgetVisible = filter isOnBudget visibleAccounts
    trackingVisible = filter (not . isOnBudget) visibleAccounts

    accountRow :: Account -> Html ()
    accountRow a = tr_ $ do
      td_ (toHtml (accName a))
      td_ [class_ "amount"] (toHtml (centsToEuroText (balanceAt ym (accId a))))

-- | The horizontal proportion bar plus one expandable @\<details open\>@
-- section per 'CategoryGroup' with no activity in @ym@ omitted entirely
-- (spec §2.2).
spendingSection :: [Category] -> [CategoryGroup] -> YearMonth -> [GroupSpending] -> Html ()
spendingSection categories groups ym breakdown
  | null visibleGroups = p_ (toHtml ("No categorized spending in " <> yearMonthToText ym <> "."))
  | otherwise = do
      spendingBar groups visibleGroups
      mapM_ (groupDetails categories groups) visibleGroups
  where
    visibleGroups = filter (not . null . gsCategories) breakdown

spendingBar :: [CategoryGroup] -> [GroupSpending] -> Html ()
spendingBar groups visibleGroups =
  figure_ $
    svg_
      [viewBox_ 0 0 1000 32, class_ "chart-spend-bar", role_ "img", ariaLabelledBy_ "spend-bar-title"]
      $ do
        title_ [id_ "spend-bar-title"] "Spending by category group"
        mapM_ segmentFor (zip3 [0 :: Int ..] visibleGroups offsets)
  where
    shareWidth g = (toInteger (basisPointsValue (gsShareBp g)) * 1000) `quot` 10000
    offsets = scanl (+) 0 (map shareWidth visibleGroups)
    segmentFor (idx, g, xOff) =
      g_ [] $ do
        title_ (toHtml (groupNameFor groups (gsGroup g) <> ": " <> basisPointsToPercentText (gsShareBp g)))
        rect_ [x_ xOff, y_ 0, pxWidth_ (shareWidth g), pxHeight_ 32, class_ (paletteClass idx)]
    paletteClass idx = "chart-spend-" <> Text.pack (show (idx `mod` 6))

groupDetails :: [Category] -> [CategoryGroup] -> GroupSpending -> Html ()
groupDetails categories groups g = details_ [open_ ""] $ do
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
      tbody_ (mapM_ (categoryRow categories) (gsCategories g))
  where
    summaryText =
      groupNameFor groups (gsGroup g) <> ": " <> centsToEuroText (gsNetSpent g)
        <> " (" <> basisPointsToPercentText (gsShareBp g) <> ")"

categoryRow :: [Category] -> CategorySpending -> Html ()
categoryRow categories cs = tr_ $ do
  td_ (toHtml (categoryNameFor categories (csCategory cs)))
  td_ [class_ "amount"] (toHtml (centsToEuroText (csGrossOutflow cs)))
  td_ [class_ "amount"] (toHtml (centsToEuroText (csRefunds cs)))
  td_ [class_ "amount"] (toHtml (centsToEuroText (csNetSpent cs)))
  td_ [class_ "amount"] (toHtml (basisPointsToPercentText (csShareBp cs)))
  td_ (smallProportionBar (csShareBp cs))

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

cashFlowTable :: Bool -> [CashFlowMonth] -> Html ()
cashFlowTable excludeOpening cashFlow =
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
      tbody_ (mapM_ cashFlowRow cashFlow)
  where
    openingNote :: Text
    openingNote =
      if excludeOpening
        then "Opening-balance inflows (payee \"Opening Balance\") are excluded from Inflows below."
        else "Opening-balance inflows are included in Inflows below."

cashFlowRow :: CashFlowMonth -> Html ()
cashFlowRow cf = tr_ $ do
  td_ (toHtml (yearMonthToText (cfmMonth cf)))
  td_ [class_ "amount"] (toHtml (centsToEuroText (cfmInflows cf)))
  td_ [class_ "amount"] (toHtml (centsToEuroText (cfmNetCategorized cf)))
  td_ [class_ "amount"] (toHtml (centsToEuroText (cfmNetCashFlow cf)))
  td_ [class_ (Text.unwords (filter (not . Text.null) ["amount", rateClass]))] (toHtml rateText)
  where
    (rateText, rateClass) = case cfmSavingsRateBp cf of
      Nothing -> ("—", "")
      Just bp -> (basisPointsToPercentText bp, if basisPointsValue bp >= 0 then "savings-rate positive" else "savings-rate negative")

groupNameFor :: [CategoryGroup] -> CategoryGroupId -> Text
groupNameFor groups gid = maybe "—" cgName (find ((== gid) . cgId) groups)

categoryNameFor :: [Category] -> CategoryId -> Text
categoryNameFor categories cid = maybe "—" catName (find ((== cid) . catId) categories)

pxWidth_ :: Integer -> Attribute
pxWidth_ = width_ . Text.pack . show

pxHeight_ :: Integer -> Attribute
pxHeight_ = height_ . Text.pack . show

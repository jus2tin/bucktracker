-- | Pure aggregation for the @\/reports@ page: net worth over time,
-- monthly spending by category/group, and monthly cash flow. Reads only
-- from the already-loaded ledger (accounts + transactions); never
-- touches 'Db' or 'Api' (CLAUDE.md "Architecture"). See
-- @docs\/phases\/track-d-reporting-spec.md@ §§2-3 for the invariants
-- ('R-1'..'R-5') this module's QuickCheck suite holds it to.
module Domain.Report
  ( -- * Basis points
    BasisPoints
  , basisPointsValue
  , zeroBp
  , allocateBasisPoints
  , ratioBasisPoints

    -- * Net worth over time
  , NetWorthPoint (..)
  , buildNetWorthSeries

    -- * Monthly spending breakdown
  , CategorySpending (..)
  , GroupSpending (..)
  , buildSpendingBreakdown

    -- * Monthly cash flow
  , CashFlowMonth (..)
  , buildCashFlowSeries
  ) where

import Data.Int (Int64)
import Data.List (find, sortOn)
import Data.List.NonEmpty (toList)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (Down))
import qualified Data.Set as Set
import Domain.Account (Account, accId, isOnBudget)
import Domain.Budget (accountBalance)
import Domain.Category (Category, CategoryGroup, catGroupId, catId, cgId)
import Domain.Transaction (Categorization (..), Transaction (..), TransactionLine (..))
import Domain.Types
  ( Cents
  , CategoryGroupId
  , CategoryId
  , YearMonth
  , centsValue
  , dayToYearMonth
  , negateCents
  , zeroCents
  )

-- | Integer basis points: @10000 == 100.00%@, @-250 == -2.50%@. No
-- smart constructor (unlike 'Domain.Types.Cents') because every value
-- here is always *derived* — from 'allocateBasisPoints' or
-- 'ratioBasisPoints' — never typed in by a user, so there's nothing to
-- validate at a boundary.
newtype BasisPoints = BasisPoints Int64
  deriving stock (Eq, Ord, Show)

basisPointsValue :: BasisPoints -> Int64
basisPointsValue (BasisPoints bp) = bp

zeroBp :: BasisPoints
zeroBp = BasisPoints 0

-- | A plain ratio in basis points, truncated toward zero (e.g. the
-- cash-flow savings rate, Report 3) — unlike 'allocateBasisPoints',
-- there's no set of sibling shares this has to sum exactly against, so
-- ordinary integer division is enough. @denominator <= 0@ has no
-- meaningful ratio and returns 'zeroBp' rather than dividing by zero.
ratioBasisPoints :: Cents -> Cents -> BasisPoints
ratioBasisPoints numerator denominator
  | denominator <= zeroCents = zeroBp
  | otherwise = BasisPoints (fromInteger (quot (toInteger (centsValue numerator) * 10000) (toInteger (centsValue denominator))))

-- | Deterministic largest-remainder allocation (R-4): every row with a
-- non-negative amount gets a share of @total@ in basis points, and
-- those shares sum to *exactly* @10000@ whenever @total > 0@ — no
-- floating-point rounding drift, ever. Works by taking each row's
-- @floor@ share first, then handing the single extra basis point each
-- rounding-down step cost to the rows that lost the most of it (largest
-- remainder first, ties broken by the row's position in @rows@ so the
-- result never depends on sort stability elsewhere). Any row not in
-- @rows@, or @total <= 0@, implicitly gets 'zeroBp' — callers look that
-- up via the returned association list.
allocateBasisPoints :: Cents -> [(k, Cents)] -> [(k, BasisPoints)]
allocateBasisPoints total rows
  | total <= zeroCents || null rows = [(k, zeroBp) | (k, _) <- rows]
  | otherwise = [(k, bpFor idx) | (idx, (k, _)) <- indexed]
  where
    indexed = zip [0 :: Int ..] rows
    totalI = toInteger (centsValue total)
    shares = Map.fromList
      [ (idx, quotRem (toInteger (centsValue amt) * 10000) totalI)
      | (idx, (_, amt)) <- indexed
      ]
    baseSum = sum [b | (b, _) <- Map.elems shares]
    leftover = 10000 - baseSum
    rankedByRemainder = sortOn (\idx -> (Down (snd (shares Map.! idx)), idx)) (Map.keys shares)
    bumped = Set.fromList (take (fromInteger (max 0 leftover)) rankedByRemainder)
    bpFor idx =
      let (base, _) = shares Map.! idx
      in BasisPoints (fromInteger (base + if Set.member idx bumped then 1 else 0))

-- | One month's net worth snapshot. See
-- @docs\/phases\/track-d-reporting-spec.md@ §2.1.
data NetWorthPoint = NetWorthPoint
  { nwpMonth               :: YearMonth
  , nwpOnBudgetCash        :: Cents -- ^ Sum of OnBudget account balances <= month end.
  , nwpTrackingAssets      :: Cents -- ^ Sum of Tracking accounts with balance > 0 at month end.
  , nwpTrackingLiabilities :: Cents -- ^ Sum of Tracking accounts with balance < 0 at month end (<= 0).
  , nwpTotalAssets         :: Cents -- ^ Positive account balances (OnBudget + Tracking), >= 0.
  , nwpTotalDebts          :: Cents -- ^ Negative account balances (overdrafts + Tracking debts), <= 0.
  , nwpNetWorth            :: Cents -- ^ Exact sum of ALL account balances <= month end.
  , nwpMonthlyChange       :: Maybe Cents -- ^ 'Nothing' for the first point in the window; else nwpNetWorth - prev.
  } deriving stock (Eq, Show)

-- | Builds the net-worth time series across @months@ (ascending).
-- @accounts@ must include archived ones: filtering them out would
-- retroactively erase their historical balance from every month before
-- they were archived (the "Historical Truth Rule", spec §2.1) — this
-- function has no way to enforce that at the type level, so it simply
-- trusts every account it's given and sums all of them, archived or
-- not. 'nwpTotalAssets' and 'nwpTotalDebts' are partitioned per
-- *account* (not from the already-aggregated 'nwpOnBudgetCash'/
-- 'nwpTrackingAssets'), so R-2 (@nwpTotalAssets >= 0@, @nwpTotalDebts <=
-- 0@, and their sum is exactly 'nwpNetWorth') holds by construction,
-- regardless of how the on-budget/tracking split happens to net out.
buildNetWorthSeries :: [Account] -> [YearMonth] -> [Transaction] -> [NetWorthPoint]
buildNetWorthSeries accounts months txs = zipWith attachChange (Nothing : map (Just . nwpNetWorth) points) points
  where
    points = map pointFor months

    pointFor month = NetWorthPoint
      { nwpMonth               = month
      , nwpOnBudgetCash        = mconcat (map balanceAt onBudgetIds)
      , nwpTrackingAssets      = mconcat (filter (> zeroCents) trackingBalances)
      , nwpTrackingLiabilities = mconcat (filter (< zeroCents) trackingBalances)
      , nwpTotalAssets         = mconcat (filter (>= zeroCents) allBalances)
      , nwpTotalDebts          = mconcat (filter (< zeroCents) allBalances)
      , nwpNetWorth            = mconcat allBalances
      , nwpMonthlyChange       = Nothing -- filled in by 'attachChange'
      }
      where
        cutoffTxs = [tx | tx <- txs, dayToYearMonth (txDate tx) <= month]
        balanceAt aid = accountBalance aid cutoffTxs
        onBudgetIds = [accId a | a <- accounts, isOnBudget a]
        trackingIds = [accId a | a <- accounts, not (isOnBudget a)]
        trackingBalances = map balanceAt trackingIds
        allBalances = map balanceAt (onBudgetIds ++ trackingIds)

    attachChange prevNetWorth pt = pt { nwpMonthlyChange = fmap (\prev -> nwpNetWorth pt <> negateCents prev) prevNetWorth }

-- | One category's net spending in the viewed month.
-- 'csGrossOutflow' and 'csRefunds' keep the raw signed halves (always
-- @<= 0@ and @>= 0@ respectively) rather than collapsing them into one
-- number up front, so a refund-heavy month still shows exactly how much
-- was spent and how much came back — netting only happens once, in
-- 'csNetSpent'.
data CategorySpending = CategorySpending
  { csCategory     :: CategoryId
  , csGrossOutflow :: Cents -- ^ Sum of this month's negative 'Categorized' lines, <= 0.
  , csRefunds      :: Cents -- ^ Sum of this month's positive 'Categorized' lines, >= 0.
  , csNetSpent     :: Cents -- ^ @max 0 (negate (csGrossOutflow <> csRefunds))@ — 0 on a net-credit month, never negative.
  , csShareBp      :: BasisPoints -- ^ Share of total positive net spending across ALL categories; 'zeroBp' when 'csNetSpent' is 0.
  } deriving stock (Eq, Show)

-- | One category group's net spending, folding its categories' net
-- activity together *before* flooring at zero — a group with one
-- over-refunded category and one normally-spent category nets across
-- both rather than losing the first category's credit the moment it's
-- floored on its own (spec §2.2, point 2).
data GroupSpending = GroupSpending
  { gsGroup      :: CategoryGroupId
  , gsCategories :: [CategorySpending] -- ^ Sorted descending by 'csNetSpent', omitting categories with no activity at all this month.
  , gsNetSpent   :: Cents
  , gsShareBp    :: BasisPoints -- ^ Share of total positive net spending across ALL groups; 'zeroBp' when 'gsNetSpent' is 0.
  } deriving stock (Eq, Show)

-- | Builds the monthly spending breakdown for @month@, restricted to
-- 'Categorized' lines on on-budget accounts (spec §2.2, point 3) — a
-- 'TransferLeg' never touches a category, and a tracking account's
-- activity isn't part of the budget at all, so neither can appear here.
-- 'csShareBp' and 'gsShareBp' are each their own independent
-- 'allocateBasisPoints' call (over all categories, and over all groups,
-- respectively), so both sum to exactly @10000@ bp whenever total net
-- spending is positive, satisfying R-4 at both levels at once.
buildSpendingBreakdown :: [Account] -> [Category] -> [CategoryGroup] -> YearMonth -> [Transaction] -> [GroupSpending]
buildSpendingBreakdown accounts categories groups month txs = sortOn (Down . gsNetSpent) (map toGroupSpending groups)
  where
    onBudgetIds = Set.fromList [accId a | a <- accounts, isOnBudget a]

    monthLines =
      [ (tlCategory l, tlAmount l)
      | tx <- txs
      , dayToYearMonth (txDate tx) == month
      , Set.member (txAccount tx) onBudgetIds
      , Categorized ls <- [txCategorization tx]
      , l <- toList ls
      ]

    categoryRaw :: Map.Map CategoryId (Cents, Cents)
    categoryRaw = Map.fromListWith combine [(cid, splitSign amt) | (cid, amt) <- monthLines]
      where
        splitSign amt
          | amt < zeroCents = (amt, zeroCents)
          | otherwise       = (zeroCents, amt)
        combine (g1, r1) (g2, r2) = (g1 <> g2, r1 <> r2)

    -- (category, gross outflow, refunds, net spent)
    categoryRows :: [(Category, Cents, Cents, Cents)]
    categoryRows =
      [ (cat, gross, refunds, netSpentOf gross refunds)
      | cat <- categories
      , let (gross, refunds) = Map.findWithDefault (zeroCents, zeroCents) (catId cat) categoryRaw
      ]

    netSpentOf gross refunds = max zeroCents (negateCents (gross <> refunds))
    hasActivity (_, gross, refunds, _) = gross /= zeroCents || refunds /= zeroCents
    activeCategoryRows = filter hasActivity categoryRows

    totalCategorySpend = mconcat [net | (_, _, _, net) <- activeCategoryRows, net > zeroCents]
    categoryBp = Map.fromList
      ( allocateBasisPoints totalCategorySpend
          [(catId cat, net) | (cat, _, _, net) <- activeCategoryRows, net > zeroCents]
      )

    categorySpendingRows =
      [ CategorySpending
          { csCategory     = catId cat
          , csGrossOutflow = gross
          , csRefunds      = refunds
          , csNetSpent     = net
          , csShareBp      = Map.findWithDefault zeroBp (catId cat) categoryBp
          }
      | (cat, gross, refunds, net) <- activeCategoryRows
      ]

    groupNetSpent gid = netSpentOf zeroCents (mconcat [gross <> refunds | (cat, gross, refunds, _) <- categoryRows, catGroupId cat == gid])

    totalGroupSpend = mconcat [net | g <- groups, let net = groupNetSpent (cgId g), net > zeroCents]
    groupBp = Map.fromList
      ( allocateBasisPoints totalGroupSpend
          [(cgId g, net) | g <- groups, let net = groupNetSpent (cgId g), net > zeroCents]
      )

    toGroupSpending g = GroupSpending
      { gsGroup      = cgId g
      , gsCategories = sortOn (Down . csNetSpent) (filter inGroup categorySpendingRows)
      , gsNetSpent   = groupNetSpent (cgId g)
      , gsShareBp    = Map.findWithDefault zeroBp (cgId g) groupBp
      }
      where
        inGroup cs = fmap catGroupId (find ((== csCategory cs) . catId) categories) == Just (cgId g)

-- | One month's inflow/spending/savings-rate summary (Report 3). See
-- @docs\/phases\/track-d-reporting-spec.md@ §2.3.
data CashFlowMonth = CashFlowMonth
  { cfmMonth          :: YearMonth
  , cfmInflows        :: Cents -- ^ Sum of on-budget 'Inflow' transactions in the month.
  , cfmNetCategorized :: Cents -- ^ Signed sum of all on-budget 'Categorized' lines in the month.
  , cfmNetCashFlow    :: Cents -- ^ @cfmInflows \<\> cfmNetCategorized@.
  , cfmSavingsRateBp  :: Maybe BasisPoints -- ^ @cfmNetCashFlow \/ cfmInflows@, only when 'cfmInflows' is positive.
  } deriving stock (Eq, Show)

-- | Builds the monthly cash-flow series, restricted to on-budget
-- accounts (a tracking account's inflow/activity isn't part of the
-- household's cash flow — spec §2.3). Deliberately leaves out every
-- 'TransferLeg': R-5 relies on a same-status transfer's two legs
-- summing to zero within the on-budget total they both belong to, which
-- only holds if cash flow doesn't double-count them on top of that.
-- @excludeOpening@ drops any 'Inflow' whose payee is literally
-- @"Opening Balance"@ (spec §2.3's documented convention — v0.1 has no
-- separate opening-balance flag to filter on instead).
buildCashFlowSeries :: Bool -> [Account] -> [YearMonth] -> [Transaction] -> [CashFlowMonth]
buildCashFlowSeries excludeOpening accounts months txs = map pointFor months
  where
    onBudgetIds = Set.fromList [accId a | a <- accounts, isOnBudget a]
    isOpeningBalance tx = txPayee tx == "Opening Balance"

    pointFor month = CashFlowMonth
      { cfmMonth          = month
      , cfmInflows        = inflows
      , cfmNetCategorized = netCategorized
      , cfmNetCashFlow    = netCashFlow
      , cfmSavingsRateBp  = if inflows > zeroCents then Just (ratioBasisPoints netCashFlow inflows) else Nothing
      }
      where
        monthTxs =
          [ tx | tx <- txs, dayToYearMonth (txDate tx) == month, Set.member (txAccount tx) onBudgetIds ]
        inflows = mconcat
          [ amt
          | tx <- monthTxs
          , Inflow amt <- [txCategorization tx]
          , not (excludeOpening && isOpeningBalance tx)
          ]
        netCategorized = mconcat
          [ tlAmount l
          | tx <- monthTxs
          , Categorized ls <- [txCategorization tx]
          , l <- toList ls
          ]
        netCashFlow = inflows <> netCategorized

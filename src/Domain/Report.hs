{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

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

    -- * Per-account snapshots
  , AccountSnapshot (..)
  , buildAccountSnapshots

    -- * Monthly spending breakdown
  , CategorySpending (..)
  , GroupSpending (..)
  , buildSpendingBreakdown

    -- * Monthly cash flow
  , CashFlowMonth (..)
  , OpeningBalancePolicy (..)
  , buildCashFlowSeries
  ) where

import Data.Int (Int64)
import Data.List (find, sortOn)
import Data.List.NonEmpty (toList)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (Down))
import qualified Data.Set as Set
import Domain.Account (Account, isOnBudget)
import Domain.Category (Category, CategoryGroup)
import Domain.Transaction (Categorization (..), Transaction, TransactionLine (..), transactionAmount)
import Domain.Types
  ( AccountId
  , Cents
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
-- The division itself happens in unbounded 'Integer' (so it can never
-- overflow), but the result is then clamped (AUDIT-30) before landing
-- in the 'Int64'-backed 'BasisPoints' — an extreme ratio (e.g. a tiny
-- denominator against a large numerator) saturates at the 'Int64'
-- bound instead of silently wrapping around to a bogus sign.
ratioBasisPoints :: Cents -> Cents -> BasisPoints
ratioBasisPoints numerator denominator
  | denominator <= zeroCents = zeroBp
  | otherwise = BasisPoints (clampToInt64 (quot (toInteger (centsValue numerator) * 10000) (toInteger (centsValue denominator))))

-- | Saturates an unbounded 'Integer' to the 'Int64' range instead of
-- 'fromInteger'\'s silent wraparound (AUDIT-30) — used wherever a
-- derived ratio could, in principle, exceed what an 'Int64'-backed
-- type can represent.
clampToInt64 :: Integer -> Int64
clampToInt64 n
  | n > toInteger (maxBound :: Int64) = maxBound
  | n < toInteger (minBound :: Int64) = minBound
  | otherwise = fromInteger n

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
  | otherwise = [(k, bpFor idx base) | (idx, k, base, _) <- shares]
  where
    totalI = toInteger (centsValue total)
    -- Each row's (index, key, floor share, remainder) travels together
    -- from the start (AUDIT-30), so 'bpFor' never needs to re-look the
    -- share back up by index afterwards — the partial 'Map.!' this
    -- used to need (every index here is guaranteed present only because
    -- 'shares' built the map itself) is gone because there is no map.
    shares =
      [ (idx, k, base, remainder)
      | (idx, (k, amt)) <- zip [0 :: Int ..] rows
      , let (base, remainder) = quotRem (toInteger (centsValue amt) * 10000) totalI
      ]
    baseSum = sum [b | (_, _, b, _) <- shares]
    leftover = 10000 - baseSum
    rankedByRemainder = sortOn (\(idx, _, _, remainder) -> (Down remainder, idx)) shares
    bumped = Set.fromList [idx | (idx, _, _, _) <- take (fromInteger (max 0 leftover)) rankedByRemainder]
    bpFor idx base = BasisPoints (fromInteger (base + if Set.member idx bumped then 1 else 0))

-- | One month's net worth snapshot. See
-- @docs\/phases\/track-d-reporting-spec.md@ §2.1.
data NetWorthPoint = NetWorthPoint
  { month               :: YearMonth
  , onBudgetCash        :: Cents -- ^ Sum of OnBudget account balances <= month end.
  , trackingAssets      :: Cents -- ^ Sum of Tracking accounts with balance > 0 at month end.
  , trackingLiabilities :: Cents -- ^ Sum of Tracking accounts with balance < 0 at month end (<= 0).
  , totalAssets         :: Cents -- ^ Positive account balances (OnBudget + Tracking), >= 0.
  , totalDebts          :: Cents -- ^ Negative account balances (overdrafts + Tracking debts), <= 0.
  , netWorth            :: Cents -- ^ Exact sum of ALL account balances <= month end.
  , monthlyChange       :: Maybe Cents -- ^ 'Nothing' for the first point in the window; else netWorth - prev.
  } deriving stock (Eq, Show)

-- | One account's month-end cumulative balance at every point in
-- @months@ — the shared bucket-once-then-running-sum computation behind
-- both 'buildNetWorthSeries' and 'Api.View.Reports.accountSnapshotTable'
-- (AUDIT-31), so neither has to re-filter/re-sum the whole ledger once
-- per @(account, month)@ pair.
data AccountSnapshot = AccountSnapshot
  { accountId :: AccountId
  , balances  :: [(YearMonth, Cents)]
    -- ^ One entry per month in @months@, in the same order, each the
    -- cumulative balance as of that month's end (i.e. including every
    -- transaction up to and including that month, not just ones falling
    -- inside @months@ itself — see 'buildAccountSnapshots').
  } deriving stock (Eq, Show)

-- | Every account's month-end balance across @months@ (ascending),
-- each computed via one bucket-by-@(AccountId, YearMonth)@ pass over
-- @txs@ followed by a running sum ('scanl'), instead of re-filtering
-- and re-summing @txs@ from scratch for every @(account, month)@ pair
-- (@O(T log T + M * |accounts|)@ instead of @O(M * |accounts| * T)@,
-- AUDIT-31). @months@ is typically a trailing window, not full
-- history, so the running sum starts from an "opening balance" — every
-- transaction strictly before @months@'s first entry — rather than from
-- 'zeroCents', exactly matching what re-filtering @txs@ with @date <=
-- month@ from scratch would have included.
buildAccountSnapshots :: [Account] -> [YearMonth] -> [Transaction] -> [AccountSnapshot]
buildAccountSnapshots accounts months txs = map snapshotFor accounts
  where
    -- Every transaction's delta, bucketed by @(AccountId, YearMonth)@ and
    -- then grouped into one ascending @(YearMonth, Cents)@ list per
    -- account. Deliberately keyed by *every* month a transaction falls
    -- in, not just ones present in @months@: @months@ can have
    -- non-consecutive gaps (e.g. a trailing window sampled every few
    -- months), and a transaction dated inside a skipped month must
    -- still land in the next later month's cumulative balance (R-1) —
    -- 'sweepBalances' is what actually carries it there.
    perAccountDeltas :: Map.Map AccountId [(YearMonth, Cents)]
    perAccountDeltas =
      Map.map Map.toAscList $
        Map.fromListWith (Map.unionWith (<>))
          [ (tx.accountId, Map.singleton (dayToYearMonth tx.date) (transactionAmount tx)) | tx <- txs ]

    snapshotFor a = AccountSnapshot
      { accountId = a.id
      , balances  = sweepBalances (Map.findWithDefault [] a.id perAccountDeltas) months
      }

    -- Walks @months@ (ascending) and one account's deltas (also
    -- ascending) in lockstep, folding every not-yet-consumed delta dated
    -- on or before the current month into the running total before
    -- emitting it. Because @span@ only ever looks at the *unconsumed*
    -- prefix of @deltas@, each delta is folded in exactly once and the
    -- whole sweep costs @O(|deltas| + |months|)@ per account, not
    -- @O(|deltas| * |months|)@.
    sweepBalances :: [(YearMonth, Cents)] -> [YearMonth] -> [(YearMonth, Cents)]
    sweepBalances = go zeroCents
      where
        go _ _ [] = []
        go running deltas (m : ms) =
          let (due, rest) = span ((<= m) . fst) deltas
              running' = running <> mconcat (map snd due)
          in (m, running') : go running' rest ms

-- | Builds the net-worth time series across @months@ (ascending), from
-- the same bucket-once 'buildAccountSnapshots' every @(account, month)@
-- balance comes from (AUDIT-31). @accounts@ must include archived
-- ones: filtering them out would retroactively erase their historical
-- balance from every month before they were archived (the "Historical
-- Truth Rule", spec §2.1) — this function has no way to enforce that at
-- the type level, so it simply trusts every account it's given and sums
-- all of them, archived or not. @totalAssets@ and @totalDebts@ are
-- partitioned per *account* (not from the already-aggregated
-- @onBudgetCash@/@trackingAssets@), so R-2 (@totalAssets >= 0@,
-- @totalDebts <= 0@, and their sum is exactly @netWorth@) holds by
-- construction, regardless of how the on-budget/tracking split happens
-- to net out.
buildNetWorthSeries :: [Account] -> [YearMonth] -> [Transaction] -> [NetWorthPoint]
buildNetWorthSeries accounts months txs = zipWith attachChange (Nothing : map (Just . (.netWorth)) points) points
  where
    snapshots = buildAccountSnapshots accounts months txs
    onBudgetIds = Set.fromList [a.id | a <- accounts, isOnBudget a]

    balancesByMonth :: Map.Map YearMonth [(AccountId, Cents)]
    balancesByMonth = Map.fromListWith (<>)
      [ (m, [(s.accountId, bal)]) | s <- snapshots, (m, bal) <- s.balances ]

    points = map pointFor months

    pointFor month' = NetWorthPoint
      { month               = month'
      , onBudgetCash        = mconcat [bal | (aid, bal) <- rows, Set.member aid onBudgetIds]
      , trackingAssets      = mconcat (filter (> zeroCents) trackingBalances)
      , trackingLiabilities = mconcat (filter (< zeroCents) trackingBalances)
      , totalAssets         = mconcat (filter (>= zeroCents) allBalances)
      , totalDebts          = mconcat (filter (< zeroCents) allBalances)
      , netWorth            = mconcat allBalances
      , monthlyChange       = Nothing -- filled in by 'attachChange'
      }
      where
        rows = Map.findWithDefault [] month' balancesByMonth
        trackingBalances = [bal | (aid, bal) <- rows, not (Set.member aid onBudgetIds)]
        allBalances = map snd rows

    attachChange prevNetWorth pt = pt { monthlyChange = fmap (\prev -> pt.netWorth <> negateCents prev) prevNetWorth }

-- | One category's net spending in the viewed month.
-- @grossOutflow@ and @refunds@ keep the raw signed halves (always
-- @<= 0@ and @>= 0@ respectively) rather than collapsing them into one
-- number up front, so a refund-heavy month still shows exactly how much
-- was spent and how much came back — netting only happens once, in
-- @netSpent@.
data CategorySpending = CategorySpending
  { categoryId   :: CategoryId
  , grossOutflow :: Cents -- ^ Sum of this month's negative 'Categorized' lines, <= 0.
  , refunds      :: Cents -- ^ Sum of this month's positive 'Categorized' lines, >= 0.
  , netSpent     :: Cents -- ^ @max 0 (negate (grossOutflow <> refunds))@ — 0 on a net-credit month, never negative.
  , shareBp      :: BasisPoints -- ^ Share of total positive net spending across ALL categories; 'zeroBp' when @netSpent@ is 0.
  } deriving stock (Eq, Show)

-- | One category group's net spending, folding its categories' net
-- activity together *before* flooring at zero — a group with one
-- over-refunded category and one normally-spent category nets across
-- both rather than losing the first category's credit the moment it's
-- floored on its own (spec §2.2, point 2).
data GroupSpending = GroupSpending
  { groupId    :: CategoryGroupId
  , categories :: [CategorySpending] -- ^ Sorted descending by @netSpent@, omitting categories with no activity at all this month.
  , netSpent   :: Cents
  , shareBp    :: BasisPoints -- ^ Share of total positive net spending across ALL groups; 'zeroBp' when @netSpent@ is 0.
  } deriving stock (Eq, Show)

-- | Builds the monthly spending breakdown for @month@, restricted to
-- 'Categorized' lines on on-budget accounts (spec §2.2, point 3) — a
-- 'TransferLeg' never touches a category, and a tracking account's
-- activity isn't part of the budget at all, so neither can appear here.
-- Each category's and group's @shareBp@ are each their own independent
-- 'allocateBasisPoints' call (over all categories, and over all groups,
-- respectively), so both sum to exactly @10000@ bp whenever total net
-- spending is positive, satisfying R-4 at both levels at once.
buildSpendingBreakdown :: [Account] -> [Category] -> [CategoryGroup] -> YearMonth -> [Transaction] -> [GroupSpending]
buildSpendingBreakdown accounts categories groups month' txs = sortOn (Down . (.netSpent)) (map toGroupSpending groups)
  where
    onBudgetIds = Set.fromList [a.id | a <- accounts, isOnBudget a]

    monthLines =
      [ (l.categoryId, l.amount)
      | tx <- txs
      , dayToYearMonth tx.date == month'
      , Set.member tx.accountId onBudgetIds
      , Categorized ls <- [tx.categorization]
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
      , let (gross, refunds) = Map.findWithDefault (zeroCents, zeroCents) cat.id categoryRaw
      ]

    netSpentOf gross refunds = max zeroCents (negateCents (gross <> refunds))
    hasActivity (_, gross, refunds, _) = gross /= zeroCents || refunds /= zeroCents
    activeCategoryRows = filter hasActivity categoryRows

    totalCategorySpend = mconcat [net | (_, _, _, net) <- activeCategoryRows, net > zeroCents]
    categoryBp = Map.fromList
      ( allocateBasisPoints totalCategorySpend
          [(cat.id, net) | (cat, _, _, net) <- activeCategoryRows, net > zeroCents]
      )

    categorySpendingRows =
      [ CategorySpending
          { categoryId   = cat.id
          , grossOutflow = gross
          , refunds      = refunds
          , netSpent     = net
          , shareBp      = Map.findWithDefault zeroBp cat.id categoryBp
          }
      | (cat, gross, refunds, net) <- activeCategoryRows
      ]

    groupNetSpent gid = netSpentOf zeroCents (mconcat [gross <> refunds | (cat, gross, refunds, _) <- categoryRows, cat.groupId == gid])

    totalGroupSpend = mconcat [net | g <- groups, let net = groupNetSpent g.id, net > zeroCents]
    groupBp = Map.fromList
      ( allocateBasisPoints totalGroupSpend
          [(g.id, net) | g <- groups, let net = groupNetSpent g.id, net > zeroCents]
      )

    toGroupSpending g = GroupSpending
      { groupId    = g.id
      , categories = sortOn (Down . (.netSpent)) (filter inGroup categorySpendingRows)
      , netSpent   = groupNetSpent g.id
      , shareBp    = Map.findWithDefault zeroBp g.id groupBp
      }
      where
        inGroup cs = fmap (.groupId) (find ((== cs.categoryId) . (.id)) categories) == Just g.id

-- | One month's inflow/spending/savings-rate summary (Report 3). See
-- @docs\/phases\/track-d-reporting-spec.md@ §2.3.
data CashFlowMonth = CashFlowMonth
  { month          :: YearMonth
  , inflows        :: Cents -- ^ Sum of on-budget 'Inflow' transactions in the month.
  , netCategorized :: Cents -- ^ Signed sum of all on-budget 'Categorized' lines in the month.
  , netCashFlow    :: Cents -- ^ @inflows \<\> netCategorized@.
  , savingsRateBp  :: Maybe BasisPoints -- ^ @netCashFlow \/ inflows@, only when @inflows@ is positive.
  } deriving stock (Eq, Show)

-- | Whether 'buildCashFlowSeries' counts an 'Inflow' whose payee is
-- literally @"Opening Balance"@ (spec §2.3's documented convention —
-- v0.1 has no separate opening-balance flag to filter on instead).
-- Sealed as a named two-constructor type (AUDIT-30) rather than a bare
-- 'Bool' so a call site reads as a policy choice, not an unlabelled
-- @True@/@False@ whose meaning only the function's Haddock explains.
data OpeningBalancePolicy = IncludeOpeningBalances | ExcludeOpeningBalances
  deriving stock (Eq, Show)

-- | Builds the monthly cash-flow series, restricted to on-budget
-- accounts (a tracking account's inflow/activity isn't part of the
-- household's cash flow — spec §2.3). Deliberately leaves out every
-- 'TransferLeg': R-5 relies on a same-status transfer's two legs
-- summing to zero within the on-budget total they both belong to, which
-- only holds if cash flow doesn't double-count them on top of that.
buildCashFlowSeries :: OpeningBalancePolicy -> [Account] -> [YearMonth] -> [Transaction] -> [CashFlowMonth]
buildCashFlowSeries openingPolicy accounts months txs = map pointFor months
  where
    onBudgetIds = Set.fromList [a.id | a <- accounts, isOnBudget a]
    isOpeningBalance tx = tx.payee == "Opening Balance"

    pointFor month' = CashFlowMonth
      { month          = month'
      , inflows        = inflows'
      , netCategorized = netCategorized
      , netCashFlow    = netCashFlow
      , savingsRateBp  = if inflows' > zeroCents then Just (ratioBasisPoints netCashFlow inflows') else Nothing
      }
      where
        monthTxs =
          [ tx | tx <- txs, dayToYearMonth tx.date == month', Set.member tx.accountId onBudgetIds ]
        inflows' = mconcat
          [ amt
          | tx <- monthTxs
          , not (openingPolicy == ExcludeOpeningBalances && isOpeningBalance tx)
          , Inflow amt <- [tx.categorization]
          ]
        netCategorized = mconcat
          [ l.amount
          | tx <- monthTxs
          , Categorized ls <- [tx.categorization]
          , l <- toList ls
          ]
        netCashFlow = inflows' <> netCategorized

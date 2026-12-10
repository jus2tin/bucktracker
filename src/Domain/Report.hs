{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Pure aggregation for the @\/reports@ page: net worth over time,
-- monthly spending by category/group, and monthly cash flow. Reads only
-- from the already-loaded ledger (accounts + transactions); never
-- touches 'Db' or 'Api' (CLAUDE.md "Architecture"). See
-- @docs\/phases\/track-d-reporting-spec.md@ §§2-3 for the invariants
-- ('R-1'..'R-5') this module's QuickCheck suite holds it to.
module Domain.Report
  ( -- * Basis points (now "Domain.Percentage")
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
  , SignSplit (..)

    -- * Monthly cash flow
  , CashFlowMonth (..)
  , OpeningBalancePolicy (..)
  , buildCashFlowSeries
  ) where

import Data.List (sortOn)
import Data.List.NonEmpty (toList)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (Down))
import Domain.Account (Account, isOnBudget)
import Domain.Category (Category, CategoryGroup)
import Domain.Id (CategoryGroupId, CategoryId, IdMap, findWithDefaultId, fromListId, fromListIdSet, fromListWithId, lookupId, memberIdSet)
import Domain.Percentage (BasisPoints, allocateBasisPoints, basisPointsValue, ratioBasisPoints, zeroBp)
import Domain.Transaction (Categorization (..), Transaction, TransactionLine (..), transactionAmount)
import Domain.Types
  ( AccountId
  , Cents
  , YearMonth
  , dayToYearMonth
  , negateCents
  , zeroCents
  )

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
              running' = running <> foldMap snd due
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
    onBudgetIds = fromListIdSet [a.id | a <- accounts, isOnBudget a]

    balancesByMonth :: Map.Map YearMonth [(AccountId, Cents)]
    balancesByMonth = Map.fromListWith (<>)
      [ (m, [(s.accountId, bal)]) | s <- snapshots, (m, bal) <- s.balances ]

    points = map pointFor months

    pointFor month' = NetWorthPoint
      { month               = month'
      , onBudgetCash        = mconcat [bal | (aid, bal) <- rows, memberIdSet aid onBudgetIds]
      , trackingAssets      = mconcat (filter (> zeroCents) trackingBalances)
      , trackingLiabilities = mconcat (filter (< zeroCents) trackingBalances)
      , totalAssets         = mconcat (filter (>= zeroCents) allBalances)
      , totalDebts          = mconcat (filter (< zeroCents) allBalances)
      , netWorth            = mconcat allBalances
      , monthlyChange       = Nothing -- filled in by 'attachChange'
      }
      where
        rows = Map.findWithDefault [] month' balancesByMonth
        trackingBalances = [bal | (aid, bal) <- rows, not (memberIdSet aid onBudgetIds)]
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

-- | One category's raw gross-outflow\/refund split for a month (MOD-1)
-- — the strict, unpacked accumulator 'buildSpendingBreakdown' buckets
-- @txs@'s lines into, by category, instead of a lazy @(Cents, Cents)@
-- tuple (the same lazy-pair-accumulator space leak
-- 'Domain.Budget.rolloverMonths' had).
data SignSplit = SignSplit {-# UNPACK #-} !Cents {-# UNPACK #-} !Cents
  deriving stock (Eq, Show)

instance Semigroup SignSplit where
  SignSplit g1 r1 <> SignSplit g2 r2 = SignSplit (g1 <> g2) (r1 <> r2)

instance Monoid SignSplit where
  mempty = SignSplit zeroCents zeroCents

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
    onBudgetIds = fromListIdSet [a.id | a <- accounts, isOnBudget a]

    monthLines =
      [ (l.categoryId, l.amount)
      | tx <- txs
      , dayToYearMonth tx.date == month'
      , memberIdSet tx.accountId onBudgetIds
      , Categorized ls <- [tx.categorization]
      , l <- toList ls
      ]

    -- 'IdMap' of strict 'SignSplit' pairs instead of 'Data.Map.Strict.Map'
    -- of a lazy @(Cents, Cents)@ tuple (MOD-1, Report.hs:294): the same
    -- lazy-pair-accumulator shape 'Domain.Budget.rolloverMonths' had.
    categoryRaw :: IdMap CategoryId SignSplit
    categoryRaw = fromListWithId (<>) [(cid, splitSign amt) | (cid, amt) <- monthLines]
      where
        splitSign amt
          | amt < zeroCents = SignSplit amt zeroCents
          | otherwise       = SignSplit zeroCents amt

    -- Every category's own group, looked up once (MOD-1) instead of via
    -- a 'Data.List.find' re-scan of @categories@ per
    -- 'CategorySpending' row per group (an $O(|G| \cdot |C|^2)$ cost,
    -- Report.hs:346) — 'toGroupSpending' below reads @cat.groupId@
    -- straight out of this 'IdMap' in $O(1)$.
    catGroupIndex :: IdMap CategoryId CategoryGroupId
    catGroupIndex = fromListId [(cat.id, cat.groupId) | cat <- categories]

    -- (category, gross outflow, refunds, net spent)
    categoryRows :: [(Category, Cents, Cents, Cents)]
    categoryRows =
      [ (cat, gross, refunds, netSpentOf gross refunds)
      | cat <- categories
      , let SignSplit gross refunds = findWithDefaultId mempty cat.id categoryRaw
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
        inGroup cs = lookupId cs.categoryId catGroupIndex == Just g.id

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
    onBudgetIds = fromListIdSet [a.id | a <- accounts, isOnBudget a]
    isOpeningBalance tx = tx.payee == "Opening Balance"

    -- Every on-budget transaction bucketed by its own 'YearMonth' in
    -- one $O(T)$ pass (MOD-1), instead of 'pointFor' re-scanning the
    -- whole of @txs@ once per month in @months@ (an $O(M \times T)$
    -- cost).
    txsByMonth :: Map.Map YearMonth [Transaction]
    txsByMonth = Map.fromListWith (++)
      [ (dayToYearMonth tx.date, [tx]) | tx <- txs, memberIdSet tx.accountId onBudgetIds ]

    pointFor month' = CashFlowMonth
      { month          = month'
      , inflows        = inflows'
      , netCategorized = netCategorized
      , netCashFlow    = netCashFlow
      , savingsRateBp  = if inflows' > zeroCents then Just (ratioBasisPoints netCashFlow inflows') else Nothing
      }
      where
        monthTxs = Map.findWithDefault [] month' txsByMonth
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

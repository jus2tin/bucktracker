{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Pure budget math: category month balances, rollover between
-- months, account balances, and Ready to Assign — all derived from
-- transactions and assignments on the fly, never stored directly
-- (DECISIONS.md §3-5).
module Domain.Budget
  ( Assignment (..)
  , CategoryMonth (..)
  , available
  , Rollover (..)
  , rolloverCategoryMonth
  , rolloverCategoryMonthWith
  , defaultCategoryRolloverPolicy
  , effectivePolicy
  , carriedDebtTotal
  , nextCarriedIn
  , categoryActivity
  , buildCategoryMonth
  , accountInflows
  , accountBalance
  , clearedBalance
  , onBudgetBalanceTotal
  , assignedTotal
  , readyToAssign
  , budgetBalancesAccounts
  , applyCreditCardReservations
  , savingsGroupParity
  , MonthlyBudget (..)
  , rolloverMonths
  , rolloverMonthsWith
  , monthsThrough
  , budgetFor
  , CopyAssignmentMode (..)
  , copyAssignmentsFromPreviousMonth
  , CoverOverspentPlan (..)
  , coverOverspentPlan
  , MoveSource (..)
  , planMoveMoney
  ) where

import Data.List (find, sortOn)
import Data.List.NonEmpty (toList)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Traversable (mapAccumL)
import Domain.Account (Account, isOnBudget)
import Domain.Algebra (jordanSplit)
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (MoveRequiresDistinctCategories))
import Domain.Id (IdMap, emptyIdMap, findWithDefaultId, fromListId)
import Domain.Settings
  ( CategoryRolloverPolicy (..)
  , OverspendPolicy (CarryCategoryDebt, StrictRtaReset)
  , SurplusPolicy (CapCarryAt, KeepInCategory, SweepToRta)
  , UserSettings (..)
  )
import Domain.Transaction
  ( Categorization (..)
  , Transaction
  , TransactionLine (..)
  , transactionAmount
  )
import Domain.Types
  ( AccountId
  , AccountType (CreditCard, Savings)
  , Cents
  , CategoryGroupId
  , CategoryId
  , PositiveCents
  , TransactionStatus (Uncleared)
  , YearMonth
  , dayToYearMonth
  , negateCents
  , nextYearMonth
  , positiveCentsToCents
  , prevYearMonth
  , zeroCents
  )

-- | How much money has been assigned to a category this month. This is
-- a user budget entry, not a transaction. A pure value with no
-- cross-field invariant, so its fields are plain and exported
-- (@Assignment (..)@) rather than hidden behind 'HasField' instances.
data Assignment = Assignment
  { categoryId :: CategoryId
  , month      :: YearMonth
  , amount     :: Cents
  } deriving stock (Eq, Show)

-- | The full state of one category in one month.
data CategoryMonth = CategoryMonth
  { categoryId :: CategoryId
  , month      :: YearMonth
  , assigned   :: Cents -- ^ assigned this month
  , activity   :: Cents -- ^ sum of transaction lines this month, already signed
  , carriedIn  :: Cents -- ^ carried over from the previous month, always >= 0
  } deriving stock (Eq, Show)

-- | Invariant 4: available balance = carried in + assigned + activity.
-- "Activity" here is already signed (expenses negative), so this single
-- addition is equivalent to "... − expenses" with expenses as a
-- positive amount; see DECISIONS.md §5.
available :: CategoryMonth -> Cents
available cm = cm.carriedIn <> cm.assigned <> cm.activity

-- | Result of the month rollover for one category.
data Rollover = Rollover
  { carry         :: Cents -- ^ into the next month, always >= 0
  , rtaAdjustment :: Cents -- ^ impact on Ready to Assign, always <= 0
  } deriving stock (Eq, Show)

-- | The YNAB month rollover: a non-negative balance carries forward, a
-- negative balance (overspending) resets the category to 0 and the
-- whole shortfall is deducted from Ready to Assign. No money is ever
-- lost or created here: @r.carry \<\> r.rtaAdjustment == available cm@
-- holds for every 'CategoryMonth' (hard-tested in @BudgetSpec@).
rolloverCategoryMonth :: CategoryMonth -> Rollover
rolloverCategoryMonth = rolloverCategoryMonthWith defaultCategoryRolloverPolicy

-- | nYNAB's strict reset, keep-in-category surplus — what every
-- category rolled over as before Step SET-2's per-category\/per-user
-- policies existed. 'rolloverCategoryMonth' is just this applied to
-- every category unconditionally; 'Db.Budget.loadBudgetHistoryTx'\/
-- 'archiveCategoryIfClean' fall back to this for a category id that
-- (by construction) always actually has a matching 'Domain.Category.Category'.
defaultCategoryRolloverPolicy :: CategoryRolloverPolicy
defaultCategoryRolloverPolicy = CategoryRolloverPolicy StrictRtaReset KeepInCategory

-- | Falls back from @cat@'s own override to @settings@'s defaults
-- (Step SET-2 §3.1) — the one place "which policy actually applies to
-- this category" is decided.
effectivePolicy :: UserSettings -> Category -> CategoryRolloverPolicy
effectivePolicy settings cat =
  CategoryRolloverPolicy
    { overspend = fromMaybe settings.defaultOverspendPolicy cat.overspendOverride
    , surplus   = fromMaybe settings.defaultSurplusPolicy cat.surplusOverride
    }

-- | The exact Jordan-split transition function (Step SET-2 §3.2): a
-- non-negative balance's surplus either stays in the category
-- ('KeepInCategory'), sweeps entirely back to Ready to Assign
-- ('SweepToRta'), or carries up to a cap and sweeps the rest
-- ('CapCarryAt', defensively re-clamped at 'zeroCents' even though
-- 'Domain.Settings.mkSurplusPolicy' already rejects a negative cap); a
-- negative balance either resets to 'zeroCents' and the whole shortfall
-- is deducted from Ready to Assign ('StrictRtaReset'), or carries
-- forward as category debt untouched ('CarryCategoryDebt', YNAB4's "Red
-- Arrow Right"). No money is ever lost or created by any combination:
-- @r.carry \<\> r.rtaAdjustment == available cm@ holds for every policy
-- (QuickCheck property ALG-1 in @Domain.BudgetSpec@).
rolloverCategoryMonthWith :: CategoryRolloverPolicy -> CategoryMonth -> Rollover
rolloverCategoryMonthWith policy cm = Rollover (carryPlus <> carryMinus) (rtaPlus <> rtaMinus)
  where
    (xPlus, xMinus) = jordanSplit (available cm)
    carryPlus = case policy.surplus of
      KeepInCategory -> xPlus
      SweepToRta     -> zeroCents
      CapCarryAt cap -> min (max zeroCents cap) xPlus
    rtaPlus = xPlus <> negateCents carryPlus
    carryMinus = case policy.overspend of
      StrictRtaReset    -> zeroCents
      CarryCategoryDebt -> xMinus
    rtaMinus = xMinus <> negateCents carryMinus

-- | What the next month gets as the carried-in amount for this category.
nextCarriedIn :: CategoryMonth -> Cents
nextCarriedIn = (.carry) . rolloverCategoryMonth

-- | Sum of the transaction lines for one category, in one month.
--
-- Takes @accounts@ purely as defense-in-depth: 'Db.Transaction.insertSpending'
-- already rejects a 'Categorized' transaction on a non-on-budget account
-- before it's ever persisted, but this function has no way to know
-- that's true of its @txs@ argument — a future caller assembling @txs@
-- some other way shouldn't be able to silently break invariant 1 just by
-- including a tracking account's transactions. Mirrors 'accountInflows'.
categoryActivity :: [Account] -> CategoryId -> YearMonth -> [Transaction] -> Cents
categoryActivity accounts cid month' txs = mconcat
  [ l.amount
  | tx <- txs
  , dayToYearMonth tx.date == month'
  , isOnBudgetAccountIn accounts tx.accountId
  , Categorized ls <- [tx.categorization]
  , l <- toList ls
  , l.categoryId == cid
  ]

-- | Build the 'CategoryMonth' for one category from the raw ledger
-- (assignments + transactions). @carriedIn@ comes from the previous
-- month ('nextCarriedIn' on the previous 'CategoryMonth'), or is
-- 'zeroCents' for the very first month.
buildCategoryMonth
  :: [Account] -> CategoryId -> YearMonth -> Cents -> [Assignment] -> [Transaction] -> CategoryMonth
buildCategoryMonth accounts cid month' carriedIn' assignments txs = CategoryMonth
  { categoryId = cid
  , month      = month'
  , assigned   = mconcat
      [ a.amount | a <- assignments, a.categoryId == cid, a.month == month' ]
  , activity   = categoryActivity accounts cid month' txs
  , carriedIn  = carriedIn'
  }

-- | Sum of all 'Inflow' transactions on on-budget accounts in a month:
-- this is the money flowing into Ready to Assign this month. Inflows on
-- tracking accounts deliberately don't count (they're not part of the
-- budget) — just like their account balance falls outside
-- 'onBudgetBalanceTotal'.
accountInflows :: [Account] -> YearMonth -> [Transaction] -> Cents
accountInflows accounts month' txs = mconcat
  [ amount
  | tx <- txs
  , dayToYearMonth tx.date == month'
  , isOnBudgetAccountIn accounts tx.accountId
  , Inflow amount <- [tx.categorization]
  ]

-- | Shared by 'accountInflows' and 'categoryActivity'.
isOnBudgetAccountIn :: [Account] -> AccountId -> Bool
isOnBudgetAccountIn accounts aid = any (\a -> a.id == aid && isOnBudget a) accounts

-- | Balance of one account: sum of all transaction amounts on it.
accountBalance :: AccountId -> [Transaction] -> Cents
accountBalance aid txs = mconcat
  [ transactionAmount tx | tx <- txs, tx.accountId == aid ]

-- | The balance reconciliation checks against a bank statement: only
-- transactions the bank has already shown ('Cleared' or 'Reconciled'),
-- never 'Uncleared' ones still in flight. Reconciliation itself stays a
-- pure comparison done by the caller
-- (@clearedBalance aid txs == bankStatementBalance@) rather than a
-- separate domain type — see DECISIONS.md §3, "Status & payees".
clearedBalance :: AccountId -> [Transaction] -> Cents
clearedBalance aid txs = mconcat
  [ transactionAmount tx
  | tx <- txs
  , tx.accountId == aid
  , tx.status /= Uncleared
  ]

-- | Sum of the balances of all on-budget accounts — the left-hand side
-- of invariant 1.
onBudgetBalanceTotal :: [Account] -> [Transaction] -> Cents
onBudgetBalanceTotal accounts txs = mconcat
  [ accountBalance a.id txs | a <- accounts, isOnBudget a ]

-- | Total assigned to all categories in a month.
assignedTotal :: YearMonth -> [Assignment] -> Cents
assignedTotal month' assignments = mconcat
  [ a.amount | a <- assignments, a.month == month' ]

-- | Ready to Assign at the end of a month: what came into Ready to
-- Assign this month, plus new inflows, minus everything assigned to
-- categories this month.
readyToAssign
  :: Cents -> [Account] -> YearMonth -> [Assignment] -> [Transaction] -> Cents
readyToAssign rtaCarriedIn accounts month' assignments txs =
  rtaCarriedIn <> accountInflows accounts month' txs <> negateCents (assignedTotal month' assignments)

-- | Invariant 1: the sum of on-budget account balances always equals
-- the sum of all category balances plus Ready to Assign. This holds as
-- long as (a) every 'Categorized' transaction lives on an on-budget
-- account and every category referenced by a line is also present in
-- @categoryMonths@, and (b) every transfer connects two on-budget (or
-- two tracking) accounts, never mixed — see DECISIONS.md §3 for the
-- known v0.1 limitation behind this.
budgetBalancesAccounts
  :: [Account] -> [CategoryMonth] -> Cents -> [Transaction] -> Bool
budgetBalancesAccounts accounts categoryMonths rta txs =
  onBudgetBalanceTotal accounts txs == foldMap available categoryMonths <> rta

-- | Which 'CategoryId' is each 'CreditCard' account's own dedicated
-- payment category (Step SET-4 §5.1, set up atomically by
-- 'Db.Account.insertAccount') — built once so
-- 'applyCreditCardReservations' doesn't re-scan @accounts@ once per
-- category.
creditCardPaymentCategories :: [Account] -> Map AccountId CategoryId
creditCardPaymentCategories accounts =
  Map.fromList [ (a.id, pid) | a <- accounts, a.accountType == CreditCard, Just pid <- [a.paymentCategoryId] ]

-- | This month's 'CreditCard'-sourced 'Categorized' outflow lines
-- against @cid@, bucketed per card account — only negative (expense)
-- lines count toward a reservation: a positive line (e.g. a return)
-- never needs one.
creditCardOutflowsByCard :: Map AccountId CategoryId -> CategoryId -> YearMonth -> [Transaction] -> Map AccountId Cents
creditCardOutflowsByCard cardPayCats cid month' txs =
  Map.fromListWith (<>)
    [ (tx.accountId, l.amount)
    | tx <- txs
    , dayToYearMonth tx.date == month'
    , Map.member tx.accountId cardPayCats
    , Categorized ls <- [tx.categorization]
    , l <- toList ls
    , l.categoryId == cid
    , l.amount < zeroCents
    ]

-- | Step SET-4 §5.1's auto-reservation law: for every 'CreditCard'
-- account's purchase against a category @C@ this month, moves the
-- cash-backed portion @r = min(s, max(0, available_C^before))@ of the
-- spend out of @C@ and into that card's own payment category, as a
-- zero-sum shift of 'activity' between the two — so
-- 'budgetBalancesAccounts' (Invariant 1) holds exactly as it did
-- before this redistribution: no cent is created or destroyed here,
-- only relabeled between two categories already in @categoryMonths@.
-- Paying the card's own monthly bill is an ordinary 'TransferLeg'
-- between two on-budget accounts (DECISIONS.md §3) and needs no
-- special handling here at all.
--
-- @available_C^before@ is read with this month's card-sourced outflows
-- on @C@ set aside — i.e. what @C@ would show with only its non-card
-- activity this month — computed once per @(category, month)@ in
-- aggregate, not per transaction, the same level every other
-- 'CategoryMonth' function in this module works at (e.g.
-- 'categoryActivity'). When @C@ has purchases from more than one
-- 'CreditCard' account in the same month, each card's reservation is
-- capped independently against that same baseline (not against a
-- shared, decreasing pool) — a deliberate simplification for the
-- overwhelmingly common one-category-funds-one-card case.
--
-- A card whose own payment 'CategoryMonth' isn't present in
-- @categoryMonths@ at all is skipped entirely rather than only
-- debiting @C@ — the zero-sum shift only ever happens when both sides
-- of it actually exist in the list, so a cent is never silently
-- dropped from the total.
applyCreditCardReservations :: [Account] -> [Transaction] -> [CategoryMonth] -> [CategoryMonth]
applyCreditCardReservations accounts txs categoryMonths = foldl' applyOne categoryMonths deltas
  where
    cardPayCats = creditCardPaymentCategories accounts
    knownIds = Set.fromList (map (.categoryId) categoryMonths)

    deltas :: [(CategoryId, CategoryId, Cents)]
    deltas =
      [ (cm.categoryId, paymentCid, r)
      | cm <- categoryMonths
      , (cardAccId, cardOutflow) <- Map.toList (creditCardOutflowsByCard cardPayCats cm.categoryId cm.month txs)
      , Just paymentCid <- [Map.lookup cardAccId cardPayCats]
      , Set.member paymentCid knownIds
      , let s = negateCents cardOutflow
            baseline = max zeroCents (cm.activity <> negateCents cardOutflow <> cm.assigned <> cm.carriedIn)
            r = min s baseline
      , r > zeroCents
      ]

    applyOne cms (cid, paymentCid, r) = [adjust cm | cm <- cms]
      where
        adjust cm
          | cm.categoryId == cid        = cm {activity = cm.activity <> negateCents r}
          | cm.categoryId == paymentCid = cm {activity = cm.activity <> r}
          | otherwise                   = cm

-- | Dutch *Spaarpotjes* parity (Step SET-4 §5.2): compares the total
-- balance of every 'Savings' account against the total 'available' of
-- every category in @groupId@ (the user's own @"Savings Goals"@
-- category group, resolved by the caller — 'Domain.Budget' has no
-- opinion on which group that is). Returns
-- @(accountsTotal, categoriesTotal, delta)@ so 'Api.View.Budget' can
-- show either a clean "✓" when @delta == zeroCents@, or the exact
-- mismatch to transfer otherwise, without recomputing any of the three
-- itself.
savingsGroupParity :: [Account] -> [Transaction] -> CategoryGroupId -> [Category] -> MonthlyBudget -> (Cents, Cents, Cents)
savingsGroupParity accounts txs groupId categories mb = (accountsTotal, categoriesTotal, delta)
  where
    accountsTotal = mconcat [accountBalance a.id txs | a <- accounts, a.accountType == Savings]
    groupCategoryIds = Set.fromList [c.id | c <- categories, c.groupId == groupId]
    categoriesTotal = mconcat [available cm | cm <- mb.categoryMonths, Set.member cm.categoryId groupCategoryIds]
    delta = accountsTotal <> negateCents categoriesTotal

-- | One month's rollover-folded budget state: every tracked category's
-- 'CategoryMonth' (after applying the carry it actually received from
-- the previous month), plus Ready to Assign at the end of that month
-- (before *this* month's own rollover is applied — that adjustment only
-- lands on the carry-in of the month after).
data MonthlyBudget = MonthlyBudget
  { month          :: YearMonth
  , categoryMonths :: [CategoryMonth]
  , readyToAssign  :: Cents
  } deriving stock (Eq, Show)

-- | Sum of every category's negative @carriedIn@ in @mb@ (Step SET-2's
-- cash-backing safety guard, §3.1): nonzero exactly when one or more
-- categories use 'CarryCategoryDebt' and are currently sitting on
-- carried-forward debt, which offsets positive @available@ elsewhere in
-- @sum(available)@ without being obvious from the total alone — see
-- 'Api.View.Budget.rtaBar''s amber pill.
carriedDebtTotal :: MonthlyBudget -> Cents
carriedDebtTotal mb = mconcat [min zeroCents cm.carriedIn | cm <- mb.categoryMonths]

-- | One ledger's worth of pre-bucketed per-month deltas (MOD-1):
-- strict (under 'StrictData') unpacked fields instead of the lazy
-- @(Map, Map)@ pair 'rolloverMonths' used to accumulate through its own
-- @foldl'@ — a bare tuple accumulator only forces its outer constructor
-- to WHNF on every step, never the 'Map's inside it, so the un-forced
-- @Map.insertWith@ thunks used to pile up one per transaction instead
-- of being evaluated as they're built.
data LedgerBuckets = LedgerBuckets
  { ledgerSpending :: !(Map (YearMonth, CategoryId) Cents)
  , ledgerInflow   :: !(Map YearMonth Cents)
  }

-- | What carries from one month's rollover into the next (MOD-1): each
-- category's already-'nextCarriedIn' carry, kept in a lean 'IdMap'
-- instead of rebuilding a @Map CategoryId CategoryMonth@ (the *whole*
-- previous month's rows) from scratch on every step, and Ready to
-- Assign's own carry-in as a plain scalar.
data RolloverCarry = RolloverCarry
  { carryIndex :: !(IdMap CategoryId Cents)
  , rtaCarry   :: !Cents
  }

-- | Folds the YNAB month rollover (DECISIONS.md §3, "Categories &
-- months") across a whole sequence of months, for every tracked
-- category: each month's per-category carry ('nextCarriedIn') and
-- Ready to Assign shortfall (the rollover's @rtaAdjustment@) feed into
-- the next month's carry-in, instead of every month starting fresh at
-- 'zeroCents' — closing the gap named in DECISIONS.md §8, H-5
-- (previously, 'budgetBalancesAccounts' was only ever exercised
-- single-month).
--
-- @months@ must already be in ascending chronological order — this
-- doesn't re-sort or deduplicate it, it just folds left to right, one
-- rollover per step via 'Data.Traversable.mapAccumL' (MOD-1, replacing
-- a @reverse . foldl'@ that built its history newest-first purely to
-- reverse it back afterwards). The very first month starts fresh: every
-- category's carry and the Ready to Assign carry-in are both
-- 'zeroCents', since there's no "month 0" to carry in from. @txs@ and
-- @assignments@ can safely span more than just @months@ (every lookup
-- below goes through a 'Map' built once up front, so a wider
-- @txs@\/@assignments@ than @months@ costs nothing extra per month).
--
-- AUDIT-31: @assignments@ and @txs@ are each bucketed into 'Map's
-- exactly once before the month fold starts — assignments by
-- @(YearMonth, CategoryId)@ and by @YearMonth@ alone; transactions into
-- a single strict 'LedgerBuckets' (MOD-1), both restricted to on-budget
-- accounts — so the fold itself is @O(M * C * log(M * C))@ map lookups
-- instead of re-scanning all of @assignments@\/@txs@ for every @(month,
-- category)@ pair (@O((A+T) * log(A+T) + M * C * log(M * C))@
-- overall). Produces byte-identical results to the equivalent naive
-- 'buildCategoryMonth'\/'readyToAssign' calls this replaces.
rolloverMonths
  :: [Account] -> [CategoryId] -> [YearMonth] -> [Assignment] -> [Transaction] -> [MonthlyBudget]
rolloverMonths = rolloverMonthsWith (const defaultCategoryRolloverPolicy)

-- | Like 'rolloverMonths', but resolving each category's rollover policy
-- through @policyFor@ instead of always applying 'defaultCategoryRolloverPolicy'
-- (Step SET-2 §3.1\/§6.1.2) — @policyFor@ is typically
-- 'effectivePolicy' settings, partially applied per category, so a mix
-- of per-category overrides and per-user defaults can coexist in the
-- same month fold. 'rolloverMonths' is just this with every category on
-- the pre-SET-2 default; sharing this one code path (instead of two
-- near-duplicate folds) is what keeps that default behaviour byte-
-- identical to before.
rolloverMonthsWith
  :: (CategoryId -> CategoryRolloverPolicy)
  -> [Account] -> [CategoryId] -> [YearMonth] -> [Assignment] -> [Transaction] -> [MonthlyBudget]
rolloverMonthsWith policyFor accounts categoryIds months assignments txs = snd (mapAccumL stepRollover initialCarry months)
  where
    onBudgetIds = Set.fromList [a.id | a <- accounts, isOnBudget a]

    -- Per-@(month, category)@ assigned amount, and per-month total
    -- assigned across *every* category (not just @categoryIds@ —
    -- 'readyToAssign' always deducts the whole month's assignments,
    -- mirroring the un-indexed 'assignedTotal').
    assignedByCategoryIndex :: Map.Map (YearMonth, CategoryId) Cents
    assignedByCategoryIndex = Map.fromListWith (<>) [ ((a.month, a.categoryId), a.amount) | a <- assignments ]

    assignedByMonthIndex :: Map.Map YearMonth Cents
    assignedByMonthIndex = Map.fromListWith (<>) [ (a.month, a.amount) | a <- assignments ]

    -- Per-@(month, category)@ 'Categorized' spending, and per-month
    -- 'Inflow' total, both restricted to on-budget accounts in one pass
    -- over @txs@ — mirrors 'categoryActivity'\/'accountInflows' exactly,
    -- just bucketed once instead of re-filtered on every call.
    buckets :: LedgerBuckets
    buckets = foldl' bucketTx (LedgerBuckets Map.empty Map.empty) txs

    bucketTx acc@(LedgerBuckets spending inflow) tx
      | not (Set.member tx.accountId onBudgetIds) = acc
      | otherwise = case tx.categorization of
          Categorized ls ->
            LedgerBuckets
              (foldl' (\m l -> Map.insertWith (<>) (txMonth, l.categoryId) l.amount m) spending (toList ls))
              inflow
          Inflow amount  -> LedgerBuckets spending (Map.insertWith (<>) txMonth amount inflow)
          TransferLeg {} -> acc
      where
        txMonth = dayToYearMonth tx.date

    initialCarry :: RolloverCarry
    initialCarry = RolloverCarry emptyIdMap zeroCents

    -- 'Data.Traversable.mapAccumL''s step: thread 'RolloverCarry'
    -- forward across @months@ (ascending), emitting each month's
    -- 'MonthlyBudget' as we go — no @reverse@ needed afterwards, since
    -- 'mapAccumL' already preserves the input list's order.
    stepRollover carry month' = (nextCarry, mb)
      where
        mb = buildMonth month' carry
        rolloverFor cm = rolloverCategoryMonthWith (policyFor cm.categoryId) cm
        nextCarry = RolloverCarry
          { carryIndex = fromListId [ (cm.categoryId, (rolloverFor cm).carry) | cm <- mb.categoryMonths ]
          , rtaCarry   = mb.readyToAssign <> foldMap ((.rtaAdjustment) . rolloverFor) mb.categoryMonths
          }

    buildMonth month' carry = MonthlyBudget
      { month          = month'
      , categoryMonths =
          [ CategoryMonth
              { categoryId = cid
              , month      = month'
              , assigned   = Map.findWithDefault zeroCents (month', cid) assignedByCategoryIndex
              , activity   = Map.findWithDefault zeroCents (month', cid) buckets.ledgerSpending
              , carriedIn  = findWithDefaultId zeroCents cid carry.carryIndex
              }
          | cid <- categoryIds
          ]
      , readyToAssign =
          carry.rtaCarry
            <> Map.findWithDefault zeroCents month' buckets.ledgerInflow
            <> negateCents (Map.findWithDefault zeroCents month' assignedByMonthIndex)
      }

-- | Every month from the earliest assignment/transaction through
-- whichever month is being viewed, ascending — what 'rolloverMonths'
-- needs to fold the carry/Ready-to-Assign all the way forward (rather
-- than restarting at 'zeroCents' every time, DECISIONS.md §8 H-5). With
-- no history yet, that's just @[viewedMonth]@; viewing a month before
-- any recorded activity, or after it, both still work — the range
-- always includes @viewedMonth@ itself. Shared by 'Api.Budget' (to
-- render the viewed month) and 'Api.Categories' (to check a category's
-- *current* balance before allowing it to be archived).
monthsThrough :: YearMonth -> [Assignment] -> [Transaction] -> [YearMonth]
monthsThrough viewedMonth assignments txs = takeWhile (<= end) (iterate nextYearMonth start)
  where
    activityMonths = map (.month) assignments ++ map (dayToYearMonth . (.date)) txs
    start = foldl' min viewedMonth activityMonths
    end = foldl' max viewedMonth activityMonths

-- | The 'MonthlyBudget' for @viewedMonth@ out of what 'rolloverMonths'
-- folded. The 'Nothing' branch is unreachable: 'monthsThrough' always
-- includes @viewedMonth@, so 'rolloverMonths' always produces a
-- matching entry — kept total (no 'Prelude.head'/partial pattern)
-- rather than relying on that invariant with a crash.
budgetFor :: YearMonth -> [MonthlyBudget] -> MonthlyBudget
budgetFor viewedMonth budgets =
  case find ((== viewedMonth) . (.month)) budgets of
    Just mb -> mb
    Nothing -> MonthlyBudget viewedMonth [] zeroCents

-- | "Copy Last Month" (Track UX Step UX-3, payday allocation loop): for
-- every active (non-archived) category whose own assignment in @ym@ is
-- still 'zeroCents' — i.e. nothing has touched it yet this month — looks
-- up what it was assigned in @prevYearMonth ym@, and keeps that amount
-- only when it's strictly positive. Negative previous assignments
-- (money moved *out* of a category back to Ready to Assign, see
-- 'Api.Budget.assignHandler'\'s Haddock) are deliberately skipped rather
-- than blindly re-subtracted: copying a withdrawal forward would silently
-- zero out Ready to Assign a second time for no reason. A pure
-- suggestion only — 'Db.Assignment.setAssignmentsBatchIfActive' is what
-- actually writes it, and only once the user explicitly clicks "Copy
-- Last Month".
--
-- Idempotent by construction: once a category has been given *any*
-- assignment this month (whether by this very copy, or a manual one),
-- it's no longer 'zeroCents' in @ym@, so a second call with the updated
-- @assignments@ list no longer selects it — see @Domain.BudgetSpec@.
--
-- Track G Step G-3 adds 'OverwriteAllActive' without duplicating this
-- logic: the only difference from 'FillEmptyOnly' is whether a
-- category's *current* assignment in @ym@ is even checked before
-- copying over it.
data CopyAssignmentMode
  = FillEmptyOnly
  | OverwriteAllActive
  deriving stock (Eq, Show, Bounded, Enum)

copyAssignmentsFromPreviousMonth
  :: CopyAssignmentMode -> YearMonth -> [Category] -> [Assignment] -> Map CategoryId Cents
copyAssignmentsFromPreviousMonth mode ym categories assignments =
  Map.fromList
    [ (cat.id, prevAmt)
    | cat <- categories
    , not (isArchivedCategory cat)
    , mode == OverwriteAllActive || assignedIn ym cat.id == zeroCents
    , let prevAmt = assignedIn (prevYearMonth ym) cat.id
    , prevAmt > zeroCents
    ]
  where
    assignedIn month' cid = mconcat [a.amount | a <- assignments, a.categoryId == cid, a.month == month']

-- | Result of planning "Cover Overspent from Ready to Assign" (Track G
-- Step G-3): which categories' assignments 'coverOverspentPlan' raises,
-- each to the exact new amount 'Db.Assignment.setAssignmentsBatchIfActive'
-- should write, and how much of the total shortfall Ready to Assign
-- couldn't cover — surfaced explicitly rather than silently dropped, so
-- 'Api.View.Budget' can turn a positive 'uncovered' into a warning
-- banner instead of hiding it.
data CoverOverspentPlan = CoverOverspentPlan
  { assignments :: Map CategoryId Cents
  , uncovered   :: Cents
  } deriving stock (Eq, Show)

-- | "Cover Overspent from Ready to Assign" (Track G Step G-3): tops up
-- every active category in @mb@ with a negative 'available' balance
-- just enough to reach 'zeroCents', funded strictly out of
-- @mb.readyToAssign@ and never beyond it — never inventing money, and
-- never touching an archived category (which
-- 'Db.Assignment.setAssignmentsBatchIfActive' would reject as
-- 'Domain.Error.ArchivedCategory' anyway).
--
-- Processes overspent categories in ascending 'CategoryId' order, a
-- fixed tie-break independent of @categories@'s own order, so the same
-- input always produces the same plan; once Ready to Assign runs out
-- partway through, every category from that point on is simply left
-- uncovered rather than covered anyway — @uncovered@ carries exactly
-- how much of the total shortfall is still unfunded.
--
-- Preserves Invariant 1 ('budgetBalancesAccounts') by construction:
-- every cent in @assignments@ comes straight out of
-- @mb.readyToAssign@ (itself derived from 'assignedTotal', see
-- 'readyToAssign'), so applying this plan as ordinary assignment
-- writes only ever moves money from Ready to Assign into a category,
-- never creating or destroying any (QuickCheck in @Domain.BudgetSpec@).
coverOverspentPlan :: [Category] -> MonthlyBudget -> CoverOverspentPlan
coverOverspentPlan categories mb = snd (foldl' step (startingRta, CoverOverspentPlan Map.empty zeroCents) overspent)
  where
    activeIds = Set.fromList [c.id | c <- categories, not (isArchivedCategory c)]
    overspent =
      sortOn (.categoryId)
        [cm | cm <- mb.categoryMonths, Set.member cm.categoryId activeIds, available cm < zeroCents]
    startingRta = max zeroCents mb.readyToAssign
    step (remainingRta, plan) cm
      | covered > zeroCents =
          ( remainingRta <> negateCents covered
          , plan
              { assignments = Map.insert cm.categoryId (cm.assigned <> covered) plan.assignments
              , uncovered   = plan.uncovered <> (shortfall <> negateCents covered)
              }
          )
      | otherwise = (remainingRta, plan {uncovered = plan.uncovered <> shortfall})
      where
        shortfall = negateCents (available cm)
        covered = min shortfall remainingRta

-- | Where "Cover from another category" (Track UX Step UX-4's
-- move-money loop) pulls @amt@ from — either straight out of Ready to
-- Assign, or out of another category's own current-month assignment.
data MoveSource
  = MoveFromReadyToAssign
  | MoveFromCategory CategoryId
  deriving stock (Eq, Show)

-- | The pure plan behind one "move money" action: which
-- @(CategoryId, newAssignedAmount)@ pairs 'Db.Assignment.moveAssignment'
-- needs to write to move @amt@ from @source@ into @targetCid@, read
-- against @mb@'s already-folded 'MonthlyBudget' (so a category with no
-- assignment row yet reads as 'zeroCents', never a lookup failure).
--
-- * @MoveFromReadyToAssign@: only @targetCid@'s own assigned amount
--   goes up by @amt@ — Ready to Assign isn't a stored value anywhere
--   (it's derived from 'assignedTotal', see 'readyToAssign'), so
--   raising one category's assignment is already the whole effect;
--   no second pair to write.
-- * @MoveFromCategory srcCid@: @srcCid@'s assignment goes down by
--   @amt@ and @targetCid@'s goes up by the same @amt@, so the total
--   assigned across both — and therefore Ready to Assign — is
--   unchanged. Rejected with 'MoveRequiresDistinctCategories' when
--   @srcCid == targetCid@: moving a category's money to itself is a
--   no-op at best and a confusing way to corrupt the plan (the two
--   pairs below would otherwise both target the same id) at worst.
planMoveMoney
  :: MoveSource -> CategoryId -> PositiveCents -> MonthlyBudget -> Either DomainError [(CategoryId, Cents)]
planMoveMoney source targetCid amt mb = case source of
  MoveFromCategory srcCid | srcCid == targetCid -> Left MoveRequiresDistinctCategories
  MoveFromReadyToAssign -> Right [(targetCid, assignedFor targetCid <> amtCents)]
  MoveFromCategory srcCid ->
    Right [(srcCid, assignedFor srcCid <> negateCents amtCents), (targetCid, assignedFor targetCid <> amtCents)]
  where
    amtCents = positiveCentsToCents amt
    assignedFor cid = maybe zeroCents (.assigned) (find ((== cid) . (.categoryId)) mb.categoryMonths)

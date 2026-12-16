-- | Category targets/goals (Track Settings Step SET-3,
-- docs/phases/track-settings-and-budget-algebra-spec.md §4): pure math
-- only (no 'IO', no @Db@, no @Api@ — CLAUDE.md "Architecture").
--
-- Orthogonal to Track E's bill-specific 'Domain.Recurring.RecurringRule'
-- (the spec's own §4 header): a 'CategoryGoal' sets a funding rule on
-- the envelope itself (a running balance target), never a dated bill.
-- 'fundUnderfundedGoals' composes the two per category — via a plain
-- @max@, a join-semilattice on "how much more this category still
-- needs this month" — so a category carrying both never gets funded
-- twice for the same cent.
module Domain.Goal
  ( -- * Goal kind (the @Db.Field@/HTML-form text-edge representation)
    GoalKind (..)
  , goalKindToText
  , goalKindFromText

    -- * The goal itself
  , CategoryGoal (..)
  , mkCategoryGoal
  , goalKind
  , goalTarget
  , goalTargetMonth

    -- * Pure underfunded formula & one-click funding
  , goalUnderfunded
  , fundUnderfundedGoals
  ) where

import Data.Bifunctor (first)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Domain.Algebra (monus)
import Domain.Budget (CategoryMonth (..), available)
import Domain.Calendar (Months (..), diffMonths)
import Domain.Category (Category, isArchivedCategory)
import Domain.Codec (TextEnum (..), textEnumFromText)
import Domain.Error (DomainError (GoalTargetMustBePositive, InvalidGoalTargetMonth))
import Domain.Id (fromListId, fromListIdSet, lookupId, memberIdSet)
import Domain.Recurring (RecurringRule, isArchivedRecurringRule, monthlyAccrualForMonth)
import Domain.Types
  ( CategoryId
  , Cents
  , PositiveCents
  , YearMonth
  , cents
  , centsValue
  , mkPositiveCents
  , mkYearMonth
  , positiveCentsToCents
  , zeroCents
  )

-- | How a 'CategoryGoal' is tagged in storage/HTML forms — the three
-- goal "shapes" §4 defines, without their payload (mirrors
-- 'Domain.Types.RecurringCadence' alongside 'Domain.Recurring.RecurringSchedule').
data GoalKind
  = MonthlyFunding
  | TargetBalance
  | TargetByMonth
  deriving stock (Eq, Ord, Show, Enum, Bounded)

goalKindToText :: GoalKind -> Text
goalKindToText MonthlyFunding = "monthly_funding"
goalKindToText TargetBalance  = "target_balance"
goalKindToText TargetByMonth  = "target_by_month"

goalKindFromText :: Text -> Maybe GoalKind
goalKindFromText = textEnumFromText

instance TextEnum GoalKind where
  textEnumToText = goalKindToText

-- | A category's own funding target (§4). Every payload is already a
-- sealed 'PositiveCents'/'YearMonth' by the time a 'CategoryGoal'
-- exists — unlike 'Domain.Recurring.RecurringRule', there's no further
-- cross-field invariant left for a hidden constructor to protect, so
-- (mirroring 'Domain.Recurring.RecurringSchedule') the constructors are
-- plainly exported; 'mkCategoryGoal' is still the one place a raw
-- @(kind, target_cents, target_year, target_month)@ storage row gets
-- validated into one.
data CategoryGoal
  = MonthlyFundingGoal PositiveCents              -- ^ Assign at least T every month.
  | TargetBalanceGoal PositiveCents               -- ^ Top up until available >= T.
  | TargetByMonthGoal PositiveCents YearMonth     -- ^ Reach available >= T by targetYm.
  deriving stock (Eq, Show)

-- | Seals a stored/submitted @(kind, target_cents, target_year,
-- target_month)@ row into a 'CategoryGoal' — the one place
-- migration @0011_category_goals.sql@'s own @CHECK@-enforced coupling
-- (target_year\/target_month set iff @kind == TargetByMonth@) is
-- re-validated on the way in (a submitted HTML form) or back out
-- (defense in depth against a row written some other way) of storage,
-- mirroring 'Domain.Recurring.mkRecurringSchedule'.
mkCategoryGoal :: GoalKind -> Cents -> Maybe Int -> Maybe Int -> Either DomainError CategoryGoal
mkCategoryGoal kind rawCents mYear mMonth = do
  target <- maybe (Left GoalTargetMustBePositive) Right (mkPositiveCents rawCents)
  case (kind, mYear, mMonth) of
    (TargetByMonth, Just y, Just m) -> TargetByMonthGoal target <$> first (const InvalidGoalTargetMonth) (mkYearMonth y m)
    (TargetByMonth, _, _)           -> Left InvalidGoalTargetMonth
    (MonthlyFunding, Nothing, Nothing) -> Right (MonthlyFundingGoal target)
    (TargetBalance, Nothing, Nothing)  -> Right (TargetBalanceGoal target)
    (MonthlyFunding, _, _) -> Left InvalidGoalTargetMonth
    (TargetBalance, _, _)  -> Left InvalidGoalTargetMonth

-- | The inverse of 'mkCategoryGoal''s kind half — what
-- @Db.Goal@ writes back into the @goal_kind@ column.
goalKind :: CategoryGoal -> GoalKind
goalKind (MonthlyFundingGoal _)  = MonthlyFunding
goalKind (TargetBalanceGoal _)   = TargetBalance
goalKind (TargetByMonthGoal _ _) = TargetByMonth

-- | Every 'CategoryGoal' variant's target amount — what @Db.Goal@
-- writes back into @target_cents@.
goalTarget :: CategoryGoal -> PositiveCents
goalTarget (MonthlyFundingGoal t)  = t
goalTarget (TargetBalanceGoal t)   = t
goalTarget (TargetByMonthGoal t _) = t

-- | 'Just' the target month, only for 'TargetByMonthGoal' — what
-- @Db.Goal@ writes back into @target_year@\/@target_month@.
goalTargetMonth :: CategoryGoal -> Maybe YearMonth
goalTargetMonth (TargetByMonthGoal _ ym) = Just ym
goalTargetMonth _                        = Nothing

-- | The pure underfunded formula (§4): how much more @cm@'s own
-- assignment this month would need to raise, to meet @goal@, floored
-- at 'zeroCents' via 'monus' (never negative — an already-funded or
-- over-funded goal simply needs nothing more).
goalUnderfunded :: YearMonth -> CategoryMonth -> CategoryGoal -> Cents
goalUnderfunded _ cm (MonthlyFundingGoal t) =
  monus (positiveCentsToCents t) cm.assigned
goalUnderfunded _ cm (TargetBalanceGoal t) =
  monus (positiveCentsToCents t) (available cm)
goalUnderfunded ym cm (TargetByMonthGoal t targetYm) =
  monus monthlyTarget cm.assigned
  where
    -- k >= 1: 'Months' past-due (targetYm < ym) clamps to 0 via 'max',
    -- so a goal whose target month has already passed still asks for
    -- its whole remaining shortfall *this* month (k = 1), rather than
    -- dividing by a zero or negative month count.
    Months delta = diffMonths targetYm ym
    k = max 0 delta + 1
    -- B: the pre-assignment base this month already carries forward
    -- (carried-in balance + this month's own activity so far) — the
    -- starting point the sinking fund still has to climb from, before
    -- this month's own assignment is even considered.
    base = cm.carriedIn <> cm.activity
    neededTotal = monus (positiveCentsToCents t) base
    monthlyTarget = ceilDivCents neededTotal k

-- | Ceiling integer division of a non-negative 'Cents' amount by a
-- strictly positive month count — never rounds a sinking-fund
-- installment *down*, which could otherwise leave the goal's final
-- month permanently short by a cent or two. Computed via 'quotRem'
-- rather than @(a + b - 1) \`div\` b@ (AUDIT-36): that classic formula
-- overflows 'Int64' as soon as @a@ sits within @b@ of 'maxBound',
-- silently wrapping into a small or negative result instead of the
-- intended ceiling.
ceilDivCents :: Cents -> Int -> Cents
ceilDivCents c k = cents (ceilDivInt64 (centsValue c) (fromIntegral (max 1 k)))
  where
    ceilDivInt64 :: Int64 -> Int64 -> Int64
    ceilDivInt64 a b = let (q, r) = a `quotRem` b in if r > 0 then q + 1 else q

-- | The one-click "Fund Underfunded" write (§4's UI integration): every
-- active category carrying a goal, pooled against both its own
-- 'goalUnderfunded' need and any active 'Domain.Recurring.RecurringRule's
-- sharing that category — via a plain @max@ (a join-semilattice on "how
-- much more is needed this month"), so a category with both a goal and
-- a recurring rule is never funded for their *sum*, only for whichever
-- of the two asks for more. Mapped to the *new full assigned amount*
-- (@cm.assigned \<\> need@, never a bare delta) — the same convention
-- 'Domain.Recurring.computeFundingPlan'\/'Domain.Budget.coverOverspentPlan'
-- already use, so 'Db.Assignment.setAssignmentsBatchIfActive' writes it
-- straight through. Only categories whose need is strictly positive
-- appear in the result (idempotent: applying this plan's own output as
-- the new assignments and calling this again always returns
-- 'Map.empty' — QuickCheck property GOAL-1). Skips an archived category
-- entirely, even if it still carries a goal row — the same exclusion
-- 'Domain.Recurring.computeFundingPlan' already applies. Every cent
-- this adds comes straight out of Ready to Assign via the ordinary
-- assignment-write path, so Invariant 1
-- ('Domain.Budget.budgetBalancesAccounts') holds by construction, the
-- same reasoning as 'Domain.Budget.coverOverspentPlan'.
fundUnderfundedGoals
  :: YearMonth -> [Category] -> Map CategoryId CategoryGoal -> [CategoryMonth] -> [RecurringRule] -> Map CategoryId Cents
fundUnderfundedGoals ym categories goals categoryMonths rules =
  Map.fromList
    [ (cid, cm.assigned <> need)
    | (cid, goal) <- Map.toList goals
    , memberIdSet cid activeCatIds
    , Just cm <- [lookupId cid categoryMonthIdx]
    , let goalNeed = goalUnderfunded ym cm goal
    , let recurringNeed = monus (Map.findWithDefault zeroCents cid recurringRequiredMap) cm.assigned
    , let need = max goalNeed recurringNeed
    , need > zeroCents
    ]
  where
    categoryMonthIdx = fromListId [(cm.categoryId, cm) | cm <- categoryMonths]
    activeCatIds = fromListIdSet [c.id | c <- categories, not (isArchivedCategory c)]
    activeRules =
      [ r
      | r <- rules
      , not (isArchivedRecurringRule r)
      , memberIdSet r.categoryId activeCatIds
      ]
    recurringRequiredMap = Map.fromListWith (<>) [(r.categoryId, monthlyAccrualForMonth r ym) | r <- activeRules]

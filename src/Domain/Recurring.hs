{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Recurring obligations & sinking funds: pure math only (no 'IO', no
-- @Db@, no @Api@ — CLAUDE.md "Architecture"). Deliberately orthogonal
-- to the real ledger (DECISIONS.md §10, Track E §1): a 'RecurringRule'
-- never inserts a phantom transaction, it only tells the one-click
-- funding plan how much a category's 'Domain.Budget.Assignment' should
-- be this month.
module Domain.Recurring
  ( -- * Rule & smart constructor
    RecurringRule
  , validateRecurringInputs
  , mkRecurringRule
  , unsafeReconstructRecurringRule
  , isArchivedRecurringRule

    -- * Dates, due months & accruals
  , clampDayInMonth
  , cadencePeriodMonths
  , isDueInMonth
  , monthlyAccrualForMonth

    -- * Month-independent baselines
  , baselineMonthlyAmount
  , fixedObligationMonthlyBaseline
  , discretionaryMonthlyBaseline

    -- * Monthly status & one-click funding
  , RecurringStatus (..)
  , RecurringRuleView (..)
  , RecurringMonthSummary (..)
  , FundMode (..)
  , evaluateRecurringMonth
  , computeFundingPlan
  ) where

import Data.List.NonEmpty (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime, fromGregorian, gregorianMonthLength)
import Domain.Budget (Assignment (..), CategoryMonth (cmAssigned, cmCategory), MonthlyBudget (mbCategoryMonths))
import Domain.Category (Category, catId, isArchivedCategory)
import Domain.Error (DomainError (..))
import Domain.Transaction (Categorization (Categorized), Transaction (..), TransactionLine (..))
import Domain.Types
  ( CategoryId
  , Cents
  , RecurringCadence (..)
  , RecurringRuleId
  , YearMonth
  , centsValue
  , cents
  , dayToYearMonth
  , splitEvenly
  , ymMonth
  , ymYear
  , zeroCents
  )
import Domain.Validation (nonEmptyName)
import GHC.Records (HasField (getField))

-- | A recurring obligation or subscription. @categoryId@ is the
-- natural topical budget category the money is spent on (e.g.
-- Entertainment); @isFixedObligation@ is a completely orthogonal axis
-- — a non-negotiable baseline bill vs. a cancellable subscription
-- (Track E §1). The data constructor and its @_rr*@ fields are
-- deliberately unexported (under 'NoFieldSelectors', no top-level
-- selector function exists for them anyway): the only public, *read-only*
-- access is via the 'HasField' instances below, reached through
-- 'OverloadedRecordDot' (@rule.amount@); the only ways to *build* one
-- are 'mkRecurringRule' and 'unsafeReconstructRecurringRule'.
data RecurringRule = RecurringRule
  { _rrId                :: RecurringRuleId
  , _rrName              :: Text
  , _rrPayeeMatch        :: Text
  , _rrCategoryId        :: CategoryId
  , _rrAmount            :: Cents -- ^ Strictly > 'zeroCents'.
  , _rrCadence           :: RecurringCadence
  , _rrExpectedDay       :: Int   -- ^ 1..31, clamped per month by 'clampDayInMonth'.
  , _rrAnchorMonth       :: Maybe Int -- ^ 'Nothing' for 'CadenceMonthly'; 'Just' 1..12 otherwise.
  , _rrIsFixedObligation :: Bool
  , _rrArchivedAt        :: Maybe UTCTime
  } deriving stock (Eq, Show)

instance HasField "id" RecurringRule RecurringRuleId where
  getField RecurringRule {_rrId = x} = x

instance HasField "name" RecurringRule Text where
  getField RecurringRule {_rrName = x} = x

instance HasField "payeeMatch" RecurringRule Text where
  getField RecurringRule {_rrPayeeMatch = x} = x

instance HasField "categoryId" RecurringRule CategoryId where
  getField RecurringRule {_rrCategoryId = x} = x

instance HasField "amount" RecurringRule Cents where
  getField RecurringRule {_rrAmount = x} = x

instance HasField "cadence" RecurringRule RecurringCadence where
  getField RecurringRule {_rrCadence = x} = x

instance HasField "expectedDay" RecurringRule Int where
  getField RecurringRule {_rrExpectedDay = x} = x

instance HasField "anchorMonth" RecurringRule (Maybe Int) where
  getField RecurringRule {_rrAnchorMonth = x} = x

instance HasField "isFixedObligation" RecurringRule Bool where
  getField RecurringRule {_rrIsFixedObligation = x} = x

instance HasField "archivedAt" RecurringRule (Maybe UTCTime) where
  getField RecurringRule {_rrArchivedAt = x} = x

-- | Validates raw form/service inputs before creating or updating a
-- rule: trims the name\/payee match via 'nonEmptyName', and checks
-- that the amount, day and anchor-month-vs-cadence combination are all
-- legal — the one place every 'RecurringRule' is actually checked,
-- whether it's about to be freshly inserted or have its fields
-- replaced in place (DECISIONS.md §8, M-10).
validateRecurringInputs
  :: Text -- ^ name
  -> Text -- ^ payee_match
  -> Cents -- ^ amount (> 0)
  -> RecurringCadence
  -> Int -- ^ expected_day (1..31)
  -> Maybe Int -- ^ anchor_month ('Nothing' iff 'CadenceMonthly'; 'Just' 1..12 otherwise)
  -> Either DomainError (Text, Text)
validateRecurringInputs rawName rawPayee amt cadence day mAnchor = do
  validName <- nonEmptyName "recurring rule" rawName
  validPayee <- nonEmptyName "payee match" rawPayee
  if amt <= zeroCents
    then Left RecurringAmountMustBePositive
    else
      if day < 1 || day > 31
        then Left (InvalidExpectedDay day)
        else case (cadence, mAnchor) of
          (CadenceMonthly, Nothing) -> Right (validName, validPayee)
          (CadenceQuarterly, Just m) | m >= 1 && m <= 12 -> Right (validName, validPayee)
          (CadenceAnnual, Just m) | m >= 1 && m <= 12 -> Right (validName, validPayee)
          _ -> Left (InvalidAnchorMonth mAnchor)

-- | A newly created rule is, by definition, not archived yet. The
-- ordinary data constructor is deliberately not exported (DECISIONS.md
-- §8, M-10), so this is the one sanctioned way to build a genuinely new
-- 'RecurringRule' from raw input.
mkRecurringRule
  :: RecurringRuleId
  -> Text
  -> Text
  -> CategoryId
  -> Cents
  -> RecurringCadence
  -> Int
  -> Maybe Int
  -> Bool
  -> Either DomainError RecurringRule
mkRecurringRule rid name payee cid amt cadence day mAnchor isFixed =
  (\(n, p) -> RecurringRule rid n p cid amt cadence day mAnchor isFixed Nothing)
    <$> validateRecurringInputs name payee amt cadence day mAnchor

-- | Rebuilds a 'RecurringRule' from data that's already valid — a row
-- read back from storage. See 'Domain.Account.unsafeReconstructAccount'
-- for why this exists instead of exporting the raw constructor.
unsafeReconstructRecurringRule
  :: RecurringRuleId
  -> Text
  -> Text
  -> CategoryId
  -> Cents
  -> RecurringCadence
  -> Int
  -> Maybe Int
  -> Bool
  -> Maybe UTCTime
  -> RecurringRule
unsafeReconstructRecurringRule = RecurringRule

isArchivedRecurringRule :: RecurringRule -> Bool
isArchivedRecurringRule r = isJust r.archivedAt

-- | Clamps an expected day (1..31) to the target calendar month's
-- actual length (e.g. day 31 -> Jan 31, Feb 28\/29, Mar 31) — so a rule
-- set up for "the 31st" degrades to the real last day in a shorter
-- month instead of being an invalid 'Day'. Reused by Track F.
clampDayInMonth :: YearMonth -> Int -> Day
clampDayInMonth ym expectedDay =
  let y = fromIntegral (ymYear ym)
      m = ymMonth ym
      clamped = min (max 1 expectedDay) (gregorianMonthLength y m)
  in fromGregorian y m clamped

-- | Number of months per billing cycle (1, 3, or 12) — what
-- 'monthlyAccrualForMonth' slices the rule's amount into, and the
-- window invariant E-1 sums back over.
cadencePeriodMonths :: RecurringCadence -> Int
cadencePeriodMonths CadenceMonthly   = 1
cadencePeriodMonths CadenceQuarterly = 3
cadencePeriodMonths CadenceAnnual    = 12

-- | Whether a rule's bill falls due in @ym@ — i.e. the month its full
-- amount is actually charged, not every month it accrues toward that
-- charge.
isDueInMonth :: RecurringRule -> YearMonth -> Bool
isDueInMonth r ym = case (r.cadence, r.anchorMonth) of
  (CadenceMonthly, _)        -> True
  (CadenceQuarterly, Just a) -> (ymMonth ym - a) `mod` 3 == 0
  (CadenceAnnual, Just a)    -> ymMonth ym == a
  _                          -> False

-- | The exact, remainder-safe sinking-fund accrual for @ym@: an
-- archived rule accrues nothing; a monthly rule accrues its whole
-- amount every month; a quarterly\/annual rule accrues one
-- 'splitEvenly' slice of its cycle, indexed by how far @ym@ sits past
-- the anchor month. Because 'splitEvenly' puts any remainder cents on
-- the *earliest* slices, every run of 'cadencePeriodMonths' consecutive
-- months — whichever one happens to be due — sums to exactly the
-- rule's amount (invariant E-1), never 1-2 cents short at the due month.
monthlyAccrualForMonth :: RecurringRule -> YearMonth -> Cents
monthlyAccrualForMonth r ym
  | isArchivedRecurringRule r = zeroCents
  | otherwise = case r.cadence of
      CadenceMonthly   -> r.amount
      CadenceQuarterly -> cycleSlice 3 (fromMaybe 1 r.anchorMonth)
      CadenceAnnual    -> cycleSlice 12 (fromMaybe 1 r.anchorMonth)
  where
    cycleSlice n anchor =
      let idx = (ymMonth ym - anchor - 1) `mod` n
          parts = toList (splitEvenly r.amount n)
      in fromMaybe zeroCents (listToMaybe (drop idx parts))

-- | Sum of normalized monthly rates across every active rule matching
-- @predFn@: exact ceiling integer division of
-- @12 * sumMonthly + 4 * sumQuarterly + sumAnnual@ by @12@. Ceiling (not
-- truncation) avoids ever rounding a real obligation downward — Track
-- F's emergency-runway denominator depends on that — and dividing once
-- across the pooled integer total avoids N-rule per-item rounding
-- drift.
baselineMonthlyAmount :: (RecurringRule -> Bool) -> [RecurringRule] -> Cents
baselineMonthlyAmount predFn rules =
  let activeMatching = [r | r <- rules, not (isArchivedRecurringRule r), predFn r]
      weightedSum :: Integer
      weightedSum = sum
        [ toInteger (centsValue r.amount) * weight r.cadence
        | r <- activeMatching
        ]
      weight CadenceMonthly   = 12
      weight CadenceQuarterly = 4
      weight CadenceAnnual    = 1
  in cents (fromIntegral ((weightedSum + 11) `quot` 12))

fixedObligationMonthlyBaseline :: [RecurringRule] -> Cents
fixedObligationMonthlyBaseline = baselineMonthlyAmount (.isFixedObligation)

discretionaryMonthlyBaseline :: [RecurringRule] -> Cents
discretionaryMonthlyBaseline = baselineMonthlyAmount (not . (.isFixedObligation))

-- | Where a single active rule stands this month.
data RecurringStatus
  = StatusPaid   -- ^ A matching outflow already posted in the target category during @ym@.
  | StatusFunded -- ^ Unpaid, but the category's assigned amount already covers its accrual requirement.
  | StatusDue    -- ^ Unpaid and underfunded.
  deriving stock (Eq, Ord, Show)

-- | A pure view/report record (no cross-field invariant): plain
-- unprefixed fields under 'NoFieldSelectors', reached via
-- 'OverloadedRecordDot' (@view.status@) rather than hand-rolled
-- @rrv*@ accessors.
data RecurringRuleView = RecurringRuleView
  { rule           :: RecurringRule
  , monthlyAccrual :: Cents
  , dueDate        :: Maybe Day -- ^ 'Just' ('clampDayInMonth' ym day) iff 'isDueInMonth'.
  , status         :: RecurringStatus
  } deriving stock (Eq, Show)

-- | A pure report record (no cross-field invariant): plain unprefixed
-- fields under 'NoFieldSelectors', reached via 'OverloadedRecordDot'
-- (@rms.fixedBaseline@) rather than hand-rolled @rms*@ accessors.
data RecurringMonthSummary = RecurringMonthSummary
  { month                 :: YearMonth
  , fixedBaseline         :: Cents -- ^ 'fixedObligationMonthlyBaseline', normalized.
  , discretionaryBaseline :: Cents -- ^ 'discretionaryMonthlyBaseline', normalized.
  , combinedBaseline      :: Cents -- ^ Fixed + discretionary.
  , totalAccrualThisMonth :: Cents -- ^ Exact sum of 'monthlyAccrualForMonth' across every active rule in @ym@.
  , remainingUnfunded     :: Cents -- ^ Sum over categories of @max 0 (required accrual - assigned)@.
  , fixedRules            :: [RecurringRuleView]
  , discretionaryRules    :: [RecurringRuleView]
  } deriving stock (Eq, Show)

data FundMode
  = FundFixedOnly
  | FundAll
  deriving stock (Eq, Show)

-- | A rule is 'StatusPaid' in @ym@ iff some 'Transaction' dated in @ym@
-- carries at least one 'Categorized' line that targets this rule's
-- category with a strictly negative (outflow) amount, on a transaction
-- whose payee contains the rule's payee match case-insensitively.
-- Deliberately never matches a positive (refund) line — a refund never
-- counts as having paid the bill.
isPaidInMonth :: YearMonth -> [Transaction] -> RecurringRule -> Bool
isPaidInMonth ym txs r = any txMatches txs
  where
    needle = Text.toCaseFold r.payeeMatch
    txMatches tx =
      dayToYearMonth (txDate tx) == ym
        && needle `Text.isInfixOf` Text.toCaseFold (txPayee tx)
        && hasMatchingOutflowLine tx
    hasMatchingOutflowLine tx = case txCategorization tx of
      Categorized ls -> any lineMatches (toList ls)
      _              -> False
    lineMatches tl = tlCategory tl == r.categoryId && tlAmount tl < zeroCents

-- | Evaluates every active rule for @ym@: per-category accrual
-- requirements are pooled across *all* active rules sharing a category
-- (multiple subscriptions landing in the same envelope sum together),
-- then compared against that category's actual assigned amount from
-- @mb@. Archived rules never appear in @fixedRules@\/@discretionaryRules@
-- — the Api layer lists those separately, from the raw rule list it
-- already has.
evaluateRecurringMonth :: YearMonth -> [RecurringRule] -> MonthlyBudget -> [Transaction] -> RecurringMonthSummary
evaluateRecurringMonth ym rules mb txs = RecurringMonthSummary
  { month                 = ym
  , fixedBaseline         = fixedObligationMonthlyBaseline rules
  , discretionaryBaseline = discretionaryMonthlyBaseline rules
  , combinedBaseline      = fixedObligationMonthlyBaseline rules <> discretionaryMonthlyBaseline rules
  , totalAccrualThisMonth = mconcat [monthlyAccrualForMonth r ym | r <- activeRules]
  , remainingUnfunded     = remainingUnfunded
  , fixedRules            = map toView (filter (.isFixedObligation) activeRules)
  , discretionaryRules    = map toView (filter (not . (.isFixedObligation)) activeRules)
  }
  where
    activeRules = filter (not . isArchivedRecurringRule) rules

    categoryRequiredMap :: Map.Map CategoryId Cents
    categoryRequiredMap = Map.fromListWith (<>) [(r.categoryId, monthlyAccrualForMonth r ym) | r <- activeRules]

    assignedMap :: Map.Map CategoryId Cents
    assignedMap = Map.fromList [(cmCategory cm, cmAssigned cm) | cm <- mbCategoryMonths mb]

    remainingUnfunded = mconcat
      [ cents (max 0 (centsValue req - centsValue (Map.findWithDefault zeroCents cid assignedMap)))
      | (cid, req) <- Map.toList categoryRequiredMap
      ]

    toView r = RecurringRuleView
      { rule           = r
      , monthlyAccrual = monthlyAccrualForMonth r ym
      , dueDate        = if isDueInMonth r ym then Just (clampDayInMonth ym r.expectedDay) else Nothing
      , status         = statusFor r
      }

    statusFor r
      | isPaidInMonth ym txs r = StatusPaid
      | assigned >= required  = StatusFunded
      | otherwise              = StatusDue
      where
        required = Map.findWithDefault zeroCents r.categoryId categoryRequiredMap
        assigned = Map.findWithDefault zeroCents r.categoryId assignedMap

-- | A one-click funding plan: every active, unarchived-category-targeting
-- rule matching @mode@ (fixed-only, or all), pooled per category and
-- compared against what's already assigned in @ym@. Only categories
-- whose current assignment falls short appear in the result, mapped to
-- the *full* required amount (not a delta) — 'Db.Recurring.applyFundingPlan'
-- writes that value straight through 'Db.Assignment.setAssignment'.
-- Never lowers an existing higher assignment, and is idempotent: calling
-- this again right after applying its own output always returns
-- 'Map.empty' (invariant E-4).
computeFundingPlan :: YearMonth -> FundMode -> [RecurringRule] -> [Category] -> [Assignment] -> Map.Map CategoryId Cents
computeFundingPlan ym mode rules cats assigns =
  Map.filterWithKey (\cid req -> Map.findWithDefault zeroCents cid existingAssigned < req) requiredByCat
  where
    activeCatIds = Set.fromList [catId c | c <- cats, not (isArchivedCategory c)]
    matchingRules =
      [ r
      | r <- rules
      , not (isArchivedRecurringRule r)
      , Set.member r.categoryId activeCatIds
      , case mode of
          FundFixedOnly -> r.isFixedObligation
          FundAll       -> True
      ]
    requiredByCat = Map.fromListWith (<>) [(r.categoryId, monthlyAccrualForMonth r ym) | r <- matchingRules]
    existingAssigned = Map.fromList [(asgCategory a, asgAmount a) | a <- assigns, asgMonth a == ym]

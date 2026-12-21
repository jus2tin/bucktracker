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
  , unsafeRecurringRuleCtor
  , isArchivedRecurringRule

    -- * Obligation kind (AUDIT-48)
  , ObligationKind (..)
  , obligationKindFromBool
  , obligationKindToBool

    -- * Schedule (AUDIT-29, D-4A)
  , RecurringSchedule (..)
  , mkRecurringSchedule
  , scheduleCadence
  , scheduleAnchorMonth

    -- * Draft input (AUDIT-29, D-4A)
  , RecurringRuleDraft (..)

    -- * Dates, due months & accruals
  , clampDayInMonth
  , cadencePeriodMonths
  , isDueInMonth
  , isPaidInMonth
  , monthlyAccrualForMonth

    -- * Month-independent baselines
  , baselineMonthlyAmount
  , baselineMonthlyAmountWith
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
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime, fromGregorian, gregorianMonthLength)
import Domain.Algebra (splitEvenlyAt)
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget (..))
import Domain.Category (Category, isArchivedCategory)
import Domain.Error (DomainError (..))
import Domain.Transaction (Categorization (Categorized), Transaction, TransactionLine (..))
import Domain.Types
  ( CategoryId
  , Cents
  , DayOfMonth
  , MonthOfYear
  , PositiveCents
  , RecurringCadence (..)
  , RecurringRuleId
  , YearMonth
  , centsValue
  , cents
  , dayOfMonthToInt
  , dayToYearMonth
  , mkMonthOfYear
  , monthOfYearToInt
  , positiveCentsToCents
  , zeroCents
  )
import Domain.Validation (nonEmptyName)
import GHC.Records (HasField (getField))

-- | A recurring obligation or subscription. @categoryId@ is the
-- natural topical budget category the money is spent on (e.g.
-- Entertainment); @isFixedObligation@ is a completely orthogonal axis
-- — a non-negotiable baseline bill vs. a cancellable subscription
-- (Track E §1). The data constructor and its @_rr*@ fields are
-- deliberately unexported (under @NoFieldSelectors@, no top-level
-- selector function exists for them anyway): the only public, *read-only*
-- access is via the @HasField@ instances below, reached through
-- @OverloadedRecordDot@ (@rule.amount@); the only ways to *build* one
-- are 'mkRecurringRule' and 'Domain.Internal.Reconstruct.unsafeReconstructRecurringRule'.
data RecurringRule = RecurringRule
  { _rrId              :: RecurringRuleId
  , _rrName            :: Text
  , _rrPayeeMatch      :: Text
  , _rrCategoryId      :: CategoryId
  , _rrAmount          :: PositiveCents
  , _rrSchedule        :: RecurringSchedule
  , _rrExpectedDay     :: DayOfMonth -- ^ Clamped per month by 'clampDayInMonth'.
  , _rrObligationKind  :: ObligationKind
  , _rrArchivedAt      :: Maybe UTCTime
  } deriving stock (Eq, Show)

-- | A non-negotiable baseline bill vs. a cancellable subscription
-- (Track E §1, AUDIT-48) — an explicit sum type in place of the old
-- bare @_rrIsFixedObligation :: Bool@ field, so the two states are
-- named rather than left to a boolean's own meaning at every call
-- site. 'RecurringRuleDraft'\/'Domain.Internal.Reconstruct.RecurringRuleFields' (and every existing
-- caller) still speak the plain 'Bool' this always meant — see
-- 'obligationKindFromBool'\/'obligationKindToBool' — so this is purely
-- an internal-representation change, not a ripple into "Api.Recurring"\/
-- "Db.Recurring"\/"Domain.Archive.Codec".
data ObligationKind = FixedObligation | DiscretionarySubscription
  deriving stock (Eq, Show)

obligationKindFromBool :: Bool -> ObligationKind
obligationKindFromBool True  = FixedObligation
obligationKindFromBool False = DiscretionarySubscription

obligationKindToBool :: ObligationKind -> Bool
obligationKindToBool FixedObligation          = True
obligationKindToBool DiscretionarySubscription = False

instance HasField "id" RecurringRule RecurringRuleId where
  {-# INLINE getField #-}
  getField RecurringRule {_rrId = x} = x

instance HasField "name" RecurringRule Text where
  {-# INLINE getField #-}
  getField RecurringRule {_rrName = x} = x

instance HasField "payeeMatch" RecurringRule Text where
  {-# INLINE getField #-}
  getField RecurringRule {_rrPayeeMatch = x} = x

instance HasField "categoryId" RecurringRule CategoryId where
  {-# INLINE getField #-}
  getField RecurringRule {_rrCategoryId = x} = x

instance HasField "amount" RecurringRule PositiveCents where
  {-# INLINE getField #-}
  getField RecurringRule {_rrAmount = x} = x

instance HasField "schedule" RecurringRule RecurringSchedule where
  {-# INLINE getField #-}
  getField RecurringRule {_rrSchedule = x} = x

instance HasField "expectedDay" RecurringRule DayOfMonth where
  {-# INLINE getField #-}
  getField RecurringRule {_rrExpectedDay = x} = x

instance HasField "obligationKind" RecurringRule ObligationKind where
  {-# INLINE getField #-}
  getField RecurringRule {_rrObligationKind = x} = x

-- | Derived from @obligationKind@ (AUDIT-48), not a stored field —
-- every existing reader of @rule.isFixedObligation@ keeps working
-- unchanged.
instance HasField "isFixedObligation" RecurringRule Bool where
  {-# INLINE getField #-}
  getField RecurringRule {_rrObligationKind = x} = obligationKindToBool x

instance HasField "archivedAt" RecurringRule (Maybe UTCTime) where
  {-# INLINE getField #-}
  getField RecurringRule {_rrArchivedAt = x} = x

-- | How often a rule bills, sealed so the anchor month it needs
-- (quarterly\/annual) or doesn't (monthly) is carried in the type
-- itself (AUDIT-29, D-4A) — replacing the old
-- 'Domain.Types.RecurringCadence' + @Maybe Int@ anchor-month pair,
-- which could represent illegal combinations (a monthly rule with a
-- spurious anchor, or a quarterly\/annual one missing it) that then
-- had to be rejected by hand at every call site
-- ('Domain/Recurring.hs:199-200'\/\ 'Api/Recurring.hs:482', pre-AUDIT-29).
-- 'Domain.Types.RecurringCadence' itself still exists, purely as the
-- @Db.Field@\/HTML-form text-edge representation — see 'scheduleCadence'.
data RecurringSchedule
  = ScheduleMonthly
  | ScheduleQuarterly MonthOfYear
  | ScheduleAnnual MonthOfYear
  deriving stock (Eq, Show)

-- | The one place a stored\/submitted @(cadence, anchor_month)@ pair
-- becomes a sealed 'RecurringSchedule' — rejects exactly the
-- combinations 'Domain.Error.InvalidAnchorMonth' always meant to
-- reject (a monthly rule with a non-null anchor, or a quarterly\/annual
-- one with a null or out-of-range one), now impossible to construct
-- any other way.
mkRecurringSchedule :: RecurringCadence -> Maybe Int -> Either DomainError RecurringSchedule
mkRecurringSchedule cadence mAnchor = case (cadence, mAnchor) of
  (CadenceMonthly, Nothing) -> Right ScheduleMonthly
  (CadenceQuarterly, Just m) | m >= 1 && m <= 12 -> either (const onInvalid) (Right . ScheduleQuarterly) (mkMonthOfYear m)
  (CadenceAnnual, Just m) | m >= 1 && m <= 12 -> either (const onInvalid) (Right . ScheduleAnnual) (mkMonthOfYear m)
  _ -> onInvalid
  where
    onInvalid = Left (InvalidAnchorMonth mAnchor)

-- | The inverse of 'mkRecurringSchedule'’s cadence half — the
-- @Db.Field@\/HTML-form text-edge representation ('Domain.Types.cadenceToText')
-- a 'RecurringSchedule' round-trips through at storage\/the @\<select\>@
-- edge.
scheduleCadence :: RecurringSchedule -> RecurringCadence
scheduleCadence ScheduleMonthly       = CadenceMonthly
scheduleCadence (ScheduleQuarterly _) = CadenceQuarterly
scheduleCadence (ScheduleAnnual _)    = CadenceAnnual

-- | The inverse of 'mkRecurringSchedule'’s anchor-month half.
scheduleAnchorMonth :: RecurringSchedule -> Maybe MonthOfYear
scheduleAnchorMonth ScheduleMonthly       = Nothing
scheduleAnchorMonth (ScheduleQuarterly m) = Just m
scheduleAnchorMonth (ScheduleAnnual m)    = Just m

-- | A new-or-updated rule's input data, pre-'nonEmptyName' validation
-- on @name@\/@payeeMatch@ (AUDIT-29, D-4A) — replaces the 8-tuple
-- 'Api.Recurring.parseRecurringForm' used to return, and the 9-10
-- positional parameters 'Db.Recurring.insertRecurringRule'\/
-- 'Db.Recurring.updateRecurringRule' used to take. @amount@\/@schedule@\/@expectedDay@
-- are already sealed by the time a 'RecurringRuleDraft' exists (their
-- own smart constructors are the only way to produce one at all); only
-- @name@\/@payeeMatch@ still need 'validateRecurringInputs' downstream,
-- the same as 'Domain.Account.mkAccount' takes a raw name.
data RecurringRuleDraft = RecurringRuleDraft
  { name              :: Text
  , payeeMatch        :: Text
  , categoryId        :: CategoryId
  , amount            :: PositiveCents
  , schedule          :: RecurringSchedule
  , expectedDay       :: DayOfMonth
  , isFixedObligation :: Bool
  } deriving stock (Eq, Show)

-- | Validates raw name\/payee-match inputs before creating or updating
-- a rule: trims both via 'nonEmptyName' — the one place either is
-- actually checked, whether a 'RecurringRuleDraft' is about to be
-- freshly inserted or have its fields replaced in place (DECISIONS.md
-- §8, M-10). The amount\/schedule\/day checks that used to live here
-- moved to their own smart constructors ('Domain.Types.mkPositiveCents'\/
-- 'mkRecurringSchedule'\/'Domain.Types.mkDayOfMonth', AUDIT-29): a
-- 'RecurringRuleDraft' can't hold an invalid one in the first place.
validateRecurringInputs
  :: Text -- ^ name
  -> Text -- ^ payee_match
  -> Either DomainError (Text, Text)
validateRecurringInputs rawName rawPayee = do
  validName <- nonEmptyName "recurring rule" rawName
  validPayee <- nonEmptyName "payee match" rawPayee
  Right (validName, validPayee)

-- | A newly created rule is, by definition, not archived yet. The
-- ordinary data constructor is deliberately not exported (DECISIONS.md
-- §8, M-10), so this is the one sanctioned way to build a genuinely new
-- 'RecurringRule' from a 'RecurringRuleDraft'.
mkRecurringRule :: RecurringRuleId -> RecurringRuleDraft -> Either DomainError RecurringRule
mkRecurringRule rid draft =
  (\(n, p) -> RecurringRule rid n p draft.categoryId draft.amount draft.schedule draft.expectedDay (obligationKindFromBool draft.isFixedObligation) Nothing)
    <$> validateRecurringInputs draft.name draft.payeeMatch

-- | The real 'RecurringRule' constructor, exported only so
-- "Domain.Internal.Reconstruct" can rebuild one from data that's
-- already valid — a row read back from storage (AUDIT-48, replacing
-- the old @RecurringRuleFields@\/@unsafeReconstructRecurringRule@ pair
-- that used to live in this module). Still takes a plain 'Bool' for
-- its obligation kind, converted via 'obligationKindFromBool', so
-- "Domain.Internal.Reconstruct"'s own @RecurringRuleFields@ stays
-- byte-identical to the one every existing caller already builds.
unsafeRecurringRuleCtor
  :: RecurringRuleId -> Text -> Text -> CategoryId -> PositiveCents -> RecurringSchedule -> DayOfMonth -> Bool -> Maybe UTCTime -> RecurringRule
unsafeRecurringRuleCtor rid name payeeMatch cid amt sched day isFixed =
  RecurringRule rid name payeeMatch cid amt sched day (obligationKindFromBool isFixed)

isArchivedRecurringRule :: RecurringRule -> Bool
isArchivedRecurringRule r = isJust r.archivedAt

-- | Clamps an expected day (1..31) to the target calendar month's
-- actual length (e.g. day 31 -> Jan 31, Feb 28\/29, Mar 31) — so a rule
-- set up for "the 31st" degrades to the real last day in a shorter
-- month instead of being an invalid 'Day'. Reused by Track F.
clampDayInMonth :: YearMonth -> DayOfMonth -> Day
clampDayInMonth ym expectedDay =
  let y = fromIntegral ym.year
      m = ym.month
      clamped = min (max 1 (dayOfMonthToInt expectedDay)) (gregorianMonthLength y m)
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
-- charge. Every 'RecurringSchedule' constructor is matched explicitly
-- (AUDIT-29): unlike the old @(cadence, anchorMonth)@ pair, there is no
-- longer a reachable-but-impossible combination to fall through to a
-- wildcard @False@.
isDueInMonth :: RecurringRule -> YearMonth -> Bool
isDueInMonth r ym = case r.schedule of
  ScheduleMonthly -> True
  ScheduleQuarterly a -> (ym.month - monthOfYearToInt a) `mod` 3 == 0
  ScheduleAnnual a -> ym.month == monthOfYearToInt a

-- | The exact, remainder-safe sinking-fund accrual for @ym@: an
-- archived rule accrues nothing; a monthly rule accrues its whole
-- amount every month; a quarterly\/annual rule accrues one
-- 'splitEvenlyAt' slice of its cycle, indexed by how far @ym@ sits past
-- the anchor month, computed in closed form (MOD-1) instead of
-- materializing every slice via 'Domain.Algebra.splitEvenly' just to
-- drop down to the one this call wants. Because 'splitEvenlyAt' puts
-- any remainder cents on the *earliest* slices, every run of
-- 'cadencePeriodMonths' consecutive months — whichever one happens to
-- be due — sums to exactly the rule's amount (invariant E-1), never 1-2
-- cents short at the due month.
monthlyAccrualForMonth :: RecurringRule -> YearMonth -> Cents
monthlyAccrualForMonth r ym
  | isArchivedRecurringRule r = zeroCents
  | otherwise = case r.schedule of
      ScheduleMonthly -> positiveCentsToCents r.amount
      ScheduleQuarterly a -> cycleSlice 3 (monthOfYearToInt a)
      ScheduleAnnual a -> cycleSlice 12 (monthOfYearToInt a)
  where
    cycleSlice n anchor =
      let idx = (ym.month - anchor - 1) `mod` n
      in splitEvenlyAt (positiveCentsToCents r.amount) n idx

-- | Sum of normalized monthly rates across every active rule matching
-- @predFn@: exact ceiling integer division of
-- @12 * sumMonthly + 4 * sumQuarterly + sumAnnual@ by @12@. Ceiling (not
-- truncation) avoids ever rounding a real obligation downward — Track
-- F's emergency-runway denominator depends on that — and dividing once
-- across the pooled integer total avoids N-rule per-item rounding
-- drift.
baselineMonthlyAmount :: (RecurringRule -> Bool) -> [RecurringRule] -> Cents
baselineMonthlyAmount = baselineMonthlyAmountWith (positiveCentsToCents . (.amount))

-- | Generalizes 'baselineMonthlyAmount' with an explicit effective-amount
-- function instead of always pricing a rule at its own @r.amount@ —
-- Track F's per-scenario 'Domain.Projection.ForecastRuleOverride' needs a
-- rule's *overridden* amount here (when one is set for that scenario),
-- without 'RecurringRule' itself ever exposing a way to rebuild one with
-- a different amount (CLAUDE.md "Invariant Encapsulation"). The formula
-- itself — exact ceiling integer division of @12 * sumMonthly + 4 *
-- sumQuarterly + sumAnnual@ by @12@ — is unchanged from
-- 'baselineMonthlyAmount', which is now just this applied to @r.amount@
-- verbatim.
baselineMonthlyAmountWith :: (RecurringRule -> Cents) -> (RecurringRule -> Bool) -> [RecurringRule] -> Cents
baselineMonthlyAmountWith amountFn predFn rules =
  let activeMatching = [r | r <- rules, not (isArchivedRecurringRule r), predFn r]
      weightedSum :: Integer
      weightedSum = sum
        [ toInteger (centsValue (amountFn r)) * weight (scheduleCadence r.schedule)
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
-- unprefixed fields under @NoFieldSelectors@, reached via
-- @OverloadedRecordDot@ (@view.status@) rather than hand-rolled
-- @rrv*@ accessors.
data RecurringRuleView = RecurringRuleView
  { rule           :: RecurringRule
  , monthlyAccrual :: Cents
  , dueDate        :: Maybe Day -- ^ 'Just' ('clampDayInMonth' ym day) iff 'isDueInMonth'.
  , status         :: RecurringStatus
  } deriving stock (Eq, Show)

-- | A pure report record (no cross-field invariant): plain unprefixed
-- fields under @NoFieldSelectors@, reached via @OverloadedRecordDot@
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
-- counts as having paid the bill. The @not (Text.null needle)@ guard
-- (AUDIT-35) is defense-in-depth: 'validateRecurringInputs' already
-- rejects a blank @payeeMatch@ for any rule built the sanctioned way,
-- but 'Domain.Internal.Reconstruct.unsafeReconstructRecurringRule' (storage-row reconstruction, and
-- any test fixture built the same way) bypasses that check, and
-- @Text.isInfixOf "" _ == True@ for *every* string — so a blank needle
-- would otherwise mark every transaction in the month as "paid" instead
-- of none.
isPaidInMonth :: YearMonth -> [Transaction] -> RecurringRule -> Bool
isPaidInMonth ym txs r = any txMatches txs
  where
    needle = Text.toCaseFold r.payeeMatch
    txMatches tx =
      not (Text.null needle)
        && dayToYearMonth tx.date == ym
        && needle `Text.isInfixOf` Text.toCaseFold tx.payee
        && hasMatchingOutflowLine tx
    hasMatchingOutflowLine tx = case tx.categorization of
      Categorized ls -> any lineMatches (toList ls)
      _              -> False
    lineMatches tl = tl.categoryId == r.categoryId && tl.amount < zeroCents

-- | Evaluates every active rule for @ym@: per-category accrual
-- requirements are pooled across *all* active rules sharing a category
-- (multiple subscriptions landing in the same envelope sum together),
-- then compared against that category's actual assigned amount from
-- @mb@. Archived rules never appear in @fixedRules@\/@discretionaryRules@
-- — the Api layer lists those separately, from the raw rule list it
-- already has. Also excludes any rule whose target category is itself
-- archived (AUDIT-34 defense-in-depth), the same exclusion
-- 'computeFundingPlan' already applies — the two should normally never
-- have anything to agree on here at all, since
-- 'Db.Budget.archiveCategoryIfClean' and
-- 'Db.Recurring.unarchiveRecurringRule' both now block that state from
-- arising, but a stale row (e.g. written before AUDIT-34) must never
-- show as 'StatusDue' here while 'computeFundingPlan' silently skips it
-- for "Fund All Recurring".
evaluateRecurringMonth :: YearMonth -> [RecurringRule] -> [Category] -> MonthlyBudget -> [Transaction] -> RecurringMonthSummary
evaluateRecurringMonth ym rules cats mb txs = RecurringMonthSummary
  { month                 = ym
  , fixedBaseline         = fixedObligationMonthlyBaseline activeRules
  , discretionaryBaseline = discretionaryMonthlyBaseline activeRules
  , combinedBaseline      = fixedObligationMonthlyBaseline activeRules <> discretionaryMonthlyBaseline activeRules
  , totalAccrualThisMonth = mconcat [monthlyAccrualForMonth r ym | r <- activeRules]
  , remainingUnfunded     = remainingUnfunded
  , fixedRules            = map toView (filter (.isFixedObligation) activeRules)
  , discretionaryRules    = map toView (filter (not . (.isFixedObligation)) activeRules)
  }
  where
    activeCatIds = Set.fromList [c.id | c <- cats, not (isArchivedCategory c)]
    activeRules =
      [ r
      | r <- rules
      , not (isArchivedRecurringRule r)
      , Set.member r.categoryId activeCatIds
      ]

    categoryRequiredMap :: Map.Map CategoryId Cents
    categoryRequiredMap = Map.fromListWith (<>) [(r.categoryId, monthlyAccrualForMonth r ym) | r <- activeRules]

    assignedMap :: Map.Map CategoryId Cents
    assignedMap = Map.fromList [(cm.categoryId, cm.assigned) | cm <- mb.categoryMonths]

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
    activeCatIds = Set.fromList [c.id | c <- cats, not (isArchivedCategory c)]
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
    existingAssigned = Map.fromList [(a.categoryId, a.amount) | a <- assigns, a.month == ym]

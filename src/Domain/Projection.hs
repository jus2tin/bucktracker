-- | Track F: a pure, in-memory "what if" simulation layered on top of
-- the real ledger (DECISIONS.md §10) — never a ledger write, and never
-- imports "Db.*"\/"Api.*" (CLAUDE.md "Architecture"). Reuses Track E's
-- 'Domain.Recurring.RecurringRule's as the automatic recurring-outflow
-- backbone, augmented by a 'ForecastScenario''s own 'ForecastEvent's,
-- 'ForecastRuleOverride's and 'AccountGrowthRate's.
--
-- Design note on recurring-rule cash attribution: a
-- 'Domain.Recurring.RecurringRule' carries a target category but no
-- account (envelope budgeting in this app is account-agnostic — see
-- "Domain.Budget", where @onBudgetBalanceTotal@ is a single pooled sum,
-- never broken out per account). A rule's due amount therefore only
-- ever affects 'pm.budget' (the projected envelope view, via a
-- synthetic 'Domain.Transaction.Categorized' line folded through the
-- same 'Domain.Budget.rolloverMonthsWith' the real ledger uses) and the
-- emergency-runway baseline — never 'pm.accountBalances'\/'pm.netWorth'
-- directly, which only ever move because of an explicit
-- 'ForecastEvent' (which does carry an 'Domain.Id.AccountId') or
-- 'AccountGrowthRate' compounding. This keeps 'pm.netWorth' exactly
-- equal to @mconcat (Map.elems pm.accountBalances)@ by construction,
-- regardless of how many recurring rules or events a scenario carries
-- (invariant F-1).
module Domain.Projection
  ( -- * Horizon
    ForecastHorizon (..)
  , horizonMonths

    -- * Scenario inputs
  , ForecastCadence (..)
  , forecastCadenceToText
  , forecastCadenceFromText
  , ForecastAction (..)
  , ForecastEvent
  , ForecastEventDraft (..)
  , mkForecastEvent
  , ForecastEventFields (..)
  , unsafeReconstructForecastEvent
  , ForecastRuleOverride (..)
  , AccountGrowthRate
  , mkAccountGrowthRate
  , unsafeReconstructAccountGrowthRate
  , ForecastScenario (..)

    -- * Projection output
  , ProjectedMonth (..)
  , ProjectedWorld (..)
  , ScenarioDiff (..)

    -- * Pure math
  , applyMonthlyGrowth
  , emergencyRunwayTenths
  , projectScenario
  , compareScenarios
  ) where

import Data.Group ((~~))
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Data.Traversable (mapAccumL)
import Domain.Account (Account, isArchived, isOnBudget, sameBudgetStatus)
import Domain.Budget (Assignment, CategoryMonth (..), MonthlyBudget (..), available, budgetFor, monthsThrough, rolloverMonthsWith)
import Domain.Category (Category)
import Domain.Codec (TextEnum (..), textEnumFromText)
import Domain.Error (DomainError (..))
import Domain.Id (AccountId, CategoryId, ForecastEventId, RecurringRuleId, ScenarioId)
import Domain.Percentage (BasisPoints, basisPointsValue, zeroBp)
import Domain.Recurring (RecurringRule, baselineMonthlyAmountWith, clampDayInMonth, isArchivedRecurringRule, isDueInMonth, isPaidInMonth)
import Domain.Settings (CategoryRolloverPolicy)
import Domain.Transaction (Transaction, TransactionLine (..), mkInflowTransaction, mkSpendingTransaction)
import Domain.Types
  ( Cents
  , DayOfMonth
  , PositiveCents
  , TransactionId (..)
  , TransactionStatus (Uncleared)
  , YearMonth
  , cents
  , centsValue
  , dayOfMonthToInt
  , dayToYearMonth
  , mkPositiveCents
  , negateCents
  , nextYearMonth
  , positiveCentsToCents
  , zeroCents
  )
import Domain.Validation (NonEmptyName, mkNonEmptyName)
import GHC.Records (HasField (getField))

-- * Horizon

-- | Which of Track F's two complementary questions @\/forecast@ is
-- answering (§2): a near-term, month-by-month cash-flow runway, or a
-- multi-year net-worth trajectory. Total over every possible 'Int':
-- 'horizonMonths' clamps both constructors into their documented range
-- instead of ever projecting zero or a runaway number of months.
data ForecastHorizon
  = MonthlyRunway Int
  | MultiYearNetWorth Int
  deriving stock (Eq, Show)

horizonMonths :: ForecastHorizon -> Int
horizonMonths (MonthlyRunway m)     = max 1 (min 24 m)
horizonMonths (MultiYearNetWorth y) = max 1 (min 20 y) * 12

-- * Scenario inputs

data ForecastCadence
  = ForecastOnce
  | ForecastMonthly
  | ForecastQuarterly
  | ForecastAnnual
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The @Db.Field@\/HTML-form text-edge representation, mirroring
-- 'Domain.Types.cadenceToText' — the single source of truth for both
-- the SQLite TEXT column and the @\<select\>@ form value.
forecastCadenceToText :: ForecastCadence -> Text
forecastCadenceToText ForecastOnce      = "once"
forecastCadenceToText ForecastMonthly   = "monthly"
forecastCadenceToText ForecastQuarterly = "quarterly"
forecastCadenceToText ForecastAnnual    = "annual"

forecastCadenceFromText :: Text -> Maybe ForecastCadence
forecastCadenceFromText = textEnumFromText

instance TextEnum ForecastCadence where
  textEnumToText = forecastCadenceToText

-- | Where a 'ForecastEvent''s amount goes.
data ForecastAction
  = PlannedInflow
  | PlannedExpense CategoryId      -- ^ Requires an OnBudget target account.
  | PlannedTransfer AccountId      -- ^ Counterpart account; requires matching budget status & /= accountId.
  deriving stock (Eq, Show)

-- | A single planned future cash event inside one 'ForecastScenario'.
-- The data constructor and its @_*@ fields are deliberately unexported
-- (under 'NoFieldSelectors', no top-level selector function exists for
-- them anyway): the only public, read-only access is via the 'HasField'
-- instances below, reached through 'OverloadedRecordDot' (@ev.amount@);
-- the only ways to *build* one are 'mkForecastEvent' and
-- 'unsafeReconstructForecastEvent' (CLAUDE.md "Invariant Encapsulation").
data ForecastEvent = ForecastEvent
  { _id          :: ForecastEventId
  , _scenarioId  :: ScenarioId
  , _name        :: NonEmptyName
  , _accountId   :: AccountId
  , _action      :: ForecastAction
  , _amount      :: PositiveCents
  , _cadence     :: ForecastCadence
  , _startDate   :: Day
  , _endDate     :: Maybe Day -- ^ Inclusive upper bound (>= _startDate when present; ignored for ForecastOnce).
  , _expectedDay :: DayOfMonth
  } deriving stock (Eq, Show)

instance HasField "id" ForecastEvent ForecastEventId where
  {-# INLINE getField #-}
  getField ForecastEvent {_id = x} = x

instance HasField "scenarioId" ForecastEvent ScenarioId where
  {-# INLINE getField #-}
  getField ForecastEvent {_scenarioId = x} = x

instance HasField "name" ForecastEvent NonEmptyName where
  {-# INLINE getField #-}
  getField ForecastEvent {_name = x} = x

instance HasField "accountId" ForecastEvent AccountId where
  {-# INLINE getField #-}
  getField ForecastEvent {_accountId = x} = x

instance HasField "action" ForecastEvent ForecastAction where
  {-# INLINE getField #-}
  getField ForecastEvent {_action = x} = x

instance HasField "amount" ForecastEvent PositiveCents where
  {-# INLINE getField #-}
  getField ForecastEvent {_amount = x} = x

instance HasField "cadence" ForecastEvent ForecastCadence where
  {-# INLINE getField #-}
  getField ForecastEvent {_cadence = x} = x

instance HasField "startDate" ForecastEvent Day where
  {-# INLINE getField #-}
  getField ForecastEvent {_startDate = x} = x

instance HasField "endDate" ForecastEvent (Maybe Day) where
  {-# INLINE getField #-}
  getField ForecastEvent {_endDate = x} = x

instance HasField "expectedDay" ForecastEvent DayOfMonth where
  {-# INLINE getField #-}
  getField ForecastEvent {_expectedDay = x} = x

-- | A new-or-updated event's raw input (pre-'mkNonEmptyName'\/
-- 'mkPositiveCents' validation on @name@\/@amount@) — mirrors
-- 'Domain.Recurring.RecurringRuleDraft'.
data ForecastEventDraft = ForecastEventDraft
  { name        :: Text
  , action      :: ForecastAction
  , amount      :: Cents
  , cadence     :: ForecastCadence
  , startDate   :: Day
  , endDate     :: Maybe Day
  , expectedDay :: DayOfMonth
  } deriving stock (Eq, Show)

-- | Validates a draft into a real 'ForecastEvent': a blank\/control-char
-- name ('Domain.Validation.mkNonEmptyName'), a zero\/negative amount
-- ('Domain.Types.mkPositiveCents'), an @endDate@ before @startDate@, a
-- 'PlannedExpense' whose own account (@acc@) isn't on-budget, and a
-- 'PlannedTransfer' onto itself or a counterpart of the opposite budget
-- status (both via @mCounterpart@, the resolved counterpart 'Account' —
-- 'Nothing' there for a 'PlannedTransfer' is treated as "that account
-- doesn't exist"). Whether @acc@\/@mCounterpart@ are themselves archived
-- is a storage-layer concern ('Db.Forecast'), not checked here (mirrors
-- 'Domain.Recurring.mkRecurringRule', whose category-archived check also
-- lives in 'Db.Recurring' instead).
mkForecastEvent
  :: ForecastEventId
  -> ScenarioId
  -> Account        -- ^ the account this event posts to
  -> Maybe Account  -- ^ counterpart account, resolved iff the action is 'PlannedTransfer'
  -> ForecastEventDraft
  -> Either DomainError ForecastEvent
mkForecastEvent eid sid acc mCounterpart draft = do
  validName <- mkNonEmptyName "forecast event" draft.name
  amt <- maybe (Left AmountMustBePositive) Right (mkPositiveCents draft.amount)
  validateDateRange draft.startDate draft.endDate
  validateAction acc mCounterpart draft.action
  Right ForecastEvent
    { _id = eid
    , _scenarioId = sid
    , _name = validName
    , _accountId = acc.id
    , _action = draft.action
    , _amount = amt
    , _cadence = draft.cadence
    , _startDate = draft.startDate
    , _endDate = draft.endDate
    , _expectedDay = draft.expectedDay
    }

validateDateRange :: Day -> Maybe Day -> Either DomainError ()
validateDateRange _ Nothing = Right ()
validateDateRange start (Just end)
  | end < start = Left ForecastEventEndBeforeStart
  | otherwise = Right ()

validateAction :: Account -> Maybe Account -> ForecastAction -> Either DomainError ()
validateAction acc mCounterpart action = case action of
  PlannedInflow -> Right ()
  PlannedExpense _
    | not (isOnBudget acc) -> Left CategorizedTransactionRequiresOnBudgetAccount
    | otherwise -> Right ()
  PlannedTransfer counterpartyId -> case mCounterpart of
    Nothing -> Left (UnknownAccountId counterpartyId)
    Just cp
      | cp.id == acc.id -> Left TransferRequiresDistinctAccounts
      | not (sameBudgetStatus acc cp) -> Left TransferRequiresMatchingBudgetStatus
      | otherwise -> Right ()

-- | Rebuilds a 'ForecastEvent' from data that's already valid — a row
-- read back from storage. See 'Domain.Account.unsafeReconstructAccount'
-- for why this exists instead of exporting the raw constructor. Named
-- (AUDIT-40), not positional: with 10 fields, a positional call is
-- especially easy to transpose (e.g. 'startDate'\/'endDate', both 'Day').
data ForecastEventFields = ForecastEventFields
  { id          :: ForecastEventId
  , scenarioId  :: ScenarioId
  , name        :: NonEmptyName
  , accountId   :: AccountId
  , action      :: ForecastAction
  , amount      :: PositiveCents
  , cadence     :: ForecastCadence
  , startDate   :: Day
  , endDate     :: Maybe Day
  , expectedDay :: DayOfMonth
  } deriving stock (Eq, Show)

unsafeReconstructForecastEvent :: ForecastEventFields -> ForecastEvent
unsafeReconstructForecastEvent f =
  ForecastEvent f.id f.scenarioId f.name f.accountId f.action f.amount f.cadence f.startDate f.endDate f.expectedDay

-- | A scenario-local tweak to one Track E 'RecurringRule', without ever
-- touching the real rule row itself.
data ForecastRuleOverride
  = PauseRule
  | OverrideAmount PositiveCents
  deriving stock (Eq, Show)

-- | A per-account expected annual growth\/interest rate (Savings,
-- Investment\/Tracking assets, or Debt\/Loan interest). The data
-- constructor and its @_agr*@ fields are deliberately unexported — the
-- only ways to build one are 'mkAccountGrowthRate' and
-- 'unsafeReconstructAccountGrowthRate'.
data AccountGrowthRate = AccountGrowthRate
  { _agrAccountId    :: AccountId
  , _agrAnnualRateBp :: BasisPoints
  } deriving stock (Eq, Show)

instance HasField "accountId" AccountGrowthRate AccountId where
  {-# INLINE getField #-}
  getField AccountGrowthRate {_agrAccountId = x} = x

instance HasField "annualRateBp" AccountGrowthRate BasisPoints where
  {-# INLINE getField #-}
  getField AccountGrowthRate {_agrAnnualRateBp = x} = x

-- | Rejects a rate outside @[-5000, 5000]@ basis points (@+/-50.00%@) —
-- a wider annual rate than that is never a realistic savings\/investment
-- yield or loan interest rate, and keeps 'applyMonthlyGrowth''s monthly
-- delta comfortably bounded over a 20-year, 240-month horizon.
mkAccountGrowthRate :: AccountId -> BasisPoints -> Either DomainError AccountGrowthRate
mkAccountGrowthRate aid bp
  | basisPointsValue bp < -5000 || basisPointsValue bp > 5000 = Left (InvalidGrowthRateBp (basisPointsValue bp))
  | otherwise = Right (AccountGrowthRate aid bp)

unsafeReconstructAccountGrowthRate :: AccountId -> BasisPoints -> AccountGrowthRate
unsafeReconstructAccountGrowthRate = AccountGrowthRate

-- | A named, persisted "what if": every active Track E rule flows in
-- automatically (augmented\/tweaked by @ruleOverrides@\/
-- @excludeDiscretionary@), plus this scenario's own @events@\/
-- @accountRates@. A pure view record (no cross-field invariant of its
-- own — each piece inside it is already individually sealed), so its
-- fields are plain and unprefixed under 'DuplicateRecordFields'\/
-- 'NoFieldSelectors' (@id@ included: there is no ambient top-level
-- @id@ function for it to collide with).
data ForecastScenario = ForecastScenario
  { id                   :: ScenarioId
  , name                 :: Text
  , isBaseline           :: Bool
  , excludeDiscretionary :: Bool
  , events               :: [ForecastEvent]
  , ruleOverrides        :: Map.Map RecurringRuleId ForecastRuleOverride
  , accountRates         :: Map.Map AccountId BasisPoints
  , archivedAt           :: Maybe UTCTime -- ^ a soft-archived scenario (mirrors @forecast_scenarios.archived_at@); never set by any current write path, but must still round-trip losslessly through a portable archive (T71-03).
  } deriving stock (Eq, Show)

-- * Projection output

data ProjectedMonth = ProjectedMonth
  { month             :: YearMonth
  , accountBalances   :: Map.Map AccountId Cents
  , onBudgetCash      :: Cents
  , trackingAssets    :: Cents
  , trackingDebts     :: Cents
  , netWorth          :: Cents
  , interestEarned    :: Cents
  , budget            :: MonthlyBudget
  , overdraftAccounts :: [AccountId]
  , shortfallCats     :: [CategoryId]
  } deriving stock (Eq, Show)

data ProjectedWorld = ProjectedWorld
  { startMonth            :: YearMonth
  , months                :: [ProjectedMonth]
  , lowestAccountBalance  :: Maybe (AccountId, YearMonth, Cents)
  , emergencyRunwayTenths :: Maybe Int
  , endNetWorth           :: Cents
  , overdraftMonths       :: Int
  , categoryShortfalls    :: Int
  } deriving stock (Eq, Show)

data ScenarioDiff = ScenarioDiff
  { endNetWorthDelta      :: Cents
  , lowestBalanceDelta     :: Maybe Cents
  , runwayTenthsDelta      :: Maybe Int
  , monthlyNetWorthDeltas  :: [(YearMonth, Cents)]
  } deriving stock (Eq, Show)

-- * Pure math

-- | Exact integer monthly compounding (§3.3.1): for an ending
-- pre-interest balance @bal@ and an annual rate @rate@ in basis points,
-- @monthlyDelta = roundHalfAwayFromZero(bal * rate / 120000)@, computed
-- entirely in unbounded 'Integer' (so a 240-month projection can never
-- overflow 'Data.Int.Int64' along the way) before the final result
-- narrows back down to 'Cents'. Applies identically to a negative
-- balance (loan interest growing the debt's magnitude when @rate > 0@)
-- as to a positive one (savings\/investment yield): the sign of the
-- result is always @signum bal * signum rate@, with the rounding done
-- on the absolute value first. @rate == zeroBp@ always yields
-- 'zeroCents' exactly (invariant F-1).
applyMonthlyGrowth :: Cents -> BasisPoints -> Cents
applyMonthlyGrowth bal rate = cents (fromInteger (signVal * roundedAbs))
  where
    b = toInteger (centsValue bal)
    r = toInteger (basisPointsValue rate)
    absProd = abs (b * r)
    roundedAbs = (absProd + 60000) `quot` 120000
    signVal = signum b * signum r

-- | Months of runway liquid on-budget cash provides against the
-- scenario's fixed-obligation baseline (§3.3.2), in tenths of a month
-- (e.g. @Just 43@ == "4.3 months") — 'Nothing' whenever @fixedBaseline
-- <= zeroCents@, so this never divides by zero (invariant F-6). Both
-- arguments are expected already non-negative\/normalized by the
-- caller ('projectScenario'); @liquidOnBudgetCash@ is additionally
-- floored at 'zeroCents' here as defense in depth.
emergencyRunwayTenths :: Cents -> Cents -> Maybe Int
emergencyRunwayTenths liquidOnBudgetCash fixedBaseline
  | fixedBaseline <= zeroCents = Nothing
  | otherwise =
      Just
        ( fromIntegral
            ( (toInteger (centsValue (max zeroCents liquidOnBudgetCash)) * 10)
                `quot` toInteger (centsValue fixedBaseline)
            )
        )

-- | Whether a 'ForecastScenario''s own tweak pauses @r@ for this
-- scenario — either explicitly ('PauseRule'), or implicitly via
-- @excludeDiscretionary@ on a rule that isn't a fixed obligation.
isRulePausedInScenario :: ForecastScenario -> RecurringRule -> Bool
isRulePausedInScenario scenario r =
  Map.lookup r.id scenario.ruleOverrides == Just PauseRule
    || (scenario.excludeDiscretionary && not r.isFixedObligation)

-- | @r@'s amount as this scenario sees it: the scenario's own
-- 'OverrideAmount' when one is set, otherwise the rule's real amount.
effectiveRuleAmount :: ForecastScenario -> RecurringRule -> Cents
effectiveRuleAmount scenario r = case Map.lookup r.id scenario.ruleOverrides of
  Just (OverrideAmount amt) -> positiveCentsToCents amt
  _ -> positiveCentsToCents r.amount

-- | Every active rule this scenario still applies, paired with its
-- effective (possibly overridden) amount.
scenarioActiveRules :: ForecastScenario -> [RecurringRule] -> [(RecurringRule, Cents)]
scenarioActiveRules scenario rules =
  [ (r, effectiveRuleAmount scenario r)
  | r <- rules
  , not (isArchivedRecurringRule r)
  , not (isRulePausedInScenario scenario r)
  ]

-- | The runway's own fixed-obligation baseline (independent of
-- @excludeDiscretionary@, which only ever pauses discretionary rules —
-- never part of the fixed baseline to begin with), but still honoring
-- an explicit 'PauseRule'\/'OverrideAmount' on a fixed rule (e.g.
-- "what if I paid off this loan").
scenarioFixedBaseline :: ForecastScenario -> [RecurringRule] -> Cents
scenarioFixedBaseline scenario =
  baselineMonthlyAmountWith
    (effectiveRuleAmount scenario)
    (\r -> r.isFixedObligation && Map.lookup r.id scenario.ruleOverrides /= Just PauseRule)

-- | The in-flight month cut-off (§3.3.4): for the current calendar
-- month, only an occurrence whose clamped\/fire date is strictly *after*
-- today is synthesized; every other projected month fires every active
-- occurrence unconditionally.
cutoffOk :: Day -> YearMonth -> Day -> Bool
cutoffOk today m fireDate = m /= dayToYearMonth today || fireDate > today

-- | Whether @ev@ fires at all in month @m@, and (if so) on which day —
-- 'ForecastOnce' fires exactly once, on its own 'startDate'; the other
-- cadences reuse 'Domain.Recurring.clampDayInMonth' against
-- @ev.expectedDay@ (never re-implemented), due every month, every third
-- month (quarterly, phased off @startDate@'s own month), or the same
-- calendar month every year (annual) — always within
-- @[startDate, endDate]@, checked at *both* month and day granularity
-- (TF1-04: the boundary month's own clamped 'fireDate' can fall before
-- @startDate@ or after @endDate@ even though the month itself is in
-- range, e.g. @startDate = 2026-01-20, expectedDay = 5@ would otherwise
-- fire on 2026-01-05, five days before the event even starts).
eventOccursInMonth :: ForecastEvent -> YearMonth -> Maybe Day
eventOccursInMonth ev m
  | not inRange = Nothing
  | otherwise = case ev.cadence of
      ForecastOnce      -> if m == startMonth then Just ev.startDate else Nothing
      ForecastMonthly    -> fireIfInDayRange
      ForecastQuarterly -> if (m.month - anchorMonth) `mod` 3 == 0 then fireIfInDayRange else Nothing
      ForecastAnnual    -> if m.month == anchorMonth then fireIfInDayRange else Nothing
  where
    startMonth = dayToYearMonth ev.startDate
    anchorMonth = startMonth.month
    fireDate = clampDayInMonth m (dayOfMonthToInt ev.expectedDay)
    inRange = startMonth <= m && maybe True (\e -> m <= dayToYearMonth e) ev.endDate
    fireIfInDayRange
      | fireDate >= ev.startDate && maybe True (fireDate <=) ev.endDate = Just fireDate
      | otherwise = Nothing

-- | A flat, deterministic list of synthetic 'Transaction's standing in
-- for every recurring-rule due charge and category-affecting
-- 'ForecastEvent' occurrence across @months@ — fed into
-- 'Domain.Budget.rolloverMonthsWith' alongside the real ledger so the
-- projected 'MonthlyBudget' carries forward exactly the way the real one
-- does (invariant F-2: with none of either, this list is empty, and the
-- projected budget is byte-identical to the un-augmented rollover).
-- 'PlannedTransfer' events are deliberately excluded here — transfers
-- never touch a category (invariant F-3), the same way
-- 'Domain.Budget.rolloverMonthsWith' already skips every real
-- 'Domain.Transaction.TransferLeg'. Negative, strictly descending
-- synthetic 'TransactionId's (never persisted — these values exist only
-- for this one in-memory fold) keep every synthetic row distinct from
-- any real one, which only ever has a positive id. @realTxs@ is the
-- real ledger, consulted only for 'Domain.Recurring.isPaidInMonth'
-- (TF1-01): the current calendar month's own cut-off (@> today@) alone
-- isn't enough to rule out a rule whose bill was already paid *early*
-- this month (e.g. rent due the 25th, paid the 8th, @today@ the 10th)
-- — without this, 'projectScenario' would inject a second synthetic
-- expense on top of the real one already posted, double-counting it.
syntheticBudgetTxs
  :: Day
  -> [YearMonth]
  -> Maybe AccountId
  -> [Transaction]
  -> [(RecurringRule, Cents)]
  -> [ForecastEvent]
  -> [Transaction]
syntheticBudgetTxs today months mDummyAcc realTxs effectiveRules events =
  zipWith toTx [1 ..] (concatMap ruleOccurrences months ++ concatMap eventOccurrences months)
  where
    toTx idx (day, Left (aid, amt)) = mkInflowTransaction (TransactionId (negate idx)) aid day "Forecast" Uncleared amt Nothing
    toTx idx (day, Right (aid, cid, amt)) =
      mkSpendingTransaction (TransactionId (negate idx)) aid day "Forecast" Uncleared (TransactionLine cid (negateCents amt) :| []) Nothing

    ruleOccurrences m =
      [ (clampDayInMonth m (dayOfMonthToInt r.expectedDay), Right (dummyAcc, r.categoryId, amt))
      | Just dummyAcc <- [mDummyAcc]
      , (r, amt) <- effectiveRules
      , isDueInMonth r m
      , cutoffOk today m (clampDayInMonth m (dayOfMonthToInt r.expectedDay))
      , not (m == dayToYearMonth today && isPaidInMonth m realTxs r)
      ]

    eventOccurrences m =
      [ (fireDate, flow)
      | ev <- events
      , Just fireDate <- [eventOccursInMonth ev m]
      , cutoffOk today m fireDate
      , Just flow <- [budgetFlowFor ev]
      ]

    budgetFlowFor ev = case ev.action of
      PlannedInflow        -> Just (Left (ev.accountId, positiveCentsToCents ev.amount))
      PlannedExpense cid   -> Just (Right (ev.accountId, cid, positiveCentsToCents ev.amount))
      PlannedTransfer _    -> Nothing

-- | The per-month, per-account cash delta every 'ForecastEvent' firing
-- in @m@ contributes — a 'PlannedTransfer' contributes to *both*
-- accounts, summing to zero between them (invariant F-3); recurring
-- rules deliberately contribute nothing here (module header).
accountFlowsForMonth :: Day -> [ForecastEvent] -> YearMonth -> Map.Map AccountId Cents
accountFlowsForMonth today events m =
  Map.fromListWith (<>) (concatMap flowsFor events)
  where
    flowsFor ev = case eventOccursInMonth ev m of
      Nothing -> []
      Just fireDate
        | not (cutoffOk today m fireDate) -> []
        | otherwise -> case ev.action of
            PlannedInflow -> [(ev.accountId, positiveCentsToCents ev.amount)]
            PlannedExpense _ -> [(ev.accountId, negateCents (positiveCentsToCents ev.amount))]
            PlannedTransfer counterpartyId ->
              let amt = positiveCentsToCents ev.amount
              in [(ev.accountId, negateCents amt), (counterpartyId, amt)]

-- | Folds every account's ending balance forward across @months@: each
-- month adds that month's 'accountFlowsForMonth' delta to the previous
-- ending balance, then applies 'applyMonthlyGrowth' at the scenario's
-- rate for that account (0bp when unset) on top — producing, for every
-- month, the ending balances map and the total interest credited that
-- month across every account.
projectAccountBalances
  :: Day
  -> [YearMonth]
  -> [Account]
  -> [Transaction]
  -> [ForecastEvent]
  -> Map.Map AccountId BasisPoints
  -> [(YearMonth, Map.Map AccountId Cents, Cents)]
projectAccountBalances today months accounts realTxs events rates =
  snd (mapAccumL step initialBalances months)
  where
    initialBalances = Map.fromList [(a.id, accountBalanceOf a.id realTxs) | a <- accounts]

    step prevBalances m = (endingBalances, (m, endingBalances, totalInterest))
      where
        preInterest = Map.unionWith (<>) prevBalances (accountFlowsForMonth today events m)
        growthDeltas = Map.mapWithKey (\aid bal -> applyMonthlyGrowth bal (Map.findWithDefault zeroBp aid rates)) preInterest
        endingBalances = Map.unionWith (<>) preInterest growthDeltas
        totalInterest = mconcat (Map.elems growthDeltas)

-- | Plain sum of a single account's real transaction amounts — the same
-- shape as 'Domain.Budget.accountBalance', spelled out locally so this
-- module doesn't need an extra import just for one straight re-export.
accountBalanceOf :: AccountId -> [Transaction] -> Cents
accountBalanceOf aid txs = mconcat [tx.amount | tx <- txs, tx.accountId == aid]

-- | The whole pure Track F pipeline (§3): projects @scenario@
-- @horizonMonths horizon@ months forward from @today@, against the real
-- ledger (@accounts@\/@categories@\/@assignments@\/@txs@) and Track E's
-- @rules@. @policyFor@ resolves each category's own rollover-policy
-- override (typically @\\cid -> maybe defaultCategoryRolloverPolicy
-- (effectivePolicy settings) (Map.lookup cid categoriesById)@, mirroring
-- 'Domain.Export.buildBudgetCsvRows') — passing
-- @const defaultCategoryRolloverPolicy@ reproduces this function's old,
-- override-blind behavior, but every real caller must resolve it
-- against the category's own override and 'UserSettings' (AUDIT-41:
-- @\/forecast@ and MCP @simulate_forecast@ used to always apply
-- 'Domain.Budget.defaultCategoryRolloverPolicy' regardless of any
-- per-category override, drifting from what @\/budget@ itself shows).
projectScenario
  :: (CategoryId -> CategoryRolloverPolicy)
  -> Day
  -> ForecastHorizon
  -> [Account]
  -> [Category]
  -> [Assignment]
  -> [Transaction]
  -> [RecurringRule]
  -> ForecastScenario
  -> ProjectedWorld
projectScenario policyFor today horizon accounts categories assignments txs rules scenario =
  ProjectedWorld
    { startMonth = startMonth'
    , months = projectedMonths
    , lowestAccountBalance = lowestBalance
    , emergencyRunwayTenths = emergencyRunwayTenths liquidOnBudgetCash fixedBaseline
    , endNetWorth = endNetWorth
    , overdraftMonths = length (filter (not . null . (.overdraftAccounts)) projectedMonths)
    , categoryShortfalls = length (filter (not . null . (.shortfallCats)) projectedMonths)
    }
  where
    startMonth' = dayToYearMonth today
    n = horizonMonths horizon
    projMonths = take n (iterate nextYearMonth startMonth')
    lastProjMonth = fromMaybe startMonth' (listToMaybe (reverse projMonths))

    accountsById = Map.fromList [(a.id, a) | a <- accounts]
    isOnBudgetAcc aid = maybe False isOnBudget (Map.lookup aid accountsById)
    isTrackingAcc aid = maybe False (not . isOnBudget) (Map.lookup aid accountsById)

    dummyAcc = (.id) <$> listToMaybe (sortOn (.id) [a | a <- accounts, isOnBudget a, not (isArchived a)])

    effectiveRules = scenarioActiveRules scenario rules
    fixedBaseline = scenarioFixedBaseline scenario rules
    liquidOnBudgetCash = max zeroCents (mconcat [accountBalanceOf a.id txs | a <- accounts, not (isArchived a), isOnBudget a])

    syntheticTxs = syntheticBudgetTxs today projMonths dummyAcc txs effectiveRules scenario.events
    categoryIds = map (.id) categories
    budgetRange = monthsThrough lastProjMonth assignments (txs ++ syntheticTxs)
    allBudgets = rolloverMonthsWith policyFor accounts categoryIds budgetRange assignments (txs ++ syntheticTxs)

    accountProjRows = projectAccountBalances today projMonths accounts txs scenario.events scenario.accountRates

    projectedMonths = map toProjectedMonth accountProjRows

    toProjectedMonth (m, balances, interest) = ProjectedMonth
      { month = m
      , accountBalances = balances
      , onBudgetCash = mconcat [bal | (aid, bal) <- Map.toList balances, isOnBudgetAcc aid]
      , trackingAssets = mconcat [max zeroCents bal | (aid, bal) <- Map.toList balances, isTrackingAcc aid]
      , trackingDebts = mconcat [min zeroCents bal | (aid, bal) <- Map.toList balances, isTrackingAcc aid]
      , netWorth = mconcat (Map.elems balances)
      , interestEarned = interest
      , budget = mb
      , overdraftAccounts = [aid | (aid, bal) <- Map.toList balances, bal < zeroCents]
      , shortfallCats = [cm.categoryId | cm <- mb.categoryMonths, available cm < zeroCents]
      }
      where
        mb = budgetFor m allBudgets

    flattenedBalances =
      [ (aid, m, bal)
      | (m, balances, _) <- accountProjRows
      , (aid, bal) <- Map.toAscList balances
      ]
    -- Strictly lower only, so a tie keeps the earliest month's balance.
    lowestBalance = foldl' lower Nothing flattenedBalances
    lower Nothing row = Just row
    lower (Just best@(_, _, lowest)) row@(_, _, bal) = Just (if bal < lowest then row else best)

    endNetWorth = maybe zeroCents (.netWorth) (listToMaybe (reverse projectedMonths))

-- | Month-by-month and headline deltas between two already-projected
-- worlds (@compareWorld@ relative to @baseWorld@) — both are expected to
-- share the same @startMonth@\/horizon length; 'monthlyNetWorthDeltas'
-- zips the shorter of the two if they don't, rather than erroring.
compareScenarios :: ProjectedWorld -> ProjectedWorld -> ScenarioDiff
compareScenarios baseWorld compareWorld = ScenarioDiff
  { endNetWorthDelta = compareWorld.endNetWorth ~~ baseWorld.endNetWorth
  , lowestBalanceDelta = case (baseWorld.lowestAccountBalance, compareWorld.lowestAccountBalance) of
      (Just (_, _, c1), Just (_, _, c2)) -> Just (c2 ~~ c1)
      _ -> Nothing
  , runwayTenthsDelta = case (baseWorld.emergencyRunwayTenths, compareWorld.emergencyRunwayTenths) of
      (Just r1, Just r2) -> Just (r2 - r1)
      _ -> Nothing
  , monthlyNetWorthDeltas =
      [ (pmB.month, pmC.netWorth ~~ pmB.netWorth)
      | (pmB, pmC) <- zip baseWorld.months compareWorld.months
      ]
  }

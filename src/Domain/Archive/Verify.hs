-- | Track 7 Step T7-1's portable ledger archive (AUDIT-40, split out of
-- the former ~1050-LOC @Domain.Archive@): the one place a whole
-- archive is checked for internal consistency before "Db.Archive" ever
-- touches a table — pure, zero-'IO' (CLAUDE.md "Architecture"). Every
-- individual entity already validated itself through its own smart
-- constructor by the time 'Domain.Archive.Codec' decoded it; the checks
-- here are only the cross-entity ones no single entity's own smart
-- constructor can see (a dangling foreign key, a transfer missing its
-- other leg, the Track 6 Step SET-4 credit-card conservation law).
module Domain.Archive.Verify
  ( ArchiveError (..)
  , VerifiedArchive
  , verifiedLedger
  , validateAndVerifyArchive
  ) where

import Data.Either (isRight)
import Data.List (sort)
import qualified Data.List.NonEmpty as NE
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Domain.Account (Account, isOnBudget, sameBudgetStatus)
import Domain.Archive.Types (LedgerArchiveV1 (..))
import Domain.Budget
  ( Assignment (..)
  , MonthlyBudget (..)
  , available
  , defaultCategoryRolloverPolicy
  , effectivePolicy
  , monthsThrough
  , onBudgetBalanceTotal
  , rolloverMonthsWithDeltas
  )
import Domain.Calendar (yearMonthToText)
import Domain.Category (Category)
import Domain.Import.Rules (PayeeRuleAction (..))
import Domain.Projection (ForecastAction (..), ForecastEvent, ForecastScenario (..))
import Domain.Settings (UserSettings, defaultUserSettings)
import Domain.Transaction (Categorization (Categorized), pattern TransferLeg, Transaction, TransactionLine (..), transactionAmount)
import Domain.Types
  ( AccountId
  , AccountType (CreditCard, Tracking)
  , CategoryId
  , importHashToText
  , TransactionId
  , TransferId
  , dayToYearMonth
  , ibanToText
  , zeroCents
  )
import Domain.Id (ForecastEventId, IdKey (..), IdSet, fromListIdSet, memberIdSet)
import Domain.Validation (Validation (..), validateDayBounds)

-- | Every way a whole archive can fail 'validateAndVerifyArchive' —
-- always a cross-entity problem (a single bad entity already fails to
-- decode at all, via its own smart constructor, long before this ever
-- runs).
data ArchiveError
  = ArchiveDuplicateId Text Int
  | ArchiveNonPositiveId Text Int
  | ArchiveUnknownReference Text Int
  | ArchiveInvalidTransfer TransferId Text
  | ArchiveCategorizedOnTrackingAccount TransactionId
  | ArchiveMixedBudgetStatusTransfer TransferId
  | ArchiveCreditCardCouplingInvalid AccountId Text
  | ArchiveConservationLawViolated Text
  | ArchiveDuplicateAssignment CategoryId Text
  | ArchiveDuplicateImportHash AccountId Text
  | ArchiveMultipleBaselineScenarios
  | -- | AUDIT-41 (hole 1): a 'Domain.Projection.ForecastEvent' whose
    -- @endDate@ is before its own @startDate@ — the exact check
    -- 'Domain.Projection.mkForecastEvent' enforces, which
    -- "Domain.Archive.Codec"'s @forecastEventFromJSON@ cannot run
    -- itself (it decodes one event at a time, with no ledger context).
    ArchiveForecastEventEndBeforeStart ForecastEventId
  | -- | AUDIT-41 (holes 2\/3): a 'Domain.Projection.PlannedTransfer'
    -- event onto its own account, or onto a counterpart of mismatched
    -- budget status — mirrors 'Domain.Projection.mkForecastEvent''s
    -- own @validateAction@.
    ArchiveForecastEventTransferInvalid ForecastEventId Text
  | -- | AUDIT-41 (hole 4): a 'Domain.Projection.PlannedExpense' event
    -- posted to an account that isn't on-budget.
    ArchiveForecastEventRequiresOnBudgetAccount ForecastEventId
  | -- | AUDIT-41 (hole 5): a 'Domain.Types.TransferId' @<= 0@ on a
    -- transfer leg — 'checkTransfers' itself never looks at the id's
    -- own sign, only at how many legs share it.
    ArchiveNonPositiveTransferId TransferId
  | -- | AUDIT-41 (hole 6): a transaction or forecast event 'Data.Time.Day'
    -- outside @[1900, 2200]@ — the same range 'Domain.Types.mkYearMonth'
    -- already enforces for every *budget* month, but never checked
    -- against a raw stored 'Data.Time.Day' until now.
    ArchiveDateOutOfRange Text Int
  | -- | AUDIT-41 (hole 7a): two accounts sharing the same normalized
    -- IBAN — mirrors @migrations\/0001_initial.sql@'s own
    -- @idx_accounts_iban@ unique index.
    ArchiveDuplicateIban Text
  | -- | AUDIT-41 (hole 7b): two forecast scenarios sharing the same
    -- @name@ — mirrors @forecast_scenarios.name@'s own @UNIQUE@
    -- column constraint.
    ArchiveDuplicateScenarioName Text
  deriving stock (Eq, Show)

-- | An archive that has already passed 'validateAndVerifyArchive' — the
-- constructor is deliberately not exported, so "Db.Archive.restoreLedgerArchive"
-- can only ever receive one that was actually checked.
newtype VerifiedArchive = VerifiedArchive LedgerArchiveV1
  deriving stock (Eq, Show)

verifiedLedger :: VerifiedArchive -> LedgerArchiveV1
verifiedLedger (VerifiedArchive l) = l

-- | Lifts one check's own @[ArchiveError]@ result into 'Validation'
-- (AUDIT-40) — 'Failure' only ever wraps a non-empty list, so the final
-- 'NE.nonEmpty' conversion in 'validateAndVerifyArchive' below can never
-- actually hit its 'Nothing' branch for a genuine 'Failure'.
checkV :: [ArchiveError] -> Validation [ArchiveError] ()
checkV [] = Success ()
checkV es = Failure es

-- | Combines every check via 'Validation'\'s own accumulating
-- 'Applicative' (AUDIT-40) instead of a flat @++@ concatenation —
-- declarative composition that still runs (and reports) every check,
-- not just the first that fails.
combineChecks :: [Validation [ArchiveError] ()] -> Validation [ArchiveError] ()
combineChecks = foldr (*>) (Success ())

-- | The one place a whole 'LedgerArchiveV1' is checked for internal
-- consistency before any database row is ever touched (@docs\/phases\/gdpr-portable-bundle-spec.md@
-- §2): every entity id is positive and unique within its own table,
-- every foreign key resolves inside the archive itself, no
-- 'Domain.Transaction.Categorized' transaction targets a
-- 'Domain.Types.Tracking' account, every transfer has exactly two legs
-- on distinct accounts of matching budget status summing to
-- 'Domain.Types.zeroCents', every credit card's payment-category
-- coupling is well-formed and distinct per card, and the Track 6 Step
-- SET-4 generalized conservation law
-- ('Domain.Budget.rolloverMonthsWith', folded with 'Domain.Budget.effectivePolicy')
-- holds at every historical month.
validateAndVerifyArchive :: LedgerArchiveV1 -> Either (NonEmpty ArchiveError) VerifiedArchive
validateAndVerifyArchive ledger' =
  case combineChecks checks of
    Success () -> Right (VerifiedArchive ledger')
    Failure es -> case NE.nonEmpty es of
      Just ne -> Left ne
      Nothing -> Right (VerifiedArchive ledger')
  where
    checks =
      [ checkV (checkUniquePositive "accounts" (map (.id) ledger'.accounts))
      , checkV (checkUniquePositive "categoryGroups" (map (.id) ledger'.categoryGroups))
      , checkV (checkUniquePositive "categories" (map (.id) ledger'.categories))
      , checkV (checkUniquePositive "transactions" (map (.id) ledger'.transactions))
      , checkV (checkUniquePositive "recurringRules" (map (.id) ledger'.recurringRules))
      , checkV (checkUniquePositive "payeeRules" (map (.id) ledger'.payeeRules))
      , checkV (checkUniquePositive "forecastScenarios" (map (.id) ledger'.forecastScenarios))
      , checkV (checkUniquePositive "forecastEvents" (map (.id) allEvents))
      , checkV (checkUniquePositive "categoryGoals" (map fst ledger'.categoryGoals))
      , checkV checkFks
      , checkV (checkTransfers accountsById ledger'.transactions)
      , checkV (checkCategorizedOnBudget accountsById ledger'.transactions)
      , checkV (checkCreditCardCoupling ledger'.accounts (map (.id) ledger'.categories))
      , checkV
          ( checkConservation
              (fromMaybe defaultUserSettings ledger'.settings)
              ledger'.accounts
              ledger'.categories
              ledger'.assignments
              ledger'.transactions
          )
      , checkV (checkDuplicateAssignments ledger'.assignments)
      , checkV (checkDuplicateImportHashes ledger'.transactions)
      , checkV (checkBaselineScenarios ledger'.forecastScenarios)
      , checkV (checkForecastEvents accountsById allEvents)
      , checkV (checkTransferIdsPositive ledger'.transactions)
      , checkV (checkDayBounds ledger'.transactions allEvents)
      , checkV (checkDuplicateIban ledger'.accounts)
      , checkV (checkDuplicateScenarioNames ledger'.forecastScenarios)
      ]

    accountsById = Map.fromList [(a.id, a) | a <- ledger'.accounts]
    allEvents = concatMap (.events) ledger'.forecastScenarios

    accountIds = fromListIdSet (map (.id) ledger'.accounts)
    categoryIds = fromListIdSet (map (.id) ledger'.categories)
    categoryGroupIds = fromListIdSet (map (.id) ledger'.categoryGroups)
    recurringRuleIds = fromListIdSet (map (.id) ledger'.recurringRules)
    scenarioIds = fromListIdSet (map (.id) ledger'.forecastScenarios)

    requireMember :: IdKey id => Text -> IdSet id -> id -> [ArchiveError]
    requireMember label set i
      | memberIdSet i set = []
      | otherwise = [ArchiveUnknownReference label (idKeyInt i)]

    checkFks =
      concat
        [ requireMember "categories.groupId" categoryGroupIds cat.groupId | cat <- ledger'.categories ]
        ++ concat
          [ requireMember "accounts.paymentCategoryId" categoryIds pcid
          | a <- ledger'.accounts
          , Just pcid <- [a.paymentCategoryId]
          ]
        ++ concat
          [ requireMember "categoryGoals.categoryId" categoryIds cid | (cid, _) <- ledger'.categoryGoals ]
        ++ concat
          [ requireMember "transactions.accountId" accountIds tx.accountId | tx <- ledger'.transactions ]
        ++ concat
          [ requireMember "transactionLines.categoryId" categoryIds l.categoryId
          | tx <- ledger'.transactions
          , Categorized ls <- [tx.categorization]
          , l <- NE.toList ls
          ]
        ++ concat
          [ requireMember "transferLegs.counterAccountId" accountIds otherAcc
          | tx <- ledger'.transactions
          , TransferLeg _ otherAcc _ <- [tx.categorization]
          ]
        ++ concat
          [ requireMember "assignments.categoryId" categoryIds a.categoryId | a <- ledger'.assignments ]
        ++ concat
          [ requireMember "recurringRules.categoryId" categoryIds r.categoryId | r <- ledger'.recurringRules ]
        ++ concat
          [ requireMember "payeeRules.targetCategoryId" categoryIds cid
          | rule <- ledger'.payeeRules
          , Just cid <- [payeeRuleCategoryTarget rule.action]
          ]
        ++ concat
          [ requireMember "payeeRules.targetAccountId" accountIds aid
          | rule <- ledger'.payeeRules
          , Just aid <- [payeeRuleAccountTarget rule.action]
          ]
        ++ concat
          [ requireMember "forecastEvents.accountId" accountIds ev.accountId | ev <- allEvents ]
        ++ concat
          [ requireMember "forecastEvents.action.categoryId" categoryIds cid
          | ev <- allEvents
          , PlannedExpense cid <- [ev.action]
          ]
        ++ concat
          [ requireMember "forecastEvents.action.counterAccountId" accountIds aid
          | ev <- allEvents
          , PlannedTransfer aid <- [ev.action]
          ]
        ++ concat
          [ requireMember "forecastScenarios.ruleOverrides" recurringRuleIds rid
          | scenario <- ledger'.forecastScenarios
          , rid <- Map.keys scenario.ruleOverrides
          ]
        ++ concat
          [ requireMember "forecastScenarios.accountRates" accountIds aid
          | scenario <- ledger'.forecastScenarios
          , aid <- Map.keys scenario.accountRates
          ]
        ++ concat
          [ requireMember "forecastEvents.scenarioId" scenarioIds ev.scenarioId | ev <- allEvents ]

payeeRuleCategoryTarget :: PayeeRuleAction -> Maybe CategoryId
payeeRuleCategoryTarget (ActionCategory cid) = Just cid
payeeRuleCategoryTarget _ = Nothing

payeeRuleAccountTarget :: PayeeRuleAction -> Maybe AccountId
payeeRuleAccountTarget (ActionTransfer aid) = Just aid
payeeRuleAccountTarget _ = Nothing

-- | Strictly positive, unique ids (within @label@'s own table).
checkUniquePositive :: IdKey id => Text -> [id] -> [ArchiveError]
checkUniquePositive label ids =
  [ArchiveNonPositiveId label (idKeyInt i) | i <- ids, idKeyInt i <= 0]
    ++ [ArchiveDuplicateId label n | n <- duplicateInts]
  where
    duplicateInts = [NE.head grp | grp <- NE.group (sort (map idKeyInt ids)), length grp > 1]

-- | No two assignments may target the same @(categoryId, month)@ pair
-- (mirrors @migrations\/0001_initial_schema.sql@'s own @UNIQUE (category_id,
-- year, month)@ index) — AUDIT T71-03.
checkDuplicateAssignments :: [Assignment] -> [ArchiveError]
checkDuplicateAssignments as =
  [ ArchiveDuplicateAssignment cid (yearMonthToText ym)
  | grp <- NE.group (sort [(a.categoryId, a.month) | a <- as])
  , length grp > 1
  , let (cid, ym) = NE.head grp
  ]

-- | No two transactions on the same account may share an
-- 'Domain.Types.ImportHash' (mirrors @migrations\/0002_transaction_import_hash.sql@'s
-- own unique index) — AUDIT T71-03.
checkDuplicateImportHashes :: [Transaction] -> [ArchiveError]
checkDuplicateImportHashes txs =
  [ ArchiveDuplicateImportHash aid h
  | grp <- NE.group (sort [(tx.accountId, h) | tx <- txs, Just h <- [importHashToText <$> tx.importHash]])
  , length grp > 1
  , let (aid, h) = NE.head grp
  ]

-- | At most one 'Domain.Projection.ForecastScenario' may be the
-- baseline — AUDIT T71-03.
checkBaselineScenarios :: [ForecastScenario] -> [ArchiveError]
checkBaselineScenarios scenarios
  | length (filter (.isBaseline) scenarios) > 1 = [ArchiveMultipleBaselineScenarios]
  | otherwise = []

-- | No two 'Domain.Projection.ForecastScenario's may share the same
-- @name@ (AUDIT-41 hole 7b) — mirrors @forecast_scenarios.name@'s own
-- @UNIQUE@ column constraint, exact (not case-normalized) text.
checkDuplicateScenarioNames :: [ForecastScenario] -> [ArchiveError]
checkDuplicateScenarioNames scenarios =
  [ ArchiveDuplicateScenarioName nm
  | grp <- NE.group (sort (map (.name) scenarios))
  , length grp > 1
  , let nm = NE.head grp
  ]

-- | No two 'Domain.Account.Account's may share the same normalized
-- IBAN (AUDIT-41 hole 7a) — mirrors @migrations\/0001_initial.sql@'s
-- own @idx_accounts_iban@ partial unique index (@WHERE iban IS NOT
-- NULL@, so any number of accounts with no IBAN at all is fine).
-- 'Domain.Types.Iban' is already normalized by 'Domain.Types.mkIban'
-- at construction, so a plain 'ibanToText' equality is enough — no
-- second normalization pass needed here.
checkDuplicateIban :: [Account] -> [ArchiveError]
checkDuplicateIban accounts =
  [ ArchiveDuplicateIban ibText
  | grp <- NE.group (sort [ibanToText ib | a <- accounts, Just ib <- [a.iban]])
  , length grp > 1
  , let ibText = NE.head grp
  ]

-- | Every 'Domain.Types.TransferId' appearing on a transfer leg must be
-- strictly positive (AUDIT-41 hole 5) — 'checkTransfers' only ever
-- checks how many legs share a given id, how they sum, and their
-- accounts/budget status; it never looks at the id's own sign, so a
-- @TransferId 0@ (or negative) pair that is otherwise perfectly
-- well-formed (2 distinct accounts, correct @counterAccountId@s,
-- matching budget status, zero sum) would slip through unnoticed.
checkTransferIdsPositive :: [Transaction] -> [ArchiveError]
checkTransferIdsPositive txs =
  [ ArchiveNonPositiveTransferId tid
  | grp <- NE.group (sort [tid | tx <- txs, TransferLeg tid _ _ <- [tx.categorization]])
  , let tid = NE.head grp
  , idKeyInt tid <= 0
  ]

-- | Every transaction's own @date@ and every forecast event's
-- @startDate@\/@endDate@ must fall inside @[1900, 2200]@ (AUDIT-41 hole
-- 6) — the exact range 'Domain.Types.mkYearMonth' already enforces for
-- every *budget* month, but a raw stored 'Data.Time.Day' itself was
-- never checked against it, so a decoded archive could otherwise carry
-- a date so far outside this range that 'Domain.Types.dayToYearMonth'\/
-- 'Domain.Calendar' arithmetic over it would behave unpredictably.
checkDayBounds :: [Transaction] -> [ForecastEvent] -> [ArchiveError]
checkDayBounds txs events =
  [ ArchiveDateOutOfRange "transactions.date" (idKeyInt tx.id)
  | tx <- txs
  , not (dayInRange tx.date)
  ]
    ++ concat
      [ [ArchiveDateOutOfRange "forecastEvents.startDate" (idKeyInt ev.id) | not (dayInRange ev.startDate)]
          ++ [ArchiveDateOutOfRange "forecastEvents.endDate" (idKeyInt ev.id) | Just end <- [ev.endDate], not (dayInRange end)]
      | ev <- events
      ]
  where
    dayInRange = isRight . validateDayBounds

-- | Every 'Domain.Projection.ForecastEvent' must satisfy the exact same
-- invariants 'Domain.Projection.mkForecastEvent' enforces when a
-- scenario is built interactively — an @endDate@ before @startDate@
-- (AUDIT-41 hole 1), a 'Domain.Projection.PlannedTransfer' onto itself
-- (hole 2) or onto a counterpart of mismatched budget status (hole 3),
-- and a 'Domain.Projection.PlannedExpense' on an account that isn't
-- on-budget (hole 4). "Domain.Archive.Codec"'s own @forecastEventFromJSON@
-- necessarily bypasses 'Domain.Projection.mkForecastEvent' (it decodes
-- one event at a time, with no 'Domain.Account.Account' list of its
-- own to resolve against), so this is the one place that gap closes,
-- with the whole ledger's own @accountsById@ in scope. A dangling
-- @accountId@\/counterpart is already reported separately, via
-- @checkFks@ — 'Map.lookup' returning 'Nothing' here is simply skipped
-- rather than re-reported.
checkForecastEvents :: Map AccountId Account -> [ForecastEvent] -> [ArchiveError]
checkForecastEvents accountsById = concatMap checkEvent
  where
    checkEvent ev = endDateCheck ev ++ actionCheck ev

    endDateCheck ev = case ev.endDate of
      Just end | end < ev.startDate -> [ArchiveForecastEventEndBeforeStart ev.id]
      _ -> []

    actionCheck ev = case ev.action of
      PlannedInflow -> []
      PlannedExpense _ ->
        [ ArchiveForecastEventRequiresOnBudgetAccount ev.id
        | Just acc <- [Map.lookup ev.accountId accountsById]
        , not (isOnBudget acc)
        ]
      PlannedTransfer counterpartyId
        | counterpartyId == ev.accountId ->
            [ArchiveForecastEventTransferInvalid ev.id "counterpart is the same account"]
        | otherwise ->
            [ ArchiveForecastEventTransferInvalid ev.id "counterpart has mismatched budget status"
            | Just acc <- [Map.lookup ev.accountId accountsById]
            , Just cp <- [Map.lookup counterpartyId accountsById]
            , not (sameBudgetStatus acc cp)
            ]

-- | No 'Domain.Transaction.Categorized' transaction on a 'Domain.Types.Tracking'
-- account (Invariant 1's own on-budget requirement).
checkCategorizedOnBudget :: Map AccountId Account -> [Transaction] -> [ArchiveError]
checkCategorizedOnBudget accountsById txs =
  [ ArchiveCategorizedOnTrackingAccount tx.id
  | tx <- txs
  , Categorized _ <- [tx.categorization]
  , Just acc <- [Map.lookup tx.accountId accountsById]
  , acc.accountType == Tracking
  ]

-- | Every 'Domain.Types.TransferId' has exactly 2 legs, on two distinct
-- accounts of matching budget status, summing to 'Domain.Types.zeroCents',
-- and each leg's own @counterAccountId@ actually names the *other*
-- leg's real account (not merely some other, unrelated account that
-- happens to make the leg count/sum/budget-status checks pass —
-- AUDIT T71-03).
checkTransfers :: Map AccountId Account -> [Transaction] -> [ArchiveError]
checkTransfers accountsById txs = concatMap checkGroup (Map.toList grouped)
  where
    legs = [(tid, tx, otherAcc) | tx <- txs, TransferLeg tid otherAcc _ <- [tx.categorization]]
    grouped = Map.fromListWith (++) [(tid, [(tx, otherAcc)]) | (tid, tx, otherAcc) <- legs]
    checkGroup (tid, legGroup)
      | length legGroup /= 2 = [ArchiveInvalidTransfer tid "must have exactly 2 legs"]
      | otherwise = case legGroup of
          [(a, otherA), (b, otherB)]
            | a.accountId == b.accountId -> [ArchiveInvalidTransfer tid "both legs share the same account"]
            | mconcat (map (transactionAmount . fst) legGroup) /= zeroCents ->
                [ArchiveInvalidTransfer tid "legs do not sum to zero"]
            | otherA /= b.accountId || otherB /= a.accountId ->
                [ArchiveInvalidTransfer tid "a leg's counterAccountId does not name the other leg's own account"]
            | not (sameBudgetStatusOf a.accountId b.accountId) -> [ArchiveMixedBudgetStatusTransfer tid]
            | otherwise -> []
          _ -> []
    sameBudgetStatusOf aid bid =
      case (Map.lookup aid accountsById, Map.lookup bid accountsById) of
        (Just aAcc, Just bAcc) -> isOnBudget aAcc == isOnBudget bAcc
        _ -> True -- an unknown account is already reported separately via checkFks

-- | A payment category belongs to at most one card (mirrors
-- @migrations\/0012_credit_card_accounts.sql@'s own unique index) —
-- the only cross-entity check left here (Post-Track 9 AccountKind
-- refactor): a 'Domain.Types.CreditCard' account missing its payment
-- category, or a non-@CreditCard@ account carrying one, is now
-- unrepresentable by construction ('Domain.Account.mkAccountKind'
-- already rejected it at decode time, in "Domain.Archive.Codec"'s own
-- @accountFromJSON@), and @paymentCategoryId@ actually resolving to a
-- real category is already checked separately, in @checkFks@.
checkCreditCardCoupling :: [Account] -> [CategoryId] -> [ArchiveError]
checkCreditCardCoupling accounts validCategoryIds =
  [ ArchiveCreditCardCouplingInvalid a.id "payment category is not shared by distinct cards"
  | a <- accounts
  , a.accountType == CreditCard
  , Just pcid <- [a.paymentCategoryId]
  , pcid `elem` validCategoryIds
  , (Map.findWithDefault 0 pcid paymentCategoryCounts :: Int) > 1
  ]
  where
    paymentCategoryCounts = Map.fromListWith (+) [(pcid, 1 :: Int) | a <- accounts, Just pcid <- [a.paymentCategoryId]]

-- | Folds 'Domain.Budget.rolloverMonthsWithDeltas' (with
-- 'Domain.Budget.effectivePolicy') across every historical month and
-- checks the Track 6 Step SET-4 generalized conservation law, which
-- reduces to 'Domain.Budget.budgetBalancesAccounts' when no credit
-- cards exist: @onBudgetBalanceTotal + cumulativeEnvelopeDelta ==
-- sum(available(every category)) + readyToAssign@, every month, where
-- @cumulativeEnvelopeDelta@ is the running sum (across months) of only
-- the *raw* credit-card reservation\/payoff deltas — never
-- @available(each card's payment category)@, which also absorbs any
-- unrelated manual 'Assignment' made directly onto that category and
-- so would falsely report a violation for one (AUDIT T71-02).
checkConservation :: UserSettings -> [Account] -> [Category] -> [Assignment] -> [Transaction] -> [ArchiveError]
checkConservation settings accounts categories assignments txs
  | null allMonths = []
  | otherwise =
      [ ArchiveConservationLawViolated (yearMonthToText mb.month)
      | (mb, cum) <- zip budgets cumulativeDeltas
      , not (holds mb cum)
      ]
  where
    categoriesById = Map.fromList [(c.id, c) | c <- categories]
    policyFor cid = maybe defaultCategoryRolloverPolicy (effectivePolicy settings) (Map.lookup cid categoriesById)

    categoryIdList = map (.id) categories
    activityMonths = map (.month) assignments ++ map (dayToYearMonth . (.date)) txs
    allMonths = case activityMonths of
      [] -> []
      (m0 : ms) -> monthsThrough (foldl' max m0 ms) assignments txs

    budgetsWithDeltas = rolloverMonthsWithDeltas policyFor accounts categoryIdList allMonths assignments txs
    budgets = map fst budgetsWithDeltas
    monthDeltaTotals = [mconcat (Map.elems d) | (_, d) <- budgetsWithDeltas]
    cumulativeDeltas = drop 1 (scanl (<>) zeroCents monthDeltaTotals)

    txsThrough m = filter ((<= m) . dayToYearMonth . (.date)) txs

    holds mb cum =
      onBudgetBalanceTotal accounts (txsThrough mb.month) <> cum
        == foldMap available mb.categoryMonths <> mb.readyToAssign

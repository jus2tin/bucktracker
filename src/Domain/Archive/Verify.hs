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

import Data.List (sort)
import qualified Data.List.NonEmpty as NE
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)

import Domain.Account (Account, isOnBudget)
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
import Domain.Projection (ForecastAction (..), ForecastScenario (..))
import Domain.Settings (UserSettings, defaultUserSettings)
import Domain.Transaction (Categorization (..), Transaction, TransactionLine (..), transactionAmount)
import Domain.Types
  ( AccountId
  , AccountType (CreditCard, Tracking)
  , CategoryId
  , ImportHash (ImportHash)
  , TransactionId
  , TransferId
  , dayToYearMonth
  , zeroCents
  )
import Domain.Id (IdKey (..), IdSet, fromListIdSet, memberIdSet)
import Domain.Validation (Validation (..))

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
  | grp <- NE.group (sort [(tx.accountId, h) | tx <- txs, Just (ImportHash h) <- [tx.importHash]])
  , length grp > 1
  , let (aid, h) = NE.head grp
  ]

-- | At most one 'Domain.Projection.ForecastScenario' may be the
-- baseline — AUDIT T71-03.
checkBaselineScenarios :: [ForecastScenario] -> [ArchiveError]
checkBaselineScenarios scenarios
  | length (filter (.isBaseline) scenarios) > 1 = [ArchiveMultipleBaselineScenarios]
  | otherwise = []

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

-- | A 'Domain.Types.CreditCard' account must carry its own payment
-- category; every other account type must not. A payment category
-- belongs to at most one card (mirrors @migrations\/0012_credit_card_accounts.sql@'s
-- own unique index).
checkCreditCardCoupling :: [Account] -> [CategoryId] -> [ArchiveError]
checkCreditCardCoupling accounts validCategoryIds =
  [ ArchiveCreditCardCouplingInvalid a.id "CreditCard account is missing its payment category"
  | a <- accounts
  , a.accountType == CreditCard
  , isNothing a.paymentCategoryId
  ]
    ++ [ ArchiveCreditCardCouplingInvalid a.id "non-CreditCard account must not carry a payment category"
       | a <- accounts
       , a.accountType /= CreditCard
       , isJust a.paymentCategoryId
       ]
    ++ [ ArchiveCreditCardCouplingInvalid a.id "payment category is not shared by distinct cards"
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
    cumulativeDeltas = scanl1 (<>) monthDeltaTotals

    txsThrough m = filter ((<= m) . dayToYearMonth . (.date)) txs

    holds mb cum =
      onBudgetBalanceTotal accounts (txsThrough mb.month) <> cum
        == foldMap available mb.categoryMonths <> mb.readyToAssign

-- | Which envelope webhooks a ledger write deserves (AUDIT-44,
-- DECISIONS.md §18.1), decided purely from the one snapshot taken
-- /after/ the write. Every surface goes through this single rule, so an
-- expense can't raise an alert from the browser and stay silent when a
-- plugin, an import or an MCP client records the very same one.
module Domain.EnvelopeEvents
  ( LedgerChange (..)
  , envelopeEvents
  , lowEnvelopeThreshold
  ) where

import Data.List (find)
import Data.List.NonEmpty (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Domain.Account (Account)
import Domain.Budget
  ( Assignment
  , CategoryMonth (..)
  , MonthlyBudget (..)
  , available
  , budgetFor
  , budgetHistory
  , overspentAmong
  )
import Domain.Category (Category, isArchivedCategory)
import Domain.Goal (CategoryGoal, goalTarget)
import Domain.Settings (UserSettings)
import Domain.Transaction (Categorization (Categorized), Transaction, TransactionLine (..))
import Domain.Types (CategoryId, Cents, PositiveCents, cents, centsValue, dayToYearMonth, negateCents, positiveCentsToCents, zeroCents)
import Domain.Webhook (WebhookEvent (CategoryOverspentEvent, EnvelopeLowEvent))

-- | What one write did to the register. An edit both removes the old
-- transaction and adds its replacement.
data LedgerChange = LedgerChange
  { added   :: [Transaction]
  , removed :: [Transaction]
  }
  deriving stock (Eq, Show)

-- | One event per envelope and month that this change made /worse/:
--
-- * 'CategoryOverspentEvent' when it now sits below zero;
-- * 'EnvelopeLowEvent' when it fell from at least 20% of its goal to
--   less, without going below zero. Never both for one envelope.
--
-- An envelope the change improved, or only touched without moving money
-- (a corrected payee), raises nothing: it would repeat an alert the
-- user already had.
--
-- The balance from before the change is refolded from the ledger minus
-- @change@ instead of being read before the write. That keeps the write
-- at one snapshot, and is exact under every rollover policy, where
-- subtracting the changed amounts would not be: a month that was
-- overspent doesn't pass its shortfall on. The refold is lazy, so a
-- write that leaves every touched envelope healthy never pays for it.
envelopeEvents
  :: UserSettings
  -> [Account]
  -> [Category]
  -> Map CategoryId CategoryGoal
  -> [Assignment]
  -> [Transaction]
  -- ^ The register /after/ the change.
  -> [MonthlyBudget]
  -- ^ Already folded from that same register. Refolded here if it stops
  -- before a month the change touched (one it emptied, say): 'budgetFor'
  -- would read every envelope in the missing month as zero (AUDIT-44-F1).
  -> LedgerChange
  -> [WebhookEvent]
envelopeEvents settings accounts categories goals assignments txsAfter budgetsAfter change =
  concatMap eventsIn (Map.toAscList touched)
  where
    touched =
      Map.fromListWith
        Set.union
        [ (dayToYearMonth tx.date, Set.singleton line.categoryId)
        | tx <- change.added ++ change.removed
        , Categorized ls <- [tx.categorization]
        , line <- toList ls
        ]

    eventsIn (ym, cids) = overspentEvents ++ lowEvents
      where
        budget = budgetFor ym budgetsNow
        overspentEvents =
          [ CategoryOverspentEvent ym cat.id cat.name (negateCents balance) budget.readyToAssign
          | (cat, balance) <- overspentAmong (Set.toAscList cids) categories budget
          , balance < balanceBefore ym cat.id
          ]
        lowEvents =
          [ EnvelopeLowEvent ym cat.id cat.name balance threshold
          | cat <- categories
          , Set.member cat.id cids
          , not (isArchivedCategory cat)
          , Just goal <- [Map.lookup cat.id goals]
          , let threshold = lowEnvelopeThreshold (goalTarget goal)
                balance = balanceOf cat.id budget
          , balance >= zeroCents
          , balance < threshold
          , balanceBefore ym cat.id >= threshold
          ]

    balanceBefore ym cid = balanceOf cid (budgetFor ym budgetsBefore)

    lastTouched = fst <$> Map.lookupMax touched
    foldThrough lastMonth = budgetHistory settings accounts categories lastMonth assignments

    budgetsNow = case lastTouched of
      Just lastMonth | all ((< lastMonth) . (.month)) budgetsAfter -> foldThrough lastMonth txsAfter
      _ -> budgetsAfter
    budgetsBefore = foldMap (`foldThrough` txsBefore) lastTouched
    txsBefore = change.removed ++ filter (\tx -> Set.notMember tx.id addedIds) txsAfter
    addedIds = Set.fromList (map (.id) change.added)

balanceOf :: CategoryId -> MonthlyBudget -> Cents
balanceOf cid budget = maybe zeroCents available (find ((== cid) . (.categoryId)) budget.categoryMonths)

-- | The smallest balance that still counts as 20% of @target@, rounded
-- up to a whole cent so that @balance < lowEnvelopeThreshold target@ is
-- exactly @balance * 5 < target@, without a multiplication that could
-- overflow.
lowEnvelopeThreshold :: PositiveCents -> Cents
lowEnvelopeThreshold target = cents (wholeFifths + (if remainder == 0 then 0 else 1))
  where
    (wholeFifths, remainder) = centsValue (positiveCentsToCents target) `divMod` 5

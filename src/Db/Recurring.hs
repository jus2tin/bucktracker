-- | Recurring-rule repository: CRUD, archive\/unarchive, and the
-- atomic one-click 'applyFundingPlan' write.
module Db.Recurring
  ( listRecurringRules
  , getRecurringRule
  , insertRecurringRule
  , updateRecurringRule
  , archiveRecurringRule
  , unarchiveRecurringRule
  , applyFundingPlan
  , loadRecurringSnapshot
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (forM_)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import Database.SQLite.Simple
  ( FromRow (..)
  , Only (Only)
  , changes
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  )
import qualified Db.Budget as Budget
import Db.Assignment (listAssignmentsForMonth, setAssignment)
import Db.Category (listCategories)
import Db.Field ()
import Db.Handle (DbConn, unwrapDbConn)
import Db.Tx (withImmediateTransaction, withImmediateTransactionE)
import Domain.Account (Account)
import Domain.Budget (MonthlyBudget)
import Domain.Category (Category, CategoryGroup)
import Domain.Error (DomainError (ArchivedTargetCategory))
import Domain.Recurring
  ( FundMode
  , RecurringRule
  , RecurringRuleDraft (..)
  , computeFundingPlan
  , mkRecurringSchedule
  , scheduleAnchorMonth
  , scheduleCadence
  , unsafeReconstructRecurringRule
  , validateRecurringInputs
  )
import Domain.Transaction (Transaction)
import Domain.Types
  ( CategoryId
  , Cents
  , RecurringCadence
  , RecurringRuleId (RecurringRuleId)
  , YearMonth
  , dayOfMonthToInt
  , mkDayOfMonth
  , mkPositiveCents
  , monthOfYearToInt
  , positiveCentsToCents
  )

-- | Plain row shape of the @recurring_rules@ table, before
-- 'assembleRecurringRule' seals @amount@\/@cadence@+@anchor_month@\/
-- @expected_day@ into 'Domain.Recurring.RecurringRule''s sealed fields
-- (AUDIT-29) — mirrors 'Db.Transaction.Row.TransactionRow': a private,
-- non-orphan 'FromRow' for an intermediate shape, instead of an orphan
-- instance directly on 'RecurringRule' (whose constructor is private
-- anyway).
data RawRecurringRuleRow = RawRecurringRuleRow
  { rawId          :: RecurringRuleId
  , rawName        :: Text
  , rawPayeeMatch  :: Text
  , rawCategoryId  :: CategoryId
  , rawAmount      :: Cents
  , rawCadence     :: RecurringCadence
  , rawExpectedDay :: Int
  , rawAnchorMonth :: Maybe Int
  , rawIsFixed     :: Bool
  , rawArchivedAt  :: Maybe UTCTime
  }

instance FromRow RawRecurringRuleRow where
  fromRow =
    RawRecurringRuleRow
      <$> field <*> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field <*> field

-- | Only ever thrown if a row has a shape that, given
-- @migrations/0004_recurring_rules.sql@'s own @CHECK@ constraint on
-- @(cadence, anchor_month)@, should be impossible — see
-- 'Db.Transaction.Row.CorruptRow' for the same reasoning applied there.
newtype CorruptRecurringRuleRow = CorruptRecurringRuleRow Text deriving stock (Show)
instance Exception CorruptRecurringRuleRow

-- | Seals a 'RawRecurringRuleRow' into a real 'RecurringRule' — the one
-- place a stored row's @amount@\/@cadence@+@anchor_month@\/
-- @expected_day@ columns are re-validated via
-- 'Domain.Types.mkPositiveCents'\/'Domain.Recurring.mkRecurringSchedule'\/
-- 'Domain.Types.mkDayOfMonth' on the way back out of storage
-- (AUDIT-29), the same defense-in-depth stance as every other
-- @Db.Field@ 'FromField' instance that re-checks an enum\/bounded
-- column.
assembleRecurringRule :: RawRecurringRuleRow -> IO RecurringRule
assembleRecurringRule raw = do
  amt <- requireRight "amount" (mkPositiveCents raw.rawAmount)
  dom <- requireRight "expected_day" (mkDayOfMonth raw.rawExpectedDay)
  sch <- requireRight "cadence/anchor_month" (mkRecurringSchedule raw.rawCadence raw.rawAnchorMonth)
  pure
    ( unsafeReconstructRecurringRule
        raw.rawId raw.rawName raw.rawPayeeMatch raw.rawCategoryId amt sch dom raw.rawIsFixed raw.rawArchivedAt
    )
  where
    requireRight label = either (\_ -> throwIO (CorruptRecurringRuleRow label)) pure

-- The column list is spelled out literally at each call site (matching
-- 'Db.Account'\/'Db.Category') rather than assembled via a shared
-- helper: concatenating a runtime 'Text' into a 'Query' would defeat
-- @sqlite-simple@'s compile-time literal handling for no real benefit
-- at this size.
listRecurringRules :: DbConn -> IO [RecurringRule]
listRecurringRules dbConn = do
  rows <-
    query_
      (unwrapDbConn dbConn)
      "SELECT id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at \
      \FROM recurring_rules ORDER BY id"
  traverse assembleRecurringRule rows

getRecurringRule :: DbConn -> RecurringRuleId -> IO (Maybe RecurringRule)
getRecurringRule dbConn rid = do
  rows <-
    query
      (unwrapDbConn dbConn)
      "SELECT id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at \
      \FROM recurring_rules WHERE id = ?"
      (Only rid)
  traverse assembleRecurringRule (listToMaybe rows)

-- | Validates the draft's name\/payee, then (inside one
-- 'withImmediateTransaction', so the category lookup and the insert
-- see a consistent snapshot) checks that the target category exists
-- and isn't archived before the row is ever written — an archived
-- category is a dead end for new recurring rules too (mirrors
-- 'Db.Category.insertCategory' and 'Domain.Error.ArchivedCategoryGroup').
insertRecurringRule :: DbConn -> RecurringRuleDraft -> IO (Either DomainError RecurringRule)
insertRecurringRule dbConn draft =
  case validateRecurringInputs draft.name draft.payeeMatch of
    Left err -> pure (Left err)
    Right (validName, validPayee) -> withImmediateTransaction (unwrapDbConn dbConn) $ do
      targetOk <- isActiveCategory dbConn draft.categoryId
      if not targetOk
        then pure (Left ArchivedTargetCategory)
        else do
          let conn = unwrapDbConn dbConn
              amt = positiveCentsToCents draft.amount
              day = dayOfMonthToInt draft.expectedDay
              cadence = scheduleCadence draft.schedule
              mAnchor = monthOfYearToInt <$> scheduleAnchorMonth draft.schedule
          execute
            conn
            "INSERT INTO recurring_rules \
              \(name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at) \
              \VALUES (?, ?, ?, ?, ?, ?, ?, ?, NULL)"
            (validName, validPayee, draft.categoryId, amt, cadence, day, mAnchor, draft.isFixedObligation)
          rowId <- lastInsertRowId conn
          pure
            ( Right
                ( unsafeReconstructRecurringRule
                    (RecurringRuleId rowId) validName validPayee draft.categoryId draft.amount draft.schedule
                    draft.expectedDay draft.isFixedObligation Nothing
                )
            )

-- | Same validation and archived-category guard as 'insertRecurringRule',
-- then updates every mutable field. 'Right Nothing' iff @id@ doesn't
-- exist (@changes conn == 0@) — matching 'Db.Account'/'Db.Transaction''s
-- 404 pattern instead of silently doing nothing.
updateRecurringRule :: DbConn -> RecurringRuleId -> RecurringRuleDraft -> IO (Either DomainError (Maybe RecurringRule))
updateRecurringRule dbConn rid draft =
  case validateRecurringInputs draft.name draft.payeeMatch of
    Left err -> pure (Left err)
    Right (validName, validPayee) -> withImmediateTransaction (unwrapDbConn dbConn) $ do
      targetOk <- isActiveCategory dbConn draft.categoryId
      if not targetOk
        then pure (Left ArchivedTargetCategory)
        else do
          let conn = unwrapDbConn dbConn
              amt = positiveCentsToCents draft.amount
              day = dayOfMonthToInt draft.expectedDay
              cadence = scheduleCadence draft.schedule
              mAnchor = monthOfYearToInt <$> scheduleAnchorMonth draft.schedule
          execute
            conn
            "UPDATE recurring_rules SET \
              \name = ?, payee_match = ?, target_category_id = ?, amount = ?, \
              \cadence = ?, expected_day = ?, anchor_month = ?, is_fixed_obligation = ? \
              \WHERE id = ?"
            (validName, validPayee, draft.categoryId, amt, cadence, day, mAnchor, draft.isFixedObligation, rid)
          n <- changes conn
          if n == 0
            then pure (Right Nothing)
            else Right <$> getRecurringRule dbConn rid

-- | 'True' iff @cid@ names an existing, unarchived category — a single
-- indexed row lookup (AUDIT-31) instead of loading every category just
-- to check one.
isActiveCategory :: DbConn -> CategoryId -> IO Bool
isActiveCategory dbConn cid = do
  rows <- query (unwrapDbConn dbConn) "SELECT archived_at FROM categories WHERE id = ?" (Only cid)
  pure (case rows of
    [Only (Nothing :: Maybe UTCTime)] -> True
    _ -> False)

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Account.archiveAccount'.
archiveRecurringRule :: DbConn -> RecurringRuleId -> IO ()
archiveRecurringRule dbConn rid = do
  now <- getCurrentTime
  execute (unwrapDbConn dbConn) "UPDATE recurring_rules SET archived_at = ? WHERE id = ? AND archived_at IS NULL" (now, rid)

-- | The undo for 'archiveRecurringRule', guarded (AUDIT-34): the target
-- category's status and the write share one 'withImmediateTransactionE'
-- (AUDIT-21), so a concurrent archive of that category can't land
-- between the check and the unarchive. Returns 'Left ArchivedTargetCategory'
-- if @rid@'s target category is itself archived or missing — unarchiving
-- onto a dead-end category would recreate exactly the
-- 'Domain.Recurring.evaluateRecurringMonth'\/'Domain.Recurring.computeFundingPlan'
-- divergence 'Db.Budget.archiveCategoryIfClean' exists to prevent from
-- the other direction. A no-op ('Right ()') on an
-- unknown rule id, consistent with 'archiveRecurringRule'.
unarchiveRecurringRule :: DbConn -> RecurringRuleId -> IO (Either DomainError ())
unarchiveRecurringRule dbConn rid = withImmediateTransactionE (unwrapDbConn dbConn) $ do
  maybeRule <- liftIO (getRecurringRule dbConn rid)
  case maybeRule of
    Nothing -> pure ()
    Just rule -> do
      targetOk <- liftIO (isActiveCategory dbConn rule.categoryId)
      if not targetOk
        then throwError ArchivedTargetCategory
        else liftIO (execute (unwrapDbConn dbConn) "UPDATE recurring_rules SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL" (Only rid))

-- | The one-click "Fund Fixed Obligations" \/ "Fund All Recurring"
-- write: the whole read-compute-write cycle runs inside one
-- 'withImmediateTransaction', so a concurrent assignment edit can never
-- land between 'computeFundingPlan' reading the existing assignments
-- and this writing its plan back out. Only ordinary
-- 'Db.Assignment.setAssignment' calls ever happen here — never a
-- synthetic transaction (DECISIONS.md §10) — so none of
-- 'Domain.Budget''s invariants need a special case for recurring rules
-- at all. Returns how many categories were actually updated (@0@ on an
-- idempotent second click).
applyFundingPlan :: DbConn -> YearMonth -> FundMode -> IO Int
applyFundingPlan dbConn ym mode = withImmediateTransaction (unwrapDbConn dbConn) $ do
  rules <- listRecurringRules dbConn
  cats <- listCategories dbConn
  assigns <- listAssignmentsForMonth dbConn ym
  let plan = computeFundingPlan ym mode rules cats assigns
  forM_ (Map.toList plan) $ \(cid, reqAmt) -> setAssignment dbConn cid ym reqAmt
  pure (Map.size plan)

-- | 'Api.Recurring''s one read-snapshot (DECOUPLE-01): 'Db.Budget.loadBudgetHistory''s
-- own five-table rollover fold, plus the recurring rules it's evaluated
-- against. Not folded into the very same 'Db.Tx.withReadSnapshot' as
-- 'Db.Budget.loadBudgetHistory''s five reads (that snapshot already
-- closes before this function ever runs) — exactly the same,
-- pre-existing gap 'Api.Recurring.renderPage' had before this move.
loadRecurringSnapshot
  :: DbConn
  -> YearMonth
  -> IO ([Account], [CategoryGroup], [Category], [MonthlyBudget], [Transaction], [RecurringRule])
loadRecurringSnapshot dbConn ym = do
  (accounts, groups, categories, budgets, txs) <- Budget.loadBudgetHistory dbConn ym
  rules <- listRecurringRules dbConn
  pure (accounts, groups, categories, budgets, txs, rules)

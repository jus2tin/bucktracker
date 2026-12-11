-- | Recurring-rule repository: CRUD, archive\/unarchive, and the
-- atomic one-click 'applyFundingPlan' write.
module Db.Recurring
  ( listRecurringRules
  , listRecurringRulesTx
  , getRecurringRule
  , insertRecurringRule
  , updateRecurringRule
  , archiveRecurringRule
  , unarchiveRecurringRule
  , applyFundingPlan
  , insertRecurringRuleWithId
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (unless)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple
  ( Connection
  , FromRow (..)
  , Only (Only)
  , changes
  , execute
  , executeMany
  , field
  , lastInsertRowId
  , query
  , query_
  , (:.) (..)
  )
import Db.Assignment (listAssignmentsForMonth)
import Db.Category (listCategories)
import Db.Field ()
import Db.Handle (DbConn, unwrapDbConn)
import Db.Sql (archiveById, isActiveCategory)
import Db.Tx (ReadTx, WriteTx, readTxConn, withImmediateTransaction, withImmediateTransactionE, writeTxConn)
import Domain.Error (DomainError (ArchivedTargetCategory))
import Domain.Recurring
  ( FundMode
  , RecurringRule
  , RecurringRuleDraft (..)
  , RecurringRuleFields (..)
  , computeFundingPlan
  , mkRecurringSchedule
  , scheduleAnchorMonth
  , scheduleCadence
  , unsafeReconstructRecurringRule
  , validateRecurringInputs
  )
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
  pure $ unsafeReconstructRecurringRule RecurringRuleFields
    { id = raw.rawId
    , name = raw.rawName
    , payeeMatch = raw.rawPayeeMatch
    , categoryId = raw.rawCategoryId
    , amount = amt
    , schedule = sch
    , expectedDay = dom
    , isFixedObligation = raw.rawIsFixed
    , archivedAt = raw.rawArchivedAt
    }
  where
    requireRight label = either (\_ -> throwIO (CorruptRecurringRuleRow label)) pure

-- The column list is spelled out literally at each call site (matching
-- 'Db.Account'\/'Db.Category') rather than assembled via a shared
-- helper: concatenating a runtime 'Text' into a 'Query' would defeat
-- @sqlite-simple@'s compile-time literal handling for no real benefit
-- at this size.
listRecurringRules :: DbConn -> IO [RecurringRule]
listRecurringRules dbConn = listRecurringRulesConn (unwrapDbConn dbConn)

-- | Like 'listRecurringRules', but for a caller
-- ('Db.Recurring.loadRecurringSnapshot') that already holds an open
-- 'ReadTx' and needs this read on that *exact* snapshot, not a fresh
-- unsnapshotted one (MOD-2, the fix for the race this module's own
-- 'loadRecurringSnapshot' used to have).
listRecurringRulesTx :: ReadTx -> IO [RecurringRule]
listRecurringRulesTx tx = listRecurringRulesConn (readTxConn tx)

listRecurringRulesConn :: Connection -> IO [RecurringRule]
listRecurringRulesConn conn = do
  rows <-
    query_
      conn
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
    Right (validName, validPayee) -> withImmediateTransactionE (unwrapDbConn dbConn) $ do
      requireActiveTargetCategory (unwrapDbConn dbConn) draft.categoryId
      liftIO $ do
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
        pure $ unsafeReconstructRecurringRule RecurringRuleFields
          { id = RecurringRuleId rowId
          , name = validName
          , payeeMatch = validPayee
          , categoryId = draft.categoryId
          , amount = draft.amount
          , schedule = draft.schedule
          , expectedDay = draft.expectedDay
          , isFixedObligation = draft.isFixedObligation
          , archivedAt = Nothing
          }

-- | Like 'Db.Sql.requireActiveCategory', but rejects with
-- 'ArchivedTargetCategory' instead of the generic 'ArchivedCategory'
-- — this module's own, more specific error for "the category a
-- recurring rule points at" (distinct from a transaction line's
-- category), shared now by 'insertRecurringRule', 'updateRecurringRule'
-- and 'unarchiveRecurringRule' (previously each ran its own copy of
-- the same @isActiveCategory@-then-branch).
requireActiveTargetCategory :: Connection -> CategoryId -> ExceptT DomainError IO ()
requireActiveTargetCategory conn cid = do
  ok <- liftIO (isActiveCategory conn cid)
  if ok then pure () else throwError ArchivedTargetCategory

-- | Same validation and archived-category guard as 'insertRecurringRule',
-- then updates every mutable field. 'Right Nothing' iff @id@ doesn't
-- exist (@changes conn == 0@) — matching 'Db.Account'/'Db.Transaction''s
-- 404 pattern instead of silently doing nothing.
updateRecurringRule :: DbConn -> RecurringRuleId -> RecurringRuleDraft -> IO (Either DomainError (Maybe RecurringRule))
updateRecurringRule dbConn rid draft =
  case validateRecurringInputs draft.name draft.payeeMatch of
    Left err -> pure (Left err)
    Right (validName, validPayee) -> withImmediateTransactionE (unwrapDbConn dbConn) $ do
      requireActiveTargetCategory (unwrapDbConn dbConn) draft.categoryId
      liftIO $ do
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
          then pure Nothing
          else getRecurringRule dbConn rid

-- | Inserts @r@ with its own already-known id, instead of letting
-- SQLite allocate a fresh one (AUDIT-40) — the one insert site
-- 'Db.Archive.insertVerifiedLedger' shares for @recurring_rules@ when
-- restoring a portable archive (Track 8 @schema-squash-v1@).
insertRecurringRuleWithId :: WriteTx -> RecurringRule -> IO ()
insertRecurringRuleWithId tx r =
  execute
    (writeTxConn tx)
    "INSERT INTO recurring_rules \
      \(id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    ( (r.id, r.name, r.payeeMatch, r.categoryId, positiveCentsToCents r.amount, scheduleCadence r.schedule, dayOfMonthToInt r.expectedDay)
        :. (fmap monthOfYearToInt (scheduleAnchorMonth r.schedule), r.isFixedObligation, r.archivedAt)
    )

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Account.archiveAccount'.
archiveRecurringRule :: DbConn -> RecurringRuleId -> IO ()
archiveRecurringRule dbConn =
  archiveById (unwrapDbConn dbConn) "UPDATE recurring_rules SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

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
      requireActiveTargetCategory (unwrapDbConn dbConn) rule.categoryId
      liftIO (execute (unwrapDbConn dbConn) "UPDATE recurring_rules SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL" (Only rid))

-- | The one-click "Fund Fixed Obligations" \/ "Fund All Recurring"
-- write: the whole read-compute-write cycle runs inside one
-- 'withImmediateTransaction', so a concurrent assignment edit can never
-- land between 'computeFundingPlan' reading the existing assignments
-- and this writing its plan back out. The whole plan upserts in one
-- 'executeMany' (MOD-2, replacing an N+1 loop of individual
-- 'Db.Assignment.setAssignment' calls) — same upsert SQL as
-- 'Db.Assignment.setAssignment', never a synthetic transaction
-- (DECISIONS.md §10), so none of 'Domain.Budget''s invariants need a
-- special case for recurring rules at all. Returns how many categories
-- were actually updated (@0@ on an idempotent second click).
applyFundingPlan :: DbConn -> YearMonth -> FundMode -> IO Int
applyFundingPlan dbConn ym mode = withImmediateTransaction conn $ do
  rules <- listRecurringRules dbConn
  cats <- listCategories dbConn
  assigns <- listAssignmentsForMonth dbConn ym
  let plan = computeFundingPlan ym mode rules cats assigns
      rows = [(cid, ym.year, ym.month, reqAmt) | (cid, reqAmt) <- Map.toList plan]
  unless
    (null rows)
    ( executeMany
        conn
        "INSERT INTO assignments (category_id, year, month, amount) VALUES (?, ?, ?, ?) \
          \ON CONFLICT (category_id, year, month) DO UPDATE SET amount = excluded.amount"
        rows
    )
  pure (Map.size plan)
  where
    conn = unwrapDbConn dbConn

-- | 'Api.Recurring''s one read-snapshot moved to
-- 'Db.Budget.loadBudgetPageSnapshotTx' (AUDIT-39): that module already
-- owns the rollover fold this needed to pair with 'listRecurringRulesTx',
-- and having it call back in here for the rules would have made
-- "Db.Budget" and "Db.Recurring" import each other.

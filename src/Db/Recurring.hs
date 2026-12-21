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

import Control.Monad (unless)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (FromRow (..), Only (Only), field, (:.) (..))
import Db.Assignment (listAssignmentsForMonthTx)
import Db.Category (listCategoriesTx)
import qualified Db.Error as DbErr
import Db.Field ()
import Db.Handle (DbConn)
import qualified Db.Sql as Sql
import Db.Sql (archiveById, isActiveCategoryTx, queryRead, queryRead_, sqlQuery, sqlQuery_)
import Db.Tx (ReadTx, WriteTx, withWriteTx, withWriteTxE, writeAsRead)
import Domain.Error (DomainError (ArchivedTargetCategory))
import Domain.Id (idKeyInt64, mkPositiveId)
import Domain.Internal.Reconstruct (RecurringRuleFields (..), unsafeReconstructRecurringRule)
import Domain.Recurring
  ( FundMode
  , RecurringRule
  , RecurringRuleDraft (..)
  , computeFundingPlan
  , mkRecurringSchedule
  , scheduleAnchorMonth
  , scheduleCadence
  , validateRecurringInputs
  )
import Domain.Types
  ( CategoryId
  , Cents
  , RecurringCadence
  , RecurringRuleId
  , YearMonth
  , dayOfMonthToInt
  , mkDayOfMonth
  , mkPositiveCents
  , monthOfYearToInt
  , positiveCentsToCents
  )

-- | Plain row shape of the @recurring_rules@ table, before
-- 'assembleRecurringRule' seals @amount@\/@cadence@+@anchor_month@\/
-- @expected_day@ into 'Domain.Recurring.RecurringRule'’s sealed fields
-- (AUDIT-29) — mirrors 'Db.Transaction.Row.TransactionRow': a private,
-- non-orphan @FromRow@ for an intermediate shape, instead of an orphan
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

-- | Seals a 'RawRecurringRuleRow' into a real 'RecurringRule' — the one
-- place a stored row's @amount@\/@cadence@+@anchor_month@\/
-- @expected_day@ columns are re-validated via
-- 'Domain.Types.mkPositiveCents'\/'Domain.Recurring.mkRecurringSchedule'\/
-- 'Domain.Types.mkDayOfMonth' on the way back out of storage
-- (AUDIT-29), the same defense-in-depth stance as every other
-- @Db.Field@ @FromField@ instance that re-checks an enum\/bounded
-- column. Only ever throws 'Db.Error.CorruptDatabaseRow' if a row has a
-- shape that, given @migrations/0004_recurring_rules.sql@'s own
-- @CHECK@ constraint on @(cadence, anchor_month)@, should be
-- impossible.
assembleRecurringRule :: RawRecurringRuleRow -> IO RecurringRule
assembleRecurringRule raw = do
  amt <- requireJust "amount" (mkPositiveCents raw.rawAmount)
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
    rowId = Just (idKeyInt64 raw.rawId)
    requireRight :: Text -> Either e a -> IO a
    requireRight = DbErr.requireRight "recurring_rules" rowId
    requireJust :: Text -> Maybe a -> IO a
    requireJust = DbErr.requireJust "recurring_rules" rowId

-- The column list is spelled out literally at each call site (matching
-- 'Db.Account'\/'Db.Category') rather than assembled via a shared
-- helper: concatenating a runtime 'Text' into a 'Query' would defeat
-- @sqlite-simple@'s compile-time literal handling for no real benefit
-- at this size.
listRecurringRules :: DbConn -> IO [RecurringRule]
listRecurringRules conn = do
  rows <-
    sqlQuery_
      conn
      "SELECT id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at \
      \FROM recurring_rules ORDER BY id"
  traverse assembleRecurringRule rows

-- | Like 'listRecurringRules', but for a caller
-- ('Db.Recurring.loadRecurringSnapshot') that already holds an open
-- 'Db.Tx.ReadTx' and needs this read on that *exact* snapshot, not a fresh
-- unsnapshotted one (MOD-2, the fix for the race this module's own
-- @loadRecurringSnapshot@ used to have).
listRecurringRulesTx :: ReadTx -> IO [RecurringRule]
listRecurringRulesTx tx = do
  rows <-
    queryRead_
      tx
      "SELECT id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at \
      \FROM recurring_rules ORDER BY id"
  traverse assembleRecurringRule rows

getRecurringRule :: DbConn -> RecurringRuleId -> IO (Maybe RecurringRule)
getRecurringRule dbConn rid = do
  rows <-
    sqlQuery
      dbConn
      "SELECT id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at \
      \FROM recurring_rules WHERE id = ?"
      (Only rid)
  traverse assembleRecurringRule (listToMaybe rows)

-- | Like 'getRecurringRule', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-47-F1) — for 'Db.Recurring.updateRecurringRule'\/'unarchiveRecurringRule',
-- which already hold one (via 'Db.Tx.writeAsRead').
getRecurringRuleTx :: ReadTx -> RecurringRuleId -> IO (Maybe RecurringRule)
getRecurringRuleTx tx rid = do
  rows <-
    queryRead
      tx
      "SELECT id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at \
      \FROM recurring_rules WHERE id = ?"
      (Only rid)
  traverse assembleRecurringRule (listToMaybe rows)

-- | Validates the draft's name\/payee, then (inside one
-- 'Db.Tx.withImmediateTransaction', so the category lookup and the insert
-- see a consistent snapshot) checks that the target category exists
-- and isn't archived before the row is ever written — an archived
-- category is a dead end for new recurring rules too (mirrors
-- 'Db.Category.insertCategory' and 'Domain.Error.ArchivedCategoryGroup').
insertRecurringRule :: DbConn -> RecurringRuleDraft -> IO (Either DomainError RecurringRule)
insertRecurringRule conn draft =
  case validateRecurringInputs draft.name draft.payeeMatch of
    Left err -> pure (Left err)
    Right (validName, validPayee) -> withWriteTxE conn $ \tx -> do
      requireActiveTargetCategoryTx tx draft.categoryId
      liftIO $ do
        let amt = positiveCentsToCents draft.amount
            day = dayOfMonthToInt draft.expectedDay
            cadence = scheduleCadence draft.schedule
            mAnchor = monthOfYearToInt <$> scheduleAnchorMonth draft.schedule
        Sql.executeWrite
          tx
          "INSERT INTO recurring_rules \
            \(name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at) \
            \VALUES (?, ?, ?, ?, ?, ?, ?, ?, NULL)"
          (validName, validPayee, draft.categoryId, amt, cadence, day, mAnchor, draft.isFixedObligation)
        rowId <- Sql.lastInsertRowIdWrite tx
        rid <- DbErr.requireJust "recurring_rules" (Just rowId) "id" (mkPositiveId rowId)
        pure $ unsafeReconstructRecurringRule RecurringRuleFields
          { id = rid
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
-- 'ArchivedTargetCategory' instead of the generic 'Domain.Error.ArchivedCategory'
-- — this module's own, more specific error for "the category a
-- recurring rule points at" (distinct from a transaction line's
-- category), shared by 'insertRecurringRule', 'Db.Recurring.updateRecurringRule'
-- and 'unarchiveRecurringRule' (previously each ran its own copy of
-- the same @isActiveCategory@-then-branch). Scoped to an open
-- 'Db.Tx.WriteTx' (AUDIT-47-F1).
requireActiveTargetCategoryTx :: WriteTx -> CategoryId -> ExceptT DomainError IO ()
requireActiveTargetCategoryTx tx cid = do
  ok <- liftIO (isActiveCategoryTx (writeAsRead tx) cid)
  if ok then pure () else throwError ArchivedTargetCategory

-- | Same validation and archived-category guard as 'insertRecurringRule',
-- then updates every mutable field. 'Right Nothing' iff @id@ doesn't
-- exist (@changes conn == 0@) — matching 'Db.Account'/'Db.Transaction'’s
-- 404 pattern instead of silently doing nothing.
updateRecurringRule :: DbConn -> RecurringRuleId -> RecurringRuleDraft -> IO (Either DomainError (Maybe RecurringRule))
updateRecurringRule conn rid draft =
  case validateRecurringInputs draft.name draft.payeeMatch of
    Left err -> pure (Left err)
    Right (validName, validPayee) -> withWriteTxE conn $ \tx -> do
      requireActiveTargetCategoryTx tx draft.categoryId
      liftIO $ do
        let amt = positiveCentsToCents draft.amount
            day = dayOfMonthToInt draft.expectedDay
            cadence = scheduleCadence draft.schedule
            mAnchor = monthOfYearToInt <$> scheduleAnchorMonth draft.schedule
        Sql.executeWrite
          tx
          "UPDATE recurring_rules SET \
            \name = ?, payee_match = ?, target_category_id = ?, amount = ?, \
            \cadence = ?, expected_day = ?, anchor_month = ?, is_fixed_obligation = ? \
            \WHERE id = ?"
          (validName, validPayee, draft.categoryId, amt, cadence, day, mAnchor, draft.isFixedObligation, rid)
        n <- Sql.changesWrite tx
        if n == 0
          then pure Nothing
          else getRecurringRuleTx (writeAsRead tx) rid

-- | Inserts @r@ with its own already-known id, instead of letting
-- SQLite allocate a fresh one (AUDIT-40) — the one insert site
-- 'Db.Archive.insertVerifiedLedger' shares for @recurring_rules@ when
-- restoring a portable archive (Track 8 @schema-squash-v1@).
insertRecurringRuleWithId :: WriteTx -> RecurringRule -> IO ()
insertRecurringRuleWithId tx r =
  Sql.executeWrite
    tx
    "INSERT INTO recurring_rules \
      \(id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    ( (r.id, r.name, r.payeeMatch, r.categoryId, positiveCentsToCents r.amount, scheduleCadence r.schedule, dayOfMonthToInt r.expectedDay)
        :. (fmap monthOfYearToInt (scheduleAnchorMonth r.schedule), r.isFixedObligation, r.archivedAt)
    )

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Account.archiveAccount'.
archiveRecurringRule :: DbConn -> RecurringRuleId -> IO ()
archiveRecurringRule dbConn =
  archiveById dbConn "UPDATE recurring_rules SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

-- | The undo for 'archiveRecurringRule', guarded (AUDIT-34): the target
-- category's status and the write share one 'Db.Tx.withImmediateTransactionE'
-- (AUDIT-21), so a concurrent archive of that category can't land
-- between the check and the unarchive. Returns 'Left ArchivedTargetCategory'
-- if @rid@'s target category is itself archived or missing — unarchiving
-- onto a dead-end category would recreate exactly the
-- 'Domain.Recurring.evaluateRecurringMonth'\/'Domain.Recurring.computeFundingPlan'
-- divergence 'Db.Budget.archiveCategoryIfClean' exists to prevent from
-- the other direction. A no-op ('Right ()') on an
-- unknown rule id, consistent with 'archiveRecurringRule'.
unarchiveRecurringRule :: DbConn -> RecurringRuleId -> IO (Either DomainError ())
unarchiveRecurringRule dbConn rid = withWriteTxE dbConn $ \tx -> do
  maybeRule <- liftIO (getRecurringRuleTx (writeAsRead tx) rid)
  case maybeRule of
    Nothing -> pure ()
    Just rule -> do
      requireActiveTargetCategoryTx tx rule.categoryId
      liftIO (Sql.executeWrite tx "UPDATE recurring_rules SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL" (Only rid))

-- | The one-click "Fund Fixed Obligations" \/ "Fund All Recurring"
-- write: the whole read-compute-write cycle runs inside one
-- 'Db.Tx.withImmediateTransaction', so a concurrent assignment edit can never
-- land between 'computeFundingPlan' reading the existing assignments
-- and this writing its plan back out. The whole plan upserts in one
-- @executeMany@ (MOD-2, replacing an N+1 loop of individual
-- 'Db.Assignment.setAssignment' calls) — same upsert SQL as
-- 'Db.Assignment.setAssignment', never a synthetic transaction
-- (DECISIONS.md §10), so none of 'Domain.Budget'’s invariants need a
-- special case for recurring rules at all. Returns how many categories
-- were actually updated (@0@ on an idempotent second click).
applyFundingPlan :: DbConn -> YearMonth -> FundMode -> IO Int
applyFundingPlan conn ym mode = withWriteTx conn $ \tx -> do
  let readTx = writeAsRead tx
  rules <- listRecurringRulesTx readTx
  cats <- listCategoriesTx readTx
  assigns <- listAssignmentsForMonthTx readTx ym
  let plan = computeFundingPlan ym mode rules cats assigns
      rows = [(cid, ym.year, ym.month, reqAmt) | (cid, reqAmt) <- Map.toList plan]
  unless
    (null rows)
    ( Sql.executeWriteMany
        tx
        "INSERT INTO assignments (category_id, year, month, amount) VALUES (?, ?, ?, ?) \
          \ON CONFLICT (category_id, year, month) DO UPDATE SET amount = excluded.amount"
        rows
    )
  pure (Map.size plan)

-- | 'Api.Recurring'’s one read-snapshot moved to
-- 'Db.Budget.loadBudgetPageSnapshotTx' (AUDIT-39): that module already
-- owns the rollover fold this needed to pair with 'listRecurringRulesTx',
-- and having it call back in here for the rules would have made
-- "Db.Budget" and "Db.Recurring" import each other.

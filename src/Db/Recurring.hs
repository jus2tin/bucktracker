-- | Recurring-rule repository: CRUD, archive\/unarchive, and the
-- atomic one-click 'applyFundingPlan' write. 'FromRow' here is an
-- unavoidable orphan — see 'Db.Account''s pragma note; same reasoning
-- applies to 'Domain.Recurring.RecurringRule'.
{-# OPTIONS_GHC -Wno-orphans #-}
module Db.Recurring
  ( listRecurringRules
  , getRecurringRule
  , insertRecurringRule
  , updateRecurringRule
  , archiveRecurringRule
  , unarchiveRecurringRule
  , applyFundingPlan
  ) where

import Control.Monad (forM_)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Database.SQLite.Simple
  ( Connection
  , FromRow (..)
  , Only (Only)
  , changes
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  )
import Db.Assignment (listAssignmentsForMonth, setAssignment)
import Db.Category (listCategories)
import Db.Field ()
import Db.Tx (withImmediateTransaction)
import Domain.Category (catId, isArchivedCategory)
import Domain.Error (DomainError (ArchivedTargetCategory))
import Domain.Recurring
  ( FundMode
  , RecurringRule
  , computeFundingPlan
  , unsafeReconstructRecurringRule
  , validateRecurringInputs
  )
import Domain.Types (CategoryId, Cents, RecurringCadence, RecurringRuleId (RecurringRuleId), YearMonth)

instance FromRow RecurringRule where
  fromRow =
    unsafeReconstructRecurringRule
      <$> field <*> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field <*> field

-- The column list is spelled out literally at each call site (matching
-- 'Db.Account'\/'Db.Category') rather than assembled via a shared
-- helper: concatenating a runtime 'Text' into a 'Query' would defeat
-- @sqlite-simple@'s compile-time literal handling for no real benefit
-- at this size.
listRecurringRules :: Connection -> IO [RecurringRule]
listRecurringRules conn =
  query_
    conn
    "SELECT id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at \
    \FROM recurring_rules ORDER BY id"

getRecurringRule :: Connection -> RecurringRuleId -> IO (Maybe RecurringRule)
getRecurringRule conn rid = do
  rows <-
    query
      conn
      "SELECT id, name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at \
      \FROM recurring_rules WHERE id = ?"
      (Only rid)
  pure (listToMaybe rows)

-- | Validates inputs, then (inside one 'withImmediateTransaction', so
-- the category lookup and the insert see a consistent snapshot) checks
-- that the target category exists and isn't archived before the row is
-- ever written — an archived category is a dead end for new recurring
-- rules too (mirrors 'Db.Category.insertCategory' and
-- 'Domain.Error.ArchivedCategoryGroup').
insertRecurringRule
  :: Connection -> Text -> Text -> CategoryId -> Cents -> RecurringCadence -> Int -> Maybe Int -> Bool
  -> IO (Either DomainError RecurringRule)
insertRecurringRule conn name payeeMatch cid amt cadence day mAnchor isFixed =
  case validateRecurringInputs name payeeMatch amt cadence day mAnchor of
    Left err -> pure (Left err)
    Right (validName, validPayee) -> withImmediateTransaction conn $ do
      targetOk <- isActiveCategory conn cid
      if not targetOk
        then pure (Left ArchivedTargetCategory)
        else do
          execute
            conn
            ( "INSERT INTO recurring_rules \
              \(name, payee_match, target_category_id, amount, cadence, expected_day, anchor_month, is_fixed_obligation, archived_at) \
              \VALUES (?, ?, ?, ?, ?, ?, ?, ?, NULL)"
            )
            (validName, validPayee, cid, amt, cadence, day, mAnchor, isFixed)
          rowId <- lastInsertRowId conn
          pure
            ( Right
                (unsafeReconstructRecurringRule (RecurringRuleId rowId) validName validPayee cid amt cadence day mAnchor isFixed Nothing)
            )

-- | Same validation and archived-category guard as 'insertRecurringRule',
-- then updates every mutable field. 'Right Nothing' iff @id@ doesn't
-- exist (@changes conn == 0@) — matching 'Db.Account'/'Db.Transaction''s
-- 404 pattern instead of silently doing nothing.
updateRecurringRule
  :: Connection -> RecurringRuleId -> Text -> Text -> CategoryId -> Cents -> RecurringCadence -> Int -> Maybe Int -> Bool
  -> IO (Either DomainError (Maybe RecurringRule))
updateRecurringRule conn rid name payeeMatch cid amt cadence day mAnchor isFixed =
  case validateRecurringInputs name payeeMatch amt cadence day mAnchor of
    Left err -> pure (Left err)
    Right (validName, validPayee) -> withImmediateTransaction conn $ do
      targetOk <- isActiveCategory conn cid
      if not targetOk
        then pure (Left ArchivedTargetCategory)
        else do
          execute
            conn
            ( "UPDATE recurring_rules SET \
              \name = ?, payee_match = ?, target_category_id = ?, amount = ?, \
              \cadence = ?, expected_day = ?, anchor_month = ?, is_fixed_obligation = ? \
              \WHERE id = ?"
            )
            (validName, validPayee, cid, amt, cadence, day, mAnchor, isFixed, rid)
          n <- changes conn
          if n == 0
            then pure (Right Nothing)
            else Right <$> getRecurringRule conn rid

-- | 'True' iff @cid@ names an existing, unarchived category — checked
-- via the already-loaded 'listCategories' rather than a second raw
-- query, same as 'Api.Categories''s existence checks.
isActiveCategory :: Connection -> CategoryId -> IO Bool
isActiveCategory conn cid = do
  cats <- listCategories conn
  pure (maybe False (not . isArchivedCategory) (find ((== cid) . catId) cats))

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Account.archiveAccount'.
archiveRecurringRule :: Connection -> RecurringRuleId -> IO ()
archiveRecurringRule conn rid = do
  now <- getCurrentTime
  execute conn "UPDATE recurring_rules SET archived_at = ? WHERE id = ? AND archived_at IS NULL" (now, rid)

-- | The undo for 'archiveRecurringRule' — see 'Db.Account.unarchiveAccount'.
unarchiveRecurringRule :: Connection -> RecurringRuleId -> IO ()
unarchiveRecurringRule conn rid =
  execute conn "UPDATE recurring_rules SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL" (Only rid)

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
applyFundingPlan :: Connection -> YearMonth -> FundMode -> IO Int
applyFundingPlan conn ym mode = withImmediateTransaction conn $ do
  rules <- listRecurringRules conn
  cats <- listCategories conn
  assigns <- listAssignmentsForMonth conn ym
  let plan = computeFundingPlan ym mode rules cats assigns
  forM_ (Map.toList plan) $ \(cid, reqAmt) -> setAssignment conn cid ym reqAmt
  pure (Map.size plan)

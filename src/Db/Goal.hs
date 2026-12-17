-- | Category goal repository (Track Settings Step SET-3): CRUD over
-- the 1:1 @category_goals@ table (@migrations/0011_category_goals.sql@).
module Db.Goal
  ( loadCategoryGoals
  , loadCategoryGoalsTx
  , getCategoryGoal
  , setCategoryGoal
  , deleteCategoryGoal
  ) where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Database.SQLite.Simple (FromRow (..), Only (Only), field)
import Db.Error (CorruptDatabaseRow (CorruptDatabaseRow))
import Db.Field ()
import Db.Handle (DbConn)
import qualified Db.Sql as Sql
import Db.Sql (sqlExecute, sqlQuery, sqlQuery_)
import Db.Tx (ReadTx, withWriteTxE)
import Domain.Error (DomainError)
import Domain.Goal
  ( CategoryGoal
  , GoalKind
  , goalKind
  , goalTarget
  , goalTargetMonth
  , mkCategoryGoal
  )
import Domain.Id (idKeyInt64)
import Domain.Types (CategoryId, Cents, positiveCentsToCents)

-- | Plain row shape of the @category_goals@ table, before
-- 'assembleCategoryGoal' seals @goal_kind@\/@target_cents@\/
-- @target_year@\/@target_month@ into a real 'CategoryGoal' — mirrors
-- 'Db.Recurring.RawRecurringRuleRow'.
data RawCategoryGoalRow = RawCategoryGoalRow
  { rawCategoryId  :: CategoryId
  , rawKind        :: GoalKind
  , rawTargetCents :: Cents
  , rawTargetYear  :: Maybe Int
  , rawTargetMonth :: Maybe Int
  }

instance FromRow RawCategoryGoalRow where
  fromRow = RawCategoryGoalRow <$> field <*> field <*> field <*> field <*> field

-- | Seals a 'RawCategoryGoalRow' into a real 'CategoryGoal' — the one
-- place a stored row's columns are re-validated via 'mkCategoryGoal' on
-- the way back out of storage (defense in depth, same stance as
-- 'Db.Recurring.assembleRecurringRule'). Only ever throws
-- 'Db.Error.CorruptDatabaseRow' if a row has a shape that, given
-- @migrations/0011_category_goals.sql@'s own @CHECK@ constraint,
-- should be impossible.
assembleCategoryGoal :: RawCategoryGoalRow -> IO (CategoryId, CategoryGoal)
assembleCategoryGoal raw =
  case mkCategoryGoal raw.rawKind raw.rawTargetCents raw.rawTargetYear raw.rawTargetMonth of
    Right goal -> pure (raw.rawCategoryId, goal)
    Left _ ->
      throwIO
        ( CorruptDatabaseRow
            "category_goals"
            (Just (idKeyInt64 raw.rawCategoryId))
            "row failed mkCategoryGoal re-validation"
        )

loadCategoryGoals :: DbConn -> IO (Map CategoryId CategoryGoal)
loadCategoryGoals dbConn = do
  rows <-
    sqlQuery_
      dbConn
      "SELECT category_id, goal_kind, target_cents, target_year, target_month FROM category_goals"
  Map.fromList <$> traverse assembleCategoryGoal rows

-- | Like 'loadCategoryGoals', scoped to an open 'Db.Tx.ReadTx'
-- (AUDIT-39) — for folding into a larger snapshot (e.g.
-- 'Db.Budget.loadBudgetPageSnapshotTx') without a second, separate
-- pool round-trip.
loadCategoryGoalsTx :: ReadTx -> IO (Map CategoryId CategoryGoal)
loadCategoryGoalsTx tx = do
  rows <-
    Sql.queryRead_
      tx
      "SELECT category_id, goal_kind, target_cents, target_year, target_month FROM category_goals"
  Map.fromList <$> traverse assembleCategoryGoal rows

getCategoryGoal :: DbConn -> CategoryId -> IO (Maybe CategoryGoal)
getCategoryGoal dbConn cid = do
  rows <-
    sqlQuery
      dbConn
      "SELECT category_id, goal_kind, target_cents, target_year, target_month FROM category_goals WHERE category_id = ?"
      (Only cid)
  fmap snd <$> traverse assembleCategoryGoal (listToMaybe rows)

-- | "Upsert": sets (or overwrites) @cid@'s goal, atomically (AUDIT-22
-- style) rejecting a target category that doesn't exist or is already
-- archived — never a raw @FOREIGN KEY@\/@500@, mirrors
-- 'Db.Recurring.insertRecurringRule''s own active-category guard. The
-- check and the write share one 'Db.Tx.WriteTx' (AUDIT-47-F1), so a
-- concurrent archive can never land in the gap between them.
setCategoryGoal :: DbConn -> CategoryId -> CategoryGoal -> IO (Either DomainError ())
setCategoryGoal dbConn cid goal = withWriteTxE dbConn $ \tx -> do
  Sql.requireActiveCategoryTx tx cid
  liftIO $
    Sql.executeWrite
      tx
      "INSERT INTO category_goals (category_id, goal_kind, target_cents, target_year, target_month) \
        \VALUES (?, ?, ?, ?, ?) \
        \ON CONFLICT (category_id) DO UPDATE SET \
        \goal_kind = excluded.goal_kind, target_cents = excluded.target_cents, \
        \target_year = excluded.target_year, target_month = excluded.target_month"
      (cid, goalKind goal, positiveCentsToCents (goalTarget goal), targetYear, targetMonth)
  where
    targetYear = (.year) <$> goalTargetMonth goal
    targetMonth = (.month) <$> goalTargetMonth goal

-- | A no-op if @cid@ has no goal — same idempotent-delete convention as
-- every archive\/unarchive write in this codebase.
deleteCategoryGoal :: DbConn -> CategoryId -> IO ()
deleteCategoryGoal dbConn cid = sqlExecute dbConn "DELETE FROM category_goals WHERE category_id = ?" (Only cid)

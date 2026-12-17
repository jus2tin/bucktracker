-- | Payee-rule repository (Track G Step G-2): CRUD, archive\/unarchive,
-- delete, and the atomic "Save rule for payee" upsert
-- 'Db.Import.commitImportBatch' calls at commit time.
module Db.PayeeRule
  ( listPayeeRules
  , listPayeeRulesTx
  , getPayeeRule
  , insertPayeeRule
  , archivePayeeRule
  , unarchivePayeeRule
  , deletePayeeRule
  , upsertPayeeRuleForPayee
  , upsertPayeeRuleForPayeeTx
  , insertPayeeRuleWithId
  ) where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple (FromRow (..), Only (Only), field, (:.) (..))
import Db.Account (getAccountTx)
import qualified Db.Error as DbErr
import Db.Field ()
import Db.Handle (DbConn)
import Db.Sql (archiveById, executeWrite, isActiveCategoryTx, lastInsertRowIdWrite, queryRead, queryRead_, sqlExecute, sqlQuery, sqlQuery_)
import Db.Tx (ReadTx, WriteTx, withWriteTx, withWriteTxE, writeAsRead)
import Domain.Account (isArchived)
import Domain.Error (DomainError (ArchivedTargetAccount, ArchivedTargetCategory))
import Domain.Id (idKeyInt64, mkPositiveId)
import Domain.Import.Rules
  ( PayeeMatchMode
  , PayeeRule
  , PayeeRuleAction (ActionCategory, ActionInflow, ActionTransfer)
  , PayeeRuleDraft (..)
  , mkPayeeRuleAction
  , payeeRuleActionParts
  , validatePayeeRulePattern
  )
import Domain.Internal.Reconstruct (PayeeRuleFields (..), unsafeReconstructPayeeRule)
import Domain.Types (AccountId, CategoryId, PayeeRuleId)

-- | Plain row shape of the @payee_rules@ table, before 'assemblePayeeRule'
-- seals @action_kind@\/@target_category_id@\/@target_account_id@ into
-- 'Domain.Import.Rules.PayeeRule''s sealed 'Domain.Import.Rules.PayeeRuleAction'
-- (mirrors 'Db.Recurring.RawRecurringRuleRow').
data RawPayeeRuleRow = RawPayeeRuleRow
  { rawId :: PayeeRuleId
  , rawPattern :: Text
  , rawMatchMode :: PayeeMatchMode
  , rawActionKind :: Text
  , rawTargetCategoryId :: Maybe CategoryId
  , rawTargetAccountId :: Maybe AccountId
  , rawPriority :: Int
  , rawArchivedAt :: Maybe UTCTime
  }

instance FromRow RawPayeeRuleRow where
  fromRow =
    RawPayeeRuleRow
      <$> field <*> field <*> field <*> field
      <*> field <*> field <*> field <*> field

-- | Seals a 'RawPayeeRuleRow' into a real 'Domain.Import.Rules.PayeeRule'
-- — re-validates @pattern@\/@action_kind@+targets on the way back out of
-- storage (defense in depth, mirrors 'Db.Recurring.assembleRecurringRule').
-- Only ever throws 'Db.Error.CorruptDatabaseRow' if a row has a shape
-- that, given migration @0008_payee_rules.sql@'s own @CHECK@
-- constraints, should be impossible.
assemblePayeeRule :: RawPayeeRuleRow -> IO PayeeRule
assemblePayeeRule raw = do
  pat <- requireRight "pattern" (validatePayeeRulePattern raw.rawPattern)
  action <- requireRight "action" (mkPayeeRuleAction raw.rawActionKind raw.rawTargetCategoryId raw.rawTargetAccountId)
  pure $ unsafeReconstructPayeeRule PayeeRuleFields
    { id = raw.rawId
    , rulePattern = pat
    , matchMode = raw.rawMatchMode
    , action = action
    , priority = raw.rawPriority
    , archivedAt = raw.rawArchivedAt
    }
  where
    requireRight :: Text -> Either e a -> IO a
    requireRight = DbErr.requireRight "payee_rules" (Just (idKeyInt64 raw.rawId))

-- The column list is spelled out literally at each call site (matching
-- 'Db.Recurring'\/'Db.Account'\/'Db.Category') rather than assembled via
-- a shared helper: concatenating a runtime 'Text' into a 'Query' would
-- defeat @sqlite-simple@'s compile-time literal handling for no real
-- benefit at this size.
listPayeeRules :: DbConn -> IO [PayeeRule]
listPayeeRules conn = do
  rows <-
    sqlQuery_
      conn
      "SELECT id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at \
      \FROM payee_rules ORDER BY id"
  traverse assemblePayeeRule rows

-- | Like 'listPayeeRules', but for a caller ("Api.Import") that already
-- holds an open 'Db.Tx.ReadTx' and needs this read on that exact
-- snapshot (mirrors 'Db.Recurring.listRecurringRulesTx').
listPayeeRulesTx :: ReadTx -> IO [PayeeRule]
listPayeeRulesTx tx = do
  rows <-
    queryRead_
      tx
      "SELECT id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at \
      \FROM payee_rules ORDER BY id"
  traverse assemblePayeeRule rows

getPayeeRule :: DbConn -> PayeeRuleId -> IO (Maybe PayeeRule)
getPayeeRule dbConn rid = do
  rows <-
    sqlQuery
      dbConn
      "SELECT id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at \
      \FROM payee_rules WHERE id = ?"
      (Only rid)
  traverse assemblePayeeRule (listToMaybe rows)

-- | Like 'getPayeeRule', scoped to an open 'Db.Tx.ReadTx' (AUDIT-47-F1)
-- — for 'unarchivePayeeRule''s own check, which already holds one (via
-- 'Db.Tx.writeAsRead').
getPayeeRuleTx :: ReadTx -> PayeeRuleId -> IO (Maybe PayeeRule)
getPayeeRuleTx tx rid = do
  rows <-
    queryRead
      tx
      "SELECT id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at \
      \FROM payee_rules WHERE id = ?"
      (Only rid)
  traverse assemblePayeeRule (listToMaybe rows)

-- | Rejects a target that doesn't exist, or that's already archived —
-- 'ArchivedTargetCategory' for an 'ActionCategory' target (shared with
-- 'Db.Recurring'), 'ArchivedTargetAccount' for an 'ActionTransfer' one;
-- an 'ActionInflow' has no target at all, so there is nothing to check.
-- Always runs inside the caller's own open 'Db.Tx.WriteTx' (AUDIT-47-F1).
requireActiveTarget :: WriteTx -> PayeeRuleAction -> ExceptT DomainError IO ()
requireActiveTarget tx (ActionCategory cid) = do
  ok <- liftIO (isActiveCategoryTx (writeAsRead tx) cid)
  unless ok (throwError ArchivedTargetCategory)
requireActiveTarget tx (ActionTransfer aid) = do
  macc <- liftIO (getAccountTx (writeAsRead tx) aid)
  case macc of
    Nothing -> throwError ArchivedTargetAccount
    Just acc
      | isArchived acc -> throwError ArchivedTargetAccount
      | otherwise -> pure ()
requireActiveTarget _ ActionInflow = pure ()

-- | Validates @draft@'s pattern, then (inside one 'Db.Tx.WriteTx', so
-- the target lookup and the insert see a consistent snapshot) checks
-- that its target category\/account actually exists and isn't archived
-- before the row is ever written (mirrors 'Db.Recurring.insertRecurringRule').
insertPayeeRule :: DbConn -> PayeeRuleDraft -> IO (Either DomainError PayeeRule)
insertPayeeRule conn draft =
  case validatePayeeRulePattern draft.draftPattern of
    Left err -> pure (Left err)
    Right validPattern -> withWriteTxE conn $ \tx -> do
      requireActiveTarget tx draft.action
      liftIO $ do
        let (actionKind, targetCat, targetAcc) = payeeRuleActionParts draft.action
        executeWrite
          tx
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES (?, ?, ?, ?, ?, ?, NULL)"
          (validPattern, draft.matchMode, actionKind, targetCat, targetAcc, draft.priority)
        rowId <- lastInsertRowIdWrite tx
        rid <- DbErr.requireJust "payee_rules" (Just rowId) "id" (mkPositiveId rowId)
        pure $ unsafeReconstructPayeeRule PayeeRuleFields
          { id = rid
          , rulePattern = validPattern
          , matchMode = draft.matchMode
          , action = draft.action
          , priority = draft.priority
          , archivedAt = Nothing
          }

-- | Inserts @rule@ with its own already-known id, instead of letting
-- SQLite allocate a fresh one (AUDIT-40) — the one insert site
-- 'Db.Archive.insertVerifiedLedger' shares for @payee_rules@ when
-- restoring a portable archive (Track 8 @schema-squash-v1@).
insertPayeeRuleWithId :: WriteTx -> PayeeRule -> IO ()
insertPayeeRuleWithId tx rule =
  executeWrite
    tx
    "INSERT INTO payee_rules \
      \(id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
    ((rule.id, rule.rulePattern, rule.matchMode, kindText :: Text, targetCid) :. (targetAid, rule.priority, rule.archivedAt))
  where
    (kindText, targetCid, targetAid) = payeeRuleActionParts rule.action

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Sql.archiveById'.
archivePayeeRule :: DbConn -> PayeeRuleId -> IO ()
archivePayeeRule dbConn =
  archiveById dbConn "UPDATE payee_rules SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

-- | The undo for 'archivePayeeRule', guarded the same way
-- 'Db.Recurring.unarchiveRecurringRule' guards against AUDIT-34: the
-- target's status and the write share one 'Db.Tx.WriteTx' (AUDIT-47-F1),
-- so a concurrent archive of that target can't land between the check
-- and the unarchive. A no-op ('Right ()') on an unknown rule id.
unarchivePayeeRule :: DbConn -> PayeeRuleId -> IO (Either DomainError ())
unarchivePayeeRule dbConn rid = withWriteTxE dbConn $ \tx -> do
  maybeRule <- liftIO (getPayeeRuleTx (writeAsRead tx) rid)
  case maybeRule of
    Nothing -> pure ()
    Just rule -> do
      requireActiveTarget tx rule.action
      liftIO
        ( executeWrite
            tx
            "UPDATE payee_rules SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL"
            (Only rid)
        )

-- | A hard delete (unlike archive\/unarchive): a payee rule carries no
-- history worth keeping around once the user asks to remove it
-- entirely (mirrors 'Db.Forecast''s own @DELETE FROM@ helpers) — a
-- single statement needs no transaction of its own.
deletePayeeRule :: DbConn -> PayeeRuleId -> IO ()
deletePayeeRule dbConn rid = sqlExecute dbConn "DELETE FROM payee_rules WHERE id = ?" (Only rid)

-- | The atomic half of @POST \/import\/commit@'s optional per-row "Save
-- rule for payee" checkbox (§3.2): looks up an existing
-- 'Domain.Import.Rules.MatchExact' rule whose pattern matches @payee@
-- case-insensitively and, if found, updates its action and un-archives
-- it; otherwise inserts a fresh one at the default priority (@100@,
-- matching migration @0008_payee_rules.sql@'s own column default).
--
-- Takes the caller's already-open 'Db.Tx.WriteTx' (AUDIT-47-F1) rather
-- than opening its own transaction: 'Db.Import.commitImportBatch' is
-- already inside one 'Db.Tx.withWriteTxE' (AUDIT-10), and SQLite
-- refuses a nested @BEGIN@. Never fails the surrounding commit: a payee
-- whose pattern doesn't validate (migration 0008's own 120-character
-- cap — narrower than 'Domain.Validation.validatePayee''s own 160) is
-- silently skipped rather than aborting an otherwise-valid import over
-- a convenience feature.
-- | Like 'upsertPayeeRuleForPayeeTx', opening its own 'Db.Tx.WriteTx'
-- (AUDIT-47-F1) — for a caller ("test\/Db\/PayeeRuleSpec.hs") that only
-- has a bare 'DbConn' and isn't already inside
-- 'Db.Import.commitImportBatch''s own open transaction.
upsertPayeeRuleForPayee :: DbConn -> Text -> PayeeRuleAction -> IO ()
upsertPayeeRuleForPayee conn payee action = withWriteTx conn $ \tx -> upsertPayeeRuleForPayeeTx tx payee action

upsertPayeeRuleForPayeeTx :: WriteTx -> Text -> PayeeRuleAction -> IO ()
upsertPayeeRuleForPayeeTx tx payee action = case validatePayeeRulePattern payee of
  Left _ -> pure ()
  Right pat -> do
    existing <-
      queryRead
        (writeAsRead tx)
        "SELECT id FROM payee_rules WHERE match_mode = 'exact' AND pattern = ? COLLATE NOCASE ORDER BY id"
        (Only pat) ::
        IO [Only PayeeRuleId]
    case existing of
      (Only rid : _) ->
        executeWrite
          tx
          "UPDATE payee_rules SET action_kind = ?, target_category_id = ?, target_account_id = ?, archived_at = NULL WHERE id = ?"
          (actionKind, targetCat, targetAcc, rid)
      [] ->
        executeWrite
          tx
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES (?, 'exact', ?, ?, ?, 100, NULL)"
          (pat, actionKind, targetCat, targetAcc)
    where
      (actionKind, targetCat, targetAcc) = payeeRuleActionParts action

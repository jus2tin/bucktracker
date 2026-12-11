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
  , upsertPayeeRuleForPayeeTx
  , insertPayeeRuleWithId
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (unless)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.SQLite.Simple
  ( Connection
  , FromRow (..)
  , Only (Only)
  , execute
  , field
  , lastInsertRowId
  , query
  , query_
  , (:.) (..)
  )
import Db.Account (getAccount)
import Db.Field ()
import Db.Handle (DbConn, unwrapDbConn, wrapDbConn)
import Db.Sql (archiveById, isActiveCategory)
import Db.Tx (ReadTx, WriteTx, readTxConn, withImmediateTransactionE, writeTxConn)
import Domain.Account (isArchived)
import Domain.Error (DomainError (ArchivedTargetAccount, ArchivedTargetCategory))
import Domain.Import.Rules
  ( PayeeMatchMode
  , PayeeRule
  , PayeeRuleAction (ActionCategory, ActionInflow, ActionTransfer)
  , PayeeRuleDraft (..)
  , PayeeRuleFields (..)
  , mkPayeeRuleAction
  , payeeRuleActionParts
  , unsafeReconstructPayeeRule
  , validatePayeeRulePattern
  )
import Domain.Types (AccountId, CategoryId, PayeeRuleId (PayeeRuleId))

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

-- | Only ever thrown if a row has a shape that, given migration
-- @0008_payee_rules.sql@'s own @CHECK@ constraints, should be impossible
-- — see 'Db.Recurring.CorruptRecurringRuleRow' for the same reasoning.
newtype CorruptPayeeRuleRow = CorruptPayeeRuleRow Text deriving stock (Show)
instance Exception CorruptPayeeRuleRow

-- | Seals a 'RawPayeeRuleRow' into a real 'Domain.Import.Rules.PayeeRule'
-- — re-validates @pattern@\/@action_kind@+targets on the way back out of
-- storage (defense in depth, mirrors 'Db.Recurring.assembleRecurringRule').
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
    requireRight label = either (\_ -> throwIO (CorruptPayeeRuleRow label)) pure

-- The column list is spelled out literally at each call site (matching
-- 'Db.Recurring'\/'Db.Account'\/'Db.Category') rather than assembled via
-- a shared helper: concatenating a runtime 'Text' into a 'Query' would
-- defeat @sqlite-simple@'s compile-time literal handling for no real
-- benefit at this size.
listPayeeRules :: DbConn -> IO [PayeeRule]
listPayeeRules dbConn = listPayeeRulesConn (unwrapDbConn dbConn)

-- | Like 'listPayeeRules', but for a caller ("Api.Import") that already
-- holds an open 'Db.Tx.ReadTx' and needs this read on that exact
-- snapshot (mirrors 'Db.Recurring.listRecurringRulesTx').
listPayeeRulesTx :: ReadTx -> IO [PayeeRule]
listPayeeRulesTx tx = listPayeeRulesConn (readTxConn tx)

listPayeeRulesConn :: Connection -> IO [PayeeRule]
listPayeeRulesConn conn = do
  rows <-
    query_
      conn
      "SELECT id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at \
      \FROM payee_rules ORDER BY id"
  traverse assemblePayeeRule rows

getPayeeRule :: DbConn -> PayeeRuleId -> IO (Maybe PayeeRule)
getPayeeRule dbConn rid = do
  rows <-
    query
      (unwrapDbConn dbConn)
      "SELECT id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at \
      \FROM payee_rules WHERE id = ?"
      (Only rid)
  traverse assemblePayeeRule (listToMaybe rows)

-- | Rejects a target that doesn't exist, or that's already archived —
-- 'ArchivedTargetCategory' for an 'ActionCategory' target (shared with
-- 'Db.Recurring'), 'ArchivedTargetAccount' for an 'ActionTransfer' one;
-- an 'ActionInflow' has no target at all, so there is nothing to check.
-- Always runs inside the caller's own open write transaction.
requireActiveTarget :: Connection -> PayeeRuleAction -> ExceptT DomainError IO ()
requireActiveTarget conn (ActionCategory cid) = do
  ok <- liftIO (isActiveCategory conn cid)
  unless ok (throwError ArchivedTargetCategory)
requireActiveTarget conn (ActionTransfer aid) = do
  macc <- liftIO (getAccount (wrapDbConn conn) aid)
  case macc of
    Nothing -> throwError ArchivedTargetAccount
    Just acc
      | isArchived acc -> throwError ArchivedTargetAccount
      | otherwise -> pure ()
requireActiveTarget _ ActionInflow = pure ()

-- | Validates @draft@'s pattern, then (inside one 'withImmediateTransactionE',
-- so the target lookup and the insert see a consistent snapshot) checks
-- that its target category\/account actually exists and isn't archived
-- before the row is ever written (mirrors 'Db.Recurring.insertRecurringRule').
insertPayeeRule :: DbConn -> PayeeRuleDraft -> IO (Either DomainError PayeeRule)
insertPayeeRule dbConn draft =
  case validatePayeeRulePattern draft.draftPattern of
    Left err -> pure (Left err)
    Right validPattern -> withImmediateTransactionE (unwrapDbConn dbConn) $ do
      requireActiveTarget (unwrapDbConn dbConn) draft.action
      liftIO $ do
        let conn = unwrapDbConn dbConn
            (actionKind, targetCat, targetAcc) = payeeRuleActionParts draft.action
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES (?, ?, ?, ?, ?, ?, NULL)"
          (validPattern, draft.matchMode, actionKind, targetCat, targetAcc, draft.priority)
        rowId <- lastInsertRowId conn
        pure $ unsafeReconstructPayeeRule PayeeRuleFields
          { id = PayeeRuleId rowId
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
  execute
    (writeTxConn tx)
    "INSERT INTO payee_rules \
      \(id, pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
      \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
    ((rule.id, rule.rulePattern, rule.matchMode, kindText :: Text, targetCid) :. (targetAid, rule.priority, rule.archivedAt))
  where
    (kindText, targetCid, targetAid) = payeeRuleActionParts rule.action

-- | Idempotent (@AND archived_at IS NULL@) — see 'Db.Sql.archiveById'.
archivePayeeRule :: DbConn -> PayeeRuleId -> IO ()
archivePayeeRule dbConn =
  archiveById (unwrapDbConn dbConn) "UPDATE payee_rules SET archived_at = ? WHERE id = ? AND archived_at IS NULL"

-- | The undo for 'archivePayeeRule', guarded the same way
-- 'Db.Recurring.unarchiveRecurringRule' guards against AUDIT-34: the
-- target's status and the write share one 'withImmediateTransactionE',
-- so a concurrent archive of that target can't land between the check
-- and the unarchive. A no-op ('Right ()') on an unknown rule id.
unarchivePayeeRule :: DbConn -> PayeeRuleId -> IO (Either DomainError ())
unarchivePayeeRule dbConn rid = withImmediateTransactionE (unwrapDbConn dbConn) $ do
  maybeRule <- liftIO (getPayeeRule dbConn rid)
  case maybeRule of
    Nothing -> pure ()
    Just rule -> do
      requireActiveTarget (unwrapDbConn dbConn) rule.action
      liftIO
        ( execute
            (unwrapDbConn dbConn)
            "UPDATE payee_rules SET archived_at = NULL WHERE id = ? AND archived_at IS NOT NULL"
            (Only rid)
        )

-- | A hard delete (unlike archive\/unarchive): a payee rule carries no
-- history worth keeping around once the user asks to remove it
-- entirely (mirrors 'Db.Forecast''s own @DELETE FROM@ helpers) — a
-- single statement needs no transaction of its own.
deletePayeeRule :: DbConn -> PayeeRuleId -> IO ()
deletePayeeRule dbConn rid = execute (unwrapDbConn dbConn) "DELETE FROM payee_rules WHERE id = ?" (Only rid)

-- | The atomic half of @POST \/import\/commit@'s optional per-row "Save
-- rule for payee" checkbox (§3.2): looks up an existing
-- 'Domain.Import.Rules.MatchExact' rule whose pattern matches @payee@
-- case-insensitively and, if found, updates its action and un-archives
-- it; otherwise inserts a fresh one at the default priority (@100@,
-- matching migration @0008_payee_rules.sql@'s own column default).
--
-- Runs on an already-open 'Connection' rather than opening its own
-- transaction: 'Db.Import.commitImportBatch' is already inside one
-- 'Db.Tx.withWriteTxE' (AUDIT-10), and SQLite refuses a nested @BEGIN@.
-- Never fails the surrounding commit: a payee whose pattern doesn't
-- validate (migration 0008's own 120-character cap — narrower than
-- 'Domain.Validation.validatePayee''s own 160) is silently skipped
-- rather than aborting an otherwise-valid import over a convenience
-- feature.
upsertPayeeRuleForPayeeTx :: Connection -> Text -> PayeeRuleAction -> IO ()
upsertPayeeRuleForPayeeTx conn payee action = case validatePayeeRulePattern payee of
  Left _ -> pure ()
  Right pat -> do
    existing <-
      query
        conn
        "SELECT id FROM payee_rules WHERE match_mode = 'exact' AND pattern = ? COLLATE NOCASE ORDER BY id"
        (Only pat) ::
        IO [Only PayeeRuleId]
    case existing of
      (Only rid : _) ->
        execute
          conn
          "UPDATE payee_rules SET action_kind = ?, target_category_id = ?, target_account_id = ?, archived_at = NULL WHERE id = ?"
          (actionKind, targetCat, targetAcc, rid)
      [] ->
        execute
          conn
          "INSERT INTO payee_rules (pattern, match_mode, action_kind, target_category_id, target_account_id, priority, archived_at) \
          \VALUES (?, 'exact', ?, ?, ?, 100, NULL)"
          (pat, actionKind, targetCat, targetAcc)
    where
      (actionKind, targetCat, targetAcc) = payeeRuleActionParts action

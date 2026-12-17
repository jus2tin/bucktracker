-- | Outbound-webhook repository (Track 9 Step API-3, §4): registration
-- CRUD for @\/settings\/webhooks@, plus the one lookup
-- "Infra.Webhook"'s delivery worker uses to find who's subscribed to a
-- just-raised event.
module Db.Webhook
  ( listWebhooks
  , listWebhooksTx
  , listEnabledWebhooksForEvent
  , insertWebhook
  , setWebhookEnabled
  , toggleWebhookEnabled
  , deleteWebhook
  , loadSettingsPageSnapshot
  , loadSettingsPageSnapshotTx
  ) where

import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import Database.SQLite.Simple (FromRow (..), Only (Only), Query, field)
import Control.Monad.IO.Class (liftIO)

import qualified Db.ApiToken as ApiToken
import qualified Db.Error as DbErr
import Db.Field ()
import Db.Handle (DbConn)
import Db.Sql (queryRead_, sqlExecute, sqlLastInsertRowId, sqlQuery_)
import qualified Db.Transaction as Transaction
import Db.Tx (ReadTx, withReadTx, withWriteTxE, writeTxConn)
import Domain.Account (Account)
import Domain.ApiToken (ApiToken)
import Domain.Error (DomainError)
import Domain.Id (WebhookId (WebhookId), idKeyInt64)
import Domain.Settings (UserSettings)
import Domain.Transaction (Transaction)
import Domain.Validation (nonEmptyName)
import Domain.Webhook
  ( Webhook
  , WebhookEventType
  , WebhookFields (..)
  , unsafeReconstructWebhook
  , validateWebhookEventTypes
  , validateWebhookSecretHex
  , validateWebhookUrl
  , webhookEventTypesFromText
  , webhookEventTypesToText
  )

-- | The plain row shape of @webhooks@, before 'assembleWebhook' seals
-- @event_types@'s own comma-joined text back into a
-- @Set WebhookEventType@ — mirrors 'Db.ApiToken.RawApiTokenRow'.
data RawWebhookRow = RawWebhookRow
  { rawId         :: WebhookId
  , rawName       :: Text
  , rawTargetUrl  :: Text
  , rawSecretHex  :: Text
  , rawEventTypes :: Text
  , rawIsEnabled  :: Bool
  , rawCreatedAt  :: UTCTime
  }

instance FromRow RawWebhookRow where
  fromRow = RawWebhookRow <$> field <*> field <*> field <*> field <*> field <*> field <*> field

-- | Seals a 'RawWebhookRow' into a real 'Webhook' — only ever throws
-- 'Db.Error.CorruptDatabaseRow' if @event_types@ contains a segment
-- 'Domain.Webhook.webhookEventTypesFromText' doesn't recognize
-- (AUDIT-45: this used to silently drop it).
assembleWebhook :: RawWebhookRow -> IO Webhook
assembleWebhook raw = do
  eventTypes <- DbErr.requireRight "webhooks" (Just (idKeyInt64 raw.rawId)) "event_types" (webhookEventTypesFromText raw.rawEventTypes)
  pure $
    unsafeReconstructWebhook
      WebhookFields
        { id = raw.rawId
        , name = raw.rawName
        , targetUrl = raw.rawTargetUrl
        , secretHex = raw.rawSecretHex
        , eventTypes = eventTypes
        , isEnabled = raw.rawIsEnabled
        , createdAt = raw.rawCreatedAt
        }

webhookSelectColumns :: Query
webhookSelectColumns = "SELECT id, name, target_url, secret_hex, event_types, is_enabled, created_at FROM webhooks"

-- | Every registered webhook, newest-id-last — backs the
-- @\/settings\/webhooks@ list.
listWebhooks :: DbConn -> IO [Webhook]
listWebhooks dbConn = do
  rows <- sqlQuery_ dbConn (webhookSelectColumns <> " ORDER BY id")
  traverse assembleWebhook rows

-- | Like 'listWebhooks', scoped to an open 'Db.Tx.ReadTx' (AUDIT-47) —
-- for a handler ("Api.Settings") that must fold this together with its
-- own further reads into one consistent snapshot.
listWebhooksTx :: ReadTx -> IO [Webhook]
listWebhooksTx tx = do
  rows <- queryRead_ tx (webhookSelectColumns <> " ORDER BY id")
  traverse assembleWebhook rows

-- | @GET \/settings@'s own combined snapshot (AUDIT-47): the accounts\/
-- transactions strip data, every API token and every webhook, read
-- inside one 'Db.Tx.ReadTx' instead of three separate, unsynchronized
-- ones. Lives here (rather than in "Db.ApiToken" or "Db.Transaction")
-- because this is the only one of the three not already depended on by
-- either of the other two, and "Api.*" itself must never import
-- "Db.Tx" directly (Storage Decoupling Level 1).
loadSettingsPageSnapshot :: DbConn -> IO ((UserSettings, [Account], [Transaction]), [ApiToken], [Webhook])
loadSettingsPageSnapshot conn = withReadTx conn loadSettingsPageSnapshotTx

-- | Like 'loadSettingsPageSnapshot', scoped to an open 'Db.Tx.ReadTx'.
loadSettingsPageSnapshotTx :: ReadTx -> IO ((UserSettings, [Account], [Transaction]), [ApiToken], [Webhook])
loadSettingsPageSnapshotTx tx =
  (,,) <$> Transaction.loadAccountsSnapshotTx tx <*> ApiToken.listApiTokensTx tx <*> listWebhooksTx tx

-- | Every *enabled* webhook subscribed to @eventType@ — the one lookup
-- "Infra.Webhook"'s delivery worker makes for each dequeued
-- 'Domain.Webhook.WebhookEvent'. Filters @event_types@'s membership in
-- Haskell (the column is a comma-joined 'Text', not a normalized
-- junction table) — the @webhooks@ table is never more than a handful
-- of rows, so there's no SQL-side filter worth writing.
listEnabledWebhooksForEvent :: DbConn -> WebhookEventType -> IO [Webhook]
listEnabledWebhooksForEvent dbConn eventType = do
  rows <- sqlQuery_ dbConn (webhookSelectColumns <> " WHERE is_enabled = 1 ORDER BY id")
  filter (\w -> eventType `Set.member` w.eventTypes) <$> traverse assembleWebhook rows

-- | Validates @name@ (migration @0002@'s own @<= 80@-char
-- 'Domain.Validation.nonEmptyName' bound), @targetUrl@ (the SSRF gate,
-- 'Domain.Webhook.validateWebhookUrl'), @eventTypes@ (must subscribe to
-- at least one event), and @secretHex@ (defense in depth — every
-- caller already generates a well-formed 64-hex-char secret) — then
-- inserts, all inside one 'withWriteTxE', so a concurrent reader never
-- observes a half-written row.
insertWebhook :: DbConn -> Text -> Text -> Set WebhookEventType -> Text -> IO (Either DomainError Webhook)
insertWebhook dbConn rawNm rawUrl rawEventTypes rawSecret =
  case validated of
    Left err -> pure (Left err)
    Right (validName, validUrl, validEventTypes, validSecret) ->
      withWriteTxE dbConn $ \tx -> liftIO $ do
        now <- getCurrentTime
        let conn = writeTxConn tx
        sqlExecute
          conn
          "INSERT INTO webhooks (name, target_url, secret_hex, event_types, is_enabled, created_at) \
          \VALUES (?, ?, ?, ?, 1, ?)"
          (validName, validUrl, validSecret, webhookEventTypesToText validEventTypes, now)
        rowId <- sqlLastInsertRowId conn
        pure
          ( unsafeReconstructWebhook
              WebhookFields
                { id = WebhookId rowId
                , name = validName
                , targetUrl = validUrl
                , secretHex = validSecret
                , eventTypes = validEventTypes
                , isEnabled = True
                , createdAt = now
                }
          )
  where
    validated = do
      validName <- nonEmptyName "Webhook name" rawNm
      validUrl <- validateWebhookUrl rawUrl
      validEventTypes <- validateWebhookEventTypes rawEventTypes
      validSecret <- validateWebhookSecretHex rawSecret
      pure (validName, validUrl, validEventTypes, validSecret)

-- | Sets @is_enabled@ to an explicit value — used by anything that
-- already knows which state it wants (e.g. a restore).
setWebhookEnabled :: DbConn -> WebhookId -> Bool -> IO ()
setWebhookEnabled dbConn wid enabled =
  sqlExecute dbConn "UPDATE webhooks SET is_enabled = ? WHERE id = ?" (enabled, wid)

-- | Flips @is_enabled@ atomically, in SQL, without reading the current
-- value first — the @\/settings\/webhooks\/:id\/toggle@ action
-- (AUDIT-45: this used to be a read-then-write — list every webhook,
-- find this one, then 'setWebhookEnabled' its negated value — two
-- separate, unlocked pool round-trips a concurrent toggle could race
-- between).
toggleWebhookEnabled :: DbConn -> WebhookId -> IO ()
toggleWebhookEnabled dbConn wid =
  sqlExecute dbConn "UPDATE webhooks SET is_enabled = 1 - is_enabled WHERE id = ?" (Only wid)

-- | Unlike 'Db.ApiToken.revokeApiToken' (soft-revoke, kept for audit),
-- a webhook registration carries no history worth keeping once removed
-- — the @\/settings\/webhooks\/:id\/delete@ action deletes the row
-- outright.
deleteWebhook :: DbConn -> WebhookId -> IO ()
deleteWebhook dbConn wid =
  sqlExecute dbConn "DELETE FROM webhooks WHERE id = ?" (Only wid)

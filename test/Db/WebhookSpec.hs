-- | Track 9 Step API-3's @webhooks@ repository (§4): insert\/list CRUD,
-- event-type filtering, and the enable\/disable toggle.
module Db.WebhookSpec (spec) where

import Control.Exception (try)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Only (Only), execute)
import Test.Hspec

import Db.ApiToken (listApiTokens)
import Db.Error (CorruptDatabaseRow (..))
import Db.Handle (wrapDbConn)
import Db.Setup (expectRight, withTestDb, withTestDbConn)
import Db.Webhook (deleteWebhook, insertWebhook, listEnabledWebhooksForEvent, listWebhooks, setWebhookEnabled)
import Domain.ApiToken (ApiToken)
import Domain.Webhook (Webhook, WebhookEventType (EventCategoryOverspent, EventInflowReceived))

-- | 64 lowercase hex characters — satisfies 'Domain.Webhook.validateWebhookSecretHex'
-- and migration @0002_api_tokens_and_webhooks.sql@'s own
-- @CHECK (length(secret_hex) = 64)@.
validSecret :: Text
validSecret = Text.replicate 64 "a"

-- | AUDIT-46 item 4 (AUDIT-45-F3's own leftover): neither
-- @api_tokens.scopes@ nor @webhooks.event_types@ carries a SQL @CHECK@
-- restricting its *content* (only non-emptiness) — unlike
-- "Db.CategorySpec"'s\/"Db.AccountSpec"'s own coupled-field @CHECK@s,
-- a segment 'Domain.ApiToken.scopesFromText'\/'Domain.Webhook.webhookEventTypesFromText'
-- doesn't recognize reaches 'Db.ApiToken.assembleApiToken'\/'Db.Webhook.assembleWebhook'
-- through the real migrated schema with nothing to bypass — so these
-- two use 'Db.Setup.withTestDb' (a raw connection) to write the bad
-- value directly, as 'Db.Settings.updateUserSettings'\/application
-- code never would, rather than needing an ad-hoc replacement table.
corruptTokenAndWebhookSpec :: Spec
corruptTokenAndWebhookSpec =
  describe "assembleApiToken / assembleWebhook (an unrecognized comma-joined segment)" $ do
    it "throws CorruptDatabaseRow { table = \"api_tokens\" } on an unrecognized scopes segment" $
      withTestDb $ \conn -> do
        execute
          conn
          "INSERT INTO api_tokens (id, name, token_sha256, scopes, created_at) VALUES (1, 'Bad Token', ?, 'not_a_real_scope', '2026-01-01T00:00:00Z')"
          (Only (Text.replicate 64 "b"))
        result <- try (listApiTokens (wrapDbConn conn)) :: IO (Either CorruptDatabaseRow [ApiToken])
        result `shouldSatisfy` isLeftCorruptOn "api_tokens"

    it "throws CorruptDatabaseRow { table = \"webhooks\" } on an unrecognized event_types segment" $
      withTestDb $ \conn -> do
        execute
          conn
          "INSERT INTO webhooks (id, name, target_url, secret_hex, event_types, created_at) VALUES (1, 'Bad Hook', 'https://example.com/hook', ?, 'not_a_real_event', '2026-01-01T00:00:00Z')"
          (Only validSecret)
        result <- try (listWebhooks (wrapDbConn conn)) :: IO (Either CorruptDatabaseRow [Webhook])
        result `shouldSatisfy` isLeftCorruptOn "webhooks"
  where
    isLeftCorruptOn expectedTable (Left err) = err.table == expectedTable
    isLeftCorruptOn _ (Right _)              = False

spec :: Spec
spec = do
  corruptTokenAndWebhookSpec
  webhookCrudSpec

webhookCrudSpec :: Spec
webhookCrudSpec = around withTestDbConn $
  describe "Db.Webhook" $ do
    describe "insertWebhook / listWebhooks" $ do
      it "round-trips a valid webhook, enabled by default" $ \conn -> do
        hook <-
          insertWebhook conn "Budget alerts" "https://example.com/hook" (Set.fromList [EventCategoryOverspent]) validSecret
            >>= expectRight
        hook.name `shouldBe` "Budget alerts"
        hook.targetUrl `shouldBe` "https://example.com/hook"
        hook.eventTypes `shouldBe` Set.fromList [EventCategoryOverspent]
        hook.isEnabled `shouldBe` True
        all' <- listWebhooks conn
        all' `shouldBe` [hook]

      it "rejects a blank name before ever touching the database" $ \conn -> do
        result <- insertWebhook conn "   " "https://example.com/hook" (Set.fromList [EventCategoryOverspent]) validSecret
        case result of
          Left _ -> pure ()
          Right _ -> expectationFailure "expected a blank name to be rejected"
        all' <- listWebhooks conn
        all' `shouldBe` []

      it "rejects a non-loopback http:// target URL (SSRF gate)" $ \conn -> do
        result <- insertWebhook conn "Bad" "http://example.com/hook" (Set.fromList [EventCategoryOverspent]) validSecret
        case result of
          Left _ -> pure ()
          Right _ -> expectationFailure "expected a non-loopback http:// URL to be rejected"

      it "rejects an empty event-type set" $ \conn -> do
        result <- insertWebhook conn "Empty" "https://example.com/hook" Set.empty validSecret
        case result of
          Left _ -> pure ()
          Right _ -> expectationFailure "expected an empty event-type set to be rejected"

      it "rejects a secret that isn't exactly 64 hex characters" $ \conn -> do
        result <- insertWebhook conn "Short secret" "https://example.com/hook" (Set.fromList [EventCategoryOverspent]) "abc"
        case result of
          Left _ -> pure ()
          Right _ -> expectationFailure "expected a non-64-hex secret to be rejected"

    describe "listEnabledWebhooksForEvent" $
      it "returns only enabled webhooks subscribed to the given event type" $ \conn -> do
        overspentHook <- insertWebhook conn "Overspent" "https://example.com/a" (Set.fromList [EventCategoryOverspent]) validSecret >>= expectRight
        _inflowHook <- insertWebhook conn "Inflow" "https://example.com/b" (Set.fromList [EventInflowReceived]) validSecret >>= expectRight
        bothHook <- insertWebhook conn "Both" "https://example.com/c" (Set.fromList [EventCategoryOverspent, EventInflowReceived]) validSecret >>= expectRight
        setWebhookEnabled conn overspentHook.id False

        subscribed <- listEnabledWebhooksForEvent conn EventCategoryOverspent
        subscribed `shouldBe` [bothHook]

    describe "setWebhookEnabled" $
      it "flips is_enabled and is idempotent" $ \conn -> do
        hook <- insertWebhook conn "Toggle me" "https://example.com/hook" (Set.fromList [EventCategoryOverspent]) validSecret >>= expectRight
        setWebhookEnabled conn hook.id False
        [afterDisable] <- listWebhooks conn
        afterDisable.isEnabled `shouldBe` False
        setWebhookEnabled conn hook.id False
        [stillDisabled] <- listWebhooks conn
        stillDisabled.isEnabled `shouldBe` False
        setWebhookEnabled conn hook.id True
        [afterEnable] <- listWebhooks conn
        afterEnable.isEnabled `shouldBe` True

    describe "deleteWebhook" $
      it "removes the row outright" $ \conn -> do
        hook <- insertWebhook conn "Delete me" "https://example.com/hook" (Set.fromList [EventCategoryOverspent]) validSecret >>= expectRight
        deleteWebhook conn hook.id
        all' <- listWebhooks conn
        all' `shouldBe` []

-- | Track 9 Step API-3 (@docs\/phases\/track-api-json-plugins-spec.md@
-- §4): 'signWebhookPayload' against a known RFC 4231 HMAC-SHA256
-- vector, 'validateWebhookUrl''s SSRF gate (positive\/negative cases),
-- and 'webhookEventPayload''s exact JSON shape for every
-- 'WebhookEvent' constructor.
module Domain.WebhookSpec (spec) where

import qualified Data.Aeson as Aeson
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (fromGregorian)
import Test.Hspec

import Domain.Codec (TextEnum (textEnumToText))
import Domain.Error (DomainError (InvalidWebhookUrl))
import Domain.Types (AccountId (AccountId), CategoryId (CategoryId), YearMonth, cents, mkYearMonth)
import Domain.Webhook
  ( WebhookEvent (CategoryOverspentEvent, EnvelopeLowEvent, ImportSyncCompletedEvent, InflowReceivedEvent)
  , signWebhookPayload
  , validateWebhookUrl
  , webhookEventPayload
  , webhookEventType
  )

unsafeFromRight :: Show e => Either e a -> a
unsafeFromRight = either (error . show) id

january2026 :: YearMonth
january2026 = unsafeFromRight (mkYearMonth 2026 1)

spec :: Spec
spec = do
  describe "signWebhookPayload (RFC 4231 Test Case 2)" $
    it "matches a known HMAC-SHA256 vector" $
      signWebhookPayload "Jefe" "what do ya want for nothing?"
        `shouldBe` "sha256=5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"

  describe "validateWebhookUrl (§4's SSRF gate)" $ do
    it "accepts https://" $
      validateWebhookUrl "https://example.com/webhook" `shouldBe` Right "https://example.com/webhook"

    it "accepts loopback http://127.0.0.1 with no port" $
      validateWebhookUrl "http://127.0.0.1/webhook" `shouldBe` Right "http://127.0.0.1/webhook"

    it "accepts loopback http://127.0.0.1 with an explicit port" $
      validateWebhookUrl "http://127.0.0.1:8080/webhook" `shouldBe` Right "http://127.0.0.1:8080/webhook"

    it "accepts loopback http://localhost with no port" $
      validateWebhookUrl "http://localhost/webhook" `shouldBe` Right "http://localhost/webhook"

    it "accepts loopback http://localhost with an explicit port" $
      validateWebhookUrl "http://localhost:3000/webhook" `shouldBe` Right "http://localhost:3000/webhook"

    it "rejects a non-loopback http:// host" $
      validateWebhookUrl "http://example.com/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects the cloud-metadata SSRF address" $
      validateWebhookUrl "http://169.254.169.254/latest/meta-data" `shouldBe` Left InvalidWebhookUrl

    it "rejects a lookalike host that merely starts with the loopback prefix" $
      validateWebhookUrl "http://127.0.0.1.evil.example/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects a non-http(s) scheme" $
      validateWebhookUrl "javascript:alert(1)" `shouldBe` Left InvalidWebhookUrl

    it "rejects file://" $
      validateWebhookUrl "file:///etc/passwd" `shouldBe` Left InvalidWebhookUrl

    it "rejects a blank URL" $
      validateWebhookUrl "   " `shouldBe` Left InvalidWebhookUrl

    it "rejects a URL containing a control character in the middle (Text.strip only trims the ends)" $
      validateWebhookUrl "https://example.com/\x01/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects an empty https:// host (API3-03)" $
      validateWebhookUrl "https:///etc/passwd" `shouldBe` Left InvalidWebhookUrl

    it "rejects embedded whitespace inside an otherwise valid URL (API3-03)" $
      validateWebhookUrl "https://example.com/has space" `shouldBe` Left InvalidWebhookUrl

    it "rejects userinfo ('@') credentials in the authority (API3-03)" $
      validateWebhookUrl "https://user:pass@example.com/hook" `shouldBe` Left InvalidWebhookUrl

    it "rejects a URL over 500 characters" $
      validateWebhookUrl ("https://example.com/" <> Text.replicate 500 "a") `shouldBe` Left InvalidWebhookUrl

  describe "webhookEventType" $ do
    it "maps CategoryOverspentEvent to EventCategoryOverspent" $
      textEnumToText (webhookEventType (CategoryOverspentEvent january2026 (CategoryId 1) "Groceries" (cents 1000) (cents 500)))
        `shouldBe` "budget.category_overspent"

    it "maps InflowReceivedEvent to EventInflowReceived" $
      textEnumToText (webhookEventType (InflowReceivedEvent (fromGregorian 2026 1 15) (AccountId 1) (cents 1000) (cents 500)))
        `shouldBe` "ledger.inflow_received"

  describe "webhookEventPayload" $ do
    it "serializes CategoryOverspentEvent with exactly §4's fields" $
      webhookEventPayload (CategoryOverspentEvent january2026 (CategoryId 7) "Groceries" (cents 1234) (cents 5678))
        `shouldBe` Aeson.object
          [ "month" Aeson..= ("2026-01" :: Text)
          , "categoryId" Aeson..= (7 :: Int)
          , "categoryName" Aeson..= ("Groceries" :: Text)
          , "shortfallCents" Aeson..= (1234 :: Int)
          , "readyToAssignCents" Aeson..= (5678 :: Int)
          ]

    it "serializes EnvelopeLowEvent with exactly §4's fields" $
      webhookEventPayload (EnvelopeLowEvent january2026 (CategoryId 3) "Rent" (cents 100) (cents 2000))
        `shouldBe` Aeson.object
          [ "month" Aeson..= ("2026-01" :: Text)
          , "categoryId" Aeson..= (3 :: Int)
          , "categoryName" Aeson..= ("Rent" :: Text)
          , "availableCents" Aeson..= (100 :: Int)
          , "thresholdCents" Aeson..= (2000 :: Int)
          ]

    it "serializes InflowReceivedEvent with exactly §4's fields" $
      webhookEventPayload (InflowReceivedEvent (fromGregorian 2026 1 15) (AccountId 2) (cents 9999) (cents 1111))
        `shouldBe` Aeson.object
          [ "date" Aeson..= ("2026-01-15" :: Text)
          , "accountId" Aeson..= (2 :: Int)
          , "amountCents" Aeson..= (9999 :: Int)
          , "readyToAssignCents" Aeson..= (1111 :: Int)
          ]

    it "serializes ImportSyncCompletedEvent with exactly §4's fields" $
      webhookEventPayload (ImportSyncCompletedEvent (AccountId 5) 12 3)
        `shouldBe` Aeson.object
          [ "accountId" Aeson..= (5 :: Int)
          , "importedCount" Aeson..= (12 :: Int)
          , "skippedCount" Aeson..= (3 :: Int)
          ]

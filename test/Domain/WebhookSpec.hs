-- | Track 9 Step API-3 (@docs\/phases\/track-api-json-plugins-spec.md@
-- §4): 'signWebhookPayload' against a known RFC 4231 HMAC-SHA256
-- vector, 'validateWebhookUrl'’s SSRF gate (positive\/negative cases),
-- and 'webhookEventPayload'’s exact JSON shape for every
-- 'WebhookEvent' constructor.
module Domain.WebhookSpec (spec) where

import Data.Either (fromRight)
import qualified Data.Aeson as Aeson
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (fromGregorian)
import Test.Hspec

import Domain.Codec (TextEnum (textEnumToText))
import Domain.Gen (testId)
import Domain.Error (DomainError (InvalidWebhookUrl))
import Domain.Types (YearMonth, cents, mkYearMonth)
import Domain.Webhook
  ( WebhookEvent (CategoryOverspentEvent, EnvelopeLowEvent, ImportSyncCompletedEvent, InflowReceivedEvent)
  , signWebhookPayload
  , validateWebhookUrl
  , webhookEventPayload
  , webhookEventType
  )

january2026 :: YearMonth
january2026 = fromRight january2026 (mkYearMonth 2026 1)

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

    -- AUDIT-48: a plain http:// target is already restricted to an
    -- explicit loopback allowance above, but nothing before this wave
    -- stopped an attacker from reaching the exact same hosts over
    -- https://, which this gate otherwise treats as universally
    -- trusted. Each of the IPv4 literals below is deliberately a
    -- /literal/, never a hostname, so DNS can't be used to redirect
    -- around this check after the fact.
    it "rejects https:// to a loopback IPv4 literal (127.0.0.0/8)" $
      validateWebhookUrl "https://127.0.0.1/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects https:// to localhost by name" $
      validateWebhookUrl "https://localhost/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects https:// to an RFC 1918 10.0.0.0/8 literal" $
      validateWebhookUrl "https://10.1.2.3/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects https:// to an RFC 1918 172.16.0.0/12 literal" $
      validateWebhookUrl "https://172.16.0.1/webhook" `shouldBe` Left InvalidWebhookUrl

    it "accepts https:// to a 172.x address just outside the 172.16.0.0/12 range" $
      validateWebhookUrl "https://172.32.0.1/webhook" `shouldBe` Right "https://172.32.0.1/webhook"

    it "rejects https:// to an RFC 1918 192.168.0.0/16 literal" $
      validateWebhookUrl "https://192.168.1.1/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects https:// to the 169.254.0.0/16 link-local/cloud-metadata range" $
      validateWebhookUrl "https://169.254.169.254/latest/meta-data" `shouldBe` Left InvalidWebhookUrl

    it "accepts https:// to an ordinary public IPv4 literal" $
      validateWebhookUrl "https://93.184.216.34/webhook" `shouldBe` Right "https://93.184.216.34/webhook"

    -- AUDIT-48: the authority now stops at the first '/', '?' or '#'
    -- (RFC 3986), closing the edge case where a query string or
    -- fragment right after the host, with no '/' at all, used to leak
    -- into the authority text and so escape every host check above.
    it "rejects a private-IP https:// target whose path-less URL only has a query string after the host" $
      validateWebhookUrl "https://127.0.0.1?x=1" `shouldBe` Left InvalidWebhookUrl

    it "rejects a private-IP https:// target whose path-less URL only has a fragment after the host" $
      validateWebhookUrl "https://192.168.1.1#frag" `shouldBe` Left InvalidWebhookUrl

    it "accepts an ordinary https:// target whose path-less URL only has a query string after the host" $
      validateWebhookUrl "https://example.com?x=1" `shouldBe` Right "https://example.com?x=1"

    -- AUDIT-48-F1 (Carbon's adversarial review): 'isPrivateOrLoopbackV4'
    -- can only ever recognize a dotted-quad IPv4 literal, so a bracketed
    -- IPv6 literal (loopback '::1', or an IPv4-mapped '::ffff:a.b.c.d'
    -- address reaching the very ranges this gate already blocks in
    -- IPv4 form) used to sail straight past every host check below it.
    it "rejects https:// to the IPv6 loopback literal [::1]" $
      validateWebhookUrl "https://[::1]/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects https:// to the IPv4-mapped IPv6 loopback literal [::ffff:127.0.0.1]" $
      validateWebhookUrl "https://[::ffff:127.0.0.1]/webhook" `shouldBe` Left InvalidWebhookUrl

    it "rejects https:// to the IPv4-mapped IPv6 cloud-metadata literal [::ffff:169.254.169.254]" $
      validateWebhookUrl "https://[::ffff:169.254.169.254]/webhook" `shouldBe` Left InvalidWebhookUrl

    -- AUDIT-48-F1: 0.0.0.0/8 ("this network") resolves to loopback on
    -- many stacks and was never in isPrivateOrLoopbackV4's range list.
    it "rejects https:// to 0.0.0.0" $
      validateWebhookUrl "https://0.0.0.0/webhook" `shouldBe` Left InvalidWebhookUrl

  describe "webhookEventType" $ do
    it "maps CategoryOverspentEvent to EventCategoryOverspent" $
      textEnumToText (webhookEventType (CategoryOverspentEvent january2026 (testId 1) "Groceries" (cents 1000) (cents 500)))
        `shouldBe` "budget.category_overspent"

    it "maps InflowReceivedEvent to EventInflowReceived" $
      textEnumToText (webhookEventType (InflowReceivedEvent (fromGregorian 2026 1 15) (testId 1) (cents 1000) (cents 500)))
        `shouldBe` "ledger.inflow_received"

  describe "webhookEventPayload" $ do
    it "serializes CategoryOverspentEvent with exactly §4's fields" $
      webhookEventPayload (CategoryOverspentEvent january2026 (testId 7) "Groceries" (cents 1234) (cents 5678))
        `shouldBe` Aeson.object
          [ "month" Aeson..= ("2026-01" :: Text)
          , "categoryId" Aeson..= (7 :: Int)
          , "categoryName" Aeson..= ("Groceries" :: Text)
          , "shortfallCents" Aeson..= (1234 :: Int)
          , "readyToAssignCents" Aeson..= (5678 :: Int)
          ]

    it "serializes EnvelopeLowEvent with exactly §4's fields" $
      webhookEventPayload (EnvelopeLowEvent january2026 (testId 3) "Rent" (cents 100) (cents 2000))
        `shouldBe` Aeson.object
          [ "month" Aeson..= ("2026-01" :: Text)
          , "categoryId" Aeson..= (3 :: Int)
          , "categoryName" Aeson..= ("Rent" :: Text)
          , "availableCents" Aeson..= (100 :: Int)
          , "thresholdCents" Aeson..= (2000 :: Int)
          ]

    it "serializes InflowReceivedEvent with exactly §4's fields" $
      webhookEventPayload (InflowReceivedEvent (fromGregorian 2026 1 15) (testId 2) (cents 9999) (cents 1111))
        `shouldBe` Aeson.object
          [ "date" Aeson..= ("2026-01-15" :: Text)
          , "accountId" Aeson..= (2 :: Int)
          , "amountCents" Aeson..= (9999 :: Int)
          , "readyToAssignCents" Aeson..= (1111 :: Int)
          ]

    it "serializes ImportSyncCompletedEvent with exactly §4's fields" $
      webhookEventPayload (ImportSyncCompletedEvent (testId 5) 12 3)
        `shouldBe` Aeson.object
          [ "accountId" Aeson..= (5 :: Int)
          , "importedCount" Aeson..= (12 :: Int)
          , "skippedCount" Aeson..= (3 :: Int)
          ]

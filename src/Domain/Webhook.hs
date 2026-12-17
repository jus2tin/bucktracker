-- | Track 9 Step API-3's outbound signed webhooks
-- (@docs\/phases\/track-api-json-plugins-spec.md@ §4) — pure vocabulary
-- only (no 'IO', no @Db@, no @Api@ — CLAUDE.md "Architecture"): the
-- event types, the sealed 'Webhook' itself, its @target_url@ gate
-- (the one thing standing between an outbound HTTP call and SSRF), its
-- HMAC-SHA256 request signature, and the four 'WebhookEvent's a
-- mutation can raise. Delivery itself ("Infra.Webhook") and storage
-- ("Db.Webhook") stay entirely outside this module.
module Domain.Webhook
  ( -- * Event types
    WebhookEventType (..)
  , webhookEventTypesToText
  , webhookEventTypesFromText

    -- * The webhook itself
  , Webhook
  , WebhookFields (..)
  , unsafeReconstructWebhook
  , validateWebhookUrl
  , validateWebhookSecretHex
  , validateWebhookEventTypes

    -- * Signing
  , signWebhookPayload

    -- * Events
  , WebhookEvent (..)
  , webhookEventType
  , webhookEventPayload
  ) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import Data.Char (isControl, isDigit, isHexDigit, isSpace)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (Day, UTCTime)
import Domain.Codec (TextEnum (..), textEnumFromText)
import Domain.Error (DomainError (InvalidWebhookSecret, InvalidWebhookUrl, WebhookRequiresAtLeastOneEventType))
import Domain.Id (AccountId, CategoryId, IdKey (idKeyInt64), WebhookId)
import Domain.Types (Cents, YearMonth, centsValue, yearMonthToText)
import GHC.Records (HasField (getField))

-- | The four events a mutation can raise (§4) — see
-- 'WebhookEvent' for each one's own payload shape.
data WebhookEventType
  = EventCategoryOverspent
  | EventEnvelopeLow
  | EventInflowReceived
  | EventImportSyncCompleted
  deriving stock (Eq, Ord, Show, Enum, Bounded)

instance TextEnum WebhookEventType where
  textEnumToText EventCategoryOverspent = "budget.category_overspent"
  textEnumToText EventEnvelopeLow = "budget.envelope_low"
  textEnumToText EventInflowReceived = "ledger.inflow_received"
  textEnumToText EventImportSyncCompleted = "import.sync_completed"

-- | The @webhooks.event_types@ column's own wire format: every
-- subscribed event type's canonical text, comma-joined in a fixed
-- (derived 'Enum') order — mirrors 'Domain.ApiToken.scopesToText'.
webhookEventTypesToText :: Set WebhookEventType -> Text
webhookEventTypesToText = Text.intercalate "," . map textEnumToText . Set.toAscList

-- | The inverse of 'webhookEventTypesToText' — mirrors
-- 'Domain.ApiToken.scopesFromText' (AUDIT-45): 'Left' the first
-- unrecognized segment rather than silently dropping it, except an
-- all-blank @raw@, which is 'Right' the empty set.
webhookEventTypesFromText :: Text -> Either Text (Set WebhookEventType)
webhookEventTypesFromText raw
  | Text.null (Text.strip raw) = Right Set.empty
  | otherwise = Set.fromList <$> traverse parseSegment (Text.splitOn "," raw)
  where
    parseSegment seg = let s = Text.strip seg in maybe (Left s) Right (textEnumFromText s)

-- | A registered outbound webhook, as issued from @\/settings\/webhooks@.
-- Never carries anything but the already-generated 64-hex-character
-- secret (§4): the raw secret and the webhook's own secret are one and
-- the same here (unlike 'Domain.ApiToken.ApiToken', which only ever
-- stores a token's /hash/) — a webhook's secret must itself be sent
-- back out, as the HMAC key for every delivery's own
-- 'signWebhookPayload', so there is nothing to hash away. The data
-- constructor and its @_wh*@ fields are deliberately unexported (under
-- 'NoFieldSelectors'): the only public, read-only access is via the
-- 'HasField' instances below, reached through
-- 'OverloadedRecordDot' (@hook.targetUrl@); the only way to *build* one
-- is 'unsafeReconstructWebhook'.
data Webhook = Webhook
  { _whId :: WebhookId
  , _whName :: Text
  , _whTargetUrl :: Text
  , _whSecretHex :: Text
  , _whEventTypes :: Set WebhookEventType
  , _whIsEnabled :: Bool
  , _whCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

instance HasField "id" Webhook WebhookId where
  {-# INLINE getField #-}
  getField Webhook {_whId = x} = x

instance HasField "name" Webhook Text where
  {-# INLINE getField #-}
  getField Webhook {_whName = x} = x

instance HasField "targetUrl" Webhook Text where
  {-# INLINE getField #-}
  getField Webhook {_whTargetUrl = x} = x

instance HasField "secretHex" Webhook Text where
  {-# INLINE getField #-}
  getField Webhook {_whSecretHex = x} = x

instance HasField "eventTypes" Webhook (Set WebhookEventType) where
  {-# INLINE getField #-}
  getField Webhook {_whEventTypes = x} = x

instance HasField "isEnabled" Webhook Bool where
  {-# INLINE getField #-}
  getField Webhook {_whIsEnabled = x} = x

instance HasField "createdAt" Webhook UTCTime where
  {-# INLINE getField #-}
  getField Webhook {_whCreatedAt = x} = x

-- | Named (AUDIT-40 style), not positional: mirrors
-- 'Domain.ApiToken.ApiTokenFields'.
data WebhookFields = WebhookFields
  { id :: WebhookId
  , name :: Text
  , targetUrl :: Text
  , secretHex :: Text
  , eventTypes :: Set WebhookEventType
  , isEnabled :: Bool
  , createdAt :: UTCTime
  }
  deriving stock (Eq, Show)

-- | Rebuilds a 'Webhook' from data that's already valid — a row read
-- back from storage, or a just-validated draft about to be inserted.
-- Mirrors 'Domain.ApiToken.unsafeReconstructApiToken': "Db.Webhook" is
-- the only caller.
unsafeReconstructWebhook :: WebhookFields -> Webhook
unsafeReconstructWebhook f = Webhook f.id f.name f.targetUrl f.secretHex f.eventTypes f.isEnabled f.createdAt

-- | §4's SSRF gate: only @https://<authority>@, or a loopback
-- @http://127.0.0.1@\/@http://localhost@ target (optionally with an
-- explicit @:<port>@), each followed by a @\/@ path — is ever a
-- legitimate webhook target. Rejects a blank or over-500-character URL
-- (matching migration @0002_api_tokens_and_webhooks.sql@'s own
-- @CHECK (length(target_url) <= 500)@), any control character or
-- embedded whitespace (@API3-03@: e.g. @"https://example.com/has
-- space"@), every other @http://@ host (e.g. the cloud-metadata
-- address @http://169.254.169.254/...@, or a plain
-- @http://example.com/...@), and every non-@http(s)@ scheme
-- (@file://@, @javascript:@, ...). The @https://@ authority itself
-- (everything before the first @\/@) must be non-empty (@API3-03@:
-- rejects @"https:///etc/passwd"@), free of @\'\@\'@ userinfo
-- (@API3-03@: rejects @"https://user:pass\@example.com/hook"@ — a
-- classic URL-parser confusion vector, since a naive parser might
-- treat @user:pass@ as the host), and must not start with @\'.\'@ or
-- @\':\'@.
validateWebhookUrl :: Text -> Either DomainError Text
validateWebhookUrl raw
  | Text.null stripped = Left InvalidWebhookUrl
  | Text.any isControl stripped = Left InvalidWebhookUrl
  | Text.any isSpace stripped = Left InvalidWebhookUrl
  | Text.length stripped > 500 = Left InvalidWebhookUrl
  | isHttps = Right stripped
  | isLoopbackHttp = Right stripped
  | otherwise = Left InvalidWebhookUrl
  where
    stripped = Text.strip raw
    isHttps = case Text.stripPrefix "https://" stripped of
      Just rest -> isValidHttpsAuthority (Text.takeWhile (/= '/') rest)
      Nothing -> False
    isLoopbackHttp =
      maybe False hasValidLoopbackPathSuffix (stripPrefixAny ["http://127.0.0.1", "http://localhost"] stripped)

-- | See 'validateWebhookUrl''s Haddock: the non-empty\/no-userinfo\/
-- no-leading-@\'.\'@-or-@\':\'@ rules applied to an @https://@ URL's
-- authority.
isValidHttpsAuthority :: Text -> Bool
isValidHttpsAuthority authority =
  not (Text.null authority)
    && not ("@" `Text.isInfixOf` authority)
    && not ("." `Text.isPrefixOf` authority)
    && not (":" `Text.isPrefixOf` authority)

-- | The remainder right after @http://127.0.0.1@\/@http://localhost@
-- must either start a path immediately (@\/...@) or carry an explicit
-- @:<digits>@ port before that path — anything else (e.g. the
-- remainder starting a different hostname altogether, as in
-- @http://127.0.0.1.evil.example/...@) is rejected.
hasValidLoopbackPathSuffix :: Text -> Bool
hasValidLoopbackPathSuffix rest
  | "/" `Text.isPrefixOf` rest = True
  | otherwise = case Text.uncons rest of
      Just (':', afterColon) -> not (Text.null digits) && "/" `Text.isPrefixOf` remainder
        where
          (digits, remainder) = Text.span isDigit afterColon
      _ -> False

stripPrefixAny :: [Text] -> Text -> Maybe Text
stripPrefixAny prefixes t = listToMaybe (mapMaybe (`Text.stripPrefix` t) prefixes)

-- | Defense in depth, mirroring migration
-- @0002_api_tokens_and_webhooks.sql@'s own
-- @CHECK (length(secret_hex) = 64)@: every secret this application
-- itself generates ('Api.Settings.createWebhookHandler', the same
-- 256-bit-CSPRNG-hex construction as 'Api.Auth.Token.generateRawToken')
-- already satisfies this.
validateWebhookSecretHex :: Text -> Either DomainError Text
validateWebhookSecretHex raw
  | Text.length raw == 64 && Text.all isHexDigit raw = Right raw
  | otherwise = Left InvalidWebhookSecret

-- | A webhook that subscribes to nothing is never a legitimate one to
-- create.
validateWebhookEventTypes :: Set WebhookEventType -> Either DomainError (Set WebhookEventType)
validateWebhookEventTypes types
  | Set.null types = Left WebhookRequiresAtLeastOneEventType
  | otherwise = Right types

-- | @"sha256=" <> hex(HMAC_SHA256(secret, body))@ (§4) — every outbound
-- delivery's @X-Bucktracker-Signature@ header, so the receiving end can
-- verify @body@ was sent by a holder of this webhook's own secret and
-- hasn't been tampered with in transit.
signWebhookPayload :: Text -> BS.ByteString -> Text
signWebhookPayload secret body = "sha256=" <> decodeUtf8 (Base16.encode (SHA256.hmac (encodeUtf8 secret) body))

-- | The four events a mutation can raise (§4), each carrying exactly
-- the fields its own 'webhookEventPayload' serializes — pure data, with
-- no 'IO' involved in constructing one; a caller
-- ("Api.Transactions"\/"Api.Import"\/"Api.V1") builds one from values
-- it already has in hand, right after its own write commits. Plain
-- positional constructors (mirroring 'Domain.Import.Rules.PayeeRuleAction'),
-- never record syntax: a field that isn't present in *every*
-- constructor of a sum type makes GHC's auto-generated selector for it
-- partial regardless of naming, which @-Wpartial-fields@\/@-Werror@
-- (CLAUDE.md's zero-warning gate) rejects outright.
data WebhookEvent
  = -- | @month -> categoryId -> categoryName -> shortfallCents -> readyToAssignCents@.
    CategoryOverspentEvent YearMonth CategoryId Text Cents Cents
  | -- | @month -> categoryId -> categoryName -> availableCents -> thresholdCents@.
    EnvelopeLowEvent YearMonth CategoryId Text Cents Cents
  | -- | @date -> accountId -> amountCents -> readyToAssignCents@.
    InflowReceivedEvent Day AccountId Cents Cents
  | -- | @accountId -> importedCount -> skippedCount@.
    ImportSyncCompletedEvent AccountId Int Int
  deriving stock (Eq, Show)

-- | Which 'WebhookEventType' subscription a given 'WebhookEvent'
-- belongs under — see 'Db.Webhook.listEnabledWebhooksForEvent'.
webhookEventType :: WebhookEvent -> WebhookEventType
webhookEventType (CategoryOverspentEvent {}) = EventCategoryOverspent
webhookEventType (EnvelopeLowEvent {}) = EventEnvelopeLow
webhookEventType (InflowReceivedEvent {}) = EventInflowReceived
webhookEventType (ImportSyncCompletedEvent {}) = EventImportSyncCompleted

-- | The JSON body every delivery of @evt@ actually sends — exactly the
-- field shapes §4 documents for each event type.
webhookEventPayload :: WebhookEvent -> Aeson.Value
webhookEventPayload (CategoryOverspentEvent month cid categoryName shortfall rta) =
  Aeson.object
    [ "month" Aeson..= yearMonthToText month
    , "categoryId" Aeson..= idKeyInt64 cid
    , "categoryName" Aeson..= categoryName
    , "shortfallCents" Aeson..= centsValue shortfall
    , "readyToAssignCents" Aeson..= centsValue rta
    ]
webhookEventPayload (EnvelopeLowEvent month cid categoryName available threshold) =
  Aeson.object
    [ "month" Aeson..= yearMonthToText month
    , "categoryId" Aeson..= idKeyInt64 cid
    , "categoryName" Aeson..= categoryName
    , "availableCents" Aeson..= centsValue available
    , "thresholdCents" Aeson..= centsValue threshold
    ]
webhookEventPayload (InflowReceivedEvent day accId amt rta) =
  Aeson.object
    [ "date" Aeson..= day
    , "accountId" Aeson..= idKeyInt64 accId
    , "amountCents" Aeson..= centsValue amt
    , "readyToAssignCents" Aeson..= centsValue rta
    ]
webhookEventPayload (ImportSyncCompletedEvent accId imported skipped) =
  Aeson.object
    [ "accountId" Aeson..= idKeyInt64 accId
    , "importedCount" Aeson..= imported
    , "skippedCount" Aeson..= skipped
    ]

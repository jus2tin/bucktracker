-- | Track 9 Step API-3's non-blocking outbound delivery worker (§4):
-- a mutation hands a 'Domain.Webhook.WebhookEvent' to a
-- 'WebhookDispatcher' and moves on immediately — the actual HTTP
-- delivery (signing, retrying, giving up) happens later, on a
-- dedicated background thread, strictly decoupled from the request
-- that raised the event. A full queue drops the newest event rather
-- than blocking the mutation that raised it: an occasionally-missed
-- webhook delivery is an acceptable cost, a stalled budget mutation is
-- not.
module Infra.Webhook
  ( -- * The dispatcher a mutation calls
    WebhookDispatcher (..)
  , noopWebhookDispatcher

    -- * The bounded queue backing it (exposed for "Infra.WebhookSpec")
  , webhookQueueCapacity
  , newWebhookEventQueue
  , mkWebhookDispatcher

    -- * Delivery, parameterized for tests
  , WebhookSender
  , configureWebhookRequest
  , productionBackoffDelaysMicros
  , deliverToWebhook

    -- * The worker itself
  , withWebhookWorker
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (atomically)
import Control.Concurrent.STM.TBQueue (TBQueue, isFullTBQueue, newTBQueueIO, readTBQueue, writeTBQueue)
import Control.Exception.Safe (tryAny)
import Control.Monad (forever, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Db.Handle (DbPool, withDbConn)
import Db.Webhook (listEnabledWebhooksForEvent)
import Domain.Codec (TextEnum (textEnumToText))
import Domain.Webhook (Webhook, WebhookEvent, signWebhookPayload, webhookEventPayload, webhookEventType)
import Network.HTTP.Client
  ( Manager
  , Request (method, redirectCount, requestBody, requestHeaders, responseTimeout)
  , RequestBody (RequestBodyLBS)
  , httpLbs
  , parseRequest
  , responseStatus
  , responseTimeoutMicro
  )
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (Header, hContentType, statusCode)
import Numeric.Natural (Natural)

-- | What a mutation calls right after its own write commits —
-- 'dispatchWebhookEvent' never does any 'IO' beyond a non-blocking STM
-- enqueue, so it can never slow down (or fail) the request that raised
-- the event.
newtype WebhookDispatcher = WebhookDispatcher
  { dispatchWebhookEvent :: WebhookEvent -> IO ()
  }

-- | Used wherever no webhook delivery should ever happen at all — test
-- fixtures ("Api.Setup") and @--mcp@ (whose tools write through
-- "Db.*" directly, bypassing "Api.Monad" and its 'WebhookDispatcher'
-- entirely).
noopWebhookDispatcher :: WebhookDispatcher
noopWebhookDispatcher = WebhookDispatcher (\_ -> pure ())

-- | §4: enough slack for a burst of mutations between two worker
-- drains without ever blocking one.
webhookQueueCapacity :: Natural
webhookQueueCapacity = 256

newWebhookEventQueue :: IO (TBQueue WebhookEvent)
newWebhookEventQueue = newTBQueueIO webhookQueueCapacity

-- | A full queue drops @evt@ instead of blocking — see the module
-- header. @stm@'s 'TBQueue' has no single non-blocking "try write"
-- primitive of its own ('Control.Concurrent.STM.TQueue.writeTBQueue'
-- always succeeds, immediately, once it starts — the "block until
-- there's room" behaviour lives entirely in 'Control.Concurrent.STM.TBQueue.isFullTBQueue'\/
-- 'readTBQueue' freeing a slot elsewhere), so the check-then-write
-- below does the same job as one, atomically, inside a single
-- transaction.
mkWebhookDispatcher :: TBQueue WebhookEvent -> WebhookDispatcher
mkWebhookDispatcher queue = WebhookDispatcher $ \evt -> atomically $ do
  full <- isFullTBQueue queue
  if full then pure () else writeTBQueue queue evt

-- | Parameterizes one delivery attempt's actual network call — the
-- real 'productionWebhookSender' in production, a fake recording one
-- in "Infra.WebhookSpec" so no test ever makes a real HTTP call. A
-- thrown exception (timeout, connection refused, TLS failure, ...)
-- is indistinguishable from any other failed attempt: 'deliverToWebhook'
-- catches it via 'tryAny', it is never required to return 'Left'
-- itself for that.
type WebhookSender = Text -> [Header] -> LBS.ByteString -> IO (Either Text Int)

-- | `API3-01`: a signed @POST@, a 5s timeout, and — critically —
-- @redirectCount = 0@. 'Domain.Webhook.validateWebhookUrl' only ever
-- validates the URL a webhook was registered with; without this, a
-- registered @https:\/\/...@ target could @302@ to an unvalidated
-- internal @http:\/\/169.254.169.254\/...@ host and 'httpLbs' would
-- follow it automatically, leaking the signed payload past the SSRF
-- gate entirely. Pure and directly unit-testable ("Infra.WebhookSpec")
-- without any network I/O.
configureWebhookRequest :: [Header] -> LBS.ByteString -> Request -> Request
configureWebhookRequest headers body req =
  req
    { method = "POST"
    , requestHeaders = headers
    , requestBody = RequestBodyLBS body
    , responseTimeout = responseTimeoutMicro 5_000_000
    , redirectCount = 0
    }

-- | §4's HTTPS delivery: a plain signed @POST@ with a 5s timeout and
-- no automatic redirect-following (see 'configureWebhookRequest').
productionWebhookSender :: Manager -> WebhookSender
productionWebhookSender manager url headers body = do
  req0 <- parseRequest (Text.unpack url)
  resp <- httpLbs (configureWebhookRequest headers body req0) manager
  pure (Right (statusCode (responseStatus resp)))

-- | §4's schedule: one delay (possibly zero) consumed before each
-- attempt — @[0, 1_000_000, 5_000_000, 30_000_000]@ in production (an
-- immediate first attempt, then retries at 1s, 5s, and 30s), @[0, 0,
-- 0, 0]@ in "Infra.WebhookSpec" so its own retry tests run instantly.
-- The list's length *is* the attempt budget (1 initial + 3 retries):
-- exhausting it without a 2xx response gives up silently. A @0@ delay
-- skips 'threadDelay' entirely rather than calling it with @0@ (see
-- 'deliverToWebhook'), so a healthy first delivery is never held up.
productionBackoffDelaysMicros :: [Int]
productionBackoffDelaysMicros = [0, 1_000_000, 5_000_000, 30_000_000]

-- | Signs @event@'s payload once and attempts delivery to @webhook@
-- up to @length backoffDelaysMicros@ times, via @sender@, waiting the
-- next element of @backoffDelaysMicros@ before each attempt. Every
-- attempt (including an exception thrown by @sender@ itself) is
-- 'tryAny'-isolated, so a worker draining many events never dies from
-- one bad target — see the module header. Exposed directly (outside
-- 'withWebhookWorker''s own queue\/async plumbing) for
-- "Infra.WebhookSpec" to drive with a fake @sender@ and @[0,0,0]@
-- delays.
deliverToWebhook :: WebhookSender -> [Int] -> Webhook -> WebhookEvent -> IO ()
deliverToWebhook sender backoffDelaysMicros webhook event = do
  deliveryId <- nextRandom
  let body = Aeson.encode (webhookEventPayload event)
      signature = signWebhookPayload webhook.secretHex (LBS.toStrict body)
      headers =
        [ ("X-Bucktracker-Event", encodeUtf8 (textEnumToText (webhookEventType event)))
        , ("X-Bucktracker-Delivery", encodeUtf8 (UUID.toText deliveryId))
        , ("X-Bucktracker-Signature", encodeUtf8 signature)
        , (hContentType, "application/json")
        ]
      attempt [] = pure ()
      attempt (delayMicros : rest) = do
        when (delayMicros > 0) (threadDelay delayMicros)
        outcome <- tryAny (sender webhook.targetUrl headers body)
        case outcome of
          Right (Right status) | status >= 200 && status < 300 -> pure ()
          _ -> attempt rest
  attempt backoffDelaysMicros

-- | Looks up every enabled subscriber to @event@'s own
-- 'Domain.Webhook.webhookEventType' and delivers to each in turn.
deliverEvent :: DbPool -> Manager -> WebhookEvent -> IO ()
deliverEvent pool manager event = do
  webhooks <- withDbConn pool (\conn -> listEnabledWebhooksForEvent conn (webhookEventType event))
  mapM_ (\webhook -> deliverToWebhook (productionWebhookSender manager) productionBackoffDelaysMicros webhook event) webhooks

-- | Drains @queue@ forever, one event at a time, each fully
-- 'tryAny'-isolated: a lookup or delivery failure for one event never
-- stops the next one from being drained.
workerLoop :: DbPool -> Manager -> TBQueue WebhookEvent -> IO ()
workerLoop pool manager queue = forever $ do
  event <- atomically (readTBQueue queue)
  void (tryAny (deliverEvent pool manager event))

-- | Opens a fresh bounded queue and a TLS-capable 'Manager', starts
-- the background drain loop ('Control.Concurrent.Async.withAsync', so
-- it's cancelled cleanly the moment @action@ returns or throws — no
-- explicit shutdown call needed), and hands @action@ the
-- 'WebhookDispatcher' in front of that queue.
withWebhookWorker :: DbPool -> (WebhookDispatcher -> IO a) -> IO a
withWebhookWorker pool action = do
  queue <- newWebhookEventQueue
  manager <- newTlsManager
  withAsync (workerLoop pool manager queue) (\_ -> action (mkWebhookDispatcher queue))

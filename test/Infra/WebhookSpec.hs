-- | Track 9 Step API-3's delivery worker (§4): a fake 'WebhookSender'
-- plus @[0,0,0]@ backoff proves the exact
-- @X-Bucktracker-Signature@\/@-Event@\/@-Delivery@ headers
-- 'deliverToWebhook' sends, the 3-attempt retry on a non-2xx status and
-- on a thrown exception, and the bounded queue's non-blocking drop once
-- full — never a real HTTP call.
module Infra.WebhookSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (atomically)
import Control.Concurrent.STM.TBQueue (lengthTBQueue)
import Control.Exception (ErrorCall (ErrorCall), throwIO)
import Control.Monad (forM_, replicateM_)
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import qualified Data.Set as Set
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (UTCTime (UTCTime), fromGregorian)
import qualified Data.UUID as UUID
import Network.HTTP.Client (Request (method, redirectCount, responseTimeout), parseRequest, responseTimeoutMicro)
import Network.HTTP.Types (hContentType)
import System.Timeout (timeout)
import Test.Hspec

import Domain.Calendar (mkYearMonth)
import Domain.Id (CategoryId (CategoryId), WebhookId (WebhookId))
import Domain.Types (YearMonth, cents)
import Domain.Webhook
  ( Webhook
  , WebhookEvent (CategoryOverspentEvent)
  , WebhookEventType (EventCategoryOverspent)
  , WebhookFields (..)
  , signWebhookPayload
  , unsafeReconstructWebhook
  )
import Infra.Webhook
  ( WebhookDispatcher (dispatchWebhookEvent)
  , configureWebhookRequest
  , deliverToWebhook
  , mkWebhookDispatcher
  , newWebhookEventQueue
  , productionBackoffDelaysMicros
  , webhookQueueCapacity
  , withDrainingWorker
  )

unsafeFromRight :: Show e => Either e a -> a
unsafeFromRight = either (error . show) id

january2026 :: YearMonth
january2026 = unsafeFromRight (mkYearMonth 2026 1)

testWebhook :: Webhook
testWebhook =
  unsafeReconstructWebhook
    WebhookFields
      { id = WebhookId 1
      , name = "Test webhook"
      , targetUrl = "https://example.com/hook"
      , secretHex = "topsecret"
      , eventTypes = Set.fromList [EventCategoryOverspent]
      , isEnabled = True
      , createdAt = UTCTime (fromGregorian 2026 1 1) 0
      }

testEvent :: WebhookEvent
testEvent = CategoryOverspentEvent january2026 (CategoryId 1) "Groceries" (cents 100) (cents 200)

spec :: Spec
spec = do
  describe "configureWebhookRequest (API3-01: closes the 302 SSRF redirect bypass)" $
    it "sets method=POST, a 5s timeout, and redirectCount=0 on the underlying http-client Request" $ do
      req0 <- parseRequest "https://example.com/hook"
      let req = configureWebhookRequest [] "" req0
      method req `shouldBe` "POST"
      responseTimeout req `shouldBe` responseTimeoutMicro 5_000_000
      redirectCount req `shouldBe` 0

  describe "productionBackoffDelaysMicros (API3-02: immediate first attempt, then 1s/5s/30s retries)" $
    it "is exactly [0, 1s, 5s, 30s] in microseconds" $
      productionBackoffDelaysMicros `shouldBe` [0, 1_000_000, 5_000_000, 30_000_000]

  describe "deliverToWebhook headers" $
    it "sends the exact X-Bucktracker-Event/-Delivery/-Signature/Content-Type headers" $ do
      callsRef <- newIORef []
      let fakeSender url headers body = do
            modifyIORef' callsRef (\cs -> (url, headers, body) : cs)
            pure (Right 200)
      deliverToWebhook fakeSender [0] testWebhook testEvent
      calls <- readIORef callsRef
      case calls of
        [(url, headers, body)] -> do
          url `shouldBe` "https://example.com/hook"
          lookup hContentType headers `shouldBe` Just "application/json"
          lookup "X-Bucktracker-Event" headers `shouldBe` Just "budget.category_overspent"
          lookup "X-Bucktracker-Signature" headers `shouldBe` Just (TextEncoding.encodeUtf8 (signWebhookPayload "topsecret" (LBS.toStrict body)))
          case lookup "X-Bucktracker-Delivery" headers of
            Just deliveryBytes -> UUID.fromText (TextEncoding.decodeUtf8 deliveryBytes) `shouldSatisfy` (/= Nothing)
            Nothing -> expectationFailure "missing X-Bucktracker-Delivery header"
        other -> expectationFailure ("expected exactly one delivery attempt, got " <> show (length other))

  describe "deliverToWebhook retry (§4: 3 attempts max)" $ do
    it "retries up to 3 times on a non-2xx status, then gives up silently" $ do
      countRef <- newIORef (0 :: Int)
      let failingSender _url _headers _body = atomicModifyIORef' countRef (\c -> (c + 1, ())) >> pure (Right 500)
      deliverToWebhook failingSender [0, 0, 0] testWebhook testEvent
      readIORef countRef `shouldReturn` 3

    it "retries up to 3 times when the sender throws, never crashing the caller" $ do
      countRef <- newIORef (0 :: Int)
      let throwingSender _url _headers _body = do
            _ <- atomicModifyIORef' countRef (\c -> (c + 1, ()))
            throwIO (ErrorCall "connection refused")
      deliverToWebhook throwingSender [0, 0, 0] testWebhook testEvent
      readIORef countRef `shouldReturn` 3

    it "stops retrying as soon as a 2xx response arrives" $ do
      countRef <- newIORef (0 :: Int)
      let succeedsOnSecondAttempt _url _headers _body = do
            n <- atomicModifyIORef' countRef (\c -> (c + 1, c + 1))
            pure (Right (if n >= 2 then 200 else 500))
      deliverToWebhook succeedsOnSecondAttempt [0, 0, 0] testWebhook testEvent
      readIORef countRef `shouldReturn` 2

  describe "deliverToWebhook status classification (AUDIT-42)" $ do
    let attemptsFor status = do
          countRef <- newIORef (0 :: Int)
          let sender _url _headers _body = modifyIORef' countRef (+ 1) >> pure (Right status)
          deliverToWebhook sender [0, 0, 0, 0] testWebhook testEvent
          readIORef countRef
    forM_ [302, 400, 401, 403, 404, 410, 422] $ \status ->
      it ("gives up after exactly 1 attempt on a permanent " <> show status) $
        attemptsFor status `shouldReturn` 1
    forM_ [408, 429, 500, 503, 599] $ \status ->
      it ("retries a transient " <> show status <> " up to the backoff list's length") $
        attemptsFor status `shouldReturn` 4

  describe "withDrainingWorker shutdown (AUDIT-42)" $ do
    it "delivers every already-queued event before returning" $ do
      deliveredRef <- newIORef (0 :: Int)
      let slowDeliver _ = threadDelay 20_000 >> modifyIORef' deliveredRef (+ 1)
      withDrainingWorker 2_000_000 slowDeliver $ \dispatcher ->
        replicateM_ 5 (dispatcher.dispatchWebhookEvent testEvent)
      readIORef deliveredRef `shouldReturn` 5

    it "still drains when the wrapped action throws, and rethrows its exception" $ do
      deliveredRef <- newIORef (0 :: Int)
      let slowDeliver _ = threadDelay 20_000 >> modifyIORef' deliveredRef (+ 1)
          crashing = withDrainingWorker 2_000_000 slowDeliver $ \dispatcher -> do
            replicateM_ 3 (dispatcher.dispatchWebhookEvent testEvent)
            throwIO (ErrorCall "boom") :: IO ()
      crashing `shouldThrow` (\(ErrorCall msg) -> msg == "boom")
      readIORef deliveredRef `shouldReturn` 3

    it "gives up once the grace window passes, so a stuck delivery can't hang shutdown" $ do
      outcome <-
        timeout 3_000_000 $
          withDrainingWorker 100_000 (\_ -> threadDelay 30_000_000) $ \dispatcher ->
            dispatcher.dispatchWebhookEvent testEvent
      outcome `shouldBe` Just ()

    it "survives a delivery that throws and moves on to the next event" $ do
      attemptsRef <- newIORef (0 :: Int)
      let failing _ = modifyIORef' attemptsRef (+ 1) >> throwIO (ErrorCall "delivery failed")
      withDrainingWorker 2_000_000 failing $ \dispatcher ->
        replicateM_ 3 (dispatcher.dispatchWebhookEvent testEvent)
      readIORef attemptsRef `shouldReturn` 3

  describe "the bounded delivery queue (§4: capacity 256, non-blocking drop)" $
    it "drops a dispatch once the queue is full, without blocking" $ do
      queue <- newWebhookEventQueue
      let dispatcher = mkWebhookDispatcher queue
      replicateM_ (fromIntegral webhookQueueCapacity) (dispatcher.dispatchWebhookEvent testEvent)
      lenAtCapacity <- atomically (lengthTBQueue queue)
      lenAtCapacity `shouldBe` webhookQueueCapacity
      -- One more dispatch, with nothing draining the queue: must return
      -- immediately (this test itself would hang otherwise) and must
      -- not grow the queue past its capacity.
      dispatcher.dispatchWebhookEvent testEvent
      lenAfterOverflow <- atomically (lengthTBQueue queue)
      lenAfterOverflow `shouldBe` webhookQueueCapacity

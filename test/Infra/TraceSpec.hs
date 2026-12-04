module Infra.TraceSpec (spec) where

import Control.Exception (ErrorCall (ErrorCall), throwIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Infra.Trace (withSpanIO)
import Test.Hspec

-- | 'withSpanIO' has no observable output short of a real eventlog
-- (@+RTS -l@) capture, so what's actually testable here is its
-- 'Control.Exception.Safe.bracket_' contract: the action's result
-- comes back unchanged, the action runs exactly once, and an exception
-- from the action still propagates (it isn't swallowed) rather than
-- the @START@\/@STOP@ bracketing silently absorbing it.
spec :: Spec
spec =
  describe "Infra.Trace.withSpanIO" $ do
    it "returns the wrapped action's result unchanged" $ do
      result <- withSpanIO "test:span" (pure (41 :: Int))
      result `shouldBe` 41

    it "runs the wrapped action exactly once" $ do
      calls <- newIORef (0 :: Int)
      _ <- withSpanIO "test:span" (modifyIORef' calls (+ 1))
      readIORef calls `shouldReturn` 1

    it "lets a synchronous exception from the action propagate" $
      withSpanIO "test:span" (throwIO (ErrorCall "boom")) `shouldThrow` \(ErrorCall msg) -> msg == "boom"

-- | 'App.LedgerService.recordInflow''s own Haddock (AUDIT-48): every
-- current transport surface (HTML forms, @\/api\/v1@, @--mcp@) already
-- validates its day\/payee before calling here, so this file exists to
-- prove the module's own defense-in-depth re-validation actually
-- fires, for a caller that didn't.
module App.LedgerServiceSpec (spec) where

import App.LedgerService (InflowOutcome (..), LedgerEnv (..), recordInflow)
import Control.Monad.Except (runExceptT)
import Data.Either (fromRight)
import Data.Text (Text)
import Data.Time (fromGregorian)
import Db.Account (insertAccount)
import Db.Handle (DbConn)
import Db.Setup (expectRight, withTestDbConn)
import Domain.Error (DomainError (DateOutOfRange, InvalidCharacters))
import Domain.Types (AccountType (Checking), TransactionStatus (Uncleared), YearMonth, cents, mkYearMonth)
import Infra.Webhook (noopWebhookDispatcher)
import Test.Hspec

-- | A fixed, already-valid month, same "recurse on the unreachable
-- Left" fallback convention as 'Domain.BudgetSpec.january2026'
-- (CLAUDE.md "Total functions only").
january2026 :: YearMonth
january2026 = fromRight january2026 (mkYearMonth 2026 1)

-- | A no-op-dispatcher 'LedgerEnv' over @conn@, viewed as
-- 'january2026' — every test below only cares about 'recordInflow''s
-- own 'Either' result, never any webhook or snapshot it would produce.
testEnv :: DbConn -> LedgerEnv
testEnv conn = LedgerEnv {conn, dispatcher = noopWebhookDispatcher, viewedMonth = january2026}

spec :: Spec
spec = around withTestDbConn $
  describe "recordInflow (AUDIT-48: re-validates day/payee itself)" $ do
    it "rejects a day outside [1900, 2200], even though its own type is a plain Day" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      result <- runExceptT (recordInflow (testEnv conn) acc.id (fromGregorian 2201 1 1) "Salary" Uncleared (cents 100000) Nothing)
      case result of
        Left e -> e `shouldBe` DateOutOfRange (fromGregorian 2201 1 1)
        Right _ -> expectationFailure "expected Left, got Right"

    it "rejects a payee containing a control character, even though its own type is a plain Text" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      result <- runExceptT (recordInflow (testEnv conn) acc.id (fromGregorian 2026 1 15) "Sal\tary" Uncleared (cents 100000) Nothing)
      case result of
        Left e -> e `shouldBe` InvalidCharacters "payee"
        Right _ -> expectationFailure "expected Left, got Right"

    it "still accepts an in-range day and a clean payee" $ \conn -> do
      acc <- insertAccount conn "Checking" Checking "" >>= expectRight
      result <- runExceptT (recordInflow (testEnv conn) acc.id (fromGregorian 2026 1 15) "Salary" Uncleared (cents 100000) Nothing)
      case result of
        Right (InflowOutcome tx _snap) -> tx.payee `shouldBe` ("Salary" :: Text)
        Left e -> expectationFailure ("expected Right, got " <> show e)

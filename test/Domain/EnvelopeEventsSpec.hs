module Domain.EnvelopeEventsSpec (spec) where

import Control.Monad (forM_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Map.Strict as Map
import Data.Time (Day, fromGregorian)
import Domain.Account (AccountFields (..), AccountKind (CheckingAccount), unsafeReconstructAccount)
import Domain.Budget (Assignment (..), budgetHistory)
import Domain.Category (CategoryFields (..), unsafeReconstructCategory)
import Domain.EnvelopeEvents (LedgerChange (..), envelopeEvents, lowEnvelopeThreshold)
import Domain.Gen (genPositiveCents)
import Domain.Goal (CategoryGoal (TargetBalanceGoal))
import Domain.Settings (OverspendPolicy (CarryCategoryDebt), defaultUserSettings)
import Domain.Transaction (Transaction, TransactionLine (..), mkSpendingTransaction)
import Domain.Types
import Domain.Webhook (WebhookEvent (CategoryOverspentEvent))
import Test.Hspec
import Test.QuickCheck

-- Which events each surface raises is covered end to end by
-- "Api.ParitySpec"; here is what no surface can trigger by itself.
spec :: Spec
spec = do
  describe "lowEnvelopeThreshold" $
    it "draws the line exactly where balance * 5 < target does (DECISIONS.md 18.1)" $
      forAll genPositiveCents $ \target ->
        forAll (choose (-3, 3)) $ \offset ->
          let targetCents = centsValue (positiveCentsToCents target)
              balance = targetCents `div` 5 + offset
          in (cents balance < lowEnvelopeThreshold target) === (toInteger balance * 5 < toInteger targetCents)

  describe "envelopeEvents given budgets that stop before a month the change emptied (AUDIT-44-F1)" $
    forM_ [("folded through April", Just april), ("folded through March only", Just march), ("empty", Nothing)] $ \(given, horizon) -> do
      it ("raises nothing for a healthy envelope, given budgets " <> given) $
        forAll (choose (1100, 5000)) $ \assigned ->
          eventsFor horizon [Assignment groceries marchMonth (cents assigned)] [] (spend 1 april groceries (-100)) (spend 2 march groceries (-100))
            `shouldBe` []

      it ("reports a carried debt no longer covered, given budgets " <> given) $
        eventsFor horizon [] [spend 3 march groceries (-2000)] (spend 1 april groceries 2500) (spend 2 march leisure 2500)
          `shouldBe` [CategoryOverspentEvent (dayToYearMonth april) groceries "Groceries" (cents 2000) zeroCents]
  where
    eventsFor horizon assignments others old new =
      envelopeEvents defaultUserSettings [account] categories goals assignments txsAfter budgetsAfter LedgerChange {added = [new], removed = [old]}
      where
        txsAfter = new : others
        budgetsAfter = foldMap (\day -> budgetHistory defaultUserSettings [account] categories (dayToYearMonth day) assignments txsAfter) horizon

    goals = either (const Map.empty) (Map.singleton groceries . TargetBalanceGoal) (mkPositiveCents (cents 5000))
    categories = [category groceries "Groceries", category leisure "Leisure"]
    category cid name =
      unsafeReconstructCategory
        CategoryFields
          { id = cid
          , groupId = CategoryGroupId 1
          , name = name
          , archivedAt = Nothing
          , sortOrder = 0
          , overspendOverride = Just CarryCategoryDebt
          , surplusOverride = Nothing
          }
    account =
      unsafeReconstructAccount
        AccountFields {id = AccountId 1, name = "Checking", kind = CheckingAccount, archivedAt = Nothing, iban = Nothing, lastReconciledAt = Nothing}

march, april :: Day
march = fromGregorian 2026 3 4
april = fromGregorian 2026 4 4

marchMonth :: YearMonth
marchMonth = dayToYearMonth march

groceries, leisure :: CategoryId
groceries = CategoryId 1
leisure = CategoryId 2

spend :: Int -> Day -> CategoryId -> Int -> Transaction
spend txId day cid amount =
  mkSpendingTransaction (TransactionId (fromIntegral txId)) (AccountId 1) day "Corner Shop" Uncleared (TransactionLine cid (cents (fromIntegral amount)) :| []) Nothing

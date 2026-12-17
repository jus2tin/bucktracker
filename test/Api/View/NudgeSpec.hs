-- | AUDIT-46: 'Api.View.Nudge.PostWriteNudge' is a pure decision, so
-- these two builders are tested directly against plain data instead of
-- only indirectly, through rendered HTML, via "Api.TransactionsSpec".
module Api.View.NudgeSpec (spec) where

import Data.Either (fromRight)

import Api.View.Nudge (PostWriteNudge (NoNudge, OverspentNudge, PaydayNudge), overspentNudgeFrom, paydayNudgeIfPositive)
import Domain.Budget (MonthlyBudget (..))
import Domain.Category (Category, mkCategory)
import Domain.Types (CategoryGroupId (CategoryGroupId), CategoryId (CategoryId), YearMonth, cents, mkYearMonth, zeroCents)
import Test.Hspec

jan :: YearMonth
jan = fromRight jan (mkYearMonth 2026 1)

feb :: YearMonth
feb = fromRight feb (mkYearMonth 2026 2)

groceries :: Category
groceries = fromRight groceries (mkCategory (CategoryId 1) (CategoryGroupId 1) "Groceries")

mb :: YearMonth -> MonthlyBudget
mb ym = MonthlyBudget ym [] zeroCents

spec :: Spec
spec = do
  describe "paydayNudgeIfPositive" $ do
    it "is NoNudge once Ready to Assign is zero" $
      paydayNudgeIfPositive jan [mb jan] `shouldBe` NoNudge

    it "is NoNudge once Ready to Assign is negative" $
      paydayNudgeIfPositive jan [(mb jan) {readyToAssign = cents (-100)}] `shouldBe` NoNudge

    it "is a PaydayNudge for its own month once Ready to Assign is positive" $
      paydayNudgeIfPositive jan [(mb jan) {readyToAssign = cents 1000}] `shouldBe` PaydayNudge jan (cents 1000)

    it "picks the named month's own budget, not just the first one in the list" $
      paydayNudgeIfPositive feb [(mb jan) {readyToAssign = cents 1000}, (mb feb) {readyToAssign = cents 500}]
        `shouldBe` PaydayNudge feb (cents 500)

    it "defaults to NoNudge when the named month has no budget in the list at all" $
      paydayNudgeIfPositive feb [(mb jan) {readyToAssign = cents 1000}] `shouldBe` NoNudge

  describe "overspentNudgeFrom" $ do
    it "is NoNudge for an empty overspent list, never an OverspentNudge carrying nothing" $
      overspentNudgeFrom jan [] `shouldBe` NoNudge

    it "is an OverspentNudge for its own month once something is overspent" $
      overspentNudgeFrom jan [(groceries, cents (-4000))] `shouldBe` OverspentNudge jan [(groceries, cents (-4000))]

module Domain.CategorySpec (spec) where

import Domain.Category
import Domain.Error (DomainError (..))
import Domain.Gen ()
import Domain.Types (CategoryGroupId (..), CategoryId (..))
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "mkCategoryGroup" $ do
    it "rejects an empty name" $
      mkCategoryGroup (CategoryGroupId 1) "" `shouldBe` Left (EmptyName "category group")

    it "accepts every non-empty name" $
      property $ \gid ->
        case mkCategoryGroup gid "Fixed Costs" of
          Right cg -> cg.name == "Fixed Costs" && cg.id == gid
          Left _   -> False

    it "gives an ordinary group StandardGroup (AUDIT-46)" $
      case mkCategoryGroup (CategoryGroupId 1) "Fixed Costs" of
        Right cg -> cg.role `shouldBe` StandardGroup
        Left err -> expectationFailure (show err)

    it "infers SavingsGoalsGroup for a freshly created \"Savings Goals\" group (AUDIT-46)" $
      case mkCategoryGroup (CategoryGroupId 1) "Savings Goals" of
        Right cg -> cg.role `shouldBe` SavingsGoalsGroup
        Left err -> expectationFailure (show err)

    it "matches \"Savings Goals\" case-insensitively, mirroring migrations/0003's own backfill (AUDIT-46)" $
      case mkCategoryGroup (CategoryGroupId 1) "SAVINGS goals" of
        Right cg -> cg.role `shouldBe` SavingsGoalsGroup
        Left err -> expectationFailure (show err)

  describe "inferGroupRoleFromName" $
    it "never matches a name that merely contains \"Savings Goals\" as a substring (AUDIT-46)" $
      inferGroupRoleFromName "My Savings Goals Group" `shouldBe` StandardGroup

  describe "mkCategory" $ do
    it "rejects an empty name" $
      mkCategory (CategoryId 1) (CategoryGroupId 1) "  " `shouldBe` Left (EmptyName "category")

    it "always belongs to exactly the given group" $
      property $ \cid gid ->
        case mkCategory cid gid "Groceries" of
          Right cat -> cat.groupId == gid && cat.id == cid
          Left _    -> False

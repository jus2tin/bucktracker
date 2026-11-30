module Db.AssignmentSpec (spec) where

import Db.Assignment (listAssignmentsForMonth, setAssignment)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Setup (expectRight, withTestDb)
import Domain.Budget (Assignment (asgAmount, asgCategory))
import Domain.Types (cents, mkYearMonth)
import Test.Hspec

spec :: Spec
spec = around withTestDb $
  describe "Db.Assignment" $ do
    it "round-trips an assignment" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      cat <- insertCategory conn group.id "Rent" >>= expectRight
      january <- expectRight (mkYearMonth 2026 1)
      setAssignment conn cat.id january (cents 90000)
      results <- listAssignmentsForMonth conn january
      map asgCategory results `shouldBe` [cat.id]
      map asgAmount results `shouldBe` [cents 90000]

    it "is an upsert: setting it again overwrites, doesn't add a row" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      cat <- insertCategory conn group.id "Rent" >>= expectRight
      january <- expectRight (mkYearMonth 2026 1)
      setAssignment conn cat.id january (cents 90000)
      setAssignment conn cat.id january (cents 95000)
      results <- listAssignmentsForMonth conn january
      map asgAmount results `shouldBe` [cents 95000]

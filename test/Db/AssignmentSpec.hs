module Db.AssignmentSpec (spec) where

import Db.Assignment (listAssignmentsForMonth, setAssignment, setAssignmentIfActive)
import Db.Category (archiveCategory, insertCategory, insertCategoryGroup)
import Db.Setup (expectRight, withTestDbConn)
import Domain.Budget (Assignment (..))
import Domain.Error (DomainError (ArchivedCategory))
import Domain.Types (CategoryId (CategoryId), cents, mkYearMonth)
import Test.Hspec

spec :: Spec
spec = around withTestDbConn $
  describe "Db.Assignment" $ do
    it "round-trips an assignment" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      cat <- insertCategory conn group.id "Rent" >>= expectRight
      january <- expectRight (mkYearMonth 2026 1)
      setAssignment conn cat.id january (cents 90000)
      results <- listAssignmentsForMonth conn january
      map (.categoryId) results `shouldBe` [cat.id]
      map (.amount) results `shouldBe` [cents 90000]

    it "is an upsert: setting it again overwrites, doesn't add a row" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      cat <- insertCategory conn group.id "Rent" >>= expectRight
      january <- expectRight (mkYearMonth 2026 1)
      setAssignment conn cat.id january (cents 90000)
      setAssignment conn cat.id january (cents 95000)
      results <- listAssignmentsForMonth conn january
      map (.amount) results `shouldBe` [cents 95000]

    describe "setAssignmentIfActive (AUDIT-22)" $ do
      it "writes the assignment when the category is active" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        january <- expectRight (mkYearMonth 2026 1)
        result <- setAssignmentIfActive conn cat.id january (cents 90000)
        result `shouldBe` Right ()
        results <- listAssignmentsForMonth conn january
        map (.amount) results `shouldBe` [cents 90000]

      it "rejects an already-archived category, without writing anything" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        archiveCategory conn cat.id
        january <- expectRight (mkYearMonth 2026 1)
        result <- setAssignmentIfActive conn cat.id january (cents 90000)
        result `shouldBe` Left ArchivedCategory
        results <- listAssignmentsForMonth conn january
        results `shouldBe` []

      it "rejects a category that doesn't exist at all" $ \conn -> do
        january <- expectRight (mkYearMonth 2026 1)
        result <- setAssignmentIfActive conn (CategoryId 999999) january (cents 90000)
        result `shouldBe` Left ArchivedCategory
        results <- listAssignmentsForMonth conn january
        results `shouldBe` []

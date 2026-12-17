module Db.AssignmentSpec (spec) where

import Db.Assignment (listAssignmentsForMonth, moveAssignment, setAssignment, setAssignmentIfActive, setAssignmentsBatchIfActive)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Category.Internal (archiveCategory)
import Db.Setup (expectJust, expectRight, withTestDbConn)
import Domain.Budget (Assignment (..), MoveSource (..))
import Domain.Error (DomainError (ArchivedCategory, MoveRequiresDistinctCategories, UnknownCategoryId))
import Domain.Types (CategoryId (CategoryId), cents, mkPositiveCents, mkYearMonth)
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
        result `shouldBe` Left (UnknownCategoryId (CategoryId 999999))
        results <- listAssignmentsForMonth conn january
        results `shouldBe` []

    describe "setAssignmentsBatchIfActive (Track UX Step UX-3: payday allocation loop)" $ do
      it "writes every row in the batch and returns the count, when every category is active" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        rent <- insertCategory conn group.id "Rent" >>= expectRight
        groceries <- insertCategory conn group.id "Groceries" >>= expectRight
        january <- expectRight (mkYearMonth 2026 1)
        result <- setAssignmentsBatchIfActive conn january [(rent.id, cents 90000), (groceries.id, cents 30000)]
        result `shouldBe` Right 2
        results <- listAssignmentsForMonth conn january
        map (.amount) results `shouldBe` [cents 90000, cents 30000]

      it "rolls back the entire batch if even one category in it is archived, writing nothing at all" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        rent <- insertCategory conn group.id "Rent" >>= expectRight
        groceries <- insertCategory conn group.id "Groceries" >>= expectRight
        archiveCategory conn groceries.id
        january <- expectRight (mkYearMonth 2026 1)
        result <- setAssignmentsBatchIfActive conn january [(rent.id, cents 90000), (groceries.id, cents 30000)]
        result `shouldBe` Left ArchivedCategory
        -- Not even the row for the still-active "Rent" category was
        -- written — the whole batch rolls back together, not just the
        -- bad row.
        results <- listAssignmentsForMonth conn january
        results `shouldBe` []

      it "rolls back the entire batch if one category id in it doesn't exist at all" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        rent <- insertCategory conn group.id "Rent" >>= expectRight
        january <- expectRight (mkYearMonth 2026 1)
        result <- setAssignmentsBatchIfActive conn january [(rent.id, cents 90000), (CategoryId 999999, cents 5000)]
        result `shouldBe` Left (UnknownCategoryId (CategoryId 999999))
        results <- listAssignmentsForMonth conn january
        results `shouldBe` []

    describe "moveAssignment (Track UX Step UX-4: the move-money loop)" $ do
      it "moves funds directly between two categories, atomically" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        rent <- insertCategory conn group.id "Rent" >>= expectRight
        groceries <- insertCategory conn group.id "Groceries" >>= expectRight
        january <- expectRight (mkYearMonth 2026 1)
        setAssignment conn rent.id january (cents 90000)
        amt <- expectJust (mkPositiveCents (cents 20000))
        result <- moveAssignment conn january (MoveFromCategory rent.id) groceries.id amt
        result `shouldBe` Right ()
        results <- listAssignmentsForMonth conn january
        let amountsByCategory = map (\a -> (a.categoryId, a.amount)) results
        lookup rent.id amountsByCategory `shouldBe` Just (cents 70000)
        lookup groceries.id amountsByCategory `shouldBe` Just (cents 20000)

      it "moves funds straight out of Ready to Assign, raising only the target's own assignment" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        groceries <- insertCategory conn group.id "Groceries" >>= expectRight
        january <- expectRight (mkYearMonth 2026 1)
        amt <- expectJust (mkPositiveCents (cents 5000))
        result <- moveAssignment conn january MoveFromReadyToAssign groceries.id amt
        result `shouldBe` Right ()
        results <- listAssignmentsForMonth conn january
        map (.amount) results `shouldBe` [cents 5000]

      it "rejects moving a category to itself, without writing anything" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        rent <- insertCategory conn group.id "Rent" >>= expectRight
        january <- expectRight (mkYearMonth 2026 1)
        setAssignment conn rent.id january (cents 90000)
        amt <- expectJust (mkPositiveCents (cents 1000))
        result <- moveAssignment conn january (MoveFromCategory rent.id) rent.id amt
        result `shouldBe` Left MoveRequiresDistinctCategories
        results <- listAssignmentsForMonth conn january
        map (.amount) results `shouldBe` [cents 90000]

      it "rolls back completely if the target category is archived, leaving the source untouched" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        rent <- insertCategory conn group.id "Rent" >>= expectRight
        groceries <- insertCategory conn group.id "Groceries" >>= expectRight
        archiveCategory conn groceries.id
        january <- expectRight (mkYearMonth 2026 1)
        setAssignment conn rent.id january (cents 90000)
        amt <- expectJust (mkPositiveCents (cents 1000))
        result <- moveAssignment conn january (MoveFromCategory rent.id) groceries.id amt
        result `shouldBe` Left ArchivedCategory
        results <- listAssignmentsForMonth conn january
        map (.amount) results `shouldBe` [cents 90000]

      it "rolls back completely if the source category is archived, leaving the target untouched" $ \conn -> do
        group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
        rent <- insertCategory conn group.id "Rent" >>= expectRight
        groceries <- insertCategory conn group.id "Groceries" >>= expectRight
        archiveCategory conn rent.id
        january <- expectRight (mkYearMonth 2026 1)
        setAssignment conn groceries.id january (cents 30000)
        amt <- expectJust (mkPositiveCents (cents 1000))
        result <- moveAssignment conn january (MoveFromCategory rent.id) groceries.id amt
        result `shouldBe` Left ArchivedCategory
        results <- listAssignmentsForMonth conn january
        map (.amount) results `shouldBe` [cents 30000]

      it "rejects a target category that doesn't exist at all" $ \conn -> do
        january <- expectRight (mkYearMonth 2026 1)
        amt <- expectJust (mkPositiveCents (cents 1000))
        result <- moveAssignment conn january MoveFromReadyToAssign (CategoryId 999999) amt
        result `shouldBe` Left (UnknownCategoryId (CategoryId 999999))

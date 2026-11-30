module Db.CategorySpec (spec) where

import Db.Category
  ( archiveCategory
  , archiveCategoryGroup
  , insertCategory
  , insertCategoryGroup
  , listCategories
  , listCategoriesInGroup
  , listCategoryGroups
  , unarchiveCategory
  , unarchiveCategoryGroup
  )
import Db.Setup (expectRight, withTestDb)
import Domain.Category (isArchivedCategory, isArchivedGroup)
import Domain.Error (DomainError (ArchivedCategoryGroup, EmptyName))
import Test.Hspec

spec :: Spec
spec = around withTestDb $
  describe "Db.Category" $ do
    it "rejects an empty group name" $ \conn -> do
      result <- insertCategoryGroup conn ""
      result `shouldBe` Left (EmptyName "category group")

    it "round-trips a category group and the categories in it" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      group.name `shouldBe` "Fixed Costs"
      isArchivedGroup group `shouldBe` False

      cat1 <- insertCategory conn (group.id) "Rent" >>= expectRight
      cat2 <- insertCategory conn (group.id) "Utilities" >>= expectRight
      cat1.name `shouldBe` "Rent"

      inGroup <- listCategoriesInGroup conn (group.id)
      inGroup `shouldBe` [cat1, cat2]

      allCats <- listCategories conn
      allCats `shouldBe` [cat1, cat2]

      groups <- listCategoryGroups conn
      groups `shouldBe` [group]

    it "archiveCategoryGroup/archiveCategory set archived_at" $ \conn -> do
      group <- insertCategoryGroup conn "Old Group" >>= expectRight
      cat <- insertCategory conn (group.id) "Old Category" >>= expectRight

      archiveCategoryGroup conn (group.id)
      archiveCategory conn (cat.id)

      groupsAfter <- listCategoryGroups conn
      catsAfter <- listCategories conn
      map isArchivedGroup groupsAfter `shouldBe` [True]
      map isArchivedCategory catsAfter `shouldBe` [True]

    it "unarchiveCategoryGroup/unarchiveCategory clear archived_at" $ \conn -> do
      group <- insertCategoryGroup conn "Old Group" >>= expectRight
      cat <- insertCategory conn (group.id) "Old Category" >>= expectRight
      archiveCategoryGroup conn (group.id)
      archiveCategory conn (cat.id)

      unarchiveCategoryGroup conn (group.id)
      unarchiveCategory conn (cat.id)

      groupsAfter <- listCategoryGroups conn
      catsAfter <- listCategories conn
      map isArchivedGroup groupsAfter `shouldBe` [False]
      map isArchivedCategory catsAfter `shouldBe` [False]

    it "rejects a new category in an already-archived group" $ \conn -> do
      group <- insertCategoryGroup conn "Old Group" >>= expectRight
      archiveCategoryGroup conn (group.id)
      result <- insertCategory conn (group.id) "Rent"
      result `shouldBe` Left ArchivedCategoryGroup
      inGroup <- listCategoriesInGroup conn (group.id)
      inGroup `shouldBe` []

module Db.CategorySpec (spec) where

import Data.Either (fromRight)
import Db.Category
  ( archiveCategory
  , archiveCategoryGroup
  , archiveCategoryGroupIfEmpty
  , archiveCategoryIfNoActiveRecurringRules
  , insertCategory
  , insertCategoryGroup
  , listCategories
  , listCategoriesInGroup
  , listCategoryGroups
  , unarchiveCategory
  , unarchiveCategoryGroup
  )
import Db.Recurring (archiveRecurringRule, insertRecurringRule)
import Db.Setup (expectRight, withTestDb)
import Domain.Category (isArchivedCategory, isArchivedGroup)
import Domain.Error
  ( DomainError
      ( ArchivedCategoryGroup
      , CategoryGroupHasActiveCategories
      , CategoryHasActiveRecurringRules
      , EmptyName
      )
  )
import Domain.Recurring (RecurringRuleDraft (..), mkRecurringSchedule)
import Domain.Types (CategoryGroupId (CategoryGroupId), CategoryId, RecurringCadence (CadenceMonthly), cents, mkDayOfMonth, mkPositiveCents)
import Test.Hspec

-- | A minimal, already-valid 'RecurringRuleDraft' targeting @cid@ — same
-- "recurse on the unreachable Left" fallback convention as
-- 'Db.RecurringSpec.draft', just for the one shape this module needs.
simpleRuleDraft :: CategoryId -> RecurringRuleDraft
simpleRuleDraft cid =
  RecurringRuleDraft "Netflix" "Netflix" cid (toPositiveCents (cents 1500)) toSchedule (toDayOfMonth 15) False
  where
    toPositiveCents c = fromRight (toPositiveCents (cents 1)) (mkPositiveCents c)
    toDayOfMonth d = fromRight (toDayOfMonth 1) (mkDayOfMonth d)
    toSchedule = fromRight toSchedule (mkRecurringSchedule CadenceMonthly Nothing)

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

      cat1 <- insertCategory conn group.id "Rent" >>= expectRight
      cat2 <- insertCategory conn group.id "Utilities" >>= expectRight
      cat1.name `shouldBe` "Rent"

      inGroup <- listCategoriesInGroup conn group.id
      inGroup `shouldBe` [cat1, cat2]

      allCats <- listCategories conn
      allCats `shouldBe` [cat1, cat2]

      groups <- listCategoryGroups conn
      groups `shouldBe` [group]

    it "archiveCategoryGroup/archiveCategory set archived_at" $ \conn -> do
      group <- insertCategoryGroup conn "Old Group" >>= expectRight
      cat <- insertCategory conn group.id "Old Category" >>= expectRight

      archiveCategoryGroup conn group.id
      archiveCategory conn cat.id

      groupsAfter <- listCategoryGroups conn
      catsAfter <- listCategories conn
      map isArchivedGroup groupsAfter `shouldBe` [True]
      map isArchivedCategory catsAfter `shouldBe` [True]

    it "unarchiveCategoryGroup/unarchiveCategory clear archived_at" $ \conn -> do
      group <- insertCategoryGroup conn "Old Group" >>= expectRight
      cat <- insertCategory conn group.id "Old Category" >>= expectRight
      archiveCategoryGroup conn group.id
      archiveCategory conn cat.id

      unarchiveCategoryGroup conn group.id
      unarchiveCategory conn cat.id

      groupsAfter <- listCategoryGroups conn
      catsAfter <- listCategories conn
      map isArchivedGroup groupsAfter `shouldBe` [False]
      map isArchivedCategory catsAfter `shouldBe` [False]

    it "rejects a new category in an already-archived group" $ \conn -> do
      group <- insertCategoryGroup conn "Old Group" >>= expectRight
      archiveCategoryGroup conn group.id
      result <- insertCategory conn group.id "Rent"
      result `shouldBe` Left ArchivedCategoryGroup
      inGroup <- listCategoriesInGroup conn group.id
      inGroup `shouldBe` []

    it "rejects a new category in a group that doesn't exist at all (AUDIT-22)" $ \conn -> do
      result <- insertCategory conn (CategoryGroupId 999999) "Rent"
      result `shouldBe` Left ArchivedCategoryGroup
      allCats <- listCategories conn
      allCats `shouldBe` []

    describe "archiveCategoryGroupIfEmpty (AUDIT-22)" $ do
      it "archives a group with no categories at all" $ \conn -> do
        group <- insertCategoryGroup conn "Empty Group" >>= expectRight
        result <- archiveCategoryGroupIfEmpty conn group.id
        result `shouldBe` Right ()
        groupsAfter <- listCategoryGroups conn
        map isArchivedGroup groupsAfter `shouldBe` [True]

      it "archives a group whose only categories are already archived" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Old Category" >>= expectRight
        archiveCategory conn cat.id
        result <- archiveCategoryGroupIfEmpty conn group.id
        result `shouldBe` Right ()

      it "rejects archiving a group that still has an active category, leaving it unarchived" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        _ <- insertCategory conn group.id "Rent" >>= expectRight
        result <- archiveCategoryGroupIfEmpty conn group.id
        result `shouldBe` Left CategoryGroupHasActiveCategories
        groupsAfter <- listCategoryGroups conn
        map isArchivedGroup groupsAfter `shouldBe` [False]

    describe "archiveCategoryIfNoActiveRecurringRules (AUDIT-34)" $ do
      it "archives a category with no recurring rules targeting it" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        result <- archiveCategoryIfNoActiveRecurringRules conn cat.id
        result `shouldBe` Right ()
        catsAfter <- listCategories conn
        map isArchivedCategory catsAfter `shouldBe` [True]

      it "rejects archiving a category an active recurring rule still targets, leaving it unarchived" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        _ <- insertRecurringRule conn (simpleRuleDraft cat.id) >>= expectRight
        result <- archiveCategoryIfNoActiveRecurringRules conn cat.id
        result `shouldBe` Left CategoryHasActiveRecurringRules
        catsAfter <- listCategories conn
        map isArchivedCategory catsAfter `shouldBe` [False]

      it "archives the category once the only rule targeting it is itself archived" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        rule <- insertRecurringRule conn (simpleRuleDraft cat.id) >>= expectRight
        archiveRecurringRule conn rule.id
        result <- archiveCategoryIfNoActiveRecurringRules conn cat.id
        result `shouldBe` Right ()
        catsAfter <- listCategories conn
        map isArchivedCategory catsAfter `shouldBe` [True]

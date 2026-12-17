module Db.CategorySpec (spec) where

import Control.Exception (try)
import Data.Either (fromRight)
import Data.Maybe (fromMaybe)
import Database.SQLite.Simple (Only (Only), execute, execute_)
import Db.Assignment (setAssignment)
import Db.Budget (archiveCategoryIfClean)
import Db.Category
  ( archiveCategoryGroupIfEmpty
  , insertCategory
  , insertCategoryGroup
  , listCategories
  , listCategoriesInGroup
  , listCategoryGroups
  , renameCategory
  , renameCategoryGroup
  , reorderCategory
  , reorderCategoryGroup
  , setCategoryRolloverPolicy
  , unarchiveCategory
  , unarchiveCategoryGroup
  )
import Db.Category.Internal (archiveCategory, archiveCategoryGroup)
import Db.Error (CorruptDatabaseRow (..))
import Db.Handle (DbConn, wrapDbConn)
import Db.Recurring (archiveRecurringRule, insertRecurringRule)
import Db.Setup (expectRight, withTestDb, withTestDbConn)
import Domain.Category
  ( Category
  , GroupRole (SavingsGoalsGroup, StandardGroup)
  , ReorderDirection (MoveDown, MoveUp)
  , isArchivedCategory
  , isArchivedGroup
  )
import Domain.Error
  ( DomainError
      ( ArchivedCategoryGroup
      , CategoryGroupHasActiveCategories
      , CategoryHasActiveRecurringRules
      , CategoryHasNonZeroBalance
      , EmptyName
      , UnknownCategoryGroupId
      )
  )
import Domain.Recurring (RecurringRuleDraft (..), mkRecurringSchedule)
import Domain.Settings (OverspendPolicy (..), SurplusPolicy (..), mkSurplusPolicy)
import Domain.Types
  ( CategoryGroupId (CategoryGroupId)
  , CategoryId (CategoryId)
  , Cents
  , RecurringCadence (CadenceMonthly)
  , YearMonth
  , cents
  , mkDayOfMonth
  , mkPositiveCents
  , mkYearMonth
  , zeroCents
  )
import Test.Hspec

-- | The one month every test in this module's @archiveCategoryIfClean@
-- block treats as "today" — arbitrary, just fixed so every test shares
-- the same reference point. Same "recurse on the unreachable Left"
-- fallback convention as 'simpleRuleDraft' (CLAUDE.md "Total functions
-- only" — no 'Prelude.error', even in a test fixture).
testMonth :: YearMonth
testMonth = fromRight testMonth (mkYearMonth 2026 1)

-- | A capped 'SurplusPolicy' for a non-negative @cap@ (AUDIT-36 sealed
-- 'Domain.Settings.CapCarryAt' to a read-only pattern, so only
-- 'mkSurplusPolicy' can build one) — same "recurse on the unreachable
-- Left" fallback convention as 'testMonth'.
unsafeCapCarryAt :: Cents -> SurplusPolicy
unsafeCapCarryAt c = fromRight (unsafeCapCarryAt zeroCents) (mkSurplusPolicy "cap_carry_at" (Just c))

-- | A minimal, already-valid 'RecurringRuleDraft' targeting @cid@ — same
-- "recurse on the unreachable Left" fallback convention as
-- 'Db.RecurringSpec.draft', just for the one shape this module needs.
simpleRuleDraft :: CategoryId -> RecurringRuleDraft
simpleRuleDraft cid =
  RecurringRuleDraft "Netflix" "Netflix" cid (toPositiveCents (cents 1500)) toSchedule (toDayOfMonth 15) False
  where
    toPositiveCents c = fromMaybe (toPositiveCents (cents 1)) (mkPositiveCents c)
    toDayOfMonth d = fromRight (toDayOfMonth 1) (mkDayOfMonth d)
    toSchedule = fromRight toSchedule (mkRecurringSchedule CadenceMonthly Nothing)

spec :: Spec
spec = do
  around withTestDbConn $
    describe "Db.Category" $ do
      categorySpecBody
  corruptCategorySurplusSpec

categorySpecBody :: SpecWith DbConn
categorySpecBody = do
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

    it "gives a freshly-inserted \"Savings Goals\" group SavingsGoalsGroup, round-tripped through listCategoryGroups (AUDIT-46)" $ \conn -> do
      group <- insertCategoryGroup conn "Savings Goals" >>= expectRight
      group.role `shouldBe` SavingsGoalsGroup
      [persisted] <- listCategoryGroups conn
      persisted.role `shouldBe` SavingsGoalsGroup

    it "keeps a group's GroupRole independent of a later rename, in either direction (AUDIT-46, DECISIONS.md §18.3)" $ \conn -> do
      savings <- insertCategoryGroup conn "Savings Goals" >>= expectRight
      standard <- insertCategoryGroup conn "Fixed Costs" >>= expectRight

      -- Renaming the savings group away from "Savings Goals" (e.g. to
      -- the Dutch "Spaarpotjes") must not silently disable the
      -- savings-vs-envelope parity check.
      _ <- renameCategoryGroup conn savings.id "Spaarpotjes" >>= expectRight
      -- Renaming an ordinary group *to* "Savings Goals" must not
      -- retroactively flip it into the one parity-check group either —
      -- GroupRole is set once, at creation/backfill, never re-derived.
      _ <- renameCategoryGroup conn standard.id "Savings Goals" >>= expectRight

      groups <- listCategoryGroups conn
      [renamedSavings] <- pure (filter ((== savings.id) . (.id)) groups)
      [renamedStandard] <- pure (filter ((== standard.id) . (.id)) groups)
      renamedSavings.name `shouldBe` "Spaarpotjes"
      renamedSavings.role `shouldBe` SavingsGoalsGroup
      renamedStandard.name `shouldBe` "Savings Goals"
      renamedStandard.role `shouldBe` StandardGroup

    it "a freshly-inserted category has no Step SET-2 rollover policy override" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      cat <- insertCategory conn group.id "Rent" >>= expectRight
      cat.overspendOverride `shouldBe` Nothing
      cat.surplusOverride `shouldBe` Nothing

    it "setCategoryRolloverPolicy round-trips an overspend override through listCategories" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      cat <- insertCategory conn group.id "Freelance Reimbursements" >>= expectRight

      setCategoryRolloverPolicy conn cat.id (Just CarryCategoryDebt) Nothing

      [cat'] <- listCategories conn
      cat'.overspendOverride `shouldBe` Just CarryCategoryDebt
      cat'.surplusOverride `shouldBe` Nothing

    it "setCategoryRolloverPolicy round-trips a capped surplus override through listCategories" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      cat <- insertCategory conn group.id "Groceries" >>= expectRight

      setCategoryRolloverPolicy conn cat.id Nothing (Just (unsafeCapCarryAt (cents 5000)))

      [cat'] <- listCategories conn
      cat'.overspendOverride `shouldBe` Nothing
      cat'.surplusOverride `shouldBe` Just (unsafeCapCarryAt (cents 5000))

    it "setCategoryRolloverPolicy clears a previously-set override when passed Nothing again" $ \conn -> do
      group <- insertCategoryGroup conn "Fixed Costs" >>= expectRight
      cat <- insertCategory conn group.id "Rent" >>= expectRight

      setCategoryRolloverPolicy conn cat.id (Just StrictRtaReset) (Just SweepToRta)
      setCategoryRolloverPolicy conn cat.id Nothing Nothing

      [cat'] <- listCategories conn
      cat'.overspendOverride `shouldBe` Nothing
      cat'.surplusOverride `shouldBe` Nothing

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
      result `shouldBe` Left (UnknownCategoryGroupId (CategoryGroupId 999999))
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

    describe "archiveCategoryIfClean (AUDIT-22/34, Wave 3 audit follow-up)" $ do
      it "archives a category with no recurring rules targeting it and a zero balance" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        result <- archiveCategoryIfClean conn testMonth cat.id
        result `shouldBe` Right ()
        catsAfter <- listCategories conn
        map isArchivedCategory catsAfter `shouldBe` [True]

      it "rejects archiving a category with a non-zero balance in the given month, leaving it unarchived" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        setAssignment conn cat.id testMonth (cents 5000)
        result <- archiveCategoryIfClean conn testMonth cat.id
        result `shouldBe` Left CategoryHasNonZeroBalance
        catsAfter <- listCategories conn
        map isArchivedCategory catsAfter `shouldBe` [False]

      it "rejects archiving a category with a zero balance now but a non-zero one already assigned in a later month" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        let laterMonth = fromRight testMonth (mkYearMonth 2026 2)
        setAssignment conn cat.id laterMonth (cents 5000)
        result <- archiveCategoryIfClean conn testMonth cat.id
        result `shouldBe` Left CategoryHasNonZeroBalance
        catsAfter <- listCategories conn
        map isArchivedCategory catsAfter `shouldBe` [False]

      it "rejects archiving a category an active recurring rule still targets, leaving it unarchived" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        _ <- insertRecurringRule conn (simpleRuleDraft cat.id) >>= expectRight
        result <- archiveCategoryIfClean conn testMonth cat.id
        result `shouldBe` Left CategoryHasActiveRecurringRules
        catsAfter <- listCategories conn
        map isArchivedCategory catsAfter `shouldBe` [False]

      it "archives the category once the only rule targeting it is itself archived" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Rent" >>= expectRight
        rule <- insertRecurringRule conn (simpleRuleDraft cat.id) >>= expectRight
        archiveRecurringRule conn rule.id
        result <- archiveCategoryIfClean conn testMonth cat.id
        result `shouldBe` Right ()
        catsAfter <- listCategories conn
        map isArchivedCategory catsAfter `shouldBe` [True]

    describe "renameCategoryGroup/renameCategory (Track UX Step UX-1)" $ do
      it "renames a category group to a valid name" $ \conn -> do
        group <- insertCategoryGroup conn "Old Name" >>= expectRight
        result <- renameCategoryGroup conn group.id "New Name"
        result `shouldBe` Right ()
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["New Name"]

      it "rejects renaming a category group to an empty name, leaving it unchanged" $ \conn -> do
        group <- insertCategoryGroup conn "Old Name" >>= expectRight
        result <- renameCategoryGroup conn group.id ""
        result `shouldBe` Left (EmptyName "category group")
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["Old Name"]

      it "renames a category to a valid name" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Old Name" >>= expectRight
        result <- renameCategory conn cat.id "New Name"
        result `shouldBe` Right ()
        catsAfter <- listCategories conn
        map (.name) catsAfter `shouldBe` ["New Name"]

      it "rejects renaming a category to a whitespace-only name, leaving it unchanged" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat <- insertCategory conn group.id "Old Name" >>= expectRight
        result <- renameCategory conn cat.id "   "
        result `shouldBe` Left (EmptyName "category")
        catsAfter <- listCategories conn
        map (.name) catsAfter `shouldBe` ["Old Name"]

    describe "reorderCategoryGroup/reorderCategory (Track UX Step UX-1)" $ do
      it "swaps sort_order with the previous sibling on MoveUp" $ \conn -> do
        _ <- insertCategoryGroup conn "First" >>= expectRight
        g2 <- insertCategoryGroup conn "Second" >>= expectRight
        reorderCategoryGroup conn g2.id MoveUp
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["Second", "First"]

      it "swaps sort_order with the next sibling on MoveDown" $ \conn -> do
        g1 <- insertCategoryGroup conn "First" >>= expectRight
        _ <- insertCategoryGroup conn "Second" >>= expectRight
        reorderCategoryGroup conn g1.id MoveDown
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["Second", "First"]

      it "is a no-op moving the first group up" $ \conn -> do
        g1 <- insertCategoryGroup conn "First" >>= expectRight
        _ <- insertCategoryGroup conn "Second" >>= expectRight
        reorderCategoryGroup conn g1.id MoveUp
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["First", "Second"]

      it "is a no-op moving the last group down" $ \conn -> do
        _ <- insertCategoryGroup conn "First" >>= expectRight
        g2 <- insertCategoryGroup conn "Second" >>= expectRight
        reorderCategoryGroup conn g2.id MoveDown
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["First", "Second"]

      it "is a no-op for an unknown group id" $ \conn -> do
        _ <- insertCategoryGroup conn "First" >>= expectRight
        reorderCategoryGroup conn (CategoryGroupId 999999) MoveUp
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["First"]

      it "swaps a category's sort_order with its sibling in the same group" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        _ <- insertCategory conn group.id "First" >>= expectRight
        cat2 <- insertCategory conn group.id "Second" >>= expectRight
        reorderCategory conn cat2.id MoveUp
        catsAfter <- listCategoriesInGroup conn group.id
        map (.name) catsAfter `shouldBe` ["Second", "First"]

      it "is a no-op moving the first category in a group up" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        cat1 <- insertCategory conn group.id "First" >>= expectRight
        _ <- insertCategory conn group.id "Second" >>= expectRight
        reorderCategory conn cat1.id MoveUp
        catsAfter <- listCategoriesInGroup conn group.id
        map (.name) catsAfter `shouldBe` ["First", "Second"]

      it "is a no-op moving the last category in a group down" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        _ <- insertCategory conn group.id "First" >>= expectRight
        cat2 <- insertCategory conn group.id "Second" >>= expectRight
        reorderCategory conn cat2.id MoveDown
        catsAfter <- listCategoriesInGroup conn group.id
        map (.name) catsAfter `shouldBe` ["First", "Second"]

      it "is a no-op for an unknown category id" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        _ <- insertCategory conn group.id "First" >>= expectRight
        reorderCategory conn (CategoryId 999999) MoveUp
        catsAfter <- listCategoriesInGroup conn group.id
        map (.name) catsAfter `shouldBe` ["First"]

      it "UX1-01: MoveUp skips an archived middle sibling group, swapping directly with the next active one" $ \conn -> do
        _ <- insertCategoryGroup conn "A" >>= expectRight
        gB <- insertCategoryGroup conn "B" >>= expectRight
        gC <- insertCategoryGroup conn "C" >>= expectRight
        archiveCategoryGroup conn gB.id
        reorderCategoryGroup conn gC.id MoveUp
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["C", "B", "A"]

      it "UX1-01: reordering an already-archived group is a no-op" $ \conn -> do
        _ <- insertCategoryGroup conn "A" >>= expectRight
        gB <- insertCategoryGroup conn "B" >>= expectRight
        _ <- insertCategoryGroup conn "C" >>= expectRight
        archiveCategoryGroup conn gB.id
        reorderCategoryGroup conn gB.id MoveUp
        reorderCategoryGroup conn gB.id MoveDown
        groupsAfter <- listCategoryGroups conn
        map (.name) groupsAfter `shouldBe` ["A", "B", "C"]

      it "UX1-01: MoveUp skips an archived middle sibling category, swapping directly with the next active one" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        _ <- insertCategory conn group.id "A" >>= expectRight
        catB <- insertCategory conn group.id "B" >>= expectRight
        catC <- insertCategory conn group.id "C" >>= expectRight
        archiveCategory conn catB.id
        reorderCategory conn catC.id MoveUp
        catsAfter <- listCategoriesInGroup conn group.id
        map (.name) catsAfter `shouldBe` ["C", "B", "A"]

      it "UX1-01: reordering an already-archived category is a no-op" $ \conn -> do
        group <- insertCategoryGroup conn "Group" >>= expectRight
        _ <- insertCategory conn group.id "A" >>= expectRight
        catB <- insertCategory conn group.id "B" >>= expectRight
        _ <- insertCategory conn group.id "C" >>= expectRight
        archiveCategory conn catB.id
        reorderCategory conn catB.id MoveUp
        reorderCategory conn catB.id MoveDown
        catsAfter <- listCategoriesInGroup conn group.id
        map (.name) catsAfter `shouldBe` ["A", "B", "C"]

-- | 'Db.Category.resolveSurplusOverride' (AUDIT-45-F2, AUDIT-45-F3):
-- the migrated schema's own composite @CHECK@ on @categories@ already
-- rules out a corrupt @(surplus_policy, surplus_cap_cents)@ pairing at
-- insert\/update time, so reaching the defensive 'CorruptDatabaseRow'
-- guard needs a throwaway, @CHECK@-free replacement table — same trick
-- 'Db.ForecastSpec.corruptForecastRowSpec' and
-- 'Db.TransactionSpec.corruptRowSpec' already use. Uses 'withTestDb'
-- (a raw 'Database.SQLite.Simple.Connection') rather than this
-- module's own 'Db.Setup.withTestDbConn', since only a raw connection
-- can run the @DROP TABLE@\/@CREATE TABLE@\/@UPDATE@ needed to corrupt
-- a row underneath the real schema's own guards.
corruptCategorySurplusSpec :: Spec
corruptCategorySurplusSpec =
  describe "assembleCategory / resolveSurplusOverride (AUDIT-45-F2)" $ do
    it "throws CorruptDatabaseRow { table = \"categories\" } on (surplus_policy = NULL, surplus_cap_cents = -1)" $
      withTestDb $ \conn -> do
        dbConn <- corruptedCategoryConn conn
        group <- insertCategoryGroup dbConn "Bills" >>= expectRight
        cat <- insertCategory dbConn group.id "Rent" >>= expectRight
        execute conn "UPDATE categories SET surplus_policy = NULL, surplus_cap_cents = -1 WHERE id = ?" (Only cat.id)
        result <- try (listCategories dbConn) :: IO (Either CorruptDatabaseRow [Category])
        result `shouldSatisfy` isLeftCorruptOn "categories"

    it "throws CorruptDatabaseRow { table = \"categories\" } on (surplus_policy = 'cap_carry_at', surplus_cap_cents = -1)" $
      withTestDb $ \conn -> do
        dbConn <- corruptedCategoryConn conn
        group <- insertCategoryGroup dbConn "Bills" >>= expectRight
        cat <- insertCategory dbConn group.id "Rent" >>= expectRight
        execute conn "UPDATE categories SET surplus_policy = 'cap_carry_at', surplus_cap_cents = -1 WHERE id = ?" (Only cat.id)
        result <- try (listCategories dbConn) :: IO (Either CorruptDatabaseRow [Category])
        result `shouldSatisfy` isLeftCorruptOn "categories"
  where
    isLeftCorruptOn expectedTable (Left err) = err.table == expectedTable
    isLeftCorruptOn _ (Right _)              = False

    -- | Drops the real @categories@ table's composite coupling @CHECK@
    -- (keeping every column, and the @category_groups@ foreign key, so
    -- 'insertCategoryGroup'\/'insertCategory' keep working unmodified)
    -- so a later raw 'execute' can write the otherwise-unreachable
    -- corrupt pairing straight past it.
    corruptedCategoryConn conn = do
      execute_ conn "DROP TABLE categories"
      execute_
        conn
        "CREATE TABLE categories \
        \(id INTEGER PRIMARY KEY, group_id INTEGER NOT NULL REFERENCES category_groups (id) ON DELETE RESTRICT, \
        \name TEXT NOT NULL, sort_order INTEGER NOT NULL DEFAULT 0, overspend_policy TEXT, \
        \surplus_policy TEXT, surplus_cap_cents INTEGER, archived_at TEXT)"
      pure (wrapDbConn conn)

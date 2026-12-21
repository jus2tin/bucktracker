-- | The 'CategoryGroup' and 'Category' domain types and their smart
-- constructors, mirroring 'Domain.Account' (DECISIONS.md §8, M-10).
module Domain.Category
  ( CategoryGroup
  , mkCategoryGroup
  , unsafeCategoryGroupCtor
  , GroupRole (..)
  , inferGroupRoleFromName
  , Category
  , mkCategory
  , unsafeCategoryCtor
  , isArchivedGroup
  , isArchivedCategory
  , ReorderDirection (..)
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Domain.Error (DomainError)
import Domain.Settings (OverspendPolicy, SurplusPolicy)
import Domain.Types (CategoryGroupId, CategoryId)
import Domain.Validation (nonEmptyName)
import GHC.Records (HasField (getField))

-- | Whether a 'CategoryGroup' is this ledger's one Dutch *Spaarpotjes*
-- savings group (AUDIT-46) — an explicit, persisted flag
-- (@migrations\/0003_category_group_role.sql@'s @is_savings_group@
-- column) rather than matching the English string @"Savings Goals"@ on
-- every budget read ('Api.Budget.savingsParity', formerly
-- @savingsGoalsGroupName@), so renaming the group (e.g. to
-- @"Spaarpotjes"@) never silently disables the savings-vs-envelope
-- parity check (DECISIONS.md §18.3).
data GroupRole = StandardGroup | SavingsGoalsGroup
  deriving stock (Eq, Show)

-- | The one-time heuristic that decides a *freshly created* group's own
-- 'GroupRole' — matches @"Savings Goals"@ case-insensitively, mirroring
-- @migrations\/0003_category_group_role.sql@'s own backfill for
-- already-persisted rows, so a ledger created before or after that
-- migration lands on the same role for the same name. Never re-run
-- after creation: once set, the column is independent of any later
-- rename.
inferGroupRoleFromName :: Text -> GroupRole
inferGroupRoleFromName name
  | Text.toCaseFold name == Text.toCaseFold "Savings Goals" = SavingsGoalsGroup
  | otherwise = StandardGroup

-- | @archivedAt@: soft delete (DECISIONS.md §7), same as
-- 'Domain.Account.Account'. The constructor and @_cg*@ fields are
-- unexported; read via the @HasField@ instances below
-- (@OverloadedRecordDot@).
data CategoryGroup = CategoryGroup
  { _cgId         :: CategoryGroupId
  , _cgName       :: Text
  , _cgArchivedAt :: Maybe UTCTime
  , _cgSortOrder  :: Int
  , _cgRole       :: GroupRole
  } deriving stock (Eq, Show)

instance HasField "id" CategoryGroup CategoryGroupId where
  {-# INLINE getField #-}
  getField CategoryGroup {_cgId = x} = x

instance HasField "name" CategoryGroup Text where
  {-# INLINE getField #-}
  getField CategoryGroup {_cgName = x} = x

instance HasField "archivedAt" CategoryGroup (Maybe UTCTime) where
  {-# INLINE getField #-}
  getField CategoryGroup {_cgArchivedAt = x} = x

-- | Display order among sibling groups (Track UX Step UX-1) — lower
-- sorts first. Backfilled to the group's own id on creation
-- (migrations/0006_ux_ordering_and_reconciled_at.sql), then only ever
-- changed in place by 'Db.Category.reorderCategoryGroup'.
instance HasField "sortOrder" CategoryGroup Int where
  {-# INLINE getField #-}
  getField CategoryGroup {_cgSortOrder = x} = x

instance HasField "role" CategoryGroup GroupRole where
  {-# INLINE getField #-}
  getField CategoryGroup {_cgRole = x} = x

mkCategoryGroup :: CategoryGroupId -> Text -> Either DomainError CategoryGroup
mkCategoryGroup gid name =
  (\n -> CategoryGroup gid n Nothing 0 (inferGroupRoleFromName n)) <$> nonEmptyName "category group" name

-- | The real 'CategoryGroup' constructor, exported only so
-- "Domain.Internal.Reconstruct" can rebuild one from data that's
-- already valid (AUDIT-48, mirroring 'Domain.Account.unsafeAccountCtor').
unsafeCategoryGroupCtor :: CategoryGroupId -> Text -> Maybe UTCTime -> Int -> GroupRole -> CategoryGroup
unsafeCategoryGroupCtor = CategoryGroup

isArchivedGroup :: CategoryGroup -> Bool
isArchivedGroup cg = case cg.archivedAt of
  Just _  -> True
  Nothing -> False

-- | A category, always part of exactly one 'CategoryGroup' (two levels,
-- see DECISIONS.md §3). The constructor and @_cat*@ fields are
-- unexported; read via the @HasField@ instances below
-- (@OverloadedRecordDot@).
data Category = Category
  { _catId                :: CategoryId
  , _catGroupId           :: CategoryGroupId
  , _catName              :: Text
  , _catArchivedAt        :: Maybe UTCTime
  , _catSortOrder         :: Int
  , _catOverspendOverride :: Maybe OverspendPolicy
  , _catSurplusOverride   :: Maybe SurplusPolicy
  } deriving stock (Eq, Show)

instance HasField "id" Category CategoryId where
  {-# INLINE getField #-}
  getField Category {_catId = x} = x

instance HasField "groupId" Category CategoryGroupId where
  {-# INLINE getField #-}
  getField Category {_catGroupId = x} = x

instance HasField "name" Category Text where
  {-# INLINE getField #-}
  getField Category {_catName = x} = x

instance HasField "archivedAt" Category (Maybe UTCTime) where
  {-# INLINE getField #-}
  getField Category {_catArchivedAt = x} = x

-- | Display order among sibling categories *within the same group*
-- (Track UX Step UX-1) — see 'Domain.Category.CategoryGroup'’s own
-- @sortOrder@ field for the same reasoning.
instance HasField "sortOrder" Category Int where
  {-# INLINE getField #-}
  getField Category {_catSortOrder = x} = x

-- | A category's own override of the user's default overspend policy
-- (Step SET-2) — 'Nothing' means "use 'Domain.Settings.UserSettings'’s
-- own 'Domain.Settings.defaultOverspendPolicy'", resolved by
-- 'Domain.Budget.effectivePolicy'.
instance HasField "overspendOverride" Category (Maybe OverspendPolicy) where
  {-# INLINE getField #-}
  getField Category {_catOverspendOverride = x} = x

-- | Like @overspendOverride@, for the user's default surplus policy.
instance HasField "surplusOverride" Category (Maybe SurplusPolicy) where
  {-# INLINE getField #-}
  getField Category {_catSurplusOverride = x} = x

mkCategory :: CategoryId -> CategoryGroupId -> Text -> Either DomainError Category
mkCategory cid gid name =
  (\n -> Category cid gid n Nothing 0 Nothing Nothing) <$> nonEmptyName "category" name

-- | The real 'Category' constructor, exported only so
-- "Domain.Internal.Reconstruct" can rebuild one from data that's
-- already valid (AUDIT-48, mirroring 'Domain.Account.unsafeAccountCtor').
unsafeCategoryCtor :: CategoryId -> CategoryGroupId -> Text -> Maybe UTCTime -> Int -> Maybe OverspendPolicy -> Maybe SurplusPolicy -> Category
unsafeCategoryCtor = Category

isArchivedCategory :: Category -> Bool
isArchivedCategory cat = case cat.archivedAt of
  Just _  -> True
  Nothing -> False

-- | Which neighbor 'Db.Category.reorderCategoryGroup'\/'Db.Category.reorderCategory'
-- swaps @sortOrder@ with (Track UX Step UX-1) — a no-op, not an error,
-- when the target is already first ('MoveUp') or last ('MoveDown').
data ReorderDirection = MoveUp | MoveDown deriving stock (Eq, Show)

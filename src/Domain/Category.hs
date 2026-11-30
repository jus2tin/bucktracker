{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The 'CategoryGroup' and 'Category' domain types and their smart
-- constructors, mirroring 'Domain.Account' (DECISIONS.md §8, M-10).
module Domain.Category
  ( CategoryGroup
  , mkCategoryGroup
  , unsafeReconstructCategoryGroup
  , Category
  , mkCategory
  , unsafeReconstructCategory
  , isArchivedGroup
  , isArchivedCategory
  ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Domain.Error (DomainError)
import Domain.Types (CategoryGroupId, CategoryId)
import Domain.Validation (nonEmptyName)
import GHC.Records (HasField (getField))

-- | @archivedAt@: soft delete (DECISIONS.md §7), same as
-- 'Domain.Account.Account'. The constructor and @_cg*@ fields are
-- unexported; read via the 'HasField' instances below
-- ('OverloadedRecordDot').
data CategoryGroup = CategoryGroup
  { _cgId         :: CategoryGroupId
  , _cgName       :: Text
  , _cgArchivedAt :: Maybe UTCTime
  } deriving stock (Eq, Show)

instance HasField "id" CategoryGroup CategoryGroupId where
  getField CategoryGroup {_cgId = x} = x

instance HasField "name" CategoryGroup Text where
  getField CategoryGroup {_cgName = x} = x

instance HasField "archivedAt" CategoryGroup (Maybe UTCTime) where
  getField CategoryGroup {_cgArchivedAt = x} = x

mkCategoryGroup :: CategoryGroupId -> Text -> Either DomainError CategoryGroup
mkCategoryGroup gid name =
  (\n -> CategoryGroup gid n Nothing) <$> nonEmptyName "category group" name

-- | Rebuilds a 'CategoryGroup' from data that's already valid — see
-- 'Domain.Account.unsafeReconstructAccount' for why this exists instead
-- of exporting the raw constructor (DECISIONS.md §8, M-10).
unsafeReconstructCategoryGroup :: CategoryGroupId -> Text -> Maybe UTCTime -> CategoryGroup
unsafeReconstructCategoryGroup = CategoryGroup

isArchivedGroup :: CategoryGroup -> Bool
isArchivedGroup cg = case cg.archivedAt of
  Just _  -> True
  Nothing -> False

-- | A category, always part of exactly one 'CategoryGroup' (two levels,
-- see DECISIONS.md §3). The constructor and @_cat*@ fields are
-- unexported; read via the 'HasField' instances below
-- ('OverloadedRecordDot').
data Category = Category
  { _catId         :: CategoryId
  , _catGroupId    :: CategoryGroupId
  , _catName       :: Text
  , _catArchivedAt :: Maybe UTCTime
  } deriving stock (Eq, Show)

instance HasField "id" Category CategoryId where
  getField Category {_catId = x} = x

instance HasField "groupId" Category CategoryGroupId where
  getField Category {_catGroupId = x} = x

instance HasField "name" Category Text where
  getField Category {_catName = x} = x

instance HasField "archivedAt" Category (Maybe UTCTime) where
  getField Category {_catArchivedAt = x} = x

mkCategory :: CategoryId -> CategoryGroupId -> Text -> Either DomainError Category
mkCategory cid gid name =
  (\n -> Category cid gid n Nothing) <$> nonEmptyName "category" name

-- | Rebuilds a 'Category' from data that's already valid — see
-- 'Domain.Account.unsafeReconstructAccount' for why this exists instead
-- of exporting the raw constructor (DECISIONS.md §8, M-10).
unsafeReconstructCategory :: CategoryId -> CategoryGroupId -> Text -> Maybe UTCTime -> Category
unsafeReconstructCategory = Category

isArchivedCategory :: Category -> Bool
isArchivedCategory cat = case cat.archivedAt of
  Just _  -> True
  Nothing -> False

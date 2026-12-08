-- | Every entity's identity type, plus the generic @Int@-keyed
-- container pair ('IdMap'\/'IdSet') the rest of 'Domain.*' uses instead
-- of an ordinary @Ord@-keyed 'Data.Map.Strict.Map'\/'Data.Set.Set' —
-- breaks the 'Domain.Types' -> 'Domain.Error' -> 'Domain.Types' module
-- cycle that a typed 'Domain.Error.UnknownAccountId' would otherwise
-- need (MOD-1), and lets every per-id bucketing fold in
-- "Domain.Budget"\/"Domain.Report"\/"Domain.Account" key off a plain
-- unboxed 'Int' instead of repeatedly comparing a wrapped 'Data.Int.Int64'.
module Domain.Id
  ( -- * IDs
    AccountId (..)
  , CategoryGroupId (..)
  , CategoryId (..)
  , TransactionId (..)
  , TransferId (..)
  , RecurringRuleId (..)
  , ScenarioId (..)
  , ForecastEventId (..)
  , PayeeRuleId (..)

    -- * Generic entity -> id association
  , HasId (..)

    -- * Int-keyed id maps/sets
  , IdKey (..)
  , IdMap
  , emptyIdMap
  , insertId
  , insertWithId
  , lookupId
  , findWithDefaultId
  , fromListId
  , fromListWithId
  , fromDistinctAscListId
  , idMapElems
  , IdSet
  , emptyIdSet
  , insertIdSet
  , memberIdSet
  , fromListIdSet
  ) where

import Data.Int (Int64)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet

newtype AccountId = AccountId Int64
  deriving stock (Eq, Ord, Show)

newtype CategoryGroupId = CategoryGroupId Int64
  deriving stock (Eq, Ord, Show)

newtype CategoryId = CategoryId Int64
  deriving stock (Eq, Ord, Show)

newtype TransactionId = TransactionId Int64
  deriving stock (Eq, Ord, Show)

newtype TransferId = TransferId Int64
  deriving stock (Eq, Ord, Show)

-- | A 'Domain.Recurring.RecurringRule''s identity.
newtype RecurringRuleId = RecurringRuleId Int64
  deriving stock (Eq, Ord, Show)

-- | A Track F 'Domain.Projection.ForecastScenario''s identity.
newtype ScenarioId = ScenarioId Int64
  deriving stock (Eq, Ord, Show)

-- | A Track F 'Domain.Projection.ForecastEvent''s identity.
newtype ForecastEventId = ForecastEventId Int64
  deriving stock (Eq, Ord, Show)

-- | A Track G 'Domain.Import.Rules.PayeeRule''s identity.
newtype PayeeRuleId = PayeeRuleId Int64
  deriving stock (Eq, Ord, Show)

-- | Generic "this entity's id is that field" association (MOD-1):
-- lets a future generic helper fetch an id off any entity (an
-- 'Domain.Account.Account', a 'Domain.Category.Category', ...) without
-- needing one overload per entity type. The functional dependency
-- (@a -> id@) keeps the id type fully determined by the entity type, so
-- a call site never needs a type annotation to disambiguate. No
-- instance lives here (that would make this module import every entity
-- module it's meant to be a dependency *of* — each entity module gives
-- its own instance instead, the same way it gives its own 'HasField'
-- "id" instance).
class HasId a id | a -> id where
  idOf :: a -> id

-- | Converts one of the id newtypes above to the plain 'Int' an
-- 'IdMap'\/'IdSet' actually keys on. Not exported with its constructor
-- visible to anything outside this module: every instance here simply
-- unwraps the 'Int64' already inside the id, so there is nothing to
-- validate and nothing another module could get wrong by handing it a
-- different id type (the functional-dependency-free class still keeps
-- every instance total and @O(1)@).
class IdKey a where
  idKeyInt :: a -> Int

instance IdKey AccountId where
  idKeyInt (AccountId i) = fromIntegral i

instance IdKey CategoryGroupId where
  idKeyInt (CategoryGroupId i) = fromIntegral i

instance IdKey CategoryId where
  idKeyInt (CategoryId i) = fromIntegral i

instance IdKey TransactionId where
  idKeyInt (TransactionId i) = fromIntegral i

instance IdKey TransferId where
  idKeyInt (TransferId i) = fromIntegral i

instance IdKey RecurringRuleId where
  idKeyInt (RecurringRuleId i) = fromIntegral i

instance IdKey ScenarioId where
  idKeyInt (ScenarioId i) = fromIntegral i

instance IdKey ForecastEventId where
  idKeyInt (ForecastEventId i) = fromIntegral i

instance IdKey PayeeRuleId where
  idKeyInt (PayeeRuleId i) = fromIntegral i

-- | An 'Data.IntMap.Strict.IntMap' keyed by one of the id newtypes
-- above instead of a bare 'Int' — every per-id accumulator in
-- "Domain.Budget"\/"Domain.Report"\/"Domain.Account" (MOD-1) uses this
-- instead of an @Ord id => Map id v@, since comparing two 'Int's is
-- cheaper than comparing two wrapped 'Int64's and 'Data.IntMap.Strict'
-- is already strict in its values.
newtype IdMap id v = IdMap (IntMap.IntMap v)
  deriving stock (Eq, Show)

emptyIdMap :: IdMap id v
emptyIdMap = IdMap IntMap.empty

insertId :: IdKey id => id -> v -> IdMap id v -> IdMap id v
insertId k v (IdMap m) = IdMap (IntMap.insert (idKeyInt k) v m)

insertWithId :: IdKey id => (v -> v -> v) -> id -> v -> IdMap id v -> IdMap id v
insertWithId f k v (IdMap m) = IdMap (IntMap.insertWith f (idKeyInt k) v m)

lookupId :: IdKey id => id -> IdMap id v -> Maybe v
lookupId k (IdMap m) = IntMap.lookup (idKeyInt k) m

findWithDefaultId :: IdKey id => v -> id -> IdMap id v -> v
findWithDefaultId def k (IdMap m) = IntMap.findWithDefault def (idKeyInt k) m

fromListId :: IdKey id => [(id, v)] -> IdMap id v
fromListId kvs = IdMap (IntMap.fromList [(idKeyInt k, v) | (k, v) <- kvs])

fromListWithId :: IdKey id => (v -> v -> v) -> [(id, v)] -> IdMap id v
fromListWithId f kvs = IdMap (IntMap.fromListWith f [(idKeyInt k, v) | (k, v) <- kvs])

-- | @O(n)@ construction from @kvs@ already strictly ascending and
-- distinct by @idKeyInt@ (e.g. grouped consecutive runs of rows a
-- @SELECT ... ORDER BY id@ already delivered in that order) — the
-- caller's responsibility to maintain that order; 'IntMap.fromDistinctAscList'
-- itself does not check it, and a @kvs@ that isn't would silently
-- build a wrong map instead of failing loudly, so only ever call this
-- on an input already known to satisfy it.
fromDistinctAscListId :: IdKey id => [(id, v)] -> IdMap id v
fromDistinctAscListId kvs = IdMap (IntMap.fromDistinctAscList [(idKeyInt k, v) | (k, v) <- kvs])

idMapElems :: IdMap id v -> [v]
idMapElems (IdMap m) = IntMap.elems m

-- | An 'Data.IntSet.IntSet' keyed by one of the id newtypes above —
-- the 'IdSet' counterpart to 'IdMap', for a plain membership check
-- (e.g. "is this category still active") instead of carrying a whole
-- map of units.
newtype IdSet id = IdSet IntSet.IntSet
  deriving stock (Eq, Show)

emptyIdSet :: IdSet id
emptyIdSet = IdSet IntSet.empty

insertIdSet :: IdKey id => id -> IdSet id -> IdSet id
insertIdSet k (IdSet s) = IdSet (IntSet.insert (idKeyInt k) s)

memberIdSet :: IdKey id => id -> IdSet id -> Bool
memberIdSet k (IdSet s) = IntSet.member (idKeyInt k) s

fromListIdSet :: IdKey id => [id] -> IdSet id
fromListIdSet ks = IdSet (IntSet.fromList (map idKeyInt ks))

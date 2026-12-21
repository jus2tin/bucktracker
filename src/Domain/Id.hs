-- | Every entity's identity type, plus the generic @Int@-keyed
-- container pair ('IdMap'\/'IdSet') the rest of 'Domain.*' uses instead
-- of an ordinary @Ord@-keyed 'Data.Map.Strict.Map'\/'Data.Set.Set' —
-- breaks the 'Domain.Types' -> 'Domain.Error' -> 'Domain.Types' module
-- cycle that a typed 'Domain.Error.UnknownAccountId' would otherwise
-- need (MOD-1), and lets every per-id bucketing fold in
-- "Domain.Budget"\/"Domain.Report"\/"Domain.Account" key off a plain
-- unboxed 'Int' instead of repeatedly comparing a wrapped 'Data.Int.Int64'.
module Domain.Id
  ( -- * IDs (AUDIT-48: sealed — constructors are never exported, so the
    -- only way any other module gets one is 'mkPositiveId', a DB-row
    -- decode in "Db.Field", or 'Domain.Internal.Reconstruct')
    AccountId
  , CategoryGroupId
  , CategoryId
  , TransactionId
  , TransferId
  , RecurringRuleId
  , ScenarioId
  , ForecastEventId
  , PayeeRuleId
  , ApiTokenId
  , WebhookId

    -- * Int-keyed id maps/sets
  , IdKey (idKeyInt, idKeyInt64)
  , mkPositiveId
  , unsafeSyntheticId
  , IdMap
  , emptyIdMap
  , singletonId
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

    -- * A composite-key pointwise map (AUDIT-40)
  , MonoidalMap
  , singletonMM
  , lookupMM
  , findWithDefaultMM
  , fromListMM
  ) where

import Data.Int (Int64)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map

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

-- | A 'Domain.Recurring.RecurringRule'’s identity.
newtype RecurringRuleId = RecurringRuleId Int64
  deriving stock (Eq, Ord, Show)

-- | A Track F 'Domain.Projection.ForecastScenario'’s identity.
newtype ScenarioId = ScenarioId Int64
  deriving stock (Eq, Ord, Show)

-- | A Track F 'Domain.Projection.ForecastEvent'’s identity.
newtype ForecastEventId = ForecastEventId Int64
  deriving stock (Eq, Ord, Show)

-- | A Track G 'Domain.Import.Rules.PayeeRule'’s identity.
newtype PayeeRuleId = PayeeRuleId Int64
  deriving stock (Eq, Ord, Show)

-- | A Track 9 'Domain.ApiToken.ApiToken'’s identity.
newtype ApiTokenId = ApiTokenId Int64
  deriving stock (Eq, Ord, Show)

-- | A Track 9 Step API-3 'Domain.Webhook.Webhook'’s identity.
newtype WebhookId = WebhookId Int64
  deriving stock (Eq, Ord, Show)

-- | Converts one of the id newtypes above to the plain 'Int' an
-- 'IdMap'\/'IdSet' actually keys on (@idKeyInt@), or round-trips it
-- through its underlying 'Int64' (@idKeyInt64@\/@unsafeIdFromInt64@,
-- AUDIT-38: the pair 'mkPositiveId' and "Api.Form"'s @AsPositiveId@
-- @deriving via@ instance need). Not exported with its constructor
-- visible to anything outside this module: every instance here simply
-- (un)wraps the 'Int64' already inside the id, so there is nothing to
-- validate and nothing another module could get wrong by handing it a
-- different id type (the functional-dependency-free class still keeps
-- every instance total and @O(1)@).
class IdKey a where
  idKeyInt :: a -> Int
  idKeyInt64 :: a -> Int64
  unsafeIdFromInt64 :: Int64 -> a

instance IdKey AccountId where
  idKeyInt (AccountId i) = fromIntegral i
  idKeyInt64 (AccountId i) = i
  unsafeIdFromInt64 = AccountId

instance IdKey CategoryGroupId where
  idKeyInt (CategoryGroupId i) = fromIntegral i
  idKeyInt64 (CategoryGroupId i) = i
  unsafeIdFromInt64 = CategoryGroupId

instance IdKey CategoryId where
  idKeyInt (CategoryId i) = fromIntegral i
  idKeyInt64 (CategoryId i) = i
  unsafeIdFromInt64 = CategoryId

instance IdKey TransactionId where
  idKeyInt (TransactionId i) = fromIntegral i
  idKeyInt64 (TransactionId i) = i
  unsafeIdFromInt64 = TransactionId

instance IdKey TransferId where
  idKeyInt (TransferId i) = fromIntegral i
  idKeyInt64 (TransferId i) = i
  unsafeIdFromInt64 = TransferId

instance IdKey RecurringRuleId where
  idKeyInt (RecurringRuleId i) = fromIntegral i
  idKeyInt64 (RecurringRuleId i) = i
  unsafeIdFromInt64 = RecurringRuleId

instance IdKey ScenarioId where
  idKeyInt (ScenarioId i) = fromIntegral i
  idKeyInt64 (ScenarioId i) = i
  unsafeIdFromInt64 = ScenarioId

instance IdKey ForecastEventId where
  idKeyInt (ForecastEventId i) = fromIntegral i
  idKeyInt64 (ForecastEventId i) = i
  unsafeIdFromInt64 = ForecastEventId

instance IdKey PayeeRuleId where
  idKeyInt (PayeeRuleId i) = fromIntegral i
  idKeyInt64 (PayeeRuleId i) = i
  unsafeIdFromInt64 = PayeeRuleId

instance IdKey ApiTokenId where
  idKeyInt (ApiTokenId i) = fromIntegral i
  idKeyInt64 (ApiTokenId i) = i
  unsafeIdFromInt64 = ApiTokenId

instance IdKey WebhookId where
  idKeyInt (WebhookId i) = fromIntegral i
  idKeyInt64 (WebhookId i) = i
  unsafeIdFromInt64 = WebhookId

-- | 'Just' @id@ for any @n >= 1@, 'Nothing' for @n <= 0@ — the one
-- place a raw 'Int64' (already parsed, e.g. by
-- 'Domain.Parse.parseStrictInt64') becomes a strictly positive id of
-- any 'IdKey' type (AUDIT-38): every entity id is a positive,
-- auto-generated database key, so @0@\/a negative value is never a
-- legitimate one to carry further, only to reject here instead of
-- letting it reach a handler's own lookup.
mkPositiveId :: IdKey a => Int64 -> Maybe a
mkPositiveId n
  | n >= 1 = Just (unsafeIdFromInt64 n)
  | otherwise = Nothing

-- | Builds an id from any 'Int64', with no positivity check at all
-- (AUDIT-48) — exported, under this explicit name, purely for
-- "Domain.Projection"'s own negative, strictly-descending *synthetic*
-- 'Domain.Id.TransactionId's (one per in-memory forecast occurrence,
-- zipped from @[-1, -2 ..]@): those never reach storage or
-- 'mkPositiveId'’s DB-key invariant at all, so there is nothing for a
-- positivity check to usefully enforce on them. Every real,
-- persisted id still only ever comes from 'mkPositiveId', a "Db.Field"
-- row decode, or "Domain.Internal.Reconstruct" (Architect Handoff Flag
-- for Carbon: add an .hlint.yaml @functions:@ rule restricting this
-- name's import to @Domain.Projection@ alone, mirroring the
-- 'Domain.Internal.Reconstruct' firewall).
unsafeSyntheticId :: IdKey a => Int64 -> a
unsafeSyntheticId = unsafeIdFromInt64

-- | An 'Data.IntMap.Strict.IntMap' keyed by one of the id newtypes
-- above instead of a bare 'Int' — every per-id accumulator in
-- "Domain.Budget"\/"Domain.Report"\/"Domain.Account" (MOD-1) uses this
-- instead of an @Ord id => Map id v@, since comparing two 'Int's is
-- cheaper than comparing two wrapped 'Int64's and 'Data.IntMap.Strict'
-- is already strict in its values. @id@ is pinned @nominal@ (AUDIT-36):
-- left at GHC's default-inferred @phantom@ role (since @id@ never
-- actually appears in the 'IntMap.IntMap' representation), nothing
-- would stop 'Data.Coerce.coerce' from transmuting an
-- @IdMap AccountId v@ straight into an @IdMap CategoryId v@ — two
-- completely different entities sharing the same underlying 'Int'
-- key — without this annotation.
type role IdMap nominal representational
newtype IdMap id v = IdMap (IntMap.IntMap v)
  deriving stock (Eq, Show)

emptyIdMap :: IdMap id v
emptyIdMap = IdMap IntMap.empty

-- | One key/value pair, as its own 'IdMap' (AUDIT-40) — the
-- 'Semigroup'\/'Monoid' instances below let a per-id accumulator be
-- built as @foldMap (\\x -> singletonId x.id x) xs@ instead of a bespoke
-- @fromListWithId (<>)@ call at every fold site.
singletonId :: IdKey id => id -> v -> IdMap id v
singletonId k v = IdMap (IntMap.singleton (idKeyInt k) v)

-- | Pointwise union: two maps combine key-by-key via @v@'s own 'Semigroup'
-- (AUDIT-40, mirroring 'Data.IntMap.Strict.unionWith' @(<>)@) — never a
-- left-biased 'IntMap.union', which would silently drop one side's value
-- on every shared key instead of combining them.
instance Semigroup v => Semigroup (IdMap id v) where
  IdMap a <> IdMap b = IdMap (IntMap.unionWith (<>) a b)

instance Semigroup v => Monoid (IdMap id v) where
  mempty = emptyIdMap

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
-- map of units. @id@ is pinned @nominal@ for the same reason as
-- 'IdMap'’s own role annotation above.
type role IdSet nominal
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

-- | A zero-dependency pointwise map for composite, 'Ord'-only keys that
-- aren't a single 'IdKey' (e.g. @(YearMonth, CategoryId)@) — AUDIT-40,
-- vetoed "monoidal-containers" under the Rent Test. Plain
-- 'Data.Map.Strict.Map' already composes this way under
-- @'Map.unionWith' (<>)@\/@'Map.fromListWith' (<>)@; wrapping it in a
-- 'Semigroup'\/'Monoid' instance lets a per-key accumulator be built as
-- a plain @foldMap@ instead of repeating @fromListWith (<>)@ at every
-- call site.
newtype MonoidalMap k v = MonoidalMap (Map.Map k v)
  deriving stock (Eq, Show)

instance (Ord k, Semigroup v) => Semigroup (MonoidalMap k v) where
  MonoidalMap a <> MonoidalMap b = MonoidalMap (Map.unionWith (<>) a b)

instance (Ord k, Semigroup v) => Monoid (MonoidalMap k v) where
  mempty = MonoidalMap Map.empty

singletonMM :: k -> v -> MonoidalMap k v
singletonMM k v = MonoidalMap (Map.singleton k v)

lookupMM :: Ord k => k -> MonoidalMap k v -> Maybe v
lookupMM k (MonoidalMap m) = Map.lookup k m

findWithDefaultMM :: Ord k => v -> k -> MonoidalMap k v -> v
findWithDefaultMM def k (MonoidalMap m) = Map.findWithDefault def k m

-- | @O(n log n)@ construction, combining same-key values via @v@'s own
-- 'Semigroup' (mirrors 'fromListWithId' @(<>)@).
fromListMM :: (Ord k, Semigroup v) => [(k, v)] -> MonoidalMap k v
fromListMM = foldMap (uncurry singletonMM)

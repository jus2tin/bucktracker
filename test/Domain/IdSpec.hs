-- | QuickCheck law coverage for 'Domain.Id.IdKey' (CLAUDE.md "QuickCheck
-- Lawfulness for Non-Derived Type Class Instances"): every hand-written
-- 'IdKey' instance is a bijection between its id newtype and the 'Int'
-- an 'Domain.Id.IdMap'\/'Domain.Id.IdSet' actually keys on — @idKeyInt@
-- unwraps the underlying 'Data.Int.Int64' via 'fromIntegral', and on
-- every platform this project builds on 'Int' is 64-bit, so that
-- narrowing never loses information and the newtype's own constructor
-- is always the exact inverse.
module Domain.IdSpec (spec) where

import Data.Int (Int64)
import Data.Proxy (Proxy (Proxy))
import Domain.Gen ()
import Domain.Id
import Domain.Types (Cents, YearMonth)
import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Classes.Base (monoidLaws, semigroupLaws)
import Test.Laws (testLaws)

-- | For any id newtype wrapping an 'Int64': @idKeyInt@ matches a plain
-- @fromIntegral@ of the wrapped value, and reconstructing an 'Int64'
-- from that same 'Int' recovers it exactly — i.e. @ctor@ and
-- @idKeyInt@ are mutual inverses up to the 'Int64' <-> 'Int' coercion.
idKeyIsBijective :: IdKey a => (Int64 -> a) -> Int64 -> Bool
idKeyIsBijective ctor i =
  let k = idKeyInt (ctor i)
  in k == fromIntegral i && (fromIntegral k :: Int64) == i

spec :: Spec
spec = describe "IdKey (Int64 <-> Int bijection)" $ do
  it "AccountId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> AccountId))
  it "CategoryGroupId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> CategoryGroupId))
  it "CategoryId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> CategoryId))
  it "TransactionId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> TransactionId))
  it "TransferId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> TransferId))
  it "RecurringRuleId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> RecurringRuleId))
  it "ScenarioId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> ScenarioId))
  it "ForecastEventId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> ForecastEventId))
  it "PayeeRuleId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> PayeeRuleId))
  it "ApiTokenId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> ApiTokenId))
  it "WebhookId" $ property (idKeyIsBijective (unsafeSyntheticId :: Int64 -> WebhookId))

  -- AUDIT-40: pointwise 'Semigroup'\/'Monoid' on 'IdMap' (an
  -- 'Data.IntMap.Strict.unionWith' @(<>)@ per entity id) and on the
  -- zero-dep 'MonoidalMap' (the same, via 'Data.Map.Strict.unionWith'
  -- @(<>)@, for a composite non-'IdKey' key).
  testLaws (semigroupLaws (Proxy @(IdMap AccountId Cents)))
  testLaws (monoidLaws (Proxy @(IdMap AccountId Cents)))
  testLaws (semigroupLaws (Proxy @(MonoidalMap (YearMonth, CategoryId) Cents)))
  testLaws (monoidLaws (Proxy @(MonoidalMap (YearMonth, CategoryId) Cents)))

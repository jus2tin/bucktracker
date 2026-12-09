-- | Bridges @quickcheck-classes-base@'s 'Laws' into an Hspec 'Spec'
-- (AUDIT-37): 'Test.QuickCheck.Classes.Base.eqLaws'\/'ordLaws'\/
-- 'semigroupLaws'\/'monoidLaws' each already generate their own
-- QuickCheck properties against a type's ordinary 'Arbitrary' instance
-- — this module's only job is turning the 'Laws' they return into one
-- @describe@\/@it@ per named property, so a law gap shows up as a named
-- failing test instead of a silent absence.
module Test.Laws
  ( testLaws
  ) where

import Test.Hspec (Spec, describe, it)
import Test.QuickCheck (property)
import Test.QuickCheck.Classes.Base (Laws (lawsProperties, lawsTypeclass))

-- | One @describe@ (named after the typeclass, e.g. @"Semigroup"@) with
-- one @it@ per law the 'Laws' value carries (e.g. @"associativity"@) —
-- call with e.g. @testLaws (semigroupLaws (Proxy \@Cents))@.
testLaws :: Laws -> Spec
testLaws laws =
  describe (lawsTypeclass laws) $
    mapM_ (\(name, prop) -> it name (property prop)) (lawsProperties laws)

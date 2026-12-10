-- | Bridges @quickcheck-classes-base@'s 'Laws' into an Hspec 'Spec'
-- (AUDIT-37): 'Test.QuickCheck.Classes.Base.eqLaws'\/'ordLaws'\/
-- 'semigroupLaws'\/'monoidLaws' each already generate their own
-- QuickCheck properties against a type's ordinary 'Arbitrary' instance
-- — this module's only job is turning the 'Laws' they return into one
-- @describe@\/@it@ per named property, so a law gap shows up as a named
-- failing test instead of a silent absence. 'textEnumLaws' (AUDIT-38)
-- is the same idea for 'Domain.Codec.TextEnum' specifically, which
-- @quickcheck-classes-base@ itself knows nothing about.
module Test.Laws
  ( testLaws
  , textEnumLaws
  ) where

import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (Proxy))
import Data.Typeable (typeRep)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.QuickCheck (property)
import Test.QuickCheck.Classes.Base (Laws (lawsProperties, lawsTypeclass))

import Domain.Codec (TextEnum (textEnumInverseMap, textEnumToText), textEnumFromText)

-- | One @describe@ (named after the typeclass, e.g. @"Semigroup"@) with
-- one @it@ per law the 'Laws' value carries (e.g. @"associativity"@) —
-- call with e.g. @testLaws (semigroupLaws (Proxy \@Cents))@.
testLaws :: Laws -> Spec
testLaws laws =
  describe (lawsTypeclass laws) $
    mapM_ (\(name, prop) -> it name (property prop)) (lawsProperties laws)

-- | AUDIT-38's own injectivity + round-trip law suite for a 'TextEnum'
-- instance — call with e.g. @textEnumLaws (Proxy \@AccountType)@:
--
-- 1. 'textEnumInverseMap' has exactly as many entries as @a@ has
--    constructors (catches two constructors silently sharing the same
--    wire string, which 'Data.Map.Strict.fromList' would otherwise
--    resolve by just dropping one of them);
-- 2. @textEnumFromText . textEnumToText == Just@ for every value;
-- 3. an unrecognized wire string decodes to 'Nothing'.
textEnumLaws :: forall a. (TextEnum a, Show a) => Proxy a -> Spec
textEnumLaws Proxy =
  describe ("TextEnum " <> show (typeRep (Proxy @a))) $ do
    it "textEnumInverseMap has one entry per constructor (no duplicate wire strings)" $
      Map.size (textEnumInverseMap @a) `shouldBe` length [minBound @a .. maxBound]
    it "textEnumFromText . textEnumToText == Just, for every value" $
      all (\x -> textEnumFromText (textEnumToText x) == Just x) [minBound @a .. maxBound] `shouldBe` True
    it "textEnumFromText rejects an unrecognized wire string" $
      (textEnumFromText "__invalid__" :: Maybe a) `shouldBe` Nothing

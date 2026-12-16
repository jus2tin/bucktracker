module Domain.EnvelopeEventsSpec (spec) where

import Domain.EnvelopeEvents (lowEnvelopeThreshold)
import Domain.Gen (genPositiveCents)
import Domain.Types (cents, centsValue, positiveCentsToCents)
import Test.Hspec
import Test.QuickCheck

-- The events themselves are covered end to end, on every surface, by
-- "Api.ParitySpec".
spec :: Spec
spec = describe "lowEnvelopeThreshold" $
  it "draws the line exactly where balance * 5 < target does (DECISIONS.md 18.1)" $
    forAll genPositiveCents $ \target ->
      forAll (choose (-3, 3)) $ \offset ->
        let targetCents = centsValue (positiveCentsToCents target)
            balance = targetCents `div` 5 + offset
        in (cents balance < lowEnvelopeThreshold target) === (balance * 5 < targetCents)

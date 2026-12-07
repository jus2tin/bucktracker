-- | Re-exports "Domain.Money" (AUDIT-20) so every @Api.*@ module can
-- keep importing @Api.Money@ unchanged — the parsers themselves live
-- in 'Domain' so "Domain.Import" can share them too, without 'Domain'
-- ever depending on 'Api' (CLAUDE.md "Architecture").
module Api.Money
  ( parseSignedEuros
  , parseNonZeroSignedEuros
  , parsePositiveEuros
  , parsePercentToBasisPoints
  , centsToEuroText
  , basisPointsToPercentText
  ) where

import Domain.Money
  ( basisPointsToPercentText
  , centsToEuroText
  , parseNonZeroSignedEuros
  , parsePercentToBasisPoints
  , parsePositiveEuros
  , parseSignedEuros
  )

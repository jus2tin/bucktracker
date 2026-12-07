-- | Parsing and formatting euro amounts, consolidated (AUDIT-20) from
-- what used to be independently-copy-pasted parsers in "Api.Money" and
-- "Domain.Import" into the one place both can share: lives under
-- 'Domain' (not 'Api') specifically so "Domain.Import"'s statement
-- parsers can use it directly without 'Domain' ever depending on 'Api'
-- (CLAUDE.md "Architecture"). "Api.Money" re-exports this module.
--
-- Three signed-ness variants because the three things on the page
-- genuinely have different legal ranges: an assignment or a reconciled
-- balance can be negative, a split line or a transfer amount never
-- should be.
module Domain.Money
  ( parseSignedEuros
  , parseNonZeroSignedEuros
  , parsePositiveEuros
  , parsePercentToBasisPoints
  , centsToEuroText
  , basisPointsToPercentText
  ) where

import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as Text
import Domain.Parse (parseStrictInt64)
import Domain.Percentage (BasisPoints, basisPointsValue, mkRawBasisPoints)
import Domain.Types (Cents, cents, centsValue, negateCents, zeroCents)

-- | Parses a decimal euro amount with an optional leading @-@ and
-- either @.@ or @,@ as the decimal separator (@"-25.50"@, @"12,34"@,
-- @"12"@) into whole cents, total and without 'Prelude.read'.
--
-- Bounded to whole-euro amounts @<= 100,000,000,000@ (one hundred
-- billion) specifically so @whole * 100 + frac@ can never overflow
-- 'Data.Int.Int64' (max ~9.22 quintillion) — the bound is enforced by
-- 'Domain.Parse.parseStrictInt64' on the unbounded 'Integer' it parses
-- into first, so an arbitrarily long digit string is rejected cleanly
-- instead of silently wrapping (AUDIT-20).
parseSignedEuros :: Text -> Maybe Cents
parseSignedEuros raw0 = do
  let raw = Text.strip raw0
  (negative, unsigned) <- case Text.uncons raw of
    Just ('-', rest) -> Just (True, rest)
    Just _           -> Just (False, raw)
    Nothing          -> Nothing
  let normalized = Text.map (\c -> if c == ',' then '.' else c) unsigned
  amt <- case Text.splitOn "." normalized of
    [wholePart] -> centsFromParts wholePart "00"
    [wholePart, fracPart]
      | Text.length fracPart == 1 -> centsFromParts wholePart (fracPart <> "0")
      | Text.length fracPart == 2 -> centsFromParts wholePart fracPart
    _ -> Nothing
  Just (if negative then negateCents amt else amt)

-- | Like 'parseSignedEuros', but rejects an amount of exactly zero —
-- for inputs where "didn't change anything" should be a validation
-- error (e.g. a future negative-allowed assignment) rather than a
-- silent, pointless write.
parseNonZeroSignedEuros :: Text -> Maybe Cents
parseNonZeroSignedEuros raw = do
  amt <- parseSignedEuros raw
  if amt == zeroCents then Nothing else Just amt

-- | Like 'parseSignedEuros', but only accepts a strictly positive
-- result — for amounts that are never legitimately zero or negative
-- in v0.1 (a transfer, an inflow, a split line's amount).
parsePositiveEuros :: Text -> Maybe Cents
parsePositiveEuros raw = do
  amt <- parseSignedEuros raw
  if amt > zeroCents then Just amt else Nothing

centsFromParts :: Text -> Text -> Maybe Cents
centsFromParts wholePart fracPart
  | Text.null wholePart = Nothing
  | otherwise = do
      whole <- parseStrictInt64 0 100000000000 wholePart
      frac <- parseStrictInt64 0 99 fracPart
      Just (cents (whole * 100 + frac))

-- | Parses a decimal percent string (optional leading @-@, @.@ or @,@
-- decimal separator — @"4.50"@, @"-2.5"@, @"12"@) into 'BasisPoints'
-- (@100.00% == 10000bp@): the same scaled-by-100 shape as
-- 'parseSignedEuros', just against hundredths of a percent instead of
-- euro cents. Track F's own @[-50.00%, 50.00%]@ bound
-- ('Domain.Projection.mkAccountGrowthRate') is enforced by the caller,
-- not here — this parser itself accepts any decimal percent text, same
-- division of labor as 'parsePositiveEuros' leaving
-- 'Domain.Types.mkPositiveCents' to do its own bounds check.
parsePercentToBasisPoints :: Text -> Maybe BasisPoints
parsePercentToBasisPoints raw0 = do
  let raw = Text.strip raw0
  (negative, unsigned) <- case Text.uncons raw of
    Just ('-', rest) -> Just (True, rest)
    Just _ -> Just (False, raw)
    Nothing -> Nothing
  let normalized = Text.map (\c -> if c == ',' then '.' else c) unsigned
  bpAbs <- case Text.splitOn "." normalized of
    [wholePart] -> bpFromParts wholePart "00"
    [wholePart, fracPart]
      | Text.length fracPart == 1 -> bpFromParts wholePart (fracPart <> "0")
      | Text.length fracPart == 2 -> bpFromParts wholePart fracPart
    _ -> Nothing
  Just (mkRawBasisPoints (if negative then negate bpAbs else bpAbs))
  where
    bpFromParts :: Text -> Text -> Maybe Int64
    bpFromParts wholePart fracPart
      | Text.null wholePart = Nothing
      | otherwise = do
          whole <- parseStrictInt64 0 1000000 wholePart
          frac <- parseStrictInt64 0 99 fracPart
          Just (whole * 100 + frac)

-- | Formats a signed, scaled-by-100 'Integer' as @"-25.50"@\/@"12.00"@
-- (MOD-1: the one shared formatter behind both 'centsToEuroText' and
-- 'basisPointsToPercentText', which only differed in their trailing
-- unit suffix). Goes through 'Integer' rather than the caller's own
-- fixed-width type directly: @abs (minBound :: Data.Int.Int64) ==
-- minBound@ (two's-complement wraparound) used to make
-- @centsToEuroText (cents minBound)@ print nonsense (double minus
-- signs, a still-negative "absolute value") — 'Integer' has no such
-- bound to wrap around.
formatScaled2 :: Integer -> Text
formatScaled2 raw = sign <> Text.pack (show whole) <> "." <> Text.justifyRight 2 '0' (Text.pack (show frac))
  where
    sign = if raw < 0 then "-" else ""
    absValue = abs raw
    (whole, frac) = absValue `quotRem` 100

-- | Formats whole cents as a euro string (@"-25.50"@, @"12.00"@).
centsToEuroText :: Cents -> Text
centsToEuroText = formatScaled2 . toInteger . centsValue

-- | Formats basis points as a signed percentage string (@"42.37%"@,
-- @"-2.50%"@) — the display counterpart to 'Domain.Percentage.BasisPoints',
-- same shape as 'centsToEuroText'.
basisPointsToPercentText :: BasisPoints -> Text
basisPointsToPercentText bp = formatScaled2 (toInteger (basisPointsValue bp)) <> "%"

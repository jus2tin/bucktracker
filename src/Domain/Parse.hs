-- | Bounded, total decimal-text parsing shared by every 'Domain.*' and
-- 'Api.*' module (AUDIT-20) — the one place a user-supplied digit
-- string is turned into a machine integer.
--
-- 'Data.Text.Read.decimal' parses straight into its result type
-- ('Data.Int.Int'\/'Data.Int.Int64'), so a 20-plus-digit string
-- silently wraps modulo @2^64@ *before* any caller gets a chance to
-- bounds-check it (@"18446744073709551617.00"@ wrapped to @€1.00@;
-- @?month=18446744073709553642-05@ wrapped to @2026-05@). Every parser
-- here instead decodes into unbounded 'Integer' first — which can
-- never overflow — and only narrows to a fixed-width type once the
-- value is already known to sit inside the caller's declared range.
module Domain.Parse
  ( parseBoundedInteger
  , parseStrictInt
  , parseStrictInt64
  , parseIsoDashedDate
  ) where

import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Read as TextRead
import Data.Time (Day, fromGregorianValid)

-- | Parses a plain decimal 'Integer' (no sign, no separators) that is
-- both no longer than @maxDigits@ characters and within @[lo, hi]@.
-- The digit-length cap is checked *before* 'TextRead.decimal' runs, so
-- a pathologically long attacker-supplied string is rejected in O(1)
-- rather than paying to decode it into a giant 'Integer' first.
parseBoundedInteger :: Int -> Integer -> Integer -> Text -> Maybe Integer
parseBoundedInteger maxDigits lo hi t
  | Text.length t > maxDigits = Nothing
  | otherwise = case TextRead.decimal t of
      Right (n, rest) | Text.null rest, n >= lo, n <= hi -> Just n
      _ -> Nothing

-- | Like 'parseBoundedInteger', narrowed to 'Int' once the bounds check
-- has already proven the value fits.
parseStrictInt :: Int -> Int -> Text -> Maybe Int
parseStrictInt lo hi t =
  fromIntegral <$> parseBoundedInteger 30 (fromIntegral lo) (fromIntegral hi) t

-- | Like 'parseBoundedInteger', narrowed to 'Data.Int.Int64'.
parseStrictInt64 :: Int64 -> Int64 -> Text -> Maybe Int64
parseStrictInt64 lo hi t =
  fromIntegral <$> parseBoundedInteger 30 (fromIntegral lo) (fromIntegral hi) t

-- | @"YYYY-MM-DD"@, total and without 'Prelude.read'. Bounds the year
-- to @[1900, 2200]@ (AUDIT-01\/AUDIT-10\/AUDIT-20) — the same range
-- 'Domain.Types.mkYearMonth' enforces — so a corrupted or malicious
-- date can never make 'Domain.Budget.monthsThrough' fold over millions
-- of months.
parseIsoDashedDate :: Text -> Maybe Day
parseIsoDashedDate t = case Text.splitOn "-" t of
  [yText, mText, dText] -> do
    y <- parseStrictInt 1900 2200 yText
    m <- parseStrictInt 1 12 mText
    d <- parseStrictInt 1 31 dText
    fromGregorianValid (fromIntegral y) m d
  _ -> Nothing

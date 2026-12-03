{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | 'YearMonth', packed into a single unboxed word (MOD-1): a budget
-- period is now @year * 12 + (month - 1)@, so 'nextYearMonth'\/
-- 'prevYearMonth' are a plain @+1@\/@-1@ on the packed 'Int' (no more
-- matching on @month == 12@ to roll the year over) and comparing two
-- months is one 'Int' comparison instead of two. 'Months' is the
-- 'Domain.Algebra.Cents'-style delta between two 'YearMonth's, giving
-- it the same 'Group'\/'Abelian' structure plus a 'Torsor' instance
-- onto 'YearMonth' itself.
module Domain.Calendar
  ( YearMonth
  , pattern YearMonthV
  , mkYearMonth
  , dayToYearMonth
  , nextYearMonth
  , prevYearMonth
  , yearMonthToText
  , parseYearMonth
  , Months (..)
  , addMonths
  , diffMonths
  ) where

import Data.Group (Abelian, Group)
import Data.Monoid (Sum (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, toGregorian)
import Domain.Error (DomainError (..))
import Domain.Parse (parseStrictInt)
import GHC.Records (HasField (getField))
import Torsor (Additive (..), Torsor (..))

-- | A calendar month (budget period), packed as @year * 12 + (month -
-- 1)@ so the whole value fits in one machine word. The constructor
-- isn't exported: a 'YearMonth' can only be made via 'mkYearMonth' or
-- 'dayToYearMonth', so its month always lies in @[1,12]@. The only
-- public, read-only access is via the 'HasField' instances below
-- (@ym.year@, @ym.month@, reached through 'OverloadedRecordDot') or the
-- read-only 'YearMonthV' pattern synonym (for a @case@\/pattern match
-- that wants both at once).
newtype YearMonth = YearMonth Int
  deriving stock (Eq, Ord, Show)

-- | @(year, month)@ unpacked from the packed representation — shared by
-- the 'HasField' instances and 'YearMonthV' so there is exactly one
-- place that decodes the packing.
yearMonthParts :: Int -> (Int, Int)
{-# INLINE yearMonthParts #-}
yearMonthParts packed = let (y, monthIndex) = packed `divMod` 12 in (y, monthIndex + 1)

instance HasField "year" YearMonth Int where
  {-# INLINE getField #-}
  getField (YearMonth packed) = fst (yearMonthParts packed)

instance HasField "month" YearMonth Int where
  {-# INLINE getField #-}
  getField (YearMonth packed) = snd (yearMonthParts packed)

-- | Read-only: lets a caller pattern-match both fields at once
-- (@case ym of YearMonthV y m -> ...@) without this module ever
-- exporting the real packed constructor, which would let an invalid
-- @month@ back in.
pattern YearMonthV :: Int -> Int -> YearMonth
pattern YearMonthV y m <- YearMonth (yearMonthParts -> (y, m))
{-# COMPLETE YearMonthV #-}

-- | The only place a packed 'YearMonth' is actually built — every
-- public constructor ('mkYearMonth', 'dayToYearMonth') goes through
-- this after its own bounds check.
packYearMonth :: Int -> Int -> YearMonth
{-# INLINE packYearMonth #-}
packYearMonth y m = YearMonth (y * 12 + (m - 1))

-- | Smart constructor: 'Left' ('InvalidMonth' m) if the month is outside
-- @[1,12]@, 'Left' ('InvalidYear' y) if the year is outside
-- @[1900,2200]@ (AUDIT-01) — a @YearMonth@ can only ever be built
-- through here or 'dayToYearMonth', so bounding the year here is enough
-- to keep 'Domain.Budget.monthsThrough' (which iterates @nextYearMonth@
-- from the earliest to the latest known month) from ever folding over
-- billions of months, or looping forever on 'Int' wraparound at
-- @maxBound@.
mkYearMonth :: Int -> Int -> Either DomainError YearMonth
mkYearMonth y m
  | m < 1 || m > 12 = Left (InvalidMonth m)
  | y < 1900 || y > 2200 = Left (InvalidYear y)
  | otherwise = Right (packYearMonth y m)

-- | Total over every possible 'Day': clamps the year into the same
-- @[1900, 2200]@ range 'mkYearMonth' enforces (AUDIT-01\/AUDIT-29).
-- Every call site today only ever sees a 'Day' that already passed
-- through 'Domain.Parse.parseIsoDashedDate' (itself already bounded,
-- AUDIT-01\/AUDIT-10\/AUDIT-20), so this clamp is never actually hit in
-- practice — but it closes the gap directly at the one other place a
-- 'YearMonth' can be built (besides 'mkYearMonth' itself), so a future
-- untrusted 'Day' can never construct an out-of-range 'YearMonth' by
-- surprise, and 'Domain.Budget.monthsThrough' stays safe from folding
-- over millions of months even if that ever changes.
dayToYearMonth :: Day -> YearMonth
dayToYearMonth day =
  let (y, m, _) = toGregorian day
      clampedY = max 1900 (min 2200 (fromIntegral y))
  in packYearMonth clampedY m

-- | A plain @+1@ on the packed representation: because the packing is
-- @year * 12 + (month - 1)@, rolling December over into next January is
-- already what incrementing the underlying 'Int' does — no month-12
-- special case needed any more (MOD-1).
nextYearMonth :: YearMonth -> YearMonth
{-# INLINE nextYearMonth #-}
nextYearMonth (YearMonth packed) = YearMonth (packed + 1)

prevYearMonth :: YearMonth -> YearMonth
{-# INLINE prevYearMonth #-}
prevYearMonth (YearMonth packed) = YearMonth (packed - 1)

-- | @"YYYY-MM"@ — the one canonical text form, used both for the
-- @?month=@ query parameter and for displaying the currently viewed
-- month ("\<- Prev | YYYY-MM | Next -\>").
yearMonthToText :: YearMonth -> Text
yearMonthToText ym = pad4 ym.year <> "-" <> pad2 ym.month
  where
    pad4 n = let s = show n in Text.pack (replicate (max 0 (4 - length s)) '0' ++ s)
    pad2 n = let s = show n in Text.pack (replicate (max 0 (2 - length s)) '0' ++ s)

-- | The inverse of 'yearMonthToText', total and without
-- 'Prelude.read'. Rejects an out-of-range month the same way
-- 'mkYearMonth' does (just as 'Maybe', not 'Either' — a bad
-- @?month=@ is handled the same as a missing one, see
-- "Api.Budget"\/"Api.Transactions").
parseYearMonth :: Text -> Maybe YearMonth
parseYearMonth t = case Text.splitOn "-" t of
  [yText, mText] -> do
    y <- parseStrictInt 1900 2200 yText
    m <- parseStrictInt 1 12 mText
    either (const Nothing) Just (mkYearMonth y m)
  _ -> Nothing

-- | The signed number of months between two 'YearMonth's — the delta
-- 'Torsor' moves a 'YearMonth' by. Carries the same 'Group'\/'Abelian'
-- structure 'Domain.Algebra.Cents' does (MOD-1): two 'Months' add, and
-- negate, exactly the way two whole numbers of months should.
newtype Months = Months Int
  deriving stock (Eq, Ord, Show)
  deriving (Num) via Int
  deriving (Semigroup, Monoid, Group, Abelian) via (Sum Int)

-- | The @torsor@ package's own, separate 'Additive' hierarchy (needed
-- for 'Torsor' below, since it isn't built on top of @groups@'s
-- 'Group').
instance Additive Months where
  zero = mempty
  invert (Months n) = Months (negate n)
  plus = (<>)
  minus (Months a) (Months b) = Months (a - b)

-- | 'YearMonth' is a 'Torsor' over 'Months': shifting a month forward
-- or back by a signed delta, and recovering the delta between two
-- months, round-trip by construction (the 'Torsor' laws).
instance Torsor YearMonth Months where
  add (Months n) (YearMonth packed) = YearMonth (packed + n)
  difference (YearMonth a) (YearMonth b) = Months (a - b)

addMonths :: Months -> YearMonth -> YearMonth
addMonths = add

diffMonths :: YearMonth -> YearMonth -> Months
diffMonths = difference

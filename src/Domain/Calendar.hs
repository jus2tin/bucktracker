-- | 'YearMonth', packed into a single unboxed word (MOD-1): a budget
-- period is now @year * 12 + (month - 1)@, so 'nextYearMonth'\/
-- 'prevYearMonth' are a plain @+1@\/@-1@ on the packed 'Int' (no more
-- matching on @month == 12@ to roll the year over) and comparing two
-- months is one 'Int' comparison instead of two. 'Months' is the
-- 'Domain.Algebra.Cents'-style delta between two 'YearMonth's, giving
-- it the same 'Group'\/'Abelian' structure (AUDIT-37: no longer a
-- 'Torsor' onto 'YearMonth' — an unbounded shift could forge a year
-- outside @[1900, 2200]@, so every shift now goes through
-- 'addMonthsChecked'\/'addMonthsClamped' instead).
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
  , addMonthsChecked
  , addMonthsClamped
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

-- | The packed representation of @1900-01@\/@2200-12@ — the two ends of
-- the range 'mkYearMonth' enforces, reused by every function below that
-- clamps a shift into it instead of re-deriving them from @1900 * 12@\/
-- @2200 * 12 + 11@ each time.
minPackedInt, maxPackedInt :: Int
minPackedInt = 1900 * 12
maxPackedInt = 2200 * 12 + 11

-- | A plain @+1@ on the packed representation, clamped at @2200-12@
-- (AUDIT-37): because the packing is @year * 12 + (month - 1)@, rolling
-- December over into next January is already what incrementing the
-- underlying 'Int' does — no month-12 special case needed any more
-- (MOD-1). @+1@ on an already-bounded 'YearMonth' can never overflow
-- 'Int' itself, so the clamp alone (no 'Integer' widening) is enough to
-- keep this total.
nextYearMonth :: YearMonth -> YearMonth
{-# INLINE nextYearMonth #-}
nextYearMonth (YearMonth packed) = YearMonth (min maxPackedInt (packed + 1))

prevYearMonth :: YearMonth -> YearMonth
{-# INLINE prevYearMonth #-}
prevYearMonth (YearMonth packed) = YearMonth (max minPackedInt (packed - 1))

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

-- | The signed number of months between two 'YearMonth's. Carries the
-- same 'Group'\/'Abelian' structure 'Domain.Algebra.Cents' does
-- (MOD-1): two 'Months' add, and negate, exactly the way two whole
-- numbers of months should.
newtype Months = Months Int
  deriving stock (Eq, Ord, Show)
  deriving (Num) via Int
  deriving (Semigroup, Monoid, Group, Abelian) via (Sum Int)

-- | Shifts @ym@'s packed representation by @n@ months, widened into
-- 'Integer' first (AUDIT-37): @ym@'s own packed 'Int' is always small
-- (@[22800, 26411]@), but @n@ is an arbitrary caller-supplied 'Months'
-- that can be @minBound@\/@maxBound@, and @packed + n@ computed directly
-- in 'Int' would wrap around *before* either bound check below ever
-- gets a chance to run. Shared by 'addMonthsChecked' and
-- 'addMonthsClamped' so there is exactly one place that does this
-- widening.
shiftedPacked :: Months -> YearMonth -> Integer
shiftedPacked (Months n) (YearMonth packed) = toInteger packed + toInteger n

-- | Shifts @ym@ by @n@ months, rejecting a result whose year would fall
-- outside @[1900, 2200]@ (AUDIT-37) instead of silently forging one —
-- the checked counterpart to 'addMonthsClamped', for a caller that
-- needs to tell a genuinely out-of-range request apart from one that's
-- merely at the edge of the supported calendar.
addMonthsChecked :: Months -> YearMonth -> Either DomainError YearMonth
addMonthsChecked delta ym =
  let total = shiftedPacked delta ym
      year = total `div` 12
  in if year < 1900 || year > 2200
       then Left (InvalidYear (fromInteger year))
       else Right (YearMonth (fromInteger total))

-- | Shifts @ym@ by @n@ months, clamping the result into
-- @[1900-01, 2200-12]@ (AUDIT-37) instead of ever constructing a
-- 'YearMonth' outside it — e.g. for a UI "jump n months" control, where
-- hitting the edge of the supported calendar and stopping there is the
-- right behaviour, not an error.
addMonthsClamped :: Months -> YearMonth -> YearMonth
addMonthsClamped delta ym =
  YearMonth (fromInteger (max (toInteger minPackedInt) (min (toInteger maxPackedInt) (shiftedPacked delta ym))))

diffMonths :: YearMonth -> YearMonth -> Months
diffMonths (YearMonth a) (YearMonth b) = Months (a - b)

-- | Integer basis points (MOD-1): moved out of "Domain.Report" so
-- "Domain.Money" — a lower-level module than "Domain.Report" — can
-- depend on this instead of the inverted @Domain.Money -> Domain.Report@
-- import it used to need just for 'BasisPoints'\/'basisPointsValue'.
-- "Domain.Report" now imports this module itself and re-exports the
-- same names, so nothing downstream of "Domain.Report" needs to change
-- its own imports.
module Domain.Percentage
  ( BasisPoints
  , basisPointsValue
  , zeroBp
  , mkRawBasisPoints
  , allocateBasisPoints
  , ratioBasisPoints
  ) where

import Data.Group (Abelian, Group)
import Data.Int (Int64)
import Data.List (sortBy)
import qualified Data.IntSet as IntSet
import Data.Monoid (Sum (..))
import Data.Ord (Down (Down), comparing)
import Domain.Algebra (Cents, centsValue, zeroCents)

-- | Integer basis points: @10000 == 100.00%@, @-250 == -2.50%@. No
-- smart constructor (unlike 'Domain.Algebra.Cents') because every value
-- here is always *derived* — from 'allocateBasisPoints' or
-- 'ratioBasisPoints' — never typed in by a user, so there's nothing to
-- validate at a boundary. Carries the same 'Group'\/'Abelian' structure
-- as 'Domain.Algebra.Cents' (MOD-1): basis points add and negate the
-- same way whole cents do.
newtype BasisPoints = BasisPoints Int64
  deriving stock (Eq, Ord, Show)
  deriving (Semigroup, Monoid, Group, Abelian) via (Sum Int64)

basisPointsValue :: BasisPoints -> Int64
basisPointsValue (BasisPoints bp) = bp

zeroBp :: BasisPoints
zeroBp = BasisPoints 0

-- | Builds a 'BasisPoints' directly from an already-known integer rate
-- (e.g. Track F's user-entered @"4.50%"@, parsed to @450@) — unlike
-- 'allocateBasisPoints'\/'ratioBasisPoints', this value isn't *derived*
-- from any 'Domain.Algebra.Cents' computation, so there's nothing to
-- compute here, only to carry. Deliberately not a bounds-checked smart
-- constructor itself: 'Domain.Projection.mkAccountGrowthRate' is the one
-- caller that re-validates the result against its own
-- @[-5000, 5000]@ bound before ever accepting it.
mkRawBasisPoints :: Int64 -> BasisPoints
mkRawBasisPoints = BasisPoints

-- | A plain ratio in basis points, truncated toward zero (e.g. the
-- cash-flow savings rate, Report 3) — unlike 'allocateBasisPoints',
-- there's no set of sibling shares this has to sum exactly against, so
-- ordinary integer division is enough. @denominator <= 0@ has no
-- meaningful ratio and returns 'zeroBp' rather than dividing by zero.
-- The division itself happens in unbounded 'Integer' (so it can never
-- overflow), but the result is then clamped (AUDIT-30) before landing
-- in the 'Int64'-backed 'BasisPoints' — an extreme ratio (e.g. a tiny
-- denominator against a large numerator) saturates at the 'Int64'
-- bound instead of silently wrapping around to a bogus sign.
ratioBasisPoints :: Cents -> Cents -> BasisPoints
ratioBasisPoints numerator denominator
  | denominator <= zeroCents = zeroBp
  | otherwise = BasisPoints (clampToInt64 (quot (toInteger (centsValue numerator) * 10000) (toInteger (centsValue denominator))))

-- | Saturates an unbounded 'Integer' to the 'Int64' range instead of
-- 'fromInteger'\'s silent wraparound (AUDIT-30) — used wherever a
-- derived ratio could, in principle, exceed what an 'Int64'-backed
-- type can represent.
clampToInt64 :: Integer -> Int64
clampToInt64 n
  | n > toInteger (maxBound :: Int64) = maxBound
  | n < toInteger (minBound :: Int64) = minBound
  | otherwise = fromInteger n

-- | Deterministic largest-remainder allocation (R-4): every row with a
-- non-negative amount gets its share of the rows' own total in basis
-- points, and those shares sum to *exactly* @10000@ whenever that total
-- is positive — no
-- floating-point rounding drift, ever. Works by taking each row's
-- @floor@ share first, then handing the single extra basis point each
-- rounding-down step cost to the rows that lost the most of it (largest
-- remainder first, ties broken by the row's position in @rows@ so the
-- result never depends on sort stability elsewhere). Rows that don't
-- add up to anything positive all get 'zeroBp'.
--
-- The total is derived here rather than passed in: the @10000@ law only
-- holds when it is the sum of exactly these rows, so a caller must not
-- be able to supply any other one.
allocateBasisPoints :: [(k, Cents)] -> [(k, BasisPoints)]
{-# INLINABLE allocateBasisPoints #-}
allocateBasisPoints rows
  | total <= zeroCents = [(k, zeroBp) | (k, _) <- rows]
  | otherwise = [(k, bpFor idx base) | (idx, k, base, _) <- shares]
  where
    total = foldMap snd rows
    totalI = toInteger (centsValue total)
    -- Each row's (index, key, floor share, remainder) travels together
    -- from the start (AUDIT-30), so 'bpFor' never needs to re-look the
    -- share back up by index afterwards — the partial 'Map.!' this
    -- used to need (every index here is guaranteed present only because
    -- 'shares' built the map itself) is gone because there is no map.
    shares =
      [ (idx, k, base, remainder)
      | (idx, (k, amt)) <- zip [0 :: Int ..] rows
      , let (base, remainder) = quotRem (toInteger (centsValue amt) * 10000) totalI
      ]
    baseSum = sum [b | (_, _, b, _) <- shares]
    leftover = 10000 - baseSum
    rankedByRemainder = sortBy (comparing (\(idx, _, _, remainder) -> (Down remainder, idx))) shares
    bumped = IntSet.fromList [idx | (idx, _, _, _) <- take (fromInteger (max 0 leftover)) rankedByRemainder]
    bpFor idx base = BasisPoints (fromInteger (base + if IntSet.member idx bumped then 1 else 0))

-- | Money as an algebraic structure (MOD-1): 'Cents' and
-- 'PositiveCents' live here (not "Domain.Types") specifically so their
-- 'Group'\/'Abelian' (from the @groups@ package) and 'Torsor' (from the
-- @torsor@ package) instances have the constructor in scope without
-- becoming orphans — "Domain.Types" re-exports everything below
-- unchanged, so no other module's imports need to move.
--
-- Deliberately no 'Num' instance on 'Cents' (so "cents times cents"
-- doesn't accidentally compile): addition goes through 'Semigroup'\/
-- 'Monoid', subtraction through 'Group'\'s @(~~)@ (or 'monus' when the
-- result must never go negative), and 'scaleCents' for multiplying by a
-- whole number.
module Domain.Algebra
  ( -- * Money
    Cents
  , zeroCents
  , cents
  , centsValue
  , negateCents
  , scaleCents
  , splitEvenly
  , splitEvenlyAt
  , jordanSplit
  , monus

    -- * Sealed scalars (AUDIT-29, D-4A)
  , PositiveCents
  , mkPositiveCents
  , positiveCentsToCents
  , pattern PosCents

    -- * A ledger balance as a 'Cents' torsor
  , Balance (..)
  , shiftBalance
  , diffBalance
  ) where

import Data.Group (Abelian, Group)
import qualified Data.Group as Group
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import Domain.Error (DomainError (RecurringAmountMustBePositive))
import Torsor (Additive (..), Torsor (..))

-- | A money amount in whole cents. Never 'Double'\/'Float'.
newtype Cents = Cents Int64
  deriving stock (Eq, Ord, Show)

instance Semigroup Cents where
  {-# INLINE (<>) #-}
  Cents a <> Cents b = Cents (a + b)

instance Monoid Cents where
  {-# INLINE mempty #-}
  mempty = Cents 0

zeroCents :: Cents
zeroCents = mempty

cents :: Int64 -> Cents
cents = Cents

centsValue :: Cents -> Int64
centsValue (Cents c) = c

negateCents :: Cents -> Cents
{-# INLINE negateCents #-}
negateCents (Cents c) = Cents (negate c)

-- | Multiply by a whole number (e.g. "save x months ahead").
scaleCents :: Int64 -> Cents -> Cents
scaleCents factor (Cents c) = Cents (factor * c)

-- | 'Cents' forms a 'Group' under addition: @invert@ is negation, and
-- @(~~)@ is the subtraction it gives for free (MOD-1).
instance Group Cents where
  {-# INLINE invert #-}
  invert = negateCents
  {-# INLINE (~~) #-}
  a ~~ b = a <> negateCents b

-- | Addition of 'Cents' commutes, so the 'Group' is 'Abelian' too
-- (no extra methods to define).
instance Abelian Cents

-- | The @torsor@ package's own, separate 'Additive' hierarchy (needed
-- for 'Torsor' below, since it isn't built on top of @groups@'s
-- 'Group').
instance Additive Cents where
  {-# INLINE zero #-}
  zero = zeroCents
  {-# INLINE invert #-}
  invert = negateCents
  {-# INLINE plus #-}
  plus = (<>)
  {-# INLINE minus #-}
  minus a b = a <> negateCents b

-- | Split an amount as evenly as possible across @n@ lines (e.g. a split
-- transaction). The sum of the result is always *exactly* equal to the
-- original; any rounding cents go to the first lines. For @n <= 0@ the
-- whole amount ends up in a single line — "splitting into nothing"
-- doesn't exist, so this is the only sensible, total meaning. Capped at
-- @10,000@ lines (Track B §3.1, Step 9): an arbitrary huge @n@ would
-- otherwise allocate a multi-gigabyte list for no realistic split.
splitEvenly :: Cents -> Int -> NonEmpty Cents
splitEvenly total n = fromMaybe (total :| []) (NE.nonEmpty parts)
  where
    count = min 10000 (max 1 n)
    totalValue = centsValue total
    (base, remainder) = totalValue `quotRem` fromIntegral count
    bumps = replicate (fromIntegral (abs remainder)) (signum remainder) ++ repeat 0
    parts = [ Cents (base + b) | b <- take count bumps ]

-- | The @idx@-th (0-based, clamped into range) slice 'splitEvenly'
-- would put at that position, computed in closed form instead of
-- materializing the whole @n@-element list first (MOD-1) — used by
-- 'Domain.Recurring.monthlyAccrualForMonth', which only ever wants one
-- slice per call. @splitEvenlyAt total n idx == NE.toList (splitEvenly
-- total n) !! clamp idx@ for every @total@\/@n@\/@idx@ (QuickCheck
-- parity property in @Domain.AlgebraSpec@).
splitEvenlyAt :: Cents -> Int -> Int -> Cents
splitEvenlyAt total n idx = cents (base + bump)
  where
    count = min 10000 (max 1 n)
    totalValue = centsValue total
    (base, remainder) = totalValue `quotRem` fromIntegral count
    clampedIdx = max 0 (min (count - 1) idx)
    bump = if clampedIdx < fromIntegral (abs remainder) then signum remainder else 0

-- | Splits a signed amount into its non-negative and non-positive
-- halves: @(max 0 x, min 0 x)@ — e.g. a category's net activity split
-- into "spent" and "refunded" without ever re-deriving the sign twice.
jordanSplit :: Cents -> (Cents, Cents)
jordanSplit x = (max zeroCents x, min zeroCents x)

-- | Truncated subtraction: @a - b@, floored at 'zeroCents' instead of
-- going negative — the 'Group' @(~~)@ above already gives ordinary
-- (possibly negative) subtraction; this is for the places that
-- specifically need the floored version (e.g. "how much of this
-- category's required accrual is still unfunded").
monus :: Cents -> Cents -> Cents
monus a b = max zeroCents (a Group.~~ b)

-- | A strictly-positive 'Cents' amount (AUDIT-29, D-4A): the constructor
-- is deliberately not exported, so a 'Domain.Recurring.RecurringRule''s
-- amount can only ever be built through 'mkPositiveCents' — unlike a
-- bare 'Cents' field, there is no way to hold a zero or negative
-- recurring amount in memory at all.
newtype PositiveCents = PositiveCents Cents
  deriving stock (Eq, Ord, Show)

-- | Two positive amounts always sum to a positive amount, so this never
-- needs to re-run 'mkPositiveCents'\'s own check (and couldn't stay
-- total if it tried to pattern-match its 'Either' result instead).
-- Deliberately no 'Monoid' instance: unlike 'Cents', there is no
-- meaningful "zero" 'PositiveCents' to serve as its identity.
instance Semigroup PositiveCents where
  PositiveCents a <> PositiveCents b = PositiveCents (a <> b)

mkPositiveCents :: Cents -> Either DomainError PositiveCents
mkPositiveCents c
  | c <= zeroCents = Left RecurringAmountMustBePositive
  | otherwise = Right (PositiveCents c)

positiveCentsToCents :: PositiveCents -> Cents
positiveCentsToCents (PositiveCents c) = c

-- | Read-only: lets a caller pattern-match a 'PositiveCents' back down
-- to its underlying 'Cents' (@case r.amount of PosCents c -> ...@)
-- without this module ever exporting the real, unchecked
-- 'PositiveCents' constructor.
pattern PosCents :: Cents -> PositiveCents
pattern PosCents c <- PositiveCents c
{-# COMPLETE PosCents #-}

-- | An account balance, modeled as a 'Torsor' point over the 'Cents'
-- group of deltas (MOD-1) — 'shiftBalance' moves a balance by a delta,
-- 'diffBalance' recovers the delta between two balances, and (by the
-- 'Torsor' laws) the two always round-trip.
newtype Balance = Balance Cents
  deriving stock (Eq, Ord, Show)

shiftBalance :: Cents -> Balance -> Balance
{-# INLINE shiftBalance #-}
shiftBalance delta (Balance bal) = Balance (bal <> delta)

diffBalance :: Balance -> Balance -> Cents
{-# INLINE diffBalance #-}
diffBalance (Balance a) (Balance b) = a <> negateCents b

instance Torsor Balance Cents where
  {-# INLINE add #-}
  add = shiftBalance
  {-# INLINE difference #-}
  difference = diffBalance

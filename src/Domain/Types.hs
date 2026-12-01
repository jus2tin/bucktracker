{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Fundamental domain types: money, months, IDs and simple enums.
--
-- Everything here is total: @error@, @head@ and @fromJust@ are never
-- used. Where a value could be invalid, the smart constructor returns an
-- 'Either' 'Domain.Error.DomainError' instead of crashing.
module Domain.Types
  ( -- * Money
    Cents
  , zeroCents
  , cents
  , centsValue
  , negateCents
  , scaleCents
  , splitEvenly

    -- * Months
  , YearMonth
  , mkYearMonth
  , dayToYearMonth
  , nextYearMonth
  , prevYearMonth
  , yearMonthToText
  , parseYearMonth

    -- * IDs
  , AccountId (..)
  , CategoryGroupId (..)
  , CategoryId (..)
  , TransactionId (..)
  , TransferId (..)
  , ImportHash (..)
  , RecurringRuleId (..)

    -- * Enums
  , AccountType (..)
  , isOnBudgetType
  , accountTypeToText
  , accountTypeFromText
  , TransactionStatus (..)
  , transactionStatusToText
  , transactionStatusFromText
  , toggleCleared
  , RecurringCadence (..)
  , cadenceToText
  , cadenceFromText

    -- * Sealed scalars (AUDIT-29, D-4A)
  , PositiveCents
  , mkPositiveCents
  , positiveCentsToCents
  , DayOfMonth
  , mkDayOfMonth
  , dayOfMonthToInt
  , MonthOfYear
  , mkMonthOfYear
  , monthOfYearToInt
  , Iban
  , mkIban
  , ibanToText
  , normalizeIbanText
  ) where

import Data.Char (isAlphaNum, toUpper)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, toGregorian)
import Domain.Error (DomainError (..))
import Domain.Parse (parseStrictInt)
import GHC.Records (HasField (getField))

-- | A money amount in whole cents. Never 'Double'/'Float'. Deliberately
-- no 'Num' instance (so "cents times cents" doesn't accidentally
-- compile); addition goes through the 'Monoid' (sum), and 'scaleCents'
-- for multiplying by a whole number.
newtype Cents = Cents Int64
  deriving stock (Eq, Ord, Show)

instance Semigroup Cents where
  Cents a <> Cents b = Cents (a + b)

instance Monoid Cents where
  mempty = Cents 0

zeroCents :: Cents
zeroCents = mempty

cents :: Int64 -> Cents
cents = Cents

centsValue :: Cents -> Int64
centsValue (Cents c) = c

negateCents :: Cents -> Cents
negateCents (Cents c) = Cents (negate c)

-- | Multiply by a whole number (e.g. "save x months ahead").
scaleCents :: Int64 -> Cents -> Cents
scaleCents factor (Cents c) = Cents (factor * c)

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

-- | A calendar month (budget period). The constructor isn't exported: a
-- 'YearMonth' can only be made via 'mkYearMonth' or 'dayToYearMonth', so
-- its month always lies in @[1,12]@. The @_ym*@ fields are unexported
-- (under 'NoFieldSelectors' there is no selector function for them
-- anyway); the only public, read-only access is via the 'HasField'
-- instances below (@ym.year@, @ym.month@), reached through
-- 'OverloadedRecordDot'.
data YearMonth = YearMonth
  { _ymYear  :: Int
  , _ymMonth :: Int
  } deriving stock (Eq, Ord, Show)

instance HasField "year" YearMonth Int where
  getField YearMonth {_ymYear = x} = x

instance HasField "month" YearMonth Int where
  getField YearMonth {_ymMonth = x} = x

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
  | otherwise = Right (YearMonth y m)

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
  in YearMonth clampedY m

-- | Total over @Int@: even on an (impossible, given the hidden
-- constructor) invalid month this doesn't get stuck, it just keeps
-- counting.
nextYearMonth :: YearMonth -> YearMonth
nextYearMonth (YearMonth y 12) = YearMonth (y + 1) 1
nextYearMonth (YearMonth y m)  = YearMonth y (m + 1)

prevYearMonth :: YearMonth -> YearMonth
prevYearMonth (YearMonth y 1) = YearMonth (y - 1) 12
prevYearMonth (YearMonth y m) = YearMonth y (m - 1)

-- | @"YYYY-MM"@ — the one canonical text form, used both for the
-- @?month=@ query parameter and for displaying the currently viewed
-- month ("\<- Prev | YYYY-MM | Next -\>").
yearMonthToText :: YearMonth -> Text
yearMonthToText (YearMonth y m) = pad4 y <> "-" <> pad2 m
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

newtype AccountId = AccountId Int64
  deriving stock (Eq, Ord, Show)

newtype CategoryGroupId = CategoryGroupId Int64
  deriving stock (Eq, Ord, Show)

newtype CategoryId = CategoryId Int64
  deriving stock (Eq, Ord, Show)

newtype TransactionId = TransactionId Int64
  deriving stock (Eq, Ord, Show)

newtype TransferId = TransferId Int64
  deriving stock (Eq, Ord, Show)

-- | A 'Domain.Recurring.RecurringRule''s identity.
newtype RecurringRuleId = RecurringRuleId Int64
  deriving stock (Eq, Ord, Show)

-- | Hash of an imported source transaction (CSV/CAMT.053, a later
-- phase), used to deduplicate re-imports. Still unused in v0.1.
newtype ImportHash = ImportHash Text
  deriving stock (Eq, Ord, Show)

-- | Checking/Savings/Cash are "on-budget"; Tracking doesn't count toward
-- Ready to Assign (e.g. investments).
data AccountType = Checking | Savings | Cash | Tracking
  deriving stock (Eq, Ord, Show, Enum, Bounded)

isOnBudgetType :: AccountType -> Bool
isOnBudgetType Tracking = False
isOnBudgetType _        = True

-- | Canonical text representation, used both as the SQLite TEXT value
-- (Db.Field) and as the HTML form value (Api) — a single source of
-- truth instead of duplicating the mapping in two places.
accountTypeToText :: AccountType -> Text
accountTypeToText Checking = "checking"
accountTypeToText Savings  = "savings"
accountTypeToText Cash     = "cash"
accountTypeToText Tracking = "tracking"

accountTypeFromText :: Text -> Maybe AccountType
accountTypeFromText "checking" = Just Checking
accountTypeFromText "savings"  = Just Savings
accountTypeFromText "cash"     = Just Cash
accountTypeFromText "tracking" = Just Tracking
accountTypeFromText _          = Nothing

data TransactionStatus = Uncleared | Cleared | Reconciled
  deriving stock (Eq, Ord, Show, Enum, Bounded)

transactionStatusToText :: TransactionStatus -> Text
transactionStatusToText Uncleared  = "uncleared"
transactionStatusToText Cleared    = "cleared"
transactionStatusToText Reconciled = "reconciled"

transactionStatusFromText :: Text -> Maybe TransactionStatus
transactionStatusFromText "uncleared"  = Just Uncleared
transactionStatusFromText "cleared"    = Just Cleared
transactionStatusFromText "reconciled" = Just Reconciled
transactionStatusFromText _            = Nothing

-- | Toggling a transaction's cleared state from the register:
-- 'Uncleared' becomes 'Cleared' and back. A 'Reconciled' transaction is
-- a no-op here — reconciling is a deliberate, account-wide action (see
-- 'Db.Transaction.reconcileAccount'/'Domain.Budget.clearedBalance'),
-- not something a single click on one row should be able to undo.
toggleCleared :: TransactionStatus -> TransactionStatus
toggleCleared Uncleared  = Cleared
toggleCleared Cleared    = Uncleared
toggleCleared Reconciled = Reconciled

-- | How often a 'Domain.Recurring.RecurringRule' bills. Orthogonal to
-- which category the money lands in (DECISIONS.md, Track E §1).
data RecurringCadence
  = CadenceMonthly
  | CadenceQuarterly
  | CadenceAnnual
  deriving stock (Eq, Ord, Show, Enum, Bounded)

cadenceToText :: RecurringCadence -> Text
cadenceToText CadenceMonthly   = "monthly"
cadenceToText CadenceQuarterly = "quarterly"
cadenceToText CadenceAnnual    = "annual"

cadenceFromText :: Text -> Maybe RecurringCadence
cadenceFromText "monthly"   = Just CadenceMonthly
cadenceFromText "quarterly" = Just CadenceQuarterly
cadenceFromText "annual"    = Just CadenceAnnual
cadenceFromText _           = Nothing

-- | A strictly-positive 'Cents' amount (AUDIT-29, D-4A): the constructor
-- is deliberately not exported, so a 'Domain.Recurring.RecurringRule''s
-- amount can only ever be built through 'mkPositiveCents' — unlike the
-- old bare 'Cents' field, there is no way to hold a zero or negative
-- recurring amount in memory at all.
newtype PositiveCents = PositiveCents Cents
  deriving stock (Eq, Ord, Show)

mkPositiveCents :: Cents -> Either DomainError PositiveCents
mkPositiveCents c
  | c <= zeroCents = Left RecurringAmountMustBePositive
  | otherwise = Right (PositiveCents c)

positiveCentsToCents :: PositiveCents -> Cents
positiveCentsToCents (PositiveCents c) = c

-- | A calendar day-of-month, @[1,31]@ (AUDIT-29, D-4A) — the same bound
-- 'Domain.Error.InvalidExpectedDay' already enforced on a bare 'Int',
-- now unrepresentable any other way.
newtype DayOfMonth = DayOfMonth Int
  deriving stock (Eq, Ord, Show)

mkDayOfMonth :: Int -> Either DomainError DayOfMonth
mkDayOfMonth d
  | d < 1 || d > 31 = Left (InvalidExpectedDay d)
  | otherwise = Right (DayOfMonth d)

dayOfMonthToInt :: DayOfMonth -> Int
dayOfMonthToInt (DayOfMonth d) = d

-- | A calendar month number, @[1,12]@ (AUDIT-29, D-4A) — the anchor
-- month payload of 'Domain.Recurring.RecurringSchedule''s quarterly\/
-- annual constructors, so an out-of-range anchor can never be carried
-- inside one.
newtype MonthOfYear = MonthOfYear Int
  deriving stock (Eq, Ord, Show)

mkMonthOfYear :: Int -> Either DomainError MonthOfYear
mkMonthOfYear m
  | m < 1 || m > 12 = Left (InvalidMonth m)
  | otherwise = Right (MonthOfYear m)

monthOfYearToInt :: MonthOfYear -> Int
monthOfYearToInt (MonthOfYear m) = m

-- | An IBAN linking an 'Domain.Account.Account' to a real bank account
-- (AUDIT-29, D-4A) — normalized (see 'normalizeIbanText') and capped at the
-- ISO 13616 maximum length, so Track C's importer can match an
-- uploaded statement's own account identifier, and a counterparty
-- IBAN, against this same normalized form. The constructor is
-- deliberately not exported: the only way to build one is 'mkIban'.
newtype Iban = Iban Text
  deriving stock (Eq, Ord, Show)

-- | Uppercase, alphanumeric-only, every other character (spaces,
-- dashes) stripped — so @"NL91 ABNA 0417 164300"@, copy-pasted with
-- its usual grouping spaces, and the bank's own compact
-- @"NL91ABNA0417164300"@ both normalize identically. Exported (not
-- just 'mkIban') for AUDIT-30: 'Domain.Import.Camt053' needs this same
-- normalization on counterparty text that may turn out empty or
-- over-length, i.e. before deciding whether it's a usable 'Iban' at
-- all.
normalizeIbanText :: Text -> Text
normalizeIbanText raw = Text.map toUpper (Text.filter isAlphaNum raw)

-- | 'Nothing' for an empty-after-normalizing input (e.g. a blank form
-- field) or one longer than 34 characters (ISO 13616's own maximum
-- IBAN length, so an implausibly long string is never stored as one).
mkIban :: Text -> Maybe Iban
mkIban raw =
  let norm = normalizeIbanText raw
  in if Text.null norm || Text.length norm > 34 then Nothing else Just (Iban norm)

ibanToText :: Iban -> Text
ibanToText (Iban t) = t

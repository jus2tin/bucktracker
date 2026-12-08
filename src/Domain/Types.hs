{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Fundamental domain types: money, months, IDs and simple enums.
--
-- Everything here is total: @error@, @head@ and @fromJust@ are never
-- used. Where a value could be invalid, the smart constructor returns an
-- 'Either' 'Domain.Error.DomainError' instead of crashing.
--
-- MOD-1: 'Cents'\/'PositiveCents' now live in "Domain.Algebra" (for
-- their 'Data.Group.Group'\/'Torsor' instances) and 'YearMonth' in
-- "Domain.Calendar" (for its packed representation); the IDs live in
-- "Domain.Id" (so 'Domain.Error.UnknownAccountId' can carry a typed
-- 'AccountId' without a module cycle). This module re-exports all of
-- them unchanged, so every existing @import Domain.Types (...)@ at a
-- call site keeps working without a single line of import churn.
module Domain.Types
  ( -- * Money (now "Domain.Algebra")
    Cents
  , zeroCents
  , cents
  , centsValue
  , negateCents
  , scaleCents
  , splitEvenly

    -- * Months (now "Domain.Calendar")
  , YearMonth
  , mkYearMonth
  , dayToYearMonth
  , nextYearMonth
  , prevYearMonth
  , yearMonthToText
  , parseYearMonth

    -- * IDs (now "Domain.Id")
  , AccountId (..)
  , CategoryGroupId (..)
  , CategoryId (..)
  , TransactionId (..)
  , TransferId (..)
  , ImportHash (..)
  , RecurringRuleId (..)
  , ScenarioId (..)
  , ForecastEventId (..)
  , PayeeRuleId (..)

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

    -- * Sealed scalars (AUDIT-29, D-4A; 'PositiveCents' now "Domain.Algebra")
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
import Data.Text (Text)
import qualified Data.Text as Text
import Domain.Algebra (Cents, PositiveCents, cents, centsValue, mkPositiveCents, negateCents, positiveCentsToCents, scaleCents, splitEvenly, zeroCents)
import Domain.Calendar (YearMonth, dayToYearMonth, mkYearMonth, nextYearMonth, parseYearMonth, prevYearMonth, yearMonthToText)
import Domain.Error (DomainError (..))
import Domain.Id (AccountId (..), CategoryGroupId (..), CategoryId (..), ForecastEventId (..), PayeeRuleId (..), RecurringRuleId (..), ScenarioId (..), TransactionId (..), TransferId (..))

-- | Hash of an imported source transaction (CSV/CAMT.053, a later
-- phase), used to deduplicate re-imports. Still unused in v0.1.
newtype ImportHash = ImportHash Text
  deriving stock (Eq, Ord, Show)

-- | Checking/Savings/Cash/CreditCard are "on-budget"; Tracking doesn't
-- count toward Ready to Assign (e.g. investments). 'CreditCard' (Step
-- SET-4, DECISIONS.md §5): a card purchase is real on-budget spending
-- the moment it's categorized — its negative balance is exactly how
-- much of that spending hasn't been paid off in cash yet — not a
-- separate "debt" concept; see 'Domain.Budget.applyCreditCardReservations'
-- for the auto-reservation law that keeps its payment envelope backed.
data AccountType = Checking | Savings | Cash | Tracking | CreditCard
  deriving stock (Eq, Ord, Show, Enum, Bounded)

isOnBudgetType :: AccountType -> Bool
isOnBudgetType Tracking = False
isOnBudgetType _        = True

-- | Canonical text representation, used both as the SQLite TEXT value
-- (Db.Field) and as the HTML form value (Api) — a single source of
-- truth instead of duplicating the mapping in two places.
accountTypeToText :: AccountType -> Text
accountTypeToText Checking   = "checking"
accountTypeToText Savings    = "savings"
accountTypeToText Cash       = "cash"
accountTypeToText Tracking   = "tracking"
accountTypeToText CreditCard = "credit_card"

accountTypeFromText :: Text -> Maybe AccountType
accountTypeFromText "checking"    = Just Checking
accountTypeFromText "savings"     = Just Savings
accountTypeFromText "cash"        = Just Cash
accountTypeFromText "tracking"    = Just Tracking
accountTypeFromText "credit_card" = Just CreditCard
accountTypeFromText _             = Nothing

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
-- all. 'Domain.Account.normalizeIban' also delegates here (MOD-1), so
-- the alphanumeric-uppercase rule is written exactly once.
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

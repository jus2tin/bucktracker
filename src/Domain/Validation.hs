-- | Small, shared validation helpers for the Domain layer.
--
-- Exists so that Db.* can run a validation before inserting a row (i.e.
-- before a real database ID is known), without having to make up a fake
-- ID just to call an @mk*@ smart constructor.
module Domain.Validation
  ( nonEmptyName
  , validatePayee
  , validateDayBounds
  , NonEmptyName
  , mkNonEmptyName
  , nonEmptyNameToText

    -- * Sealed scalars (AUDIT-48)
  , PayeeText
  , mkPayeeText
  , payeeTextToText
  , BoundedDay
  , mkBoundedDay
  , boundedDayToDay
  , Sha256Hex
  , mkSha256Hex
  , sha256HexToText

    -- * Accumulating validation (AUDIT-40)
  , Validation (..)
  ) where

import Data.Char (isControl, isDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, toGregorian)
import Domain.Error (DomainError (DateOutOfRange, EmptyName, InvalidCharacters, NameTooLong))

maxNameLength :: Int
maxNameLength = 80

maxPayeeLength :: Int
maxPayeeLength = 160

-- | Rejects an empty or whitespace-only name, a name containing a
-- control character, or one longer than @maxNameLength@ (AUDIT-08) —
-- otherwise returns the trimmed name. @kind@ names the kind of entity
-- (e.g. "account") for a decent error message.
nonEmptyName :: Text -> Text -> Either DomainError Text
nonEmptyName kind name
  | Text.null stripped = Left (EmptyName kind)
  | Text.any isControl stripped = Left (InvalidCharacters kind)
  | Text.length stripped > maxNameLength = Left (NameTooLong kind maxNameLength)
  | otherwise = Right stripped
  where
    stripped = Text.strip name

-- | A transaction's free-form payee (DECISIONS.md §3, "Payee"):
-- trimmed, capped at @maxPayeeLength@, no control characters — but
-- (unlike 'nonEmptyName') an empty payee is allowed, since nothing else
-- in the domain requires one. Now just 'mkPayeeText' with the sealed
-- wrapper immediately peeled back off, kept for every existing caller
-- that still wants a plain 'Text' (AUDIT-48).
validatePayee :: Text -> Either DomainError Text
validatePayee = fmap payeeTextToText . mkPayeeText

-- | A sealed, already-'Domain.Validation.validatePayee'-checked payee (AUDIT-48): the
-- constructor is deliberately not exported, same convention as
-- 'NonEmptyName'. Every transport surface that can set a payee (an
-- HTML form, @\/api\/v1@, @--mcp@, an import row, 'Domain.Archive.Codec')
-- goes through 'Domain.Validation.validatePayee' before ever reaching
-- 'Domain.Transaction.mkInflowTransaction'\/'Domain.Transaction.mkSpendingTransaction' —
-- but (AUDIT-48) those two constructors themselves still take a plain
-- 'Text', not this sealed wrapper, so that's enforced by convention at
-- each boundary, not by the type system on the 'Domain.Transaction.Transaction'
-- constructors; see their own Haddock for why closing that last gap is
-- a deliberately deferred, separate decision.
newtype PayeeText = PayeeText Text
  deriving stock (Eq, Ord, Show)

mkPayeeText :: Text -> Either DomainError PayeeText
mkPayeeText payee
  | Text.any isControl stripped = Left (InvalidCharacters "payee")
  | Text.length stripped > maxPayeeLength = Left (NameTooLong "payee" maxPayeeLength)
  | otherwise = Right (PayeeText stripped)
  where
    stripped = Text.strip payee

payeeTextToText :: PayeeText -> Text
payeeTextToText (PayeeText t) = t

-- | Rejects a 'Day' whose year falls outside @[1900, 2200]@ (AUDIT-42) —
-- the range 'Domain.Calendar.YearMonth' already confines every budget
-- month to. A raw 'Day' decoded straight from JSON has no such bound of
-- its own, and one outside it would be silently clamped onto the
-- nearest representable month by 'Domain.Calendar.dayToYearMonth'. Now
-- just 'mkBoundedDay' with the sealed wrapper peeled back off
-- (AUDIT-48).
validateDayBounds :: Day -> Either DomainError Day
validateDayBounds = fmap boundedDayToDay . mkBoundedDay

-- | A sealed, already-'validateDayBounds'-checked 'Day' (AUDIT-48): see
-- 'PayeeText'’s own Haddock — the same "checked by convention at each
-- transport boundary, not yet by the type system on
-- 'Domain.Transaction.mkInflowTransaction'\/'Domain.Transaction.mkSpendingTransaction'
-- themselves" caveat applies here too.
-- 'Domain.Transaction.mkTransferPair' is the one 'Domain.Transaction.Transaction'
-- constructor that does call 'validateDayBounds' directly, since it has
-- no transport-surface caller of its own to rely on instead.
newtype BoundedDay = BoundedDay Day
  deriving stock (Eq, Ord, Show)

mkBoundedDay :: Day -> Either DomainError BoundedDay
mkBoundedDay day
  | year < 1900 || year > 2200 = Left (DateOutOfRange day)
  | otherwise = Right (BoundedDay day)
  where
    (year, _, _) = toGregorian day

boundedDayToDay :: BoundedDay -> Day
boundedDayToDay (BoundedDay d) = d

-- | A validated SHA-256 digest, as lowercase hex (AUDIT-48): exactly 64
-- characters, each @\'0\'..\'9\'@ or @\'a\'..\'f\'@ — never uppercase
-- (closing the case-confusion edge case a plain 'Data.Char.isHexDigit'
-- bound would still accept). Every hash this application itself
-- computes ('Domain.Import.sha256Hex', hence
-- 'Domain.ApiToken.hashToken' too) already satisfies this, by
-- construction; this is what 'Domain.ApiToken.mkApiToken'\/
-- 'Domain.Webhook.mkWebhook' re-validate a caller-supplied digest
-- against (defense in depth, same stance as 'Domain.Iban.mkIban').
newtype Sha256Hex = Sha256Hex Text
  deriving stock (Eq, Ord, Show)

mkSha256Hex :: Text -> Maybe Sha256Hex
mkSha256Hex t
  | Text.length t == 64 && Text.all isLowerHexDigit t = Just (Sha256Hex t)
  | otherwise = Nothing
  where
    isLowerHexDigit c = isDigit c || (c >= 'a' && c <= 'f')

sha256HexToText :: Sha256Hex -> Text
sha256HexToText (Sha256Hex t) = t

-- | A sealed, already-'nonEmptyName'-validated name (AUDIT-29, D-4A):
-- the constructor is deliberately not exported, so the only way to get
-- one is 'mkNonEmptyName' actually running the same checks
-- 'nonEmptyName' does. Not yet threaded through any existing domain
-- type's field (that would ripple into every place currently reading
-- e.g. @account.name@\/@rule.name@ as plain 'Text') — exists so a
-- /new/ name-carrying field can be sealed from the start instead of
-- repeating 'nonEmptyName'’s raw-'Text' convention.
newtype NonEmptyName = NonEmptyName Text
  deriving stock (Eq, Ord, Show)

mkNonEmptyName :: Text -> Text -> Either DomainError NonEmptyName
mkNonEmptyName kind raw = NonEmptyName <$> nonEmptyName kind raw

nonEmptyNameToText :: NonEmptyName -> Text
nonEmptyNameToText (NonEmptyName t) = t

-- | A zero-dependency error-accumulating validation (AUDIT-40, vetoed
-- "validation-selective" under the Rent Test): unlike 'Either', whose
-- 'Applicative' short-circuits on the first 'Left', @'Validation' e@'s
-- own 'Applicative' instance combines *every* 'Failure' it meets via
-- @e@'s 'Semigroup' — so 'Domain.Archive.Verify.validateAndVerifyArchive'
-- can report every cross-entity problem a hand-edited archive has in one
-- pass, instead of only the first.
data Validation e a
  = Failure e
  | Success a
  deriving stock (Eq, Show, Functor)

instance Semigroup e => Applicative (Validation e) where
  pure = Success

  Failure e1 <*> Failure e2 = Failure (e1 <> e2)
  Failure e1 <*> Success _  = Failure e1
  Success _  <*> Failure e2 = Failure e2
  Success f  <*> Success a  = Success (f a)

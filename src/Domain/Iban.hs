-- | The sealed 'Domain.Iban.Iban' newtype, in a leaf module of its own (AUDIT-42,
-- moved out of "Domain.Types", which re-exports all of it unchanged):
-- 'Domain.Error.DuplicateIban' carries one, and "Domain.Types" itself
-- imports "Domain.Error" — the same reason "Domain.Id" is a leaf.
module Domain.Iban
  ( Iban
  , mkIban
  , ibanToText
  , normalizeIbanText
  ) where

import Data.Char (isAlphaNum, toUpper)
import Data.Text (Text)
import qualified Data.Text as Text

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
-- over-length, i.e. before deciding whether it's a usable 'Domain.Iban.Iban' at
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

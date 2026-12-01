{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The 'Account' domain type and its smart constructors: 'mkAccount'
-- validates a new account, 'unsafeReconstructAccount' rebuilds one
-- already-valid from storage (DECISIONS.md §8, M-10).
module Domain.Account
  ( Account
  , mkAccount
  , unsafeReconstructAccount
  , isOnBudget
  , isArchived
  , sameBudgetStatus
  , normalizeIban
  ) where

import Data.Char (isAlphaNum, toUpper)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Domain.Error (DomainError)
import Domain.Types (AccountId, AccountType (..), Iban, isOnBudgetType, mkIban)
import Domain.Validation (nonEmptyName)
import GHC.Records (HasField (getField))

-- | An account. The opening balance is deliberately not stored as a
-- field, but as a plain 'Domain.Transaction.Inflow' transaction on this
-- account (see DECISIONS.md §3, "Accounts").
--
-- @archivedAt@: soft delete (DECISIONS.md §7) — 'Nothing' means
-- active; an archived account keeps existing for historical
-- transactions, but no longer belongs in new pickers.
--
-- @iban@: optional, sealed (see 'Domain.Types.mkIban') IBAN linking
-- this account to a real bank account, so Track C's importer can
-- auto-match an uploaded statement to the right account and
-- auto-detect internal transfers via a counterparty IBAN match.
-- 'Nothing' means not linked yet.
--
-- The data constructor and its @_acc*@ fields are deliberately
-- unexported (under 'NoFieldSelectors', no top-level selector function
-- exists for them anyway): the only public, read-only access is via
-- the 'HasField' instances below, reached through 'OverloadedRecordDot'
-- (@acc.name@); the only ways to *build* one are 'mkAccount' and
-- 'unsafeReconstructAccount'.
data Account = Account
  { _accId               :: AccountId
  , _accName             :: Text
  , _accType             :: AccountType
  , _accArchivedAt       :: Maybe UTCTime
  , _accIban             :: Maybe Iban
  , _accLastReconciledAt :: Maybe UTCTime
  } deriving stock (Eq, Show)

instance HasField "id" Account AccountId where
  getField Account {_accId = x} = x

instance HasField "name" Account Text where
  getField Account {_accName = x} = x

instance HasField "accountType" Account AccountType where
  getField Account {_accType = x} = x

instance HasField "archivedAt" Account (Maybe UTCTime) where
  getField Account {_accArchivedAt = x} = x

instance HasField "iban" Account (Maybe Iban) where
  getField Account {_accIban = x} = x

-- | When this account's balance was last confirmed against a bank
-- statement via 'Db.Transaction.Edit.reconcileAccountIfMatches'.
-- 'Nothing' means never reconciled yet.
instance HasField "lastReconciledAt" Account (Maybe UTCTime) where
  getField Account {_accLastReconciledAt = x} = x

-- | A newly created account is, by definition, not archived yet. The
-- IBAN is taken raw (as it arrived from an HTML form field, "" when
-- left blank) and sealed via 'Domain.Types.mkIban' rather than
-- requiring the caller to do that first; an invalid\/overlong IBAN
-- quietly becomes 'Nothing' here (AUDIT-29), same as a blank one — the
-- account is still created, just without a linked IBAN.
mkAccount :: AccountId -> Text -> AccountType -> Text -> Either DomainError Account
mkAccount aid name ty rawIban =
  (\n -> Account aid n ty Nothing (mkIban rawIban) Nothing) <$> nonEmptyName "account" name

-- | Rebuilds an 'Account' from data that's already valid — a row read
-- back from storage, which only exists because 'mkAccount'/'nonEmptyName'
-- already validated it once at insert time. The ordinary data
-- constructor is deliberately not exported (DECISIONS.md §8, M-10), so
-- this is the one sanctioned way for 'Db.Account' to turn a row back
-- into an 'Account' without re-running validation on every read; it is
-- not a second smart constructor, and any other caller is responsible
-- for the invariant itself.
unsafeReconstructAccount :: AccountId -> Text -> AccountType -> Maybe UTCTime -> Maybe Iban -> Maybe UTCTime -> Account
unsafeReconstructAccount = Account

-- | Uppercase, alphanumeric-only, every whitespace character stripped
-- (so "NL91 ABNA 0417 164300", copy-pasted with its usual grouping
-- spaces, and the bank's own compact "NL91ABNA0417164300" both
-- normalize identically) — 'Nothing' for an empty or whitespace-only
-- input, since "" isn't a meaningful IBAN to store. Shared by
-- 'Domain.Import' for matching an uploaded statement's own account IBAN
-- and counterparty IBANs against this same normalized form — kept as
-- plain 'Text' (not 'Domain.Types.Iban') here deliberately: that
-- matching happens against free-form statement text that may itself be
-- blank or over-length, long before (if ever) it becomes a real
-- 'Domain.Types.Iban' (AUDIT-29/AUDIT-30).
normalizeIban :: Text -> Maybe Text
normalizeIban raw =
  let cleaned = Text.map toUpper (Text.filter isAlphaNum raw)
  in if Text.null cleaned then Nothing else Just cleaned

isOnBudget :: Account -> Bool
isOnBudget acc = isOnBudgetType acc.accountType

isArchived :: Account -> Bool
isArchived acc = case acc.archivedAt of
  Just _  -> True
  Nothing -> False

-- | Whether two accounts have the same "budget status" (both on-budget,
-- or both tracking). A transfer between an on-budget and a tracking
-- account isn't supported in v0.1 — see DECISIONS.md §3 for why that
-- would break the core invariant. From Phase 2 onward this is also
-- actually enforced: 'Db.Transaction.insertTransfer' uses this function
-- to check the two accounts it looked up, and otherwise returns
-- 'Domain.Error.TransferRequiresMatchingBudgetStatus'.
sameBudgetStatus :: Account -> Account -> Bool
sameBudgetStatus a b = isOnBudget a == isOnBudget b

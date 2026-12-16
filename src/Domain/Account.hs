-- | The 'Account' domain type and its smart constructors: 'mkAccount'
-- validates a new account, 'unsafeReconstructAccount' rebuilds one
-- already-valid from storage (DECISIONS.md §8, M-10).
module Domain.Account
  ( Account
  , mkAccount
  , AccountFields (..)
  , unsafeReconstructAccount
  , isOnBudget
  , isArchived
  , sameBudgetStatus
  , normalizeIban
  , parseOptionalIban

    -- * AccountKind (Post-Track 9 AccountKind refactor)
  , AccountKind (..)
  , mkAccountKind
  , accountKindType
  , accountKindPaymentCategoryId

    -- * Accounts Strip (MOD-1)
  , AccountStripItem (..)
  , buildAccountsStrip
  , StripAccumulator (..)
  ) where

import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Domain.Error (DomainError (InvalidIban))
import Domain.Id (AccountId, CategoryId, findWithDefaultId, fromListWithId)
import Domain.Transaction (Transaction, transactionAmount)
import Domain.Types (AccountType (..), Cents, Iban, TransactionStatus (Uncleared), isOnBudgetType, mkIban, normalizeIbanText, zeroCents)
import Domain.Validation (nonEmptyName)
import GHC.Records (HasField (getField))

-- | An account's own type, sealed (Post-Track 9 AccountKind refactor)
-- so a 'CreditCardAccount' always carries its dedicated payment
-- category and no other kind ever can — closing the hole where
-- 'mkAccount' used to accept a bare 'AccountType' and a disconnected
-- @Maybe CategoryId@ that could silently disagree with each other
-- (e.g. a @CreditCard@ with 'Nothing'). A plain 'Eq'\/'Show' ADT, not
-- itself invariant-guarded beyond the pairing 'mkAccountKind' checks —
-- every constructor is freely exported.
data AccountKind
  = CheckingAccount
  | SavingsAccount
  | CashAccount
  | TrackingAccount
  | CreditCardAccount CategoryId
  deriving stock (Eq, Show)

-- | The one place an @(AccountType, Maybe CategoryId)@ pair (as read
-- back from a database row, or decoded from a portable archive) is
-- turned into an 'AccountKind' — 'Just' iff the pair matches
-- @migrations\/0012_credit_card_accounts.sql@'s own coupled @CHECK@:
-- 'Domain.Types.CreditCard' paired with 'Just' a 'CategoryId', or any
-- other 'AccountType' paired with 'Nothing'. Every other combination
-- (a @CreditCard@ with no payment category, or a non-@CreditCard@
-- carrying one) is 'Nothing' — unrepresentable as an 'AccountKind' at
-- all, rather than a value callers have to keep re-checking.
mkAccountKind :: AccountType -> Maybe CategoryId -> Maybe AccountKind
mkAccountKind CreditCard (Just cid) = Just (CreditCardAccount cid)
mkAccountKind CreditCard Nothing    = Nothing
mkAccountKind Checking   Nothing    = Just CheckingAccount
mkAccountKind Savings    Nothing    = Just SavingsAccount
mkAccountKind Cash       Nothing    = Just CashAccount
mkAccountKind Tracking   Nothing    = Just TrackingAccount
mkAccountKind _          (Just _)   = Nothing

-- | The 'AccountType' an 'AccountKind' corresponds to — the read-only
-- half of 'mkAccountKind''s own pairing, kept as a plain total function
-- (never the other way around) since every 'AccountKind' always names
-- exactly one 'AccountType'.
accountKindType :: AccountKind -> AccountType
accountKindType CheckingAccount       = Checking
accountKindType SavingsAccount        = Savings
accountKindType CashAccount           = Cash
accountKindType TrackingAccount       = Tracking
accountKindType (CreditCardAccount _) = CreditCard

-- | An 'AccountKind''s own payment category, if it has one — 'Just'
-- for 'CreditCardAccount' and 'Nothing' for every other kind, by
-- construction (never a separate check against the kind's own tag).
accountKindPaymentCategoryId :: AccountKind -> Maybe CategoryId
accountKindPaymentCategoryId (CreditCardAccount cid) = Just cid
accountKindPaymentCategoryId _                       = Nothing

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
  , _accKind             :: AccountKind
  , _accArchivedAt       :: Maybe UTCTime
  , _accIban             :: Maybe Iban
  , _accLastReconciledAt :: Maybe UTCTime
  } deriving stock (Eq, Show)

instance HasField "id" Account AccountId where
  {-# INLINE getField #-}
  getField Account {_accId = x} = x

instance HasField "name" Account Text where
  {-# INLINE getField #-}
  getField Account {_accName = x} = x

-- | This account's own 'AccountKind' — the one field 'Account' is now
-- sealed on (Post-Track 9 AccountKind refactor): 'accountType' and
-- 'paymentCategoryId' below are both just read-only views onto it.
instance HasField "kind" Account AccountKind where
  {-# INLINE getField #-}
  getField Account {_accKind = x} = x

instance HasField "accountType" Account AccountType where
  {-# INLINE getField #-}
  getField Account {_accKind = x} = accountKindType x

instance HasField "archivedAt" Account (Maybe UTCTime) where
  {-# INLINE getField #-}
  getField Account {_accArchivedAt = x} = x

instance HasField "iban" Account (Maybe Iban) where
  {-# INLINE getField #-}
  getField Account {_accIban = x} = x

-- | When this account's balance was last confirmed against a bank
-- statement via 'Db.Transaction.Edit.reconcileAccountIfMatches'.
-- 'Nothing' means never reconciled yet.
instance HasField "lastReconciledAt" Account (Maybe UTCTime) where
  {-# INLINE getField #-}
  getField Account {_accLastReconciledAt = x} = x

-- | A 'Domain.Types.CreditCard' account's own dedicated payment
-- category (Step SET-4, spec §5.1), created atomically alongside the
-- account by 'Db.Account.insertAccount' — 'Domain.Budget.applyCreditCardReservations'
-- reserves cash into it as the card is spent, so its own available
-- balance always reflects how much of the card's current balance is
-- already cash-backed. 'Nothing' for every other account type —
-- unrepresentable otherwise now that 'AccountKind' carries the pairing
-- itself, rather than re-validated here.
instance HasField "paymentCategoryId" Account (Maybe CategoryId) where
  {-# INLINE getField #-}
  getField Account {_accKind = x} = accountKindPaymentCategoryId x

-- | A newly created account is, by definition, not archived yet. The
-- IBAN is taken raw (as it arrived from an HTML form field, "" when
-- left blank) and sealed via 'parseOptionalIban' rather than requiring
-- the caller to do that first: blank means "no IBAN", anything else
-- that isn't a usable one is rejected (AUDIT-42).
mkAccount :: AccountId -> Text -> AccountKind -> Text -> Either DomainError Account
mkAccount aid name kind rawIban = do
  validName <- nonEmptyName "account" name
  iban <- parseOptionalIban rawIban
  pure (Account aid validName kind Nothing iban Nothing)

-- | An optional IBAN form field: 'Nothing' when left blank, 'InvalidIban'
-- when filled in with something 'Domain.Types.mkIban' rejects (AUDIT-42).
-- The two must stay distinguishable — folding a mistyped IBAN into "no
-- IBAN" tells the user nothing while quietly disabling statement
-- auto-matching. Shared by 'mkAccount', 'Db.Account.insertAccount' and
-- the @\/accounts\/:id\/iban@ handler.
parseOptionalIban :: Text -> Either DomainError (Maybe Iban)
parseOptionalIban raw
  | Text.null (Text.strip raw) = Right Nothing
  | otherwise = maybe (Left InvalidIban) (Right . Just) (mkIban raw)

-- | Rebuilds an 'Account' from data that's already valid — a row read
-- back from storage, which only exists because 'mkAccount'/'nonEmptyName'
-- already validated it once at insert time. The ordinary data
-- constructor is deliberately not exported (DECISIONS.md §8, M-10), so
-- this is the one sanctioned way for 'Db.Account' to turn a row back
-- into an 'Account' without re-running validation on every read; it is
-- not a second smart constructor, and any other caller is responsible
-- for the invariant itself.
-- Named (AUDIT-40), not positional: 'Account' carries two adjacent
-- 'Maybe' 'UTCTime' fields ('archivedAt' and 'lastReconciledAt') that a
-- positional call could silently transpose.
data AccountFields = AccountFields
  { id               :: AccountId
  , name             :: Text
  , kind             :: AccountKind
  , archivedAt       :: Maybe UTCTime
  , iban             :: Maybe Iban
  , lastReconciledAt :: Maybe UTCTime
  } deriving stock (Eq, Show)

unsafeReconstructAccount :: AccountFields -> Account
unsafeReconstructAccount f =
  Account f.id f.name f.kind f.archivedAt f.iban f.lastReconciledAt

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
-- 'Domain.Types.Iban' (AUDIT-29/AUDIT-30). Delegates the actual
-- uppercase\/alphanumeric-only rule to 'Domain.Types.normalizeIbanText'
-- (MOD-1) instead of repeating it, so there is exactly one place that
-- rule is written.
normalizeIban :: Text -> Maybe Text
normalizeIban raw =
  let cleaned = normalizeIbanText raw
  in if Text.null cleaned then Nothing else Just cleaned

-- | One account's row in the persistent Accounts Strip (Track UX Step
-- UX-1, @docs/phases/phase-02-hardening-and-forecasting.md@ lines
-- 251-261): the account itself alongside its live balance\/cleared
-- balance and how many of its own transactions are still
-- 'Domain.Types.Uncleared'. A plain DTO, not an invariant-bearing
-- domain type, hence 'DuplicateRecordFields'\/'NoFieldSelectors' at the
-- top of this module (its own @clearedBalance@ field would otherwise
-- collide with a same-named function elsewhere).
data AccountStripItem = AccountStripItem
  { account        :: Account
  , balance        :: Cents
  , clearedBalance :: Cents
  , unclearedCount :: Int
  } deriving stock (Eq, Show)

-- | One account's running totals, folded in a single left-to-right
-- pass over every transaction (MOD-1) — the 'Semigroup'\/'Monoid'
-- accumulator 'buildAccountsStrip' buckets @txs@ into, by
-- 'Domain.Transaction.Transaction.accountId', before ever looking at
-- @accounts@ itself.
data StripAccumulator = StripAccumulator
  { saBalance        :: Cents
  , saCleared        :: Cents
  , saUnclearedCount :: Int
  } deriving stock (Eq, Show)

instance Semigroup StripAccumulator where
  StripAccumulator b1 c1 u1 <> StripAccumulator b2 c2 u2 =
    StripAccumulator (b1 <> b2) (c1 <> c2) (u1 + u2)

instance Monoid StripAccumulator where
  mempty = StripAccumulator zeroCents zeroCents 0

-- | Every account's live balance\/cleared balance\/uncleared count
-- (Track UX Step UX-1), in one $O(T + A \log A)$ pass over @txs@
-- instead of the $O(T \times A)$ a per-account re-filter of the whole
-- ledger used to cost (MOD-1: moved here from "Db.Transaction" so
-- "Api.*" can build this straight off a snapshot it already holds,
-- without a second DB round trip — 'Db.Transaction.loadAccountsStripSnapshot'
-- now just calls this).
--
-- Order: active on-budget accounts, then active tracking accounts,
-- then archived accounts but only those that still carry a non-zero
-- balance (an archived, already-zeroed-out account has nothing left to
-- show here) — matching 'Account''s own account-type grouping.
-- 'sortOn' is stable, so within each group accounts keep their
-- incoming order (the same order 'Db.Account.listAccounts' returns,
-- when @accounts@ comes straight from there).
buildAccountsStrip :: [Account] -> [Transaction] -> [AccountStripItem]
buildAccountsStrip accounts txs = sortOn stripRank (filter isRelevant items)
  where
    perAccount =
      fromListWithId (<>)
        [ (tx.accountId, deltaFor tx) | tx <- txs ]

    deltaFor tx = StripAccumulator
      { saBalance        = transactionAmount tx
      , saCleared        = if tx.status /= Uncleared then transactionAmount tx else zeroCents
      , saUnclearedCount = if tx.status == Uncleared then 1 else 0
      }

    items = [ toStripItem a (findWithDefaultId mempty a.id perAccount) | a <- accounts ]

    toStripItem a acc = AccountStripItem
      { account        = a
      , balance        = acc.saBalance
      , clearedBalance = acc.saCleared
      , unclearedCount = acc.saUnclearedCount
      }

    isRelevant item = not (isArchived item.account) || item.balance /= zeroCents
    stripRank item
      | isArchived item.account = 2 :: Int
      | isOnBudget item.account = 0
      | otherwise = 1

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

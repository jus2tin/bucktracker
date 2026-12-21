-- | The 'Transaction' domain type. Every transaction is exactly one of
-- 'Categorized', 'Inflow', or a 'Domain.Transaction.TransferLeg' ('Categorization') — a
-- type-level guarantee of invariant 5, not something validated after
-- the fact (DECISIONS.md §3-5).
module Domain.Transaction
  ( TransactionLine (..)
  , Categorization (Categorized, Inflow, TransferLegReal)
  , pattern TransferLeg
  , Transaction
  , transactionAmount
  , mkInflowTransaction
  , mkSpendingTransaction
  , mkTransferPair
  , unsafeTransactionCtor
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (Day)
import Domain.Error (DomainError (..))
import Domain.Validation (validateDayBounds)
import Domain.Types
  ( AccountId
  , Cents
  , CategoryId
  , ImportHash
  , TransactionId
  , TransactionStatus
  , TransferId
  , negateCents
  , zeroCents
  )
import GHC.Records (HasField (getField))

-- | One line of an (optionally split) transaction. A pure value with
-- no cross-field invariant of its own, so its fields are plain and
-- exported (@TransactionLine (..)@) rather than hidden behind
-- @HasField@ instances.
data TransactionLine = TransactionLine
  { categoryId :: CategoryId
  , amount     :: Cents
  } deriving stock (Eq, Show)

-- | Where a transaction's amount goes. A closed sum type: a transaction
-- is always exactly one of the three, never "none of them" or "both" —
-- that makes invariant 5 ("every non-transfer transaction has a
-- category, or is a split") a type-level guarantee for the
-- 'Categorized' branch.
data Categorization
  = -- | A normal expense/income, split across one or more categories.
    -- 'NonEmpty' guarantees at least one line: "a split with no lines"
    -- is unrepresentable.
    Categorized (NonEmpty TransactionLine)
  | -- | Flows straight into Ready to Assign (income, opening balance).
    -- Deliberately has no category: this money *is* what still needs to
    -- be allocated. See DECISIONS.md §3 for why this is a deliberate
    -- exception rather than a gap in the invariant.
    Inflow Cents
  | -- | The other side of a transfer; touches no category and no Ready
    -- to Assign. Carries the opposite 'AccountId' and the (already
    -- signed) amount for *this* side of the transfer. The real
    -- constructor (AUDIT-48, sealed): never pattern-matched or built
    -- directly outside this module — every other module sees it only
    -- through the read-only @pattern TransferLeg@ below, so a transfer
    -- pair can only ever be built via 'mkTransferPair' or
    -- "Domain.Internal.Reconstruct" (firewalled there by .hlint.yaml).
    TransferLegReal TransferId AccountId Cents
  deriving stock (Eq, Show)

-- | Read-only view of 'TransferLegReal' (AUDIT-48): every call site
-- outside this module (pattern matches in "Domain.Budget",
-- "Domain.Export", "Api.View.Transactions", etc.) goes through this
-- pattern synonym instead of the real constructor, so none of them can
-- accidentally start *building* a 'Categorization' bypassing
-- 'mkTransferPair'\'s invariants (distinct accounts, distinct
-- transaction ids, a strictly positive amount, and the two legs always
-- summing to zero).
pattern TransferLeg :: TransferId -> AccountId -> Cents -> Categorization
pattern TransferLeg tid acc amt <- TransferLegReal tid acc amt

{-# COMPLETE Categorized, Inflow, TransferLeg #-}

-- | The data constructor and its @_tx*@ fields are deliberately
-- unexported (under @NoFieldSelectors@, no top-level selector function
-- exists for them anyway): the only public, read-only access is via
-- the @HasField@ instances below, reached through @OverloadedRecordDot@
-- (@tx.amount@, @tx.accountId@). The only ways to *build* one are
-- 'mkInflowTransaction', 'Domain.Transaction.mkSpendingTransaction', 'mkTransferPair', and
-- 'Domain.Internal.Reconstruct.unsafeReconstructTransaction' — so an external caller can no longer
-- substitute an unvalidated 'Categorization' into an existing
-- 'Transaction' via record-update syntax.
data Transaction = Transaction
  { _txId             :: TransactionId
  , _txAccount        :: AccountId
  , _txDate           :: Day
  , _txPayee          :: Text
  , _txStatus         :: TransactionStatus
  , _txCategorization :: Categorization
  , _txImportHash     :: Maybe ImportHash
  } deriving stock (Eq, Show)

instance HasField "id" Transaction TransactionId where
  {-# INLINE getField #-}
  getField Transaction {_txId = x} = x

instance HasField "accountId" Transaction AccountId where
  {-# INLINE getField #-}
  getField Transaction {_txAccount = x} = x

instance HasField "date" Transaction Day where
  {-# INLINE getField #-}
  getField Transaction {_txDate = x} = x

instance HasField "payee" Transaction Text where
  {-# INLINE getField #-}
  getField Transaction {_txPayee = x} = x

instance HasField "status" Transaction TransactionStatus where
  {-# INLINE getField #-}
  getField Transaction {_txStatus = x} = x

instance HasField "categorization" Transaction Categorization where
  {-# INLINE getField #-}
  getField Transaction {_txCategorization = x} = x

instance HasField "importHash" Transaction (Maybe ImportHash) where
  {-# INLINE getField #-}
  getField Transaction {_txImportHash = x} = x

-- | Not a stored field: computed from 'transactionAmount' every time,
-- so it can never drift from the lines/'Categorization' it's derived
-- from.
instance HasField "amount" Transaction Cents where
  {-# INLINE getField #-}
  getField = transactionAmount

-- | The total, signed effect of this transaction on the account
-- balance. For 'Categorized' this is, by definition, the sum of the
-- lines — a split can therefore never drift from the total (invariant
-- 3), because there's no separate total for it to drift from.
transactionAmount :: Transaction -> Cents
transactionAmount tx = case tx.categorization of
  Categorized ls         -> foldMap (.amount) ls
  Inflow amount          -> amount
  TransferLeg _ _ amount -> amount

mkInflowTransaction
  :: TransactionId
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> Cents
  -> Maybe ImportHash
  -> Transaction
mkInflowTransaction tid acc day payee status amount =
  Transaction tid acc day payee status (Inflow amount)

mkSpendingTransaction
  :: TransactionId
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> Transaction
mkSpendingTransaction tid acc day payee status lines' =
  Transaction tid acc day payee status (Categorized lines')

-- | Build the two linked halves of a transfer. By construction they
-- always sum to zero (invariant 2): one half is literally the negation
-- of the other, so there's no separate validation that could forget to
-- do that. The failure modes: both sides are the same account, the
-- amount isn't strictly positive (AUDIT-08, the direction of a transfer
-- is decided entirely by which account is "from" and which is "to", so
-- a zero/negative amount here would be a second, conflicting way to
-- flip that direction), or @day@ falls outside
-- 'Domain.Validation.validateDayBounds'’s @[1900, 2200]@ (AUDIT-48 —
-- closing the same out-of-range-date gap 'mkInflowTransaction'\/
-- 'Domain.Transaction.mkSpendingTransaction' already close, for the one 'Transaction'
-- constructor that previously had none at all).
mkTransferPair
  :: TransferId
  -> (TransactionId, AccountId) -- ^ (id, account) of the side that *loses* the money
  -> (TransactionId, AccountId) -- ^ (id, account) of the side that *receives* the money
  -> Day
  -> TransactionStatus
  -> Cents -- ^ the transferred amount, as a positive value
  -> Either DomainError (Transaction, Transaction)
mkTransferPair tid (fromTxId, fromAcc) (toTxId, toAcc) day status amount
  | fromAcc == toAcc = Left TransferRequiresDistinctAccounts
  | fromTxId == toTxId = Left TransferRequiresDistinctTransactionIds
  | amount <= zeroCents = Left TransferAmountMustBePositive
  | otherwise = validateDayBounds day *> Right
      ( Transaction fromTxId fromAcc day "Transfer" status
          (TransferLegReal tid toAcc (negateCents amount)) Nothing
      , Transaction toTxId toAcc day "Transfer" status
          (TransferLegReal tid fromAcc amount) Nothing
      )

-- | The real 'Transaction' constructor, exported only so
-- "Domain.Internal.Reconstruct" can rebuild one from data that's
-- already valid (a row read back from storage, a trusted archive, or a
-- QuickCheck generator) — firewalled there by .hlint.yaml, same as
-- 'TransferLegReal' above (AUDIT-48, replacing the old
-- @TransactionFields@\/@unsafeReconstructTransaction@ pair that used to
-- live in this module).
unsafeTransactionCtor :: TransactionId -> AccountId -> Day -> Text -> TransactionStatus -> Categorization -> Maybe ImportHash -> Transaction
unsafeTransactionCtor = Transaction

-- | Shared 'Arbitrary' instances and generators for the Domain tests.
--
-- Not production code (orphan instances are deliberate here, as is
-- customary in test suites), but still total: generators that could
-- "fail" (e.g. a smart constructor returning an 'Either') simply retry
-- instead of crashing — they're always called with valid input, so that
-- path is unreachable but never unsafe.
{-# OPTIONS_GHC -Wno-orphans #-}
module Domain.Gen
  ( genCents
  , genPositiveCents
  , genYearMonth
  , genDayIn
  , genAccount
  , genCategory
  , genArchivedAccount
  , genArchivedCategory
  , genOverflowDigits
  , World (..)
  , genWorld
  , MultiMonthWorld (..)
  , genMultiMonthWorld
  ) where

import Control.Monad (replicateM, zipWithM)
import Data.Either (fromRight)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Text as Text
import Data.Time (Day, UTCTime (UTCTime), fromGregorian, gregorianMonthLength)
import Domain.Account (Account, AccountFields (..), AccountKind (..), StripAccumulator (..), mkAccount, unsafeReconstructAccount)
import Domain.Budget (Assignment (..), CategoryMonth (..))
import Domain.Calendar (Months (..))
import Domain.Category (Category, CategoryFields (..), mkCategory, unsafeReconstructCategory)
import Domain.Id (IdMap, MonoidalMap, fromListId, fromListMM)
import Domain.Import.Rules (PayeeMatchMode (..))
import Domain.Percentage (BasisPoints, mkRawBasisPoints)
import Domain.Report (SignSplit (..))
import Domain.Settings
  ( AccentPalette
  , CategoryRolloverPolicy (..)
  , DefaultLanding
  , NumberLocale
  , OverspendPolicy
  , SurplusPolicy (..)
  , ThemeMode
  , UiDensity
  , mkSurplusPolicy
  )
import Domain.Transaction
  ( Categorization (..)
  , Transaction
  , TransactionFields (..)
  , TransactionLine (..)
  , mkInflowTransaction
  , mkSpendingTransaction
  , mkTransferPair
  , unsafeReconstructTransaction
  )
import Domain.Types
import Test.QuickCheck

-- * Basic types

-- | Bounded to +/- 1,000,000.00 EUR so sums over lists of reasonable
-- length never approach the limits of 'Data.Int.Int64'. Weighted so
-- 'zeroCents' and the +/-1 cent boundary come up regularly rather than
-- only by chance in a uniform range — exactly the values most likely to
-- trip up an off-by-one in rounding/rollover arithmetic.
-- | Replaces a 'Transaction''s id, keeping every other field — used to
-- assign unique, ascending ids across a generated 'World'/
-- 'MultiMonthWorld' after the fact (the raw constructor and its fields
-- are hidden, so this goes through 'unsafeReconstructTransaction'
-- rather than record-update syntax).
renumberTx :: TransactionId -> Transaction -> Transaction
renumberTx tid tx =
  unsafeReconstructTransaction
    TransactionFields
      { id = tid
      , accountId = tx.accountId
      , date = tx.date
      , payee = tx.payee
      , status = tx.status
      , categorization = tx.categorization
      , importHash = tx.importHash
      }

genCents :: Gen Cents
genCents =
  frequency
    [ (1, pure zeroCents)
    , (1, pure (cents 1))
    , (1, pure (cents (-1)))
    , (7, cents <$> choose (-100000000, 100000000))
    ]

instance Arbitrary Cents where
  arbitrary = genCents

-- | AUDIT-37: the shared orphan 'Arbitrary' instances
-- 'quickcheck-classes-base'\'s 'semigroupLaws'\/'monoidLaws' need (its
-- 'Proxy'-based API generates off the ambient 'Arbitrary' instance, not
-- a 'Gen' passed in directly) — each bounded the same way its own
-- hand-written generator already was, so the law suite in
-- 'Domain.CalendarSpec'\/'Domain.AlgebraSpec'\/'Domain.PercentageSpec'\/
-- 'Domain.AccountSpec'\/'Domain.ReportSpec' never trips an 'Int'\/
-- 'Data.Int.Int64' wraparound that would falsely falsify a law.
instance Arbitrary Months where
  arbitrary = Months <$> choose (-120, 120)

-- | Bounded well away from 'Data.Int.Int64' wraparound, via the
-- exported 'mkRawBasisPoints' escape hatch rather than the
-- deliberately unexported raw constructor.
instance Arbitrary BasisPoints where
  arbitrary = mkRawBasisPoints <$> choose (-100000000, 100000000)

instance Arbitrary StripAccumulator where
  arbitrary = StripAccumulator <$> genCents <*> genCents <*> (getNonNegative <$> arbitrary)

instance Arbitrary SignSplit where
  arbitrary = SignSplit <$> genCents <*> genCents

-- | A strictly positive 'PositiveCents' (Track UX Step UX-4's
-- move-money loop needs one for 'Domain.Budget.planMoveMoney''s own
-- amount). The 'mkPositiveCents' failure branch is unreachable (@n@ is
-- always @>= 1@) but, per the module header, never assumed away with
-- a partial function.
genPositiveCents :: Gen PositiveCents
genPositiveCents = do
  n <- choose (1, 100000000)
  case mkPositiveCents (cents n) of
    Right p  -> pure p
    Left _   -> genPositiveCents

instance Arbitrary PositiveCents where
  arbitrary = genPositiveCents

-- | AUDIT-40: 'quickcheck-classes-base''s 'semigroupLaws'\/'monoidLaws'
-- need an ambient 'Arbitrary' for whichever concrete 'IdMap'\/
-- 'MonoidalMap' instantiation 'Domain.IdSpec' exercises — built via
-- 'fromListId'\/'fromListMM' from an arbitrary association list (a
-- shorter list than 'AccountId''s own @(1, 20)@ generation range
-- regularly produces duplicate keys, exactly what exercises the
-- 'Semigroup' merge instead of every key always being distinct).
instance Arbitrary v => Arbitrary (IdMap AccountId v) where
  arbitrary = fromListId <$> arbitrary

instance (Semigroup v, Arbitrary v) => Arbitrary (MonoidalMap (YearMonth, CategoryId) v) where
  arbitrary = fromListMM <$> arbitrary

instance Arbitrary AccountType where
  arbitrary = elements [minBound .. maxBound]

-- | Every 'AccountKind', including a 'CreditCardAccount' with an
-- arbitrary payment 'CategoryId' — the Post-Track 9 AccountKind
-- refactor's own ambient 'Arbitrary' for 'Domain.AccountSpec''s
-- property tests (mirrors the already-shared 'Arbitrary' 'AccountType'
-- above).
instance Arbitrary AccountKind where
  arbitrary =
    oneof
      [ pure CheckingAccount
      , pure SavingsAccount
      , pure CashAccount
      , pure TrackingAccount
      , CreditCardAccount <$> arbitrary
      ]

instance Arbitrary TransactionStatus where
  arbitrary = elements [minBound .. maxBound]

genYearMonth :: Gen YearMonth
genYearMonth = do
  y <- choose (2000, 2100)
  m <- choose (1, 12)
  case mkYearMonth y m of
    Right ym -> pure ym
    Left _   -> genYearMonth -- unreachable: m is already in [1,12]

instance Arbitrary YearMonth where
  arbitrary = genYearMonth

-- | Samples the whole real length of @ym@'s month (28/29/30/31, via
-- 'gregorianMonthLength') rather than a fixed, always-safe @1..28@ — so
-- month-end dates (including a leap-year February 29th) are actually
-- exercised instead of systematically never generated.
genDayIn :: YearMonth -> Gen Day
genDayIn ym = do
  d <- choose (1, gregorianMonthLength (fromIntegral ym.year) ym.month)
  pure (fromGregorian (fromIntegral ym.year) ym.month d)

instance Arbitrary Day where
  arbitrary = genYearMonth >>= genDayIn

-- Small, deliberately overlapping ranges: this way, equality between
-- two independently generated IDs regularly comes out both True and
-- False, which is needed to properly test filtering logic (e.g. "only
-- lines for *this* category").
instance Arbitrary AccountId where
  arbitrary = AccountId <$> choose (1, 20)

instance Arbitrary CategoryGroupId where
  arbitrary = CategoryGroupId <$> choose (1, 20)

instance Arbitrary CategoryId where
  arbitrary = CategoryId <$> choose (1, 20)

instance Arbitrary TransactionId where
  arbitrary = TransactionId <$> choose (1, 1000)

instance Arbitrary TransferId where
  arbitrary = TransferId <$> choose (1, 1000)

instance Arbitrary PayeeRuleId where
  arbitrary = PayeeRuleId <$> choose (1, 1000)

instance Arbitrary PayeeMatchMode where
  arbitrary = elements [minBound .. maxBound]

instance Arbitrary ThemeMode where
  arbitrary = elements [minBound .. maxBound]

instance Arbitrary AccentPalette where
  arbitrary = elements [minBound .. maxBound]

instance Arbitrary UiDensity where
  arbitrary = elements [minBound .. maxBound]

instance Arbitrary NumberLocale where
  arbitrary = elements [minBound .. maxBound]

instance Arbitrary DefaultLanding where
  arbitrary = elements [minBound .. maxBound]

instance Arbitrary OverspendPolicy where
  arbitrary = elements [minBound .. maxBound]

-- | 'CapCarryAt''s payload is always non-negative (unlike 'genCents'):
-- a negatively-capped value could never itself come back out of
-- 'Domain.Settings.mkSurplusPolicy' (its own "cap >= zeroCents" guard),
-- so generating one here would make a round-trip property over this
-- instance fail for reasons that have nothing to do with the law under
-- test. Built through 'mkSurplusPolicy' itself (AUDIT-36 sealed the raw
-- constructor), falling back on the always-valid zero cap on the
-- unreachable 'Left' — the generated range is always @>= 0@.
instance Arbitrary SurplusPolicy where
  arbitrary =
    oneof
      [ pure KeepInCategory
      , pure SweepToRta
      , unsafeCapCarryAt . cents <$> choose (0, 100000000)
      ]
    where
      unsafeCapCarryAt c = fromRight (unsafeCapCarryAt zeroCents) (mkSurplusPolicy "cap_carry_at" (Just c))

-- | Any combination of the two, including every mix of a "Red Arrow
-- Right" overspend policy with a capped\/swept surplus policy (Step
-- SET-2 §3.1\/§6.1.2's ALG-1 property needs every combination
-- exercised, not just the pre-SET-2 default).
instance Arbitrary CategoryRolloverPolicy where
  arbitrary = CategoryRolloverPolicy <$> arbitrary <*> arbitrary

instance Arbitrary TransactionLine where
  arbitrary = TransactionLine <$> arbitrary <*> arbitrary

instance Arbitrary Categorization where
  arbitrary =
    oneof
      [ Categorized <$> ((:|) <$> arbitrary <*> arbitrary)
      , Inflow <$> arbitrary
      , TransferLeg <$> arbitrary <*> arbitrary <*> arbitrary
      ]

-- | Standalone transactions on their own (no world with matching
-- accounts/categories around them) — useful for structural properties
-- such as "a transaction only ever touches its own account".
instance Arbitrary Transaction where
  arbitrary =
    unsafeReconstructTransaction
      <$> ( TransactionFields
              <$> arbitrary
              <*> arbitrary
              <*> arbitrary
              <*> pure "Payee"
              <*> arbitrary
              <*> arbitrary
              <*> pure Nothing
          )

instance Arbitrary CategoryMonth where
  arbitrary = CategoryMonth <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary

-- * Entities via the real smart constructors

genAccount :: Int -> AccountKind -> Gen Account
genAccount n kind =
  case mkAccount (AccountId (fromIntegral n)) (Text.pack ("Account " ++ show n)) kind "" of
    Right acc -> pure acc
    Left _    -> genAccount n kind -- unreachable: the name is never empty

genCategory :: Int -> CategoryGroupId -> Gen Category
genCategory n gid =
  case mkCategory (CategoryId (fromIntegral n)) gid (Text.pack ("Category " ++ show n)) of
    Right cat -> pure cat
    Left _    -> genCategory n gid -- unreachable: the name is never empty

-- | An archived 'Account' (AUDIT-33) — 'mkAccount' can only ever
-- produce a fresh, active one ('Domain.Account.mkAccount''s own
-- Haddock), so this goes through 'unsafeReconstructAccount' instead,
-- the same way 'Db.Account' rebuilds an archived row read back from
-- storage. The exact archival timestamp never matters to any property
-- test that uses this (only whether 'archivedAt' is 'Nothing' or not),
-- so it's a fixed, arbitrary instant rather than another generator.
genArchivedAccount :: Int -> AccountKind -> Gen Account
genArchivedAccount n kind =
  pure
    ( unsafeReconstructAccount
        AccountFields
          { id = AccountId (fromIntegral n)
          , name = Text.pack ("Archived Account " ++ show n)
          , kind = kind
          , archivedAt = Just fixedArchivedAt
          , iban = Nothing
          , lastReconciledAt = Nothing
          }
    )

-- | An archived 'Category' (AUDIT-33) — see 'genArchivedAccount'.
genArchivedCategory :: Int -> CategoryGroupId -> Gen Category
genArchivedCategory n gid =
  pure
    ( unsafeReconstructCategory
        CategoryFields
          { id = CategoryId (fromIntegral n)
          , groupId = gid
          , name = Text.pack ("Archived Category " ++ show n)
          , archivedAt = Just fixedArchivedAt
          , sortOrder = n
          , overspendOverride = Nothing
          , surplusOverride = Nothing
          }
    )

fixedArchivedAt :: UTCTime
fixedArchivedAt = UTCTime (fromGregorian 2026 1 1) 0

-- | A plain-digit 'Text' at least 20 characters long — always past the
-- 19-digit max an unsigned 'Data.Int.Int64' can hold, and often past
-- 'Domain.Parse.parseBoundedInteger''s own 30-character cap too — for
-- exercising every parser built on 'Domain.Parse.parseStrictInt'\/
-- 'parseStrictInt64' with the exact shape of input that used to wrap
-- silently via 'Data.Text.Read.decimal' before AUDIT-20 bounded it.
genOverflowDigits :: Gen Text.Text
genOverflowDigits = do
  n <- choose (20, 40)
  Text.pack <$> replicateM n (elements ['0' .. '9'])

genLine :: [Category] -> Gen TransactionLine
genLine categories = do
  cat <- elements categories
  TransactionLine cat.id <$> genCents

genCategorizedTx :: YearMonth -> [Account] -> [Category] -> Gen Transaction
genCategorizedTx month onBudgetAccs categories = do
  acc <- elements onBudgetAccs
  day <- genDayIn month
  status <- arbitrary
  firstLine <- genLine categories
  extraCount <- choose (0, 2)
  extraLines <- vectorOf extraCount (genLine categories)
  pure (mkSpendingTransaction (TransactionId 0) acc.id day "Groceries" status
          (firstLine :| extraLines) Nothing)

genInflowTx :: YearMonth -> [Account] -> Gen Transaction
genInflowTx month accounts = do
  acc <- elements accounts
  day <- genDayIn month
  status <- arbitrary
  amt <- genCents
  pure (mkInflowTransaction (TransactionId 0) acc.id day "Income" status amt Nothing)

genDistinctPair :: [Account] -> Gen (Account, Account)
genDistinctPair accs = do
  a <- elements accs
  b <- elements accs
  if a.id == b.id then genDistinctPair accs else pure (a, b)

-- | Both legs of a transfer, always between two *different* on-budget
-- accounts (see DECISIONS.md §3 for why a mixed on-budget/tracking
-- transfer is deliberately not generated here) and a strictly positive
-- amount (AUDIT-08: 'mkTransferPair' rejects zero/negative amounts).
genTransferTxs :: YearMonth -> [Account] -> Gen [Transaction]
genTransferTxs month onBudgetAccs = do
  (fromAcc, toAcc) <- genDistinctPair onBudgetAccs
  day <- genDayIn month
  status <- arbitrary
  amt <- cents <$> choose (1, 100000000)
  case mkTransferPair (TransferId 0) (TransactionId 0, fromAcc.id) (TransactionId 0, toAcc.id)
         day status amt of
    Right (legA, legB) -> pure [legA, legB]
    Left _             -> pure [] -- unreachable: fromAcc /= toAcc and amt > 0 are both guaranteed

genAssignmentFor :: YearMonth -> Category -> Gen Assignment
genAssignmentFor month cat = Assignment cat.id month <$> genCents

-- * A complete, internally consistent ledger

-- | A "world": accounts, categories, assignments and transactions that
-- are internally consistent (every category/account referenced by a
-- transaction or assignment actually exists) — needed to meaningfully
-- test the ledger-wide invariant (invariant 1). See
-- 'Domain.Budget.budgetBalancesAccounts'.
data World = World
  { wAccounts     :: [Account]
  , wCategories   :: [Category]
  , wMonth        :: YearMonth
  , wAssignments  :: [Assignment]
  , wTransactions :: [Transaction]
  } deriving stock (Show)

genWorld :: Gen World
genWorld = do
  month <- genYearMonth

  nOnBudget <- choose (1, 3)
  nTracking <- choose (0, 2)
  onBudgetTypes <- vectorOf nOnBudget (elements [CheckingAccount, SavingsAccount, CashAccount])
  onBudgetAccs <- zipWithM genAccount [1 ..] onBudgetTypes
  trackingAccs <- traverse (`genAccount` TrackingAccount) [nOnBudget + 1 .. nOnBudget + nTracking]
  let accounts = onBudgetAccs ++ trackingAccs

  nCategories <- choose (1, 4)
  let groupId = CategoryGroupId 1
  categories <- traverse (`genCategory` groupId) [1 .. nCategories]

  assignments <- traverse (genAssignmentFor month) categories

  nCategorized <- choose (0, 5)
  categorizedTxs <- vectorOf nCategorized (genCategorizedTx month onBudgetAccs categories)

  nInflows <- choose (0, 4)
  inflowTxs <- vectorOf nInflows (genInflowTx month accounts)

  transferTxs <-
    if length onBudgetAccs >= 2
      then do
        nTransfers <- choose (0, 3)
        concat <$> vectorOf nTransfers (genTransferTxs month onBudgetAccs)
      else pure []

  let rawTxs = categorizedTxs ++ inflowTxs ++ transferTxs
      numberedTxs = zipWith (renumberTx . TransactionId) [1 ..] rawTxs

  pure World
    { wAccounts = accounts
    , wCategories = categories
    , wMonth = month
    , wAssignments = assignments
    , wTransactions = numberedTxs
    }

-- * A ledger spanning several consecutive months

-- | Like 'World', but spanning several *consecutive* months with the
-- same accounts/categories throughout — needed to test the multi-month
-- rollover orchestrator ('Domain.Budget.rolloverMonths', DECISIONS.md
-- §8 H-5), which folds carry/Ready-to-Assign from one month into the
-- next.
data MultiMonthWorld = MultiMonthWorld
  { mmwAccounts     :: [Account]
  , mmwCategories   :: [Category]
  , mmwMonths       :: [YearMonth] -- ^ non-empty, strictly ascending, but not necessarily consecutive (AUDIT-33)
  , mmwAssignments  :: [Assignment]
  , mmwTransactions :: [Transaction]
  } deriving stock (Show)

-- | AUDIT-33: each step to the next generated month skips ahead by 1-3
-- months instead of always exactly 1, so @mmwMonths@ regularly contains
-- gaps — 'Domain.Budget.rolloverMonths' only ever folds left-to-right
-- over whatever month list it's given (its own Haddock: "this doesn't
-- re-sort or deduplicate it"), so a missing in-between month must still
-- carry over correctly rather than silently assuming adjacency.
genMultiMonthWorld :: Gen MultiMonthWorld
genMultiMonthWorld = do
  startMonth <- genYearMonth
  nMonths <- choose (2, 4)
  gapSteps <- vectorOf (nMonths - 1) (choose (1, 3))
  let months = scanl (flip advanceMonths) startMonth gapSteps

  nOnBudget <- choose (1, 3)
  nTracking <- choose (0, 2)
  onBudgetTypes <- vectorOf nOnBudget (elements [CheckingAccount, SavingsAccount, CashAccount])
  onBudgetAccs <- zipWithM genAccount [1 ..] onBudgetTypes
  trackingAccs <- traverse (`genAccount` TrackingAccount) [nOnBudget + 1 .. nOnBudget + nTracking]
  let accounts = onBudgetAccs ++ trackingAccs

  nCategories <- choose (1, 4)
  let groupId = CategoryGroupId 1
  categories <- traverse (`genCategory` groupId) [1 .. nCategories]

  perMonth <- traverse (genMonthActivity accounts onBudgetAccs categories) months
  let rawTxs = concatMap snd perMonth
      numberedTxs = zipWith (renumberTx . TransactionId) [1 ..] rawTxs

  pure MultiMonthWorld
    { mmwAccounts = accounts
    , mmwCategories = categories
    , mmwMonths = months
    , mmwAssignments = concatMap fst perMonth
    , mmwTransactions = numberedTxs
    }

-- | Applies 'Domain.Types.nextYearMonth' @n@ times — total, unlike
-- indexing @n@ steps into the infinite @iterate nextYearMonth@ list
-- with the partial @!!@.
advanceMonths :: Int -> YearMonth -> YearMonth
advanceMonths n = foldr (.) id (replicate n nextYearMonth)

-- | One month's worth of assignments/transactions for 'genMultiMonthWorld'
-- — the same per-month generation 'genWorld' does, factored out so it
-- can run once per month instead of just once.
genMonthActivity :: [Account] -> [Account] -> [Category] -> YearMonth -> Gen ([Assignment], [Transaction])
genMonthActivity accounts onBudgetAccs categories month = do
  assignments <- traverse (genAssignmentFor month) categories

  nCategorized <- choose (0, 3)
  categorizedTxs <- vectorOf nCategorized (genCategorizedTx month onBudgetAccs categories)

  nInflows <- choose (0, 3)
  inflowTxs <- vectorOf nInflows (genInflowTx month accounts)

  transferTxs <-
    if length onBudgetAccs >= 2
      then do
        nTransfers <- choose (0, 2)
        concat <$> vectorOf nTransfers (genTransferTxs month onBudgetAccs)
      else pure []

  pure (assignments, categorizedTxs ++ inflowTxs ++ transferTxs)

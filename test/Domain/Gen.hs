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
  , genDayOfMonth
  , genAccount
  , genCategory
  , genArchivedAccount
  , genArchivedCategory
  , genOverflowDigits
  , testId
  , rolloverCategoryMonthDefault
  , nextCarriedInDefault
  , rolloverMonthsDefault
  , World (..)
  , genWorld
  , MultiMonthWorld (..)
  , genMultiMonthWorld
  ) where

import Control.Monad (replicateM, zipWithM)
import Data.Either (fromRight, rights)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromJust, isJust, isNothing, mapMaybe)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime (UTCTime), fromGregorian, gregorianMonthLength)
import Data.Traversable (mapAccumL)
import Domain.Account (Account, AccountKind (..), StripAccumulator (..), isArchived, isOnBudget, mkAccount)
import Domain.Budget (Assignment (..), CategoryMonth (..), MonthlyBudget, Rollover (..), defaultCategoryRolloverPolicy, rolloverCategoryMonthWith, rolloverMonthsWith)
import Domain.Calendar (Months (..))
import Domain.Category (Category, isArchivedCategory, mkCategory)
import Domain.Error (DomainError)
import Domain.Id (IdMap, MonoidalMap, fromListId, fromListMM)
import Domain.Import.Rules (PayeeMatchMode (..))
import Domain.Internal.Reconstruct
  ( AccountFields (..)
  , CategoryFields (..)
  , TransactionFields (..)
  , unsafeMkTransferLeg
  , unsafeReconstructAccount
  , unsafeReconstructCategory
  , unsafeReconstructTransaction
  )
import Domain.Percentage (BasisPoints, basisPointsValue, mkRawBasisPoints)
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
  ( Categorization (Categorized, Inflow)
  , Transaction
  , TransactionLine (..)
  , mkInflowTransaction
  , mkSpendingTransaction
  , mkTransferPair
  , pattern TransferLeg
  )
import Domain.Types
import Domain.Validation (Validation (..))
import Test.QuickCheck hiding (Failure, Success)

-- | A fixture id from a plain 'Int', for test data that doesn't go
-- through storage (AUDIT-48) — every entity id's real constructor is
-- hidden outside "Domain.Internal.Reconstruct", so @AccountId 1@-style
-- literals no longer typecheck here; 'fromJust' is safe (never
-- 'Nothing') because every call site below only ever passes a positive
-- 'Int', and this module is one of '.hlint.yaml''s existing
-- total-functions exemptions for test code.
testId :: IdKey a => Int -> a
testId = fromJust . mkPositiveId . fromIntegral

-- * Basic types

-- | Bounded to +/- 1,000,000.00 EUR so sums over lists of reasonable
-- length never approach the limits of 'Data.Int.Int64'. Weighted so
-- 'zeroCents' and the +/-1 cent boundary come up regularly rather than
-- only by chance in a uniform range — exactly the values most likely to
-- trip up an off-by-one in rounding/rollover arithmetic.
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
  shrink c = cents <$> shrink (centsValue c)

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
  shrink (Months n) = Months <$> shrink n

-- | Bounded well away from 'Data.Int.Int64' wraparound, via the
-- exported 'mkRawBasisPoints' escape hatch rather than the
-- deliberately unexported raw constructor.
instance Arbitrary BasisPoints where
  arbitrary = mkRawBasisPoints <$> choose (-100000000, 100000000)
  shrink bp = mkRawBasisPoints <$> shrink (basisPointsValue bp)

instance (Arbitrary e, Arbitrary a) => Arbitrary (Validation e a) where
  arbitrary = oneof [Failure <$> arbitrary, Success <$> arbitrary]
  shrink (Failure e) = Failure <$> shrink e
  shrink (Success a) = Success <$> shrink a

instance Arbitrary StripAccumulator where
  arbitrary = StripAccumulator <$> genCents <*> genCents <*> (getNonNegative <$> arbitrary)

instance Arbitrary SignSplit where
  arbitrary = SignSplit <$> genCents <*> genCents

-- | A strictly positive 'PositiveCents' (Track UX Step UX-4's
-- move-money loop needs one for 'Domain.Budget.planMoveMoney'’s own
-- amount). The 'mkPositiveCents' failure branch is unreachable (@n@ is
-- always @>= 1@) but, per the module header, never assumed away with
-- a partial function.
genPositiveCents :: Gen PositiveCents
genPositiveCents = do
  n <- choose (1, 100000000)
  maybe genPositiveCents pure (mkPositiveCents (cents n))

instance Arbitrary PositiveCents where
  arbitrary = genPositiveCents
  shrink p = mapMaybe mkPositiveCents (shrink (positiveCentsToCents p))

-- | AUDIT-40: 'quickcheck-classes-base''s 'semigroupLaws'\/'monoidLaws'
-- need an ambient 'Arbitrary' for whichever concrete 'IdMap'\/
-- 'MonoidalMap' instantiation 'Domain.IdSpec' exercises — built via
-- 'fromListId'\/'fromListMM' from an arbitrary association list (a
-- shorter list than 'AccountId'’s own @(1, 20)@ generation range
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
-- refactor's own ambient 'Arbitrary' for 'Domain.AccountSpec'’s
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

-- | Shrinks towards @2000-01@, the earliest month 'genYearMonth' itself
-- produces — never to an earlier one, which would be no simpler.
instance Arbitrary YearMonth where
  arbitrary = genYearMonth
  shrink ym =
    filter (< ym) . rights $
      [mkYearMonth (2000 + y) ym.month | y <- shrink (ym.year - 2000), y >= 0]
        ++ [mkYearMonth ym.year (1 + m) | m <- shrink (ym.month - 1), m >= 0]

-- | Samples the whole real length of @ym@'s month (28/29/30/31, via
-- 'gregorianMonthLength') rather than a fixed, always-safe @1..28@ — so
-- month-end dates (including a leap-year February 29th) are actually
-- exercised instead of systematically never generated.
genDayIn :: YearMonth -> Gen Day
genDayIn ym = do
  d <- choose (1, gregorianMonthLength (fromIntegral ym.year) ym.month)
  pure (fromGregorian (fromIntegral ym.year) ym.month d)

-- | A 'DayOfMonth' anywhere in @[1,31]@, for 'Domain.Recurring.clampDayInMonth'
-- call sites (AUDIT-48: its own day-of-month argument is now a sealed
-- 'DayOfMonth', not a raw 'Int') — shared by "Domain.ProjectionSpec"
-- and "Domain.RecurringSpec" rather than duplicated.
genDayOfMonth :: Gen DayOfMonth
genDayOfMonth = do
  d <- choose (1, 31)
  case mkDayOfMonth d of
    Right dom -> pure dom
    Left _    -> genDayOfMonth -- unreachable: d is already in [1,31]

instance Arbitrary Day where
  arbitrary = genYearMonth >>= genDayIn

-- Small, deliberately overlapping ranges: this way, equality between
-- two independently generated IDs regularly comes out both True and
-- False, which is needed to properly test filtering logic (e.g. "only
-- lines for *this* category").
instance Arbitrary AccountId where
  arbitrary = testId <$> choose (1, 20)

instance Arbitrary CategoryGroupId where
  arbitrary = testId <$> choose (1, 20)

instance Arbitrary CategoryId where
  arbitrary = testId <$> choose (1, 20)

instance Arbitrary TransactionId where
  arbitrary = testId <$> choose (1, 1000)

instance Arbitrary TransferId where
  arbitrary = testId <$> choose (1, 1000)

instance Arbitrary PayeeRuleId where
  arbitrary = testId <$> choose (1, 1000)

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
  shrink policy = filter (< policy) [minBound .. maxBound]

-- | 'CapCarryAt'’s payload is always non-negative (unlike 'genCents'):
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
  shrink policy = filter (< policy) (KeepInCategory : SweepToRta : smallerCaps)
    where
      smallerCaps = case policy of
        CapCarryAt cap -> map unsafeCapCarryAt (filter (>= zeroCents) (shrink cap))
        _ -> []

unsafeCapCarryAt :: Cents -> SurplusPolicy
unsafeCapCarryAt c = fromRight (unsafeCapCarryAt zeroCents) (mkSurplusPolicy "cap_carry_at" (Just c))

-- | Any combination of the two, including every mix of a "Red Arrow
-- Right" overspend policy with a capped\/swept surplus policy (Step
-- SET-2 §3.1\/§6.1.2's ALG-1 property needs every combination
-- exercised, not just the pre-SET-2 default).
instance Arbitrary CategoryRolloverPolicy where
  arbitrary = CategoryRolloverPolicy <$> arbitrary <*> arbitrary
  shrink p =
    [p {overspend = o} | o <- shrink p.overspend]
      ++ [p {surplus = s} | s <- shrink p.surplus]

instance Arbitrary TransactionLine where
  arbitrary = TransactionLine <$> arbitrary <*> arbitrary

instance Arbitrary Categorization where
  arbitrary =
    oneof
      [ Categorized <$> ((:|) <$> arbitrary <*> arbitrary)
      , Inflow <$> arbitrary
      , unsafeMkTransferLeg <$> arbitrary <*> arbitrary <*> arbitrary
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
  case mkAccount (testId n) (Text.pack ("Account " ++ show n)) kind "" of
    Right acc -> pure acc
    Left _    -> genAccount n kind -- unreachable: the name is never empty

genCategory :: Int -> CategoryGroupId -> Gen Category
genCategory n gid =
  case mkCategory (testId n) gid (Text.pack ("Category " ++ show n)) of
    Right cat -> pure cat
    Left _    -> genCategory n gid -- unreachable: the name is never empty

-- | An archived 'Account' (AUDIT-33) — 'mkAccount' can only ever
-- produce a fresh, active one ('Domain.Account.mkAccount'’s own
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
          { id = testId n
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
          { id = testId n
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
-- 'Domain.Parse.parseBoundedInteger'’s own 30-character cap too — for
-- exercising every parser built on 'Domain.Parse.parseStrictInt'\/
-- 'parseStrictInt64' with the exact shape of input that used to wrap
-- silently via 'Data.Text.Read.decimal' before AUDIT-20 bounded it.
genOverflowDigits :: Gen Text.Text
genOverflowDigits = do
  n <- choose (20, 40)
  Text.pack <$> replicateM n (elements ['0' .. '9'])

-- | An 'Account'\/'Category' list every generated ledger shares: 1-3
-- active cash accounts, 0-2 active credit cards (each with its own,
-- active payment category), sometimes one archived cash account, and
-- 0-2 tracking accounts; 1-4 active spending categories, the payment
-- categories, and sometimes one archived category.
--
-- The archived ones take part in transactions and assignments like any
-- other: archiving hides an entity, it never rewrites its history, so
-- every ledger-wide law has to keep holding with them around.
genEntities :: Gen ([Account], [Category])
genEntities = do
  nSpending <- choose (1, 4)
  nCards <- frequency [(1, pure 0), (2, pure 1), (1, pure 2)]
  hasArchivedCategory <- arbitrary
  let groupId = testId 1
      paymentIds = take nCards [nSpending + 1 ..]
      nActive = nSpending + nCards
  active <- traverse (`genCategory` groupId) [1 .. nActive]
  archived <- traverse (`genArchivedCategory` groupId) [nActive + 1 | hasArchivedCategory]
  categories <- traverse genOverrides (active ++ archived)

  nCash <- choose (1, 3)
  nTracking <- choose (0, 2)
  hasArchivedAccount <- arbitrary
  cashKinds <- vectorOf nCash genCashKind
  archivedKinds <- vectorOf (if hasArchivedAccount then 1 else 0) genCashKind
  let cardKinds = map (CreditCardAccount . testId) paymentIds
      onBudgetKinds = cashKinds ++ cardKinds
      nOnBudget = length onBudgetKinds
      nArchived = length archivedKinds
  onBudget <- zipWithM genAccount [1 ..] onBudgetKinds
  archivedAccounts <- zipWithM genArchivedAccount [nOnBudget + 1 ..] archivedKinds
  tracking <- traverse (`genAccount` TrackingAccount) (take nTracking [nOnBudget + nArchived + 1 ..])
  pure (onBudget ++ archivedAccounts ++ tracking, categories)
  where
    genCashKind = elements [CheckingAccount, SavingsAccount, CashAccount]

-- | Gives a category its own arbitrary rollover overrides (or none).
genOverrides :: Category -> Gen Category
genOverrides cat = withOverrides cat <$> arbitrary <*> arbitrary

withOverrides :: Category -> Maybe OverspendPolicy -> Maybe SurplusPolicy -> Category
withOverrides cat overspendOverride surplusOverride =
  unsafeReconstructCategory
    CategoryFields
      { id = cat.id
      , groupId = cat.groupId
      , name = cat.name
      , archivedAt = cat.archivedAt
      , sortOrder = cat.sortOrder
      , overspendOverride = overspendOverride
      , surplusOverride = surplusOverride
      }

-- | A transaction that doesn't have its ids yet. Generating these, and
-- only handing out ids in 'numberEntries' once the whole ledger is
-- known, is what makes every id in it unique by construction — two
-- transfers sharing a 'TransferId' used to collapse into one
-- four-legged transfer, and a pair built with two equal
-- 'TransactionId's is one 'mkTransferPair' refuses to build at all.
data Entry
  = Single (TransactionId -> Transaction)
  | Pair (TransferId -> TransactionId -> TransactionId -> Either DomainError (Transaction, Transaction))

-- | Numbers transactions and transfers @1, 2, 3, ...@, in list order.
numberEntries :: [Entry] -> [Transaction]
numberEntries = concat . snd . mapAccumL number (1, 1)
  where
    number (nextTx, nextTransfer) entry = case entry of
      Single mk -> ((nextTx + 1, nextTransfer), [mk (testId nextTx)])
      Pair mk -> case mk (testId nextTransfer) (testId nextTx) (testId (nextTx + 1)) of
        Right (legA, legB) -> ((nextTx + 2, nextTransfer + 1), [legA, legB])
        Left _ -> ((nextTx, nextTransfer), []) -- unreachable: distinct accounts and ids, positive amount ("Domain.GenSpec" checks that pairs really do come out)

genLine :: [Category] -> Gen TransactionLine
genLine categories = do
  cat <- elements categories
  TransactionLine cat.id <$> genCents

genCategorizedTx :: YearMonth -> [Account] -> [Category] -> Gen Entry
genCategorizedTx month onBudgetAccs categories = do
  acc <- elements onBudgetAccs
  day <- genDayIn month
  status <- arbitrary
  firstLine <- genLine categories
  extraCount <- choose (0, 2)
  extraLines <- vectorOf extraCount (genLine categories)
  pure (Single (\tid -> mkSpendingTransaction tid acc.id day "Groceries" status (firstLine :| extraLines) Nothing))

-- | A purchase on one of @cards@: always a strictly negative line, so
-- it really does ask for a reservation
-- ('Domain.Budget.rolloverMonthsWithDeltas') — 'genCategorizedTx' picks
-- cards too, but its lines are as often a refund.
genCardPurchase :: YearMonth -> [Account] -> [Category] -> Gen Entry
genCardPurchase month cards categories = do
  card <- elements cards
  day <- genDayIn month
  status <- arbitrary
  cat <- elements categories
  amt <- genPositiveCents
  let line = TransactionLine cat.id (negateCents (positiveCentsToCents amt))
  pure (Single (\tid -> mkSpendingTransaction tid card.id day "Webshop" status (line :| []) Nothing))

genInflowTx :: YearMonth -> [Account] -> Gen Entry
genInflowTx month accounts = do
  acc <- elements accounts
  day <- genDayIn month
  status <- arbitrary
  amt <- genCents
  pure (Single (\tid -> mkInflowTransaction tid acc.id day "Income" status amt Nothing))

-- | A transfer between two *different* accounts out of @candidates@
-- (see DECISIONS.md §3 for why a mixed on-budget/tracking transfer is
-- deliberately not generated here), into @targets@ — all of them for
-- an ordinary transfer, just the cards for a payoff. Nothing when no
-- distinct pair exists.
genTransfer :: YearMonth -> [Account] -> [Account] -> [Gen Entry]
genTransfer month sources targets =
  [ do
      (fromAcc, toAcc) <- elements pairs
      day <- genDayIn month
      status <- arbitrary
      amt <- positiveCentsToCents <$> genPositiveCents
      pure (Pair (\tid outId inId -> mkTransferPair tid (outId, fromAcc) (inId, toAcc) day status amt))
  | not (null pairs)
  ]
  where
    pairs = [(a.id, b.id) | a <- sources, b <- targets, a.id /= b.id]

genAssignmentFor :: YearMonth -> Category -> Gen Assignment
genAssignmentFor month cat = Assignment cat.id month <$> genCents

-- | Up to @n@ of whatever @gens@ offers (nothing if it's empty).
upTo :: Int -> [Gen a] -> Gen [a]
upTo _ [] = pure []
upTo n gens = choose (0, n) >>= \k -> vectorOf k (oneof gens)

-- | One month's worth of assignments/transactions, shared by 'genWorld'
-- and 'genMultiMonthWorld'; @busy@ bounds how many of each kind.
genMonthActivity :: Int -> [Account] -> [Category] -> YearMonth -> Gen ([Assignment], [Entry])
genMonthActivity busy accounts categories month = do
  assignments <- traverse (genAssignmentFor month) categories
  categorized <- upTo busy [genCategorizedTx month onBudget categories]
  purchases <- upTo busy [genCardPurchase month cards categories | not (null cards)]
  inflows <- upTo busy [genInflowTx month accounts]
  transfers <- upTo busy (genTransfer month onBudget onBudget)
  payoffs <- upTo busy (genTransfer month cash cards)
  pure (assignments, concat [categorized, purchases, inflows, transfers, payoffs])
  where
    onBudget = filter isOnBudget accounts
    cards = filter (isJust . (.paymentCategoryId)) onBudget
    cash = filter (isNothing . (.paymentCategoryId)) onBudget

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
  (accounts, categories) <- genEntities
  (assignments, entries) <- genMonthActivity 4 accounts categories month
  pure World
    { wAccounts = accounts
    , wCategories = categories
    , wMonth = month
    , wAssignments = assignments
    , wTransactions = numberEntries entries
    }

instance Arbitrary World where
  arbitrary = genWorld
  shrink w =
    [ w {wAccounts = p.accounts, wCategories = p.categories, wAssignments = p.assignments, wTransactions = p.transactions}
    | p <- shrinkParts (Parts w.wAccounts w.wCategories w.wAssignments w.wTransactions)
    ]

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
  (accounts, categories) <- genEntities
  perMonth <- traverse (genMonthActivity 2 accounts categories) months
  pure MultiMonthWorld
    { mmwAccounts = accounts
    , mmwCategories = categories
    , mmwMonths = months
    , mmwAssignments = concatMap fst perMonth
    , mmwTransactions = numberEntries (concatMap snd perMonth)
    }

-- | Dropping a whole month (and everything dated in it) comes first:
-- it's the single biggest simplification available.
instance Arbitrary MultiMonthWorld where
  arbitrary = genMultiMonthWorld
  shrink w =
    [ w
        { mmwMonths = filter (/= m) w.mmwMonths
        , mmwAssignments = filter ((/= m) . (.month)) w.mmwAssignments
        , mmwTransactions = filter ((/= m) . dayToYearMonth . (.date)) w.mmwTransactions
        }
    | length w.mmwMonths > 1
    , m <- w.mmwMonths
    ]
      ++ [ w {mmwAccounts = p.accounts, mmwCategories = p.categories, mmwAssignments = p.assignments, mmwTransactions = p.transactions}
         | p <- shrinkParts (Parts w.mmwAccounts w.mmwCategories w.mmwAssignments w.mmwTransactions)
         ]

-- | Applies 'Domain.Types.nextYearMonth' @n@ times — total, unlike
-- indexing @n@ steps into the infinite @iterate nextYearMonth@ list
-- with the partial @!!@.
advanceMonths :: Int -> YearMonth -> YearMonth
advanceMonths n = foldr (.) id (replicate n nextYearMonth)

-- * Shrinking a ledger

-- | What 'World' and 'MultiMonthWorld' have in common, so both shrink
-- the same way.
data Parts = Parts
  { accounts     :: [Account]
  , categories   :: [Category]
  , assignments  :: [Assignment]
  , transactions :: [Transaction]
  }

-- | Every step leaves the ledger consistent: an account or category
-- only goes together with everything that mentions it, and a transfer
-- only goes as a whole. At least one account and one category always
-- remain active, and a card keeps its payment category, since
-- properties are entitled to assume both. Biggest steps first.
shrinkParts :: Parts -> [Parts]
shrinkParts p =
  [withoutAccount a | a <- p.accounts, any (isPlainCash a.id) p.accounts]
    ++ [withoutCategory c | c <- p.categories, c.id `notElem` paymentIds, any (isPlainActive c.id) p.categories]
    ++ [p {transactions = concat units} | units <- shrinkList (const []) (transferUnits p.transactions)]
    ++ [p {assignments = as} | as <- shrinkList shrinkAssignment p.assignments]
    ++ [p {categories = cs} | cs <- shrinkEach shrinkOverrides p.categories]
    ++ [p {transactions = ts} | ts <- shrinkEach shrinkAmounts p.transactions]
  where
    paymentIds = mapMaybe (.paymentCategoryId) p.accounts
    isPlainCash gone a = a.id /= gone && isOnBudget a && not (isArchived a) && isNothing a.paymentCategoryId
    isPlainActive gone c = c.id /= gone && not (isArchivedCategory c) && c.id `notElem` paymentIds

    withoutAccount a =
      p { accounts = filter ((/= a.id) . (.id)) p.accounts
        , transactions = filter (not . touches a.id) p.transactions
        }
    touches aid tx = tx.accountId == aid || case tx.categorization of
      TransferLeg _ other _ -> other == aid
      _ -> False

    withoutCategory c =
      p { categories = filter ((/= c.id) . (.id)) p.categories
        , assignments = filter ((/= c.id) . (.categoryId)) p.assignments
        , transactions = filter (not . spendsOn c.id) p.transactions
        }
    spendsOn cid tx = case tx.categorization of
      Categorized ls -> any ((== cid) . (.categoryId)) ls
      _ -> False

    shrinkAssignment a = [Assignment a.categoryId a.month amt | amt <- shrink a.amount]

    shrinkOverrides c =
      [withOverrides c Nothing c.surplusOverride | isJust c.overspendOverride]
        ++ [withOverrides c c.overspendOverride Nothing | isJust c.surplusOverride]

    -- Never a transfer leg: its amount is only meaningful together
    -- with the other leg's.
    shrinkAmounts tx = case tx.categorization of
      Categorized (l :| ls) ->
        [withCategorization tx (Categorized (l :| ls')) | ls' <- shrinkList shrinkLine ls]
          ++ [withCategorization tx (Categorized (l' :| ls)) | l' <- shrinkLine l]
      Inflow amt -> [withCategorization tx (Inflow amt') | amt' <- shrink amt]
      TransferLeg {} -> []
    shrinkLine l = [TransactionLine l.categoryId amt | amt <- shrink l.amount]

-- | Simplifies exactly one element, never removes any.
shrinkEach :: (a -> [a]) -> [a] -> [[a]]
shrinkEach _ [] = []
shrinkEach f (x : xs) = [x' : xs | x' <- f x] ++ [x : xs' | xs' <- shrinkEach f xs]

-- | The ledger split into what may be removed independently: a transfer's
-- two (always adjacent, see 'numberEntries') legs count as one unit.
transferUnits :: [Transaction] -> [[Transaction]]
transferUnits (a : b : rest)
  | TransferLeg tidA _ _ <- a.categorization
  , TransferLeg tidB _ _ <- b.categorization
  , tidA == tidB = [a, b] : transferUnits rest
transferUnits (tx : rest) = [tx] : transferUnits rest
transferUnits [] = []

withCategorization :: Transaction -> Categorization -> Transaction
withCategorization tx newCategorization =
  unsafeReconstructTransaction
    TransactionFields
      { id = tx.id
      , accountId = tx.accountId
      , date = tx.date
      , payee = tx.payee
      , status = tx.status
      , categorization = newCategorization
      , importHash = tx.importHash
      }

-- | The pre-SET-2 default rollover policy (AUDIT-48: no longer its own
-- exported production function — every real caller in @src/**@ always
-- resolves a per-user\/per-category policy via
-- 'Domain.Budget.effectivePolicy' instead), kept here purely so the
-- large body of @Domain.BudgetSpec@ invariant tests that predate Step
-- SET-2's per-category policies don't have to repeat
-- @rolloverCategoryMonthWith defaultCategoryRolloverPolicy@ at every
-- call site.
rolloverCategoryMonthDefault :: CategoryMonth -> Rollover
rolloverCategoryMonthDefault = rolloverCategoryMonthWith defaultCategoryRolloverPolicy

-- | What the next month gets as the carried-in amount for this
-- category, under 'rolloverCategoryMonthDefault' (AUDIT-48: see its
-- own Haddock — test-only, same reasoning).
nextCarriedInDefault :: CategoryMonth -> Cents
nextCarriedInDefault = (.carry) . rolloverCategoryMonthDefault

-- | 'Domain.Budget.rolloverMonthsWith' with every category on the
-- pre-SET-2 default policy (AUDIT-48: see 'rolloverCategoryMonthDefault'’s
-- own Haddock — test-only, same reasoning).
rolloverMonthsDefault
  :: [Account] -> [CategoryId] -> [YearMonth] -> [Assignment] -> [Transaction] -> [MonthlyBudget]
rolloverMonthsDefault = rolloverMonthsWith (const defaultCategoryRolloverPolicy)

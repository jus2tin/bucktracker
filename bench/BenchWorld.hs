-- | Deterministic (profiling-and-benchmarks spec §4.1) synthetic
-- ledger generator for 'Main'’s @tasty-bench@ suite: a fixed
-- 'System.Random.mkStdGen' 42 seed (never 'Test.QuickCheck'’s own,
-- jittery randomness — not a @bucktracker-bench@ dependency at all),
-- at three fixed scales, mirroring the shape "test/Domain/Gen.hs"'s
-- @World@ already uses for property tests, but sized for real stress
-- rather than a handful of rows.
--
-- 'buildAndSeedWorld' both builds the in-memory 'World' (fed straight
-- into the pure @Domain.*@ benchmarks) *and* persists it into whatever
-- 'DbConn' it's given (fed into the @Db.*@\/HTTP benchmarks) — one
-- generation pass serves both, so the two kinds of benchmark are
-- guaranteed to see byte-identical data.
--
-- Every "pick the i-th thing" helper below ('pick1'\/'pickCycle') is
-- total by construction (CLAUDE.md "Total functions only": never
-- 'Prelude.head'\/'(!!)'), walking a 'NonEmpty' with plain recursion
-- and an unreachable-but-well-typed fallback instead of indexing into
-- it, the same style "test/Domain/Gen.hs"'s 'advanceMonths' already
-- uses to avoid indexing into an infinite list.
module BenchWorld
  ( Scale (..)
  , scaleLabel
  , scaleTxCount
  , World (..)
  , buildAndSeedWorld
  ) where

import Control.Exception (throwIO)
import Control.Monad (forM, forM_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text
import Data.Time (Day, fromGregorian)
import Db.Account (insertAccount)
import Db.Assignment (setAssignment)
import Db.Category (insertCategory, insertCategoryGroup, listCategories, listCategoryGroups)
import Db.Handle (DbConn)
import Db.Transaction (insertInflow, insertSpending, insertTransfer)
import Domain.Account (Account, isOnBudget)
import Domain.Budget (Assignment (..))
import Domain.Category (Category, CategoryGroup)
import Domain.Transaction (Transaction, TransactionLine (TransactionLine))
import Domain.Types
  ( AccountId
  , AccountType (Cash, Checking, CreditCard, Savings, Tracking)
  , Cents
  , TransactionStatus (Cleared)
  , YearMonth
  , cents
  , mkYearMonth
  , nextYearMonth
  )
import Data.Either (fromRight)
import Data.Maybe (fromMaybe)
import System.Random (StdGen, mkStdGen, randomR)

-- | The three fixed scales (profiling-and-benchmarks spec §4.1).
data Scale = Small | Medium | Large
  deriving stock (Eq, Show)

scaleLabel :: Scale -> String
scaleLabel Small = "1y"
scaleLabel Medium = "5y"
scaleLabel Large = "10y"

scaleYears :: Scale -> Int
scaleYears Small = 1
scaleYears Medium = 5
scaleYears Large = 10

scaleAccountCount :: Scale -> Int
scaleAccountCount Small = 6
scaleAccountCount Medium = 8
scaleAccountCount Large = 12

scaleGroupCount :: Scale -> Int
scaleGroupCount Small = 8
scaleGroupCount Medium = 10
scaleGroupCount Large = 12

scaleCategoryCount :: Scale -> Int
scaleCategoryCount Small = 30
scaleCategoryCount Medium = 40
scaleCategoryCount Large = 50

-- | Transaction *count* — the derived "~N lines" the spec also quotes
-- is never pinned exactly, since it falls out of a per-transaction
-- random 1-3 line count.
scaleTxCount :: Scale -> Int
scaleTxCount Small = 2000
scaleTxCount Medium = 15000
scaleTxCount Large = 50000

-- | A complete, already-persisted synthetic ledger — see the module
-- header.
data World = World
  { wAccounts       :: [Account]
  , wCategories     :: [Category]
  , wCategoryGroups :: [CategoryGroup]
  , wMonths         :: NonEmpty YearMonth
  , wAssignments    :: [Assignment]
  , wTransactions   :: [Transaction]
  }

-- | 'Data.Time.fromGregorian' 2016 1 1 — arbitrary but fixed, so every
-- benchmark run starts from the exact same calendar regardless of
-- 'Scale'. @fromRight startMonth@ (not 'error'\/partial pattern
-- matching, CLAUDE.md "Total functions only"): the same self-
-- referential-but-lazy idiom "test/Db/CategorySpec.hs"'s @testMonth@
-- already uses for a smart-constructor call that's statically known to
-- succeed — @mkYearMonth 2016 1@ is always 'Right', so the @startMonth@
-- default is never actually forced.
startMonth :: YearMonth
startMonth = fromRight startMonth (mkYearMonth 2016 1)

monthsFor :: Scale -> NonEmpty YearMonth
monthsFor scale = startMonth :| take (scaleYears scale * 12 - 1) (drop 1 (iterate nextYearMonth startMonth))

-- | Picks the @offset@-th element of @ne@, cycling back to the start
-- past the end — total: 'walk' only ever reaches its unreachable @[]@
-- case if @offset \`mod\` (1 + length xs)@ were somehow out of range,
-- which it never is.
pick1 :: forall a. NonEmpty a -> Int -> a
pick1 (x :| xs) offset = walk (offset `mod` (1 + length xs)) (x : xs)
  where
    walk :: Int -> [a] -> a
    walk 0 (y : _) = y
    walk k (_ : ys) = walk (k - 1) ys
    walk _ [] = x -- unreachable: see the Haddock above

-- | @count@ elements of @ne@, cycling, starting at @offset@ — total
-- via 'pick1'.
pickCycle :: NonEmpty a -> Int -> Int -> [a]
pickCycle ne offset count = take count (map (pick1 ne) [offset ..])

-- | The account-type scaffolding pattern 'buildAndSeedWorld' cycles
-- through — a fixed 'NonEmpty' walked via 'pick1' instead of
-- 'Prelude.cycle' (CLAUDE.md "Total functions only": 'cycle' throws on
-- an empty list; 'pick1' never does). Every 'Scale' seeds at least 6
-- accounts, so each one includes a credit card (AUDIT-43).
accountTypePattern :: NonEmpty AccountType
accountTypePattern = Checking :| [Savings, CreditCard, Cash, Savings, Tracking]

-- | Builds every account\/group\/category\/assignment\/transaction for
-- @scale@ and persists them into @dbConn@ — accounts\/groups\/categories
-- one at a time, assignments\/transactions one at a time too, all
-- through the same validated, 'DbConn'-based 'insertAccount'\/
-- 'insertCategoryGroup'\/'insertCategory'\/'setAssignment'\/
-- 'insertInflow'\/'insertSpending' the app itself uses (Storage
-- Decoupling Level 1: @bucktracker-bench@ never touches 'Db.Tx' or a
-- raw 'Database.SQLite.Simple.Connection' directly) — so the rows' ids
-- line up exactly with what the returned 'World' already carries.
buildAndSeedWorld :: DbConn -> Scale -> IO World
buildAndSeedWorld dbConn scale = do
  let months = monthsFor scale
      nAccounts = scaleAccountCount scale
      nGroups = scaleGroupCount scale
      nCategories = scaleCategoryCount scale
      accountTypes = [pick1 accountTypePattern i | i <- [0 .. nAccounts - 1]]

  accounts <- forM (zip [1 :: Int ..] accountTypes) $ \(i, ty) -> do
    Right acc <- insertAccount dbConn (Text.pack ("Bench Account " <> show i)) ty ""
    pure acc

  groups <- forM [1 .. nGroups] $ \i -> do
    Right g <- insertCategoryGroup dbConn (Text.pack ("Bench Group " <> show i))
    pure g

  -- @groups@ is always non-empty (@nGroups@ >= 8): 'NonEmpty.nonEmpty'
  -- with a documented-unreachable @[]@ fallback instead of the
  -- partial 'NonEmpty.fromList'.
  let groupCycleIds = case NonEmpty.nonEmpty (map (.id) groups) of
        Just groupIdsNE -> [pick1 groupIdsNE i | i <- [0 .. nCategories - 1]]
        Nothing -> [] -- unreachable: nGroups >= 8
  categories <- forM (zip [1 :: Int ..] groupCycleIds) $ \(i, gid) -> do
    Right c <- insertCategory dbConn gid (Text.pack ("Bench Category " <> show i))
    pure c

  -- @accounts@\/@categories@ are always non-empty (@nAccounts@ >= 6,
  -- @nCategories@ >= 30) — each self-referential fallback below is the
  -- same lazy, never-actually-forced idiom 'startMonth' already uses,
  -- instead of the partial 'NonEmpty.fromList'.
  let onBudgetAccounts = filter isOnBudget accounts
      accountsNE = fromMaybe accountsNE (NonEmpty.nonEmpty accounts)
      onBudgetAccountsNE = fromMaybe onBudgetAccountsNE (NonEmpty.nonEmpty (if null onBudgetAccounts then accounts else onBudgetAccounts))
      categoriesNE = fromMaybe categoriesNE (NonEmpty.nonEmpty categories)
      assignments =
        [ Assignment cat.id ym (cents 50000)
        | ym <- NonEmpty.toList months
        , cat <- categories
        ]
      plannedTxs = buildTxPlan (scaleTxCount scale) months onBudgetAccountsNE accountsNE categoriesNE (mkStdGen 42)

  forM_ assignments $ \a -> setAssignment dbConn a.categoryId a.month a.amount
  txns <- fmap concat . forM plannedTxs $ \case
    PlannedInflow accId day amt -> insertInflow dbConn accId day "Bench Income" Cleared amt Nothing >>= fmap pure . expectRight
    PlannedSpending accId day lns -> insertSpending dbConn accId day "Bench Groceries" Cleared lns Nothing >>= fmap pure . expectRight
    PlannedTransfer pair day amt -> (\(fromLeg, toLeg) -> [fromLeg, toLeg]) <$> (insertTransfer dbConn pair day Cleared amt >>= expectRight)

  -- Re-read rather than reusing @categories@\/@groups@: seeding a credit
  -- card also created its own payment category (and that one's group),
  -- which every @Domain.*@ fold needs to see.
  allCategories <- listCategories dbConn
  allGroups <- listCategoryGroups dbConn

  pure
    World
      { wAccounts = accounts
      , wCategories = allCategories
      , wCategoryGroups = allGroups
      , wMonths = months
      , wAssignments = assignments
      , wTransactions = txns
      }

-- | Unwraps a 'DomainError'-producing insert that can't actually fail
-- here (every account\/category 'buildAndSeedWorld' seeds is active,
-- freshly inserted): throws a plain 'IOError' instead of 'error' on
-- the never-taken 'Left' branch (CLAUDE.md "Total functions only").
expectRight :: Show e => Either e a -> IO a
expectRight = either (throwIO . userError . show) pure

-- | One already-decided transaction, before it's actually inserted
-- (needs a real connection to come back out as a real 'Transaction'
-- with its true SQLite-assigned id).
data PlannedTx
  = PlannedInflow AccountId Day Cents
  | PlannedSpending AccountId Day (NonEmpty TransactionLine)
  | PlannedTransfer (AccountId, AccountId) Day Cents

-- | Produces exactly @n@ planned transaction *rows* — a transfer is
-- always two of them, one per leg (AUDIT-43) — (never an indexed-into
-- infinite stream, CLAUDE.md "Total functions only"): one single
-- 'StdGen' threaded explicitly through structural recursion on the
-- count, each step drawing a day, an inflow\/spending coin flip, an
-- amount, a line count and a "which account\/category" offset, then
-- recursing on the *next* generator 'System.Random.randomR' handed
-- back — mirrors "test/Domain/Gen.hs"'s categorized\/inflow mix
-- (roughly 1 in 6 an inflow and 1 in 6 a transfer, card payoffs
-- included, the rest 1-3-line categorized spending)
-- without depending on 'Test.QuickCheck.Gen'.
buildTxPlan :: Int -> NonEmpty YearMonth -> NonEmpty Account -> NonEmpty Account -> NonEmpty Category -> StdGen -> [PlannedTx]
buildTxPlan n months onBudgetAccs allAccs categories = go n
  where
    nMonths = NonEmpty.length months

    go :: Int -> StdGen -> [PlannedTx]
    go 0 _ = []
    go k g0 =
      let (dayPick, g1) = randomR (0, nMonths * 28 - 1) g0
          (kindPick, g2) = randomR (0 :: Int, 5) g1
          (amtRaw, g3) = randomR (100 :: Int, 2000000) g2
          (lineCountPick, g4) = randomR (1 :: Int, 3) g3
          (offsetPick, g5) = randomR (0 :: Int, 1000000) g4
          day = dayFromPick dayPick
          amt = cents (fromIntegral amtRaw)
          catIds = map (.id) (pickCycle categories offsetPick lineCountPick)
          -- 70% of the time, the primary ("head") account — realistic
          -- usage concentrates most activity on one main checking
          -- account rather than spreading it evenly, and it's also
          -- what lets 'Db.Import.classifyDuplicates'\/'commitImportBatch'
          -- actually see tens of thousands of existing rows on *one*
          -- target account (profiling-and-benchmarks spec §4.2's
          -- "500 rows against 50,000 existing") instead of each
          -- account getting only an even, much smaller slice.
          pickAccount ne = (.id) (if offsetPick `mod` 10 < 7 then NonEmpty.head ne else pick1 ne offsetPick)
          -- @lineCountPick@ is always >= 1 (its own 'randomR' range),
          -- so @catIds@ (same length) is never actually empty --
          -- 'NonEmpty.nonEmpty' with a documented-unreachable fallback
          -- instead of the partial 'NonEmpty.fromList' (CLAUDE.md
          -- "Total functions only").
          lns = case NonEmpty.nonEmpty (map (`TransactionLine` amt) catIds) of
            Just ne -> ne
            Nothing -> TransactionLine (NonEmpty.head categories).id amt :| [] -- unreachable: see above
          -- Always from the primary on-budget account to one of the
          -- others, so the two are distinct by construction; 'Nothing'
          -- only if there's just the one.
          transferTarget = (`pick1` offsetPick) <$> NonEmpty.nonEmpty (NonEmpty.tail onBudgetAccs)
       in case transferTarget of
            Just target
              | kindPick == 1, k >= 2 ->
                  PlannedTransfer ((NonEmpty.head onBudgetAccs).id, target.id) day amt : go (k - 2) g5
            _
              | kindPick == 0 -> PlannedInflow (pickAccount allAccs) day amt : go (k - 1) g5
              | otherwise -> PlannedSpending (pickAccount onBudgetAccs) day lns : go (k - 1) g5

    dayFromPick :: Int -> Day
    dayFromPick pick =
      let ym = pick1 months (pick `div` 28)
          dom = 1 + (pick `mod` 28)
       in fromGregorian (fromIntegral ym.year) ym.month dom

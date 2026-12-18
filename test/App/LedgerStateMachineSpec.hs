-- | The stateful QuickCheck SQLite command-sequence fuzzer (AUDIT-48
-- item 3): a randomized sequence of ledger commands (new accounts,
-- category groups, categories, assignments, inflows, spending,
-- transfers) is run for real against one freshly migrated @:memory:@
-- database per sequence, checking after every single step that:
--
--   (1) Generalized Invariant 1 ('Domain.Budget.budgetBalancesAccounts')
--       holds for every month the ledger has touched so far;
--   (2) the whole ledger exports, restores into a second fresh
--       database, and re-exports byte-identically — the same ARCH-1
--       property "Db.ArchiveSpec" already proves for one randomly
--       generated snapshot, now checked after every incremental step
--       of a whole randomized session instead of once against a
--       single already-assembled ledger;
--   (3) @PRAGMA integrity_check@ and @PRAGMA foreign_key_check@ both
--       stay clean.
--
-- A command referencing an account\/category\/group that doesn't exist
-- yet (or, for a transfer, the very same account twice) is simply
-- skipped as a no-op rather than generated around — "which ones exist"
-- only becomes known as the sequence actually runs, so the executor
-- below (not the generator) decides whether a given index is
-- currently satisfiable.
module App.LedgerStateMachineSpec (spec) where

import App.LedgerService (LedgerEnv (..), coverOverspent, moveBudgetMoney, recordInflow, recordSpending, recordTransfer)
import Control.Monad (void)
import Control.Monad.Except (runExceptT)
import Data.Either (fromRight)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (Day, UTCTime (UTCTime), addDays, fromGregorian)
import Database.SQLite.Simple (Connection, query_)
import Db.Account (insertAccount)
import Db.Archive (RestoreMode (IntoEmpty), exportLedgerArchive, restoreLedgerArchive)
import Db.Assignment (setAssignmentIfActive)
import Db.Backup (checkIntegrity)
import Db.Budget (BudgetHistorySnapshot (..), archiveCategoryIfClean, loadBudgetHistorySnapshot)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Handle (wrapDbConn)
import Db.Setup (withTestDb)
import Db.Transaction (listTransactionsForAccount, reconcileAccountIfMatches)
import Domain.Archive (ArchiveEnvelope (..))
import Domain.Budget (MonthlyBudget (..), MoveSource (..), budgetBalancesAccounts, clearedBalance)
import Domain.Calendar (Months (..), addMonthsClamped)
import Domain.Transaction (TransactionLine (..))
import Domain.Types
  ( AccountId
  , AccountType
  , CategoryGroupId
  , CategoryId
  , TransactionStatus (Uncleared)
  , YearMonth
  , cents
  , mkPositiveCents
  , mkYearMonth
  , negateCents
  )
import Infra.Webhook (noopWebhookDispatcher)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck

-- | A command the fuzzer can generate. Every index is interpreted
-- modulo however many matching entities actually exist when the
-- command runs ('pickFrom'), so any 'Int' QuickCheck shrinks to is
-- always a well-formed choice — never a reason to discard.
data Cmd
  = NewAccount Text AccountType
  | NewCategoryGroup Text
  | NewCategory Int Text
  | Assign Int Int Int
  | Inflow Int Int Text Int
  | Spending Int Int Int Text Int
  | Transfer Int Int Int Int
  | MoveBudgetMoney Bool Int Int Int Int
  | CoverOverspent Int
  | ReconcileAccount Int
  | ArchiveCategory Int
  deriving stock (Show)

instance Arbitrary Cmd where
  arbitrary =
    oneof
      [ NewAccount <$> genName <*> elements [minBound .. maxBound]
      , NewCategoryGroup <$> genName
      , NewCategory <$> arbitrary <*> genName
      , Assign <$> arbitrary <*> arbitrary <*> genCentsMagnitude
      , Inflow <$> arbitrary <*> arbitrary <*> genName <*> genCentsMagnitude
      , Spending <$> arbitrary <*> arbitrary <*> arbitrary <*> genName <*> genCentsMagnitude
      , Transfer <$> arbitrary <*> arbitrary <*> arbitrary <*> genCentsMagnitude
      , MoveBudgetMoney <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary <*> genCentsMagnitude
      , CoverOverspent <$> arbitrary
      , ReconcileAccount <$> arbitrary
      , ArchiveCategory <$> arbitrary
      ]

-- | A small pool of realistic, always-valid names: this fuzzer targets
-- real write-path\/invariant coverage, not name validation (already
-- covered elsewhere, e.g. "Domain.ValidationSpec"), so a command should
-- usually actually do something rather than bounce off a rejected name.
genName :: Gen Text
genName = elements ["Checking", "Savings", "Bills", "Groceries", "Rent", "Fun Money", "Emergency", "Salary", "Gift", "Utilities"]

-- | A positive cents amount up to €5,000 — large enough to overspend a
-- category (exercising the overspend/carry-debt side of invariant 1),
-- small enough that nothing here ever approaches 'Domain.Types.Cents'
-- overflow.
genCentsMagnitude :: Gen Int
genCentsMagnitude = choose (1, 500000)

-- | A day within roughly six months of 2026-01-01 — wide enough to
-- exercise several months' worth of rollovers, narrow enough that
-- 'loadBudgetHistorySnapshot''s month fold below stays cheap.
dayFrom :: Int -> Day
dayFrom offset = addDays (fromIntegral (abs offset `mod` 180)) (fromGregorian 2026 1 1)

-- | A YearMonth within the same six-month window, via
-- 'addMonthsClamped' (never partial, unlike 'mkYearMonth' on an
-- unchecked year\/month pair).
monthFrom :: Int -> YearMonth
monthFrom offset = addMonthsClamped (Months (abs offset `mod` 6)) baseMonth

-- | 2026-01, already known valid (CLAUDE.md "Total functions only" —
-- the "recurse on the unreachable Left" fallback, same convention as
-- "Domain.BudgetSpec".january2026).
baseMonth :: YearMonth
baseMonth = fromRight baseMonth (mkYearMonth 2026 1)

-- | Far enough past every 'monthFrom' this fuzzer ever touches that
-- 'Db.Budget.loadBudgetHistorySnapshot''s own month-range fold always
-- includes every month with activity, whatever the sequence did.
viewedMonth :: YearMonth
viewedMonth = fromRight viewedMonth (mkYearMonth 2026 12)

-- | A fixed export timestamp: its exact value is never asserted on,
-- only that exporting twice with it produces the same bytes.
asOf :: UTCTime
asOf = UTCTime (fromGregorian 2026 1 1) 0

-- | @xs !! (i \`mod\` length xs)@, but total: 'Nothing' for an empty
-- @xs@ instead of a division by zero.
pickFrom :: [a] -> Int -> Maybe a
pickFrom [] _ = Nothing
pickFrom xs i = listToMaybe (drop (abs i `mod` length xs) xs)

-- | Every entity id created so far, by kind — the fuzzer's only
-- "model": what's needed to tell which indices are currently
-- satisfiable, nothing about expected balances (those come straight
-- back out of the real database every step instead).
data ExecState = ExecState
  { stAccounts   :: [AccountId]
  , stGroups     :: [CategoryGroupId]
  , stCategories :: [CategoryId]
  }

emptyExecState :: ExecState
emptyExecState = ExecState [] [] []

-- | Runs one 'Cmd' against @conn@, updating @st@ with whatever it
-- created. A domain rejection (an unmet precondition 'pickFrom' can't
-- rule out up front, e.g. a zero-length split, or a transfer whose two
-- picked indices happen to collide) is a legitimate no-op, not a test
-- failure — this fuzzer is checking invariants hold across *valid*
-- writes, not re-proving every validator's own rejection path (already
-- covered elsewhere).
exec :: LedgerEnv -> Cmd -> ExecState -> IO ExecState
exec env cmd st = case cmd of
  NewAccount name ty -> do
    result <- insertAccount env.conn name ty ""
    pure (either (const st) (\acc -> st {stAccounts = acc.id : st.stAccounts}) result)
  NewCategoryGroup name -> do
    result <- insertCategoryGroup env.conn name
    pure (either (const st) (\grp -> st {stGroups = grp.id : st.stGroups}) result)
  NewCategory groupIdx name -> case pickFrom st.stGroups groupIdx of
    Nothing -> pure st
    Just gid -> do
      result <- insertCategory env.conn gid name
      pure (either (const st) (\cat -> st {stCategories = cat.id : st.stCategories}) result)
  Assign catIdx monthOffset amount -> do
    traverse_ (\cid -> setAssignmentIfActive env.conn cid (monthFrom monthOffset) (cents (fromIntegral amount))) (pickFrom st.stCategories catIdx)
    pure st
  Inflow accIdx dayOffset payee amount -> do
    traverse_ (\aid -> runExceptT (recordInflow env aid (dayFrom dayOffset) payee Uncleared (cents (fromIntegral amount)) Nothing)) (pickFrom st.stAccounts accIdx)
    pure st
  Spending accIdx catIdx dayOffset payee amount -> do
    runSpending accIdx catIdx dayOffset payee amount
    pure st
  Transfer fromIdx toIdx dayOffset amount -> do
    runTransfer fromIdx toIdx dayOffset amount
    pure st
  MoveBudgetMoney fromCategory sourceIdx targetIdx monthOffset amount -> do
    runMoveBudgetMoney fromCategory sourceIdx targetIdx monthOffset amount
    pure st
  CoverOverspent monthOffset -> do
    void . runExceptT $ coverOverspent env (monthFrom monthOffset)
    pure st
  ReconcileAccount accIdx -> do
    traverse_ reconcileOne (pickFrom st.stAccounts accIdx)
    pure st
  ArchiveCategory catIdx -> do
    traverse_ (archiveCategoryIfClean env.conn viewedMonth) (pickFrom st.stCategories catIdx)
    pure st
  where
    runSpending accIdx catIdx dayOffset payee amount =
      case (,) <$> pickFrom st.stAccounts accIdx <*> pickFrom st.stCategories catIdx of
        Nothing -> pure ()
        Just (aid, cid) ->
          void . runExceptT $
            recordSpending
              env aid (dayFrom dayOffset) payee Uncleared (TransactionLine cid (negateCents (cents (fromIntegral amount))) :| []) Nothing

    runTransfer fromIdx toIdx dayOffset amount =
      case (,) <$> pickFrom st.stAccounts fromIdx <*> pickFrom st.stAccounts toIdx of
        Nothing -> pure ()
        Just (fromAcc, toAcc)
          | fromAcc == toAcc -> pure ()
          | otherwise ->
              void . runExceptT $
                recordTransfer env (fromAcc, toAcc) (dayFrom dayOffset) Uncleared (cents (fromIntegral amount)) (Nothing, Nothing)

    -- | 'fromCategory' picks whether the source is an existing category
    -- (falling back to Ready to Assign if none exists yet) or Ready to
    -- Assign outright — either way a legitimate 'MoveSource' to fuzz.
    runMoveBudgetMoney fromCategory sourceIdx targetIdx monthOffset amount =
      case (,) <$> pickFrom st.stCategories targetIdx <*> mkPositiveCents (cents (fromIntegral amount)) of
        Nothing -> pure ()
        Just (target, pc) ->
          let source
                | fromCategory = maybe MoveFromReadyToAssign MoveFromCategory (pickFrom st.stCategories sourceIdx)
                | otherwise = MoveFromReadyToAssign
          in void . runExceptT $ moveBudgetMoney env (monthFrom monthOffset) source target pc

    -- | Reconciles against the account's own real 'clearedBalance' (not
    -- an arbitrary generated amount) so a reconcile is actually eligible
    -- to lock rows (AUDIT-48-F2) rather than bouncing off a statement
    -- mismatch every time.
    reconcileOne aid = do
      txs <- listTransactionsForAccount env.conn aid
      void (reconcileAccountIfMatches env.conn aid (clearedBalance aid txs))

-- | The three invariants (1)\/(2)\/(3) described in this module's own
-- Haddock, checked against @conn@'s *current* state — called after
-- every single step of a sequence, not just at the end.
checkInvariants :: Connection -> IO Property
checkInvariants rawConn = do
  let conn = wrapDbConn rawConn
  snapshot <- loadBudgetHistorySnapshot conn viewedMonth
  let invariant1Holds =
        and
          [ budgetBalancesAccounts snapshot.accounts mb.categoryMonths mb.readyToAssign snapshot.transactions
          | mb <- snapshot.budgets
          ]
  envelope <- exportLedgerArchive conn asOf
  roundTripOk <- withTestDb $ \freshRawConn -> do
    let freshConn = wrapDbConn freshRawConn
    restoreResult <- restoreLedgerArchive freshConn "" IntoEmpty envelope
    case restoreResult of
      Left _ -> pure False
      Right () -> do
        reExported <- exportLedgerArchive freshConn asOf
        pure (reExported.ledger == envelope.ledger)
  integrity <- checkIntegrity conn
  fkViolations <- query_ rawConn "PRAGMA foreign_key_check" :: IO [(Text, Int, Text, Int)]
  pure $
    counterexample "Generalized Invariant 1 (budgetBalancesAccounts) violated" invariant1Holds
      .&&. counterexample "export -> restore -> re-export round trip was not lossless" roundTripOk
      .&&. counterexample ("integrity_check failed: " ++ show integrity) (integrity == Right ())
      .&&. counterexample ("foreign_key_check reported violations: " ++ show fkViolations) (null fkViolations)

-- | Runs every command in @cmds@ in order against one fresh database,
-- checking all three invariants after each one, and conjoining every
-- step's result into a single 'Property' (so a failure on step 7 of 12
-- still names which step, via 'counterexample', rather than only the
-- whole sequence).
runSequence :: [Cmd] -> IO Property
runSequence cmds = withTestDb $ \rawConn -> do
  let conn = wrapDbConn rawConn
      env = LedgerEnv {conn, dispatcher = noopWebhookDispatcher, viewedMonth}
  go env rawConn cmds emptyExecState (1 :: Int)
  where
    go _ rawConn [] _ _ = checkInvariants rawConn
    go env rawConn (c : cs) st stepNo = do
      st' <- exec env c st
      stepProp <- checkInvariants rawConn
      rest <- go env rawConn cs st' (stepNo + 1)
      pure (counterexample ("at step " ++ show stepNo ++ " (" ++ show c ++ ")") stepProp .&&. rest)

-- | @>= 50@ randomized sequences (AUDIT-48 item 3): each one spins up
-- its own freshly migrated @:memory:@ database (and, for every step's
-- round-trip check, a second one), so sequences are kept short (at
-- most 8 commands) to keep the total runtime reasonable — this is
-- deliberately far more expensive per case than an ordinary in-memory
-- property, same tradeoff "Db.ArchiveSpec" already makes for ARCH-1.
spec :: Spec
spec =
  describe "App.LedgerService (AUDIT-48: stateful command-sequence fuzzer)" $
    modifyMaxSuccess (const 50) $
      it "keeps Generalized Invariant 1, a lossless export/restore round trip, and a clean PRAGMA integrity_check/foreign_key_check after every step" $
        forAllShrink (resize 8 (listOf1 arbitrary)) shrink $ \cmds ->
          ioProperty (runSequence cmds)

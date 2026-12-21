-- | The one place a ledger command is carried out (AUDIT-44). The
-- HTML pages, @\/api\/v1@ and @--mcp@ each translate their own input,
-- call the same command here and render its outcome; what gets written
-- and which webhooks follow is no longer up to the surface.
--
-- Two rules hold for every command:
--
-- * At most one ledger snapshot is loaded after the commit. A command
--   that needs one for its webhooks hands it back in its outcome, so a
--   page rendering the result doesn't fold the whole ledger again. One
--   that needs none ('recordTransfer', 'deleteTransaction',
--   'moveBudgetMoney', ...) loads none and leaves that to its caller.
-- * Webhooks are dispatched strictly after the commit, through the
--   non-blocking queue of "Infra.Webhook": a delivery can never fail,
--   delay or roll back the write it reports. A write that changed
--   nothing (an unknown id, a statement imported twice) raises no money
--   events.
module App.LedgerService
  ( LedgerEnv (..)

    -- * Recording
  , InflowOutcome (..)
  , recordInflow
  , SpendingOutcome (..)
  , recordSpending
  , recordTransfer

    -- * Changing
  , editInflow
  , editSpending
  , editTransfer
  , deleteTransaction

    -- * Importing
  , ImportCounts (..)
  , ImportOutcome (..)
  , commitImportBatchWithWebhooks
  , syncExternalImport

    -- * Budgeting
  , moveBudgetMoney
  , coverOverspent

    -- * Queries
  , registerPage
  , queryRegister
  , simulateForecastWithSettings
  ) where

import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT (ExceptT), liftEither, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List.NonEmpty (NonEmpty, toList)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (Day)

import Db.Assignment (moveAssignment)
import Db.Budget (BudgetHistorySnapshot (..), applyCoverOverspent, loadBudgetHistorySnapshot)
import Db.Forecast (ForecastSnapshot (..))
import Db.Goal (loadCategoryGoals)
import Db.Handle (DbConn)
import Db.Import (commitImportBatchWithStatus)
import qualified Db.Transaction as Db
import Domain.Budget (CoverOverspentPlan, MonthlyBudget (..), MoveSource, budgetFor, overspentAmong, rolloverPolicyIn)
import Domain.Category (Category)
import Domain.EnvelopeEvents (LedgerChange (..), envelopeEvents)
import Domain.Error (DomainError)
import Domain.Import (CommitAction (CommitCategory, CommitInflow, CommitTransfer), CommitRowInput (..))
import Domain.Projection (ForecastHorizon, ForecastScenario, ProjectedWorld, projectScenario)
import Domain.Transaction (Transaction, TransactionLine (..), transactionAmount)
import Domain.Transaction.Filter
  ( FilteredPage
  , InvalidFilterRange
  , TransactionFilter (..)
  , matchesFilter
  , paginateMatches
  , resolveMonthScope
  , validateFilterRanges
  )
import Domain.Validation (boundedDayToDay, mkBoundedDay, mkPayeeText, payeeTextToText)
import Domain.Types
  ( AccountId
  , CategoryId
  , Cents
  , ImportHash
  , PositiveCents
  , TransactionId
  , TransactionStatus (Cleared, Uncleared)
  , YearMonth
  , dayToYearMonth
  )
import Domain.Webhook (WebhookEvent (ImportSyncCompletedEvent, InflowReceivedEvent))
import Infra.Webhook (WebhookDispatcher (dispatchWebhookEvent))

-- | What a command runs against. The connection rather than a pool, so
-- a request keeps to its single checkout; not "Api.Monad"'s @AppEnv@,
-- which @--mcp@ has no equivalent of and which sits a layer above this.
data LedgerEnv = LedgerEnv
  { conn        :: DbConn
  , dispatcher  :: WebhookDispatcher
  , viewedMonth :: YearMonth
    -- ^ The month the caller renders afterwards. Snapshots are folded
    -- at least this far, as it can lie beyond all activity.
  }

-- * Recording

data InflowOutcome = InflowOutcome
  { transaction :: Transaction
  , snapshot    :: BudgetHistorySnapshot -- ^ Loaded once, after the commit.
  }

data SpendingOutcome = SpendingOutcome
  { transaction        :: Transaction
  , snapshot           :: BudgetHistorySnapshot -- ^ Loaded once, after the commit.
  , overspentEnvelopes :: [(Category, Cents)]
    -- ^ Every envelope on this transaction that is now below zero, worst
    -- first, whether or not this write is what took it there.
  }

-- | Re-validates @day@\/@payee@ itself (AUDIT-48) rather than trusting
-- that every caller already did — every current one does (each
-- transport surface calls 'Domain.Validation.validateDayBounds'\/
-- 'Domain.Validation.validatePayee' before ever reaching here), but this is the one
-- "command/query seam shared by HTML forms, \/api\/v1 and --mcp" the
-- module header promises, so that invariant belongs enforced once
-- here rather than duplicated (and possibly, someday, missed) at every
-- surface that calls it.
recordInflow
  :: LedgerEnv -> AccountId -> Day -> Text -> TransactionStatus -> Cents -> Maybe ImportHash -> ExceptT DomainError IO InflowOutcome
recordInflow env accountId day payee status amount importHash = do
  validDay <- boundedDayToDay <$> liftEither (mkBoundedDay day)
  validPayee <- payeeTextToText <$> liftEither (mkPayeeText payee)
  tx <- ExceptT (Db.insertInflow env.conn accountId validDay validPayee status amount importHash)
  liftIO (inflowOutcome env True tx)

-- | Line amounts are signed: negative is an expense, positive a
-- refund. See 'recordInflow'’s own Haddock for why @day@\/@payee@ are
-- re-validated here (AUDIT-48).
recordSpending
  :: LedgerEnv
  -> AccountId
  -> Day
  -> Text
  -> TransactionStatus
  -> NonEmpty TransactionLine
  -> Maybe ImportHash
  -> ExceptT DomainError IO SpendingOutcome
recordSpending env accountId day payee status splitLines importHash = do
  validDay <- boundedDayToDay <$> liftEither (mkBoundedDay day)
  validPayee <- payeeTextToText <$> liftEither (mkPayeeText payee)
  tx <- ExceptT (Db.insertSpending env.conn accountId validDay validPayee status splitLines importHash)
  liftIO (spendingOutcome env splitLines tx LedgerChange {added = [tx], removed = []})

-- | Moves money between two accounts: no envelope and no Ready to
-- Assign is involved, so there is nothing to report. See
-- 'recordInflow'’s own Haddock for why @day@ is re-validated here
-- (AUDIT-48).
recordTransfer
  :: LedgerEnv
  -> (AccountId, AccountId)
  -> Day
  -> TransactionStatus
  -> Cents
  -> (Maybe ImportHash, Maybe ImportHash)
  -> ExceptT DomainError IO (Transaction, Transaction)
recordTransfer env accountIds day status amount hashes = do
  validDay <- boundedDayToDay <$> liftEither (mkBoundedDay day)
  ExceptT (Db.insertTransferWithHashes env.conn accountIds validDay status amount hashes)

-- * Changing

-- | 'Nothing' for an unknown id, which is a no-op rather than an error.
-- The inflow is reported again only when its money changed (amount, day
-- or account): a subscriber acts on these events, and must not hand out
-- the same salary twice because a payee was corrected. AUDIT-47:
-- 'Db.updateInflow' now hands back the replaced row's prior state
-- alongside its new one, both read\/written inside its own single
-- transaction — this used to re-read the "old" state itself, via a
-- separate 'Db.getTransaction' call *before* the update even started,
-- a real TOCTOU a concurrent edit of the same row could land inside.
editInflow :: LedgerEnv -> TransactionId -> AccountId -> Day -> Text -> Cents -> ExceptT DomainError IO (Maybe InflowOutcome)
editInflow env txId accountId day payee amount = do
  validDay <- boundedDayToDay <$> liftEither (mkBoundedDay day)
  validPayee <- payeeTextToText <$> liftEither (mkPayeeText payee)
  edited <- ExceptT (Db.updateInflow env.conn txId accountId validDay validPayee amount)
  liftIO (traverse (\(old, tx) -> inflowOutcome env (money old /= money tx) tx) edited)
  where
    money tx = (tx.accountId, tx.date, transactionAmount tx)

-- | 'Nothing' for an unknown id, which is a no-op rather than an error.
-- AUDIT-47: see 'editInflow'’s own Haddock — 'Db.updateSpending' now
-- hands back @(old, new)@ atomically, closing the same TOCTOU. See
-- 'recordInflow'’s own Haddock for why @day@\/@payee@ are re-validated
-- here (AUDIT-48).
editSpending
  :: LedgerEnv -> TransactionId -> AccountId -> Day -> Text -> NonEmpty TransactionLine -> ExceptT DomainError IO (Maybe SpendingOutcome)
editSpending env txId accountId day payee splitLines = do
  validDay <- boundedDayToDay <$> liftEither (mkBoundedDay day)
  validPayee <- payeeTextToText <$> liftEither (mkPayeeText payee)
  edited <- ExceptT (Db.updateSpending env.conn txId accountId validDay validPayee splitLines)
  liftIO (traverse (\(old, tx) -> spendingOutcome env splitLines tx LedgerChange {added = [tx], removed = [old]}) edited)

-- | See 'recordInflow'’s own Haddock for why @day@ is re-validated
-- here (AUDIT-48).
editTransfer :: LedgerEnv -> TransactionId -> (AccountId, AccountId) -> Day -> Cents -> ExceptT DomainError IO ()
editTransfer env txId accountIds day amount = do
  validDay <- boundedDayToDay <$> liftEither (mkBoundedDay day)
  void (ExceptT (Db.updateTransfer env.conn txId accountIds validDay amount))

deleteTransaction :: LedgerEnv -> TransactionId -> ExceptT DomainError IO ()
deleteTransaction env txId = ExceptT (Db.deleteTransaction env.conn txId)

-- * Importing

data ImportCounts = ImportCounts
  { imported :: Int
  , skipped  :: Int -- ^ Already on the account, recognized by their hash.
  }
  deriving stock (Eq, Show)

data ImportOutcome = ImportOutcome
  { counts   :: ImportCounts
  , snapshot :: BudgetHistorySnapshot -- ^ Loaded once, after the commit.
  }

-- | A statement the user reviewed row by row, committed as 'Domain.Types.Cleared'.
commitImportBatchWithWebhooks :: LedgerEnv -> AccountId -> [CommitRowInput] -> ExceptT DomainError IO ImportOutcome
commitImportBatchWithWebhooks env accountId rows = do
  booked <- ExceptT (commitImportBatchWithStatus env.conn Cleared accountId rows)
  liftIO $ do
    snapshot <- loadBudgetHistorySnapshot env.conn env.viewedMonth
    let batch = Batch {accountId, counts = countRows rows booked, booked}
    announceImport env (pure snapshot) [batch]
    pure ImportOutcome {counts = batch.counts, snapshot}

-- | An unattended bank sync, one batch per account, committed as
-- 'Domain.Types.Uncleared' because nobody has looked at it yet. Batches commit one by
-- one: when a later one is refused, the earlier ones are in the ledger
-- for good, and are therefore still announced before the error is
-- returned.
syncExternalImport :: LedgerEnv -> [(AccountId, [CommitRowInput])] -> ExceptT DomainError IO [ImportCounts]
syncExternalImport env = go []
  where
    go done [] = do
      let batches = reverse done
      liftIO (announce batches)
      pure (map (.counts) batches)
    go done ((accountId, rows) : rest) =
      liftIO (commitImportBatchWithStatus env.conn Uncleared accountId rows) >>= \case
        Left err -> liftIO (announce (reverse done)) >> throwError err
        Right booked -> go (Batch {accountId, counts = countRows rows booked, booked} : done) rest

    announce = announceImport env (loadBudgetHistorySnapshot env.conn env.viewedMonth)

-- | One account's committed import.
data Batch = Batch
  { accountId :: AccountId
  , counts    :: ImportCounts
  , booked    :: [CommitRowInput] -- ^ Without the skipped duplicates.
  }

countRows :: [CommitRowInput] -> [CommitRowInput] -> ImportCounts
countRows rows booked = ImportCounts {imported = length booked, skipped = length rows - length booked}

-- | Takes the snapshot as an action so that a sync which booked nothing
-- doesn't load one.
announceImport :: LedgerEnv -> IO BudgetHistorySnapshot -> [Batch] -> IO ()
announceImport env loadSnapshot batches = do
  mapM_ (\batch -> dispatch env (ImportSyncCompletedEvent batch.accountId batch.counts.imported batch.counts.skipped)) batches
  unless (all (null . (.booked)) batches) $ do
    snapshot <- loadSnapshot
    sequence_
      [ announceInflow env snapshot batch.accountId row.criDay row.criAmount
      | batch <- batches
      , row <- batch.booked
      , CommitInflow <- [row.criAction]
      ]
    let spendingKeys = Set.fromList [(batch.accountId, row.criHash) | batch <- batches, row <- batch.booked, isSpending row.criAction]
        isBooked tx = maybe False (\hash -> Set.member (tx.accountId, hash) spendingKeys) tx.importHash
    announceEnvelopes env snapshot LedgerChange {added = filter isBooked snapshot.transactions, removed = []}
  where
    isSpending = \case
      CommitCategory _ -> True
      CommitInflow -> False
      CommitTransfer _ _ -> False

-- * Budgeting

-- | Changes assignments only. The budget webhooks report spending, so
-- deliberately moving money out of an envelope raises none.
moveBudgetMoney :: LedgerEnv -> YearMonth -> MoveSource -> CategoryId -> PositiveCents -> ExceptT DomainError IO ()
moveBudgetMoney env ym source target amount = ExceptT (moveAssignment env.conn ym source target amount)

-- | Covers every overspent envelope of @ym@ as far as Ready to Assign
-- reaches; the plan says how much is left uncovered.
coverOverspent :: LedgerEnv -> YearMonth -> ExceptT DomainError IO CoverOverspentPlan
coverOverspent env ym = ExceptT (applyCoverOverspent env.conn ym)

-- * Queries

-- | The register's matching rows, for a page that already holds every
-- transaction in its snapshot.
registerPage :: TransactionFilter -> [Transaction] -> FilteredPage Transaction
registerPage flt = paginateMatches flt.page flt.pageSize . filter (matchesFilter flt)

-- | The register search behind @\/api\/v1\/transactions@ and
-- @query_transactions@. @requestedMonth@ is the caller's raw month text:
-- without one, a search spans every month ('resolveMonthScope').
queryRegister :: DbConn -> Maybe Text -> YearMonth -> TransactionFilter -> IO (Either InvalidFilterRange (FilteredPage Transaction))
queryRegister conn requestedMonth ym flt =
  traverse
    (\valid -> registerPage valid <$> Db.listAllTransactions conn)
    (validateFilterRanges flt {monthScope = resolveMonthScope requestedMonth ym flt})

-- | Projects @scenario@ with the user's own rollover policies, so that
-- the forecast page and @simulate_forecast@ can't disagree about what
-- happens to an overspent envelope at the end of a month.
simulateForecastWithSettings :: Day -> ForecastHorizon -> ForecastSnapshot -> ForecastScenario -> ProjectedWorld
simulateForecastWithSettings today horizon snap =
  projectScenario
    (rolloverPolicyIn snap.settings snap.categories)
    today
    horizon
    snap.accounts
    snap.categories
    snap.assignments
    snap.transactions
    snap.rules

-- * Announcing

inflowOutcome :: LedgerEnv -> Bool -> Transaction -> IO InflowOutcome
inflowOutcome env isNews tx = do
  snapshot <- loadBudgetHistorySnapshot env.conn env.viewedMonth
  when isNews (announceInflow env snapshot tx.accountId tx.date (transactionAmount tx))
  pure InflowOutcome {transaction = tx, snapshot}

spendingOutcome :: LedgerEnv -> NonEmpty TransactionLine -> Transaction -> LedgerChange -> IO SpendingOutcome
spendingOutcome env splitLines tx change = do
  -- An edit can empty the ledger's last month. Money still rolls over
  -- into it, so its envelopes have to be in the snapshot too (AUDIT-44-F1).
  let horizon = foldl' max env.viewedMonth (map (dayToYearMonth . (.date)) change.removed)
  snapshot <- loadBudgetHistorySnapshot env.conn horizon
  announceEnvelopes env snapshot change
  let budget = budgetFor (dayToYearMonth tx.date) snapshot.budgets
  pure
    SpendingOutcome
      { transaction = tx
      , snapshot
      , overspentEnvelopes = overspentAmong (map (.categoryId) (toList splitLines)) snapshot.categories budget
      }

announceInflow :: LedgerEnv -> BudgetHistorySnapshot -> AccountId -> Day -> Cents -> IO ()
announceInflow env snapshot accountId day amount =
  dispatch env (InflowReceivedEvent day accountId amount (budgetFor (dayToYearMonth day) snapshot.budgets).readyToAssign)

announceEnvelopes :: LedgerEnv -> BudgetHistorySnapshot -> LedgerChange -> IO ()
announceEnvelopes env snapshot change = do
  goals <- loadCategoryGoals env.conn
  mapM_ (dispatch env) $
    envelopeEvents
      snapshot.settings
      snapshot.accounts
      snapshot.categories
      goals
      snapshot.assignments
      snapshot.transactions
      snapshot.budgets
      change

dispatch :: LedgerEnv -> WebhookEvent -> IO ()
dispatch env = env.dispatcher.dispatchWebhookEvent

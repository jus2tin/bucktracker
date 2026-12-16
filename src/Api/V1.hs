{-# LANGUAGE OverloadedLists #-}

-- | Track 9 Step API-2's curated @\/api\/v1\/*@ plugin surface
-- (@docs\/phases\/track-api-json-plugins-spec.md@ §3) — thin HTTP
-- translation only (CLAUDE.md "Architecture"): every handler below
-- runs 'Api.Auth.Token.requireScope' first, then reads\/writes through
-- the same "Db.*" modules the HTML\/HTMX pages already use (never a
-- second, parallel query), and converts the result through
-- "Api.V1.Dto"'s plain DTOs. 'openApiDocument' assembles
-- @\/api\/v1\/openapi.json@ once, as a pure top-level value, straight
-- from each response DTO's own 'Autodocodec.HasCodec' instance — so
-- the schema can never drift from what a handler actually returns.
module Api.V1
  ( V1Api
  , v1Server
  ) where

import Autodocodec.OpenAPI (declareNamedSchemaViaCodec)
import Control.Monad (zipWithM)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (nonEmpty)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.OpenApi
  ( Components (..)
  , Info (..)
  , MediaTypeObject (..)
  , NamedSchema (..)
  , OpenApi (..)
  , Operation (..)
  , PathItem (..)
  , Referenced (Inline)
  , Response (..)
  , Responses (..)
  )
import Data.OpenApi.Declare (runDeclare)
import Data.Proxy (Proxy (Proxy))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Network.HTTP.Media ((//))
import Servant (Capture, Get, Header, JSON, Post, QueryParam, ReqBody, ServerT, err422, (:<|>) (..), (:>))

import Api.Auth.Token (V1M, hoistDomainError, jsonError, requireScope, runV1)
import Api.Error (domainErrorText, filterRangeErrorText)
import Api.Monad (AppM, askDbConn, db, emitWebhookEvent, localToday, resolveViewedMonth)
import Api.Nudge (overspentAmong)
import Api.V1.Dto
import qualified Db.Account as Db
import qualified Db.Assignment as Db
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Import as Db
import qualified Db.PayeeRule as Db
import qualified Db.Transaction as Db
import Domain.Account (Account, buildAccountsStrip, isArchived, normalizeIban)
import Domain.ApiToken (TokenScope (..))
import Domain.Budget (MonthlyBudget (readyToAssign), MoveSource (MoveFromCategory, MoveFromReadyToAssign), budgetFor)
import Domain.Category (isArchivedCategory)
import Domain.Id (AccountId, CategoryId, fromListId, fromListIdSet, mkPositiveId)
import Domain.Import (CommitAction (CommitCategory, CommitInflow, CommitTransfer), CommitRowInput (..), apiSyncHash, sha256Hex)
import Domain.Import.Rules (PayeeRuleAction (ActionCategory, ActionInflow, ActionTransfer), findMatchingRule)
import Domain.Parse (parseStrictInt64)
import Domain.Report
  ( GroupSpending (..)
  , OpeningBalancePolicy (IncludeOpeningBalances)
  , buildCashFlowSeries
  , buildNetWorthSeries
  , buildSpendingBreakdown
  )
import Domain.Transaction (TransactionLine (..))
import Domain.Transaction.Filter (FilteredPage (..), StatusFilter (AnyStatus), TransactionFilter (..), defaultTransactionFilter, matchesFilter, normalizeQueryText, paginateMatches, resolveMonthScope, statusFilterFromText, validateFilterRanges)
import Domain.Types
  ( ImportHash (ImportHash)
  , TransactionStatus (Cleared, Uncleared)
  , YearMonth
  , cents
  , dayToYearMonth
  , ibanToText
  , mkPositiveCents
  , negateCents
  , prevYearMonth
  )
import Domain.Validation (validateDayBounds, validatePayee)
import Domain.Webhook (WebhookEvent (CategoryOverspentEvent, ImportSyncCompletedEvent, InflowReceivedEvent))

-- * Routes

type V1Api =
  "api" :> "v1" :> "openapi.json" :> Get '[JSON] OpenApi
    :<|> "api"
      :> "v1"
      :> "accounts"
      :> Header "Authorization" Text
      :> Get '[JSON] AccountsResponseDto
    :<|> "api"
      :> "v1"
      :> "budget"
      :> Capture "month" YearMonth
      :> Header "Authorization" Text
      :> Get '[JSON] MonthlyBudgetDto
    :<|> "api"
      :> "v1"
      :> "transactions"
      :> Header "Authorization" Text
      :> QueryParam "month" Text
      :> QueryParam "account" AccountId
      :> QueryParam "category" CategoryId
      :> QueryParam "status" Text
      :> QueryParam "q" Text
      :> QueryParam "page" Int
      :> QueryParam "pageSize" Int
      :> Get '[JSON] TransactionsPageDto
    :<|> "api"
      :> "v1"
      :> "transactions"
      :> Header "Authorization" Text
      :> ReqBody '[JSON] CreateTransactionRequest
      :> Post '[JSON] TransactionDto
    :<|> "api"
      :> "v1"
      :> "import"
      :> "sync"
      :> Header "Authorization" Text
      :> ReqBody '[JSON] [ExternalBankTxDto]
      :> Post '[JSON] ImportSyncResponse
    :<|> "api"
      :> "v1"
      :> "budget"
      :> Capture "month" YearMonth
      :> "move"
      :> Header "Authorization" Text
      :> ReqBody '[JSON] MoveMoneyRequest
      :> Post '[JSON] AckDto
    :<|> "api"
      :> "v1"
      :> "reports"
      :> "summary"
      :> Header "Authorization" Text
      :> Get '[JSON] ReportsSummaryDto

v1Server :: ServerT V1Api AppM
v1Server =
  pure openApiDocument
    :<|> accountsHandler
    :<|> budgetHandler
    :<|> listTransactionsHandler
    :<|> createTransactionHandler
    :<|> importSyncHandler
    :<|> moveMoneyHandler
    :<|> reportsSummaryHandler

-- * Accounts

accountsHandler :: Maybe Text -> AppM AccountsResponseDto
accountsHandler authHeader = runV1 $ do
  _ <- requireScope authHeader ScopeReadLedger
  (_settings, accounts, txs) <- db Db.loadAccountsSnapshot
  -- Reuses the exact same 'buildAccountsStrip' the accounts-strip UI
  -- shows, rather than a second, parallel balance fold: an archived
  -- account sitting at a zero balance is omitted from both, by the
  -- same rule.
  pure (AccountsResponseDto (map toAccountDto (buildAccountsStrip accounts txs)))

-- * Budget

budgetHandler :: YearMonth -> Maybe Text -> AppM MonthlyBudgetDto
budgetHandler ym authHeader = runV1 $ do
  _ <- requireScope authHeader ScopeReadLedger
  snapshot <- db (`Db.loadBudgetPageSnapshot` ym)
  let history = snapshot.history
      mb = budgetFor ym history.budgets
      catIndex = fromListId [(c.id, c) | c <- history.categories]
  pure (toMonthlyBudgetDto ym snapshot.goals catIndex mb)

-- * Transactions

listTransactionsHandler
  :: Maybe Text
  -> Maybe Text
  -> Maybe AccountId
  -> Maybe CategoryId
  -> Maybe Text
  -> Maybe Text
  -> Maybe Int
  -> Maybe Int
  -> AppM TransactionsPageDto
listTransactionsHandler authHeader monthParam accountParam categoryParam statusParam qParam pageParam pageSizeParam = runV1 $ do
  _ <- requireScope authHeader ScopeReadLedger
  ym <- resolveViewedMonth monthParam
  let unscoped =
        (defaultTransactionFilter ym)
          { accountId = accountParam
          , categoryId = categoryParam
          , status = maybe AnyStatus statusFilterFromText statusParam
          , queryText = qParam >>= normalizeQueryText
          , page = fromMaybe 1 pageParam
          , pageSize = fromMaybe 100 pageSizeParam
          }
  -- AUDIT-42: the same month-scope rule @\/transactions@ itself has, so
  -- a @?q=@ without an explicit @?month=@ searches every month.
  flt <-
    either (throwError . jsonError err422 . filterRangeErrorText) pure $
      validateFilterRanges unscoped {monthScope = resolveMonthScope monthParam ym unscoped}
  txs <- db Db.listAllTransactions
  let paged = paginateMatches flt.page flt.pageSize (filter (matchesFilter flt) txs)
  pure
    TransactionsPageDto
      { items = map toTransactionDto paged.items
      , totalMatches = fromIntegral paged.totalMatches
      , page = fromIntegral paged.currentPage
      , totalPages = fromIntegral paged.totalPages
      }

createTransactionHandler :: Maybe Text -> CreateTransactionRequest -> AppM TransactionDto
createTransactionHandler authHeader req = runV1 $ do
  _ <- requireScope authHeader ScopeWriteTransactions
  accId <- requireField (mkPositiveId req.accountId) "Invalid accountId."
  status <- resolveStatus req.status
  _ <- hoistDomainError (validateDayBounds req.date)
  payee <- hoistDomainError (validatePayee req.payee)
  -- Track 9 Step API-2: a blank or whitespace-only key is the same as
  -- no key at all — a plugin that always sends `idempotencyKey: ""`
  -- shouldn't have every one of its requests collide on the same
  -- `ImportHash`.
  let normalizedIdempotencyKey = req.idempotencyKey >>= (\k -> if Text.null (Text.strip k) then Nothing else Just k)
      importHash = ImportHash . ("api:v1:" <>) . sha256Hex . encodeUtf8 <$> normalizedIdempotencyKey
  conn <- askDbConn
  existing <- case importHash of
    Nothing -> pure Nothing
    Just h -> liftIO (Db.getTransactionByImportHash conn accId h)
  case existing of
    Just tx -> pure (toTransactionDto tx)
    Nothing -> createNew conn accId status payee importHash
  where
    resolveStatus Nothing = pure Uncleared
    resolveStatus (Just "uncleared") = pure Uncleared
    resolveStatus (Just "cleared") = pure Cleared
    resolveStatus (Just _) = throwError (jsonError err422 "Invalid status: expected \"uncleared\" or \"cleared\".")

    requireField :: Maybe a -> Text -> V1M a
    requireField mval msg = maybe (throwError (jsonError err422 msg)) pure mval

    toDomainLine l = TransactionLine <$> mkPositiveId l.categoryId <*> pure (cents l.amountCents)

    requireNonZero amountCents
      | amountCents == 0 = throwError (jsonError err422 "amountCents must not be zero.")
      | otherwise = pure (cents amountCents)

    createNew conn accId status payee importHash = case req.kind of
      "inflow" -> do
        amt <- requireNonZero =<< requireField req.amountCents "amountCents is required for an inflow."
        tx <- hoistDomainError =<< liftIO (Db.insertInflow conn accId req.date payee status amt importHash)
        -- Track 9 Step API-3 (§4): strictly after the insert commits.
        let ym = dayToYearMonth req.date
        history <- db (`Db.loadBudgetHistorySnapshot` ym)
        emitWebhookEvent (InflowReceivedEvent req.date accId amt (budgetFor ym history.budgets).readyToAssign)
        pure (toTransactionDto tx)
      "spending" -> do
        linesList <- requireField req.lines "lines is required for a spending transaction."
        mapM_ (requireNonZero . (.amountCents)) linesList
        domainLines <- requireField (traverse toDomainLine linesList) "Invalid categoryId in lines."
        nel <- requireField (nonEmpty domainLines) "A spending transaction needs at least one line."
        tx <- hoistDomainError =<< liftIO (Db.insertSpending conn accId req.date payee status nel importHash)
        -- Track 9 Step API-3 (§4): strictly after the insert commits.
        let ym = dayToYearMonth req.date
            touchedCids = fmap (.categoryId) domainLines
        history <- db (`Db.loadBudgetHistorySnapshot` ym)
        categories <- db Db.listCategories
        let budget = budgetFor ym history.budgets
        mapM_
          ( \(cat, shortfall) ->
              emitWebhookEvent (CategoryOverspentEvent ym cat.id cat.name (negateCents shortfall) budget.readyToAssign)
          )
          (overspentAmong touchedCids categories budget)
        pure (toTransactionDto tx)
      "transfer" -> do
        toAcc <- requireField (req.toAccountId >>= mkPositiveId) "Invalid toAccountId."
        amt <- requireField req.amountCents "amountCents is required for a transfer."
        (fromTx, _toTx) <-
          hoistDomainError
            =<< liftIO (Db.insertTransferWithHashes conn (accId, toAcc) req.date status (cents amt) (importHash, Nothing))
        pure (toTransactionDto fromTx)
      _ -> throwError (jsonError err422 "Invalid kind: expected \"inflow\", \"spending\" or \"transfer\".")

-- * Import sync

importSyncHandler :: Maybe Text -> [ExternalBankTxDto] -> AppM ImportSyncResponse
importSyncHandler authHeader rows = runV1 $ do
  _ <- requireScope authHeader ScopeWriteImport
  -- AUDIT-42: validated up front, before any account's batch commits, so
  -- one bad row rejects the whole request with nothing half-imported.
  validRows <- zipWithM validateRow [1 ..] rows
  accounts <- db Db.listAccounts
  categories <- db Db.listCategories
  rules <- db Db.listPayeeRules
  let activeCats = fromListIdSet [c.id | c <- categories, not (isArchivedCategory c)]
      activeAccts = fromListIdSet [a.id | a <- accounts, not (isArchived a)]
      activeAccounts = filter (not . isArchived) accounts
      resolveOne (dto, payee) = do
        accId <- resolveAccount activeAccounts dto
        rule <- findMatchingRule activeCats activeAccts dto.payee rules
        pure (accId, toRowInput dto payee rule)
      matched = mapMaybe resolveOne validRows
      unmatchedCount = length rows - length matched
      grouped = Map.toList (Map.fromListWith (flip (++)) [(accId, [row]) | (accId, row) <- matched])
  conn <- askDbConn
  outcomes <- mapM (\(accId, rowsForAccount) -> hoistDomainError =<< liftIO (Db.commitImportBatchWithStatus conn Uncleared accId rowsForAccount)) grouped
  -- Track 9 Step API-3 (§4): strictly after each account's own commit —
  -- one event per touched account, carrying that account's own
  -- imported\/skipped counts.
  mapM_
    (\((accId, _), (imported, skipped)) -> emitWebhookEvent (ImportSyncCompletedEvent accId imported skipped))
    (zip grouped outcomes)
  let (importedTotal, skippedTotal) = foldl' (\(i, s) (imp, skip) -> (i + imp, s + skip)) (0 :: Int, 0 :: Int) outcomes
  pure
    ImportSyncResponse
      { imported = fromIntegral importedTotal
      , skippedDuplicates = fromIntegral skippedTotal
      , unmatchedForReview = fromIntegral unmatchedCount
      }
  where
    -- Pairs the row with its trimmed payee, for storage only: the dedup
    -- hash below keeps reading the raw one, so it can't shift under
    -- rows synced before this validation existed.
    validateRow :: Int -> ExternalBankTxDto -> V1M (ExternalBankTxDto, Text)
    validateRow ix dto
      | dto.amountCents == 0 = rejectRow ix "amountCents must not be zero."
      | otherwise =
          either (rejectRow ix . domainErrorText) (\payee -> pure (dto, payee)) $
            validateDayBounds dto.bookingDate *> validatePayee dto.payee

    rejectRow :: Int -> Text -> V1M a
    rejectRow ix msg = throwError (jsonError err422 ("Row " <> Text.pack (show ix) <> ": " <> msg))

    toRowInput dto payee rule =
      CommitRowInput
        { criDay = dto.bookingDate
        , criAmount = cents dto.amountCents
        , criPayee = payee
        , criHash = apiSyncHash dto.bookingDate (cents dto.amountCents) dto.payee (fromMaybe "" dto.remittance) dto.bankRef
        , criAction = toCommitAction rule
        , criSaveRule = False
        }
    toCommitAction rule = case rule.action of
      ActionCategory cid -> CommitCategory cid
      ActionInflow -> CommitInflow
      ActionTransfer aid -> CommitTransfer aid Nothing

-- | Resolves one synced row's target account: an explicit, existing
-- @accountId@ wins; otherwise a normalized IBAN match against the
-- known account list (§3's "match by IBAN, else accountId" rule).
-- 'Nothing' either way counts the row toward @unmatchedForReview@
-- rather than erroring the whole batch — one bank payload can cover
-- several accounts, and one unresolvable row shouldn't block the rest.
-- Track 9 Step API-2: @accounts@ is always the caller's already-filtered
-- active-only list (see 'importSyncHandler'\'s own @activeAccounts@) —
-- a row naming an archived account's id\/IBAN counts as unmatched
-- rather than silently posting into an account the UI no longer shows.
resolveAccount :: [Account] -> ExternalBankTxDto -> Maybe AccountId
resolveAccount accounts dto = case dto.accountId of
  Just raw -> do
    aid <- mkPositiveId raw
    if any ((== aid) . (.id)) accounts then Just aid else Nothing
  Nothing -> do
    rawIban <- dto.iban
    normalized <- normalizeIban rawIban
    acc <- find (\a -> (ibanToText <$> a.iban) == Just normalized) accounts
    pure acc.id

-- * Budget moves

moveMoneyHandler :: YearMonth -> Maybe Text -> MoveMoneyRequest -> AppM AckDto
moveMoneyHandler ym authHeader req = runV1 $ do
  _ <- requireScope authHeader ScopeWriteBudget
  source <- case req.from of
    "rta" -> pure MoveFromReadyToAssign
    other ->
      maybe
        (throwError (jsonError err422 "Invalid \"from\": expected \"rta\" or a positive category id."))
        (pure . MoveFromCategory)
        (parseStrictInt64 1 maxBound other >>= mkPositiveId)
  toCid <- maybe (throwError (jsonError err422 "Invalid toCategoryId.")) pure (mkPositiveId req.toCategoryId)
  amt <-
    either
      (const (throwError (jsonError err422 "amountCents must be positive.")))
      pure
      (mkPositiveCents (cents req.amountCents))
  conn <- askDbConn
  _ <- hoistDomainError =<< liftIO (Db.moveAssignment conn ym source toCid amt)
  pure (AckDto True)

-- * Reports

reportsSummaryHandler :: Maybe Text -> AppM ReportsSummaryDto
reportsSummaryHandler authHeader = runV1 $ do
  _ <- requireScope authHeader ScopeReadLedger
  today <- localToday
  let ym = dayToYearMonth today
      months = reverse (take 12 (iterate prevYearMonth ym))
  (accounts, groups, categories, txs) <- db Db.loadReportsSnapshot
  let netWorth = buildNetWorthSeries accounts months txs
      spendingGroups = buildSpendingBreakdown accounts categories groups ym txs
      cashFlow = buildCashFlowSeries IncludeOpeningBalances accounts months txs
  pure
    ReportsSummaryDto
      { netWorth = map toNetWorthPointDto netWorth
      , cashFlow = map toCashFlowMonthDto cashFlow
      , spendingByCategory = concatMap (map toCategorySpendingDto . (.categories)) spendingGroups
      }

-- * OpenAPI document

-- | @\/api\/v1\/openapi.json@'s own body (§3's "self-documenting"
-- requirement) — a pure top-level value: every response schema comes
-- straight from its DTO's own 'Autodocodec.HasCodec' instance via
-- 'declareNamedSchemaViaCodec', so a future DTO field change can never
-- leave this document stale. No request-body\/parameter schemas are
-- declared (the curated endpoint table in Haddock above is the
-- authoritative reference for those) — keeping this to what a caller
-- actually needs to parse a response, the acceptance criterion this
-- satisfies (§6).
openApiDocument :: OpenApi
openApiDocument =
  mempty
    { _openApiInfo = mempty {_infoTitle = "Bucktracker Plugin API", _infoVersion = "1.0.0"}
    , _openApiPaths = paths
    , _openApiComponents = mempty {_componentsSchemas = definitions}
    }
  where
    ( definitions
      , ( accountsSchema
          , budgetSchema
          , txPageSchema
          , txSchema
          , importSchema
          , ackSchema
          , reportsSchema
          )
      ) =
        runDeclare
          ( (,,,,,,)
              <$> declareNamedSchemaViaCodec (Proxy @AccountsResponseDto)
              <*> declareNamedSchemaViaCodec (Proxy @MonthlyBudgetDto)
              <*> declareNamedSchemaViaCodec (Proxy @TransactionsPageDto)
              <*> declareNamedSchemaViaCodec (Proxy @TransactionDto)
              <*> declareNamedSchemaViaCodec (Proxy @ImportSyncResponse)
              <*> declareNamedSchemaViaCodec (Proxy @AckDto)
              <*> declareNamedSchemaViaCodec (Proxy @ReportsSummaryDto)
          )
          mempty

    paths =
      [ ("/api/v1/accounts", pathGet (jsonOp "List accounts" accountsSchema))
      , ("/api/v1/budget/{month}", pathGet (jsonOp "Monthly budget" budgetSchema))
      ,
        ( "/api/v1/transactions"
        , (pathGet (jsonOp "List transactions" txPageSchema)) {_pathItemPost = Just (jsonOp "Create transaction" txSchema)}
        )
      , ("/api/v1/import/sync", pathPost (jsonOp "Bank auto-sync import" importSchema))
      , ("/api/v1/budget/{month}/move", pathPost (jsonOp "Move money" ackSchema))
      , ("/api/v1/reports/summary", pathGet (jsonOp "Reports summary" reportsSchema))
      ]

    pathGet op = mempty {_pathItemGet = Just op}
    pathPost op = mempty {_pathItemPost = Just op}

    jsonOp summary namedSchema =
      mempty
        { _operationSummary = Just summary
        , _operationResponses =
            mempty
              { _responsesResponses =
                  [
                    ( 200
                    , Inline
                        ( mempty
                            { _responseDescription = "OK"
                            , _responseContent =
                                [("application" // "json", mempty {_mediaTypeObjectSchema = Just (Inline (_namedSchemaSchema namedSchema))})]
                            }
                        )
                    )
                  ]
              }
        }

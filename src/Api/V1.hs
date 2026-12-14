{-# LANGUAGE DuplicateRecordFields #-}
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
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import qualified Data.List.NonEmpty as NonEmpty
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
import Data.Text.Encoding (encodeUtf8)
import Network.HTTP.Media ((//))
import Servant (Capture, Get, Header, JSON, Post, QueryParam, ReqBody, ServerT, err422, (:<|>) (..), (:>))

import Api.Auth.Token (V1M, hoistDomainError, jsonError, requireScope, runV1)
import Api.Monad (AppM, askDbConn, db, localToday, resolveViewedMonth)
import Api.V1.Dto
import qualified Db.Account as Db
import qualified Db.Assignment as Db
import qualified Db.Budget as Db
import qualified Db.Category as Db
import qualified Db.Import as Db
import qualified Db.PayeeRule as Db
import qualified Db.Transaction as Db
import Domain.Account (Account, AccountStripItem (..), buildAccountsStrip, isArchived, normalizeIban)
import Domain.ApiToken (TokenScope (..))
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), MoveSource (MoveFromCategory, MoveFromReadyToAssign), available, budgetFor)
import Domain.Category (isArchivedCategory)
import Domain.Goal (CategoryGoal, goalKind, goalKindToText, goalTarget, goalTargetMonth, goalUnderfunded)
import Domain.Id (AccountId, CategoryId, IdKey (idKeyInt64), fromListId, fromListIdSet, lookupId, mkPositiveId)
import Domain.Import (CommitAction (CommitCategory, CommitInflow, CommitTransfer), CommitRowInput (..), apiSyncHash, sha256Hex)
import Domain.Import.Rules (PayeeRuleAction (ActionCategory, ActionInflow, ActionTransfer), findMatchingRule)
import Domain.Parse (parseStrictInt64)
import Domain.Percentage (basisPointsValue)
import Domain.Report
  ( CashFlowMonth (..)
  , CategorySpending (..)
  , GroupSpending (..)
  , NetWorthPoint (..)
  , OpeningBalancePolicy (IncludeOpeningBalances)
  , buildCashFlowSeries
  , buildNetWorthSeries
  , buildSpendingBreakdown
  )
import Domain.Transaction (Categorization (Categorized, Inflow, TransferLeg), Transaction, TransactionLine (..), transactionAmount)
import Domain.Transaction.Filter (FilteredPage (..), StatusFilter (AnyStatus), TransactionFilter (..), defaultTransactionFilter, matchesFilter, paginateMatches, statusFilterFromText)
import Domain.Types
  ( ImportHash (ImportHash)
  , TransactionStatus (Cleared, Uncleared)
  , YearMonth
  , accountTypeToText
  , cents
  , centsValue
  , dayToYearMonth
  , ibanToText
  , mkPositiveCents
  , positiveCentsToCents
  , prevYearMonth
  , transactionStatusToText
  , yearMonthToText
  )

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

toAccountDto :: AccountStripItem -> AccountDto
toAccountDto item =
  AccountDto
    { id = idKeyInt64 item.account.id
    , name = item.account.name
    , accountType = accountTypeToText item.account.accountType
    , balanceCents = centsValue item.balance
    , clearedCents = centsValue item.clearedBalance
    , unclearedCount = fromIntegral item.unclearedCount
    , lastReconciledAt = item.account.lastReconciledAt
    , archived = isArchived item.account
    }

-- * Budget

budgetHandler :: YearMonth -> Maybe Text -> AppM MonthlyBudgetDto
budgetHandler ym authHeader = runV1 $ do
  _ <- requireScope authHeader ScopeReadLedger
  snapshot <- db (`Db.loadBudgetPageSnapshot` ym)
  let history = snapshot.history
      mb = budgetFor ym history.budgets
      catIndex = fromListId [(c.id, c) | c <- history.categories]
      toCatDto cm = do
        cat <- lookupId cm.categoryId catIndex
        pure
          CategoryBudgetDto
            { categoryId = idKeyInt64 cm.categoryId
            , categoryName = cat.name
            , groupId = idKeyInt64 cat.groupId
            , carriedInCents = centsValue cm.carriedIn
            , assignedCents = centsValue cm.assigned
            , activityCents = centsValue cm.activity
            , availableCents = centsValue (available cm)
            , goal = toGoalDto ym snapshot.goals cm
            }
  pure
    MonthlyBudgetDto
      { month = yearMonthToText ym
      , readyToAssignCents = centsValue mb.readyToAssign
      , categories = mapMaybe toCatDto mb.categoryMonths
      }

toGoalDto :: YearMonth -> Map.Map CategoryId CategoryGoal -> CategoryMonth -> Maybe GoalDto
toGoalDto ym goals cm = do
  goal <- Map.lookup cm.categoryId goals
  pure
    GoalDto
      { kind = goalKindToText (goalKind goal)
      , targetCents = centsValue (positiveCentsToCents (goalTarget goal))
      , targetMonth = yearMonthToText <$> goalTargetMonth goal
      , underfundedCents = centsValue (goalUnderfunded ym cm goal)
      }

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
  txs <- db Db.listAllTransactions
  let flt =
        (defaultTransactionFilter ym)
          { accountId = accountParam
          , categoryId = categoryParam
          , status = maybe AnyStatus statusFilterFromText statusParam
          , queryText = qParam
          , page = fromMaybe 1 pageParam
          , pageSize = fromMaybe 100 pageSizeParam
          }
      paged = paginateMatches flt.page flt.pageSize (filter (matchesFilter flt) txs)
  pure
    TransactionsPageDto
      { items = map toTransactionDto paged.items
      , totalMatches = fromIntegral paged.totalMatches
      , page = fromIntegral paged.currentPage
      , totalPages = fromIntegral paged.totalPages
      }

toTransactionDto :: Transaction -> TransactionDto
toTransactionDto tx =
  TransactionDto
    { id = idKeyInt64 tx.id
    , accountId = idKeyInt64 tx.accountId
    , date = tx.date
    , payee = tx.payee
    , status = transactionStatusToText tx.status
    , kind = kindText
    , amountCents = centsValue (transactionAmount tx)
    , lines = linesDto
    , transferAccountId = transferAcc
    }
  where
    (kindText, linesDto, transferAcc) = case tx.categorization of
      Categorized ls -> ("spending", [TransactionLineDto (idKeyInt64 l.categoryId) (centsValue l.amount) | l <- NonEmpty.toList ls], Nothing)
      Inflow _ -> ("inflow", [], Nothing)
      TransferLeg _ otherAcc _ -> ("transfer", [], Just (idKeyInt64 otherAcc))

createTransactionHandler :: Maybe Text -> CreateTransactionRequest -> AppM TransactionDto
createTransactionHandler authHeader req = runV1 $ do
  _ <- requireScope authHeader ScopeWriteTransactions
  accId <- requireField (mkPositiveId req.accountId) "Invalid accountId."
  status <- resolveStatus req.status
  let importHash = ImportHash . ("api:v1:" <>) . sha256Hex . encodeUtf8 <$> req.idempotencyKey
  conn <- askDbConn
  existing <- case importHash of
    Nothing -> pure Nothing
    Just h -> liftIO (Db.getTransactionByImportHash conn accId h)
  case existing of
    Just tx -> pure (toTransactionDto tx)
    Nothing -> createNew conn accId status importHash
  where
    resolveStatus Nothing = pure Uncleared
    resolveStatus (Just "uncleared") = pure Uncleared
    resolveStatus (Just "cleared") = pure Cleared
    resolveStatus (Just _) = throwError (jsonError err422 "Invalid status: expected \"uncleared\" or \"cleared\".")

    requireField :: Maybe a -> Text -> V1M a
    requireField mval msg = maybe (throwError (jsonError err422 msg)) pure mval

    toDomainLine l = TransactionLine <$> mkPositiveId l.categoryId <*> pure (cents l.amountCents)

    createNew conn accId status importHash = case req.kind of
      "inflow" -> do
        amt <- requireField req.amountCents "amountCents is required for an inflow."
        tx <- hoistDomainError =<< liftIO (Db.insertInflow conn accId req.date req.payee status (cents amt) importHash)
        pure (toTransactionDto tx)
      "spending" -> do
        linesList <- requireField req.lines "lines is required for a spending transaction."
        domainLines <- requireField (traverse toDomainLine linesList) "Invalid categoryId in lines."
        nel <- requireField (nonEmpty domainLines) "A spending transaction needs at least one line."
        tx <- hoistDomainError =<< liftIO (Db.insertSpending conn accId req.date req.payee status nel importHash)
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
  accounts <- db Db.listAccounts
  categories <- db Db.listCategories
  rules <- db Db.listPayeeRules
  let activeCats = fromListIdSet [c.id | c <- categories, not (isArchivedCategory c)]
      activeAccts = fromListIdSet [a.id | a <- accounts, not (isArchived a)]
      resolveOne dto = do
        accId <- resolveAccount accounts dto
        rule <- findMatchingRule activeCats activeAccts dto.payee rules
        pure (accId, toRowInput dto rule)
      matched = mapMaybe resolveOne rows
      unmatchedCount = length rows - length matched
      grouped = Map.toList (Map.fromListWith (flip (++)) [(accId, [row]) | (accId, row) <- matched])
  conn <- askDbConn
  outcomes <- mapM (\(accId, rowsForAccount) -> hoistDomainError =<< liftIO (Db.commitImportBatchWithStatus conn Uncleared accId rowsForAccount)) grouped
  let (importedTotal, skippedTotal) = foldl' (\(i, s) (imp, skip) -> (i + imp, s + skip)) (0 :: Int, 0 :: Int) outcomes
  pure
    ImportSyncResponse
      { imported = fromIntegral importedTotal
      , skippedDuplicates = fromIntegral skippedTotal
      , unmatchedForReview = fromIntegral unmatchedCount
      }
  where
    toRowInput dto rule =
      CommitRowInput
        { criDay = dto.bookingDate
        , criAmount = cents dto.amountCents
        , criPayee = dto.payee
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

toNetWorthPointDto :: NetWorthPoint -> NetWorthPointDto
toNetWorthPointDto p =
  NetWorthPointDto
    { month = yearMonthToText p.month
    , netWorthCents = centsValue p.netWorth
    , totalAssetsCents = centsValue p.totalAssets
    , totalDebtsCents = centsValue p.totalDebts
    }

toCashFlowMonthDto :: CashFlowMonth -> CashFlowMonthDto
toCashFlowMonthDto m =
  CashFlowMonthDto
    { month = yearMonthToText m.month
    , inflowsCents = centsValue m.inflows
    , netCategorizedCents = centsValue m.netCategorized
    , netCashFlowCents = centsValue m.netCashFlow
    , savingsRateBp = basisPointsValue <$> m.savingsRateBp
    }

toCategorySpendingDto :: CategorySpending -> CategorySpendingDto
toCategorySpendingDto c =
  CategorySpendingDto
    { categoryId = idKeyInt64 c.categoryId
    , netSpentCents = centsValue c.netSpent
    , shareBp = basisPointsValue c.shareBp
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

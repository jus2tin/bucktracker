-- | @bucktracker-exe --mcp@ (Track 9 Step API-4,
-- @docs\/phases\/track-api-json-plugins-spec.md@ §5): a local, zero-
-- cloud-leakage MCP (Model Context Protocol) server, newline-delimited
-- JSON-RPC 2.0 over @stdin@\/@stdout@. 'runMcpStdio' is the real
-- @stdin@\/@stdout@ loop; 'handleRpcLine' is its pure-ish, directly
-- testable core (one already-decoded line in, at most one encoded
-- response line out — 'Nothing' for a JSON-RPC notification, which by
-- spec gets no response at all).
--
-- Every read tool reuses the exact same "Db.*"\/"Domain.*" reads and
-- "Api.V1.Dto" conversions the HTML\/HTMX pages and @\/api\/v1\/*@
-- already use (never a second, parallel query) — see each tool's own
-- Haddock below. Every write tool is gated by 'McpWriteMode': under
-- 'Cli.McpReadOnly' (the default) only the four read tools are even
-- visible in @toolSpecsFor@, so a write tool call there fails the same
-- way an unknown tool name does (@-32602@), never silently.
module Api.Mcp
  ( handleRpcLine
  , runMcpStdio
  ) where

import Control.Exception.Safe (tryAny)
import Control.Monad (unless)
import Data.Aeson (Value, object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isSpace)
import Data.Either (fromRight)
import Data.Int (Int64)
import Data.List (find, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (Day, getZonedTime, localDay, toGregorian, zonedTimeToLocalTime)
import System.IO (hFlush, isEOF, stdin, stdout)

import Api.Error (domainErrorText, filterRangeErrorText, moveSourceErrorText)
import Api.V1.Dto
  ( ReportsSummaryDto (..)
  , toCashFlowMonthDto
  , toCategorySpendingDto
  , toMonthlyBudgetDto
  , toNetWorthPointDto
  , toTransactionDto
  , toTransactionsPageDto
  )
import App.LedgerService (LedgerEnv (..), SpendingOutcome (..))
import qualified App.LedgerService as LedgerService
import Cli (McpWriteMode (..))
import Control.Monad.Except (ExceptT, runExceptT)
import qualified Db.Budget as Db
import qualified Db.Forecast as Db
import qualified Db.PayeeRule as Db
import Db.Handle (DbPool, withDbConn)
import Domain.Account (Account, isArchived, isOnBudget)
import Domain.Budget (CategoryMonth (..), MonthlyBudget (..), MoveSource, available, budgetFor, parseMoveSourceOrId)
import Domain.Error (DomainError)
import Domain.Goal (goalUnderfunded)
import Domain.Id (IdKey (idKeyInt64), fromListId, lookupId, mkPositiveId, unsafeSyntheticId)
import Domain.Import.Rules
  ( PayeeRule
  , PayeeRuleAction (ActionCategory)
  , PayeeRuleDraft (..)
  , payeeMatchModeFromText
  , payeeMatchModeToText
  )
import Domain.Parse (parseIsoDashedDate)
import Domain.Projection
  ( ForecastAction (PlannedInflow)
  , ForecastCadence (ForecastMonthly)
  , ForecastEventDraft (..)
  , ForecastHorizon (MonthlyRunway)
  , ForecastScenario (..)
  , ProjectedMonth (..)
  , ProjectedWorld (..)
  , mkForecastEvent
  )
import Domain.Report (GroupSpending (..), OpeningBalancePolicy (IncludeOpeningBalances), buildCashFlowSeries, buildNetWorthSeries, buildSpendingBreakdown)
import Domain.Transaction (TransactionLine (..))
import Domain.Transaction.Filter
  ( StatusFilter (AnyStatus)
  , TransactionFilter (..)
  , defaultTransactionFilter
  , normalizeQueryText
  , statusFilterFromText
  )
import Domain.Types
  ( AccountId
  , CategoryId
  , PositiveCents
  , TransactionStatus (Uncleared)
  , YearMonth
  , cents
  , centsValue
  , dayToYearMonth
  , mkDayOfMonth
  , mkPositiveCents
  , negateCents
  , parseYearMonth
  , positiveCentsToCents
  , prevYearMonth
  , yearMonthToText
  , zeroCents
  )
import Domain.Validation (validatePayee)
import Infra.Webhook (WebhookDispatcher)

-- * Request parsing / response encoding

jsonRpcVersion :: Text
jsonRpcVersion = "2.0"

encodeResult :: Value -> Value -> LBS.ByteString
encodeResult rid result = Aeson.encode (object ["jsonrpc" .= jsonRpcVersion, "id" .= rid, "result" .= result])

encodeError :: Value -> Int -> Text -> LBS.ByteString
encodeError rid code message =
  Aeson.encode (object ["jsonrpc" .= jsonRpcVersion, "id" .= rid, "error" .= object ["code" .= code, "message" .= message]])

-- | 'Nothing' iff @obj@ carries no @"id"@ member at all (a JSON-RPC
-- notification, per spec never answered) — a response is only ever
-- withheld for that reason, never because of how the request turned
-- out.
respondIf :: Bool -> LBS.ByteString -> Maybe LBS.ByteString
respondIf hasId payload = if hasId then Just payload else Nothing

-- | The whole testable core (module header): decodes one already-read
-- line, dispatches it, and encodes at most one response line — never
-- throws, every failure mode (malformed JSON, an unknown method, an
-- unknown\/disallowed tool) is folded into an ordinary JSON-RPC error
-- response instead.
handleRpcLine :: McpWriteMode -> WebhookDispatcher -> DbPool -> BS.ByteString -> IO (Maybe LBS.ByteString)
handleRpcLine writeMode dispatcher pool line
  | BSC.all isSpace line = pure Nothing
  | otherwise = case Aeson.eitherDecodeStrict line of
      Left _ -> pure (Just (encodeError Aeson.Null (-32700) "Parse error"))
      Right (Aeson.Object obj) -> dispatchRequest writeMode McpEnv {pool, dispatcher} obj
      Right _ -> pure (Just (encodeError Aeson.Null (-32600) "Invalid Request"))

dispatchRequest :: McpWriteMode -> McpEnv -> Aeson.Object -> IO (Maybe LBS.ByteString)
dispatchRequest writeMode env obj = dispatchMethod writeMode env hasId ridValue methodM paramsObj
  where
    hasId = KeyMap.member "id" obj
    ridValue = fromMaybe Aeson.Null (KeyMap.lookup "id" obj)
    methodM = case KeyMap.lookup "method" obj of
      Just (Aeson.String t) -> Just t
      _ -> Nothing
    paramsObj = case KeyMap.lookup "params" obj of
      Just (Aeson.Object p) -> p
      _ -> KeyMap.empty

-- | The MCP lifecycle methods (module header §5), plus @tools\/list@\/
-- @tools\/call@ — every other method name, and a request with no
-- @"method"@ string at all, is @-32601@.
dispatchMethod :: McpWriteMode -> McpEnv -> Bool -> Value -> Maybe Text -> Aeson.Object -> IO (Maybe LBS.ByteString)
dispatchMethod _ _ hasId rid (Just "initialize") _ =
  pure (respondIf hasId (encodeResult rid initializeResult))
dispatchMethod _ _ _ _ (Just "notifications/initialized") _ =
  pure Nothing
dispatchMethod _ _ hasId rid (Just "ping") _ =
  pure (respondIf hasId (encodeResult rid (object [])))
dispatchMethod writeMode _ hasId rid (Just "tools/list") _ =
  pure (respondIf hasId (encodeResult rid (object ["tools" .= map toolSpecSummary (toolSpecsFor writeMode)])))
dispatchMethod writeMode env hasId rid (Just "tools/call") paramsObj = do
  -- AUDIT-42: 'runMcpStdio' is one process-long loop, so an exception a
  -- tool didn't see coming (an @SQLError@, an 'IOException', ...) must
  -- fail this one request, never the whole session. The message stays
  -- generic: exception text can quote SQL and bind values.
  attempted <- tryAny (dispatchToolCall writeMode env paramsObj)
  let outcome = fromRight (Left (-32603, "Internal error")) attempted
  pure (respondIf hasId (either (uncurry (encodeError rid)) (encodeResult rid) outcome))
dispatchMethod _ _ hasId rid _ _ =
  pure (respondIf hasId (encodeError rid (-32601) "Method not found"))

initializeResult :: Value
initializeResult =
  object
    [ "protocolVersion" .= ("2024-11-05" :: Text)
    , "capabilities" .= object ["tools" .= object []]
    , "serverInfo" .= object ["name" .= ("bucktracker" :: Text), "version" .= ("0.1.0.0" :: Text)]
    ]

-- | @params.name@ against @toolSpecsFor@, so a write tool's name is
-- simply absent (and therefore @-32602@, same as a genuinely unknown
-- name) under 'McpReadOnly' — never a second, separate "write tool
-- under read-only" error path to keep in sync with @toolSpecsFor@.
dispatchToolCall :: McpWriteMode -> McpEnv -> Aeson.Object -> IO (Either (Int, Text) Value)
dispatchToolCall writeMode env paramsObj = case nameM of
  Nothing -> pure (Left (-32602, "Missing or invalid tool name."))
  Just name -> case find (\spec -> spec.toolName == name) (toolSpecsFor writeMode) of
    Nothing -> pure (Left (-32602, "Unknown tool: " <> name))
    Just spec -> Right . toolOutcomeResult <$> spec.toolHandler argsObj env
  where
    nameM = argText "name" paramsObj
    argsObj = case KeyMap.lookup "arguments" paramsObj of
      Just (Aeson.Object a) -> a
      _ -> KeyMap.empty

toolOutcomeResult :: ToolOutcome -> Value
toolOutcomeResult (ToolOk value) = object ["content" .= [textContent (jsonText value)], "isError" .= False]
toolOutcomeResult (ToolDomainError msg) = object ["content" .= [textContent msg], "isError" .= True]

textContent :: Text -> Value
textContent t = object ["type" .= ("text" :: Text), "text" .= t]

jsonText :: Value -> Text
jsonText = decodeUtf8 . LBS.toStrict . Aeson.encode

-- * Tool table

-- | What one tool call resolves to: 'ToolOk' for a genuine success
-- (@isError: false@), 'ToolDomainError' for a validation\/domain
-- failure the caller can act on (@isError: true@, but still an
-- ordinary JSON-RPC *result*, never a JSON-RPC error — those are
-- reserved for the protocol-level failures 'dispatchToolCall'\/
-- 'dispatchMethod' handle).
data ToolOutcome = ToolOk Value | ToolDomainError Text

-- | What a tool call runs against. A connection is checked out per call,
-- never held while the session waits for its next request.
data McpEnv = McpEnv
  { pool       :: DbPool
  , dispatcher :: WebhookDispatcher
  }

data ToolSpec = ToolSpec
  { toolName :: Text
  , toolDescription :: Text
  , toolInputSchema :: Value
  , toolHandler :: Aeson.Object -> McpEnv -> IO ToolOutcome
  }

toolSpecSummary :: ToolSpec -> Value
toolSpecSummary spec = object ["name" .= spec.toolName, "description" .= spec.toolDescription, "inputSchema" .= spec.toolInputSchema]

-- | Always visible, zero mutation (module header).
readToolSpecs :: [ToolSpec]
readToolSpecs =
  [ ToolSpec
      "get_budget_snapshot"
      "Monthly budget snapshot: every category's envelope balance, Ready to Assign, overspent categories and underfunded goals."
      (object ["type" .= ("object" :: Text), "properties" .= object ["month" .= stringSchema "YYYY-MM, defaults to the current local month."]])
      toolGetBudgetSnapshot
  , ToolSpec
      "query_transactions"
      "Searches/filters the transaction register."
      ( object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "month" .= stringSchema "YYYY-MM. When omitted: every month if payeeQuery, minCents or maxCents is given, else the current local month."
                , "accountId" .= intSchema "Restrict to one account."
                , "categoryId" .= intSchema "Restrict to transactions with a line against this category."
                , "status" .= enumSchema ["uncleared", "cleared", "reconciled"] "Restrict to one status; omit for any."
                , "payeeQuery" .= stringSchema "Case-insensitive substring match on payee."
                , "minCents" .= intSchema "Inclusive lower bound on the transaction's absolute amount."
                , "maxCents" .= intSchema "Inclusive upper bound on the transaction's absolute amount."
                , "page" .= intSchema "1-indexed page number; defaults to 1."
                ]
          ]
      )
      toolQueryTransactions
  , ToolSpec
      "get_spending_trends"
      "Net worth, cash flow and category spending trends across the trailing months."
      (object ["type" .= ("object" :: Text), "properties" .= object ["monthsBack" .= intSchema "1-60, defaults to 6."]])
      toolGetSpendingTrends
  , ToolSpec
      "simulate_forecast"
      "Projects account balances and the budget forward from the real ledger, optionally with extra monthly savings -- a read-only what-if, never a ledger write."
      ( object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "horizonMonths" .= intSchema "1-240, defaults to 12."
                , "extraMonthlySavingsCents" .= intSchema "An extra monthly inflow into the first active on-budget account; defaults to 0."
                ]
          ]
      )
      toolSimulateForecast
  ]

-- | Only visible under 'McpAllowWrites' (module header).
writeToolSpecs :: [ToolSpec]
writeToolSpecs =
  [ ToolSpec
      "record_quick_expense"
      "Records a single-line spending transaction, always Uncleared, so it surfaces in the \"N uncleared\" triage pill for human review."
      ( requiredObjectSchema
          ["accountId", "date", "payee", "categoryId", "amountCents"]
          [ "accountId" .= intSchema "Which account the expense posts to."
          , "date" .= stringSchema "YYYY-MM-DD."
          , "payee" .= stringSchema "Free-form payee text."
          , "categoryId" .= intSchema "Which category the expense is charged against."
          , "amountCents" .= intSchema "A positive amount (the expense's magnitude, not pre-negated)."
          ]
      )
      toolRecordQuickExpense
  , ToolSpec
      "propose_payee_categorization_rule"
      "Creates a payee auto-categorization rule (\"when the payee contains/is/starts with <pattern>, pre-select this category\")."
      ( requiredObjectSchema
          ["pattern", "matchMode", "categoryId"]
          [ "pattern" .= stringSchema "The payee pattern to match against."
          , "matchMode" .= enumSchema ["contains", "exact", "prefix"] "How 'pattern' is compared."
          , "categoryId" .= intSchema "Which category a match pre-selects."
          ]
      )
      toolProposePayeeRule
  , ToolSpec
      "cover_overspent_envelope"
      "Moves money from Ready to Assign (or another category) into an overspent category's current-month assignment, atomically."
      ( requiredObjectSchema
          ["month", "from", "toCategoryId", "amountCents"]
          [ "month" .= stringSchema "YYYY-MM."
          , "from" .= stringSchema "Where the money comes from: \"rta\" (Ready to Assign) or \"category:<id>\". A bare category id is accepted too."
          , "toCategoryId" .= intSchema "The overspent category to cover."
          , "amountCents" .= intSchema "A positive amount to move."
          ]
      )
      toolCoverOverspent
  ]

toolSpecsFor :: McpWriteMode -> [ToolSpec]
toolSpecsFor McpReadOnly = readToolSpecs
toolSpecsFor McpAllowWrites = readToolSpecs ++ writeToolSpecs

stringSchema :: Text -> Value
stringSchema desc = object ["type" .= ("string" :: Text), "description" .= desc]

intSchema :: Text -> Value
intSchema desc = object ["type" .= ("integer" :: Text), "description" .= desc]

enumSchema :: [Text] -> Text -> Value
enumSchema values desc = object ["type" .= ("string" :: Text), "enum" .= values, "description" .= desc]

requiredObjectSchema :: [Text] -> [(Key, Value)] -> Value
requiredObjectSchema required properties =
  object ["type" .= ("object" :: Text), "required" .= required, "properties" .= object properties]

-- * Argument helpers

argText :: Key -> Aeson.Object -> Maybe Text
argText k = parseMaybe (Aeson..: k)

argInt :: Key -> Aeson.Object -> Maybe Int
argInt k = parseMaybe (Aeson..: k)

argInt64 :: Key -> Aeson.Object -> Maybe Int64
argInt64 k = parseMaybe (Aeson..: k)

clampInt :: Int -> Int -> Int -> Int
clampInt lo hi n = max lo (min hi n)

localToday :: IO Day
localToday = localDay . zonedTimeToLocalTime <$> getZonedTime

-- | @args.month@ if present and valid, else today's local month —
-- mirrors 'Api.Monad.resolveViewedMonth'’s own "never error on a
-- missing/bad month" leniency.
resolveMonthArg :: Aeson.Object -> IO YearMonth
resolveMonthArg args = case argText "month" args >>= parseYearMonth of
  Just ym -> pure ym
  Nothing -> dayToYearMonth <$> localToday

-- * Read tools

-- | Reuses 'Db.Budget.loadBudgetPageSnapshot' and 'toMonthlyBudgetDto'
-- (the exact same read \/budget's own @Accept: application\/json@ and
-- @\/api\/v1\/budget\/:month@ already serve), plus every category whose
-- 'Domain.Budget.available' balance is negative (overspent) and every goal-carrying
-- category 'goalUnderfunded' by more than zero.
toolGetBudgetSnapshot :: Aeson.Object -> McpEnv -> IO ToolOutcome
toolGetBudgetSnapshot args env = do
  ym <- resolveMonthArg args
  snap <- withDbConn env.pool (`Db.loadBudgetPageSnapshot` ym)
  let history = snap.history
      catIndex = fromListId [(c.id, c) | c <- history.categories]
      mb = budgetFor ym history.budgets
      dto = toMonthlyBudgetDto ym snap.goals catIndex mb
      overspent =
        [ object ["categoryId" .= idKeyInt64 cm.categoryId, "categoryName" .= cat.name, "availableCents" .= centsValue (available cm)]
        | cm <- mb.categoryMonths
        , available cm < zeroCents
        , Just cat <- [lookupId cm.categoryId catIndex]
        ]
      underfunded =
        [ object ["categoryId" .= idKeyInt64 cm.categoryId, "categoryName" .= cat.name, "underfundedCents" .= centsValue underfundedAmt]
        | cm <- mb.categoryMonths
        , Just cat <- [lookupId cm.categoryId catIndex]
        , Just goal <- [Map.lookup cm.categoryId snap.goals]
        , let underfundedAmt = goalUnderfunded ym cm goal
        , underfundedAmt > zeroCents
        ]
  pure (ToolOk (object ["budget" .= dto, "overspentCategories" .= overspent, "underfundedGoals" .= underfunded]))

-- | The same 'LedgerService.queryRegister' @\/api\/v1\/transactions@
-- runs, including its month-scope rule and range check (AUDIT-42).
toolQueryTransactions :: Aeson.Object -> McpEnv -> IO ToolOutcome
toolQueryTransactions args env = do
  ym <- resolveMonthArg args
  let unscoped =
        (defaultTransactionFilter ym)
          { accountId = argInt64 "accountId" args >>= mkPositiveId
          , categoryId = argInt64 "categoryId" args >>= mkPositiveId
          , status = maybe AnyStatus statusFilterFromText (argText "status" args)
          , queryText = argText "payeeQuery" args >>= normalizeQueryText
          , minCents = cents <$> argInt64 "minCents" args
          , maxCents = cents <$> argInt64 "maxCents" args
          , page = fromMaybe 1 (argInt "page" args)
          }
  result <- withDbConn env.pool (\conn -> LedgerService.queryRegister conn (argText "month" args) ym unscoped)
  pure (either (ToolDomainError . filterRangeErrorText) (ToolOk . toJSON . toTransactionsPageDto) result)

-- | Reuses 'Db.Budget.loadReportsSnapshot' and every
-- 'Domain.Report' builder @\/api\/v1\/reports\/summary@ already calls,
-- over the caller's own @monthsBack@ window instead of a fixed 12.
toolGetSpendingTrends :: Aeson.Object -> McpEnv -> IO ToolOutcome
toolGetSpendingTrends args env = do
  today <- localToday
  let monthsBack = clampInt 1 60 (fromMaybe 6 (argInt "monthsBack" args))
      ym = dayToYearMonth today
      months = reverse (take monthsBack (iterate prevYearMonth ym))
  (accounts, groups, categories, txs) <- withDbConn env.pool Db.loadReportsSnapshot
  let netWorth = buildNetWorthSeries accounts months txs
      spendingGroups = buildSpendingBreakdown accounts categories groups ym txs
      cashFlow = buildCashFlowSeries IncludeOpeningBalances accounts months txs
  pure
    ( ToolOk
        ( toJSON
            ReportsSummaryDto
              { netWorth = map toNetWorthPointDto netWorth
              , cashFlow = map toCashFlowMonthDto cashFlow
              , spendingByCategory = concatMap (map toCategorySpendingDto . (.categories)) spendingGroups
              }
        )
    )

-- | Reads 'Db.Forecast.loadForecastSnapshot' (a plain read, never
-- 'Db.Forecast.ensureBaselineScenario' -- this never writes a Baseline
-- scenario into SQLite just to answer a what-if) and runs
-- 'LedgerService.simulateForecastWithSettings' over an ad-hoc, never-persisted
-- 'ForecastScenario' built fresh for this one call by
-- 'buildAdHocScenario' -- entirely in memory, zero mutation either way.
toolSimulateForecast :: Aeson.Object -> McpEnv -> IO ToolOutcome
toolSimulateForecast args env = do
  today <- localToday
  let horizon = MonthlyRunway (clampInt 1 240 (fromMaybe 12 (argInt "horizonMonths" args)))
      extraCents = fromMaybe 0 (argInt64 "extraMonthlySavingsCents" args)
  snap <- withDbConn env.pool (`Db.loadForecastSnapshot` dayToYearMonth today)
  case buildAdHocScenario today extraCents snap.accounts of
    Left msg -> pure (ToolDomainError msg)
    Right scenario ->
      pure (ToolOk (projectedWorldJson (LedgerService.simulateForecastWithSettings today horizon snap scenario)))

-- | A scenario that exists only for this one call -- 'Domain.Id.ScenarioId' @0@
-- and 'Domain.Id.ForecastEventId' @0@ are synthetic, never written or looked up
-- against storage (mirrors how 'Domain.Projection.syntheticBudgetTxs'
-- already fabricates negative, never-persisted 'Domain.Types.TransactionId's
-- for the same reason). With no @extraMonthlySavingsCents@ (zero or
-- omitted) this is just the real ledger projected forward,
-- byte-identical to passing an empty-events Baseline; a negative value
-- is rejected as a domain error (AUDIT-46 item 4) rather than silently
-- treated as zero. With a positive one, it's modeled as a genuine
-- monthly 'PlannedInflow' event into the first active on-budget account
-- found (lowest id, deterministic) -- also rejected as a domain error
-- when no such account exists, since there would then be nowhere for
-- the extra savings to land.
buildAdHocScenario :: Day -> Int64 -> [Account] -> Either Text ForecastScenario
buildAdHocScenario today extraCents accounts
  | extraCents < 0 = Left "extraMonthlySavingsCents must not be negative."
  | extraCents == 0 = Right baseScenario
  | otherwise = case targetAccount of
      Nothing -> Left "No active on-budget account available to model extraMonthlySavingsCents."
      Just acc -> do
        dom <- first (const "Invalid day of month.") (mkDayOfMonth dayOfMonth)
        ev <-
          first (const "extraMonthlySavingsCents must be a positive amount.") $
            mkForecastEvent
              (unsafeSyntheticId 0)
              (unsafeSyntheticId 0)
              acc
              Nothing
              ForecastEventDraft
                { name = "MCP: extra monthly savings"
                , action = PlannedInflow
                , amount = cents extraCents
                , cadence = ForecastMonthly
                , startDate = today
                , endDate = Nothing
                , expectedDay = dom
                }
        Right baseScenario {events = [ev]}
  where
    baseScenario =
      ForecastScenario
        { id = unsafeSyntheticId 0
        , name = "MCP ad-hoc scenario"
        , isBaseline = True
        , excludeDiscretionary = False
        , events = []
        , ruleOverrides = Map.empty
        , accountRates = Map.empty
        , archivedAt = Nothing
        }
    targetAccount = listToMaybe (sortOn (idKeyInt64 . (.id)) [a | a <- accounts, isOnBudget a, not (isArchived a)])
    (_, _, dayOfMonth) = toGregorian today

projectedWorldJson :: ProjectedWorld -> Value
projectedWorldJson w =
  object
    [ "startMonth" .= yearMonthToText w.startMonth
    , "endNetWorthCents" .= centsValue w.endNetWorth
    , "overdraftMonths" .= w.overdraftMonths
    , "categoryShortfalls" .= w.categoryShortfalls
    , "emergencyRunwayTenths" .= w.emergencyRunwayTenths
    , "lowestAccountBalanceCents" .= (centsValue . (\(_, _, c) -> c) <$> w.lowestAccountBalance)
    , "months" .= map projectedMonthJson w.months
    ]

projectedMonthJson :: ProjectedMonth -> Value
projectedMonthJson m =
  object
    [ "month" .= yearMonthToText m.month
    , "netWorthCents" .= centsValue m.netWorth
    , "onBudgetCashCents" .= centsValue m.onBudgetCash
    , "trackingAssetsCents" .= centsValue m.trackingAssets
    , "trackingDebtsCents" .= centsValue m.trackingDebts
    , "interestEarnedCents" .= centsValue m.interestEarned
    , "overdraftAccountCount" .= length m.overdraftAccounts
    , "shortfallCategoryCount" .= length m.shortfallCats
    ]

-- * Write tools

-- | Runs one "App.LedgerService" command on its own connection, so a
-- write from an MCP client raises the same webhooks as any other.
runCommand :: McpEnv -> YearMonth -> (LedgerEnv -> ExceptT DomainError IO a) -> IO (Either DomainError a)
runCommand env viewedMonth command =
  withDbConn env.pool $ \conn -> runExceptT (command LedgerEnv {conn, dispatcher = env.dispatcher, viewedMonth})

-- | 'LedgerService.recordSpending', exactly as @POST
-- \/api\/v1\/transactions@ runs it for @kind: "spending"@ — always 'Domain.Types.Uncleared', per the module header\/ticket (never silently
-- 'Domain.Types.Cleared', so a quick-logged expense still shows up for
-- human review).
toolRecordQuickExpense :: Aeson.Object -> McpEnv -> IO ToolOutcome
toolRecordQuickExpense args env = case parseRecordQuickExpenseArgs args of
  Left msg -> pure (ToolDomainError msg)
  Right (accId, day, payee, cid, posAmt) -> do
    let line = TransactionLine cid (negateCents (positiveCentsToCents posAmt))
    result <- runCommand env (dayToYearMonth day) $ \ledgerEnv ->
      LedgerService.recordSpending ledgerEnv accId day payee Uncleared (line :| []) Nothing
    pure (either (ToolDomainError . domainErrorText) (ToolOk . toJSON . toTransactionDto . (.transaction)) result)

-- | @date@ needs no separate 'Domain.Validation.validateDayBounds':
-- 'parseIsoDashedDate' itself only ever accepts years @[1900, 2200]@.
parseRecordQuickExpenseArgs :: Aeson.Object -> Either Text (AccountId, Day, Text, CategoryId, PositiveCents)
parseRecordQuickExpenseArgs args = do
  accId <- maybe (Left "Unknown accountId.") Right (argInt64 "accountId" args >>= mkPositiveId)
  day <- maybe (Left "Invalid date (expected YYYY-MM-DD).") Right (argText "date" args >>= parseIsoDashedDate)
  rawPayee <- maybe (Left "payee is required.") Right (nonBlank =<< argText "payee" args)
  payee <- first domainErrorText (validatePayee rawPayee)
  cid <- maybe (Left "Unknown categoryId.") Right (argInt64 "categoryId" args >>= mkPositiveId)
  amt <- maybe (Left "amountCents must be a positive integer.") Right (argInt64 "amountCents" args)
  posAmt <- maybe (Left "amountCents must be positive.") Right (mkPositiveCents (cents amt))
  Right (accId, day, payee, cid, posAmt)

nonBlank :: Text -> Maybe Text
nonBlank t = if Text.null (Text.strip t) then Nothing else Just t

-- | Reuses 'Domain.Import.Rules.mkPayeeRuleAction'\/'Domain.Import.Rules.validatePayeeRulePattern'
-- (via 'Db.PayeeRule.insertPayeeRule') -- the same validation
-- @\/import@'s own "Save rule for payee" checkbox goes through.
-- @priority@ is fixed at @100@, 'Db.PayeeRule'’s own documented default
-- for a freshly created rule (matches a plain @\/import@ save, which
-- never exposes a priority field of its own either).
toolProposePayeeRule :: Aeson.Object -> McpEnv -> IO ToolOutcome
toolProposePayeeRule args env = case parseProposeRuleArgs args of
  Left msg -> pure (ToolDomainError msg)
  Right draft -> do
    result <- withDbConn env.pool (`Db.insertPayeeRule` draft)
    pure (either (ToolDomainError . domainErrorText) (ToolOk . payeeRuleJson) result)

parseProposeRuleArgs :: Aeson.Object -> Either Text PayeeRuleDraft
parseProposeRuleArgs args = do
  pat <- maybe (Left "pattern is required.") Right (argText "pattern" args)
  mode <-
    maybe
      (Left "Invalid matchMode (expected \"contains\", \"exact\" or \"prefix\").")
      Right
      (argText "matchMode" args >>= payeeMatchModeFromText)
  cid <- maybe (Left "Unknown categoryId.") Right (argInt64 "categoryId" args >>= mkPositiveId)
  Right PayeeRuleDraft {draftPattern = pat, matchMode = mode, action = ActionCategory cid, priority = 100}

payeeRuleJson :: PayeeRule -> Value
payeeRuleJson rule =
  object
    [ "id" .= idKeyInt64 rule.id
    , "pattern" .= rule.rulePattern
    , "matchMode" .= payeeMatchModeToText rule.matchMode
    , "categoryId" .= actionCategoryId rule.action
    , "priority" .= rule.priority
    ]
  where
    actionCategoryId (ActionCategory cid) = idKeyInt64 cid
    actionCategoryId _ = 0 :: Int64

-- | Reuses 'LedgerService.moveBudgetMoney' (the same command
-- @POST \/api\/v1\/budget\/:month\/move@ already calls), which itself
-- runs 'Domain.Budget.planMoveMoney' and writes its plan inside one
-- atomic transaction (see 'Db.Assignment.moveAssignment'’s own
-- Haddock) -- preserving Invariant 1 the same way every other caller
-- of that function already does.
toolCoverOverspent :: Aeson.Object -> McpEnv -> IO ToolOutcome
toolCoverOverspent args env = case parseCoverOverspentArgs args of
  Left msg -> pure (ToolDomainError msg)
  Right (ym, source, toCid, posAmt) -> do
    result <- runCommand env ym (\ledgerEnv -> LedgerService.moveBudgetMoney ledgerEnv ym source toCid posAmt)
    pure (either (ToolDomainError . domainErrorText) (const (ToolOk (object ["ok" .= True]))) result)

parseCoverOverspentArgs :: Aeson.Object -> Either Text (YearMonth, MoveSource, CategoryId, PositiveCents)
parseCoverOverspentArgs args = do
  ym <- maybe (Left "Invalid month (expected YYYY-MM).") Right (argText "month" args >>= parseYearMonth)
  fromRaw <- maybe (Left "from is required.") Right (argText "from" args)
  source <- maybe (Left moveSourceErrorText) Right (parseMoveSourceOrId fromRaw)
  toCid <- maybe (Left "Unknown toCategoryId.") Right (argInt64 "toCategoryId" args >>= mkPositiveId)
  amt <- maybe (Left "amountCents must be a positive integer.") Right (argInt64 "amountCents" args)
  posAmt <- maybe (Left "amountCents must be positive.") Right (mkPositiveCents (cents amt))
  Right (ym, source, toCid, posAmt)

-- * stdin/stdout loop

-- | Reads newline-delimited JSON-RPC requests from @stdin@ until EOF,
-- answering each via 'handleRpcLine' -- a notification yields
-- 'Nothing' and is silently skipped, never a blank line on @stdout@.
-- Never throws on a single bad line (every failure mode 'handleRpcLine'
-- itself already turns into a JSON-RPC error response).
runMcpStdio :: McpWriteMode -> WebhookDispatcher -> DbPool -> IO ()
runMcpStdio writeMode dispatcher pool = loop
  where
    loop = do
      eof <- isEOF
      unless eof $ do
        line <- BSC.hGetLine stdin
        mResponse <- handleRpcLine writeMode dispatcher pool line
        case mResponse of
          Nothing -> pure ()
          Just resp -> LBS.hPut stdout (resp <> "\n") >> hFlush stdout
        loop

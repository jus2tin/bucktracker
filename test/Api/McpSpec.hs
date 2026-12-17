-- | Track 9 Step API-4's @--mcp@ stdio JSON-RPC server
-- (@docs\/phases\/track-api-json-plugins-spec.md@ §5): drives
-- 'Api.Mcp.handleRpcLine' directly (never 'Api.Mcp.runMcpStdio' itself
-- — no real process\/stdio needed) against a real temp SQLite pool, the
-- same 'Api.Setup.withRawTestAppAndPool' harness "Api.V1Spec" already
-- uses, seeding fixtures straight through "Db.*".
module Api.McpSpec (spec) where

import Api.Mcp (handleRpcLine)
import Api.Setup (localThisMonth, localToday, withRawTestAppAndPool)
import Cli (McpWriteMode (..))
import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Time (addGregorianMonthsClip, showGregorian)
import Database.SQLite.Simple (execute_)
import Db.Account (insertAccount)
import Db.Assignment (listAssignmentsForMonth)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Handle (DbPool, withDbConn, wrapDbPool)
import Db.PayeeRule (listPayeeRules)
import Db.Pool (closePool, createPool, withConnection)
import Db.Setup (expectRight)
import qualified Db.Transaction as Db
import Domain.Budget (Assignment (..))
import Domain.Id (IdKey (idKeyInt64))
import Domain.Import.Rules (PayeeRuleAction (ActionCategory))
import Domain.Transaction (TransactionLine (TransactionLine))
import Domain.Types (AccountId, AccountType (Checking), CategoryId, TransactionStatus (Uncleared), cents, negateCents, yearMonthToText)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Infra.Webhook (noopWebhookDispatcher)
import Test.Hspec

-- | Seeds one on-budget checking account and one category (under a
-- fresh group), then hands the pool and their typed ids to @action@ —
-- every tool call below embeds @idKeyInt64@ of these as plain JSON
-- integers, the same way a real MCP client would.
withFixture :: ((DbPool, AccountId, CategoryId) -> IO ()) -> IO ()
withFixture action =
  withRawTestAppAndPool $ \(_csrf, _app, pool) -> do
    (accId, catId) <- withDbConn pool $ \conn -> do
      acc <- expectRight =<< insertAccount conn "Checking" Checking ""
      grp <- expectRight =<< insertCategoryGroup conn "Everyday"
      cat <- expectRight =<< insertCategory conn grp.id "Groceries"
      pure (acc.id, cat.id)
    action (pool, accId, catId)

requestObj :: Int -> Text -> Value -> Value
requestObj rid method params = object ["jsonrpc" .= ("2.0" :: Text), "id" .= rid, "method" .= method, "params" .= params]

notificationObj :: Text -> Value -> Value
notificationObj method params = object ["jsonrpc" .= ("2.0" :: Text), "method" .= method, "params" .= params]

toolCallReq :: Int -> Text -> Value -> Value
toolCallReq rid name args = requestObj rid "tools/call" (object ["name" .= name, "arguments" .= args])

sendLine :: DbPool -> McpWriteMode -> Value -> IO (Maybe LBS.ByteString)
sendLine pool mode req = handleRpcLine mode noopWebhookDispatcher pool (LBS.toStrict (Aeson.encode req))

call :: DbPool -> McpWriteMode -> Value -> IO Aeson.Object
call pool mode req = do
  mResp <- sendLine pool mode req
  case mResp >>= Aeson.decode of
    Just (Aeson.Object o) -> pure o
    other -> expectationFailure ("expected a decodable JSON-RPC response object, got " <> show other) >> pure KeyMap.empty

resultOf :: Aeson.Object -> Maybe Value
resultOf = KeyMap.lookup "result"

errorCodeOf :: Aeson.Object -> Maybe Int
errorCodeOf o = case KeyMap.lookup "error" o of
  Just (Aeson.Object e) -> case KeyMap.lookup "code" e of
    Just (Aeson.Number n) -> Just (round n)
    _ -> Nothing
  _ -> Nothing

-- | A @tools\/call@ result's own @content[0].text@ -- the tool's
-- payload, still JSON-encoded as a string per the MCP content-block
-- convention (see 'Api.Mcp.toolOutcomeResult').
toolText :: Value -> Maybe Text
toolText (Aeson.Object o) = do
  Aeson.Array arr <- KeyMap.lookup "content" o
  case toList arr of
    (Aeson.Object c : _) -> case KeyMap.lookup "text" c of
      Just (Aeson.String t) -> Just t
      _ -> Nothing
    _ -> Nothing
toolText _ = Nothing

toolIsError :: Value -> Maybe Bool
toolIsError (Aeson.Object o) = case KeyMap.lookup "isError" o of
  Just (Aeson.Bool b) -> Just b
  _ -> Nothing
toolIsError _ = Nothing

-- | Decodes a @tools\/call@ result's own @content[0].text@ back into a
-- real 'Value' -- the tool's actual JSON payload, for a test to dig
-- into further.
toolPayload :: Value -> Maybe Value
toolPayload v = toolText v >>= Aeson.decode . LBS.fromStrict . TE.encodeUtf8

lookupKey :: Aeson.Key -> Value -> Maybe Value
lookupKey k (Aeson.Object o) = KeyMap.lookup k o
lookupKey _ _ = Nothing

asArray :: Value -> [Value]
asArray (Aeson.Array arr) = toList arr
asArray _ = []

fieldArray :: Aeson.Key -> Value -> [Value]
fieldArray k v = maybe [] asArray (lookupKey k v)

fieldInt :: Aeson.Key -> Value -> Maybe Int64
fieldInt k v = case lookupKey k v of
  Just (Aeson.Number n) -> Just (round n)
  _ -> Nothing

findByCategoryId :: Int64 -> [Value] -> Maybe Value
findByCategoryId cid = find (\v -> fieldInt "categoryId" v == Just cid)

toolNamesOf :: Value -> [Text]
toolNamesOf (Aeson.Object o) = case KeyMap.lookup "tools" o of
  Just (Aeson.Array arr) -> [t | Aeson.Object s <- toList arr, Just (Aeson.String t) <- [KeyMap.lookup "name" s]]
  _ -> []
toolNamesOf _ = []

readToolNames :: [Text]
readToolNames = ["get_budget_snapshot", "query_transactions", "get_spending_trends", "simulate_forecast"]

writeToolNames :: [Text]
writeToolNames = ["record_quick_expense", "propose_payee_categorization_rule", "cover_overspent_envelope"]

spec :: Spec
spec = describe "Api.Mcp (bucktracker-exe --mcp, Track 9 Step API-4)" $ do
  describe "lifecycle methods" $ do
    it "initialize responds with the protocol version and server info" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpReadOnly (requestObj 1 "initialize" (object []))
        Just result <- pure (resultOf obj)
        lookupKey "protocolVersion" result `shouldBe` Just (Aeson.String "2024-11-05")
        case lookupKey "serverInfo" result >>= lookupKey "name" of
          Just (Aeson.String n) -> n `shouldBe` "bucktracker"
          other -> expectationFailure ("expected serverInfo.name, got " <> show other)

    it "notifications/initialized (a notification, no \"id\") gets no response at all" $
      withFixture $ \(pool, _, _) -> do
        mResp <- sendLine pool McpReadOnly (notificationObj "notifications/initialized" (object []))
        mResp `shouldBe` Nothing

    it "ping responds with an empty result object" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpReadOnly (requestObj 2 "ping" (object []))
        resultOf obj `shouldBe` Just (object [])

    it "malformed JSON yields a -32700 Parse error" $
      withFixture $ \(pool, _, _) -> do
        mResp <- handleRpcLine McpReadOnly noopWebhookDispatcher pool "{not valid json"
        case mResp >>= Aeson.decode of
          Just (Aeson.Object o) -> errorCodeOf o `shouldBe` Just (-32700)
          other -> expectationFailure ("expected a decodable error response, got " <> show other)

    it "an unknown method yields a -32601 Method not found" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpReadOnly (requestObj 3 "not/a/real/method" (object []))
        errorCodeOf obj `shouldBe` Just (-32601)

  describe "tools/list" $ do
    it "lists exactly the 4 read tools under McpReadOnly" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpReadOnly (requestObj 4 "tools/list" (object []))
        Just result <- pure (resultOf obj)
        toolNamesOf result `shouldMatchList` readToolNames

    it "lists all 7 tools under McpAllowWrites" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpAllowWrites (requestObj 5 "tools/list" (object []))
        Just result <- pure (resultOf obj)
        toolNamesOf result `shouldMatchList` (readToolNames ++ writeToolNames)

  describe "read tools" $ do
    it "get_budget_snapshot reports a category as overspent by exactly its negative balance" $
      withFixture $ \(pool, accId, catId) -> do
        day <- localToday
        _ <-
          withDbConn pool $ \conn ->
            expectRight =<< Db.insertSpending conn accId day "Groceries run" Uncleared (TransactionLine catId (negateCents (cents 5000)) :| []) Nothing
        month <- yearMonthToText <$> localThisMonth
        obj <- call pool McpReadOnly (toolCallReq 10 "get_budget_snapshot" (object ["month" .= month]))
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just False
        Just payload <- pure (toolPayload result)
        let overspent = fieldArray "overspentCategories" payload
        case findByCategoryId (idKeyInt64 catId) overspent of
          Just entry -> fieldInt "availableCents" entry `shouldBe` Just (-5000)
          Nothing -> expectationFailure ("expected catId in overspentCategories, got " <> show overspent)

    it "get_budget_snapshot falls back to the current month on an unparseable \"month\" argument" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpReadOnly (toolCallReq 11 "get_budget_snapshot" (object ["month" .= ("not-a-month" :: Text)]))
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just False
        Just payload <- pure (toolPayload result)
        fieldArray "overspentCategories" payload `shouldBe` []

    it "query_transactions finds a transaction by payeeQuery and reports its exact amount" $
      withFixture $ \(pool, accId, _) -> do
        day <- localToday
        _ <- withDbConn pool $ \conn -> expectRight =<< Db.insertInflow conn accId day "Salary" Uncleared (cents 150000) Nothing
        month <- yearMonthToText <$> localThisMonth
        obj <- call pool McpReadOnly (toolCallReq 20 "query_transactions" (object ["month" .= month, "payeeQuery" .= ("Salary" :: Text)]))
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just False
        Just payload <- pure (toolPayload result)
        fieldInt "totalMatches" payload `shouldBe` Just 1
        case fieldArray "items" payload of
          [item] -> fieldInt "amountCents" item `shouldBe` Just 150000
          other -> expectationFailure ("expected exactly one item, got " <> show other)

    it "query_transactions reports zero matches for a payeeQuery that matches nothing" $
      withFixture $ \(pool, accId, _) -> do
        day <- localToday
        _ <- withDbConn pool $ \conn -> expectRight =<< Db.insertInflow conn accId day "Salary" Uncleared (cents 150000) Nothing
        month <- yearMonthToText <$> localThisMonth
        obj <- call pool McpReadOnly (toolCallReq 21 "query_transactions" (object ["month" .= month, "payeeQuery" .= ("Nope" :: Text)]))
        Just result <- pure (resultOf obj)
        Just payload <- pure (toolPayload result)
        fieldInt "totalMatches" payload `shouldBe` Just 0

    it "get_spending_trends returns exactly monthsBack entries" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpReadOnly (toolCallReq 30 "get_spending_trends" (object ["monthsBack" .= (3 :: Int)]))
        Just result <- pure (resultOf obj)
        Just payload <- pure (toolPayload result)
        length (fieldArray "netWorth" payload) `shouldBe` 3
        length (fieldArray "cashFlow" payload) `shouldBe` 3

    it "get_spending_trends clamps a non-positive monthsBack up to 1" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpReadOnly (toolCallReq 31 "get_spending_trends" (object ["monthsBack" .= (0 :: Int)]))
        Just result <- pure (resultOf obj)
        Just payload <- pure (toolPayload result)
        length (fieldArray "netWorth" payload) `shouldBe` 1

    it "simulate_forecast accumulates extraMonthlySavingsCents linearly across the horizon" $
      withFixture $ \(pool, _, _) -> do
        obj <-
          call pool McpReadOnly $
            toolCallReq 40 "simulate_forecast" (object ["horizonMonths" .= (4 :: Int), "extraMonthlySavingsCents" .= (1000 :: Int64)])
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just False
        Just payload <- pure (toolPayload result)
        let months = fieldArray "months" payload
        length months `shouldBe` 4
        case (months, reverse months) of
          (firstMonth : _, lastMonth : _) -> case (fieldInt "netWorthCents" firstMonth, fieldInt "netWorthCents" lastMonth) of
            (Just f, Just l) -> (l - f) `shouldBe` 1000 * (4 - 1)
            other -> expectationFailure ("expected both netWorthCents, got " <> show other)
          _ -> expectationFailure "expected a non-empty months list"

    it "simulate_forecast with zero extra savings and no transactions stays at a zero net worth throughout" $
      withFixture $ \(pool, _, _) -> do
        obj <-
          call pool McpReadOnly $
            toolCallReq 41 "simulate_forecast" (object ["horizonMonths" .= (3 :: Int), "extraMonthlySavingsCents" .= (0 :: Int64)])
        Just result <- pure (resultOf obj)
        Just payload <- pure (toolPayload result)
        let months = fieldArray "months" payload
        length months `shouldBe` 3
        all (\m -> fieldInt "netWorthCents" m == Just 0) months `shouldBe` True

    it "AUDIT-46 item 4: simulate_forecast rejects a negative extraMonthlySavingsCents as a domain error, not silently treating it as zero" $
      withFixture $ \(pool, _, _) -> do
        obj <-
          call pool McpReadOnly $
            toolCallReq 42 "simulate_forecast" (object ["horizonMonths" .= (3 :: Int), "extraMonthlySavingsCents" .= (-1 :: Int64)])
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just True

    it "AUDIT-42: query_transactions with a payeeQuery and no \"month\" searches every month, not just the current one" $
      withFixture $ \(pool, accId, _) -> do
        day <- addGregorianMonthsClip (-2) <$> localToday
        _ <- withDbConn pool $ \conn -> expectRight =<< Db.insertInflow conn accId day "OldRent" Uncleared (cents 90000) Nothing
        obj <- call pool McpReadOnly (toolCallReq 22 "query_transactions" (object ["payeeQuery" .= ("OldRent" :: Text)]))
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just False
        Just payload <- pure (toolPayload result)
        map (fieldInt "amountCents") (fieldArray "items" payload) `shouldBe` [Just 90000]

    it "AUDIT-42: query_transactions with a blank payeeQuery stays scoped to the current month" $
      withFixture $ \(pool, accId, _) -> do
        day <- addGregorianMonthsClip (-2) <$> localToday
        _ <- withDbConn pool $ \conn -> expectRight =<< Db.insertInflow conn accId day "OldRent" Uncleared (cents 90000) Nothing
        obj <- call pool McpReadOnly (toolCallReq 23 "query_transactions" (object ["payeeQuery" .= ("  " :: Text)]))
        Just payload <- pure (resultOf obj >>= toolPayload)
        fieldInt "totalMatches" payload `shouldBe` Just 0

    it "AUDIT-42: query_transactions rejects minCents > maxCents as a domain error instead of silently matching nothing" $
      withFixture $ \(pool, _, _) -> do
        obj <- call pool McpReadOnly (toolCallReq 24 "query_transactions" (object ["minCents" .= (500 :: Int64), "maxCents" .= (100 :: Int64)]))
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just True

  describe "AUDIT-42: an unexpected exception never escapes the stdio loop" $
    it "answers a tool call that hits an SQLError with -32603, and keeps serving the next request" $
      withSystemTempDirectory "bucktracker-mcp-test" $ \dir -> bracket (createPool (dir </> "broken.db") Nothing) closePool $ \rawPool -> do
        withConnection rawPool (`execute_` "DROP TABLE category_goals")
        let pool = wrapDbPool Nothing rawPool
        obj <- call pool McpReadOnly (toolCallReq 25 "get_budget_snapshot" (object []))
        errorCodeOf obj `shouldBe` Just (-32603)
        KeyMap.lookup "id" obj `shouldBe` Just (Aeson.Number 25)
        next <- call pool McpReadOnly (requestObj 26 "ping" (object []))
        resultOf next `shouldBe` Just (object [])

  describe "write tools" $ do
    forM_
      [ ("a 161-character payee", Text.replicate 161 "x")
      , ("a payee containing a newline", "Coffee\nShop")
      ]
      $ \(label, badPayee) ->
        it ("AUDIT-42: record_quick_expense rejects " <> label <> " as a domain error, writing nothing") $
          withFixture $ \(pool, accId, catId) -> do
            day <- localToday
            obj <-
              call pool McpAllowWrites $
                toolCallReq
                  62
                  "record_quick_expense"
                  (object ["accountId" .= idKeyInt64 accId, "date" .= Text.pack (showGregorian day), "payee" .= badPayee, "categoryId" .= idKeyInt64 catId, "amountCents" .= (350 :: Int64)])
            (resultOf obj >>= toolIsError) `shouldBe` Just True
            txs <- withDbConn pool Db.listAllTransactions
            length txs `shouldBe` 0

    it "every write tool is rejected under McpReadOnly with -32602, and leaves SQLite completely untouched" $
      withFixture $ \(pool, accId, catId) -> do
        day <- localToday
        let date = Text.pack (showGregorian day)
        ym <- localThisMonth
        let month = yearMonthToText ym
        obj1 <-
          call pool McpReadOnly $
            toolCallReq
              50
              "record_quick_expense"
              (object ["accountId" .= idKeyInt64 accId, "date" .= date, "payee" .= ("Nope" :: Text), "categoryId" .= idKeyInt64 catId, "amountCents" .= (100 :: Int64)])
        errorCodeOf obj1 `shouldBe` Just (-32602)
        obj2 <-
          call pool McpReadOnly $
            toolCallReq 51 "propose_payee_categorization_rule" (object ["pattern" .= ("Nope" :: Text), "matchMode" .= ("contains" :: Text), "categoryId" .= idKeyInt64 catId])
        errorCodeOf obj2 `shouldBe` Just (-32602)
        obj3 <-
          call pool McpReadOnly $
            toolCallReq 52 "cover_overspent_envelope" (object ["month" .= month, "from" .= ("rta" :: Text), "toCategoryId" .= idKeyInt64 catId, "amountCents" .= (100 :: Int64)])
        errorCodeOf obj3 `shouldBe` Just (-32602)
        txs <- withDbConn pool Db.listAllTransactions
        length txs `shouldBe` 0
        rules <- withDbConn pool listPayeeRules
        length rules `shouldBe` 0
        assignments <- withDbConn pool (`listAssignmentsForMonth` ym)
        length assignments `shouldBe` 0

    it "record_quick_expense persists a single-line Uncleared spending transaction under McpAllowWrites" $
      withFixture $ \(pool, accId, catId) -> do
        day <- localToday
        let date = Text.pack (showGregorian day)
        obj <-
          call pool McpAllowWrites $
            toolCallReq
              60
              "record_quick_expense"
              (object ["accountId" .= idKeyInt64 accId, "date" .= date, "payee" .= ("Coffee" :: Text), "categoryId" .= idKeyInt64 catId, "amountCents" .= (350 :: Int64)])
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just False
        txs <- withDbConn pool Db.listAllTransactions
        case txs of
          [tx] -> do
            tx.status `shouldBe` Uncleared
            tx.payee `shouldBe` "Coffee"
          other -> expectationFailure ("expected exactly one persisted transaction, got " <> show (length other))

    it "record_quick_expense rejects an unknown categoryId as a domain error, writing nothing" $
      withFixture $ \(pool, accId, _) -> do
        day <- localToday
        let date = Text.pack (showGregorian day)
        obj <-
          call pool McpAllowWrites $
            toolCallReq
              61
              "record_quick_expense"
              (object ["accountId" .= idKeyInt64 accId, "date" .= date, "payee" .= ("Coffee" :: Text), "categoryId" .= (999999 :: Int64), "amountCents" .= (350 :: Int64)])
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just True
        txs <- withDbConn pool Db.listAllTransactions
        length txs `shouldBe` 0

    it "propose_payee_categorization_rule persists a rule at priority 100 under McpAllowWrites" $
      withFixture $ \(pool, _, catId) -> do
        obj <-
          call pool McpAllowWrites $
            toolCallReq 70 "propose_payee_categorization_rule" (object ["pattern" .= ("Albert Heijn" :: Text), "matchMode" .= ("contains" :: Text), "categoryId" .= idKeyInt64 catId])
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just False
        rules <- withDbConn pool listPayeeRules
        case rules of
          [rule] -> do
            rule.rulePattern `shouldBe` "Albert Heijn"
            rule.priority `shouldBe` 100
            case rule.action of
              ActionCategory cid -> idKeyInt64 cid `shouldBe` idKeyInt64 catId
              other -> expectationFailure ("expected ActionCategory, got " <> show other)
          other -> expectationFailure ("expected exactly one persisted rule, got " <> show (length other))

    it "propose_payee_categorization_rule rejects an invalid matchMode, writing nothing" $
      withFixture $ \(pool, _, catId) -> do
        obj <-
          call pool McpAllowWrites $
            toolCallReq 71 "propose_payee_categorization_rule" (object ["pattern" .= ("Albert Heijn" :: Text), "matchMode" .= ("bogus" :: Text), "categoryId" .= idKeyInt64 catId])
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just True
        rules <- withDbConn pool listPayeeRules
        length rules `shouldBe` 0

    it "cover_overspent_envelope moves the exact amount from Ready to Assign into the target category, atomically" $
      withFixture $ \(pool, _, catId) -> do
        ym <- localThisMonth
        let month = yearMonthToText ym
        obj <-
          call pool McpAllowWrites $
            toolCallReq 80 "cover_overspent_envelope" (object ["month" .= month, "from" .= ("rta" :: Text), "toCategoryId" .= idKeyInt64 catId, "amountCents" .= (500 :: Int64)])
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just False
        assignments <- withDbConn pool (`listAssignmentsForMonth` ym)
        case [a | a <- assignments, idKeyInt64 a.categoryId == idKeyInt64 catId] of
          [a] -> a.amount `shouldBe` cents 500
          other -> expectationFailure ("expected exactly one assignment for the target category, got " <> show (length other))

    it "cover_overspent_envelope rejects an unknown toCategoryId, writing nothing" $
      withFixture $ \(pool, _, _) -> do
        ym <- localThisMonth
        let month = yearMonthToText ym
        obj <-
          call pool McpAllowWrites $
            toolCallReq 81 "cover_overspent_envelope" (object ["month" .= month, "from" .= ("rta" :: Text), "toCategoryId" .= (999999 :: Int64), "amountCents" .= (500 :: Int64)])
        Just result <- pure (resultOf obj)
        toolIsError result `shouldBe` Just True
        assignments <- withDbConn pool (`listAssignmentsForMonth` ym)
        length assignments `shouldBe` 0

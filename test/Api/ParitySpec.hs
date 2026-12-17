-- | The same ledger command must mean the same thing on every surface
-- (AUDIT-44): identical rows persisted and identical webhooks raised,
-- whether it arrived as an HTML form, @\/api\/v1@ JSON, an imported
-- statement or an @--mcp@ tool call.
module Api.ParitySpec (spec) where

import Api.Auth.Token (createApiToken)
import Api.Mcp (handleRpcLine)
import Api.Setup (postFormAs, postFormFrom, postJsonAs, spyWebhookDispatcher, withRawTestAppAndSpy)
import Api.V1.Dto
import Cli (McpWriteMode (McpAllowWrites))
import Control.Monad (forM_, void)
import Data.Aeson (Value, object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (Day, addGregorianMonthsClip, fromGregorian)
import Db.Account (insertAccount)
import Db.Assignment (listAllAssignments, setAssignment)
import Db.Category (insertCategory, insertCategoryGroup, setCategoryRolloverPolicy)
import Db.Goal (setCategoryGoal)
import Db.Handle (DbPool, withDbConn)
import Db.PayeeRule (insertPayeeRule)
import Db.Setup (expectRight)
import Db.Transaction (insertSpending, listAllTransactions)
import Domain.Budget (Assignment (..))
import Domain.Category (Category)
import Domain.Goal (GoalKind (TargetBalance), mkCategoryGoal)
import Domain.Id (IdKey (idKeyInt64))
import Domain.Import.Rules (PayeeMatchMode (MatchContains), PayeeRuleAction (ActionCategory, ActionInflow), PayeeRuleDraft (..))
import Domain.Settings (OverspendPolicy (CarryCategoryDebt))
import Domain.Transaction (Transaction, TransactionLine (..))
import Domain.Types (AccountId, AccountType (Checking, Tracking), CategoryId, TransactionId, TransactionStatus (Uncleared), YearMonth, cents, centsValue, dayToYearMonth)
import Domain.Webhook (WebhookEvent (..))
import Infra.Webhook (WebhookDispatcher)
import Network.HTTP.Types (status200, status422, statusIsSuccessful)
import Network.Wai.Test (SResponse (simpleBody, simpleStatus))
import Test.Hspec

-- | One freshly seeded ledger: 10.00 assigned to @groceries@ in
-- @day@'s month, nothing to @leisure@. Every world starts from an empty
-- database, so ids line up between two worlds too.
data World = World
  { pool      :: DbPool
  , events    :: IORef [WebhookEvent]
  , form      :: BS.ByteString -> [(BS.ByteString, BS.ByteString)] -> IO SResponse
  , formFrom  :: BS.ByteString -> BS.ByteString -> [(BS.ByteString, BS.ByteString)] -> IO SResponse
    -- ^ The URL of the page it is posted from, first.
  , json      :: BS.ByteString -> Value -> IO SResponse
  , tool      :: Text -> Value -> IO BS.ByteString
  , account   :: AccountId
  , groceries :: Category
  , leisure   :: Category
  }

withWorld :: (World -> IO a) -> IO a
withWorld action = do
  result <- newIORef Nothing
  withRawTestAppAndSpy $ \(csrf, app, pool, events) -> do
    (account, groceries, leisure, token) <- withDbConn pool $ \conn -> do
      acc <- expectRight =<< insertAccount conn "Checking" Checking ""
      grp <- expectRight =<< insertCategoryGroup conn "Everyday"
      groceries <- expectRight =<< insertCategory conn grp.id "Groceries"
      leisure <- expectRight =<< insertCategory conn grp.id "Leisure"
      setAssignment conn groceries.id ym (cents 1000)
      (token, _) <- expectRight =<< createApiToken conn "Plugin" (Set.fromList [minBound .. maxBound])
      pure (acc.id, groceries, leisure, token)
    let world =
          World
            { pool
            , events
            , form = postFormAs csrf app
            , formFrom = postFormFrom csrf app
            , json = postJsonAs token app
            , tool = callTool (spyWebhookDispatcher events) pool
            , account
            , groceries
            , leisure
            }
    action world >>= writeIORef result . Just
  readIORef result >>= maybe (fail "the world never ran") pure

-- | 'withWorld' with a 'TargetBalance' goal on @groceries@.
withGoal :: Int64 -> (World -> IO a) -> IO a
withGoal target action = withWorld $ \w -> do
  goal <- expectRight (mkCategoryGoal TargetBalance (cents target) Nothing Nothing)
  void (expectRight =<< withDbConn w.pool (\conn -> setCategoryGoal conn w.groceries.id goal))
  action w

callTool :: WebhookDispatcher -> DbPool -> Text -> Value -> IO BS.ByteString
callTool dispatcher pool name args =
  handleRpcLine McpAllowWrites dispatcher pool (LBS.toStrict (Aeson.encode rpc)) >>= \case
    Just response -> pure (LBS.toStrict response)
    Nothing -> expectationFailure "expected a JSON-RPC response" >> pure ""
  where
    rpc =
      object
        [ "jsonrpc" .= ("2.0" :: Text)
        , "id" .= (1 :: Int)
        , "method" .= ("tools/call" :: Text)
        , "params" .= object ["name" .= name, "arguments" .= args]
        ]

day :: Day
day = fromGregorian 2026 3 4

ym :: YearMonth
ym = dayToYearMonth day

shop :: Text
shop = "Corner Shop"

-- | One expense (positive = money out) against one category.
type Spend = World -> CategoryId -> Int64 -> IO ()

viaHtml, viaJson, viaMcp, viaImport, viaSync :: Spend
viaHtml w cid amount = w.form "/transactions/spending" (spendingFields w cid day amount) >>= expectOk
viaJson w cid amount = w.json "/api/v1/transactions" (toJSON (spendingRequest w cid (negate amount))) >>= expectOk
viaMcp w cid amount = w.tool "record_quick_expense" (quickExpense w cid amount) >>= expectToolOk
viaImport w cid amount = commitRows w [("hash-" <> showBytes amount, euros (negate amount), "category:" <> showBytes (idKeyInt64 cid))] >>= expectOk
viaSync w cid amount = do
  addRule w shop (ActionCategory cid)
  w.json "/api/v1/import/sync" (toJSON [syncRow w shop (negate amount)]) >>= expectOk

spec :: Spec
spec = describe "Four-surface parity (AUDIT-44)" $ do
  describe "recording the same overspending expense" $
    it "persists identical rows and raises the same CategoryOverspentEvent from HTML, /api/v1 and --mcp" $ do
      let outcomeOf spend = withWorld $ \w -> do
            () <- spend w w.groceries.id 2500
            raised <- readIORef w.events
            raised `shouldBe` [CategoryOverspentEvent ym w.groceries.id "Groceries" (cents 1500) (cents (-1000))]
            ledger w
      html <- outcomeOf viaHtml
      map (.payee) html `shouldBe` [shop]
      outcomeOf viaJson `shouldReturn` html
      outcomeOf viaMcp `shouldReturn` html

  describe "recording an inflow" $
    it "raises the same InflowReceivedEvent from HTML and /api/v1" $ do
      let expected w = [InflowReceivedEvent day w.account (cents 5000) (cents 4000)]
      withWorld $ \w -> do
        w.form "/transactions/inflow" (inflowFields w "50.00") >>= expectOk
        readIORef w.events `shouldReturn` expected w
      withWorld $ \w -> do
        w.json "/api/v1/transactions" (toJSON (inflowRequest w 5000)) >>= expectOk
        readIORef w.events `shouldReturn` expected w

  describe "zero-cent amounts" $
    it "are refused by every surface, with nothing written" $ withWorld $ \w -> do
      let cid = w.groceries.id
      responses <-
        sequence
          [ w.form "/transactions/spending" (spendingFields w cid day 0)
          , w.form "/transactions/inflow" (inflowFields w "0.00")
          , w.json "/api/v1/transactions" (toJSON (spendingRequest w cid 0))
          , w.json "/api/v1/transactions" (toJSON (inflowRequest w 0))
          ]
      map simpleStatus responses `shouldBe` replicate 4 status422
      w.tool "record_quick_expense" (quickExpense w cid 0) >>= expectToolError
      ledger w `shouldReturn` []

  describe "editing" $ do
    it "a spending edit that pushes a category negative raises CategoryOverspentEvent" $ withWorld $ \w -> do
      txId <- seedSpending w w.groceries.id (-500)
      editSpending w txId (spendingFields w w.groceries.id day 1200)
      readIORef w.events `shouldReturn` [CategoryOverspentEvent ym w.groceries.id "Groceries" (cents 200) (cents (-1000))]

    it "moving an expense to another category reports only the one it hurts" $ withWorld $ \w -> do
      txId <- seedSpending w w.groceries.id (-1500)
      editSpending w txId (spendingFields w w.leisure.id day 1500)
      readIORef w.events `shouldReturn` [CategoryOverspentEvent ym w.leisure.id "Leisure" (cents 1500) (cents (-1000))]

    it "moving a refund away reports the category that lost it" $ withWorld $ \w -> do
      _ <- seedSpending w w.groceries.id (-1500)
      refund <- seedSpending w w.groceries.id 600
      editSpending w refund (spendingFields w w.leisure.id day (-600))
      readIORef w.events `shouldReturn` [CategoryOverspentEvent ym w.groceries.id "Groceries" (cents 500) (cents (-1000))]

    it "changing only the payee raises nothing, however overspent the category" $ withWorld $ \w -> do
      txId <- seedSpending w w.groceries.id (-1500)
      editSpending w txId (("payee", "Renamed") : filter ((/= "payee") . fst) (spendingFields w w.groceries.id day 1500))
      (map (.payee) <$> ledger w) `shouldReturn` ["Renamed"]
      readIORef w.events `shouldReturn` []

    it "an inflow edit raises InflowReceivedEvent with the new amount; an unknown id raises nothing" $ withWorld $ \w -> do
      w.form "/transactions/inflow" (inflowFields w "50.00") >>= expectOk
      txs <- ledger w
      writeIORef w.events []
      forM_ txs $ \tx ->
        w.form ("/transactions/" <> showBytes (idKeyInt64 tx.id) <> "/edit-inflow") (inflowFields w "80.00") >>= expectOk
      readIORef w.events `shouldReturn` [InflowReceivedEvent day w.account (cents 8000) (cents 7000)]
      writeIORef w.events []
      w.form "/transactions/999999/edit-inflow" (inflowFields w "90.00") >>= expectOk
      readIORef w.events `shouldReturn` []

  describe "importing" $ do
    let statement w =
          [ ("hash-salary", "50.00", "inflow")
          , ("hash-shop", "-25.00", "category:" <> showBytes (idKeyInt64 w.groceries.id))
          ]
        expected w =
          [ ImportSyncCompletedEvent w.account 2 0
          , InflowReceivedEvent day w.account (cents 5000) (cents 4000)
          , CategoryOverspentEvent ym w.groceries.id "Groceries" (cents 1500) (cents 4000)
          ]

    it "a committed statement raises ImportSyncCompleted, InflowReceived and CategoryOverspent" $ withWorld $ \w -> do
      commitRows w (statement w) >>= expectOk
      readIORef w.events `shouldReturn` expected w

    it "committing the same statement again reports only the skipped duplicates" $ withWorld $ \w -> do
      commitRows w (statement w) >>= expectOk
      writeIORef w.events []
      commitRows w (statement w) >>= expectOk
      readIORef w.events `shouldReturn` [ImportSyncCompletedEvent w.account 0 2]

    it "POST /api/v1/import/sync raises the same events as the HTML commit" $ withWorld $ \w -> do
      addRule w "Salary" ActionInflow
      addRule w shop (ActionCategory w.groceries.id)
      w.json "/api/v1/import/sync" (toJSON [syncRow w "Salary" 5000, syncRow w shop (-2500)]) >>= expectOk
      readIORef w.events `shouldReturn` expected w

    it "a sync refused at its second account still reports what the first one booked" $ withWorld $ \w -> do
      tracking <- expectRight =<< withDbConn w.pool (\conn -> insertAccount conn "House" Tracking "")
      addRule w shop (ActionCategory w.groceries.id)
      let row accountId = syncRowFor accountId shop (-2500)
      resp <- w.json "/api/v1/import/sync" (toJSON [row w.account, row tracking.id])
      simpleStatus resp `shouldBe` status422
      length <$> ledger w `shouldReturn` 1
      readIORef w.events
        `shouldReturn` [ ImportSyncCompletedEvent w.account 1 0
                       , CategoryOverspentEvent ym w.groceries.id "Groceries" (cents 1500) (cents (-1000))
                       ]

  describe "the page after a write" $
    it "shows the viewed month's own budget, even when that month lies beyond all activity" $ withWorld $ \w -> do
      let viewing2031 = w.formFrom "http://localhost:8080/transactions?month=2031-01"
      w.form "/transactions/inflow" (inflowFields w "50.00") >>= expectOk
      txs <- ledger w
      -- Neither renders a banner, which would name March's amount anyway.
      spent <- viewing2031 "/transactions/spending" (spendingFields w w.groceries.id day 100)
      LBS.toStrict (simpleBody spent) `shouldSatisfy` BS.isInfixOf "40.00"
      forM_ txs $ \tx -> do
        edited <- viewing2031 ("/transactions/" <> showBytes (idKeyInt64 tx.id) <> "/edit-inflow") (inflowFields w "70.00")
        LBS.toStrict (simpleBody edited) `shouldSatisfy` BS.isInfixOf "60.00"

  describe "EnvelopeLowEvent: below 20% of the goal, crossing downward (DECISIONS.md 18.1)" $ do
    forM_ [("HTML", viaHtml), ("/api/v1", viaJson), ("--mcp", viaMcp), ("an imported statement", viaImport), ("bank sync", viaSync)] $ \(surface, spend) ->
      it ("fires once on the way down, via " <> surface) $ withGoal 5000 $ \w -> do
        () <- spend w w.groceries.id 1
        lowEvents w `shouldReturn` [lowAt w 999]
        writeIORef w.events []
        viaHtml w w.groceries.id 100
        lowEvents w `shouldReturn` []

    it "does not fire at exactly 20%, also when the goal is not divisible by five" $ do
      withGoal 4995 $ \w -> viaHtml w w.groceries.id 1 >> (lowEvents w `shouldReturn` [])
      withGoal 4996 $ \w -> viaHtml w w.groceries.id 1 >> (lowEvents w `shouldReturn` [lowAt w 999])

    it "leaves an overspend to CategoryOverspentEvent alone" $ withGoal 5000 $ \w -> do
      viaHtml w w.groceries.id 1001
      readIORef w.events `shouldReturn` [CategoryOverspentEvent ym w.groceries.id "Groceries" (cents 1) (cents (-1000))]

    it "fires when an envelope is emptied to exactly zero" $ withGoal 5000 $ \w -> do
      viaHtml w w.groceries.id 1000
      lowEvents w `shouldReturn` [lowAt w 0]

    it "stays silent for a category without a goal" $ withWorld $ \w -> do
      viaHtml w w.groceries.id 999
      readIORef w.events `shouldReturn` []

    it "fires for a spending edit that crosses the line" $ withGoal 5000 $ \w -> do
      refund <- seedSpending w w.groceries.id 100
      editSpending w refund (spendingFields w w.groceries.id day 200)
      lowEvents w `shouldReturn` [lowAt w 800]

    it "compares with the real balance before: an overspent month's shortfall was never carried into the next" $ withGoal 5000 $ \w -> do
      let april = addGregorianMonthsClip 1 day
      txId <- seedSpending w w.groceries.id (-2000)
      withDbConn w.pool $ \conn -> setAssignment conn w.groceries.id (dayToYearMonth april) (cents 1500)
      -- April held 15.00, as March's overspend was reset rather than carried.
      -- The move frees March's 10.00 and leaves 10.00 + 15.00 - 20.00.
      editSpending w txId (spendingFields w w.groceries.id april 2000)
      lowEvents w `shouldReturn` [EnvelopeLowEvent (dayToYearMonth april) w.groceries.id "Groceries" (cents 500) (cents 1000)]

    it "stays silent when an edit moves the expense to a month that had inherited it anyway" $ withGoal 5000 $ \w -> do
      txId <- seedSpending w w.groceries.id (-500)
      editSpending w txId (spendingFields w w.groceries.id (addGregorianMonthsClip 1 day) 500)
      lowEvents w `shouldReturn` []

  describe "an edit that empties a month later than the viewed one (AUDIT-44-F1)" $ do
    let april = addGregorianMonthsClip 1 day
        aprilMonth = dayToYearMonth april
        editViewingMarch w txId fields =
          w.formFrom "http://localhost:8080/transactions?month=2026-03" ("/transactions/" <> showBytes (idKeyInt64 txId) <> "/edit-spending") fields >>= expectOk

    it "raises nothing when that month stays healthy" $ withGoal 5000 $ \w -> do
      withDbConn w.pool $ \conn -> setAssignment conn w.groceries.id ym (cents 1500)
      txId <- seedSpendingOn april w w.groceries.id (-100)
      editViewingMarch w txId (spendingFields w w.groceries.id day 100)
      readIORef w.events `shouldReturn` []

    it "reports the carried debt that a refund no longer covers" $ withWorld $ \w -> do
      withDbConn w.pool $ \conn -> do
        setAssignment conn w.groceries.id ym (cents 0)
        setCategoryRolloverPolicy conn w.groceries.id (Just CarryCategoryDebt) Nothing
      _ <- seedSpending w w.groceries.id (-2000)
      refund <- seedSpendingOn april w w.groceries.id 2500
      editViewingMarch w refund (spendingFields w w.leisure.id day (-2500))
      readIORef w.events `shouldReturn` [CategoryOverspentEvent aprilMonth w.groceries.id "Groceries" (cents 2000) (cents 0)]

  describe "where moved money comes from" $ do
    let move w source = w.json "/api/v1/budget/2026-03/move" (toJSON (MoveMoneyRequest source (idKeyInt64 w.leisure.id) 300))
        cover w source =
          w.tool "cover_overspent_envelope" $
            object ["month" .= ("2026-03" :: Text), "from" .= source, "toCategoryId" .= idKeyInt64 w.leisure.id, "amountCents" .= (300 :: Int)]
        moveForm w source =
          w.form "/budget/move" [("moveMonth", "2026-03"), ("moveFrom", encodeUtf8 source), ("moveToCategoryId", showBytes (idKeyInt64 w.leisure.id)), ("moveAmount", "3.00")]

    forM_
      [ ("HTML", \w source -> moveForm w source >>= expectOk)
      , ("/api/v1", \w source -> move w source >>= expectOk)
      , ("--mcp", \w source -> cover w source >>= expectToolOk)
      ]
      $ \(surface, run) ->
        it ("\"rta\" and \"category:<id>\" are understood by " <> surface) $ do
          let assignedAfter source = withWorld $ \w -> do
                () <- run w (source w)
                rows <- withDbConn w.pool listAllAssignments
                pure [(a.categoryId == w.leisure.id, centsValue a.amount) | a <- rows]
          assignedAfter (const "rta") >>= (`shouldMatchList` [(False, 1000), (True, 300)])
          assignedAfter (\w -> "category:" <> showText (idKeyInt64 w.groceries.id)) >>= (`shouldMatchList` [(False, 700), (True, 300)])

    it "a bare category id stays accepted by /api/v1 and --mcp, and both refuse the same garbage" $ withWorld $ \w -> do
      let bare = showText (idKeyInt64 w.groceries.id)
      (simpleStatus <$> move w bare) `shouldReturn` status200
      cover w bare >>= expectToolOk
      forM_ ["", "category:", "category:0", "category:-1", "group:1", "RTA", "0"] $ \garbage -> do
        (simpleStatus <$> move w garbage) `shouldReturn` status422
        cover w garbage >>= expectToolError

-- * Helpers

ledger :: World -> IO [Transaction]
ledger w = withDbConn w.pool listAllTransactions

lowEvents :: World -> IO [WebhookEvent]
lowEvents w = filter isLow <$> readIORef w.events
  where
    isLow EnvelopeLowEvent {} = True
    isLow _ = False

-- | @groceries@ at this balance, against a goal whose 20% is 10.00.
lowAt :: World -> Int64 -> WebhookEvent
lowAt w balance = EnvelopeLowEvent ym w.groceries.id "Groceries" (cents balance) (cents 1000)

-- | Written straight to the database, so it raises no event itself.
-- Signed: negative is an expense, positive a refund.
seedSpending :: World -> CategoryId -> Int64 -> IO TransactionId
seedSpending = seedSpendingOn day

seedSpendingOn :: Day -> World -> CategoryId -> Int64 -> IO TransactionId
seedSpendingOn onDay w cid signedCents = do
  tx <- expectRight =<< withDbConn w.pool (\conn -> insertSpending conn w.account onDay shop Uncleared (TransactionLine cid (cents signedCents) :| []) Nothing)
  pure tx.id

addRule :: World -> Text -> PayeeRuleAction -> IO ()
addRule w payee action =
  void (expectRight =<< withDbConn w.pool (\conn -> insertPayeeRule conn (PayeeRuleDraft payee MatchContains action 0)))

editSpending :: World -> TransactionId -> [(BS.ByteString, BS.ByteString)] -> IO ()
editSpending w txId fields = w.form ("/transactions/" <> showBytes (idKeyInt64 txId) <> "/edit-spending") fields >>= expectOk

spendingFields :: World -> CategoryId -> Day -> Int64 -> [(BS.ByteString, BS.ByteString)]
spendingFields w cid onDay amount =
  [ ("accountId", showBytes (idKeyInt64 w.account))
  , ("date", showBytes onDay)
  , ("payee", encodeUtf8 shop)
  , ("lineCategoryId", showBytes (idKeyInt64 cid))
  , ("lineAmount", euros amount)
  ]

inflowFields :: World -> BS.ByteString -> [(BS.ByteString, BS.ByteString)]
inflowFields w amount =
  [("accountId", showBytes (idKeyInt64 w.account)), ("date", showBytes day), ("payee", "Salary"), ("amount", amount)]

quickExpense :: World -> CategoryId -> Int64 -> Value
quickExpense w cid amount =
  object ["accountId" .= idKeyInt64 w.account, "date" .= day, "payee" .= shop, "categoryId" .= idKeyInt64 cid, "amountCents" .= amount]

spendingRequest :: World -> CategoryId -> Int64 -> CreateTransactionRequest
spendingRequest w cid signedCents = createRequest w shop "spending" Nothing (Just [NewTransactionLineDto (idKeyInt64 cid) signedCents])

inflowRequest :: World -> Int64 -> CreateTransactionRequest
inflowRequest w amount = createRequest w "Salary" "inflow" (Just amount) Nothing

createRequest :: World -> Text -> Text -> Maybe Int64 -> Maybe [NewTransactionLineDto] -> CreateTransactionRequest
createRequest w payee kind amountCents requestLines =
  CreateTransactionRequest
    { accountId = idKeyInt64 w.account
    , date = day
    , payee = payee
    , kind = kind
    , status = Nothing
    , amountCents = amountCents
    , lines = requestLines
    , toAccountId = Nothing
    , idempotencyKey = Nothing
    }

syncRow :: World -> Text -> Int64 -> ExternalBankTxDto
syncRow w = syncRowFor w.account

syncRowFor :: AccountId -> Text -> Int64 -> ExternalBankTxDto
syncRowFor account payee amount =
  ExternalBankTxDto
    { iban = Nothing
    , accountId = Just (idKeyInt64 account)
    , bookingDate = day
    , amountCents = amount
    , payee = payee
    , remittance = Nothing
    , bankRef = Nothing
    }

-- | Posts every @(hash, signed euros, action)@ as a checked row of one
-- @\/import\/commit@.
commitRows :: World -> [(BS.ByteString, BS.ByteString, BS.ByteString)] -> IO SResponse
commitRows w rows =
  w.form "/import/commit" $
    [("targetAccountId", showBytes (idKeyInt64 w.account)), ("rowCount", showBytes (length rows))]
      ++ concat (zipWith fields [0 :: Int ..] rows)
  where
    fields i (hash, amount, action) =
      [ ("row" <> showBytes i <> "_" <> key, value)
      | (key, value) <- [("selected", "on"), ("date", showBytes day), ("amount", amount), ("payee", "Statement row"), ("hash", hash), ("action", action)]
      ]

expectOk :: SResponse -> IO ()
expectOk resp
  | statusIsSuccessful (simpleStatus resp) = pure ()
  | otherwise = expectationFailure ("expected a 2xx, got " <> show (simpleStatus resp) <> ": " <> show (LBS.take 400 (simpleBody resp)))

expectToolOk, expectToolError :: BS.ByteString -> IO ()
expectToolOk = (`shouldSatisfy` BS.isInfixOf "\"isError\":false")
expectToolError = (`shouldSatisfy` BS.isInfixOf "\"isError\":true")

-- | @-2500@ as @"-25.00"@.
euros :: Int64 -> BS.ByteString
euros amount = sign <> showBytes whole <> "." <> (if fraction < 10 then "0" else "") <> showBytes fraction
  where
    sign = if amount < 0 then "-" else ""
    (whole, fraction) = abs amount `divMod` 100

showBytes :: Show a => a -> BS.ByteString
showBytes = encodeUtf8 . showText

showText :: Show a => a -> Text
showText = Text.pack . show

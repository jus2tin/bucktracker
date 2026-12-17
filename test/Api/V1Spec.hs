-- | Track 9 Step API-2's @\/api\/v1\/*@ plugin surface
-- (@docs\/phases\/track-api-json-plugins-spec.md@ §3): Bearer
-- authentication (missing\/invalid\/revoked\/under-scoped), every
-- curated endpoint's happy path, the @POST \/api\/v1\/transactions@
-- idempotency-key replay, the @POST \/api\/v1\/import\/sync@
-- dedup + payee-rule auto-categorization, and @\/api\/v1\/openapi.json@
-- itself. Seeds its fixtures directly through "Db.*" (via
-- 'Api.Setup.withRawTestAppAndPool''s own 'Db.Handle.DbPool') rather
-- than through HTTP, since there is no @\/accounts@\/@\/categories@ HTML
-- flow this module is responsible for exercising — only @\/api\/v1\/*@
-- itself.
module Api.V1Spec (spec) where

import Api.Auth.Token (createApiToken)
import Api.Setup (localToday, withRawTestAppAndPool)
import Api.V1.Dto
import Autodocodec (HasCodec, eitherDecodeJSONViaCodec, encodeJSONViaCodec)
import Control.Monad (foldM, forM_, void)
import Data.Aeson (Value (Array, Bool, Object, String), eitherDecode, encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Proxy (Proxy (Proxy))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (Day, UTCTime (UTCTime), addGregorianMonthsClip, fromGregorian, secondsToDiffTime)
import Db.Account (insertAccount)
import Db.Account.Internal (archiveAccount)
import Db.ApiToken (revokeApiToken)
import Db.Category (insertCategory, insertCategoryGroup)
import Db.Category.Internal (archiveCategory)
import Db.Handle (DbPool, withDbConn)
import Db.PayeeRule (insertPayeeRule)
import Db.Setup (expectRight)
import Db.Transaction (listAllTransactions)
import Domain.ApiToken (TokenScope (..))
import Domain.Gen ()
import Domain.Id (CategoryId (CategoryId), IdKey (idKeyInt64))
import Domain.Import.Rules (PayeeMatchMode (MatchContains), PayeeRuleAction (ActionCategory), PayeeRuleDraft (..))
import Domain.Types (AccountType (Checking), dayToYearMonth, yearMonthToText)
import Network.HTTP.Types
  ( Header
  , hAuthorization
  , hContentType
  , hHost
  , methodGet
  , methodPost
  , status200
  , status401
  , status403
  , status404
  , status409
  , status422
  )
import Network.Wai (Application, Request, defaultRequest, requestHeaders, requestMethod, requestHeaderHost)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleBody, simpleHeaders, simpleStatus), runSession, setPath, srequest)
import Test.Hspec
import Test.QuickCheck hiding (elements, label)

spec :: Spec
spec = describe "Api.V1 (/api/v1/* plugin surface, Track 9 Step API-2)" $ do
  describe "DTO codecs: decodeJSON . encodeJSON == Right (AUDIT-43)" $ do
    it "AccountDto" $ codecRoundTrips $
      AccountDto <$> arbitrary <*> genText <*> genText <*> arbitrary <*> arbitrary <*> arbitrary <*> genMaybe genInstant <*> arbitrary
    it "TransactionDto" $ codecRoundTrips $
      TransactionDto <$> arbitrary <*> arbitrary <*> arbitrary <*> genText <*> genText <*> genText <*> arbitrary
        <*> listOf (TransactionLineDto <$> arbitrary <*> arbitrary) <*> arbitrary
    it "CreateTransactionRequest" $ codecRoundTrips $
      CreateTransactionRequest <$> arbitrary <*> arbitrary <*> genText <*> genText <*> genMaybe genText <*> arbitrary
        <*> genMaybe (listOf (NewTransactionLineDto <$> arbitrary <*> arbitrary)) <*> arbitrary <*> genMaybe genText
    it "ExternalBankTxDto" $ codecRoundTrips $
      ExternalBankTxDto <$> genMaybe genText <*> arbitrary <*> arbitrary <*> arbitrary <*> genText <*> genMaybe genText <*> genMaybe genText
    it "MoveMoneyRequest" $ codecRoundTrips $
      MoveMoneyRequest <$> genText <*> arbitrary <*> arbitrary
    it "MonthlyBudgetDto" $ codecRoundTrips $
      MonthlyBudgetDto <$> genText <*> arbitrary <*> listOf genCategoryBudget

  describe "Bearer auth" $ do
    it "rejects a request with no Authorization header at all with 401" $
      withFixture $ \app _ _ _ _ -> do
        resp <- get1 app "/api/v1/accounts" []
        simpleStatus resp `shouldBe` status401

    it "rejects a well-formed but unknown token with 401" $
      withFixture $ \app _ _ _ _ -> do
        resp <- get1 app "/api/v1/accounts" [bearer "bt_pat_0000000000000000000000000000000000000000000000000000000000000000"]
        simpleStatus resp `shouldBe` status401

    it "rejects a revoked token with 401, even though it authenticated fine right up until the revoke" $
      withRawTestAppAndPool $ \(_csrf, app, pool) -> do
        rawTok <- withDbConn pool $ \conn -> do
          (rawTok, tok) <- createApiToken conn "Soon Revoked" (Set.singleton ScopeReadLedger) >>= expectRight
          revokeApiToken conn tok.id
          pure rawTok
        resp <- get1 app "/api/v1/accounts" [bearer rawTok]
        simpleStatus resp `shouldBe` status401

    it "rejects a read-scoped token on a write endpoint with 403 (never 401 — the token itself authenticates fine)" $
      withFixture $ \app accId _catId readTok _writeTok -> do
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer readTok] (encode (inflowBody accId today "scope-check"))
        simpleStatus resp `shouldBe` status403

    it "accepts a correctly-scoped token with 200" $
      withFixture $ \app _accId _catId readTok _writeTok -> do
        resp <- get1 app "/api/v1/accounts" [bearer readTok]
        simpleStatus resp `shouldBe` status200
        AccountsResponseDto accounts <- expectRight (eitherDecode (simpleBody resp))
        map (.name) accounts `shouldBe` ["Checking"]

    it "AUDIT-42: answers a POST with no Authorization header with a 401 JSON challenge, never the browser's 403 CSRF page" $
      withFixtureAndPool $ \pool app accId _catId _writeTok -> do
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [] (encode (inflowBody accId today "no-auth"))
        simpleStatus resp `shouldBe` status401
        fmap (BS.isPrefixOf "application/json") (lookup hContentType (simpleHeaders resp)) `shouldBe` Just True
        lookup "WWW-Authenticate" (simpleHeaders resp) `shouldBe` Just "Bearer"
        rowCount pool `shouldReturn` 0

    it "AUDIT-42: an unknown token's 401 carries WWW-Authenticate: Bearer too" $
      withFixture $ \app _ _ _ _ -> do
        resp <- get1 app "/api/v1/accounts" [bearer "bt_pat_unknown"]
        simpleStatus resp `shouldBe` status401
        lookup "WWW-Authenticate" (simpleHeaders resp) `shouldBe` Just "Bearer"

    forM_ ["bearer ", "BEARER "] $ \scheme ->
      it ("AUDIT-42: matches the auth scheme case-insensitively (" <> show scheme <> "), on reads and writes alike") $
        withFixture $ \app accId _catId _readTok writeTok -> do
          today <- localToday
          let auth = (hAuthorization, scheme <> TextEncoding.encodeUtf8 writeTok)
          getResp <- get1 app "/api/v1/accounts" [auth]
          simpleStatus getResp `shouldBe` status200
          postResp <- postJson app "/api/v1/transactions" [auth] (encode (inflowBody accId today "scheme-case"))
          simpleStatus postResp `shouldBe` status200

  describe "AUDIT-42: invalid transaction input is a 422 with nothing written, never a 500" $ do
    let validDay = fromGregorian 2026 1 15
        badInflows :: [(String, Day, Text, Int64)]
        badInflows =
          [ ("a 161-character payee", validDay, Text.replicate 161 "x", 100)
          , ("a payee containing NUL", validDay, "Sal\0ary", 100)
          , ("a date before 1900", fromGregorian 1899 12 31, "Salary", 100)
          , ("a date after 2200", fromGregorian 2201 1 1, "Salary", 100)
          , ("amountCents 0", validDay, "Salary", 0)
          ]
    forM_ badInflows $ \(label, day, payee, amountCents) ->
      it ("POST /api/v1/transactions rejects " <> label) $
        withFixtureAndPool $ \pool app accId _catId writeTok -> do
          resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowOf accId day payee amountCents))
          simpleStatus resp `shouldBe` status422
          rowCount pool `shouldReturn` 0

    it "POST /api/v1/transactions rejects a spending line of 0 cents" $
      withFixtureAndPool $ \pool app accId catId writeTok -> do
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (spendingBodyZeroLine accId catId today))
        simpleStatus resp `shouldBe` status422
        rowCount pool `shouldReturn` 0

    let badRows :: [(String, Day, Text, Int64)]
        badRows =
          [ ("an over-long payee", validDay, "Albert Heijn" <> Text.replicate 161 "x", -1500)
          , ("a payee containing a control character", validDay, "Albert\0 Heijn", -1500)
          , ("a date before 1900", fromGregorian 1899 12 31, "Albert Heijn", -1500)
          , ("amountCents 0", validDay, "Albert Heijn", 0)
          ]
    forM_ badRows $ \(label, day, payee, amountCents) ->
      it ("POST /api/v1/import/sync rejects the whole batch when one row has " <> label) $
        withFixtureAndPool $ \pool app accId _catId writeTok -> do
          resp <- postJson app "/api/v1/import/sync" [bearer writeTok] (encode [externalTx accId validDay, externalTxOf accId day payee amountCents])
          simpleStatus resp `shouldBe` status422
          rowCount pool `shouldReturn` 0

  describe "GET /api/v1/transactions month scope (AUDIT-42)" $ do
    it "?q= without ?month= finds a match from a prior month" $
      withFixture $ \app accId _catId _readTok writeTok -> do
        past <- addGregorianMonthsClip (-2) <$> localToday
        created <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (pastItemBody accId past))
        simpleStatus created `shouldBe` status200
        page <- getPage app "/api/v1/transactions?q=PastItem" writeTok
        map (.payee) page.items `shouldBe` ["PastItem"]

    it "an explicit ?month= still wins over ?q=, and a blank ?q= doesn't widen the search" $
      withFixture $ \app accId _catId _readTok writeTok -> do
        today <- localToday
        _ <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (pastItemBody accId (addGregorianMonthsClip (-2) today)))
        scoped <- getPage app ("/api/v1/transactions?q=PastItem&month=" <> monthPathOf today) writeTok
        scoped.totalMatches `shouldBe` 0
        blank <- getPage app "/api/v1/transactions?q=" writeTok
        blank.totalMatches `shouldBe` 0

  describe "GET /api/v1/accounts" $
    it "reports the seeded account's balance as 0 before any transaction" $
      withFixture $ \app accId _catId _readTok writeTok -> do
        resp <- get1 app "/api/v1/accounts" [bearer writeTok]
        AccountsResponseDto [acc] <- expectRight (eitherDecode (simpleBody resp))
        acc.id `shouldBe` accId
        acc.balanceCents `shouldBe` 0
        acc.archived `shouldBe` False

  describe "GET /api/v1/budget/:month" $
    it "lists the seeded category at 0 available before any assignment" $
      withFixture $ \app _accId catId _readTok writeTok -> do
        today <- localToday
        resp <- get1 app ("/api/v1/budget/" <> monthPathOf today) [bearer writeTok]
        simpleStatus resp `shouldBe` status200
        MonthlyBudgetDto {categories = cats} <- expectRight (eitherDecode (simpleBody resp))
        case filter ((== catId) . (.categoryId)) cats of
          [cb] -> do
            cb.availableCents `shouldBe` 0
            cb.assignedCents `shouldBe` 0
          other -> expectationFailure ("expected exactly one matching category, got " <> show (length other))

  describe "POST /api/v1/transactions" $ do
    it "creates an inflow and returns it" $
      withFixture $ \app accId _catId _readTok writeTok -> do
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowBody accId today "inflow-1"))
        simpleStatus resp `shouldBe` status200
        tx <- expectRight (eitherDecode (simpleBody resp) :: Either String TransactionDto)
        tx.kind `shouldBe` "inflow"
        tx.amountCents `shouldBe` 100000

    it "replays the same idempotencyKey as the exact same transaction instead of creating a second one" $
      withFixture $ \app accId _catId _readTok writeTok -> do
        today <- localToday
        resp1 <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowBody accId today "replay-key"))
        resp2 <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowBody accId today "replay-key"))
        tx1 <- expectRight (eitherDecode (simpleBody resp1) :: Either String TransactionDto)
        tx2 <- expectRight (eitherDecode (simpleBody resp2) :: Either String TransactionDto)
        tx2.id `shouldBe` tx1.id
        listResp <- get1 app "/api/v1/transactions" [bearer writeTok]
        TransactionsPageDto {totalMatches = n} <- expectRight (eitherDecode (simpleBody listResp))
        n `shouldBe` 1

    it "treats a blank/whitespace-only idempotencyKey as absent, never deduping two otherwise-identical posts against each other (Track 9 Step API-2)" $
      withFixture $ \app accId _catId _readTok writeTok -> do
        today <- localToday
        resp1 <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowBody accId today "   "))
        resp2 <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowBody accId today ""))
        tx1 <- expectRight (eitherDecode (simpleBody resp1) :: Either String TransactionDto)
        tx2 <- expectRight (eitherDecode (simpleBody resp2) :: Either String TransactionDto)
        tx2.id `shouldNotBe` tx1.id
        listResp <- get1 app "/api/v1/transactions" [bearer writeTok]
        TransactionsPageDto {totalMatches = n} <- expectRight (eitherDecode (simpleBody listResp))
        n `shouldBe` 2

    it "creates a spending transaction with its one line" $
      withFixture $ \app accId catId _readTok writeTok -> do
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (spendingBody accId catId today))
        simpleStatus resp `shouldBe` status200
        tx <- expectRight (eitherDecode (simpleBody resp) :: Either String TransactionDto)
        tx.kind `shouldBe` "spending"
        tx.amountCents `shouldBe` (-2500)
        map (.categoryId) tx.lines `shouldBe` [catId]

    it "rejects an unknown kind with 422" $
      withFixture $ \app accId _catId _readTok writeTok -> do
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (bogusKindBody accId today))
        simpleStatus resp `shouldBe` status422

  describe "POST /api/v1/transactions honest 404/409 status codes (AUDIT-45-F3)" $ do
    it "an unknown accountId is a 404, with nothing written" $
      withFixtureAndPool $ \pool app _accId _catId writeTok -> do
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowOf 999999 today "Ghost" 100))
        simpleStatus resp `shouldBe` status404
        rowCount pool `shouldReturn` 0

    it "a spending line against an archived category is a 409, with nothing written" $
      withRawTestAppAndPool $ \(_csrf, app, pool) -> do
        (accId, catId, writeTok) <- withDbConn pool $ \conn -> do
          acc <- expectRight =<< insertAccount conn "Checking" Checking ""
          grp <- expectRight =<< insertCategoryGroup conn "Everyday"
          cat <- expectRight =<< insertCategory conn grp.id "Groceries"
          archiveCategory conn cat.id
          (writeTok, _) <- createApiToken conn "Write Token" (Set.fromList [minBound .. maxBound]) >>= expectRight
          pure (idKeyInt64 acc.id, idKeyInt64 cat.id, writeTok)
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (spendingBody accId catId today))
        simpleStatus resp `shouldBe` status409
        rowCount pool `shouldReturn` 0

    it "a transaction against an archived account is a 409, with nothing written" $
      withRawTestAppAndPool $ \(_csrf, app, pool) -> do
        (accId, writeTok) <- withDbConn pool $ \conn -> do
          acc <- expectRight =<< insertAccount conn "Old Checking" Checking ""
          archiveAccount conn acc.id
          (writeTok, _) <- createApiToken conn "Write Token" (Set.fromList [minBound .. maxBound]) >>= expectRight
          pure (idKeyInt64 acc.id, writeTok)
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowOf accId today "Ghost" 100))
        simpleStatus resp `shouldBe` status409
        rowCount pool `shouldReturn` 0

    it "rejects a spending request missing lines with 422" $
      withFixture $ \app accId _catId _readTok writeTok -> do
        today <- localToday
        resp <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (spendingBodyMissingLines accId today))
        simpleStatus resp `shouldBe` status422

  describe "POST /api/v1/import/sync" $ do
    it "imports a new row, auto-categorizes it via a matching payee rule, and dedups a resubmit" $
      withFixtureAndRule $ \app accId catId writeTok -> do
        today <- localToday
        let payload = encode [externalTx accId today]
        resp1 <- postJson app "/api/v1/import/sync" [bearer writeTok] payload
        simpleStatus resp1 `shouldBe` status200
        r1 <- expectRight (eitherDecode (simpleBody resp1) :: Either String ImportSyncResponse)
        r1.imported `shouldBe` 1
        r1.skippedDuplicates `shouldBe` 0

        resp2 <- postJson app "/api/v1/import/sync" [bearer writeTok] payload
        r2 <- expectRight (eitherDecode (simpleBody resp2) :: Either String ImportSyncResponse)
        r2.imported `shouldBe` 0
        r2.skippedDuplicates `shouldBe` 1

        listResp <- get1 app "/api/v1/transactions" [bearer writeTok]
        page <- expectRight (eitherDecode (simpleBody listResp) :: Either String TransactionsPageDto)
        case page.items of
          [tx] -> do
            tx.kind `shouldBe` "spending"
            map (.categoryId) tx.lines `shouldBe` [catId]
          other -> expectationFailure ("expected exactly one imported transaction, got " <> show (length other))

    it "counts a row with no resolvable account or IBAN toward unmatchedForReview, not imported — even with a matching payee rule" $
      withFixtureAndRule $ \app _accId _catId writeTok -> do
        today <- localToday
        let unresolvable =
              ExternalBankTxDto
                { iban = Nothing
                , accountId = Nothing
                , bookingDate = today
                , amountCents = -1500
                , payee = "Albert Heijn"
                , remittance = Just "Weekly groceries"
                , bankRef = Just "REF-1"
                }
        resp <- postJson app "/api/v1/import/sync" [bearer writeTok] (encode [unresolvable])
        r <- expectRight (eitherDecode (simpleBody resp) :: Either String ImportSyncResponse)
        r.imported `shouldBe` 0
        r.unmatchedForReview `shouldBe` 1

    it "counts a row naming an archived account's id toward unmatchedForReview, never posting into it (Track 9 Step API-2)" $
      withFixtureAndArchivedAccount $ \app archivedAccId writeTok -> do
        today <- localToday
        let row =
              ExternalBankTxDto
                { iban = Nothing
                , accountId = Just archivedAccId
                , bookingDate = today
                , amountCents = -1500
                , payee = "Albert Heijn"
                , remittance = Just "Weekly groceries"
                , bankRef = Just "REF-1"
                }
        resp <- postJson app "/api/v1/import/sync" [bearer writeTok] (encode [row])
        r <- expectRight (eitherDecode (simpleBody resp) :: Either String ImportSyncResponse)
        r.imported `shouldBe` 0
        r.unmatchedForReview `shouldBe` 1

  describe "POST /api/v1/budget/:month/move" $ do
    it "moves money from Ready to Assign into a category" $
      withFixture $ \app accId catId _readTok writeTok -> do
        today <- localToday
        _ <- postJson app "/api/v1/transactions" [bearer writeTok] (encode (inflowBody accId today "fund-rta"))
        moveResp <-
          postJson
            app
            ("/api/v1/budget/" <> monthPathOf today <> "/move")
            [bearer writeTok]
            (encode (MoveMoneyRequest "rta" catId 5000))
        simpleStatus moveResp `shouldBe` status200
        AckDto ok <- expectRight (eitherDecode (simpleBody moveResp))
        ok `shouldBe` True

        budgetResp <- get1 app ("/api/v1/budget/" <> monthPathOf today) [bearer writeTok]
        MonthlyBudgetDto {categories = cats} <- expectRight (eitherDecode (simpleBody budgetResp))
        case filter ((== catId) . (.categoryId)) cats of
          [cb] -> cb.assignedCents `shouldBe` 5000
          other -> expectationFailure ("expected exactly one matching category, got " <> show (length other))

    it "rejects a negative amountCents with 422" $
      withFixture $ \app _accId catId _readTok writeTok -> do
        today <- localToday
        resp <- postJson app ("/api/v1/budget/" <> monthPathOf today <> "/move") [bearer writeTok] (encode (MoveMoneyRequest "rta" catId (-100)))
        simpleStatus resp `shouldBe` status422

  describe "GET /api/v1/reports/summary" $
    it "returns a 12-point net worth series" $
      withFixture $ \app _accId _catId _readTok writeTok -> do
        resp <- get1 app "/api/v1/reports/summary" [bearer writeTok]
        simpleStatus resp `shouldBe` status200
        ReportsSummaryDto {netWorth = nw} <- expectRight (eitherDecode (simpleBody resp))
        length nw `shouldBe` 12

  describe "GET /api/v1/openapi.json" $ do
    it "AUDIT-44: declares Bearer auth, and requires it on every operation" $
      withOpenApi $ \doc -> do
        at ["components", "securitySchemes", "BearerAuth", "type"] doc `shouldBe` Just "http"
        at ["components", "securitySchemes", "BearerAuth", "scheme"] doc `shouldBe` Just "bearer"
        length (operations doc) `shouldBe` 7
        forM_ (operations doc) $ \(name, operation) ->
          (name, at ["security"] operation) `shouldBe` (name, Just (toJSON [object ["BearerAuth" .= ([] :: [Text])]]))

    it "AUDIT-44: gives every POST a required body schema, and examples its own codec accepts" $
      withOpenApi $ \doc -> do
        let body path = at ["paths", path, "post", "requestBody"] doc
            media path = at ["content", "application/json"] =<< body path
            fieldsOf path = keysOf <$> (at ["schema", "properties"] =<< media path)
        forM_ ["/api/v1/transactions", "/api/v1/import/sync", "/api/v1/budget/{month}/move"] $ \path ->
          (at ["required"] =<< body path) `shouldBe` Just (Bool True)
        fieldsOf "/api/v1/transactions"
          `shouldBe` Just (Set.fromList ["accountId", "date", "payee", "kind", "status", "amountCents", "lines", "toAccountId", "idempotencyKey"])
        fieldsOf "/api/v1/budget/{month}/move" `shouldBe` Just (Set.fromList ["from", "toCategoryId", "amountCents"])
        (at ["schema", "type"] =<< media "/api/v1/import/sync") `shouldBe` Just "array"
        length (examplesOf (media "/api/v1/transactions")) `shouldBe` 4
        mapM_ (acceptedBy (Proxy @CreateTransactionRequest)) (examplesOf (media "/api/v1/transactions"))
        length (examplesOf (media "/api/v1/import/sync")) `shouldBe` 1
        mapM_ (acceptedBy (Proxy @[ExternalBankTxDto])) (examplesOf (media "/api/v1/import/sync"))
        length (examplesOf (media "/api/v1/budget/{month}/move")) `shouldBe` 2
        mapM_ (acceptedBy (Proxy @MoveMoneyRequest)) (examplesOf (media "/api/v1/budget/{month}/move"))

    it "AUDIT-44: documents the sign of a line amount, and leaves no schema reference dangling" $
      withOpenApi $ \doc -> do
        let description = textOf =<< at ["components", "schemas", "NewTransactionLine", "properties", "amountCents", "description"] doc
        description `shouldSatisfy` maybe False (\d -> all (`Text.isInfixOf` d) ["negative", "expense", "positive", "refund"])
        let schemaNames = maybe Set.empty keysOf (at ["components", "schemas"] doc)
        Set.fromList (references doc) `shouldSatisfy` (`Set.isSubsetOf` Set.map ("#/components/schemas/" <>) schemaNames)

    it "AUDIT-44: lists the query and path parameters" $
      withOpenApi $ \doc -> do
        let parameters path method = maybe [] elements (at ["paths", path, method, "parameters"] doc)
            summary p = (textOf =<< at ["name"] p, textOf =<< at ["in"] p)
        map summary (parameters "/api/v1/transactions" "get")
          `shouldMatchList` [(Just name, Just "query") | name <- ["month", "account", "category", "status", "q", "page", "pageSize"]]
        forM_ [("/api/v1/budget/{month}", "get"), ("/api/v1/budget/{month}/move", "post")] $ \(path, method) -> do
          map summary (parameters path method) `shouldBe` [(Just "month", Just "path")]
          map (at ["required"]) (parameters path method) `shouldBe` [Just (Bool True)]

    it "is public (no Bearer needed), valid JSON, and lists every curated /api/v1/* path" $
      withFixture $ \app _accId _catId _readTok _writeTok -> do
        resp <- get1 app "/api/v1/openapi.json" []
        simpleStatus resp `shouldBe` status200
        lookup hContentType (simpleHeaders resp) `shouldBe` Just "application/json;charset=utf-8"
        doc <- expectRight (eitherDecode (simpleBody resp) :: Either String Value)
        containsEveryPath doc

containsEveryPath :: Value -> IO ()
containsEveryPath v = mapM_ checkPath paths
  where
    paths =
      [ "/api/v1/accounts"
      , "/api/v1/budget/{month}"
      , "/api/v1/transactions"
      , "/api/v1/import/sync"
      , "/api/v1/budget/{month}/move"
      , "/api/v1/reports/summary"
      ]
    rendered = LBS.toStrict (encode v)
    checkPath p
      | TextEncoding.encodeUtf8 p `BS.isInfixOf` rendered = pure ()
      | otherwise = expectationFailure ("openapi.json is missing path " <> show p)

-- * Digging through the decoded OpenAPI document

withOpenApi :: (Value -> IO ()) -> IO ()
withOpenApi check = withFixture $ \app _ _ _ _ -> do
  resp <- get1 app "/api/v1/openapi.json" []
  check =<< expectRight (eitherDecode (simpleBody resp))

at :: [Text] -> Value -> Maybe Value
at path v = foldM step v path
  where
    step (Object o) key = KeyMap.lookup (Key.fromText key) o
    step _ _ = Nothing

keysOf :: Value -> Set.Set Text
keysOf (Object o) = Set.fromList (map Key.toText (KeyMap.keys o))
keysOf _ = Set.empty

elements :: Value -> [Value]
elements (Array xs) = toList xs
elements (Object o) = KeyMap.elems o
elements _ = []

textOf :: Value -> Maybe Text
textOf (String t) = Just t
textOf _ = Nothing

-- | Every @(path, method)@ operation in the document.
operations :: Value -> [((Text, Text), Value)]
operations doc =
  [ ((path, method), operation)
  | path <- maybe [] (Set.toList . keysOf) (at ["paths"] doc)
  , method <- ["get", "post"]
  , Just operation <- [at ["paths", path, method] doc]
  ]

examplesOf :: Maybe Value -> [Value]
examplesOf media = [v | Just examples <- [at ["examples"] =<< media], e <- elements examples, Just v <- [at ["value"] e]]

references :: Value -> [Text]
references v = [r | Just (String r) <- [at ["$ref"] v]] ++ concatMap references (elements v)

acceptedBy :: forall a. HasCodec a => Proxy a -> Value -> Expectation
acceptedBy _ documented = case eitherDecodeJSONViaCodec (encode documented) :: Either String a of
  Right _ -> pure ()
  Left err -> expectationFailure ("a documented example does not decode: " <> err)

-- * Fixture

-- | Every ordinary test: one on-budget account, one category, and two
-- tokens (read-only, and every scope) — see the module header for why
-- fixtures are seeded directly through "Db.*" rather than HTTP.
withFixture :: (Application -> Int64 -> Int64 -> Text -> Text -> IO ()) -> IO ()
withFixture action = withFixtures (const action)

-- | 'withFixtureAndRule' plus the backing pool, for a test asserting how
-- many rows were (not) persisted.
withFixtureAndPool :: (DbPool -> Application -> Int64 -> Int64 -> Text -> IO ()) -> IO ()
withFixtureAndPool action =
  withFixtures $ \pool app accId catId _readTok writeTok -> do
    withDbConn pool $ \conn ->
      void (expectRight =<< insertPayeeRule conn (PayeeRuleDraft "Albert Heijn" MatchContains (ActionCategory (CategoryId catId)) 0))
    action pool app accId catId writeTok

-- | Every persisted transaction, whatever its month.
rowCount :: DbPool -> IO Int
rowCount pool = length <$> withDbConn pool listAllTransactions

withFixtures :: (DbPool -> Application -> Int64 -> Int64 -> Text -> Text -> IO ()) -> IO ()
withFixtures action =
  withRawTestAppAndPool $ \(_csrf, app, pool) ->
    withDbConn pool $ \conn -> do
      acc <- expectRight =<< insertAccount conn "Checking" Checking ""
      grp <- expectRight =<< insertCategoryGroup conn "Everyday"
      cat <- expectRight =<< insertCategory conn grp.id "Groceries"
      (readTok, _) <- createApiToken conn "Read Token" (Set.singleton ScopeReadLedger) >>= expectRight
      (writeTok, _) <- createApiToken conn "Write Token" (Set.fromList [minBound .. maxBound]) >>= expectRight
      action pool app (idKeyInt64 acc.id) (idKeyInt64 cat.id) readTok writeTok

-- | Like 'withFixture', plus a payee rule matching @"Albert Heijn"@ to
-- the seeded category — only the import\/sync auto-categorization test
-- needs this extra row, so it isn't part of every fixture.
withFixtureAndRule :: (Application -> Int64 -> Int64 -> Text -> IO ()) -> IO ()
withFixtureAndRule action =
  withRawTestAppAndPool $ \(_csrf, app, pool) ->
    withDbConn pool $ \conn -> do
      acc <- expectRight =<< insertAccount conn "Checking" Checking ""
      grp <- expectRight =<< insertCategoryGroup conn "Everyday"
      cat <- expectRight =<< insertCategory conn grp.id "Groceries"
      _ <- expectRight =<< insertPayeeRule conn (PayeeRuleDraft "Albert Heijn" MatchContains (ActionCategory cat.id) 0)
      (_readTok, _) <- createApiToken conn "Read Token" (Set.singleton ScopeReadLedger) >>= expectRight
      (writeTok, _) <- createApiToken conn "Write Token" (Set.fromList [minBound .. maxBound]) >>= expectRight
      action app (idKeyInt64 acc.id) (idKeyInt64 cat.id) writeTok

-- | Like 'withFixtureAndRule', but for the Track 9 Step API-2 "archived
-- accounts don't count as a resolvable @importSyncHandler@ target"
-- regression: one archived account, no categories\/rules needed.
withFixtureAndArchivedAccount :: (Application -> Int64 -> Text -> IO ()) -> IO ()
withFixtureAndArchivedAccount action =
  withRawTestAppAndPool $ \(_csrf, app, pool) ->
    withDbConn pool $ \conn -> do
      acc <- expectRight =<< insertAccount conn "Old Checking" Checking ""
      archiveAccount conn acc.id
      (writeTok, _) <- createApiToken conn "Write Token" (Set.fromList [minBound .. maxBound]) >>= expectRight
      action app (idKeyInt64 acc.id) writeTok

-- * Request bodies

inflowBody :: Int64 -> Day -> Text -> CreateTransactionRequest
inflowBody accId today key =
  CreateTransactionRequest
    { accountId = accId
    , date = today
    , payee = "Salary"
    , kind = "inflow"
    , status = Nothing
    , amountCents = Just 100000
    , lines = Nothing
    , toAccountId = Nothing
    , idempotencyKey = Just key
    }

spendingBody :: Int64 -> Int64 -> Day -> CreateTransactionRequest
spendingBody accId catId today =
  CreateTransactionRequest
    { accountId = accId
    , date = today
    , payee = "Albert Heijn"
    , kind = "spending"
    , status = Nothing
    , amountCents = Nothing
    , lines = Just [NewTransactionLineDto catId (-2500)]
    , toAccountId = Nothing
    , idempotencyKey = Nothing
    }

-- | One valid line plus one of exactly 0 cents.
spendingBodyZeroLine :: Int64 -> Int64 -> Day -> CreateTransactionRequest
spendingBodyZeroLine accId catId today =
  CreateTransactionRequest
    { accountId = accId
    , date = today
    , payee = "Albert Heijn"
    , kind = "spending"
    , status = Nothing
    , amountCents = Nothing
    , lines = Just [NewTransactionLineDto catId (-2500), NewTransactionLineDto catId 0]
    , toAccountId = Nothing
    , idempotencyKey = Nothing
    }

pastItemBody :: Int64 -> Day -> CreateTransactionRequest
pastItemBody accId day = inflowOf accId day "PastItem" 4200

inflowOf :: Int64 -> Day -> Text -> Int64 -> CreateTransactionRequest
inflowOf accId day payee amountCents =
  CreateTransactionRequest
    { accountId = accId
    , date = day
    , payee = payee
    , kind = "inflow"
    , status = Nothing
    , amountCents = Just amountCents
    , lines = Nothing
    , toAccountId = Nothing
    , idempotencyKey = Nothing
    }

bogusKindBody :: Int64 -> Day -> CreateTransactionRequest
bogusKindBody accId today =
  CreateTransactionRequest
    { accountId = accId
    , date = today
    , payee = "Salary"
    , kind = "bogus"
    , status = Nothing
    , amountCents = Just 100000
    , lines = Nothing
    , toAccountId = Nothing
    , idempotencyKey = Nothing
    }

spendingBodyMissingLines :: Int64 -> Day -> CreateTransactionRequest
spendingBodyMissingLines accId today =
  CreateTransactionRequest
    { accountId = accId
    , date = today
    , payee = "Albert Heijn"
    , kind = "spending"
    , status = Nothing
    , amountCents = Nothing
    , lines = Nothing
    , toAccountId = Nothing
    , idempotencyKey = Nothing
    }

externalTx :: Int64 -> Day -> ExternalBankTxDto
externalTx accId today = externalTxOf accId today "Albert Heijn" (-1500)

externalTxOf :: Int64 -> Day -> Text -> Int64 -> ExternalBankTxDto
externalTxOf accId day payee amountCents =
  ExternalBankTxDto
    { iban = Nothing
    , accountId = Just accId
    , bookingDate = day
    , amountCents = amountCents
    , payee = payee
    , remittance = Just "Weekly groceries"
    , bankRef = Just "REF-1"
    }

-- | The exact @{month}@ URL segment the server's own 'Domain.Types.YearMonth'
-- 'Web.HttpApiData.FromHttpApiData' instance parses — reuses
-- 'yearMonthToText' rather than hand-formatting the same "YYYY-MM"
-- shape a second, parallel way (CLAUDE.md "never duplicate
-- implementation logic into the assertion").
monthPathOf :: Day -> BS.ByteString
monthPathOf = TextEncoding.encodeUtf8 . yearMonthToText . dayToYearMonth

-- * DTO codec round trips (AUDIT-43)

-- | Ids and cents are drawn from the whole 'Int64' range on purpose:
-- JSON numbers have no fixed width, so a codec that detoured through
-- 'Double' would only ever corrupt values above 2^53.
codecRoundTrips :: (Eq a, Show a, HasCodec a) => Gen a -> Property
codecRoundTrips gen = forAll (scale (min 12) gen) $ \dto ->
  eitherDecodeJSONViaCodec (encodeJSONViaCodec dto) === Right dto

genCategoryBudget :: Gen CategoryBudgetDto
genCategoryBudget =
  CategoryBudgetDto <$> arbitrary <*> genText <*> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary
    <*> genMaybe (GoalDto <$> genText <*> arbitrary <*> genMaybe genText <*> arbitrary)

genText :: Gen Text
genText = Text.pack . getUnicodeString <$> arbitrary

genMaybe :: Gen a -> Gen (Maybe a)
genMaybe g = oneof [pure Nothing, Just <$> g]

genInstant :: Gen UTCTime
genInstant = UTCTime <$> arbitrary <*> (secondsToDiffTime <$> choose (0, 86399))

-- * HTTP plumbing (mirrors "Api.SecuritySpec"'s own raw
-- 'Network.Wai.Test' request-building, which needs the same level of
-- control over headers that 'Api.Setup.withTestApp''s higher-level
-- hspec-wai wrapper doesn't give).

bearer :: Text -> Header
bearer tok = (hAuthorization, TextEncoding.encodeUtf8 ("Bearer " <> tok))

mkRequest :: BS.ByteString -> BS.ByteString -> [Header] -> Request
mkRequest method path headers =
  (setPath defaultRequest path)
    { requestMethod = method
    , requestHeaders = (hHost, "localhost:8080") : headers
    , requestHeaderHost = Just "localhost:8080"
    }

get1 :: Application -> BS.ByteString -> [Header] -> IO SResponse
get1 app path headers = runSession (srequest (SRequest (mkRequest methodGet path headers) "")) app

getPage :: Application -> BS.ByteString -> Text -> IO TransactionsPageDto
getPage app path tok = expectRight . eitherDecode . simpleBody =<< get1 app path [bearer tok]

postJson :: Application -> BS.ByteString -> [Header] -> LBS.ByteString -> IO SResponse
postJson app path headers body =
  runSession (srequest (SRequest (mkRequest methodPost path ((hContentType, "application/json") : headers)) body)) app

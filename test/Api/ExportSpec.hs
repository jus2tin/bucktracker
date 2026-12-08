module Api.ExportSpec (spec) where

import qualified Data.Aeson as Aeson
import Api.Setup (bodyContains, bodyContainsCI, localToday, withTestApp)
import Data.Time (showGregorian)
import Network.HTTP.Types (hContentType)
import Network.Wai.Test (SResponse (simpleBody), simpleHeaders)
import Test.Hspec
import Test.Hspec.Wai

today :: IO String
today = showGregorian <$> localToday

spec :: Spec
spec = withTestApp $ do
  describe "GET /export" $ do
    it "is a full page linking both download endpoints" $ do
      response <- get "/export"
      liftIO (bodyContainsCI "<!doctype html" response `shouldBe` True)
      liftIO (bodyContains "/export/ledger.csv" response `shouldBe` True)
      liftIO (bodyContains "/export/ledger.json" response `shouldBe` True)

  describe "GET /export/ledger.csv" $ do
    it "carries the text/csv;charset=utf-8 Content-Type and the right Content-Disposition (§5.2)" $ do
      response <- get "/export/ledger.csv"
      liftIO (lookup hContentType (simpleHeaders response) `shouldBe` Just "text/csv;charset=utf-8")
      liftIO
        ( lookup "Content-Disposition" (simpleHeaders response)
            `shouldBe` Just "attachment; filename=\"bucktracker-ledger.csv\""
        )

    it "starts with the exact 9-column header row, CRLF-terminated" $ do
      response <- get "/export/ledger.csv"
      liftIO (bodyContains "date,account,status,kind,category,payee,amount_eur,transfer_id,import_hash\r\n" response `shouldBe` True)

    it "flattens a real transaction into one row, with the right account/kind/amount" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <- postHtmlForm "/transactions/inflow" [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      response <- get "/export/ledger.csv"
      liftIO (bodyContains (day <> ",Checking,uncleared,inflow,,Salary,100.00,,") response `shouldBe` True)

    describe "CSV Formula Injection Defense: a payee starting with a trigger character survives the full round trip sanitized" $
      -- Comma-free payees here (quoting/escaping a comma- or quote-laden
      -- cell is covered end-to-end by "Domain.ImportSpec"'s ING NL
      -- =HYPERLINK golden-fixture row and unit-tested directly in
      -- "Domain.ExportSpec" — this HTTP-level check is purely about
      -- 'sanitizeCsvCell' itself surviving the full POST -> DB -> export
      -- round trip, unobscured by RFC 4180 quoting).
      mapM_
        ( \(trigger, payee) ->
            it ("a payee starting with " <> show trigger <> " is exported with a leading '") $ do
              _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
              day <- liftIO today
              _ <- postHtmlForm "/transactions/inflow" [("accountId", "1"), ("date", day), ("payee", payee), ("amount", "1.00")]
              response <- get "/export/ledger.csv"
              liftIO (bodyContains ("," <> "'" <> payee <> ",") response `shouldBe` True)
        )
        [ ('=', "=SUM(A1:A9)")
        , ('+', "+1+1")
        , ('-', "-2+3")
        , ('@', "@SUM(1)")
        ]

  describe "GET /export/ledger.json" $ do
    it "carries the application/json;charset=utf-8 Content-Type and the right Content-Disposition (§5.2)" $ do
      response <- get "/export/ledger.json"
      liftIO (lookup hContentType (simpleHeaders response) `shouldBe` Just "application/json;charset=utf-8")
      liftIO
        ( lookup "Content-Disposition" (simpleHeaders response)
            `shouldBe` Just "attachment; filename=\"bucktracker-ledger.json\""
        )

    it "is valid JSON carrying exportVersion: 1 and every top-level collection key" $ do
      response <- get "/export/ledger.json"
      case Aeson.eitherDecode (simpleBody response) of
        Left err -> liftIO (expectationFailure ("expected valid JSON, got parse error: " <> err))
        Right value ->
          liftIO
            ( value
                `shouldBe` Aeson.object
                  [ "exportVersion" Aeson..= (1 :: Int)
                  , "accounts" Aeson..= ([] :: [Aeson.Value])
                  , "categoryGroups" Aeson..= ([] :: [Aeson.Value])
                  , "categories" Aeson..= ([] :: [Aeson.Value])
                  , "assignments" Aeson..= ([] :: [Aeson.Value])
                  , "transactions" Aeson..= ([] :: [Aeson.Value])
                  , "recurringRules" Aeson..= ([] :: [Aeson.Value])
                  , "payeeRules" Aeson..= ([] :: [Aeson.Value])
                  , "forecastScenarios" Aeson..= ([] :: [Aeson.Value])
                  ]
            )

    it "reflects a real account in its own accounts array" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- get "/export/ledger.json"
      liftIO (bodyContains "\"name\":\"Checking\"" response `shouldBe` True)

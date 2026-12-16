module Api.ExportSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Api.Setup (bodyContains, bodyContainsCI, localThisMonth, localToday, withTestApp)
import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as Text
import Data.Time (showGregorian)
import Database.SQLite.Simple (Only (Only), close, open, query_)
import Domain.Types (yearMonthToText)
import Network.HTTP.Types (Header, hContentType, methodPost, status200, status400, status422)
import Network.Wai.Test (SResponse (simpleBody, simpleStatus), simpleHeaders)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Test.Hspec.Wai

today :: IO String
today = showGregorian <$> localToday

-- | 'True' iff the @Content-Disposition@ response header's own value
-- starts with @needle@ — unlike 'bodyContains', a header never shows up
-- in 'simpleBody' at all.
contentDispositionStartsWith :: BS.ByteString -> SResponse -> Bool
contentDispositionStartsWith needle response =
  maybe False (needle `BS.isPrefixOf`) (lookup "Content-Disposition" (simpleHeaders response))

thisMonth :: IO String
thisMonth = Text.unpack . yearMonthToText <$> localThisMonth

-- * Multipart body construction for POST /export/restore-json (mirrors
-- "Api.ImportSpec"'s own local helpers)

boundary :: BS.ByteString
boundary = "----BucktrackerExportTestBoundary"

multipartContentType :: Header
multipartContentType = (hContentType, "multipart/form-data; boundary=" <> boundary)

fieldPart :: BS.ByteString -> BS.ByteString -> BS.ByteString
fieldPart name value =
  BS.concat ["--", boundary, "\r\nContent-Disposition: form-data; name=\"", name, "\"\r\n\r\n", value, "\r\n"]

filePart :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
filePart name filename content =
  BS.concat
    [ "--"
    , boundary
    , "\r\nContent-Disposition: form-data; name=\""
    , name
    , "\"; filename=\""
    , filename
    , "\"\r\nContent-Type: application/json\r\n\r\n"
    , content
    , "\r\n"
    ]

closingBoundary :: BS.ByteString
closingBoundary = "--" <> boundary <> "--\r\n"

restoreBody :: BS.ByteString -> BS.ByteString -> LBS.ByteString
restoreBody phrase archiveBytes =
  LBS.fromStrict (BS.concat [fieldPart "confirmPhrase" phrase, filePart "archiveFile" "archive.json" archiveBytes, closingBoundary])

postRestore :: LBS.ByteString -> WaiSession st SResponse
postRestore = request methodPost "/export/restore-json" [multipartContentType]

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

  describe "GET /export/archive.json" $ do
    it "carries the application/json;charset=utf-8 Content-Type and a dated Content-Disposition" $ do
      response <- get "/export/archive.json"
      liftIO (lookup hContentType (simpleHeaders response) `shouldBe` Just "application/json;charset=utf-8")
      liftIO (contentDispositionStartsWith "attachment; filename=\"bucktracker-archive-" response `shouldBe` True)

    it "round-trips a real account through the archive envelope" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- get "/export/archive.json"
      liftIO (bodyContains "\"format\":\"bucktracker.ledger.archive\"" response `shouldBe` True)
      liftIO (bodyContains "\"name\":\"Checking\"" response `shouldBe` True)

  describe "GET /export/transactions.csv" $ do
    it "is the exact same flattened shape as /export/ledger.csv, under its own filename" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      day <- liftIO today
      _ <- postHtmlForm "/transactions/inflow" [("accountId", "1"), ("date", day), ("payee", "Salary"), ("amount", "100.00")]
      response <- get "/export/transactions.csv"
      liftIO
        ( lookup "Content-Disposition" (simpleHeaders response)
            `shouldBe` Just "attachment; filename=\"bucktracker-transactions.csv\""
        )
      liftIO (bodyContains (day <> ",Checking,uncleared,inflow,,Salary,100.00,,") response `shouldBe` True)

  describe "GET /export/budget.csv" $ do
    it "carries the exact 6-column header row and Content-Disposition" $ do
      response <- get "/export/budget.csv"
      liftIO
        ( lookup "Content-Disposition" (simpleHeaders response)
            `shouldBe` Just "attachment; filename=\"bucktracker-budget.csv\""
        )
      liftIO (bodyContains "month,group,category,assigned_eur,activity_eur,available_eur\r\n" response `shouldBe` True)

    it "reflects a real assignment's figures, sanitizing a trigger-prefixed group name (CSV Formula Injection Defense)" $ do
      month <- liftIO thisMonth
      _ <- postHtmlForm "/category-groups" [("name", "=SUM(A1:A9)")]
      _ <- postHtmlForm "/categories" [("categoryName", "Rent"), ("groupId", "1")]
      _ <- postHtmlForm "/budget/assign" [("assignCategoryId", "1"), ("assignAmount", "100.00"), ("assignMonth", month)]
      response <- get "/export/budget.csv"
      liftIO (bodyContains (month <> ",'=SUM(A1:A9),Rent,100.00,0.00,100.00") response `shouldBe` True)

  describe "GET /export/snapshot.db" $
    it "carries the application/vnd.sqlite3 Content-Type and a verified SQLite file, queryable after a real write" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      response <- get "/export/snapshot.db"
      liftIO (lookup hContentType (simpleHeaders response) `shouldBe` Just "application/vnd.sqlite3")
      liftIO (contentDispositionStartsWith "attachment; filename=\"bucktracker-snapshot-" response `shouldBe` True)
      -- The exact 16-byte SQLite file-header magic string (not merely
      -- "non-empty bytes") — see https://www.sqlite.org/fileformat.html
      -- §1.3. 'simpleBody' is lazy 'LBS.ByteString', so a plain prefix
      -- check is enough without decoding anything.
      liftIO ("SQLite format 3\NUL" `LBS.isPrefixOf` simpleBody response `shouldBe` True)
      -- T72-02: a truncated/garbage response could still pass the
      -- header-prefix check above, so actually open the downloaded
      -- bytes as a real SQLite file and query a real row out of it.
      liftIO $ withSystemTempDirectory "bucktracker-snapshot-download-test" $ \dir -> do
        let destPath = dir </> "downloaded-snapshot.db"
        BS.writeFile destPath (LBS.toStrict (simpleBody response))
        rows <- bracket (open destPath) close (`query_` "SELECT name FROM accounts")
        rows `shouldBe` [Only ("Checking" :: Text.Text)]

  describe "POST /export/restore-json" $ do
    it "rejects a missing confirmation phrase with 400, before touching the database" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      archive <- simpleBody <$> get "/export/archive.json"
      response <- postRestore (restoreBody "" (LBS.toStrict archive))
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "Type RESTORE to confirm" response `shouldBe` True)
      accountsPage <- get "/accounts"
      liftIO (bodyContains "Checking" accountsPage `shouldBe` True)

    it "rejects a wrong confirmation phrase with 400, before touching the database" $ do
      archive <- simpleBody <$> get "/export/archive.json"
      response <- postRestore (restoreBody "please" (LBS.toStrict archive))
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "Type RESTORE to confirm" response `shouldBe` True)

    it "rejects a file that isn't valid JSON at all with 400" $ do
      response <- postRestore (restoreBody "RESTORE" "not json at all")
      liftIO (simpleStatus response `shouldBe` status400)
      liftIO (bodyContains "Could not parse this file" response `shouldBe` True)

    it "rejects an archive whose payloadSha256 no longer matches its contents, with 422 (AUDIT-45)" $ do
      archive <- simpleBody <$> get "/export/archive.json"
      let tampered = case Aeson.decode archive of
            Just (Aeson.Object obj) -> Aeson.encode (Aeson.Object (KeyMap.insert "payloadSha256" (Aeson.String (Text.replicate 64 "0")) obj))
            _ -> archive
      response <- postRestore (restoreBody "RESTORE" (LBS.toStrict tampered))
      liftIO (simpleStatus response `shouldBe` status422)
      liftIO (bodyContains "checksum does not match" response `shouldBe` True)

    it "restores a real account from a genuine archive.json round trip, after a verified pre-restore backup" $ do
      _ <- postHtmlForm "/accounts" [("name", "Checking"), ("accountType", "checking")]
      archive <- simpleBody <$> get "/export/archive.json"
      -- T72-02: mutate the live DB *after* the archive snapshot was
      -- taken but *before* restoring it, so a no-op handler that never
      -- actually calls Db.Archive.restoreLedgerArchive would leave
      -- "After Export" behind and fail the assertion below — a
      -- genuine restore must roll the database back to exactly what
      -- was in the archive.
      _ <- postHtmlForm "/accounts" [("name", "After Export"), ("accountType", "checking")]
      response <- postRestore (restoreBody "RESTORE" (LBS.toStrict archive))
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (bodyContains "Ledger restored from the uploaded archive" response `shouldBe` True)
      accountsPage <- get "/accounts"
      liftIO (bodyContains "Checking" accountsPage `shouldBe` True)
      liftIO (bodyContains "After Export" accountsPage `shouldBe` False)

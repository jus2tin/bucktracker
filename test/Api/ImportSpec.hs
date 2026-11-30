module Api.ImportSpec (spec) where

import Api.Middleware (CsrfToken (unCsrfToken))
import Api.Setup (bodyContains, withRawTestApp)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding as TextEncoding
import Network.HTTP.Types
  ( Header
  , hContentType
  , hCookie
  , hHost
  , methodGet
  , methodPost
  , status200
  , status403
  , status413
  )
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai (Application, Request, defaultRequest, requestHeaderHost, requestHeaders, requestMethod)
import Network.Wai.Test (SRequest (SRequest), SResponse (simpleStatus), runSession, setPath, srequest)
import Test.Hspec

spec :: Spec
spec = describe "Api.Import (Track C §4.2)" $ do
  describe "GET /import" $
    it "shows the upload form" $
      withRawTestApp $ \(_, app) -> do
        resp <- get1 app "/import" [hostHeader "localhost:8080"]
        simpleStatus resp `shouldBe` status200
        bodyContains "statementFile" resp `shouldBe` True

  describe "POST /import/preview CSRF on a multipart body" $ do
    it "rejects a multipart POST with no X-CSRF-Token header and no _csrf field" $
      withRawTestApp $ \(csrf, app) -> do
        resp <-
          srequest'
            app
            (previewRequest [hostHeader "localhost:8080", cookieHeader csrf] [("targetAccountId", "1")])
        simpleStatus resp `shouldBe` status403

    it "accepts a multipart body's own _csrf field with no X-CSRF-Token header (non-JS progressive enhancement)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            ( previewRequest
                [hostHeader "localhost:8080", cookieHeader csrf]
                [("targetAccountId", "1"), ("_csrf", tokenBytes csrf)]
            )
        -- 200, not 403: the CSRF check passed. And the handler itself
        -- still sees "targetAccountId=1" and no file attached — proof
        -- the body was correctly replayed downstream after the CSRF
        -- middleware's own multipart parse, not left half-consumed.
        simpleStatus resp `shouldBe` status200
        bodyContains "Choose a file to upload" resp `shouldBe` True

    it "rejects a multipart body with a wrong _csrf field and no X-CSRF-Token header" $
      withRawTestApp $ \(csrf, app) -> do
        resp <-
          srequest'
            app
            ( previewRequest
                [hostHeader "localhost:8080", cookieHeader csrf]
                [("targetAccountId", "1"), ("_csrf", wrongToken csrf)]
            )
        simpleStatus resp `shouldBe` status403

    it "still accepts the X-CSRF-Token header path on a multipart body with a file attached (HTMX)" $
      withRawTestApp $ \(csrf, app) -> do
        _ <- createAccount app csrf
        resp <-
          srequest'
            app
            ( previewRequestWithFile
                [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf]
                [("targetAccountId", "1")]
                "not a real statement"
            )
        -- CSRF passed (not 403); the handler got far enough to try
        -- parsing the (deliberately invalid) file and report a parse
        -- error instead, proving the upload itself came through intact.
        simpleStatus resp `shouldBe` status200
        bodyContains "expected 8" resp `shouldBe` True

  describe "POST /import/commit body size cap (Track C §4.2: 2 MiB)" $
    it "rejects a body over 2 MiB with 413" $
      withRawTestApp $ \(csrf, app) -> do
        let oversized = BS8.replicate (2 * 1024 * 1024 + 1) 'x'
        resp <-
          srequest'
            app
            ( SRequest
                ( mkRequest
                    methodPost
                    "/import/commit"
                    [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")]
                )
                (LBS.fromStrict oversized)
            )
        simpleStatus resp `shouldBe` status413

-- | Creates "Checking" (id 1, since this is a fresh test database) so
-- the preview tests have a real target account to post against.
createAccount :: Application -> CsrfToken -> IO SResponse
createAccount app csrf =
  srequest'
    app
    ( SRequest
        (mkRequest methodPost "/accounts" [hostHeader "localhost:8080", cookieHeader csrf, csrfHeader csrf, (hContentType, "application/x-www-form-urlencoded")])
        (LBS.fromStrict (renderSimpleQuery False [("name", "Checking"), ("accountType", "checking")]))
    )

-- * Multipart body construction

boundary :: BS.ByteString
boundary = "----BucktrackerTestBoundary"

multipartContentType :: Header
multipartContentType = (hContentType, "multipart/form-data; boundary=" <> boundary)

fieldPart :: (BS.ByteString, BS.ByteString) -> BS.ByteString
fieldPart (name, value) =
  BS.concat
    [ "--"
    , boundary
    , "\r\n"
    , "Content-Disposition: form-data; name=\""
    , name
    , "\"\r\n\r\n"
    , value
    , "\r\n"
    ]

filePart :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
filePart name filename content =
  BS.concat
    [ "--"
    , boundary
    , "\r\n"
    , "Content-Disposition: form-data; name=\""
    , name
    , "\"; filename=\""
    , filename
    , "\"\r\n"
    , "Content-Type: text/plain\r\n\r\n"
    , content
    , "\r\n"
    ]

closingBoundary :: BS.ByteString
closingBoundary = "--" <> boundary <> "--\r\n"

multipartBody :: [(BS.ByteString, BS.ByteString)] -> LBS.ByteString
multipartBody fields = LBS.fromStrict (BS.concat (map fieldPart fields ++ [closingBoundary]))

multipartBodyWithFile :: [(BS.ByteString, BS.ByteString)] -> BS.ByteString -> LBS.ByteString
multipartBodyWithFile fields fileContent =
  LBS.fromStrict (BS.concat (map fieldPart fields ++ [filePart "statementFile" "statement.tab" fileContent, closingBoundary]))

previewRequest :: [Header] -> [(BS.ByteString, BS.ByteString)] -> SRequest
previewRequest headers fields = SRequest (mkRequest methodPost "/import/preview" (multipartContentType : headers)) (multipartBody fields)

previewRequestWithFile :: [Header] -> [(BS.ByteString, BS.ByteString)] -> BS.ByteString -> SRequest
previewRequestWithFile headers fields fileContent =
  SRequest (mkRequest methodPost "/import/preview" (multipartContentType : headers)) (multipartBodyWithFile fields fileContent)

-- * Small request helpers (mirrors "Api.SecuritySpec"'s own local helpers)

mkRequest :: BS.ByteString -> BS.ByteString -> [Header] -> Request
mkRequest method path headers =
  (setPath defaultRequest path)
    { requestMethod = method
    , requestHeaders = headers
    , requestHeaderHost = lookup hHost headers
    }

get1 :: Application -> BS.ByteString -> [Header] -> IO SResponse
get1 app path headers = srequest' app (SRequest (mkRequest methodGet path headers) "")

srequest' :: Application -> SRequest -> IO SResponse
srequest' app sreq = runSession (srequest sreq) app

hostHeader :: BS.ByteString -> Header
hostHeader h = (hHost, h)

cookieHeader :: CsrfToken -> Header
cookieHeader csrf = (hCookie, "bt_csrf=" <> tokenBytes csrf)

csrfHeader :: CsrfToken -> Header
csrfHeader csrf = ("X-CSRF-Token", tokenBytes csrf)

-- | Same length as the real token (so the constant-time comparison
-- runs its byte-by-byte path instead of short-circuiting on length),
-- but never equal to it.
wrongToken :: CsrfToken -> BS.ByteString
wrongToken csrf = BS8.map (const '0') (tokenBytes csrf)

tokenBytes :: CsrfToken -> BS.ByteString
tokenBytes = TextEncoding.encodeUtf8 . unCsrfToken

module Api.StaticSpec (spec) where

import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.List (isInfixOf)
import Network.HTTP.Types (hContentType, status200, status404)
import Network.Wai.Test (SResponse (simpleBody, simpleHeaders, simpleStatus))
import Api.Setup (withTestApp)
import Test.Hspec
import Test.Hspec.Wai

spec :: Spec
spec = withTestApp $ do
  describe "GET /static/pico.min.css" $
    it "serves the vendored stylesheet with a CSS content type" $ do
      response <- get "/static/pico.min.css"
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (contentTypeContains "css" response `shouldBe` True)

  describe "GET /static/htmx.min.js" $
    it "serves the vendored HTMX library with a JS content type" $ do
      response <- get "/static/htmx.min.js"
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (contentTypeContains "javascript" response `shouldBe` True)

  describe "GET /static/alpine-csp.min.js" $
    it "serves the vendored Alpine.js CSP build with a JS content type" $ do
      response <- get "/static/alpine-csp.min.js"
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (contentTypeContains "javascript" response `shouldBe` True)

  describe "GET /static/app.min.js" $ do
    it "serves our own built static JS bundle (MOD-4b)" $
      get "/static/app.min.js" `shouldRespondWith` 200

    it "contains zero eval(, new Function, or innerHTML (MOD4B-02, strict CSP / safe-DOM invariant)" $ do
      response <- get "/static/app.min.js"
      let body = LBS8.unpack (simpleBody response)
      liftIO ("eval(" `isInfixOf` body `shouldBe` False)
      liftIO ("new Function" `isInfixOf` body `shouldBe` False)
      liftIO ("innerHTML" `isInfixOf` body `shouldBe` False)

  describe "GET /static/app.min.css" $
    it "serves our own built static CSS bundle (MOD-4b)" $
      get "/static/app.min.css" `shouldRespondWith` 200

  describe "GET /static/does-not-exist.js" $
    it "404s on an unknown static asset, rather than falling back to a page" $
      get "/static/does-not-exist.js" `shouldRespondWith` 404

  describe "staticCacheMiddleware (MOD-4a)" $ do
    it "sends an immutable, year-long Cache-Control for a ?v=<hash> request" $ do
      response <- get "/static/app.min.js?v=deadbeef"
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (lookup "Cache-Control" (simpleHeaders response) `shouldBe` Just "public, max-age=31536000, immutable")

    it "still sends no-cache for the bare path with no ?v= at all" $ do
      response <- get "/static/app.min.js"
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (lookup "Cache-Control" (simpleHeaders response) `shouldBe` Just "no-cache")

    it "treats an empty ?v= the same as no ?v= at all (no-cache, not immutable)" $ do
      response <- get "/static/app.min.js?v="
      liftIO (simpleStatus response `shouldBe` status200)
      liftIO (lookup "Cache-Control" (simpleHeaders response) `shouldBe` Just "no-cache")

    it "never sends immutable on a 404, even with a ?v=<hash> that looks genuine (MOD4A-03)" $ do
      response <- get "/static/does-not-exist.js?v=deadbeef"
      liftIO (simpleStatus response `shouldBe` status404)
      liftIO (lookup "Cache-Control" (simpleHeaders response) `shouldBe` Just "no-cache")

contentTypeContains :: String -> SResponse -> Bool
contentTypeContains needle response =
  case lookup hContentType (simpleHeaders response) of
    Just ct -> needle `isInfixOf` BS8.unpack ct
    Nothing -> False

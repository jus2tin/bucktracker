-- | Unit tests for 'Api.Assets' (MOD-4a): no HTTP, no 'Api.Monad'
-- environment — just 'Api.Assets.loadAssetManifest' against a real,
-- temporary directory and 'Api.Assets.assetUrl' against the manifest
-- it returns.
module Api.AssetsSpec (spec) where

import Api.Assets (assetUrl, emptyAssetManifest, loadAssetManifest)
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import Domain.Import (sha256Hex)
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | The exact @?v=\<8hex>@ suffix 'Api.Assets.loadAssetManifest' itself
-- computes — the first 8 lowercase hex characters of the file's own
-- SHA-256 digest ('Domain.Import.sha256Hex', the same hex encoder
-- @\/import@ already uses for its dedup fingerprint; kept in sync by
-- hand, a copy-paste drift here is exactly what this test is meant to
-- catch).
expectedVersionSuffix :: BS.ByteString -> Text.Text
expectedVersionSuffix contents = Text.take 8 (sha256Hex contents)

spec :: Spec
spec = describe "Api.Assets (MOD-4a content-hashed static URLs)" $ do
  describe "emptyAssetManifest" $
    it "assetUrl always falls back to the bare logical path, unchanged" $ do
      assetUrl emptyAssetManifest "/static/app.css" `shouldBe` "/static/app.css"
      assetUrl emptyAssetManifest "/static/does-not-exist.js" `shouldBe` "/static/does-not-exist.js"

  describe "loadAssetManifest" $ do
    it "hashes a real file into its own ?v=<8hex> URL, deterministically" $
      withSystemTempDirectory "bucktracker-assets-test" $ \dir -> do
        BS.writeFile (dir </> "app.css") "body { color: red; }"
        manifest <- loadAssetManifest dir
        let expected = "/static/app.css?v=" <> expectedVersionSuffix "body { color: red; }"
        assetUrl manifest "/static/app.css" `shouldBe` expected
        -- Re-hashing the exact same bytes must always produce the exact
        -- same URL — nothing here may depend on file mtime, inode, or
        -- iteration order.
        manifest2 <- loadAssetManifest dir
        assetUrl manifest2 "/static/app.css" `shouldBe` expected

    it "gives two files with different contents two different hashes" $
      withSystemTempDirectory "bucktracker-assets-test" $ \dir -> do
        BS.writeFile (dir </> "a.js") "console.log('a');"
        BS.writeFile (dir </> "b.js") "console.log('b');"
        manifest <- loadAssetManifest dir
        assetUrl manifest "/static/a.js" `shouldNotBe` assetUrl manifest "/static/b.js"

    it "falls back to the bare path for a file never in the manifest" $
      withSystemTempDirectory "bucktracker-assets-test" $ \dir -> do
        BS.writeFile (dir </> "app.css") "body {}"
        manifest <- loadAssetManifest dir
        assetUrl manifest "/static/missing.js" `shouldBe` "/static/missing.js"

    it "skips a subdirectory instead of crashing or hashing it as a file" $
      withSystemTempDirectory "bucktracker-assets-test" $ \dir -> do
        createDirectory (dir </> "nested")
        BS.writeFile (dir </> "nested" </> "inner.css") "ignored"
        BS.writeFile (dir </> "app.css") "body {}"
        manifest <- loadAssetManifest dir
        assetUrl manifest "/static/nested" `shouldBe` "/static/nested"
        assetUrl manifest "/static/app.css" `shouldNotBe` "/static/app.css"

    it "degrades to emptyAssetManifest for a staticDir that doesn't exist, rather than crashing" $ do
      manifest <- loadAssetManifest "/this/path/definitely/does/not/exist/bucktracker"
      assetUrl manifest "/static/app.css" `shouldBe` "/static/app.css"

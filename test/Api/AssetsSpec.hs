-- | Unit tests for 'Api.Assets' (MOD-4a): no HTTP, no 'Api.Monad'
-- environment — just 'Api.Assets.loadAssetManifest' against a real,
-- temporary directory and 'Api.Assets.assetUrl' against the manifest
-- it returns.
module Api.AssetsSpec (spec) where

import Api.Assets (assetUrl, emptyAssetManifest, loadAssetManifest)
import Control.Monad (unless)
import Data.List (isSuffixOf, sort)
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.IO as TextIO
import Domain.Import (sha256Hex)
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (makeRelative, (</>))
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

  -- * Node-free frontend bundle staleness gate (MOD-4b section 3.1 item 4)
  describe "static/frontend.sha256 (MOD-4b Node-free staleness gate)" $
    -- Every string a failure could print here (this description, the
    -- expectationFailure message below) is kept plain ASCII on
    -- purpose: hspec's own failure reporter writes straight to
    -- stdout, which on this project's Windows CI/dev shells is not
    -- guaranteed to be UTF-8 (app/Main.hs's own hSetEncoding only
    -- covers the server executable, never the test binary) - a
    -- non-ASCII failure message would otherwise crash the test
    -- runner itself (commitBuffer: invalid argument) instead of
    -- reporting the real failure.
    it "matches the canonical SHA-256 of package.json/package-lock.json/frontend/ts+css/** - run npm run build if this fails" $ do
      actual <- canonicalFrontendDigest
      stamped <- Text.strip <$> TextIO.readFile "static/frontend.sha256"
      unless (actual == stamped) $
        expectationFailure
          ( "Frontend bundle is stale - run npm run build (stamped "
              <> Text.unpack stamped
              <> ", computed "
              <> Text.unpack actual
              <> ")"
          )
      jsBytes <- BS.readFile "static/app.min.js"
      cssBytes <- BS.readFile "static/app.min.css"
      BS.null jsBytes `shouldBe` False
      BS.null cssBytes `shouldBe` False

  -- Given a browser target without light-dark(), lightningcss replaces it
  -- with a pair of --lightningcss-light/-dark variables. Those are only
  -- defined where our own CSS sets color-scheme, and Pico's separate
  -- stylesheet is what sets it here, so every such color became invalid.
  describe "static/app.min.css light-dark() compilation" $
    it "keeps native light-dark() instead of lightningcss's undefined fallback variables" $ do
      cssBytes <- BS.readFile "static/app.min.css"
      ("light-dark(" `BS.isInfixOf` cssBytes) `shouldBe` True
      ("--lightningcss-light" `BS.isInfixOf` cssBytes) `shouldBe` False

  -- * MOD4B-02: the remaining §3.5 concrete positive/negative
  -- assertions - the cross-OS normalization helpers and the \0
  -- framing exercised directly, in isolation from any real file, plus
  -- a negative stale-stamp run against an isolated temporary
  -- directory (never this repo's own frontend/{ts,css}/**).
  describe "toPosixPath (MOD4B-02)" $
    it "normalizes Windows backslashes to POSIX forward slashes" $
      toPosixPath "frontend\\ts\\money.ts" `shouldBe` "frontend/ts/money.ts"

  describe "normalizeNewlines (MOD4B-02)" $
    it "normalizes CRLF to LF without touching a bare LF" $
      normalizeNewlines "a\r\nb\nc\r\n" `shouldBe` "a\nb\nc\n"

  describe "frameBytes \\0-length-framing (MOD4B-02)" $
    it "keeps (\"a\",\"bc\") and (\"ab\",\"c\") from colliding, even though their naive concatenation is identical" $ do
      -- The exact collision \0-length-framing exists to prevent: with
      -- no framing at all, concatenating path <> content directly
      -- would make these two structurally different entries hash
      -- identically.
      ("a" <> "bc" :: BS.ByteString) `shouldBe` ("ab" <> "c" :: BS.ByteString)
      frameBytes "a" "bc" `shouldNotBe` frameBytes "ab" "c"

  describe "verifyFrontendStamp negative/stale-stamp check (MOD4B-02)" $
    it "fails with a 'run npm run build' message once a source file changes after stamping, in an isolated temp dir" $
      withSystemTempDirectory "bucktracker-stale-stamp-test" $ \dir -> do
        createDirectoryIfMissing True (dir </> "frontend" </> "ts")
        createDirectoryIfMissing True (dir </> "frontend" </> "css")
        createDirectoryIfMissing True (dir </> "static")
        BS.writeFile (dir </> "package.json") "{}"
        BS.writeFile (dir </> "frontend" </> "stamp.mjs") "// stamp\n"
        BS.writeFile (dir </> "frontend" </> "ts" </> "main.ts") "export const x = 1;\n"
        BS.writeFile (dir </> "frontend" </> "css" </> "main.css") "body {}\n"
        fresh <- canonicalDigestUnder dir ["package.json", "frontend/stamp.mjs", "frontend/ts/main.ts", "frontend/css/main.css"]
        TextIO.writeFile (dir </> "static" </> "frontend.sha256") (fresh <> "\n")
        -- Positive control: freshly stamped, nothing has changed yet.
        fresh1 <- verifyFrontendStamp dir
        fresh1 `shouldBe` Right ()
        -- The exact "forgot to run npm run build" scenario: a source
        -- file changes after stamping, with no re-stamp.
        BS.writeFile (dir </> "frontend" </> "ts" </> "main.ts") "export const x = 2;\n"
        stale <- verifyFrontendStamp dir
        case stale of
          Right () -> expectationFailure "expected a stale-stamp failure, got Right ()"
          Left msg -> Text.unpack msg `shouldContain` "run npm run build"

-- | Every path 'canonicalFrontendDigest' hashes, and the order it
-- hashes them in, must exactly mirror @frontend\/stamp.mjs@'s own
-- @collectInputPaths@ — kept in sync by hand; a drift between the two
-- is exactly what the test above exists to catch (just from the wrong
-- side: a passing @npm run build@ whose Haskell twin no longer agrees
-- with it).
frontendInputPaths :: IO [FilePath]
frontendInputPaths = do
  tsFiles <- filter (".ts" `isSuffixOf`) <$> listFilesRecursive "frontend/ts"
  cssFiles <- filter (".css" `isSuffixOf`) <$> listFilesRecursive "frontend/css"
  hasLock <- doesFileExist "package-lock.json"
  pure (["package.json", "frontend/stamp.mjs"] <> tsFiles <> cssFiles <> ["package-lock.json" | hasLock])

listFilesRecursive :: FilePath -> IO [FilePath]
listFilesRecursive dir = do
  entries <- listDirectory dir
  fmap concat (mapM step entries)
  where
    step entry = do
      let full = dir </> entry
      isDir <- doesDirectoryExist full
      if isDir then listFilesRecursive full else pure [full]

-- | Windows' own native @\\@ separators, normalized to the POSIX @\/@
-- 'frontend\/stamp.mjs' itself always hashes — the one thing that
-- would otherwise make this digest OS-dependent.
toPosixPath :: FilePath -> Text.Text
toPosixPath = Text.pack . map (\c -> if c == '\\' then '/' else c)

-- | @\\r\\n@ → @\\n@ on a file's own text contents — the other half of
-- keeping this digest OS-independent (a checkout with Git's
-- @core.autocrlf@ on must hash identically to one without it).
normalizeNewlines :: Text.Text -> Text.Text
normalizeNewlines = Text.replace "\r\n" "\n"

-- | One SHA-256 over every canonical input under the repo root
-- (MOD-4b §3.1 item 4) — 'frontendInputPaths' are already relative to
-- it, so this is 'canonicalDigestUnder' with @root = "."@.
canonicalFrontendDigest :: IO Text.Text
canonicalFrontendDigest = frontendInputPaths >>= canonicalDigestUnder "."

-- | The reusable half of 'canonicalFrontendDigest': given a root
-- directory and paths relative to it, sorts their POSIX forms and
-- hashes each 'frameBytes'-framed entry — pulled out on its own
-- (MOD4B-02) so the negative\/stale-stamp check can run it against an
-- isolated temporary directory instead of this repo's own
-- @frontend\/{ts,css}\/**@.
canonicalDigestUnder :: FilePath -> [FilePath] -> IO Text.Text
canonicalDigestUnder root paths = do
  let posixPaths = sort (map toPosixPath paths)
  framed <- mapM frameEntry posixPaths
  pure (sha256Hex (BS.concat framed))
  where
    frameEntry posixPath = do
      raw <- BS.readFile (root </> Text.unpack posixPath)
      let normalized = TextEncoding.encodeUtf8 (normalizeNewlines (TextEncoding.decodeUtf8 raw))
      pure (frameBytes posixPath normalized)

-- | The exact @\\0@-delimited framing @frontend\/stamp.mjs@ uses too:
-- path, then its normalized byte length (plain decimal digits), then
-- the normalized bytes themselves, each segment NUL-terminated —
-- unambiguous regardless of what either the path or the file's own
-- bytes contain. Pulled out as its own pure function (MOD4B-02) so the
-- \0-framing collision test can call it directly, with no file IO.
frameBytes :: Text.Text -> BS.ByteString -> BS.ByteString
frameBytes posixPath normalized =
  BS.concat
    [ TextEncoding.encodeUtf8 posixPath
    , "\0"
    , TextEncoding.encodeUtf8 (Text.pack (show (BS.length normalized)))
    , "\0"
    , normalized
    , "\0"
    ]

-- | MOD4B-02's negative\/stale-stamp check: the same recompute-and-
-- compare the real staleness test above performs, generalized over an
-- arbitrary @root@ (a frontend\/ts, frontend\/css, package.json,
-- frontend\/stamp.mjs, and static\/frontend.sha256 of its own) so it
-- can run against an isolated temporary directory in a unit test.
verifyFrontendStamp :: FilePath -> IO (Either Text.Text ())
verifyFrontendStamp root = do
  tsFiles <- filter (".ts" `isSuffixOf`) <$> listFilesRecursive (root </> "frontend" </> "ts")
  cssFiles <- filter (".css" `isSuffixOf`) <$> listFilesRecursive (root </> "frontend" </> "css")
  let relPaths = ["package.json", "frontend/stamp.mjs"] <> map (makeRelative root) (tsFiles <> cssFiles)
  actual <- canonicalDigestUnder root relPaths
  stamped <- Text.strip <$> TextIO.readFile (root </> "static" </> "frontend.sha256")
  pure $
    if actual == stamped
      then Right ()
      else Left ("Frontend bundle is stale - run npm run build (stamped " <> stamped <> ", computed " <> actual <> ")")

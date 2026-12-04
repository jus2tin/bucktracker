-- | Content-hashed @\/static\/*@ URLs (MOD-4a): a tiny, boot-time-only
-- manifest so a vendored asset's own URL changes whenever its bytes
-- do, letting 'Api.Middleware.staticCacheMiddleware' hand out a
-- year-long @immutable@ 'Cache-Control' for @?v=\<8hex\>@ requests —
-- with zero stale-script risk, since a rebuild that actually changes
-- @app.css@\/@app.js@ also changes the hash, and thus the URL every
-- page links to.
module Api.Assets
  ( AssetManifest
  , emptyAssetManifest
  , loadAssetManifest
  , assetUrl
  ) where

import Control.Exception.Safe (tryAny)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as Base16
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))

-- | Maps a logical path (e.g. @"\/static\/app.css"@) to its
-- content-hashed URL (e.g. @"\/static\/app.css?v=a1b2c3d4"@) —
-- opaque, so 'assetUrl' is the only way anything outside this module
-- ever reads one back out.
newtype AssetManifest = AssetManifest (Map Text Text)

-- | No hashed URLs at all: every 'assetUrl' lookup then falls back to
-- the bare logical path unchanged. What @test\/Api\/Setup.hs@ wires up
-- so the API test suite stays fast and deterministic, never re-hashing
-- the real static directory on every spec run.
emptyAssetManifest :: AssetManifest
emptyAssetManifest = AssetManifest Map.empty

-- | Hashes every regular file directly inside @staticDir@ (no
-- recursion — every vendored asset here is a flat file, never nested
-- in a subdirectory) into its own @?v=\<8hex>@ URL, once at boot
-- (@app\/Main.hs@'s @runServer@). A @staticDir@ that can't be listed
-- at all degrades to 'emptyAssetManifest'; one file that can't be read
-- is simply skipped (falling back to its bare path at lookup time) —
-- either way, a filesystem hiccup here only ever costs a missing
-- cache-busting suffix (a @no-cache@ response instead of
-- @immutable@), never a crashed boot or a broken page.
loadAssetManifest :: FilePath -> IO AssetManifest
loadAssetManifest staticDir = do
  entriesResult <- tryAny (listDirectory staticDir)
  case entriesResult of
    Left _ -> pure emptyAssetManifest
    Right entries -> do
      pairs <- mapM (hashEntry staticDir) entries
      pure (AssetManifest (Map.fromList (concat pairs)))

-- | At most one @(logicalPath, hashedUrl)@ pair for one directory
-- entry — @[]@ for a subdirectory, a missing file (a TOCTOU race with
-- 'listDirectory'), or an unreadable one.
hashEntry :: FilePath -> FilePath -> IO [(Text, Text)]
hashEntry staticDir name = do
  isFile <- doesFileExist (staticDir </> name)
  if not isFile
    then pure []
    else do
      contentsResult <- tryAny (BS.readFile (staticDir </> name))
      pure (either (const []) (pure . entryFor name) contentsResult)

entryFor :: FilePath -> BS.ByteString -> (Text, Text)
entryFor name contents = (logicalPath, logicalPath <> "?v=" <> hashHex)
  where
    logicalPath = "/static/" <> Text.pack name
    hashHex = Text.take 8 (TextEncoding.decodeUtf8 (Base16.encode (SHA256.hash contents)))

-- | @logicalPath@'s @?v=\<8hex>@ URL, or @logicalPath@ unchanged when
-- it's absent from @manifest@ (a missing file, or 'emptyAssetManifest')
-- — 'Api.Html.pageShell' never needs its own fallback branch.
assetUrl :: AssetManifest -> Text -> Text
assetUrl (AssetManifest m) logicalPath = Map.findWithDefault logicalPath logicalPath m

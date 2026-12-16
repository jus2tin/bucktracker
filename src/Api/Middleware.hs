-- | Localhost security middleware stack: security response headers, a
-- strict @Host@ allowlist, CSRF defense-in-depth, and a streaming
-- request body cap (Track B §2 — see @docs\/phases\/track-b-spec.md@
-- for the full threat model and execution order this implements).
--
-- Composed once, in 'securityMiddleware', and wrapped around the whole
-- Servant 'Network.Wai.Application' in "Api" so @app\/Main.hs@ and
-- every @test\/Api\/*@ spec exercise the exact same stack.
module Api.Middleware
  ( CsrfToken (..)
  , SecurityConfig (..)
  , generateCsrfToken
  , securityMiddleware
  , staticCacheMiddleware
  ) where

import Control.Exception.Safe (tryAny)
import Data.Bits (xor, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Vault.Lazy as Vault
import Data.Word (Word8)
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Network.HTTP.Types
  ( Header
  , hContentType
  , hCookie
  , hOrigin
  , methodGet
  , methodHead
  , status403
  , status413
  , statusIsSuccessful
  )
import Network.HTTP.Types.URI (parseSimpleQuery)
import Network.Wai
  ( Middleware
  , Request
  , Response
  , getRequestBodyChunk
  , mapResponseHeaders
  , pathInfo
  , queryString
  , requestHeaderHost
  , requestHeaders
  , requestMethod
  , responseLBS
  , responseStatus
  , setRequestBodyChunks
  , vault
  )
import Network.Wai.Parse
  ( ParseRequestBodyOptions
  , defaultParseRequestBodyOptions
  , lbsBackEnd
  , parseRequestBodyEx
  , setMaxRequestFileSize
  , setMaxRequestNumFiles
  , setMaxRequestParmsSize
  )
import qualified Web.Cookie as Cookie

import Api.Multipart (ParsedMultipart)

-- | 256-bit per-boot secret (64 lowercase hex characters from two v4
-- UUIDs). Deliberately omits a stock 'Show' instance so the token
-- cannot leak into logs or exception messages.
newtype CsrfToken = CsrfToken {unCsrfToken :: Text}
  deriving stock (Eq)

-- | Two 'Data.UUID.V4.nextRandom' values, hyphens stripped and
-- concatenated: 64 hex characters backed by the OS CSPRNG, generated
-- once at startup (@app\/Main.hs@) and held for the lifetime of the
-- process — restarting the server always invalidates every
-- previously-issued @bt_csrf@ cookie.
generateCsrfToken :: IO CsrfToken
generateCsrfToken = do
  a <- nextRandom
  b <- nextRandom
  pure (CsrfToken (stripHyphens (UUID.toText a) <> stripHyphens (UUID.toText b)))
  where
    stripHyphens = Text.filter (/= '-')

-- | What the middleware stack needs to know: which port is "ours" for
-- the @Host@\/@Origin@ allowlists, the one boot secret every CSRF
-- check compares against, and the 'Vault.Key' a request's
-- one multipart parse is handed to its handler under (AUDIT-24) — generated once
-- at startup (@app\/Main.hs@) via 'Vault.newKey', threaded through
-- 'Api.Monad.AppEnv' rather than an @unsafePerformIO@ top-level
-- constant, so allocating it stays ordinary, pure-looking 'IO'.
data SecurityConfig = SecurityConfig
  { secPort              :: Int
  , secCsrfToken         :: CsrfToken
  , secMultipartVaultKey :: Vault.Key ParsedMultipart
  }

-- | Composed outer-to-inner exactly per Track B §2.3: response headers
-- on every response, then the @Host@ allowlist (zero body read), then
-- CSRF\/body-limit handling innermost.
securityMiddleware :: SecurityConfig -> Middleware
securityMiddleware cfg =
  securityHeadersMiddleware
    . hostAllowlistMiddleware cfg.secPort
    . csrfAndBodyLimitMiddleware cfg

-- * Layer A — security response headers

securityHeadersMiddleware :: Middleware
securityHeadersMiddleware app req respond = app req (respond . addSecurityHeaders)

addSecurityHeaders :: Response -> Response
addSecurityHeaders = mapResponseHeaders $ \hdrs ->
  securityHeaders ++ filter (\(name, _) -> name `notElem` map fst securityHeaders) hdrs

securityHeaders :: [Header]
securityHeaders =
  [
    ( "Content-Security-Policy"
    , "default-src 'none'; script-src 'self'; style-src 'self'; img-src 'self' data:; font-src 'self'; connect-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'"
    )
  , ("X-Content-Type-Options", "nosniff")
  , -- Not @no-referrer@: under that policy Chrome sends @Origin: null@
    -- on a full-page form POST, which 'checkOrigin' rightly rejects.
    -- @same-origin@ still never sends a @Referer@ to another site.
    ("Referrer-Policy", "same-origin")
  , ("X-Frame-Options", "DENY")
  ]

-- * Layer B — Host header allowlist

hostAllowlistMiddleware :: Int -> Middleware
hostAllowlistMiddleware port app req respond
  | isAllowedHost port (requestHeaderHost req) = app req respond
  | otherwise = respond (forbiddenResponse "Forbidden: invalid Host header")

isAllowedHost :: Int -> Maybe BS.ByteString -> Bool
isAllowedHost port = maybe False (\h -> lowerBS h `elem` allowedHosts port)

allowedHosts :: Int -> [BS.ByteString]
allowedHosts port =
  ["localhost", "127.0.0.1", "localhost:" <> portBytes, "127.0.0.1:" <> portBytes]
  where
    portBytes = BS8.pack (show port)

-- * Layers C1/D/C2 — CSRF gate, streaming body cap, CSRF verification & cookie delivery

csrfAndBodyLimitMiddleware :: SecurityConfig -> Middleware
csrfAndBodyLimitMiddleware cfg app req respond
  | isSafeMethod (requestMethod req) = app req (respond . maybeSetCsrfCookie cfg req)
  -- AUDIT-42: every @\/api\/v1\/*@ request skips this module's CSRF
  -- checks, with or without an @Authorization@ header. CSRF only
  -- matters where the browser attaches credentials by itself, and
  -- 'Api.Auth.Token.requireScope' never looks at a cookie: without a
  -- valid bearer token the request gets its @401@ there, so a plugin
  -- author sees a JSON auth challenge rather than a @403@ about a CSRF
  -- cookie that has nothing to do with them. Still goes through the
  -- exact same body-size cap and one-shot replay as every other mutation
  -- below, via 'readBodyThen'.
  | isApiV1Path (pathInfo req) = readBodyThen (\_bodyBytes -> pure (Right Nothing))
  | otherwise = case checkPreBodyCsrf cfg req of
      Left msg -> respond (forbiddenResponse msg)
      Right () -> readBodyThen (checkFinalCsrf cfg req)
  where
    readBodyThen csrfCheck = do
      bodyResult <- readBodyUpTo (maxBodyBytesForPath (pathInfo req)) req
      case bodyResult of
        Left () -> respond tooLargeResponse
        Right bodyBytes -> do
          csrfResult <- csrfCheck bodyBytes
          case csrfResult of
            Left msg -> respond (forbiddenResponse msg)
            Right csrfParse -> do
              req' <- replayBody bodyBytes req
              multipart <- maybe (parseForUpload bodyBytes) (pure . Just) csrfParse
              app (cacheMultipart multipart req') respond

    -- | AUDIT-43: an upload route finds its form in the request's
    -- 'Vault.Vault' whichever way the CSRF check went. The multipart
    -- @_csrf@-field path already had to parse the (up to 10 MiB) body
    -- in full (AUDIT-24), and that parse is reused; otherwise it
    -- happens here — and only for a request that passed CSRF. 'Nothing'
    -- (a malformed body, AUDIT-12) becomes the handler's own @400@.
    --
    -- Not limited to @multipart\/form-data@: @\/import\/commit@ carries
    -- no file, so its form posts @application\/x-www-form-urlencoded@,
    -- which the same parser handles.
    parseForUpload bodyBytes
      | isUploadPath (pathInfo req) = do
          parseReq <- replayBody bodyBytes req
          either (const Nothing) Just <$> tryAny (parseRequestBodyEx uploadParseOptions lbsBackEnd parseReq)
      | otherwise = pure Nothing

    cacheMultipart Nothing req' = req'
    cacheMultipart (Just parsed) req' = req' {vault = Vault.insert cfg.secMultipartVaultKey parsed (vault req')}

isSafeMethod :: BS.ByteString -> Bool
isSafeMethod m = m == methodGet || m == methodHead

isApiV1Path :: [Text] -> Bool
isApiV1Path ("api" : "v1" : _) = True
isApiV1Path _ = False

-- | The routes whose handler reads its form through
-- 'Api.Multipart.lookupMultipart'.
isUploadPath :: [Text] -> Bool
isUploadPath path = path `elem` [["import", "preview"], ["import", "commit"], ["export", "restore-json"]]

-- | Layer C1: verified before a single body byte is read.
checkPreBodyCsrf :: SecurityConfig -> Request -> Either BS.ByteString ()
checkPreBodyCsrf cfg req = checkSecFetchSite req >> checkOrigin cfg req >> checkCookie cfg req

checkSecFetchSite :: Request -> Either BS.ByteString ()
checkSecFetchSite req = case lookup "Sec-Fetch-Site" (requestHeaders req) of
  Nothing -> Right ()
  Just v
    | lowerBS v `elem` ["same-origin", "none"] -> Right ()
    | otherwise -> Left "Forbidden: cross-site request"

checkOrigin :: SecurityConfig -> Request -> Either BS.ByteString ()
checkOrigin cfg req = case lookup hOrigin (requestHeaders req) of
  Nothing -> Right ()
  Just v
    | lowerBS v `elem` allowedOrigins cfg.secPort -> Right ()
    | otherwise -> Left "Forbidden: invalid Origin"

allowedOrigins :: Int -> [BS.ByteString]
allowedOrigins port =
  ["http://localhost", "http://127.0.0.1", "http://localhost:" <> portBytes, "http://127.0.0.1:" <> portBytes]
  where
    portBytes = BS8.pack (show port)

checkCookie :: SecurityConfig -> Request -> Either BS.ByteString ()
checkCookie cfg req
  | any (\v -> constTimeEq v (tokenBytes cfg.secCsrfToken)) (lookupCookies "bt_csrf" (requestHeaders req)) =
      Right ()
  | otherwise = Left "Forbidden: missing or invalid CSRF cookie"

-- | Layer D: reads chunks via 'getRequestBodyChunk' (never the
-- deprecated 'Network.Wai.requestBody' field, never unbounded
-- 'Network.Wai.strictRequestBody'), stopping the instant the running
-- total exceeds @limit@.
readBodyUpTo :: Int -> Request -> IO (Either () BS.ByteString)
readBodyUpTo limit req = go [] 0
  where
    go acc total = do
      chunk <- getRequestBodyChunk req
      if BS.null chunk
        then pure (Right (BS.concat (reverse acc)))
        else
          let total' = total + BS.length chunk
          in if total' > limit
               then pure (Left ())
               else go (chunk : acc) total'

maxBodyBytesForPath :: [Text] -> Int
maxBodyBytesForPath ["import", "preview"] = 10 * 1024 * 1024
maxBodyBytesForPath ["import", "commit"] = 2 * 1024 * 1024
maxBodyBytesForPath ["export", "restore-json"] = 10 * 1024 * 1024
maxBodyBytesForPath ["api", "v1", "import", "sync"] = 2 * 1024 * 1024
maxBodyBytesForPath _ = 65536

-- | Replays the already-fully-read @bodyBytes@ downstream exactly
-- once, so Servant's @ReqBody '[FormUrlEncoded]@ still sees the whole
-- body normally.
replayBody :: BS.ByteString -> Request -> IO Request
replayBody bodyBytes req = do
  sentRef <- newIORef False
  pure (setRequestBodyChunks (provideOnce sentRef) req)
  where
    provideOnce sentRef = do
      sent <- readIORef sentRef
      if sent
        then pure BS.empty
        else do
          writeIORef sentRef True
          pure bodyBytes

-- | Layer C2 (unsafe methods): the HTMX header path, the non-JS
-- progressive-enhancement @_csrf@ form field (@application/x-www-form-urlencoded@),
-- or that same hidden @_csrf@ field inside a @multipart/form-data@ body
-- (Track C's @\/import\/preview@ and @\/import\/commit@ file uploads,
-- which can't be @x-www-form-urlencoded@ once a file is attached).
--
-- The multipart branch must never read @req@'s own body stream again
-- here — 'csrfAndBodyLimitMiddleware' already drained it once, in full,
-- into @bodyBytes@ via 'readBodyUpTo', and the real downstream
-- 'Network.Wai.Application' still needs its own untouched replay of
-- those same bytes afterward ('replayBody', called once by the caller
-- *after* this function returns). So this builds its own throwaway,
-- one-shot replay of @bodyBytes@ purely for
-- 'Network.Wai.Parse.parseRequestBodyEx' to consume — a second,
-- independent 'replayBody' call, never the one the caller goes on to
-- hand to Servant — leaving @bodyBytes@ itself, and the eventual
-- downstream replay, completely unaffected.
-- | 'Right' carries the multipart parse 'csrfAndBodyLimitMiddleware'
-- should cache in the 'Vault.Vault' (AUDIT-24), when this had to parse
-- the body at all to reach its verdict: 'Nothing' for the
-- @X-CSRF-Token@-header and @application\/x-www-form-urlencoded@
-- paths (neither ever parses multipart), 'Just' for the multipart
-- path, win or lose.
checkFinalCsrf :: SecurityConfig -> Request -> BS.ByteString -> IO (Either BS.ByteString (Maybe ParsedMultipart))
checkFinalCsrf cfg req bodyBytes = case lookup "X-CSRF-Token" (requestHeaders req) of
  Just v
    | constTimeEq v expected -> pure (Right Nothing)
    | otherwise -> pure (Left csrfError)
  Nothing -> formOrMultipartCsrfMatches
  where
    expected = tokenBytes cfg.secCsrfToken
    csrfError = "Forbidden: missing or invalid CSRF token"
    contentType = lookup hContentType (requestHeaders req)

    formOrMultipartCsrfMatches
      | isFormUrlEncoded contentType =
          pure
            ( if maybe False (`constTimeEq` expected) (lookup "_csrf" (parseSimpleQuery bodyBytes))
                then Right Nothing
                else Left csrfError
            )
      | isMultipartFormData contentType = do
          -- A fresh, independent one-shot stream over the *already*
          -- fully-read bodyBytes — not req's own (exhausted) stream,
          -- and not the stream the real app will later consume.
          parseReq <- replayBody bodyBytes req
          -- AUDIT-12: a malformed multipart boundary/header can make
          -- parseRequestBodyEx throw; without this, that turns into an
          -- unhandled 500 instead of the 403 a bad request deserves.
          parsed <- tryAny (parseRequestBodyEx uploadParseOptions lbsBackEnd parseReq)
          pure $ case parsed of
            Left _ -> Left csrfError
            Right result@(params, _files)
              | maybe False (`constTimeEq` expected) (lookup "_csrf" params) -> Right (Just result)
              | otherwise -> Left csrfError
      | otherwise = pure (Left csrfError)

isFormUrlEncoded :: Maybe BS.ByteString -> Bool
isFormUrlEncoded Nothing = False
isFormUrlEncoded (Just ct) = "application/x-www-form-urlencoded" `BS.isPrefixOf` lowerBS (trimSpaces ct)

isMultipartFormData :: Maybe BS.ByteString -> Bool
isMultipartFormData Nothing = False
isMultipartFormData (Just ct) = "multipart/form-data" `BS.isPrefixOf` lowerBS (trimSpaces ct)

-- | The one set of limits every upload is parsed under; each handler
-- then applies its own, tighter caps ('Api.Multipart.lookupMultipart').
-- Caps file size\/count
-- explicitly rather than relying on @wai-extra@'s own defaults, which
-- aren't guaranteed to match (or be tighter than)
-- 'maxBodyBytesForPath'\'s own limits. One file, at most 10 MiB:
-- the loosest of the two routes that can reach here
-- (@\/import\/preview@); @\/import\/commit@ never sends a file at all,
-- so this is already more permissive than it needs to be for that
-- route, never less.
--
-- The parameter limit has to be raised from @wai-extra@'s 64 KiB
-- default (AUDIT-43): every row of a statement travels to
-- @\/import\/commit@ as form fields, so a few hundred rows already hit
-- it, long before that route's own 2 MiB body cap.
uploadParseOptions :: ParseRequestBodyOptions
uploadParseOptions =
  setMaxRequestNumFiles 1
    . setMaxRequestFileSize (10 * 1024 * 1024)
    . setMaxRequestParmsSize (2 * 1024 * 1024)
    $ defaultParseRequestBodyOptions

-- | Layer C2 (safe methods): refreshes @bt_csrf@ on every @GET@\/@HEAD@
-- outside @\/static\/*@ unless a valid cookie is already present, so a
-- server restart (new boot token) transparently replaces a stale
-- cookie on the next page load instead of locking the user out.
maybeSetCsrfCookie :: SecurityConfig -> Request -> Response -> Response
maybeSetCsrfCookie cfg req resp
  | isStaticPath (pathInfo req) || isApiV1Path (pathInfo req) = resp
  | hasValidCsrfCookie cfg req = resp
  | otherwise = mapResponseHeaders (("Set-Cookie", cookieValue) :) resp
  where
    cookieValue = "bt_csrf=" <> tokenBytes cfg.secCsrfToken <> "; Path=/; HttpOnly; SameSite=Strict"

isStaticPath :: [Text] -> Bool
isStaticPath ("static" : _) = True
isStaticPath _ = False

hasValidCsrfCookie :: SecurityConfig -> Request -> Bool
hasValidCsrfCookie cfg req =
  any (\v -> constTimeEq v (tokenBytes cfg.secCsrfToken)) (lookupCookies "bt_csrf" (requestHeaders req))

-- * Shared helpers

tokenBytes :: CsrfToken -> BS.ByteString
tokenBytes = TextEncoding.encodeUtf8 . (.unCsrfToken)

lowerBS :: BS.ByteString -> BS.ByteString
lowerBS = BS8.map toLower

trimSpaces :: BS.ByteString -> BS.ByteString
trimSpaces = BS8.dropWhileEnd (== ' ') . BS8.dropWhile (== ' ')

-- | All values of cookie @name@ across every @Cookie@ header present
-- (RFC 6265 cookies are shared across ports on @localhost@, and
-- HTTP\/2 may split @Cookie@ into several headers), so a stale or
-- unrelated cookie ahead of the valid @bt_csrf@ pair never causes a
-- false-negative '403'.
lookupCookies :: BS.ByteString -> [Header] -> [BS.ByteString]
lookupCookies name hdrs =
  [v | (k, hv) <- hdrs, k == hCookie, (k', v) <- Cookie.parseCookies hv, k' == name]

-- | Note: in GHC 9.10 (base-4.20), 'foldl'' is exported by Prelude —
-- do NOT import Data.List (foldl') or -Wall emits a redundant-import
-- warning. A manual index loop (AUDIT-24), not 'BS.zipWith': @zipWith@
-- allocates an intermediate @[Word8]@ the length of the shorter
-- string purely to immediately fold it away again.
constTimeEq :: BS.ByteString -> BS.ByteString -> Bool
constTimeEq a b
  | BS.length a /= BS.length b = False
  | otherwise = foldl' (\acc i -> acc .|. xor (BS.index a i) (BS.index b i)) (0 :: Word8) [0 .. BS.length a - 1] == 0

-- | @\/static\/*@'s own 'WaiAppStatic.Types.MaxAge' ("Api"'s
-- @\'NoMaxAge\'@) omits @Cache-Control@ entirely, which leaves Chrome
-- free to heuristically cache @app.css@\/@app.js@ across restarts and
-- rebuilds anyway. MOD-4a's 'Api.Assets.AssetManifest' now gives every
-- vendored asset its own content-hashed @?v=\<8hex>@ URL
-- ('Api.Html.pageShell'), so a request carrying one can safely cache
-- for a full year as @immutable@ — the *URL* itself changes the
-- moment the file's bytes do, so there's nothing to go stale. A bare
-- request with no @?v=@ (an old cached HTML page still linking the
-- un-hashed path, or anyone hitting @\/static\/*@ directly) instead
-- gets @"no-cache"@ (never @"no-store"@): @ETag@\/@304@ conditional
-- revalidation keeps working, it just can never skip that round trip
-- and serve a stale copy straight out of the browser's own heuristic
-- cache. @immutable@ additionally requires the response itself to be a
-- @2xx@ (MOD4A-03) — a stale\/mistyped @?v=@ against a since-renamed
-- or removed asset 404s, and a 404 must stay revalidatable, never
-- cached for a year as if it were the real file.
staticCacheMiddleware :: Middleware
staticCacheMiddleware app req respond = app req (respond . addCacheHeader)
  where
    addCacheHeader resp = mapResponseHeaders (("Cache-Control", cacheControlValue resp) :) resp
    cacheControlValue resp
      | hasVersionQuery && statusIsSuccessful (responseStatus resp) = "public, max-age=31536000, immutable"
      | otherwise = "no-cache"
    hasVersionQuery = any isNonEmptyVersionParam (queryString req)
    isNonEmptyVersionParam ("v", Just v) = not (BS.null v)
    isNonEmptyVersionParam _             = False

forbiddenResponse :: BS.ByteString -> Response
forbiddenResponse msg = responseLBS status403 [(hContentType, "text/plain; charset=utf-8")] (LBS.fromStrict msg)

tooLargeResponse :: Response
tooLargeResponse =
  responseLBS status413 [(hContentType, "text/plain; charset=utf-8")] (LBS.fromStrict "Payload Too Large")

-- | Track 9 Step API-2: everything the @\/api\/v1\/*@ surface and
-- @\/settings\/tokens@ need to issue, authenticate against, and scope-
-- check a @bt_pat_...@ personal access token (@docs\/phases\/track-api-json-plugins-spec.md@
-- §3.1) — keep thin, HTTP\/IO translation only (CLAUDE.md
-- "Architecture"); the pure vocabulary ('Domain.ApiToken.TokenScope',
-- hashing, scope-set text) lives in "Domain.ApiToken", storage in
-- "Db.ApiToken".
module Api.Auth.Token
  ( generateRawToken
  , createApiToken
  , extractBearerToken
  , V1M
  , runV1
  , requireScope
  , hoistDomainError
  , jsonError
  ) where

import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (encode, object, (.=))
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Network.HTTP.Types (hContentType)
import Servant (ServerError (errBody, errHeaders), err401, err403, err404, err409, err422)

import Api.Error (ErrorStatus (StatusConflict, StatusNotFound, StatusValidation), domainErrorStatus)
import Api.Monad (AppM, ConnM, askDbConn, withConnEnv)
import qualified Db.ApiToken as Db
import Db.Handle (DbConn)
import Domain.ApiToken (ApiToken, TokenScope, hasScope, hashToken)
import Domain.Error (DomainError)

-- | 256 bits of CSPRNG hex (two 'Data.UUID.V4.nextRandom' values,
-- hyphens stripped and concatenated — the exact same construction
-- "Api.Middleware"'s own 'Api.Middleware.generateCsrfToken' uses, just
-- with the @bt_pat_@ prefix in place of a bare 64-hex-character
-- secret) prefixed @"bt_pat_"@ — shown to the caller exactly once, at
-- creation ('createApiToken'); never stored (see 'Domain.ApiToken.hashToken').
generateRawToken :: IO Text
generateRawToken = do
  a <- nextRandom
  b <- nextRandom
  pure ("bt_pat_" <> stripHyphens (UUID.toText a) <> stripHyphens (UUID.toText b))
  where
    stripHyphens = Text.filter (/= '-')

-- | Generates a fresh raw secret, hashes it, and persists only the
-- hash (§3.1's "never stores plaintext" guarantee) — returns the raw
-- secret alongside the sealed 'ApiToken' so @\/settings\/tokens@'s own
-- creation response can display the former exactly once. AUDIT-47:
-- 'Db.insertApiToken' now validates @name@\/@scopes@\/the hash itself
-- (defense in depth — every production caller already pre-validates
-- @name@\/@scopes@ at the 'Api.Settings' edge, and this module's own
-- 'generateRawToken' always hashes to a well-formed 64-hex secret), so
-- this threads its 'Left' back out instead of letting it stay an
-- always-succeeding 'IO'.
createApiToken :: DbConn -> Text -> Set TokenScope -> IO (Either DomainError (Text, ApiToken))
createApiToken dbConn name scopes = do
  raw <- generateRawToken
  result <- Db.insertApiToken dbConn name scopes (hashToken raw)
  pure $ case result of
    Left err -> Left err
    Right tok -> Right (raw, tok)

-- | @Just rawToken@ for a well-formed @Authorization: Bearer <token>@
-- header (the scheme name matched case-insensitively, RFC 7235 §2.1),
-- 'Nothing' for anything else (absent, a different scheme, or a blank
-- token) — every case 'requireScope' below rejects with a
-- @401@: @\/api\/v1\/*@ is never reached by the browser's own
-- same-origin HTML\/HTMX pages (none of them call it), so there is no
-- legitimate caller that omits @Authorization@ (AUDIT: an earlier
-- draft of 'requireScope' treated a missing header as "trusted
-- same-origin, grant full scope" — that silently let *any* process
-- that could reach the loopback port, including a cross-origin GET
-- fired from an unrelated browser tab, call every @\/api\/v1\/*@
-- endpoint with zero authentication; caught by
-- "Api.V1Spec"'s "rejects a request with no Authorization header at
-- all with 401" case).
extractBearerToken :: Maybe Text -> Maybe Text
extractBearerToken Nothing = Nothing
extractBearerToken (Just h)
  | Text.toLower scheme == "bearer ", not (Text.null rest) = Just rest
  | otherwise = Nothing
  where
    (scheme, rest) = Text.splitAt 7 h

-- | The monad every @\/api\/v1\/*@ handler body runs in: one
-- 'Api.Monad.ConnM' pool checkout, plus linear @ExceptT@ short-
-- circuiting on a plain Servant 'ServerError' (never
-- 'Api.Monad.AppError' — unlike the HTML\/HTMX stack, a JSON endpoint
-- has no page to re-render on failure, only a status code and a body).
type V1M = ExceptT ServerError ConnM

-- | Runs a 'V1M' action inside one 'Api.Monad.withConnEnv' checkout,
-- surfacing any short-circuited 'ServerError' to Servant.
runV1 :: V1M a -> AppM a
runV1 action = do
  result <- withConnEnv (runExceptT action)
  either throwError pure result

-- | The one authorization gate every @\/api\/v1\/*@ handler calls
-- first (§3.1): a missing or malformed @Authorization@ header is a
-- @401@ (see 'extractBearerToken'’s Haddock for why there is no
-- legitimate caller that omits it), an invalid\/revoked token is a
-- @401@, and a valid token lacking @scope@ is a @403@ — only a valid,
-- sufficiently-scoped token reaches the handler body, via
-- 'Db.ApiToken.authenticateToken' (constant-time hash lookup,
-- stamping @last_used_at@).
requireScope :: Maybe Text -> TokenScope -> V1M ApiToken
requireScope authHeader scope = case extractBearerToken authHeader of
  Nothing -> throwError (unauthorized "Missing API token: send \"Authorization: Bearer <token>\".")
  Just raw -> do
    conn <- askDbConn
    maybeTok <- liftIO (Db.authenticateToken conn raw)
    case maybeTok of
      Nothing -> throwError (unauthorized "Invalid or revoked API token.")
      Just tok
        | hasScope scope tok -> pure tok
        | otherwise -> throwError (jsonError err403 "Insufficient scope.")

-- | A @401@ with the @WWW-Authenticate@ challenge RFC 7235 §3.1
-- requires on every one of them (AUDIT-42).
unauthorized :: Text -> ServerError
unauthorized msg = base {errHeaders = ("WWW-Authenticate", "Bearer") : errHeaders base}
  where
    base = jsonError err401 msg

-- | Lifts a @Db.*@ write's 'Either' 'Domain.Error.DomainError' outcome into 'V1M',
-- as a @404@\/@409@\/@422@ JSON body chosen by 'Api.Error.domainErrorStatus'
-- (AUDIT-45: this used to flatten every 'Domain.Error.DomainError' to @422@
-- regardless, even an unknown id or a reconciled-transaction conflict)
-- — the @\/api\/v1\/*@ counterpart to 'Api.Monad.dbE', which targets
-- 'Api.Monad.AppError' instead.
hoistDomainError :: Either DomainError a -> V1M a
hoistDomainError = either (throwError . uncurry statusError . domainErrorStatus) pure
  where
    statusError StatusNotFound = jsonError err404
    statusError StatusConflict = jsonError err409
    statusError StatusValidation = jsonError err422

-- | A plain @{"error": "..."}@ JSON body on top of a bare Servant
-- 'ServerError' (e.g. 'Servant.err401'\/'Servant.err403'\/'Servant.err422') —
-- every @\/api\/v1\/*@ failure response shares this one shape, never
-- Servant's default empty body.
jsonError :: ServerError -> Text -> ServerError
jsonError base msg =
  base
    { errBody = encode (object ["error" .= msg])
    , errHeaders = [(hContentType, "application/json;charset=utf-8")]
    }

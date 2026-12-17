-- | Personal-access-token repository (Track 9 Step API-2): insert,
-- list, revoke, and the constant-time authentication lookup every
-- @\/api\/v1\/*@ request carrying @Authorization: Bearer bt_pat_...@
-- goes through.
module Db.ApiToken
  ( insertApiToken
  , listApiTokens
  , listApiTokensTx
  , revokeApiToken
  , authenticateToken
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Char (isDigit)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, getCurrentTime)
import Database.SQLite.Simple (FromRow (..), Only (Only), field)

import qualified Db.Error as DbErr
import Db.Field ()
import Db.Handle (DbConn)
import Db.Sql (archiveById, executeWrite, lastInsertRowIdWrite, queryRead_, sqlExecute, sqlQuery, sqlQuery_)
import Db.Tx (ReadTx, withWriteTxE)
import Domain.ApiToken
  ( ApiToken
  , ApiTokenFields (..)
  , TokenScope
  , hashToken
  , scopesFromText
  , scopesToText
  , unsafeReconstructApiToken
  )
import Domain.Error (DomainError (ApiTokenRequiresAtLeastOneScope, InvalidApiTokenHash))
import Domain.Id (ApiTokenId (ApiTokenId), idKeyInt64)
import Domain.Validation (nonEmptyName)

-- | The plain row shape of @api_tokens@, before 'assembleApiToken'
-- seals @scopes@'s own comma-joined text back into a @Set TokenScope@
-- — mirrors every other @Raw*Row@\/@assemble*@ pair in "Db.*".
data RawApiTokenRow = RawApiTokenRow
  { rawId         :: ApiTokenId
  , rawName       :: Text
  , rawScopes     :: Text
  , rawCreatedAt  :: UTCTime
  , rawLastUsedAt :: Maybe UTCTime
  , rawRevokedAt  :: Maybe UTCTime
  }

instance FromRow RawApiTokenRow where
  fromRow = RawApiTokenRow <$> field <*> field <*> field <*> field <*> field <*> field

-- | Seals a 'RawApiTokenRow' into a real 'ApiToken' — only ever throws
-- 'Db.Error.CorruptDatabaseRow' if @scopes@ contains a segment
-- 'Domain.ApiToken.scopesFromText' doesn't recognize (AUDIT-45: this
-- used to silently drop it, quietly granting a token fewer scopes than
-- its stored row actually names).
assembleApiToken :: RawApiTokenRow -> IO ApiToken
assembleApiToken raw = do
  scopes <- DbErr.requireRight "api_tokens" (Just (idKeyInt64 raw.rawId)) "scopes" (scopesFromText raw.rawScopes)
  pure $
    unsafeReconstructApiToken
      ApiTokenFields
        { id = raw.rawId
        , name = raw.rawName
        , scopes = scopes
        , createdAt = raw.rawCreatedAt
        , lastUsedAt = raw.rawLastUsedAt
        , revokedAt = raw.rawRevokedAt
        }

-- | Validates @name@ (migration @0002@'s own @<= 80@-char
-- 'Domain.Validation.nonEmptyName' bound), @scopes@ (must grant at
-- least one, mirroring 'Domain.Webhook.validateWebhookEventTypes') and
-- @tokenHash@ (defense in depth — every caller already computes a
-- well-formed 64-hex-char @sha256@ via 'Domain.ApiToken.hashToken',
-- mirroring 'Domain.Webhook.validateWebhookSecretHex') — then inserts,
-- all inside one 'withWriteTxE' (AUDIT-47), rather than letting
-- migration @0002@'s own @CHECK@ constraints throw an uncaught
-- 'Database.SQLite.Simple.SQLError' on a caller's programming mistake.
-- Stores only @sha256(rawToken)@ (this module never sees the raw
-- @bt_pat_...@ secret itself) — see
-- @docs\/phases\/track-api-json-plugins-spec.md@ §3.1's "never stores
-- plaintext" guarantee.
insertApiToken :: DbConn -> Text -> Set TokenScope -> Text -> IO (Either DomainError ApiToken)
insertApiToken conn rawName scopes rawTokenHash =
  case validated of
    Left err -> pure (Left err)
    Right (validName, validHash) ->
      withWriteTxE conn $ \tx -> do
        now <- liftIO getCurrentTime
        liftIO $
          executeWrite
            tx
            "INSERT INTO api_tokens (name, token_sha256, scopes, created_at, last_used_at, revoked_at) \
            \VALUES (?, ?, ?, ?, NULL, NULL)"
            (validName, validHash, scopesToText scopes, now)
        rowId <- liftIO (ApiTokenId <$> lastInsertRowIdWrite tx)
        pure
          ( unsafeReconstructApiToken
              ApiTokenFields
                { id = rowId
                , name = validName
                , scopes = scopes
                , createdAt = now
                , lastUsedAt = Nothing
                , revokedAt = Nothing
                }
          )
  where
    validated = do
      validName <- nonEmptyName "token" rawName
      _ <- validateApiTokenScopes scopes
      validHash <- validateApiTokenHash rawTokenHash
      pure (validName, validHash)

-- | A token that can do nothing is never a legitimate one to create —
-- mirrors 'Domain.Webhook.validateWebhookEventTypes'.
validateApiTokenScopes :: Set TokenScope -> Either DomainError (Set TokenScope)
validateApiTokenScopes scopes
  | Set.null scopes = Left ApiTokenRequiresAtLeastOneScope
  | otherwise = Right scopes

-- | 64 *lowercase* hex characters — migration
-- @0002_api_tokens_and_webhooks.sql@'s own
-- @CHECK (length(token_sha256) = 64)@, enforced in Haskell first so a
-- caller's mistake surfaces as a typed 'DomainError' rather than a raw
-- 'Database.SQLite.Simple.SQLError' — mirrors
-- 'Domain.Webhook.validateWebhookSecretHex'. Lowercase-only
-- (AUDIT-47-F2), not 'Data.Char.isHexDigit' (which also accepts
-- uppercase @\'A\'..\'F\'@): 'Domain.ApiToken.hashToken' always emits
-- lowercase SHA-256 hex, and @WHERE token_sha256 = ?@ in
-- 'authenticateToken' is a case-sensitive comparison, so a hash with
-- any uppercase character could be accepted here yet never
-- successfully authenticate again.
validateApiTokenHash :: Text -> Either DomainError Text
validateApiTokenHash raw
  | Text.length raw == 64 && Text.all isLowerHexDigit raw = Right raw
  | otherwise = Left InvalidApiTokenHash
  where
    isLowerHexDigit c = isDigit c || (c >= 'a' && c <= 'f')

listApiTokens :: DbConn -> IO [ApiToken]
listApiTokens dbConn = do
  rows <-
    sqlQuery_
      dbConn
      "SELECT id, name, scopes, created_at, last_used_at, revoked_at FROM api_tokens ORDER BY id"
  traverse assembleApiToken rows

-- | Like 'listApiTokens', scoped to an open 'Db.Tx.ReadTx' (AUDIT-47).
listApiTokensTx :: ReadTx -> IO [ApiToken]
listApiTokensTx tx = do
  rows <-
    queryRead_
      tx
      "SELECT id, name, scopes, created_at, last_used_at, revoked_at FROM api_tokens ORDER BY id"
  traverse assembleApiToken rows

-- | Idempotent (@AND revoked_at IS NULL@) — see 'Db.Sql.archiveById'.
revokeApiToken :: DbConn -> ApiTokenId -> IO ()
revokeApiToken dbConn =
  archiveById dbConn "UPDATE api_tokens SET revoked_at = ? WHERE id = ? AND revoked_at IS NULL"

-- | The one authentication check every @Authorization: Bearer
-- bt_pat_...@ request on @\/api\/v1\/*@ goes through (§3.1): hashes
-- @rawToken@ first and looks it up by that hash — never by comparing
-- the raw secret byte-for-byte — so a lookup's own timing can leak at
-- most "this 256-bit hash happened to collide with a stored one",
-- never any partial-prefix information about the secret itself (unlike
-- 'Api.Middleware''s @bt_csrf@ cookie check, which compares a raw
-- secret and therefore needs its own explicit constant-time
-- comparison). A 'Nothing' result covers both "no such hash" and "that
-- hash belongs to an already-revoked token" — the caller never needs
-- to tell the two apart, both are simply "not authenticated". On
-- success, stamps @last_used_at@ before returning the sealed token (so
-- the timestamp itself is also part of what's returned, not stale by
-- one request).
authenticateToken :: DbConn -> Text -> IO (Maybe ApiToken)
authenticateToken conn rawToken = do
  let tokenHash = hashToken rawToken
  rows <-
    sqlQuery
      conn
      "SELECT id, name, scopes, created_at, last_used_at, revoked_at FROM api_tokens \
      \WHERE token_sha256 = ? AND revoked_at IS NULL"
      (Only tokenHash)
  case rows of
    (raw : _) -> do
      now <- getCurrentTime
      sqlExecute conn "UPDATE api_tokens SET last_used_at = ? WHERE id = ?" (now, raw.rawId)
      Just <$> assembleApiToken raw {rawLastUsedAt = Just now}
    [] -> pure Nothing

-- | Track 9 Step API-2: scoped personal access tokens for the
-- @\/api\/v1\/*@ plugin surface (@docs\/phases\/track-api-json-plugins-spec.md@
-- §3.1) — pure vocabulary only (no 'IO', no @Db@, no @Api@ — CLAUDE.md
-- "Architecture"). The raw @bt_pat_...@ secret itself is never a value
-- this module manipulates: 'hashToken' only ever sees it transiently at
-- the Api layer ("Api.Auth.Token", which alone generates one, via
-- 'IO') on its way to becoming the one thing actually stored and
-- compared, its SHA-256 hash.
module Domain.ApiToken
  ( -- * Scopes
    TokenScope (..)
  , scopesToText
  , scopesFromText

    -- * Hashing (pure: the CSPRNG that generates a raw token stays IO,
    -- at "Api.Auth.Token")
  , hashToken

    -- * The token itself
  , ApiToken
  , unsafeApiTokenCtor
  , isRevoked
  , hasScope

    -- * The validating constructor (AUDIT-48)
  , ApiTokenDraft (..)
  , mkApiToken
  ) where

import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime)
import Domain.Codec (TextEnum (..), textEnumFromText)
import Domain.Error (DomainError (ApiTokenRequiresAtLeastOneScope, InvalidApiTokenHash))
import Domain.Id (ApiTokenId)
import Domain.Import (sha256Hex)
import Domain.Validation (Sha256Hex, mkSha256Hex, nonEmptyName)
import GHC.Records (HasField (getField))

-- | The four scopes a token can be granted (§3.1) — never finer- or
-- coarser-grained than the curated @\/api\/v1\/*@ endpoint list itself
-- needs, so every endpoint's required scope is a single, fixed
-- constructor rather than an ad-hoc string comparison at each handler.
data TokenScope
  = ScopeReadLedger
  | ScopeWriteTransactions
  | ScopeWriteImport
  | ScopeWriteBudget
  deriving stock (Eq, Ord, Show, Enum, Bounded)

instance TextEnum TokenScope where
  textEnumToText ScopeReadLedger       = "read:ledger"
  textEnumToText ScopeWriteTransactions = "write:transactions"
  textEnumToText ScopeWriteImport       = "write:import"
  textEnumToText ScopeWriteBudget       = "write:budget"

-- | The @api_tokens.scopes@ column's own wire format: every granted
-- scope's canonical text, comma-joined in a fixed (derived 'Enum')
-- order — so two tokens granted the same scope set always store
-- byte-identical text, never order-dependent on insertion order.
scopesToText :: Set TokenScope -> Text
scopesToText = Text.intercalate "," . map textEnumToText . Set.toAscList

-- | The inverse of 'scopesToText' — total, and (AUDIT-45) no longer
-- silently drops an unrecognized comma-separated segment (never
-- possible for a scope set this application itself wrote, only
-- defense in depth against a hand-edited row): 'Left' the first
-- unrecognized segment instead, so "Db.ApiToken" can surface it as a
-- loud 'Db.Error.CorruptDatabaseRow' rather than quietly granting fewer
-- scopes than the row actually names. An all-blank @raw@ (the
-- legitimate "no scopes granted" state) is 'Right' the empty set, never
-- treated as an unrecognized token.
scopesFromText :: Text -> Either Text (Set TokenScope)
scopesFromText raw
  | Text.null (Text.strip raw) = Right Set.empty
  | otherwise = Set.fromList <$> traverse parseSegment (Text.splitOn "," raw)
  where
    parseSegment seg = let s = Text.strip seg in maybe (Left s) Right (textEnumFromText s)

-- | The one-way transform a raw @bt_pat_...@ secret goes through
-- before it's ever stored or compared (§3.1): 64 lowercase hex
-- characters, via the exact same 'Domain.Import.sha256Hex' every
-- import-dedup fingerprint already uses — no reason for a second,
-- parallel SHA-256 wrapper.
hashToken :: Text -> Text
hashToken = sha256Hex . encodeUtf8

-- | A scoped personal access token, as issued from @\/settings\/tokens@.
-- Never carries the raw secret or its hash — only 'Db.ApiToken'
-- (storage) and the one-shot creation response ("Api.Auth.Token")
-- ever see either of those; everything else (the token list, the
-- authenticated caller's own identity inside a request) only ever
-- needs this. The data constructor and its @_at*@ fields are
-- deliberately unexported (under @NoFieldSelectors@): the only public,
-- read-only access is via the @HasField@ instances below, reached
-- through @OverloadedRecordDot@ (@tok.scopes@); the only way to *build*
-- one is 'Domain.Internal.Reconstruct.unsafeReconstructApiToken'.
data ApiToken = ApiToken
  { _atId         :: ApiTokenId
  , _atName       :: Text
  , _atScopes     :: Set TokenScope
  , _atCreatedAt  :: UTCTime
  , _atLastUsedAt :: Maybe UTCTime
  , _atRevokedAt  :: Maybe UTCTime
  }
  deriving stock (Eq, Show)

instance HasField "id" ApiToken ApiTokenId where
  {-# INLINE getField #-}
  getField ApiToken {_atId = x} = x

instance HasField "name" ApiToken Text where
  {-# INLINE getField #-}
  getField ApiToken {_atName = x} = x

instance HasField "scopes" ApiToken (Set TokenScope) where
  {-# INLINE getField #-}
  getField ApiToken {_atScopes = x} = x

instance HasField "createdAt" ApiToken UTCTime where
  {-# INLINE getField #-}
  getField ApiToken {_atCreatedAt = x} = x

instance HasField "lastUsedAt" ApiToken (Maybe UTCTime) where
  {-# INLINE getField #-}
  getField ApiToken {_atLastUsedAt = x} = x

instance HasField "revokedAt" ApiToken (Maybe UTCTime) where
  {-# INLINE getField #-}
  getField ApiToken {_atRevokedAt = x} = x

-- | The real 'ApiToken' constructor, exported only so
-- "Domain.Internal.Reconstruct" can rebuild one from data that's
-- already valid — a row read back from storage (AUDIT-48, replacing
-- the old @ApiTokenFields@\/@unsafeReconstructApiToken@ pair that used
-- to live in this module, mirroring 'Domain.Account.unsafeAccountCtor').
unsafeApiTokenCtor :: ApiTokenId -> Text -> Set TokenScope -> UTCTime -> Maybe UTCTime -> Maybe UTCTime -> ApiToken
unsafeApiTokenCtor = ApiToken

isRevoked :: ApiToken -> Bool
isRevoked tok = isJust tok.revokedAt

hasScope :: TokenScope -> ApiToken -> Bool
hasScope s tok = Set.member s tok.scopes

-- | A token's name\/scopes\/hash, each already validated (AUDIT-48) —
-- the one bundle 'mkApiToken' assembles and "Db.ApiToken" unwraps right
-- before the insert, instead of its own ad hoc @do@ block of two
-- separate validators (mirrors 'Domain.Webhook.WebhookDraft').
data ApiTokenDraft = ApiTokenDraft
  { name      :: Text
  , scopes    :: Set TokenScope
  , tokenHash :: Sha256Hex
  }
  deriving stock (Eq, Show)

-- | Validates a token registration's three raw inputs in one call
-- (AUDIT-48, replacing "Db.ApiToken.insertApiToken"'s own hand-rolled
-- @do@ block of separate validators): the name (non-empty, @<= 80@
-- chars), the scope set (at least one), and the hash (exactly 64
-- lowercase hex characters, via 'Domain.Validation.mkSha256Hex' — every
-- hash this application itself computes, via 'hashToken', already
-- satisfies this).
mkApiToken :: Text -> Set TokenScope -> Text -> Either DomainError ApiTokenDraft
mkApiToken rawName scopes rawHash = do
  validName <- nonEmptyName "token" rawName
  validScopes <- if Set.null scopes then Left ApiTokenRequiresAtLeastOneScope else Right scopes
  validHash <- maybe (Left InvalidApiTokenHash) Right (mkSha256Hex rawHash)
  pure (ApiTokenDraft validName validScopes validHash)

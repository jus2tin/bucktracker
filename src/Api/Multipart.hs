-- | The one parsed upload a request carries from "Api.Middleware" to
-- the handler that wants it, and the total lookup that gets it back
-- out (AUDIT-43).
--
-- Handlers declare the standard 'Servant.API.Vault.Vault' combinator
-- and call 'lookupMultipart'; the middleware, which already holds the
-- whole (size-capped) body, is the only place that ever parses it.
module Api.Multipart
  ( ParsedMultipart
  , MultipartCaps (..)
  , lookupMultipart
  ) where

import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int64)
import qualified Data.Vault.Lazy as Vault
import Network.Wai.Parse (File, FileInfo (fileContent), Param)

type ParsedMultipart = ([Param], [File LBS.ByteString])

-- | How many files, of what size, one particular route accepts.
data MultipartCaps = MultipartCaps
  { maxFiles     :: Int
  , maxFileBytes :: Int64
  }

-- | 'Nothing' when the middleware could not parse the body — or when
-- what it parsed exceeds this route's own caps. The caps are part of
-- the lookup, not a separate step, because the middleware parses every
-- route under one shared, more permissive limit (AUDIT-12\/AUDIT-24): a
-- handler must not be able to read an upload it forgot to check.
lookupMultipart :: Vault.Key ParsedMultipart -> MultipartCaps -> Vault.Vault -> Maybe ParsedMultipart
lookupMultipart key caps v = case Vault.lookup key v of
  Just parsed@(_, files)
    | length files <= caps.maxFiles
    , all (\(_, f) -> LBS.length (fileContent f) <= caps.maxFileBytes) files ->
        Just parsed
  _ -> Nothing

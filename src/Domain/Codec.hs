-- | The two generic codec wrappers 'Domain.Id'-keyed entities and
-- closed Haskell enums reuse everywhere they need a text or
-- positive-integer wire representation (AUDIT-38, MOD-2): previously
-- 11 hand-written @*FromText@ pattern-match tables ("Domain.Types",
-- "Domain.Settings", "Domain.Goal", "Domain.Projection",
-- "Domain.Import.Rules") and 7-8 near-identical @parsePositive*Id@
-- parsers ("Api.Form") duplicated exactly this shape. Pure and
-- zero-'IO' (CLAUDE.md "Architecture") — the actual 'Database.SQLite.Simple.FromField'\/
-- 'Web.HttpApiData.FromHttpApiData'\/'Data.Aeson.FromJSON' instances for
-- 'AsTextEnum'\/'AsPositiveId' live at their own storage\/HTTP\/JSON
-- edges ("Db.Field", "Api.Form", "Domain.Archive"), never here.
module Domain.Codec
  ( TextEnum (..)
  , textEnumFromText
  , AsTextEnum (..)
  , AsPositiveId (..)
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Typeable (Typeable)

-- | A closed, @Bounded@\/@Enum@ Haskell enum with a canonical text
-- wire representation. @textEnumInverseMap@ is a 0-arity class method
-- (no arguments at all): GHC therefore compiles its default
-- implementation into one top-level CAF per concrete instance — a
-- single 'Map.Map' 'Text' thunk built once and shared for the entire
-- process lifetime, never rebuilt per row\/request the way a fresh
-- @case@ pattern-match table over every constructor would have to be
-- re-evaluated (it wouldn't — GHC floats a top-level nullary binding
-- out regardless — but spelling it as a class method with no
-- arguments makes that sharing a guaranteed part of this class's own
-- contract, not an incidental optimization a future refactor could
-- quietly undo). No 'Ord' superclass constraint: 'Map.Map' 'Text' only
-- ever needs @Ord Text@, never @Ord a@, so an enum that's otherwise
-- unordered doesn't need to fake one just to get a codec.
class (Bounded a, Enum a, Eq a, Typeable a) => TextEnum a where
  textEnumToText :: a -> Text
  textEnumInverseMap :: Map Text a
  textEnumInverseMap = Map.fromList [(textEnumToText x, x) | x <- [minBound .. maxBound]]

-- | The inverse of 'textEnumToText', via 'textEnumInverseMap' — never
-- rebuilds the lookup map itself (see 'TextEnum''s own Haddock).
textEnumFromText :: TextEnum a => Text -> Maybe a
textEnumFromText t = Map.lookup t textEnumInverseMap

-- | A 'Control.Monad.Trans.Deriving.Via' target, never a value anyone
-- constructs directly: "any 'TextEnum' instance stores and reads back
-- as its own 'textEnumToText'\/'textEnumFromText' mapping" — see
-- "Db.Field"'s @ToField@\/@FromField@ instance and "Api.Form"'s
-- @ToHttpApiData@\/@FromHttpApiData@ instance, both @deriving via@
-- targets of this newtype.
newtype AsTextEnum a = AsTextEnum a

-- | A @deriving via@ target for one of 'Domain.Id''s id newtypes:
-- "any @IdKey a@ instance parses\/renders as the strictly positive
-- 'Data.Int.Int64' underneath it, rejecting @<= 0@" — see "Api.Form"'s
-- @ToHttpApiData@\/@FromHttpApiData@ instance for @AsPositiveId id@,
-- the one place this wrapper's own instances actually live (Domain
-- itself never depends on @http-api-data@).
newtype AsPositiveId a = AsPositiveId a

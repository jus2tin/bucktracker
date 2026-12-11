-- | Track 7 Step T7-1's portable ledger archive (AUDIT-40, split out of
-- the former ~1050-LOC @Domain.Archive@): the canonical envelope\/ledger
-- *shapes* only — no @aeson@ codec ("Domain.Archive.Codec") and no
-- cross-entity verification ("Domain.Archive.Verify") — so a module that
-- only needs to talk about "an archive" (e.g. a future caller wanting
-- just the type) never pulls in either.
module Domain.Archive.Types
  ( archiveFormat
  , archiveSchemaVersion
  , LedgerArchiveV1 (..)
  , ArchiveEnvelope (..)
  ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Domain.Account (Account)
import Domain.Budget (Assignment)
import Domain.Category (Category, CategoryGroup)
import Domain.Goal (CategoryGoal)
import Domain.Import.Rules (PayeeRule)
import Domain.Projection (ForecastScenario)
import Domain.Recurring (RecurringRule)
import Domain.Settings (UserSettings)
import Domain.Transaction (Transaction)
import Domain.Types (CategoryId)

archiveFormat :: Text
archiveFormat = "bucktracker.ledger.archive"

archiveSchemaVersion :: Int
archiveSchemaVersion = 1

-- | The complete current Track 6 schema (Step SET-4), serialized
-- losslessly: every entity here round-trips through its own real
-- domain type, never a flattened DTO (contrast "Domain.Export", whose
-- DTOs are deliberately one-way).
data LedgerArchiveV1 = LedgerArchiveV1
  { settings          :: Maybe UserSettings
  , accounts          :: [Account]
  , categoryGroups    :: [CategoryGroup]
  , categories        :: [Category]
  , categoryGoals     :: [(CategoryId, CategoryGoal)]
  , assignments       :: [Assignment]
  , transactions      :: [Transaction] -- ^ Transfers paired by shared 'Domain.Types.TransferId'.
  , recurringRules    :: [RecurringRule]
  , payeeRules        :: [PayeeRule]
  , forecastScenarios :: [ForecastScenario]
  } deriving stock (Eq, Show)

-- | The whole archive file's top-level shape: @format@\/@schemaVersion@
-- pin the file to this exact codec (never silently reinterpreted by a
-- future, incompatible version), @payloadSha256@ lets
-- 'Domain.Archive.Codec.verifyPayloadSha256' catch bit-tampering before
-- the ledger inside is ever trusted.
data ArchiveEnvelope = ArchiveEnvelope
  { format        :: Text
  , schemaVersion :: Int
  , exportedAt    :: UTCTime
  , payloadSha256 :: Text
  , ledger        :: LedgerArchiveV1
  } deriving stock (Eq, Show)

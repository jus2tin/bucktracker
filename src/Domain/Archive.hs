-- | Track 7 Step T7-1: the lossless, schema-independent portable ledger
-- archive (@docs\/phases\/gdpr-portable-bundle-spec.md@ §2) — pure,
-- zero-'IO' (CLAUDE.md "Architecture").
--
-- AUDIT-40: this module is now a thin public re-export facade over
-- three focused pieces, so no single @Domain.*@ module grows past
-- ~550 LOC — every existing caller (chiefly "Db.Archive") keeps
-- importing just @Domain.Archive@ and sees no difference:
--
--   * "Domain.Archive.Types" — the canonical envelope\/ledger shapes.
--   * "Domain.Archive.Codec" — their @'Data.Aeson.FromJSON'@\/@'Data.Aeson.ToJSON'@
--     codecs (every sealed entity decoded through its own real smart
--     constructor, never a raw, unexported data constructor).
--   * "Domain.Archive.Verify" — 'validateAndVerifyArchive', the one
--     place a whole archive is checked for cross-entity consistency
--     before "Db.Archive" ever touches a table.
module Domain.Archive
  ( -- * Envelope & canonical format
    archiveFormat
  , archiveSchemaVersion
  , ArchiveEnvelope (..)
  , LedgerArchiveV1 (..)
  , buildArchiveEnvelope
  , computePayloadSha256
  , verifyPayloadSha256

    -- * Verification
  , ArchiveError (..)
  , VerifiedArchive
  , verifiedLedger
  , validateAndVerifyArchive
  ) where

import Domain.Archive.Codec (buildArchiveEnvelope, computePayloadSha256, verifyPayloadSha256)
import Domain.Archive.Types (ArchiveEnvelope (..), LedgerArchiveV1 (..), archiveFormat, archiveSchemaVersion)
import Domain.Archive.Verify (ArchiveError (..), VerifiedArchive, validateAndVerifyArchive, verifiedLedger)
